namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// Profiles as they arrive, with their pictures, and what an author's page shows that Ndk holds
/// (`authorDetails`)
module AppAuthors =
    open NostrService
    open global.Elmish
    open App

    /// What an author's page shows that Ndk holds: the banner of their latest profile, their
    /// relay list and their follow list, read against the account the page acts as (`me`) and
    /// whom it follows
    let authorDetails (author: AuthorId) (me: AuthorId option) (model: Model) : Author.Details =
        let user = NdkClient.tryUser author model.Ndk
        let follows = user |> Option.map _.Contacts |> Option.defaultValue [] |> List.distinctBy authorIdToBytes
        let isYou = me |> Option.exists (AuthorId.equals author)
        let followed =
            me |> Option.bind (fun me -> Feed.accountView me model.Home.Feed) |> Option.map _.Followed |> Option.defaultValue Set.empty
        { Banner =
            user
            |> Option.bind _.Profile
            |> Option.bind Nostra.Profile.banner
            |> Option.filter (String.IsNullOrWhiteSpace >> not)
          Relays = user |> Option.map (fun user -> user.Relays |> List.map (fun (uri, usage) -> uri.OriginalString, usage)) |> Option.defaultValue []
          FollowCount = follows.Length
          FollowsYou =
            match me with
            | Some me when not isYou && not follows.IsEmpty -> Some (follows |> List.exists (AuthorId.equals me))
            | _ -> None
          CommonFollows = follows |> List.filter (fun follow -> followed.Contains (authorIdToBytes follow))
          IsYou = isYou
          Events =
            // The newest version of each kind of theirs that is replaceable
            NdkClient.query [ Filter.all |> Filter.authors [ author ] ] model.Ndk
            |> List.filter Event.isReplaceable
            |> List.groupBy _.Kind
            |> List.choose (snd >> Event.newestVersion)
            |> List.sortBy _.Kind
            |> List.map (fun event -> { Id = event.Id; Kind = event.Kind; CreatedAt = event.CreatedAt } : Author.PublishedEvent) }

    /// The details of each account's own page, in its Settings > Account, when they changed and
    /// the tab is shown: reading them goes through every event Ndk holds
    let accountPageDetails (model: Model) =
        [ for session in model.Sessions.Values do
              match session.Settings.Profile with
              | Some page when Home.showsPage session.Account SettingsPage model.Home && session.Settings.CurrentTab = Settings.AccountTab ->
                  let details = authorDetails page.Author (Some session.Account) model
                  if not (page.Details |> Option.exists (Author.Details.same details)) then
                      Cmd.ofMsg (SettingsMsg (session.Account, Settings.ProfileMsg (Author.DetailsFound (page.Author, details))))
              | _ -> () ]
        |> Cmd.batch

    /// Where a profile came from
    type private ProfileSource =
        /// A relay sent it: Ndk is downloading its picture
        | FromRelay
        /// Ndk's event store held it: its picture is on disk, unless an earlier download failed
        | FromStore

    let private receiveProfile (source: ProfileSource) (author: AuthorId) (profile: Nostra.Profile) (model: Model) =
        let authorBytes = authorIdToBytes author
        let authorHex = AuthorId.toHex author
        printfn "[TRACE] Profile %A: %s (name=%s, picture=%s)"
            source (authorHex.[..7]) profile.Name (if String.IsNullOrEmpty profile.Picture then "none" else "yes")

        // Profile pictures are read from disk only when they are cached there (Settings > Content):
        // otherwise they load from their URLs as they are drawn
        let caches = model.AppSettings.Pictures.ProfilePictures = DisplayAndCache

        let domainProfile = Domain.Profile.fromNostrProfile author profile
        // A new picture drops the bytes of the old one (CachedProfile.updateProfile)
        let withProfile = DomainStore.setProfile domainProfile model.Store

        // The picture shown already, if the profile's picture is still that one, or else the one
        // Ndk saved, if it is the profile's. The file of a profile from a relay is not read here:
        // Ndk may be downloading its new picture right now, so it is awaited below.
        let knownImage =
            if not caches then None
            else
                DomainStore.getCachedProfile author withProfile
                |> Option.bind _.PictureData
                |> Option.orElseWith (fun () ->
                    match source with
                    | FromStore -> NdkClient.tryLoadImage author profile.Picture model.Ndk
                    | FromRelay -> None)

        let newStore =
            match knownImage with
            | Some bytes -> DomainStore.setProfilePictureData author bytes withProfile
            | None -> withProfile

        let userProfile = toUserProfile domainProfile knownImage

        // The switcher names accounts after their profiles
        let newNavigation =
            model.Navigation
            |> Navigation.updateAccount author (Account.withProfile (Domain.Profile.displayName domainProfile) domainProfile.Picture)

        // Home passes it on to the feed's profile cache
        let newHome, _ = Home.update (Home.ProfileUpdated (authorBytes, userProfile)) model.Home

        // Load the picture when it is not known yet
        match knownImage, profile.Picture, dispatchRef with
        | None, pictureUrl, Some dispatch
            when caches
                 && not (String.IsNullOrEmpty pictureUrl)
                 && not (failedImageUrls.Contains pictureUrl)
                 && not (pendingImageFetches.Contains pictureUrl) ->
            pendingImageFetches <- pendingImageFetches.Add pictureUrl
            let loadImage =
                match source with
                // Ndk downloads the picture of every profile event it receives, unless it has it
                | FromRelay -> NdkClient.awaitImage author pictureUrl model.Ndk
                // Ndk never downloads the pictures of stored profiles
                | FromStore -> NdkClient.fetchImage pictureUrl author model.Ndk
            async {
                let! imageData = loadImage
                pendingImageFetches <- pendingImageFetches.Remove pictureUrl
                match imageData with
                | Some bytes ->
                    dispatch (ProfileImageFetched (author, pictureUrl, bytes))
                | None ->
                    printfn "[TRACE] Image fetch FAILED for %s" (authorHex.[..7])
                    failedImageUrls <- failedImageUrls.Add pictureUrl
            } |> Async.Start
        | _ -> ()

        { model with Store = newStore; Home = newHome; Navigation = newNavigation }, Cmd.none

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | QueueProfileFetches authors ->
            // Notes ask for the profiles of their authors and of the people they mention, and
            // the notes shown at startup all ask at once: requests close in time share one
            let fetchSoon =
                if model.ProfilesToFetch.IsEmpty then
                    UICmd.ofAsyncPerform (fun () -> Async.Sleep 300) () (fun () -> FetchQueuedProfiles)
                else
                    Cmd.none
            { model with ProfilesToFetch = model.ProfilesToFetch @ authors }, fetchSoon
        | FetchQueuedProfiles ->
            model.ProfilesToFetch |> List.distinctBy authorIdToBytes |> fetchProfiles model.Ndk (cacheOwner model)
            { model with ProfilesToFetch = [] }, Cmd.none
        | NostrProfileReceived (author, profile) ->
            receiveProfile FromRelay author profile model
        | StoredProfileLoaded (author, profile) ->
            receiveProfile FromStore author profile model
        | ProfileImageFetched (author, pictureUrl, imageData) ->
            let authorBytes = authorIdToBytes author

            // The profile is in the DomainStore: it was put there before its picture was loaded.
            // A picture the author replaced since then is not theirs anymore.
            match DomainStore.getProfile author model.Store with
            | Some profile when profile.Picture = Some pictureUrl ->
                let newStore = DomainStore.setProfilePictureData author imageData model.Store
                let userProfile = toUserProfile profile (Some imageData)

                // Home passes it on to the feed's profile cache
                let newHome, _ = Home.update (Home.ProfileUpdated (authorBytes, userProfile)) model.Home

                { model with Store = newStore; Home = newHome }, Cmd.none
            | _ ->
                model, Cmd.none
        | _ -> model, Cmd.none
