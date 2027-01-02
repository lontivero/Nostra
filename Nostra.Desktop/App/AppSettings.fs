namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// Settings, an account's (`SettingsMsg`) and the app's (`AppSettingsMsg`): the lists they
/// publish and what they save
module AppSettings =
    open NostrService
    open global.Elmish
    open App
    open AppPublishing
    open AppAuthors
    open AppHome

    /// What the app's settings ask: the shared relays connected or not, the pictures shown, a
    /// relay's page. Their other changes are kept by the AppSettingsMsg branch of update.
    let private handleAppSettingsExternal (model: Model) (extMsg: Settings.ExternalMsg) =
        match extMsg with
        | Settings.ConnectToRelay url ->
            // Ndk sends its open subscriptions (account metadata, feeds) to the relay once it connects.
            match NdkClient.connect url model.Ndk with
            | Ok () ->
                Cmd.ofMsg (SetStatusMessage $"Connecting to {url}...")
            | Error error ->
                Cmd.batch [
                    Cmd.ofMsg (AppSettingsMsg (Settings.RelaysMsg (Relays.RelayStatusChanged (url, RelayError error))))
                    Cmd.ofMsg (SetStatusMessage error)
                ]
        | Settings.DisconnectFromRelay url ->
            NdkClient.disconnect url model.Ndk
            Cmd.ofMsg (SetStatusMessage $"Disconnecting from {url}...")
        | Settings.OpenRelay (url, opening) ->
            // Its page is a column of Home's: in place of the app's settings, or right of it
            let placement =
                match Home.columnOfAppSettings model.Home with
                | Some column -> Home.InColumn column
                | None -> Home.AtEnd
            Cmd.ofMsg (HomeMsg (Home.feedMsgAt placement (Feed.placed opening (Feed.ViewRelay url))))
        | Settings.PicturesChanged pictures ->
            NdkClient.setProfilePictureDownloads (pictures.ProfilePictures = DisplayAndCache) model.Ndk
            let saved = saveSettings model.SettingsFile { savedSettingsOf model with Pictures = pictures }
            // The feed's copy draws the notes
            Cmd.batch [ saved; Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.PicturesChanged pictures))) ]
        // The app's settings change nothing of an account's
        | _ -> Cmd.none

    /// What an account's Settings ask: its lists changed, published or broadcast, its secret key,
    /// the pages it opens
    let private handleSettingsExternal (account: AuthorId) (model: Model) (extMsg: Settings.ExternalMsg) =
        let settings = sessionOf account model |> Option.map _.Settings |> Option.defaultValue model.AppSettings
        // The account's lists
        let toMediaServers, toFollows, toAccountRelays, toProfileEditor, toMessageRelays, toSearchRelays, toMutes =
            toMediaServers account, toFollows account, toAccountRelays account, toProfileEditor account,
            toMessageRelays account, toSearchRelays account, toMutes account
        match extMsg with
        | Settings.NoOp -> Cmd.none
        | Settings.ConnectToRelay _ | Settings.DisconnectFromRelay _ | Settings.PicturesChanged _ ->
            handleAppSettingsExternal model extMsg
        | Settings.OpenRelay (url, opening) ->
            // Its page is a column of Home's: in place of Settings, or right of it
            openFrom account SettingsPage (Feed.placed opening (Feed.ViewRelay url))
        // Resolved off the UI thread; `AccountKeyResolved` checks it is the account's
        | Settings.SecretKeySubmitted submission ->
            UICmd.ofAsyncEither KeyPasswords.resolve submission
                (fun resolved -> AccountKeyResolved (account, resolved))
                (fun error -> AccountKeyResolved (account, Error error.Message))
        // A key saved encrypted before keeps its key security byte; one saved as it is was
        // handled without encryption
        | Settings.ProtectSecretKey password ->
            match accountOf account model with
            | Some { SecretKey = Some secret; Encrypted = encrypted } ->
                let security = encrypted |> Option.map _.KeySecurity |> Option.defaultValue KeySecurity.Insecure
                UICmd.ofAsyncEither (KeyPasswords.encrypt password security) secret
                    (fun encrypted -> AccountKeyResolved (account, encrypted |> Result.map (fun encrypted -> secret, Some encrypted)))
                    (fun error -> AccountKeyResolved (account, Error error.Message))
            | _ ->
                Cmd.ofMsg (SettingsMsg (account, Settings.SecretKeyRefused "This account has no secret key here to protect."))
        | Settings.RemoveKeyPassword ->
            match accountOf account model with
            | Some { SecretKey = Some secret } ->
                Cmd.batch [
                    Cmd.ofMsg (SetAccountKey (account, Some secret, None))
                    Cmd.ofMsg (SetStatusMessage "Secret key saved without encryption")
                ]
            | _ -> Cmd.none
        | Settings.UnlockSecretKeyWith password ->
            match accountOf account model with
            | Some { SecretKey = None; Encrypted = Some encrypted } -> AppSessions.unlockWith (Some account) password [ account, encrypted ]
            // Unlocked meanwhile, by the unlock prompt
            | _ -> Cmd.ofMsg (SettingsMsg (account, Settings.SecretKeyAccepted))
        | Settings.SecretKeyForgotten ->
            Cmd.batch [
                Cmd.ofMsg (SetAccountKey (account, None, None))
                Cmd.ofMsg (SetStatusMessage "Secret key forgotten")
            ]
        | Settings.AccountRemovalConfirmed -> Cmd.ofMsg (RemoveAccount account)
        // The SettingsMsg branch of update keeps it, as it changes the model
        | Settings.ProofOfWorkChanged _ | Settings.NamesClientChanged _ | Settings.ApplicationsChanged _ | Settings.SaveSpamRules _ | Settings.ReloadSpamRules
        | Settings.ZapAmountsChanged _ -> Cmd.none
        | Settings.MediaServersChanged (tags, content, publishedAt) ->
            match accountOf account model with
            | Some { SecretKey = Some _ } ->
                // Ndk keeps what it publishes, and sends it to the relays that are not connected
                // yet once they are: the list is not lost when it is changed offline
                let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let notSent = Cmd.ofMsg (toMediaServers (MediaServers.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork account model
                Cmd.batch [
                    if bits > 0 then
                        Cmd.ofMsg (toMediaServers (MediaServers.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model account mediaServersWhat (ReplaceableList (Kind.BlossomServerList, tags, content, publishedAt)) bits enabledRelays notSent
                ]
            | _ ->
                Cmd.ofMsg (toMediaServers (MediaServers.DeliveryChanged "Not published: the account has no secret key here."))
        // Published as the media servers are: to the enabled relays too, connected or not
        | Settings.TagFeedChanged (tags, publishedAt) ->
            let shown = toTagFeeds account << TagFeeds.DeliveryChanged
            match accountOf account model with
            | Some { SecretKey = Some _ } ->
                let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let bits = accountProofOfWork account model
                Cmd.batch [
                    if bits > 0 then
                        Cmd.ofMsg (shown $"Computing its proof of work ({bits} bits) before publishing it…")
                    publish model account tagFeedWhat (ReplaceableList (Kind.InterestSet, tags, "", publishedAt)) bits enabledRelays
                        (Cmd.ofMsg (shown "Not published: there is no relay to send it to."))
                ]
            | _ -> Cmd.ofMsg (shown "Not published: the account has no secret key here.")
        // A deletion request of its set (NIP-09), and its Home no longer shows it
        | Settings.TagFeedDeleted (identifier, versions, deletedAt) ->
            let shown = toTagFeeds account << TagFeeds.DeliveryChanged
            let home =
                if Home.homeFeedOf account model.Home = Some identifier then Cmd.ofMsg (HomeMsg (Home.ChooseFeed (account, None)))
                else Cmd.none
            match accountOf account model with
            | Some { SecretKey = Some _ } ->
                let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                Cmd.batch [
                    home
                    publish model account tagFeedWhat (AddressDeletion ([ InterestSet.address account identifier ], versions, deletedAt)) (accountProofOfWork account model) enabledRelays
                        (Cmd.ofMsg (shown "Not deleted from the relays: there is no relay to send the request to."))
                ]
            | _ -> Cmd.batch [ home; Cmd.ofMsg (shown "Not deleted from the relays: the account has no secret key here.") ]
        | Settings.TagFeedChosen identifier -> Cmd.ofMsg (HomeMsg (Home.ChooseFeed (account, Some identifier)))
        | Settings.FollowListChanged (tags, content, publishedAt) ->
            match accountOf account model with
            | Some { PublicKey = account; SecretKey = Some _ } ->
                // To the enabled relays too, connected or not, as the list of media servers
                let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let notSent = Cmd.ofMsg (toFollows (Follows.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork account model
                Cmd.batch [
                    // The feed and the author pages go by the new list at once: Ndk does not pass
                    // on what is published from here
                    Cmd.ofMsg (NostrContactsReceived (account, FollowList.follows tags |> List.map _.Author))
                    if bits > 0 then
                        Cmd.ofMsg (toFollows (Follows.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model account followListWhat (ReplaceableList (Kind.Contacts, tags, content, publishedAt)) bits enabledRelays notSent
                ]
            | _ ->
                Cmd.ofMsg (toFollows (Follows.DeliveryChanged "Not published: the account has no secret key here."))
        | Settings.BroadcastFollowList ->
            match Some account with
            | Some account ->
                // The list as published, signed already: no key is needed to send it again
                let latest =
                    NdkClient.tryLatest Kind.Contacts account "" model.Ndk
                match latest, settings.Follows.List.PublishedAt with
                | Some event, Some shown when event.CreatedAt >= shown ->
                    let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                    let accountRelays =
                        NdkClient.tryUser account model.Ndk
                        |> Option.map (fun user -> user.Relays |> List.map (fun (uri, _) -> uri.OriginalString))
                        |> Option.defaultValue []
                    let notSent = Cmd.ofMsg (toFollows (Follows.DeliveryChanged "Not sent: there is no relay to send it to."))
                    publishEvent model followListWhat event (enabledRelays @ accountRelays) notSent
                | _ ->
                    Cmd.ofMsg (toFollows (Follows.DeliveryChanged "Not sent: the list shown is still being published. Broadcast it once it is."))
            | None -> Cmd.none
        | Settings.ProfileChanged (content, tags, publishedAt) ->
            match accountOf account model with
            | Some { PublicKey = account; SecretKey = Some _ } ->
                // To the enabled relays too, connected or not, as the lists
                let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let notSent = Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork account model
                Cmd.batch [
                    // The app draws the new profile at once: Ndk does not pass on what is published
                    // from here. As a stored one: Ndk downloads the pictures of the profiles relays
                    // send, not of this one, so the app has its picture downloaded.
                    match Thoth.Json.Net.Decode.fromString Profile.Decode.profile content with
                    | Ok profile -> Cmd.ofMsg (StoredProfileLoaded (account, profile))
                    | Error _ -> ()
                    if bits > 0 then
                        Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model account profileWhat (ReplaceableList (Kind.Metadata, tags, content, publishedAt)) bits enabledRelays notSent
                ]
            | _ ->
                Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged "Not published: the account has no secret key here."))
        | Settings.BroadcastProfile ->
            match Some account with
            | Some account ->
                // The profile as published, signed already: no key is needed to send it again
                let latest =
                    NdkClient.tryLatest Kind.Metadata account "" model.Ndk
                match latest, settings.ProfileEditor.Profile.PublishedAt with
                | Some event, Some shown when event.CreatedAt >= shown ->
                    let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                    let accountRelays =
                        NdkClient.tryUser account model.Ndk
                        |> Option.map (fun user -> user.Relays |> List.map (fun (uri, _) -> uri.OriginalString))
                        |> Option.defaultValue []
                    let notSent = Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged "Not sent: there is no relay to send it to."))
                    publishEvent model profileWhat event (enabledRelays @ accountRelays) notSent
                | _ ->
                    Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged "Not sent: the profile shown is still being published. Broadcast it once it is."))
            | None -> Cmd.none
        | Settings.UploadProfilePicture (field, id, media) ->
            uploadToMediaServers model account media (fun result ->
                toProfileEditor (ProfileEditor.PictureUploaded (field, id, result |> Result.map _.Url)))
        | Settings.OpenAuthor (author, opening) ->
            openFrom account SettingsPage (Feed.placed opening (Feed.ViewAuthor author))
        | Settings.Open feedMsg ->
            openFrom account SettingsPage feedMsg
        | Settings.ShowList (eventId, opening) ->
            showInHome account SettingsPage opening model Feed.ViewList eventId
        | Settings.Inspect (eventId, opening) ->
            inspectInHome account SettingsPage opening model eventId
        | Settings.InspectList (kind, opening) ->
            inspectAccountList account SettingsPage opening model kind
        | Settings.RelayListChanged (tags, content, publishedAt) ->
            match accountOf account model with
            | Some { PublicKey = account; SecretKey = Some _ } ->
                // To the shared relays, and to the relays of the list before and after the change:
                // a relay taken out learns of it too. Ndk connects the new ones and closes the others
                // once the list is published, as for a list a relay sends.
                let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let listed (tags: Tag list) = RelayList.relays tags |> List.map _.Url
                let relays = enabledRelays @ listed settings.AccountRelays.List.Tags @ listed tags
                let notSent = Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork account model
                Cmd.batch [
                    // The pages that show the account's relays go by the new list at once
                    Cmd.ofMsg (NostrRelayListReceived (account, listed tags))
                    if bits > 0 then
                        Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model account relayListWhat (ReplaceableList (Kind.RelayList, tags, content, publishedAt)) bits relays notSent
                ]
            | _ ->
                Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged "Not published: the account has no secret key here."))
        | Settings.MessageRelaysChanged (tags, content, publishedAt) ->
            match accountOf account model with
            | Some { PublicKey = account; SecretKey = Some _ } ->
                // To the shared relays and the account's write relays (publishEvent's outbox),
                // where others look for it, and to the relays of the list before and after
                let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let relays = enabledRelays @ RelayTagList.relays settings.MessageRelays @ PrivateMessage.Relays.relays tags
                let notSent = Cmd.ofMsg (toMessageRelays (RelayTagList.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork account model
                Cmd.batch [
                    // The account's gift wraps are asked of the new relays at once
                    Cmd.ofMsg (MessageRelaysListed (account, PrivateMessage.Relays.relays tags))
                    if bits > 0 then
                        Cmd.ofMsg (toMessageRelays (RelayTagList.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model account messageRelaysWhat (ReplaceableList (Kind.DirectMessageRelays, tags, content, publishedAt)) bits relays notSent
                ]
            | _ ->
                Cmd.ofMsg (toMessageRelays (RelayTagList.DeliveryChanged "Not published: the account has no secret key here."))
        | Settings.MuteListChanged change ->
            publishPrivateList model account Kind.MuteList muteListWhat (MuteEditor.DeliveryChanged >> toMutes) change
        | Settings.SearchRelaysChanged (tags, content, publishedAt) ->
            match accountOf account model with
            | Some { SecretKey = Some _ } ->
                // To the shared relays and the account's write relays (publishEvent's outbox),
                // where its other clients look for it
                let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let notSent = Cmd.ofMsg (toSearchRelays (RelayTagList.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork account model
                Cmd.batch [
                    if bits > 0 then
                        Cmd.ofMsg (toSearchRelays (RelayTagList.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model account searchRelaysWhat (ReplaceableList (Kind.SearchRelays, tags, content, publishedAt)) bits enabledRelays notSent
                ]
            | _ ->
                Cmd.ofMsg (toSearchRelays (RelayTagList.DeliveryChanged "Not published: the account has no secret key here."))
        | Settings.BroadcastRelayList ->
            match Some account with
            | Some account ->
                // The list as published, signed already: no key is needed to send it again
                let latest =
                    NdkClient.tryLatest Kind.RelayList account "" model.Ndk
                match latest, settings.AccountRelays.List.PublishedAt with
                | Some event, Some shown when event.CreatedAt >= shown ->
                    let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                    let listed = RelayList.relays event.Tags |> List.map _.Url
                    let notSent = Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged "Not sent: there is no relay to send it to."))
                    publishEvent model relayListWhat event (enabledRelays @ listed) notSent
                | _ ->
                    Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged "Not sent: the list shown is still being published. Broadcast it once it is."))
            | None -> Cmd.none

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | SettingsMsg (account, subMsg) ->
            match sessionOf account model with
            | Some session ->
                let newSettings, extMsg = Settings.update subMsg session.Settings
                let withSettings (model: Model) = withSession { session with Settings = newSettings } model
                match extMsg with
                // Kept for the account, and saved
                | Settings.ProofOfWorkChanged bits ->
                    let proofOfWork = ProofOfWork.withAccount account bits model.ProofOfWork
                    { withSettings model with ProofOfWork = proofOfWork },
                    saveSettings model.SettingsFile { savedSettingsOf model with ProofOfWork = proofOfWork }
                | Settings.NamesClientChanged withClient ->
                    let withoutClientTag = ClientTagChoice.withAccount account withClient model.WithoutClientTag
                    { withSettings model with WithoutClientTag = withoutClientTag },
                    saveSettings model.SettingsFile { savedSettingsOf model with WithoutClientTag = withoutClientTag }
                | _ ->
                    let cmd = handleSettingsExternal account model extMsg
                    let model = withSettings model
                    match subMsg with
                    // The account's page is read again as it shows
                    | Settings.SwitchTab Settings.AccountTab -> model, Cmd.batch [ cmd; accountPageDetails model ]
                    // Its tag feeds shown start again as their sets change (`AppFeeds.refreshTagFeeds`)
                    | Settings.TagFeedsMsg _ ->
                        let model, refreshed = AppFeeds.refreshTagFeeds account model
                        model, Cmd.batch [ cmd; refreshed ]
                    | _ -> model, cmd
            | None -> model, Cmd.none
        | AppSettingsMsg subMsg ->
            let newSettings, extMsg = Settings.update subMsg model.AppSettings
            let model = { model with AppSettings = newSettings }
            match extMsg with
            // Saved in config.json, the rest of which stays as it is; shown once saved
            | Settings.ApplicationsChanged apps ->
                match AppConfig.saveApplications (AppConfig.pathNextTo model.AccountsFile) apps with
                | Ok () ->
                    { model with Config = { model.Config with Applications = apps } },
                    Cmd.batch [
                        Cmd.ofMsg (AppSettingsMsg (Settings.ApplicationsMsg (Applications.Saved apps)))
                        // The feed's copy draws the events' menus
                        Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ApplicationsChanged apps))) ]
                | Error reason ->
                    model, Cmd.ofMsg (AppSettingsMsg (Settings.ApplicationsMsg (Applications.NotSaved reason)))
            // Written in spam-rules.cel, then applied: Ndk judges again what the rules hid before
            | Settings.SaveSpamRules text ->
                let path = SpamRulesFile.pathNextTo model.AccountsFile
                let answer =
                    match SpamRulesFile.save path text with
                    | Ok () ->
                        let loaded = SpamRulesFile.ofText NdkClient.spamRuleLanguage SpamRulesFile.shippedPath text None
                        NdkClient.setSpamRules loaded.Rules model.Ndk
                        SpamRulesEditor.Loaded (loaded.Text, loaded.Problems, loaded.Applied, loaded.Failure)
                    | Error reason -> SpamRulesEditor.NotSaved reason
                model, Cmd.ofMsg (AppSettingsMsg (Settings.SpamRulesMsg answer))
            // Read again, as changed elsewhere, and applied
            | Settings.ReloadSpamRules ->
                let loaded =
                    SpamRulesFile.load NdkClient.spamRuleLanguage SpamRulesFile.shippedPath (SpamRulesFile.pathNextTo model.AccountsFile)
                NdkClient.setSpamRules loaded.Rules model.Ndk
                model,
                Cmd.ofMsg (AppSettingsMsg (Settings.SpamRulesMsg (SpamRulesEditor.Loaded (loaded.Text, loaded.Problems, loaded.Applied, loaded.Failure))))
            // Saved, and the feed's copy draws the zap buttons
            | Settings.ZapAmountsChanged amounts ->
                model,
                Cmd.batch [
                    saveSettings model.SettingsFile (savedSettingsOf model)
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ZapAmountsChanged amounts))) ]
            | _ -> model, handleAppSettingsExternal model extMsg
        | _ -> model, Cmd.none
