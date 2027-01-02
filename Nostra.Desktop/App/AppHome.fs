namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// What Home's columns and compose box ask of the app (`Home.ExternalMsg`): publishing,
/// following, loading a picture, watching a page; and the notes the cards ask for
module AppHome =
    open NostrService
    open global.Elmish
    open App
    open AppPublishing
    open AppNoteLists

    /// A picture for the image viewer, as Settings > Content says: downloaded at its own size, and
    /// kept on disk when full-size pictures are cached; or else the copy the note shows
    let private loadViewerPicture (pictures: PictureSettings) (url: string) = async {
        // Large pictures take a while to decode: not on the UI thread
        do! Async.SwitchToThreadPool ()
        let download () = async {
            let! downloaded = downloadPicture url
            return downloaded, downloaded |> Result.bind ImageViewer.decode
        }
        match pictures.FullSizePictures with
        | DoNotDisplay ->
            // The picture loader's, at most 1024 pixels on a side, which the note loaded already
            let source = PictureSource.ofChoice pictures.NotePictures PictureCache.notes url
            let! bitmap = AsyncImageLoader.ImageLoader.AsyncImageLoader.ProvideImageAsync source |> Async.AwaitTask
            return
                match bitmap with
                | null -> Error "it could not be downloaded"
                | bitmap -> Ok bitmap
        | Display ->
            let! _, picture = download ()
            return picture
        | DisplayAndCache ->
            let folder = PictureCache.folderOf PictureCache.fullSize
            // A file that is not a picture the app can show is downloaded again
            match PictureCache.tryRead folder url |> Option.map ImageViewer.decode with
            | Some (Ok bitmap) -> return Ok bitmap
            | _ ->
                let! downloaded, picture = download ()
                match downloaded, picture with
                | Ok bytes, Ok _ -> PictureCache.write folder url bytes
                | _ -> ()
                return picture
    }

    let rec handleHomeExternal (model: Model) (extMsg: Home.ExternalMsg) =
        match extMsg with
        | Home.NoOp -> Cmd.none
        | Home.Batch extMsgs -> extMsgs |> List.map (handleHomeExternal model) |> Cmd.batch
        // Saved in settings.json: the app starts with it. `model` is Home's before the change.
        | Home.HomeFeedChosen (account, identifier) ->
            let hex = AuthorId.toHex account
            let homeFeeds =
                match identifier with
                | Some identifier -> model.Home.HomeFeeds |> Map.add hex identifier
                | None -> model.Home.HomeFeeds |> Map.remove hex
            saveSettings model.SettingsFile { savedSettingsOf model with HomeFeeds = homeFeeds }
        // The account's Settings > Follows holds its list: it changes it and App publishes it. A
        // new follow names a relay they write to, where to find them (NIP-02).
        | Home.ChangeFollow (account, author, true) ->
            Cmd.ofMsg (toFollows account (Follows.Follow (author, writeRelaysOf (Some author) model |> List.tryHead)))
        | Home.ChangeFollow (account, author, false) ->
            Cmd.ofMsg (toFollows account (Follows.Unfollow author))
        // Its Settings > Muted holds its mute list, and its Bookmarks page its bookmarks: they
        // change them and App publishes them
        | Home.ChangeMute (account, item, true) -> Cmd.ofMsg (toMutes account (MuteEditor.Mute item))
        | Home.ChangeMute (account, item, false) -> Cmd.ofMsg (toMutes account (MuteEditor.Unmute item))
        | Home.ChangeBookmark (account, note, bookmarked) -> Cmd.ofMsg (BookmarksMsg (account, Bookmarks.Change (note, bookmarked)))
        // Its Settings > Relays holds its relay list, as it holds its follow list
        | Home.ChangeAccountRelay (account, url, true) ->
            Cmd.ofMsg (toAccountRelays account (AccountRelays.Add url))
        | Home.ChangeAccountRelay (account, url, false) ->
            Cmd.ofMsg (toAccountRelays account (AccountRelays.Remove url))
        | Home.AuthorRelayHints (author, relays) -> Cmd.ofMsg (AuthorRelayHintsFound (author, relays))
        | Home.WatchAuthor (column, author) -> Cmd.ofMsg (AuthorShown (column, author))
        | Home.WatchRelay relay -> Cmd.ofMsg (RelayShown relay)
        | Home.UnwatchAuthor column -> Cmd.ofMsg (AuthorClosed column)
        | Home.MessageTo (account, author) -> Cmd.ofMsg (WriteTo (account, author))
        | Home.RequestProfile author ->
            match storedProfile author model with
            | Some profile ->
                Cmd.ofMsg (StoredProfileLoaded (author, profile))
            | None ->
                Cmd.ofMsg (QueueProfileFetches [author])
        // Articles quoted by their address (an naddr), for the feed's cache, which draws them
        | Home.RequestArticles articles ->
            let addressed = articles |> List.map (fun (author, identifier, relays) -> Event.address Kind.Article author identifier, relays)
            cacheArticles fetchQuotedArticles addressed model
        | Home.RequestEvents notes ->
            // Notes Ndk holds are shown directly; only the others are fetched
            let eventIds = notes |> List.map (fun (eventId, _, _) -> eventId)
            let storedNotes =
                if eventIds.IsEmpty then []
                else NdkClient.query [ Filter.all |> Filter.ids eventIds ] model.Ndk |> List.filter isQuotable
            let storedIds = storedNotes |> List.map (fun event -> EventId.toBytes event.Id) |> Set.ofList
            let missing = notes |> List.filter (fun (eventId, _, _) -> not (storedIds.Contains (EventId.toBytes eventId)))
            Cmd.batch [
                if not missing.IsEmpty then
                    Cmd.ofMsg (QueueNoteFetches missing)
                for event in storedNotes do
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventReceived (toFeedEvent [] event))))
            ]
        | Home.PublishNote (account, content, media, proofOfWork) ->
            let restoreDraft = Cmd.ofMsg (HomeMsg (Home.ComposeMsg (Compose.RestoreDraft (account, content, None, media, proofOfWork))))
            let bits = proofOfWork |> Option.defaultValue (accountProofOfWork account model)
            publish model account "Note" (NewNote (content, media)) bits [] restoreDraft
        | Home.PublishReply (account, parent, content, media, proofOfWork) ->
            let restoreDraft = Cmd.ofMsg (HomeMsg (Home.ComposeMsg (Compose.RestoreDraft (account, content, Some parent, media, proofOfWork))))
            let bits = proofOfWork |> Option.defaultValue (accountProofOfWork account model)
            match NdkClient.tryEvent parent.Id model.Ndk with
            | Some parentEvent ->
                // The reply also goes where the parent was seen, so it is found next to it. To
                // anything but a text note it is a comment (NIP-22).
                let relayHint = parent.Relays |> List.tryHead |> Option.defaultValue ""
                let what = if parentEvent.Kind = Kind.Text then "Reply" else "Comment"
                publish model account what (Reply (parentEvent, relayHint, content, media)) bits parent.Relays restoreDraft
            | None ->
                let what = (Feed.replyName parent).ToLowerInvariant()
                Cmd.batch [ restoreDraft; Cmd.ofMsg (SetStatusMessage $"Cannot {what}: the note is not available anymore") ]
        // The compose box edits the article as published, in its newest version: the card may show
        // an older one, and Ndk holds the HTML its text had, which the card leaves out
        | Home.EditArticle (account, note) ->
            let published =
                note.Article
                |> Option.bind (fun article -> NdkClient.tryLatest Kind.Article note.Author article.Identifier model.Ndk)
                |> Option.orElse (NdkClient.tryEvent note.Id model.Ndk)
            match published with
            | Some article -> Cmd.ofMsg (HomeMsg (Home.ComposeMsg (Compose.EditArticle (account, article))))
            | None -> Cmd.ofMsg (SetStatusMessage "Cannot edit: the article is not available anymore")
        | Home.PublishArticleEdit (account, edit, content, media, proofOfWork) ->
            let restoreEdit = Cmd.ofMsg (HomeMsg (Home.ComposeMsg (Compose.RestoreEdit (account, edit, content, media, proofOfWork))))
            let bits = proofOfWork |> Option.defaultValue (accountProofOfWork account model)
            publish model account "Article" (ArticleEdit (edit.Original, content, edit.Title, edit.Summary, edit.Image, media)) bits [] restoreEdit
        | Home.UploadMedia (account, id, media) ->
            uploadToMediaServers model account media (fun result -> HomeMsg (Home.ComposeMsg (Compose.MediaUploaded (id, result))))
        | Home.React (account, note, content, emojiPicture, replacing) ->
            match NdkClient.tryEvent note.Id model.Ndk with
            | Some noteEvent ->
                let bits = accountProofOfWork account model
                let relayHint = note.Relays |> List.tryHead |> Option.defaultValue ""
                Cmd.batch [
                    if not replacing.IsEmpty then deleteReactions model account replacing
                    // Also where the note was seen, as a reply; Ndk adds its author's read relays
                    publish model account "Reaction" (NostrService.Reaction (noteEvent, relayHint, content, emojiPicture)) bits note.Relays Cmd.none
                ]
            | None ->
                Cmd.ofMsg (SetStatusMessage "Cannot react: the note is not available anymore")
        | Home.Unreact (account, reactions) ->
            deleteReactions model account reactions
        | Home.Repost (account, note) ->
            match NdkClient.tryEvent note.Id model.Ndk with
            | Some noteEvent ->
                let relayHint = note.Relays |> List.tryHead |> Option.defaultValue ""
                publish model account "Repost" (NostrService.Repost (noteEvent, relayHint)) (accountProofOfWork account model) [] Cmd.none
            | None ->
                Cmd.ofMsg (SetStatusMessage "Cannot repost: the note is not available anymore")
        | Home.StopMining id ->
            // Its PublicationMined takes it away
            model.Mining
            |> List.tryFind (fun work -> work.Id = id)
            |> Option.iter (fun work -> work.Cancellation.Cancel())
            Cmd.none
        | Home.PrepareReply (account, parent) ->
            // The reply reaches the people it tags through their read relays: the relay lists
            // Ndk does not hold yet are fetched while it is written
            match NdkClient.tryEvent parent.Id model.Ndk with
            | Some parentEvent ->
                parentEvent.PubKey :: Tag.findAuthors parentEvent.Tags
                |> List.distinctBy AuthorId.toBytes
                |> List.filter (fun author ->
                    NdkClient.tryUser author model.Ndk |> Option.forall (fun user -> user.Relays.IsEmpty))
                |> fetchRelayLists model.Ndk (Some account)
            | None -> ()
            Cmd.none
        | Home.WatchThread (column, note) -> Cmd.ofMsg (ThreadShown (column, note))
        | Home.UnwatchThread column -> Cmd.ofMsg (ThreadClosed column)
        | Home.WatchEventInfo note -> Cmd.ofMsg (EventInfoShown note)
        // Ndk holds every event a relay sent that the spam filter let through. It opens where it
        // was asked for.
        | Home.InspectEvent (placement, eventId) ->
            match NdkClient.tryEvent eventId model.Ndk with
            | Some event ->
                let shown = NostrService.toFeedEvent (NdkClient.seenOn eventId model.Ndk) event
                Cmd.ofMsg (HomeMsg (Home.feedMsgAt placement (Feed.ViewEventInfo shown)))
            | None -> Cmd.none
        | Home.ShowList (placement, eventId) ->
            match NdkClient.tryEvent eventId model.Ndk with
            | Some event ->
                let shown = NostrService.toFeedEvent (NdkClient.seenOn eventId model.Ndk) event
                Cmd.ofMsg (HomeMsg (Home.feedMsgAt placement (Feed.ViewList shown)))
            | None -> Cmd.none
        | Home.UnwatchEventInfo -> Cmd.ofMsg EventInfoClosed
        | Home.LoadNotes (column, source, until) -> Cmd.ofMsg (NotesWanted (column, source, until))
        | Home.UnwatchNotes column -> Cmd.ofMsg (NotesClosed column)
        // Signed as the account. Its receipt is asked for where the author, the account, the
        // note's relays and the app's see it: the note's counts and its thread ask there, and
        // the dialog learns from it that it was paid. The answer names the dialog's id.
        | Home.AskZapInvoice zap ->
            let answer result = HomeMsg (Home.ZapMsg (ZapDialog.InvoiceReceived (zap.Id, result)))
            let payee = ZapTarget.payee zap.Target
            let target =
                match zap.Target with
                | ZapNote note -> NdkClient.tryEvent note.Id model.Ndk |> Option.map Nostra.Zap.ZappedEvent
                | ZapProfile author -> Some (Nostra.Zap.ZappedProfile author)
            match secretOf zap.Account model, target with
            | None, _ -> Cmd.ofMsg (answer (Error "the account cannot sign the zap here"))
            | _, None -> Cmd.ofMsg (answer (Error "the note is not available anymore"))
            | Some secret, Some target ->
                // Where the payee's server publishes the receipt: where the payee and the account
                // read, where the note was seen, the shared relays
                let relays =
                    readRelaysOf payee model @ readRelaysOf zap.Account model
                    @ (match zap.Target with ZapNote note -> note.Relays | ZapProfile _ -> [])
                    @ (model.AppSettings.Relays.Relays |> List.map _.Url)
                    |> List.filter (fun url -> url.StartsWith "wss://" || url.StartsWith "ws://")
                    |> List.distinctBy RelayInformation.normalizeUrl
                    |> List.truncate 10
                // From a minute before, as clocks differ
                subscribeZapReceipts model.Ndk zap.Account zap.Id relays payee (DateTime.UtcNow.AddMinutes -1.0)
                UICmd.ofAsyncEither (fun () -> zapInvoice secret zap.Privacy zap.Lightning target zap.Sats relays) () answer (fun error -> answer (Error error.Message))
        | Home.ZapClosed id ->
            NdkClient.unsubscribe (zapReceiptsSubscription id) model.Ndk
            Cmd.none
        | Home.LoadPicture url ->
            UICmd.ofAsyncPerform (loadViewerPicture model.AppSettings.Pictures) url (fun picture ->
                HomeMsg (Home.ImageMsg (ImageViewer.PictureLoaded (url, picture))))
        | Home.RequestUrlPreview url ->
            match dispatchRef with
            | Some dispatch ->
                async {
                    let! result = fetchUrlPreview url
                    let preview =
                        match result with
                        | WebPreview data ->
                            NoteContent.PreviewLoaded {
                                Image = data.Image
                                Title = data.Title
                                Description = data.Description
                                SiteName = data.SiteName
                            }
                        | TweetPreview data ->
                            NoteContent.TweetPreviewLoaded {
                                AuthorName = data.AuthorName
                                AuthorHandle = data.AuthorHandle
                                Content = data.Content
                                Date = data.Date
                                Media = data.Media
                            }
                        | NoPreview ->
                            NoteContent.PreviewNotAvailable
                    dispatch (HomeMsg (Home.FeedMsg (Feed.UrlPreviewReceivedFull (url, preview))))
                } |> Async.Start
            | None -> ()
            Cmd.none

    /// An event Ndk holds, shown in a column of Home's where `opening` says from `from`'s (see `openFrom`): `show` gives the feed
    /// message that opens it, as Event Info or as a list. Nothing happens for an event Ndk does
    /// not hold.
    let showInHome (account: AuthorId) (from: AppPage) (opening: Opening) (model: Model) (show: FeedEvent -> Feed.Msg) (eventId: EventId) =
        match NdkClient.tryEvent eventId model.Ndk with
        | Some event -> openFrom account from (Feed.placed opening (show (toFeedEvent (NdkClient.seenOn eventId model.Ndk) event)))
        | None -> Cmd.none

    /// An event Ndk holds, shown in Event Info, a column of Home's
    let inspectInHome (account: AuthorId) (from: AppPage) (opening: Opening) (model: Model) (eventId: EventId) =
        showInHome account from opening model Feed.ViewEventInfo eventId

    /// The newest event of a kind of the account's that Ndk holds (one of its lists), shown in
    /// Event Info: published from here or by a relay
    let inspectAccountList (account: AuthorId) (from: AppPage) (opening: Opening) (model: Model) (kind: Kind) =
        match Some account with
        | Some account ->
            NdkClient.tryLatest kind account "" model.Ndk
            |> Option.map (fun event -> inspectInHome account from opening model event.Id)
            |> Option.defaultValue Cmd.none
        | None -> Cmd.none

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | HomeMsg subMsg ->
            let newHome, extMsg = Home.update subMsg model.Home
            let cmd = handleHomeExternal model extMsg
            { model with Home = newHome }, cmd
        // Its columns close first, and what they asked of the relays, then its session
        | RemoveAccount account when isAccount account model ->
            let left = model.Navigation.Accounts |> List.map _.PublicKey |> List.filter (AuthorId.equals account >> not)
            let newHome, extMsg = Home.update (Home.AccountRemoved (account, left)) model.Home
            let homeCmd = handleHomeExternal model extMsg
            let model, sessionCmd = AppSessions.closeSession account { model with Home = newHome }
            model, Cmd.batch [ homeCmd; sessionCmd ]
        | NostrEventReceived (owner, event) ->
            let statsCmd = Cmd.ofMsg (UpdateStats (fun s -> { s with EventsReceived = s.EventsReceived + 1 }))
            // To the feeds that list its author (Ndk has already stored the event)
            let newHome, extMsg = Home.update (Home.FeedMsg (Feed.EventReceived event)) model.Home
            let cmd = handleHomeExternal model extMsg
            { model with Home = newHome }, Cmd.batch [cmd; statsCmd]
        | QueueNoteFetches notes ->
            // Relays limit how many subscriptions a client keeps open, and the notes shown at
            // startup ask for theirs all at once: requests that come close together share one
            let fetchSoon =
                if model.NotesToFetch.IsEmpty then
                    UICmd.ofAsyncPerform (fun () -> Async.Sleep 300) () (fun () -> FetchQueuedNotes)
                else
                    Cmd.none
            { model with NotesToFetch = model.NotesToFetch @ notes }, fetchSoon
        | FetchQueuedNotes ->
            fetchEvents model.Ndk (cacheOwner model) model.NotesToFetch
            { model with NotesToFetch = [] }, Cmd.none
        | _ -> model, Cmd.none
