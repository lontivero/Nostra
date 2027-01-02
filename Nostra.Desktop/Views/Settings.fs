namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Nostra
open Nostra.Desktop.Common
open Styles

module Settings =

    /// The tabs, in the order they are shown: an account's Settings has Account, Relays (its
    /// lists of relays), Follows, Muted, Media and Publishing; the app's settings Relays (the
    /// shared relays), Spam, Content, Zaps and Appearance (`Scope`)
    type SettingsTab =
        | AccountTab
        | RelaysTab
        | FollowsTab
        | MutesTab
        | SpamTab
        | MediaTab
        | FeedsTab
        | PublishingTab
        | ContentTab
        | ZapsTab
        | AppearanceTab

    /// Whose settings a column shows: an account's, or the app's, the same for every account
    type Scope =
        | AccountSettings
        | AppSettings

    module Scope =
        let tabs = function
            | AccountSettings -> [ AccountTab, "Account"; RelaysTab, "Relays"; FollowsTab, "Follows"; FeedsTab, "Feeds"; MutesTab, "Muted"; MediaTab, "Media"; PublishingTab, "Publishing" ]
            | AppSettings -> [ RelaysTab, "Relays"; SpamTab, "Spam"; ContentTab, "Content"; ZapsTab, "Zaps"; AppearanceTab, "Appearance" ]

    type Model = {
        CurrentTab: SettingsTab
        // The shared relays: the app's own, the same for every account
        Relays: Relays.Model
        // The account's relays, published as its kind 10002 event
        AccountRelays: AccountRelays.Model
        // The relays the account receives private messages on, published as its kind 10050 event
        MessageRelays: RelayTagList.Model
        // The relays the account searches on (NIP-50), published as its kind 10007 event
        SearchRelays: RelayTagList.Model
        // The account's Blossom servers, published as its kind 10063 event
        MediaServers: MediaServers.Model
        // The account's tag feeds, each published as its kind 30015 event (NIP-51 interest sets)
        TagFeeds: TagFeeds.Model
        // The accounts the account follows, published as its kind 3 event
        Follows: Follows.Model
        // What the account does not want to see, published as its kind 10000 event, partly private
        Mutes: MuteEditor.Model
        // The account's profile, published as its kind 0 event, edited on the Account tab
        ProfileEditor: ProfileEditor.Model
        // The nsec or ncryptsec being typed. An nsec is cleared as soon as it is submitted, an
        // ncryptsec once its password opened it.
        SecretKeyInput: string
        // The passwords typed in the secret key's card: beside the key typed (`KeyPasswords.wanted`),
        // a new one twice (Protect with a password, Change password), or the one that unlocks it.
        // Cleared as soon as they are submitted.
        KeyPassword: string
        KeyPasswordAgain: string
        // Whether the boxes for a new password show (Protect with a password, Change password)
        SettingPassword: bool
        // What App is doing with the key, off the UI thread ("Encrypting the key…"): its buttons
        // wait for the answer (`SecretKeyAccepted`, `SecretKeyRefused`)
        KeyWork: string option
        // Why the last key or password submitted was not taken. Whether the account has a key is
        // the account's, not the tab's.
        KeyRefusal: string option
        // Whether the secret key is shown. It is hidden again when the tab or the account changes.
        ShowSecretKey: bool
        // Whether the Remove account card asks to confirm, until the tab or the account changes
        ConfirmingRemoval: bool
        // Which pictures are shown, and kept on disk. App saves them in the settings file.
        Pictures: PictureSettings
        // The spam rules (spam-rules.cel), which App writes and applies
        SpamRules: SpamRulesEditor.Model
        // What events open with (Settings > Content), which App saves in config.json
        Applications: Applications.Model
        // The amounts a note's zap button offers, in sats (App settings > Zaps), which App saves
        // in the settings file; and the amount being typed, to add
        ZapAmounts: int64 list
        ZapAmountInput: string
        // The bits of proof of work (NIP-13) the account shown gives the events it publishes. App
        // sets it for each account, and saves it in the settings file.
        ProofOfWork: int
        // Whether the events of the account shown say they were published with the app (NIP-89's
        // "client" tag). App sets it for each account, and saves it in the settings file.
        NamesClient: bool
        // The account's own page, as an author's page shows it (Author.fs), which the Account tab
        // shows with its secret key. App sets it when it shows the account. None without one.
        Profile: Author.Model option
    }

    type Msg =
        | SwitchTab of SettingsTab
        | RelaysMsg of Relays.Msg
        | AccountRelaysMsg of AccountRelays.Msg
        | MessageRelaysMsg of RelayTagList.Msg
        | SearchRelaysMsg of RelayTagList.Msg
        | MediaServersMsg of MediaServers.Msg
        | TagFeedsMsg of TagFeeds.Msg
        | FollowsMsg of Follows.Msg
        | MutesMsg of MuteEditor.Msg
        | ProfileEditorMsg of ProfileEditor.Msg
        | UpdateSecretKeyInput of string
        | UpdateKeyPassword of string
        | UpdateKeyPasswordAgain of string
        | SubmitSecretKey
        | ForgetSecretKey
        | ToggleSecretKey
        // The boxes for a new password show, or no longer
        | TogglePasswordForm
        // The new password, typed twice, is to encrypt the key with
        | SavePassword
        // The key is to be saved as it is, without its password
        | RemovePassword
        // The password typed is to unlock the key
        | UnlockSecretKey
        // The app's answer to a submitted key or password
        | SecretKeyAccepted
        | SecretKeyRefused of reason: string
        // Remove account: it asks to confirm, or no longer; or it is confirmed
        | ToggleRemoval
        | ConfirmRemoval
        | ChoosePicture of PictureKind * PictureChoice
        | SetProofOfWork of bits: int
        | SetNamesClient of bool
        | UpdateZapAmountInput of string
        // The amount typed is added to the zap button's
        | AddZapAmount
        | RemoveZapAmount of sats: int64
        // The zap button offers the amounts it offered at first again
        | RestoreZapAmounts
        | ApplicationsMsg of Applications.Msg
        | SpamRulesMsg of SpamRulesEditor.Msg
        | ProfileMsg of Author.Msg
        // What the account's page opens: a relay's page, an event's info, its notes...
        | ProfileFeedMsg of Feed.Msg

    type ExternalMsg =
        | NoOp
        | ConnectToRelay of string
        | DisconnectFromRelay of string
        // A relay was clicked: its page is wanted, in Home, where `Opening` says
        | OpenRelay of string * Opening
        // A secret key typed for the account: App resolves it (an nsec to encrypt with its
        // password, an ncryptsec to open with its) and answers `SecretKeyAccepted` or `SecretKeyRefused`
        | SecretKeySubmitted of KeyPasswords.Submission
        // The account's key is to be saved encrypted with this password (NIP-49), as App answers
        | ProtectSecretKey of password: string
        // The account's key is to be saved as it is, without its password
        | RemoveKeyPassword
        // The account's key, saved encrypted, is to be opened with this password, as App answers
        | UnlockSecretKeyWith of password: string
        | SecretKeyForgotten
        // The account is to be removed from the app, with its secret key
        | AccountRemovalConfirmed
        | PicturesChanged of PictureSettings
        // The applications events open with changed: App saves them in config.json
        | ApplicationsChanged of ExternalApp list
        // The spam rules were edited: App writes them in spam-rules.cel and applies them
        | SaveSpamRules of string
        // App reads spam-rules.cel again and applies it
        | ReloadSpamRules
        // The account shown wants this many bits of proof of work in its events
        | ProofOfWorkChanged of bits: int
        // The account shown wants its events to say they were published with the app, or not
        | NamesClientChanged of bool
        // The amounts a note's zap button offers changed: App saves them and gives them to the feed
        | ZapAmountsChanged of int64 list
        // The account's media servers changed: App publishes the list
        | MediaServersChanged of tags: Tag list * content: string * publishedAt: System.DateTime
        // One of the account's tag feeds was created or changed: App publishes its set
        | TagFeedChanged of tags: Tag list * publishedAt: System.DateTime
        // One was deleted: App publishes a deletion request of its set, and Home stops showing it
        | TagFeedDeleted of identifier: string * versions: EventId list * deletedAt: System.DateTime
        // The account's Home is to show one of its tag feeds ("Show")
        | TagFeedChosen of identifier: string
        // The account's follow list changed: App publishes it
        | FollowListChanged of Tag list * content: string * publishedAt: System.DateTime
        // App sends the account's follow list again, as published
        | BroadcastFollowList
        // The account's mute list changed: App encrypts its private items and publishes it
        | MuteListChanged of PrivateList.Change
        // The account's relay list changed: App publishes it
        | RelayListChanged of Tag list * content: string * publishedAt: System.DateTime
        // App sends the account's relay list again, as published
        | BroadcastRelayList
        // The relays the account receives private messages on changed: App publishes the list
        | MessageRelaysChanged of Tag list * content: string * publishedAt: System.DateTime
        // The relays the account searches on changed: App publishes the list
        | SearchRelaysChanged of Tag list * content: string * publishedAt: System.DateTime
        // The account's profile changed: App publishes it
        | ProfileChanged of content: string * Tag list * publishedAt: System.DateTime
        // App sends the account's profile again, as published
        | BroadcastProfile
        // App uploads a file for the profile's picture or banner to the account's media servers
        | UploadProfilePicture of ProfileEditor.Field * id: int * ClipboardMedia.Media
        // An author was clicked: their page is wanted, in Home, where `Opening` says
        | OpenAuthor of AuthorId * Opening
        // What a feed message opens, in Home: an author's page, a relay's, a list of notes (in place
        // of Settings, or right of it: `Feed.OpenRight`)
        | Open of Feed.Msg
        // An event Ndk holds is to be shown in Event Info, in Home
        | Inspect of EventId * Opening
        // A list Ndk holds is to be shown as it reads, in Home (ListPage.fs)
        | ShowList of EventId * Opening
        // The newest of the account's events of a kind (one of its lists) is to be shown in Event Info
        | InspectList of Kind * Opening

    let init (pictures: PictureSettings) (sharedRelays: string list) (apps: ExternalApp list) (spamRules: SpamRulesEditor.Model) = {
        CurrentTab = AccountTab
        Relays = Relays.init sharedRelays
        AccountRelays = AccountRelays.init ()
        MessageRelays = RelayTagList.init ()
        SearchRelays = RelayTagList.init ()
        MediaServers = MediaServers.init ()
        TagFeeds = TagFeeds.init ()
        Follows = Follows.init ()
        Mutes = MuteEditor.init ()
        ProfileEditor = ProfileEditor.init ()
        SecretKeyInput = ""
        KeyPassword = ""
        KeyPasswordAgain = ""
        SettingPassword = false
        KeyWork = None
        KeyRefusal = None
        ShowSecretKey = false
        ConfirmingRemoval = false
        Pictures = pictures
        Applications = Applications.init apps
        ZapAmounts = ZapAmounts.defaults
        ZapAmountInput = ""
        SpamRules = spamRules
        ProofOfWork = 0
        NamesClient = true
        Profile = None
    }

    /// The tab for another account: what was typed or refused for the previous one is dropped, and
    /// so are its lists of relays (its own, for messages and for search), media servers, follows and mutes, its profile, its proof of work, whether its events name the app and its page, which App sets when it shows the account
    let forAnotherAccount (model: Model) =
        { model with
            SecretKeyInput = ""
            KeyPassword = ""
            KeyPasswordAgain = ""
            SettingPassword = false
            KeyWork = None
            KeyRefusal = None
            ShowSecretKey = false
            ConfirmingRemoval = false
            MediaServers = MediaServers.init ()
            TagFeeds = TagFeeds.init ()
            Follows = Follows.init ()
            Mutes = MuteEditor.init ()
            ProfileEditor = ProfileEditor.init ()
            AccountRelays = AccountRelays.init ()
            MessageRelays = RelayTagList.init ()
            SearchRelays = RelayTagList.init ()
            ProofOfWork = 0
            NamesClient = true
            Profile = None }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        // The passwords typed are not left in a tab that is not shown
        | SwitchTab tab ->
            { model with
                CurrentTab = tab; ShowSecretKey = false; KeyPassword = ""; KeyPasswordAgain = ""; SettingPassword = false
                ConfirmingRemoval = false; TagFeeds = { model.TagFeeds with Confirming = None } }, NoOp

        | ToggleRemoval ->
            { model with ConfirmingRemoval = not model.ConfirmingRemoval }, NoOp
        // Asked to confirm first: a click alone removes nothing
        | ConfirmRemoval when not model.ConfirmingRemoval -> model, NoOp
        | ConfirmRemoval ->
            { model with ConfirmingRemoval = false; ShowSecretKey = false }, AccountRemovalConfirmed

        | ToggleSecretKey ->
            { model with ShowSecretKey = not model.ShowSecretKey }, NoOp

        | UpdateSecretKeyInput text ->
            { model with SecretKeyInput = text }, NoOp

        | UpdateKeyPassword text ->
            { model with KeyPassword = text }, NoOp

        | UpdateKeyPasswordAgain text ->
            { model with KeyPasswordAgain = text }, NoOp

        | SubmitSecretKey when model.KeyWork.IsSome -> model, NoOp
        | SubmitSecretKey ->
            let typed = TypedKey.read model.SecretKeyInput
            // An nsec does not stay on screen; an ncryptsec stays until its password opens it
            let input = match typed with TypedKey.Encrypted (Ok _) -> model.SecretKeyInput | _ -> ""
            let cleared = { model with SecretKeyInput = input; KeyPassword = ""; KeyPasswordAgain = "" }
            match KeyPasswords.submission typed model.KeyPassword model.KeyPasswordAgain with
            | Ok submission ->
                let work =
                    match submission with
                    | KeyPasswords.Plain _ -> None
                    | KeyPasswords.ToEncrypt _ -> Some "Encrypting the key…"
                    | KeyPasswords.ToOpen _ -> Some "Opening the key…"
                { cleared with KeyRefusal = None; KeyWork = work }, SecretKeySubmitted submission
            | Error reason -> { cleared with KeyRefusal = Some reason }, NoOp

        | TogglePasswordForm ->
            { model with SettingPassword = not model.SettingPassword; KeyPassword = ""; KeyPasswordAgain = ""; KeyRefusal = None }, NoOp

        | SavePassword when model.KeyWork.IsSome -> model, NoOp
        | SavePassword ->
            let cleared = { model with KeyPassword = ""; KeyPasswordAgain = "" }
            match KeyPasswords.newPassword model.KeyPassword model.KeyPasswordAgain with
            | Ok password -> { cleared with KeyRefusal = None; KeyWork = Some "Encrypting the key…" }, ProtectSecretKey password
            | Error reason -> { cleared with KeyRefusal = Some reason }, NoOp

        | RemovePassword when model.KeyWork.IsSome -> model, NoOp
        | RemovePassword ->
            { model with KeyRefusal = None; SettingPassword = false }, RemoveKeyPassword

        | UnlockSecretKey when model.KeyWork.IsSome || model.KeyPassword = "" -> model, NoOp
        | UnlockSecretKey ->
            { model with KeyPassword = ""; KeyRefusal = None; KeyWork = Some "Opening the key…" }, UnlockSecretKeyWith model.KeyPassword

        | ForgetSecretKey ->
            { model with KeyRefusal = None; ShowSecretKey = false; SettingPassword = false }, SecretKeyForgotten

        | SecretKeyAccepted ->
            { model with KeyRefusal = None; KeyWork = None; SecretKeyInput = ""; SettingPassword = false }, NoOp

        | ChoosePicture (kind, choice) ->
            let pictures = PictureSettings.withChoice kind choice model.Pictures
            if pictures = model.Pictures then model, NoOp
            else { model with Pictures = pictures }, PicturesChanged pictures

        | SetProofOfWork bits ->
            let bits = ProofOfWork.clamp bits
            if bits = model.ProofOfWork then model, NoOp
            else { model with ProofOfWork = bits }, ProofOfWorkChanged bits

        | SetNamesClient namesClient ->
            if namesClient = model.NamesClient then model, NoOp
            else { model with NamesClient = namesClient }, NamesClientChanged namesClient

        | UpdateZapAmountInput text ->
            { model with ZapAmountInput = text }, NoOp

        | AddZapAmount ->
            match ZapAmounts.parse model.ZapAmountInput with
            | Some sats when not (List.contains sats model.ZapAmounts) && model.ZapAmounts.Length < ZapAmounts.maxCount ->
                let amounts = ZapAmounts.normalize (sats :: model.ZapAmounts)
                { model with ZapAmounts = amounts; ZapAmountInput = "" }, ZapAmountsChanged amounts
            // Offered already
            | Some sats when List.contains sats model.ZapAmounts -> { model with ZapAmountInput = "" }, NoOp
            | _ -> model, NoOp

        // The button keeps one at least
        | RemoveZapAmount sats ->
            let amounts = model.ZapAmounts |> List.filter ((<>) sats)
            if amounts.IsEmpty || amounts.Length = model.ZapAmounts.Length then model, NoOp
            else { model with ZapAmounts = amounts }, ZapAmountsChanged amounts

        | RestoreZapAmounts ->
            if model.ZapAmounts = ZapAmounts.defaults then model, NoOp
            else { model with ZapAmounts = ZapAmounts.defaults }, ZapAmountsChanged ZapAmounts.defaults

        | ApplicationsMsg subMsg ->
            let apps, extMsg = Applications.update subMsg model.Applications
            let externalMsg =
                match extMsg with
                | Applications.NoOp -> NoOp
                | Applications.Save list -> ApplicationsChanged list
            { model with Applications = apps }, externalMsg

        | SpamRulesMsg subMsg ->
            let rules, extMsg = SpamRulesEditor.update subMsg model.SpamRules
            let externalMsg =
                match extMsg with
                | SpamRulesEditor.NoOp -> NoOp
                | SpamRulesEditor.SaveRules text -> SaveSpamRules text
                | SpamRulesEditor.ReloadRules -> ReloadSpamRules
            { model with SpamRules = rules }, externalMsg

        | SecretKeyRefused reason ->
            { model with KeyRefusal = Some reason; KeyWork = None }, NoOp

        | RelaysMsg subMsg ->
            let newRelays, extMsg = Relays.update subMsg model.Relays
            let externalMsg =
                match extMsg with
                | Relays.NoOp -> NoOp
                | Relays.ConnectToRelay url -> ConnectToRelay url
                | Relays.DisconnectFromRelay url -> DisconnectFromRelay url
                | Relays.OpenRelay (url, opening) -> OpenRelay (url, opening)
            { model with Relays = newRelays }, externalMsg

        | TagFeedsMsg subMsg ->
            let feeds, extMsg = TagFeeds.update subMsg model.TagFeeds
            let externalMsg =
                match extMsg with
                | TagFeeds.NoOp -> NoOp
                | TagFeeds.SetChanged (tags, publishedAt) -> TagFeedChanged (tags, publishedAt)
                | TagFeeds.SetDeleted (identifier, versions, deletedAt) -> TagFeedDeleted (identifier, versions, deletedAt)
                | TagFeeds.FeedChosen identifier -> TagFeedChosen identifier
            { model with TagFeeds = feeds }, externalMsg
        | MediaServersMsg subMsg ->
            let servers, extMsg = MediaServers.update subMsg model.MediaServers
            let externalMsg =
                match extMsg with
                | MediaServers.NoOp -> NoOp
                | MediaServers.ListChanged (tags, content, publishedAt) -> MediaServersChanged (tags, content, publishedAt)
                | MediaServers.InspectList opening -> InspectList (Kind.BlossomServerList, opening)
            { model with MediaServers = servers }, externalMsg

        | AccountRelaysMsg subMsg ->
            let relays, extMsg = AccountRelays.update subMsg model.AccountRelays
            let externalMsg =
                match extMsg with
                | AccountRelays.NoOp -> NoOp
                | AccountRelays.ListChanged (tags, content, publishedAt) -> RelayListChanged (tags, content, publishedAt)
                | AccountRelays.BroadcastList -> BroadcastRelayList
                | AccountRelays.OpenRelay (url, opening) -> OpenRelay (url, opening)
                | AccountRelays.InspectList opening -> InspectList (Kind.RelayList, opening)
            { model with AccountRelays = relays }, externalMsg

        | MessageRelaysMsg subMsg ->
            let relays, extMsg = RelayTagList.update subMsg model.MessageRelays
            let externalMsg =
                match extMsg with
                | RelayTagList.NoOp -> NoOp
                | RelayTagList.ListChanged (tags, content, publishedAt) -> MessageRelaysChanged (tags, content, publishedAt)
                | RelayTagList.OpenRelay (url, opening) -> OpenRelay (url, opening)
                | RelayTagList.InspectList opening -> InspectList (Kind.DirectMessageRelays, opening)
            { model with MessageRelays = relays }, externalMsg

        | SearchRelaysMsg subMsg ->
            let relays, extMsg = RelayTagList.update subMsg model.SearchRelays
            let externalMsg =
                match extMsg with
                | RelayTagList.NoOp -> NoOp
                | RelayTagList.ListChanged (tags, content, publishedAt) -> SearchRelaysChanged (tags, content, publishedAt)
                | RelayTagList.OpenRelay (url, opening) -> OpenRelay (url, opening)
                | RelayTagList.InspectList opening -> InspectList (Kind.SearchRelays, opening)
            { model with SearchRelays = relays }, externalMsg

        | FollowsMsg subMsg ->
            let follows, extMsg = Follows.update subMsg model.Follows
            let externalMsg =
                match extMsg with
                | Follows.NoOp -> NoOp
                | Follows.ListChanged (tags, content, publishedAt) -> FollowListChanged (tags, content, publishedAt)
                | Follows.BroadcastList -> BroadcastFollowList
                | Follows.OpenAuthor (author, opening) -> OpenAuthor (author, opening)
                | Follows.InspectList opening -> InspectList (Kind.Contacts, opening)
            { model with Follows = follows }, externalMsg

        | MutesMsg subMsg ->
            let mutes, extMsg = MuteEditor.update subMsg model.Mutes
            let externalMsg =
                match extMsg with
                | MuteEditor.NoOp -> NoOp
                | MuteEditor.ListChanged change -> MuteListChanged change
                | MuteEditor.OpenAuthor (author, opening) -> OpenAuthor (author, opening)
                | MuteEditor.InspectList opening -> InspectList (Kind.MuteList, opening)
            { model with Mutes = mutes }, externalMsg

        | ProfileEditorMsg subMsg ->
            let editor, extMsg = ProfileEditor.update subMsg model.ProfileEditor
            let externalMsg =
                match extMsg with
                | ProfileEditor.NoOp -> NoOp
                | ProfileEditor.ProfileChanged (content, tags, publishedAt) -> ProfileChanged (content, tags, publishedAt)
                | ProfileEditor.BroadcastProfile -> BroadcastProfile
                | ProfileEditor.UploadPicture (field, id, media) -> UploadProfilePicture (field, id, media)
            { model with ProfileEditor = editor }, externalMsg

        | ProfileMsg subMsg ->
            match model.Profile with
            | Some profile ->
                let profile, extMsg = Author.update subMsg profile
                let externalMsg =
                    match extMsg with
                    // A follow of the account's was clicked: their page opens in Home
                    | Author.OpenAuthor (author, opening) -> Open (Feed.placed opening (Feed.ViewAuthor author))
                    | Author.ShowNotes (source, opening) -> Open (Feed.placed opening (Feed.ViewNotes source))
                    // The account's own page has no Follow, Feed or Message
                    | Author.NoOp | Author.FollowChanged _ | Author.MuteChanged _ | Author.ShowFeedOf _ | Author.MessageTo _ -> NoOp
                { model with Profile = Some profile }, externalMsg
            | None -> model, NoOp

        | ProfileFeedMsg feedMsg ->
            // In place of Settings, or right of it
            let opening, shown =
                match feedMsg with
                | Feed.OpenRight shown -> Right, shown
                | shown -> Here, shown
            match shown with
            | Feed.ShowList eventId -> model, ShowList (eventId, opening)
            | Feed.InspectEvent eventId -> model, Inspect (eventId, opening)
            | _ -> model, Open feedMsg

    let private tabOf (currentTab: SettingsTab) (tab: SettingsTab) (label: string) dispatch =
        Common.tab (currentTab = tab) label 0 "" (fun () -> dispatch (SwitchTab tab))

    /// Where the QR code of the secret key goes while the key is hidden
    let private hiddenQrCode dispatch : IView =
        Border.create [
            Border.width qrCodeSize
            Border.height qrCodeSize
            Border.cornerRadius Radius.medium
            Border.background Colors.inputBackground
            Border.child (
                Button.create [
                    Button.horizontalAlignment HorizontalAlignment.Center
                    Button.verticalAlignment VerticalAlignment.Center
                    Button.content "Show"
                    Button.onClick (fun _ -> dispatch ToggleSecretKey)
                ]
            )
        ]

    /// How a key saved encrypted was handled before (NIP-49's key security byte, which its
    /// ncryptsec carries), as its card says it
    let private keySecurityText = function
        | KeySecurity.Insecure -> "Before it was encrypted, it was saved or pasted without encryption: a copy may remain, in a backup or on the disk."
        | KeySecurity.NotKnownInsecure -> "It is not known to have been saved or pasted without encryption."
        | KeySecurity.Untracked -> "The app that encrypted it did not say whether it was saved or pasted without encryption before."

    /// The buttons that open the boxes for a new password (`openers`), or those boxes, typed
    /// twice, with Save and Cancel (Protect with a password, Change password). Both are always
    /// there, one hidden: FuncUI matches controls by position.
    let private newPasswordForm (model: Model) (openers: IView list) dispatch : IView list =
        let busy = model.KeyWork.IsSome
        [ StackPanel.create [
              StackPanel.orientation Orientation.Horizontal
              StackPanel.spacing 8.0
              StackPanel.isVisible (not model.SettingPassword)
              StackPanel.children openers
          ]
          StackPanel.create [
              StackPanel.spacing 6.0
              StackPanel.isVisible model.SettingPassword
              StackPanel.children [
                  passwordBox true "New password" model.KeyPassword (UpdateKeyPassword >> dispatch) (fun () -> dispatch SavePassword)
                  passwordBox true "The password again" model.KeyPasswordAgain (UpdateKeyPasswordAgain >> dispatch) (fun () -> dispatch SavePassword)
                  StackPanel.create [
                      StackPanel.orientation Orientation.Horizontal
                      StackPanel.spacing 8.0
                      StackPanel.children [
                          Button.create (Attrs.primaryButton @ [
                              Button.content (model.KeyWork |> Option.defaultValue "Save encrypted")
                              Button.isEnabled (not busy && model.KeyPassword <> "")
                              Button.onClick (fun _ -> dispatch SavePassword)
                          ])
                          Button.create [
                              Button.content "Cancel"
                              Button.isEnabled (not busy)
                              Button.onClick (fun _ -> dispatch TogglePasswordForm)
                          ]
                      ]
                  ]
              ]
          ] ]

    /// The account's secret key, in the style of the cards of its page, by what the account has:
    /// - its key, saved as it is: nsec and hex, hidden until asked for, and "Protect with a
    ///   password", which saves it encrypted (NIP-49) instead;
    /// - its key, saved encrypted: the same, its ncryptsec, how the key was handled before, and
    ///   "Change password" and "Remove password";
    /// - locked (saved encrypted, its password not typed yet): a box for the password;
    /// - read only: a box for its key, an nsec (with a password to save it encrypted, or none) or
    ///   an ncryptsec and its password.
    /// Under it, why a key or password was refused.
    let private secretKeyCard (model: Model) (account: Account) (accountsFile: string) dispatch : IView =
        let refusal : IView list =
            match model.KeyRefusal with
            | Some reason ->
                [ TextBlock.create (Attrs.wrappedText @ [
                      TextBlock.foreground Colors.error
                      TextBlock.text reason
                  ]) ]
            | None -> []
        let busy = model.KeyWork.IsSome
        let forgetButton =
            Button.create (Attrs.dangerButton @ [
                Button.content "Forget key"
                Button.isEnabled (not busy)
                Button.onClick (fun _ -> dispatch ForgetSecretKey)
            ])
        match account.SecretKey, account.Encrypted with
        | Some secret, encrypted ->
            let nsec = Shareable.encodeNsec secret
            let hidden = not model.ShowSecretKey
            let saved =
                match encrypted with
                | Some _ -> $"It is saved encrypted with a password (NIP-49) in {accountsFile}, and never as it is: the app asks for the password when it starts."
                | None -> $"It is saved without encryption in {accountsFile}, which only your user can read. Protect it with a password to save it encrypted (NIP-49) instead: the app then asks for the password when it starts."
            infoCard "Secret key"
                [ Button.create [
                      Button.content (if hidden then "Show" else "Hide")
                      Button.onClick (fun _ -> dispatch ToggleSecretKey)
                  ]
                  forgetButton ]
                $"Anyone who has it can publish as this account: never share it. {saved} Forget key removes it from this computer and leaves the account read only."
                [ besideFields
                      (if hidden then hiddenQrCode dispatch else qrCode nsec qrCodeSize)
                      [ copyableField "nsec (bech32)" nsec hidden
                        copyableField "Hex" (SecretKey.toHex secret) hidden
                        match encrypted with
                        | Some encrypted ->
                            copyableField "ncryptsec (NIP-49)" (EncryptedSecretKey.toString encrypted) hidden
                        | None -> () ]
                  match encrypted with
                  | Some encrypted ->
                      // Published, anyone could try passwords on it
                      TextBlock.create (Attrs.tinyText @ Attrs.wrappedText @ [
                          TextBlock.text $"The ncryptsec is the key encrypted with its password: keep it as a backup, but do not publish it. {keySecurityText encrypted.KeySecurity}"
                      ])
                      yield! newPasswordForm model
                          [ Button.create [
                                Button.content "Change password"
                                Button.isEnabled (not busy)
                                Button.onClick (fun _ -> dispatch TogglePasswordForm)
                            ]
                            Button.create [
                                Button.content "Remove password"
                                Button.isEnabled (not busy)
                                ToolTip.tip "Save the key as it is, without encryption: the app then no longer asks for the password."
                                Button.onClick (fun _ -> dispatch RemovePassword)
                            ] ]
                          dispatch
                  | None ->
                      yield! newPasswordForm model
                          [ Button.create (Attrs.primaryButton @ [
                                Button.content "Protect with a password"
                                Button.isEnabled (not busy)
                                Button.onClick (fun _ -> dispatch TogglePasswordForm)
                            ]) ]
                          dispatch
                  yield! refusal ]
        | None, Some _ ->
            infoCard "Secret key" [ forgetButton ]
                $"Locked: its secret key is saved encrypted with a password (NIP-49) in {accountsFile}. Type the password to publish as this account. Forget key removes it from this computer and leaves the account read only."
                [ DockPanel.create [
                      DockPanel.children [
                          Button.create (Attrs.primaryButton @ [
                              Button.dock Dock.Right
                              Button.content (model.KeyWork |> Option.defaultValue "Unlock")
                              Button.isEnabled (model.KeyPassword <> "" && not busy)
                              Button.onClick (fun _ -> dispatch UnlockSecretKey)
                          ])
                          Border.create [
                              Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                              Border.child (passwordBox true "Password" model.KeyPassword (UpdateKeyPassword >> dispatch) (fun () -> dispatch UnlockSecretKey))
                          ]
                      ]
                  ]
                  yield! refusal ]
        | None, None ->
            let wanted = KeyPasswords.wanted (TypedKey.read model.SecretKeyInput)
            infoCard "Secret key" []
                "This account is read only. Publishing notes, replies, reposts, reactions, its profile and its lists needs its secret key: an nsec, or an ncryptsec (NIP-49) and its password. An nsec can be given a password, to save it encrypted."
                [ DockPanel.create [
                      DockPanel.children [
                          Button.create (Attrs.primaryButton @ [
                              Button.dock Dock.Right
                              Button.content (model.KeyWork |> Option.defaultValue "Use key")
                              Button.isEnabled (model.SecretKeyInput.Trim().Length > 0 && not busy)
                              Button.onClick (fun _ -> dispatch SubmitSecretKey)
                          ])
                          TextBox.create [
                              TextBox.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                              TextBox.passwordChar '•'
                              TextBox.placeHolderText "nsec1... or ncryptsec1..."
                              TextBox.text model.SecretKeyInput
                              TextBox.onTextChanged (UpdateSecretKeyInput >> dispatch)
                          ]
                      ]
                  ]
                  yield! keyPasswordBoxes wanted model.KeyPassword model.KeyPasswordAgain
                      (UpdateKeyPassword >> dispatch) (UpdateKeyPasswordAgain >> dispatch) (fun () -> dispatch SubmitSecretKey)
                  yield! refusal ]

    /// Removes the account from the app, after a confirmation that says what is lost: its secret
    /// key, when the app has one. The confirmation is always there, hidden until asked for, as
    /// FuncUI matches controls by position.
    let private removeAccountCard (model: Model) (account: Account) (accountsFile: string) dispatch : IView =
        let keyLost =
            match account.SecretKey, account.Encrypted with
            | Some _, None -> Some $"Its secret key is deleted from {accountsFile}: copy it first (Secret key, above) unless you have it elsewhere."
            | Some _, Some _ -> Some $"Its secret key, saved encrypted, is deleted from {accountsFile}: copy its nsec or ncryptsec first (Secret key, above) unless you have it elsewhere."
            | None, Some _ -> Some $"Its secret key, saved encrypted, is deleted from {accountsFile}: unlock it above to copy it first, unless you have it elsewhere."
            | None, None -> None
        let confirmation =
            match keyLost with
            | Some lost -> $"Remove {account.Name}? {lost} Without it, no one can publish as this account again."
            | None -> $"Remove {account.Name}? It has no secret key here: it can be added again from its public key."
        infoCard "Remove account"
            [ Button.create (Attrs.dangerButton @ [
                  Button.content "Remove account"
                  Button.isVisible (not model.ConfirmingRemoval)
                  Button.onClick (fun _ -> dispatch ToggleRemoval)
              ]) ]
            "Removes the account from this app: its columns close, and the app forgets it, with its secret key if it has one here. Its notes, profile and lists stay on the relays."
            [ StackPanel.create [
                  StackPanel.spacing 8.0
                  StackPanel.isVisible model.ConfirmingRemoval
                  StackPanel.children [
                      TextBlock.create (Attrs.wrappedText @ [
                          TextBlock.foreground Colors.error
                          TextBlock.text confirmation
                      ])
                      StackPanel.create [
                          StackPanel.orientation Orientation.Horizontal
                          StackPanel.spacing 8.0
                          StackPanel.children [
                              Button.create (Attrs.dangerButton @ [
                                  Button.content "Remove"
                                  Button.onClick (fun _ -> dispatch ConfirmRemoval)
                              ])
                              Button.create [
                                  Button.content "Cancel"
                                  Button.onClick (fun _ -> dispatch ToggleRemoval)
                              ]
                          ]
                      ]
                  ]
              ] ]

    /// The account shown, as its author page shows it (Author.content: its banner, name, keys,
    /// lists and events), with its secret key after its public key and nprofile, and the buttons
    /// and form to edit its profile (ProfileEditor.fs). `followed` holds the accounts it follows,
    /// by public key bytes.
    let private accountTabView (model: Model) (store: Store.DomainStore) (feed: Feed.Model) (followed: Set<byte[]>) (account: Account option) (accountsFile: string) dispatch : IView =
        match account, model.Profile with
        | Some account, Some profile ->
            let own =
                ProfileEditor.own model.ProfileEditor (Account.signing account) account.PublicKey
                    (Feed.profileOf store feed account.PublicKey) feed.Pictures.ProfilePictures (ProfileEditorMsg >> dispatch)
            ScrollViewer.create [
                ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                ScrollViewer.content (
                    Border.create [
                        // Room for the scroll bar
                        Border.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                        Border.child (
                            Author.content store feed followed None None (Some own)
                                [ secretKeyCard model account accountsFile dispatch; removeAccountCard model account accountsFile dispatch ] profile
                                (ProfileFeedMsg >> dispatch) (ProfileMsg >> dispatch))
                    ])
            ]
            // A new page for each account, which starts at the top
            |> View.withKey (AuthorId.toHex account.PublicKey)
            :> IView
        | _ ->
            StackPanel.create [
                StackPanel.orientation Orientation.Vertical
                StackPanel.spacing 10.0
                StackPanel.children [
                    TextBlock.create (Attrs.subheading @ [ TextBlock.text "Account" ])
                    TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                        TextBlock.text "There is no account yet. Add one from the account switcher at the bottom of the sidebar."
                    ])
                ]
            ]

    let private pictureChoices = [ DoNotDisplay; Display; DisplayAndCache ]

    let private choiceLabel = function
        | DoNotDisplay -> "Do not display"
        | Display -> "Display"
        | DisplayAndCache -> "Display and cache"

    let private pictureKindText = function
        | ProfilePictures ->
            "Profile pictures",
            "Authors' pictures, and the banners of their pages. Not displayed, an author shows as the first letter of their name."
        | NotePictures ->
            "Note pictures",
            "The pictures in notes, those of their videos (the picture the note gives, or a frame of the video, for which its start is downloaded) and the custom emoji of notes and reactions. Not displayed, a picture shows as its link, a video as a dark card and a custom emoji as its :name:."
        | LinkPreviewPictures ->
            "Link preview pictures",
            "The pictures of the cards under links, and of the posts on X that notes link to. Not displayed, a card shows its text only."
        | FullSizePictures ->
            "Full-size pictures",
            "A note's picture opened in the image viewer, downloaded at its own size. Not displayed, the viewer shows the picture as the note does."

    /// Where each kind's pictures are kept when they are cached, and for how long
    let private cacheText (kind: PictureKind) =
        let keptFor (folder: string) =
            $"kept {PictureCache.daysKept folder} days after they are downloaded, in {PictureCache.folderOf folder}"
        match kind with
        | ProfilePictures ->
            $"Kept in {Nostra.Ndk.Library.defaultCacheDir} until the author changes their picture, which "
            + $"replaces it. Banners are {keptFor PictureCache.banners}."
        | NotePictures ->
            $"Cached pictures are {keptFor PictureCache.notes}. Frames of videos and custom emoji are kept as long, in "
            + $"{PictureCache.folderOf PictureCache.videoFrames} and {PictureCache.folderOf PictureCache.emoji}."
        | LinkPreviewPictures -> $"Cached pictures are {keptFor PictureCache.previews}."
        | FullSizePictures -> $"Cached pictures are {keptFor PictureCache.fullSize}."

    let private choiceTip = function
        | DoNotDisplay -> "Not downloaded"
        | Display -> "Downloaded each time the app starts"
        | DisplayAndCache -> "Downloaded once, and kept on disk"

    /// A switch with a position for each choice of a kind of pictures
    let private choiceSwitch (kind: PictureKind) (chosen: PictureChoice) dispatch : IView =
        let positions = [
            for choice in pictureChoices ->
                { Label = choiceLabel choice; Tip = choiceTip choice; Chosen = (choice = chosen); Choose = fun () -> dispatch (ChoosePicture (kind, choice)) } ]
        Common.switch positions None

    /// The bits of proof of work (NIP-13) the events of the account shown get. Each account has its own.
    let private proofOfWorkCard (model: Model) (account: Account option) dispatch : IView =
        let signing = account |> Option.map Account.signing |> Option.defaultValue Signing.NoKey
        let description =
            "Each event the account publishes (notes, replies, reposts, reactions, its profile and its lists) gets an id that "
            + "starts with this many zero bits (NIP-13). Some relays only take events with some, and some clients "
            + "rank them higher. Each bit doubles the time it takes to compute: 20 bits take a moment, 30 take "
            + "minutes. 0 gives none. The compose box can give a note another number."
        let status =
            match account, Common.needsSecretKey signing "publish events" with
            | None, _ -> "There is no account yet."
            | Some _, Some reason -> reason
            | Some account, None when model.ProofOfWork = 0 -> $"{account.Name} publishes its events without proof of work."
            | Some account, None -> $"{account.Name} gives its events {model.ProofOfWork} bits of proof of work."
        infoCard "Proof of work" [ proofOfWorkInput model.ProofOfWork (Signing.isReady signing) (SetProofOfWork >> dispatch) ] description [
            TextBlock.create (Attrs.tinyText @ Attrs.wrappedText @ [ TextBlock.text status ])
        ]

    /// Whether the events of the account shown say they were published with the app (NIP-89's
    /// "client" tag). Each account has its own.
    let private clientTagCard (model: Model) (account: Account option) dispatch : IView =
        let app = NostrService.clientName
        let signing = account |> Option.map Account.signing |> Option.defaultValue Signing.NoKey
        let description =
            $"Each event the account publishes (notes, replies, reposts, reactions, its profile and its lists) says it was "
            + $"published with {app}, in a \"client\" tag (NIP-89), which other apps may show: Event Info shows it as \"via {app}\". "
            + "It also tells everyone which app the account uses, which an account may want to keep to itself. Private "
            + "messages never say it. A list published again loses the tag of the app that published it before."
        let status =
            match account, Common.needsSecretKey signing "publish events" with
            | None, _ -> "There is no account yet."
            | Some _, Some reason -> reason
            | Some account, None when model.NamesClient -> $"{account.Name}'s events say they were published with {app}."
            | Some account, None -> $"{account.Name}'s events do not say which app published them."
        let positions = [
            { Label = $"Name {app}"; Tip = $"Its events say they were published with {app}"; Chosen = model.NamesClient; Choose = fun () -> dispatch (SetNamesClient true) }
            { Label = "Leave it out"; Tip = "Its events do not say which app published them"; Chosen = not model.NamesClient; Choose = fun () -> dispatch (SetNamesClient false) } ]
        infoCard "Client tag" [ Common.switch positions (Common.needsSecretKey signing "publish events") ] description [
            TextBlock.create (Attrs.tinyText @ Attrs.wrappedText @ [ TextBlock.text status ])
        ]

    /// What an account's events get: their proof of work and whether they name the app
    let private publishingTabView (model: Model) (account: Account option) dispatch : IView =
        ScrollViewer.create [
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 12.0
                    StackPanel.children [
                        TextBlock.create (Attrs.subheading @ [ TextBlock.text "Publishing" ])
                        proofOfWorkCard model account dispatch
                        clientTagCard model account dispatch
                    ]
                ]
            )
        ]

    /// What the app does with events, for every account: what opens them, and which pictures show
    let private contentTabView (model: Model) dispatch : IView =
        ScrollViewer.create [
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 12.0
                    StackPanel.children [
                        TextBlock.create (Attrs.subheading @ [ TextBlock.text "Opening events" ])
                        Applications.view model.Applications (ApplicationsMsg >> dispatch)
                        TextBlock.create (Attrs.subheading @ [ TextBlock.text "Pictures" ])
                        TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                            TextBlock.text (
                                "Displayed pictures are downloaded again each time the app starts. Cached ones are kept "
                                + "on disk, and read from there for as long as each kind says.")
                        ])
                        for kind in PictureSettings.kinds do
                            let title, description = pictureKindText kind
                            infoCard title [ choiceSwitch kind (PictureSettings.choiceOf kind model.Pictures) dispatch ] description [
                                TextBlock.create (Attrs.tinyText @ Attrs.wrappedText @ [
                                    TextBlock.text (cacheText kind)
                                ])
                            ]
                    ]
                ]
            )
        ]

    /// Why the amount typed cannot be added, or none when it can. None too while nothing is typed:
    /// the Add button waits for it.
    let zapAmountRefusal (model: Model) =
        let typed = model.ZapAmountInput.Trim()
        if typed = "" then None
        else
            match ZapAmounts.parse typed with
            | None -> ZapAmounts.refusal typed
            | Some sats when List.contains sats model.ZapAmounts -> Some $"""The zap button offers {sats.ToString "N0"} sats already."""
            | Some _ when model.ZapAmounts.Length >= ZapAmounts.maxCount ->
                Some $"The zap button offers {ZapAmounts.maxCount} amounts at most: remove one first."
            | Some _ -> None

    // An amount the zap button offers, and its ✕. The last one stays: the button needs one.
    let private zapAmountChip (sats: int64) (lastOne: bool) dispatch : IView =
        let blocked = if lastOne then Some "The zap button needs one amount at least." else None
        Border.create [
            Border.background Colors.cardBackground
            Border.cornerRadius (CornerRadius 14.0)
            Border.padding (Thickness(12.0, 2.0, 2.0, 2.0))
            Border.margin (Thickness(0.0, 0.0, 6.0, 6.0))
            Border.child (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing 2.0
                    StackPanel.children [
                        TextBlock.create [
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text $"""⚡ {sats.ToString "N0"}"""
                        ]
                        Button.create [
                            Button.content "✕"
                            Button.padding (Thickness(8.0, 2.0))
                            yield! Common.iconButton blocked
                            yield! Common.blockedBy blocked $"""Remove {sats.ToString "N0"} sats"""
                            // The chips shift as amounts come and go: the handler follows its amount
                            Button.onClick ((fun _ -> dispatch (RemoveZapAmount sats)), SubPatchOptions.OnChangeOf sats)
                        ]
                    ]
                ])
        ]

    /// What a zap button offers, a note's or an author page's, the same for every account: its amounts, one added by
    /// typing it, one taken away by its ✕, and the first ones again
    let private zapsTabView (model: Model) dispatch : IView =
        let refusal = zapAmountRefusal model
        let defaultsText = ZapAmounts.defaults |> List.map (fun sats -> sats.ToString "N0") |> String.concat ", "
        let description =
            "What a zap button offers, a note's or an author page's, in sats, for every account. One chosen asks "
            + "the author's Lightning server for an invoice of that amount, which shows as a QR code for your wallet "
            + "to pay. The zap is signed by the account the note's card or the page acts as."
        ScrollViewer.create [
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 12.0
                    StackPanel.children [
                        TextBlock.create (Attrs.subheading @ [ TextBlock.text "Zaps" ])
                        infoCard "Amounts" [
                            Button.create [
                                Button.content "Restore defaults"
                                yield! Common.blockedBy
                                    (if model.ZapAmounts = ZapAmounts.defaults then Some $"The zap button offers the first amounts: {defaultsText}." else None)
                                    $"Offer the first amounts again: {defaultsText}"
                                Button.onClick (fun _ -> dispatch RestoreZapAmounts)
                            ]
                        ] description [
                            WrapPanel.create [
                                WrapPanel.children [
                                    for sats in model.ZapAmounts do
                                        zapAmountChip sats (model.ZapAmounts.Length = 1) dispatch
                                ]
                            ]
                            StackPanel.create [
                                StackPanel.orientation Orientation.Horizontal
                                StackPanel.spacing 8.0
                                StackPanel.children [
                                    TextBox.create [
                                        TextBox.width 180.0
                                        TextBox.placeHolderText "Amount in sats"
                                        TextBox.text model.ZapAmountInput
                                        TextBox.onTextChanged (UpdateZapAmountInput >> dispatch)
                                        TextBox.onKeyDown (fun e ->
                                            if e.Key = Avalonia.Input.Key.Enter then
                                                e.Handled <- true
                                                dispatch AddZapAmount)
                                    ]
                                    Button.create [
                                        Button.content "Add"
                                        yield! Common.blockedUntil refusal (model.ZapAmountInput.Trim() <> "") "Add it to the zap button's amounts"
                                        Button.onClick (fun _ -> dispatch AddZapAmount)
                                    ]
                                ]
                            ]
                            Common.note Colors.error refusal
                        ]
                    ]
                ]
            )
        ]

    // In place of a list of the account's, when there is no account
    let private noAccount (title: string) (text: string) : IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 10.0
            StackPanel.children [
                TextBlock.create (Attrs.subheading @ [ TextBlock.text title ])
                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                    TextBlock.foreground Colors.muted
                    TextBlock.text text
                ])
            ]
        ]

    /// The settings `scope` says: an account's (`account`), or the app's. `accountsFile` is
    /// where accounts are saved, `store` and `feed` what the app knows of relays and authors,
    /// `followed` the accounts the account follows, by public key bytes, `homeFeed` the tag feed
    /// its Home shows (the "d" tag of its set; None for whom it follows), and `relayStatusOf`
    /// how Ndk gets on with a relay. The tab shown is one of the scope's: the first while the
    /// model's is another's.
    let view (scope: Scope) (model: Model) (account: Account option) (accountsFile: string) (store: Store.DomainStore) (feed: Feed.Model) (followed: Set<byte[]>) (homeFeed: string option) (relayStatusOf: string -> RelayStatus) (frame: Common.ColumnFrame) dispatch =
        let relayDocumentOf relay = Store.DomainStore.relayDocument relay store
        let profileOf = Feed.profileOf store feed
        let tabs = Scope.tabs scope
        let shownTab = if tabs |> List.exists (fst >> (=) model.CurrentTab) then model.CurrentTab else fst tabs.Head
        let title =
            match scope, account with
            | AppSettings, _ -> "App settings"
            | AccountSettings, Some account -> $"Settings of {account.Name}"
            | AccountSettings, None -> "Settings"
        DockPanel.create [
            DockPanel.children [
                columnHeader title [] frame

                Common.tabBar [ WrapPanel.dock Dock.Top; WrapPanel.margin (Spacing.bottom 10.0) ] [
                    for tab, label in tabs -> tabOf shownTab tab label dispatch
                ]

                // Tab content
                Border.create [
                    Border.child (
                        match shownTab with
                        | AccountTab ->
                            accountTabView model store feed followed account accountsFile dispatch

                        // The app's: its shared relays
                        | RelaysTab when scope = AppSettings ->
                            ScrollViewer.create [
                                ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                                ScrollViewer.content (
                                    StackPanel.create [
                                        // Room for the scroll bar
                                        StackPanel.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                                        StackPanel.children [ Relays.view model.Relays relayDocumentOf (RelaysMsg >> dispatch) ]
                                    ])
                            ] :> IView

                        | RelaysTab ->
                            // The account's lists of relays, in one scroll
                            ScrollViewer.create [
                                ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                                ScrollViewer.content (
                                    StackPanel.create [
                                        StackPanel.orientation Orientation.Vertical
                                        StackPanel.spacing 30.0
                                        // Room for the scroll bar
                                        StackPanel.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                                        StackPanel.children [
                                            match account with
                                            | Some account ->
                                                AccountRelays.view model.AccountRelays (Account.signing account) relayDocumentOf relayStatusOf (AccountRelaysMsg >> dispatch)
                                                RelayTagList.view RelayTagList.messageRelays model.MessageRelays (Account.signing account) relayDocumentOf relayStatusOf (MessageRelaysMsg >> dispatch)
                                                RelayTagList.view RelayTagList.searchRelays model.SearchRelays (Account.signing account) relayDocumentOf relayStatusOf (SearchRelaysMsg >> dispatch)
                                            | None ->
                                                noAccount "Your relays" "Add an account to see its relays here: its relay list (NIP-65)."
                                        ]
                                    ])
                            ] :> IView

                        | FollowsTab ->
                            match account with
                            | Some account -> Follows.view model.Follows (Account.signing account) profileOf (Feed.follows feed) (FollowsMsg >> dispatch)
                            | None -> noAccount "Following" "Add an account to see whom it follows here: its follow list (NIP-02)."

                        | MutesTab ->
                            match account with
                            | Some account -> MuteEditor.view model.Mutes (Account.signing account) profileOf (Feed.follows feed) (MutesMsg >> dispatch)
                            | None -> noAccount "Muted" "Add an account to see what it muted here: its mute list (NIP-51)."

                        | SpamTab ->
                            SpamRulesEditor.view model.SpamRules (SpamRulesMsg >> dispatch)

                        | MediaTab ->
                            let signing = account |> Option.map Account.signing |> Option.defaultValue Signing.NoKey
                            MediaServers.view model.MediaServers signing (MediaServersMsg >> dispatch)

                        | FeedsTab ->
                            let signing = account |> Option.map Account.signing |> Option.defaultValue Signing.NoKey
                            TagFeeds.view model.TagFeeds signing homeFeed (TagFeedsMsg >> dispatch)

                        | PublishingTab ->
                            publishingTabView model account dispatch

                        | ContentTab ->
                            contentTabView model dispatch

                        | ZapsTab ->
                            zapsTabView model dispatch

                        | AppearanceTab ->
                            StackPanel.create [
                                StackPanel.orientation Orientation.Vertical
                                StackPanel.children [
                                    TextBlock.create (Attrs.subheading @ [
                                        TextBlock.text "Appearance"
                                    ])
                                    TextBlock.create [
                                        TextBlock.text "Appearance settings coming soon..."
                                        TextBlock.foreground Colors.muted
                                        TextBlock.margin (Spacing.top 10.0)
                                    ]
                                ]
                            ] :> IView
                    )
                ]
            ]
        ]
