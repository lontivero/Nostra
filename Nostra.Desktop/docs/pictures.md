# Pictures (App settings > Content)

Each kind of picture (`PictureKind`: profile pictures with
authors' banners, note pictures with custom emoji, link preview pictures with X posts' pictures, full-size pictures)
has a `PictureChoice`: `DoNotDisplay`, `Display` (downloaded each run, kept in memory) or
`DisplayAndCache` (kept on disk too). Profile pictures default to cached, the others to `Display`.
They are saved in settings.json (`SettingsStore`).
- `Settings.Model.Pictures` of App's `Model.AppSettings` holds them. A change (`ChoosePicture`) makes App save the file, tell
  Ndk whether to download profile pictures (`NdkClient.setProfilePictureDownloads`, also at
  `StartSession`, before relays connect) and send `Feed.PicturesChanged`.
- `Feed.Model.Pictures` is the copy the views draw from: every page view has the feed's model. Each
  `FeedRow` carries it (`sameRow` compares it, so a change redraws every note), and so do a note's
  `ContentClicks`. `Navigation.view` takes whether profile pictures are shown.
- Not displayed: a note's picture is a link (`plainLink`), a preview card has no picture, an author
  is the first letter of their name. `Feed.profileOf` gives every profile drawn with the picture it
  is shown with (`withPictureShown`): none, or, when not cached, no `PictureData` (the picture loads
  from its URL).
- Profile pictures are cached by Ndk, by author (Ndk's `images`); App reads them (`receiveProfile`)
  only when they are cached, and only the one at the profile's URL (`NdkClient.tryLoadImage`,
  `awaitImage`). A profile picture drawn from its URL is never cached: Ndk's file is the cached
  copy. A profile with a new picture drops the bytes of the old one (`CachedProfile.updateProfile`),
  and `ProfileImageFetched` carries its URL, so a late answer for an old picture is ignored.
  Banners are cached by the loader (`PictureCache.banners`), for a week.
- The loader's memory cache is keyed by source, so a picture whose choice changes between
  `Display` and `DisplayAndCache` is downloaded again.
