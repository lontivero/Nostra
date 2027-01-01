# Video player (`VideoPlayer.fs`)

A link to a video file (by its extension, `Content.isVideoUrl`:
.mp4, .webm, .mov, .m4v, .mkv, .ogv) is a `Content.VideoPart`, which a note draws as a card 200
high with a picture of it, a play button, the site and the file's name (`NoteMedia.videoCard`). A click
sends `Feed.ViewVideo`, and Home shows it over the columns (`Viewer`). The video starts at once.
- The card's picture (`Feed.videoPicture`) follows the note pictures' choice in App settings > Content.
  It is the one the note's "imeta" names (`Content.previewOf`: its "image", else its "thumb"),
  or else a frame of the video (`PictureSource.videoFrame`, in the picture cache's `video-frames`
  folder). Few notes name one: 1 of 12 video notes in a sample of 1,100 notes from three relays.
  Not displayed, the card is dark and nothing is downloaded. The picture is drawn whole
  (`Stretch.Uniform`), between bars.
- `ScaledImageLoader` makes a frame (`VideoFrame.grab`) where it would download a picture
  (`LoadDataFromExternalAsync`), so frames are cached in memory and on disk as pictures are.
  `grab` opens the video in libvlc without its sound, two videos at a time, at most 640 on a side,
  and keeps the first frame whose mean brightness is 24 of 255 or more (a fade from black is
  darker), or else the brightest of the next 2 s; it gives up after 20 s. JPEG, about 12 KB. It
  downloads the start of the video, through range requests: a server that does not answer them
  gave no frame in a test.
- Played by libvlc through LibVLCSharp, its core package only: `LibVLCSharp.Avalonia` is built for
  Avalonia 11, and its `VideoView` is a native window that nothing can be drawn over and that does
  not clip. libvlc ships with the app on Windows (`VideoLAN.LibVLC.Windows`) and macOS
  (`VideoLAN.LibVLC.Mac`), referenced in the fsproj by the OS or runtime identifier; on Linux it is
  the system's. `Vlc.instance` loads it the first time a video plays, off the UI thread; without it
  the page says to install VLC.
- `VideoSurface` gets the frames through libvlc's video callbacks: libvlc decodes each frame (RV32)
  into memory of the app's, the display callback copies it aside, and one copy at a time is posted
  to the UI thread, into a `WriteableBitmap` the control draws fitted on black. The frames are asked
  at the video track's size (with its pixel aspect ratio, turned as libvlc's suggested size is, at
  most 1920 on a side): libvlc's suggestion alone can be off (a 320×176 video came as 320×194).
  The control keeps the callbacks alive while libvlc may call them.
- `VideoPlayerControl` (a class, like `ZoomableImage`) builds its own controls: the surface, a
  notice (loading, buffering, failure) and a bar (play/pause, time, seek bar, sound, volume). Its
  state stays out of the Elmish model, as its time changes four times a second: `VideoPlayer.Model`
  is the URL. It plays when attached and stops when detached; stopping and releasing the player run
  off the UI thread (`playerOps`), and the frames are freed after. Space, the arrows (5 s) and M
  work while it has the focus, which it takes when shown; the bar takes no focus.
- Never call libvlc from its event handlers: they post to the UI thread, and are dropped once the
  player is replaced (`IsCurrent`). Once a video ended, libvlc must open it again: playing or
  seeking then makes a new `Media` (with `:start-time=` to seek).
- The volume and whether the sound is off are kept for the next video, until the app closes.
