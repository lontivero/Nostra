# Image viewer (`ImageViewer.fs`)

A click on a picture of a note (alone or in a gallery, in any
note card) sends `Feed.ViewImage` with the note's pictures, and Home shows it over the columns (`Viewer`).
Link preview cards still open the browser.
- App downloads the picture at its full size (`Home.LoadPicture`, `loadViewerPicture`,
  `NostrService.downloadPicture`, up to 50 MB) and decodes it off the UI thread (`ImageViewer.decode`,
  at most 8192 pixels on a side): the feed's pictures are made smaller to 1024 by
  `ScaledImageLoader`, too small to read text. With full-size pictures not displayed (see Pictures),
  it shows the loader's copy, the note's. Pictures loaded stay in the page's model while it is
  open; ◀ and ▶ go through the note's.
- `ZoomableImage` is a control of its own (a class, as Avalonia needs): the wheel zooms around the
  pointer, a drag moves the picture, a double click fits it or shows it at its own size. It
  starts fitted, never enlarged past its own size, and refits when resized until it is zoomed or
  moved. It draws the zoom level in its bottom right corner.
- The toolbar's −, +, Fit and 1:1 reach the control through `ZoomRequest`, a numbered request
  (like the feed's `ScrollToTopRequests`). The control ignores the request it was created with,
  so a request made for one picture does not apply to the next.
