namespace Nostra.Desktop

open System.IO
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Documents
open Avalonia.Controls.Primitives
open Avalonia.Controls.Shapes
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Media
open AsyncImageLoader
open Nostra
open Nostra.Desktop.Infrastructure
open Styles

/// The pictures, galleries, videos and link previews of a note's content
module NoteMedia =
    open Pictures
    open OpenWith
    open NoteContent

    let plainLink (url: string) =
        TextBlock.create [
            TextBlock.text url
            TextBlock.foreground Colors.link
            TextBlock.textWrapping TextWrapping.Wrap
            TextBlock.fontSize FontSizes.small
            TextBlock.cursor (new Cursor(StandardCursorType.Hand))
            TextBlock.onPointerPressed (fun e -> e.Handled <- true; openUrlInBrowser url)
        ]

    /// What the control of a note's picture is given to load
    let private notePicture (click: ContentClicks) (url: string) =
        PictureSource.ofChoice click.Pictures.NotePictures PictureCache.notes url

    /// What the control of a link preview's picture is given to load
    let private previewPicture (click: ContentClicks) (url: string) =
        PictureSource.ofChoice click.Pictures.LinkPreviewPictures PictureCache.previews url

    let singleImage (click: ContentClicks) (url: string) =
        Border.create (opensPicture click url @ [
            Border.margin (Thickness(0.0, 8.0))
            Border.cornerRadius (CornerRadius 8.0)
            Border.clipToBounds true
            ToolTip.tip "Click to see it larger"
            Border.child (imageSlot (notePicture click url) 300.0 Stretch.Uniform)
        ])

    // Several images in a row are shown as a grid of thumbnails of fixed size, instead of one
    // under the other: a note with nine images was over 3000 pixels tall.
    let private maxGalleryImages = 9

    let imageGallery (click: ContentClicks) (urls: string list) =
        let columns, cellHeight = if urls.Length = 2 then 2, 200.0 else 3, 140.0
        let shown = urls |> List.truncate maxGalleryImages
        let hidden = urls.Length - shown.Length
        UniformGrid.create [
            UniformGrid.columns columns
            UniformGrid.margin (Thickness(0.0, 6.0))
            UniformGrid.children [
                for index, url in List.indexed shown do
                    Border.create (opensPicture click url @ [
                        Border.height cellHeight
                        Border.margin (Thickness 2.0)
                        Border.cornerRadius (CornerRadius 6.0)
                        Border.clipToBounds true
                        Border.background (SolidColorBrush(Color.FromArgb(30uy, 100uy, 100uy, 120uy)))
                        ToolTip.tip "Click to see it larger"
                        Border.child (
                            Panel.create [
                                Panel.children [
                                    imageSlot (notePicture click url) cellHeight Stretch.UniformToFill
                                    if hidden > 0 && index = shown.Length - 1 then
                                        Border.create [
                                            Border.background (SolidColorBrush(Color.FromArgb(150uy, 0uy, 0uy, 0uy)))
                                            Border.child (
                                                TextBlock.create [
                                                    TextBlock.text $"+{hidden}"
                                                    TextBlock.fontSize 24.0
                                                    TextBlock.fontWeight FontWeight.SemiBold
                                                    TextBlock.foreground Brushes.White
                                                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                                ])
                                        ]
                                ]
                            ])
                    ])
            ]
        ]

    // A triangle pointing right, in a box of 16 by 16
    let private playTriangle = lazy (Geometry.Parse "M 4.5,2.5 L 13.5,8 L 4.5,13.5 Z")

    /// What a video's card shows of it: the picture the note gives of it (its imeta's "image"
    /// or "thumb"), or else a frame near its start, which libvlc takes; none when note pictures
    /// are not displayed, as taking a frame downloads the start of the video
    let private videoPicture (click: ContentClicks) (url: string) =
        match click.Pictures.NotePictures with
        | DoNotDisplay -> None
        | choice ->
            match click.Media |> Map.tryFind url |> Option.bind Content.previewOf with
            | Some picture -> Some (notePicture click picture)
            | None -> Some (PictureSource.videoFrame choice url)

    /// A video of a note: a card with its picture, a play button and the file's site and name,
    /// which opens the video player. Without a picture the card is dark.
    let videoCard (click: ContentClicks) (url: string) =
        let name, site =
            match System.Uri.TryCreate(url, System.UriKind.Absolute) with
            | true, uri -> System.Uri.UnescapeDataString(Array.last uri.Segments), uri.Host
            | _ -> url, ""
        Border.create (Common.opensOnClick $"{click.Key} {url}" (fun () -> click.OpenVideo url) @ [
            Border.margin (Thickness(0.0, 8.0))
            Border.height 200.0
            Border.cornerRadius (CornerRadius 8.0)
            Border.clipToBounds true
            Border.background (SolidColorBrush(Color.FromRgb(16uy, 17uy, 19uy)))
            ToolTip.tip "Click to play the video"
            Border.child (
                Grid.create [
                    Grid.children [
                        // Whole, between bars, as a player shows it: filling the card would cut
                        // off most of a portrait video
                        match videoPicture click url with
                        | Some source -> (imageSlot source 200.0 Stretch.Uniform |> View.withKey source) :> Types.IView
                        | None -> Panel.create [] :> Types.IView
                        Border.create [
                            Border.verticalAlignment VerticalAlignment.Bottom
                            Border.background (SolidColorBrush(Color.FromArgb(150uy, 0uy, 0uy, 0uy)))
                            Border.padding (Thickness(12.0, 6.0))
                            Border.child (
                                TextBlock.create [
                                    TextBlock.text (if site = "" then name else $"{site} · {name}")
                                    TextBlock.foreground Colors.normalText
                                    TextBlock.fontSize FontSizes.small
                                    TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                ])
                        ]
                        Border.create [
                            Border.width 56.0
                            Border.height 56.0
                            Border.cornerRadius (CornerRadius 28.0)
                            Border.background (SolidColorBrush(Color.FromArgb(170uy, 0uy, 0uy, 0uy)))
                            Border.borderBrush Brushes.White
                            Border.borderThickness (Thickness 1.5)
                            Border.horizontalAlignment HorizontalAlignment.Center
                            Border.verticalAlignment VerticalAlignment.Center
                            Border.child (
                                Path.create [
                                    Path.data playTriangle.Value
                                    Path.width 22.0
                                    Path.height 22.0
                                    Path.stretch Stretch.Uniform
                                    Path.fill Brushes.White
                                    // The triangle's middle is left of its box's
                                    Path.margin (Thickness(4.0, 0.0, 0.0, 0.0))
                                ])
                        ]
                    ]
                ])
        ])

    /// An article's picture, in its frame (`CoverPicture`), a small one enlarged. Its height is
    /// known once it loads: what is below it moves down then.
    let coverImage (click: ContentClicks) (url: string) =
        Border.create (opensPicture click url @ [
            Border.margin (Thickness(0.0, 8.0))
            Border.horizontalAlignment HorizontalAlignment.Center
            Border.cornerRadius (CornerRadius 8.0)
            Border.clipToBounds true
            ToolTip.tip "Click to see it larger"
            Border.child (
                ViewBuilder.Create<CoverPicture>([
                    Image.init (fun (picture: CoverPicture) -> ImageLoader.SetSource(picture, notePicture click url))
                ]))
        ])

    /// A link's preview card, as `preview` says: its picture, title and description, a post of
    /// Twitter/X, a card that waits for it, or a plain link. Previews are requested when the note
    /// arrives (see `Feed.update`), never while drawing.
    let linkPreview (click: ContentClicks) (preview: UrlPreview option) (url: string) : Types.IView =
        match preview with
        | Some (PreviewLoaded data) ->
            // Full preview card with image, title, description, URL
            Border.create [
                Border.margin (Thickness(0.0, 8.0))
                Border.cornerRadius (CornerRadius 8.0)
                Border.background (SolidColorBrush(Color.FromArgb(40uy, 100uy, 100uy, 120uy)))
                Border.borderBrush (SolidColorBrush(Color.FromArgb(60uy, 150uy, 150uy, 150uy)))
                Border.borderThickness (Thickness 1.0)
                Border.cursor (new Cursor(StandardCursorType.Hand))
                Border.onPointerPressed (fun e -> e.Handled <- true; openUrlInBrowser url)
                Border.child (
                    StackPanel.create [
                        StackPanel.orientation Orientation.Vertical
                        StackPanel.children [
                            // Preview image (if available)
                            match data.Image with
                            | Some imgUrl when click.Pictures.LinkPreviewPictures <> DoNotDisplay ->
                                Border.create [
                                    Border.cornerRadius (CornerRadius(8.0, 8.0, 0.0, 0.0))
                                    Border.clipToBounds true
                                    Border.child (imageSlot (previewPicture click imgUrl) 160.0 Stretch.UniformToFill)
                                ]
                            | _ -> ()

                            // Text content
                            StackPanel.create [
                                StackPanel.orientation Orientation.Vertical
                                StackPanel.margin (Thickness 12.0)
                                StackPanel.spacing 4.0
                                StackPanel.children [
                                    // Site name
                                    match data.SiteName with
                                    | Some siteName ->
                                        TextBlock.create [
                                            TextBlock.text siteName
                                            TextBlock.foreground Colors.muted
                                            TextBlock.fontSize FontSizes.tiny
                                        ]
                                    | None -> ()

                                    // Title
                                    match data.Title with
                                    | Some title ->
                                        TextBlock.create [
                                            TextBlock.text title
                                            TextBlock.fontWeight FontWeight.SemiBold
                                            TextBlock.textWrapping TextWrapping.Wrap
                                            TextBlock.maxLines 2
                                        ]
                                    | None -> ()

                                    // Description
                                    match data.Description with
                                    | Some desc ->
                                        let shortDesc = if desc.Length > 150 then desc.Substring(0, 147) + "..." else desc
                                        TextBlock.create [
                                            TextBlock.text shortDesc
                                            TextBlock.foreground Colors.muted
                                            TextBlock.textWrapping TextWrapping.Wrap
                                            TextBlock.fontSize FontSizes.small
                                            TextBlock.maxLines 3
                                        ]
                                    | None -> ()

                                    // URL
                                    TextBlock.create [
                                        TextBlock.text url
                                        TextBlock.foreground Colors.link
                                        TextBlock.fontSize FontSizes.tiny
                                        TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                    ]
                                ]
                            ]
                        ]
                    ]
                )
            ]

        | Some (TweetPreviewLoaded tweet) ->
            // Twitter/X tweet card
            Border.create [
                Border.margin (Thickness(0.0, 8.0))
                Border.cornerRadius (CornerRadius 12.0)
                Border.background (SolidColorBrush(Color.FromArgb(50uy, 29uy, 155uy, 240uy)))
                Border.borderBrush (SolidColorBrush(Color.FromArgb(80uy, 29uy, 155uy, 240uy)))
                Border.borderThickness (Thickness 1.0)
                Border.padding (Thickness 12.0)
                Border.cursor (new Cursor(StandardCursorType.Hand))
                Border.onPointerPressed (fun e -> e.Handled <- true; openUrlInBrowser url)
                Border.child (
                    StackPanel.create [
                        StackPanel.orientation Orientation.Vertical
                        StackPanel.spacing 8.0
                        StackPanel.children [
                            // Header with X logo and author info
                            DockPanel.create [
                                DockPanel.children [
                                    // X logo on the right
                                    TextBlock.create [
                                        TextBlock.dock Dock.Right
                                        TextBlock.text "𝕏"
                                        TextBlock.fontSize 18.0
                                        TextBlock.foreground (SolidColorBrush(Color.FromRgb(29uy, 155uy, 240uy)))
                                    ]
                                    // Author info. X's embed code has no profile picture:
                                    // the author's initial stands in for it
                                    StackPanel.create [
                                        StackPanel.orientation Orientation.Horizontal
                                        StackPanel.spacing 8.0
                                        StackPanel.children [
                                            Border.create [
                                                Border.width 40.0
                                                Border.height 40.0
                                                Border.cornerRadius (CornerRadius 20.0)
                                                Border.background (SolidColorBrush(Color.FromRgb(29uy, 155uy, 240uy)))
                                                Border.child (
                                                    TextBlock.create [
                                                        TextBlock.text (tweet.AuthorName.Trim() |> Seq.tryHead |> Option.map (string >> _.ToUpper()) |> Option.defaultValue "X")
                                                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                                                        TextBlock.verticalAlignment VerticalAlignment.Center
                                                        TextBlock.fontWeight FontWeight.Bold
                                                        TextBlock.foreground Brushes.White
                                                    ]
                                                )
                                            ]
                                            // Name, handle and date
                                            StackPanel.create [
                                                StackPanel.orientation Orientation.Vertical
                                                StackPanel.verticalAlignment VerticalAlignment.Center
                                                StackPanel.children [
                                                    TextBlock.create [
                                                        TextBlock.text tweet.AuthorName
                                                        TextBlock.fontWeight FontWeight.SemiBold
                                                    ]
                                                    TextBlock.create [
                                                        TextBlock.text (
                                                            [ Some tweet.AuthorHandle; tweet.Date ]
                                                            |> List.choose id
                                                            |> List.filter (fun s -> s <> "")
                                                            |> String.concat " · ")
                                                        TextBlock.foreground Colors.muted
                                                        TextBlock.fontSize FontSizes.small
                                                    ]
                                                ]
                                            ]
                                        ]
                                    ]
                                ]
                            ]

                            // Tweet content (a post can be only a photo)
                            TextBlock.create [
                                TextBlock.text tweet.Content
                                TextBlock.isVisible (tweet.Content <> "")
                                TextBlock.textWrapping TextWrapping.Wrap
                                TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                TextBlock.maxLines 8
                            ]

                            // Its first photo or video
                            match tweet.Media with
                            | Some media when click.Pictures.LinkPreviewPictures <> DoNotDisplay ->
                                Border.create [
                                    Border.cornerRadius (CornerRadius 8.0)
                                    Border.clipToBounds true
                                    Border.child (imageSlot (previewPicture click media) 240.0 Stretch.UniformToFill)
                                ]
                            | _ -> ()
                        ]
                    ]
                )
            ]

        | Some PreviewPending ->
            // Show loading indicator
            Border.create [
                Border.margin (Thickness(0.0, 8.0))
                Border.padding (Thickness 12.0)
                Border.cornerRadius (CornerRadius 8.0)
                Border.background (SolidColorBrush(Color.FromArgb(30uy, 100uy, 100uy, 100uy)))
                Border.child (
                    StackPanel.create [
                        StackPanel.orientation Orientation.Vertical
                        StackPanel.spacing 4.0
                        StackPanel.children [
                            TextBlock.create [
                                TextBlock.text "Loading preview..."
                                TextBlock.foreground Colors.muted
                                TextBlock.fontSize FontSizes.small
                            ]
                            TextBlock.create [
                                TextBlock.text url
                                TextBlock.foreground Colors.link
                                TextBlock.fontSize FontSizes.tiny
                                TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                TextBlock.cursor (new Cursor(StandardCursorType.Hand))
                                TextBlock.onPointerPressed (fun e -> e.Handled <- true; openUrlInBrowser url)
                            ]
                        ]
                    ]
                )
            ]

        | Some PreviewNotAvailable | None -> plainLink url
