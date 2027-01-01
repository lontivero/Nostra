namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Documents
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.Layout
open Avalonia.Media
open Avalonia.Media.Imaging
open AsyncImageLoader
open Nostra
open Nostra.Desktop.Infrastructure
open Styles

/// An article's picture (NIP-23): as wide as the text and as tall as its shape makes it, as
/// njump.me draws it, but in a frame no taller than three quarters of its width, nor than 600. A
/// taller picture is cut equally at its top and bottom, by up to 30% of its height: cut more, it
/// could lose its meaning. One still too tall then is drawn narrower, centered, cut by 30%.
type CoverPicture() as this =
    inherit Image()

    static let frameRatio = 0.75
    static let maxFrameHeight = 600.0
    static let maxCut = 0.3

    do
        this.Stretch <- Stretch.UniformToFill
        this.HorizontalAlignment <- HorizontalAlignment.Center

    /// The size a picture of `picture`'s size is drawn at, given the width there is
    static member Frame(width: float, picture: Size) : Size =
        if picture.Width <= 0.0 || picture.Height <= 0.0 then Size()
        else
            let width = if System.Double.IsInfinity width then picture.Width else width
            let ratio = picture.Height / picture.Width
            let natural = width * ratio
            let tallest = min (width * frameRatio) maxFrameHeight
            if natural <= tallest then Size(width, natural)
            elif tallest / natural >= 1.0 - maxCut then Size(width, tallest)
            else Size(tallest / ((1.0 - maxCut) * ratio), tallest)

    // Until its picture loads it takes no room
    override this.MeasureOverride(available: Size) =
        match this.Source with
        | null -> Size()
        | source -> CoverPicture.Frame(available.Width, source.Size)

    // Its frame, which the picture fills, cut equally on both sides (UniformToFill)
    override _.ArrangeOverride(finalSize: Size) = finalSize

/// Profile pictures, drawn the same everywhere, and the pictures of notes: decoded once per
/// width from the bytes the app keeps, or loaded from their URL
module Pictures =
    // Decoded profile pictures, per picture and width. A note's controls are built again each
    // time it scrolls into view, and FuncUI runs Image.init on every redraw; decoding a picture
    // (some are several MB) at full size each time made both slow.
    let private decodedPictures =
        System.Runtime.CompilerServices.ConditionalWeakTable<byte[], System.Collections.Concurrent.ConcurrentDictionary<int, Bitmap option>>()

    let private decodedPicture (bytes: byte[]) (width: float) =
        // Twice the width it is shown at, so it stays sharp on high-density screens
        let pixels = int (width * 2.0)
        decodedPictures.GetOrCreateValue(bytes).GetOrAdd(pixels, fun pixels ->
            try Some (PictureDecoding.decode (PictureDecoding.ToWidth pixels) bytes)
            with _ -> None)

    /// Create an image from a byte array (cached image data)
    let private imageFromBytes (bytes: byte[]) (width: float) (height: float) (stretch: Stretch) =
        Image.create [
            Image.width width
            Image.height height
            Image.stretch stretch
            Image.init (fun img ->
                img.Source <- decodedPicture bytes width |> Option.map (fun bitmap -> bitmap :> IImage) |> Option.toObj)
        ]

    /// Create an image from URL (async loaded)
    let private imageFromUrl (url: string) (width: float) (height: float) (stretch: Stretch) =
        Image.create [
            Image.width width
            Image.height height
            Image.stretch stretch
            Image.init (fun img -> ImageLoader.SetSource(img, url))
        ]

    /// Create a profile image - uses cached bytes if available, falls back to URL
    let profileImage (profile: UserProfile option) (width: float) (height: float) (stretch: Stretch) =
        match profile with
        | Some p ->
            match p.PictureData, p.Picture with
            | Some bytes, _ ->
                imageFromBytes bytes width height stretch
            | None, Some url ->
                imageFromUrl url width height stretch
            | None, None ->
                Image.create []
        | None ->
            Image.create []

    // The letter a profile picture shows without a picture: the first of the name, "?" without one.
    // A text element, not a char: a name may start with an emoji, two chars.
    let private initialOf (name: string option) =
        name
        |> Option.map _.Trim()
        |> Option.filter ((<>) "")
        |> Option.map (fun name -> System.Globalization.StringInfo.GetNextTextElement(name, 0).ToUpperInvariant())
        |> Option.defaultValue "?"

    /// A round profile picture, `size` across: the picture (its bytes when the app has them, else
    /// its URL) over the author's own color, which shows while it loads or if it fails, or without
    /// one the first letter of `name` on that color. Every profile picture of the app is drawn
    /// here. The image is keyed by its source: FuncUI runs an image's init once, and a picture
    /// that changed while shown kept the old one. `attrs` go on its Border, such as a click.
    let profilePictureOf (size: float) (author: AuthorId option) (name: string option) (data: byte[] option) (url: string option) (attrs: Types.IAttr<Border> list) : Types.IView<Border> =
        Border.create (attrs @ [
            Border.width size
            Border.height size
            Border.cornerRadius (CornerRadius (size / 2.0))
            Border.clipToBounds true
            Border.background (
                match author with
                | Some author -> Colors.avatarFromBytes (AuthorId.toBytes author)
                | None -> Colors.borderColor)
            Border.child (
                match data, url with
                | Some bytes, _ ->
                    imageFromBytes bytes size size Stretch.UniformToFill |> View.withKey $"picture:{size}:bytes:{url}" :> Types.IView
                | None, Some url ->
                    imageFromUrl url size size Stretch.UniformToFill |> View.withKey $"picture:{size}:{url}" :> Types.IView
                | None, None ->
                    // Attrs.avatarText without its size: given twice, a redraw could keep the other
                    TextBlock.create [
                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.foreground Colors.buttonText
                        TextBlock.fontWeight FontWeight.Bold
                        TextBlock.fontSize (size * 0.4)
                        TextBlock.text (initialOf name)
                    ])
        ])

    /// The name a profile shows: its display name, else its name (the first of them not blank)
    let profileName (profile: UserProfile) =
        [ profile.DisplayName; profile.Name ] |> List.choose id |> List.tryFind (System.String.IsNullOrWhiteSpace >> not)

    /// An author's profile picture, from their profile as shown (`profileOf`: without its picture
    /// when profile pictures are not displayed). `author` is None for no one known (an anonymous zap).
    let profilePicture (size: float) (author: AuthorId option) (profile: UserProfile option) (attrs: Types.IAttr<Border> list) : Types.IView<Border> =
        profilePictureOf size author (profile |> Option.bind profileName) (profile |> Option.bind _.PictureData) (profile |> Option.bind _.Picture) attrs

    /// An image downloaded in the background, in a box of fixed height. The picture arrives after
    /// the note is drawn, each time the note scrolls into view: if the box took the picture's
    /// height, the note would grow then and the feed would jump. `source` is its URL, or says
    /// where the picture is kept on disk (see PictureSource).
    let imageSlot (source: string) (height: float) (stretch: Stretch) =
        Image.create [
            Image.height height
            Image.stretch stretch
            Image.init (fun img -> ImageLoader.SetSource(img, source))
        ]
