namespace Nostra

open Thoth.Json.Net

[<CompiledName("ProfileT")>]
type Profile =
    { Name : string
      About : string
      Picture : string
      Additional : (string * JsonValue) list }

module Profile =

    let additional (fieldName : string) (profile : Profile) =
        profile.Additional |> List.tryFind (fun (k, _) -> k = fieldName ) |> Option.map (fun (_, v) -> v.ToString())

    let nip05 = additional "nip05"
    let displayName = additional "display_name"
    let banner = additional "banner"
    let lud06 = additional "lud06"
    let lud16 = additional "lud16"

    module Decode =
        let profile : Decoder<Profile> =
            // The others, "banner" among them, are kept in Additional
            let commonFieldNames = ["name"; "about"; "picture"]
            // NIP-01 makes every field optional, and profiles leave fields out, set them to null
            // or give them other types. Such a field reads as "" instead of rejecting the profile.
            let commonField (get: Decode.IGetters) name =
                get.Optional.Field name (Decode.oneOf [ Decode.string; Decode.succeed "" ])
                |> Option.defaultValue ""
            let commonFieldsDecoder = Decode.object (fun get ->
                { Name = commonField get "name"
                  About = commonField get "about"
                  Picture = commonField get "picture"
                  Additional = []
                })
            let additionalFieldsDecoder : Decoder<(string * JsonValue) list> =
                Decode.keyValuePairs Decode.value
                |> Decode.map (List.filter (fun (name, _) -> not (List.contains name commonFieldNames)))

            Decode.map2 (fun common additional -> { common with Additional =  additional })
                commonFieldsDecoder
                additionalFieldsDecoder

    module Encode =
        let profile (profile : Profile) =
            [ "name", Encode.string profile.Name
              "about", Encode.string profile.About
              "picture", Encode.string profile.Picture
            ] @ [for k, v in profile.Additional do k, v]
            |> Encode.object

    /// The fields of a profile's content (NIP-01, NIP-24) as a person edits them: each a text, set
    /// or taken out, with the content's other fields kept as they were, in their order. Clients put
    /// fields of their own there, which a profile published again must not lose.
    module Fields =
        open System.IO
        open Newtonsoft.Json
        open Newtonsoft.Json.Linq

        // Fields some clients still write, which NIP-24 deprecates for the one named: changing that
        // one changes them too, where the content has them
        let private deprecated =
            Map [ "display_name", [ "displayName" ]; "name", [ "username" ] ]

        // The content's fields as written: dates stay text, and numbers keep their digits
        let private parse (content: string) =
            try
                use reader =
                    new JsonTextReader(
                        new StringReader(content),
                        DateParseHandling = DateParseHandling.None,
                        FloatParseHandling = FloatParseHandling.Decimal)
                match JToken.ReadFrom reader with
                | :? JObject as fields -> fields
                | _ -> JObject()
            with _ -> JObject()

        /// The fields that hold text, by name. Content that is not a JSON object has none.
        let read (content: string) : Map<string, string> =
            (parse content).Properties()
            |> Seq.choose (fun property ->
                match property.Value with
                | :? JValue as value when value.Type = JTokenType.String ->
                    match value.Value with
                    | :? string as text -> Some (property.Name, text)
                    | _ -> None
                | _ -> None)
            |> Map.ofSeq

        /// The text of a field: "" when the content lacks it or it holds something else
        let text (name: string) (fields: Map<string, string>) =
            fields |> Map.tryFind name |> Option.defaultValue ""

        /// The content with each of `changes` made: a field set to its text, or taken out when the
        /// text is empty. The other fields stay as they were; content that is not a JSON object is
        /// replaced by the fields changed.
        let withChanges (changes: (string * string) list) (content: string) : string =
            let fields = parse content
            for name, value in changes do
                let aliases = deprecated |> Map.tryFind name |> Option.defaultValue []
                for field in name :: (aliases |> List.filter fields.ContainsKey) do
                    if value = "" then fields.Remove field |> ignore
                    else fields[field] <- JValue(value)
            fields.ToString Formatting.None
