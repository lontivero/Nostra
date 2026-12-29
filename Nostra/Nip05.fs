namespace Nostra

open System
open System.Net.Http
open System.Threading.Tasks
open Thoth.Json.Net

/// NIP-05 addresses: "name@domain", which the domain maps to a public key in its
/// /.well-known/nostr.json. "_@domain" is the domain's own, often written as the domain alone.
[<RequireQualifiedAccess>]
module Nip05 =

    /// An address, in lowercase
    type Address = { Name: string; Domain: string }

    // A domain alone, with a dot inside: no path, query or user after it
    let private isDomain (domain: string) =
        domain.Contains '.' && not (domain.StartsWith '.') && not (domain.EndsWith '.')
        && match Uri.TryCreate($"https://{domain}/", UriKind.Absolute) with
           | true, NonNull uri -> uri.Authority = domain
           | _ -> false

    /// Reads an address typed or written in a profile: "name@domain", "@" before it or not, in
    /// any case. None when it is not one: without a name, a domain with a dot inside, or with spaces.
    let parse (text: string) : Address option =
        let text = if isNull text then "" else text.Trim().TrimStart('@').ToLowerInvariant()
        match text.Split '@' with
        | [| name; domain |] when name <> "" && not (text |> Seq.exists Char.IsWhiteSpace) && isDomain domain ->
            Some { Name = name; Domain = domain }
        | _ -> None

    /// An address as it is written: "name@domain"
    let text (address: Address) = $"{address.Name}@{address.Domain}"

    /// Where the domain says what key its name has
    let url (address: Address) =
        Uri $"https://{address.Domain}/.well-known/nostr.json?name={Uri.EscapeDataString address.Name}"

    /// The key a domain's answer gives the address's name: {"names": {"bob": "<hex key>"}}.
    /// Names are told apart regardless of case.
    let keyIn (address: Address) (json: string) : Result<AuthorId, string> =
        // A key that is not text is still a name the domain knows
        let key = Decode.oneOf [ Decode.map Some Decode.string; Decode.succeed None ]
        match Decode.fromString (Decode.field "names" (Decode.keyValuePairs key)) json with
        | Error _ -> Error $"{address.Domain} answered with something that is not a NIP-05 document"
        | Ok names ->
            let key =
                names
                |> List.tryFind (fun (name, _) -> name = address.Name)
                |> Option.orElse (names |> List.tryFind (fun (name, _) -> String.Equals(name, address.Name, StringComparison.OrdinalIgnoreCase)))
                |> Option.map snd
            match key with
            | None -> Error $"{address.Domain} does not know {address.Name}"
            | Some key ->
                match key |> Option.map (fun key -> AuthorId.parse (key.ToLowerInvariant())) with
                | Some (Ok author) -> Ok author
                | _ -> Error $"{address.Domain} gives {address.Name} something that is not a public key"

    /// Asks the address's domain for its key (`url`, `keyIn`). As NIP-05 says, a redirection is
    /// not followed: whoever answers for the domain must be the domain.
    let lookup (client: HttpClient) (address: Address) : Async<Result<AuthorId, string>> = async {
        let! cancellation = Async.CancellationToken
        let asked = url address
        // In a task, a failed request throws its own exception: through Async.AwaitTask it comes
        // as an AggregateException, and a timeout cancels the whole computation
        let ask = task {
            try
                use request = new HttpRequestMessage(HttpMethod.Get, asked)
                request.Headers.Add("User-Agent", Client.userAgent)
                use! response = client.SendAsync(request, cancellation)
                let answered = response.RequestMessage |> Option.ofObj |> Option.bind (fun request -> Option.ofObj request.RequestUri)
                if answered |> Option.exists (fun answered -> answered <> asked) || (int response.StatusCode >= 300 && int response.StatusCode < 400) then
                    return Error $"{address.Domain} sent the request elsewhere, which NIP-05 does not follow"
                elif not response.IsSuccessStatusCode then
                    return Error $"{address.Domain} answered {int response.StatusCode} {response.ReasonPhrase}"
                else
                    let! json = response.Content.ReadAsStringAsync(cancellation)
                    return keyIn address json
            with
            | :? TaskCanceledException when not cancellation.IsCancellationRequested ->
                return Error $"{address.Domain} did not answer in time"
            | :? HttpRequestException as ex ->
                return Error $"{address.Domain} could not be reached: {ex.GetBaseException().Message}"
            // Not a cancellation of the caller's, which goes on as one
            | ex when not (ex :? OperationCanceledException) ->
                return Error $"{address.Domain} could not be asked: {ex.GetBaseException().Message}"
        }
        return! Async.AwaitTask ask
    }
