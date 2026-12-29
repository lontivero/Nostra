namespace Nostra

open System
open System.Text
open System.Text.RegularExpressions
open NBitcoin.Secp256k1

/// Lightning invoices (BOLT11, github.com/lightning/bolts/blob/master/11-payment-encoding.md):
/// a bech32 string whose prefix says the network and the amount ("lnbc21210n": 21,210
/// nano-bitcoin), and whose data holds its date, tagged fields (the payment's hash and secret,
/// what it is for, how long it can be paid) and the payee's signature.
module Bolt11 =

    type Network =
        | Bitcoin
        | Testnet
        | Signet
        | Regtest

    type Invoice = {
        /// The invoice as written, in lowercase, without "lightning:" before it
        Text: string
        Network: Network
        /// What it asks for, in millisats; None when the payer says how much (a donation)
        AmountMillisats: int64 option
        CreatedAt: DateTime
        /// When it can no longer be paid: its date and its "x" field, an hour unless it says
        ExpiresAt: DateTime
        /// What it is for ("d"); None when it is empty, or the invoice holds only its hash ("h")
        Description: string option
        /// The payment's hash ("p"), in hex: the wallet gets its preimage as proof of payment
        PaymentHash: string
        /// The node it pays, in hex: its "n" field, or else the key its signature recovers
        Payee: string
    }

    // The prefix: "ln", the network's (BIP-173), then the amount, with no leading zeros, and its
    // multiplier. "bcrt" and "tbs" before "bc" and "tb", which begin them.
    let private prefixRegex = Regex(@"^ln(?<network>bcrt|bc|tbs|tb)(?:(?<amount>[1-9][0-9]*)(?<multiplier>[munp])?)?$", RegexOptions.Compiled)

    // Millisats in one bitcoin, and in one of each multiplier
    let private millisatsPer =
        Map [ "", 100_000_000_000m; "m", 100_000_000m; "u", 100_000m; "n", 100m; "p", 0.1m ]

    let private amountOf (amount: string) (multiplier: string) =
        if amount = "" then Some None
        // A pico-bitcoin amount must be whole millisats: its last digit 0
        elif multiplier = "p" && not (amount.EndsWith "0") then None
        else
            match Decimal.TryParse amount with
            | true, value when value <= 21_000_000m * 100_000_000_000m / millisatsPer[multiplier] ->
                Some (Some (int64 (value * millisatsPer[multiplier])))
            | _ -> None

    /// The amount an invoice asks for, in millisats, read from its prefix alone ("lnbc21210n":
    /// 2,121,000): neither its checksum nor its signature is checked, which `parse` does. None
    /// when the payer says how much, or the prefix is not an invoice's. For an invoice a wallet
    /// has paid already, such as a zap receipt's (NIP-57).
    let amountMillisats (text: string) : int64 option =
        let text = if isNull text then "" else text.Trim().ToLowerInvariant()
        let text = if text.StartsWith "lightning:" then text.Substring 10 else text
        let separator = text.LastIndexOf '1'
        if separator < 1 then None
        else
            let prefix = prefixRegex.Match(text.Substring(0, separator))
            if not prefix.Success then None
            else amountOf prefix.Groups["amount"].Value prefix.Groups["multiplier"].Value |> Option.flatten

    // A number written in 5-bit words, big-endian. Too many words for an int64 make it None.
    let private numberOf (words: byte list) =
        if words.Length > 12 then None
        else Some (words |> List.fold (fun total word -> total * 32L + int64 word) 0L)

    let private bytesOf (words: byte list) = Bech32.toBase256 words |> List.toArray

    // Field types, by the bech32 letter that writes them
    let private paymentHash, paymentSecret, description, descriptionHash, payeeKey, expiry =
        1uy, 16uy, 13uy, 23uy, 19uy, 6uy

    // A field of a fixed length (the hashes, the secret, the key) of another length makes the
    // invoice wrong
    let private fixedLengths = Map [ paymentHash, 52; paymentSecret, 52; descriptionHash, 52; payeeKey, 53 ]

    let rec private fieldsOf (words: byte list) (fields: (byte * byte list) list) =
        match words with
        | [] -> Some (List.rev fields)
        | kind :: high :: low :: rest ->
            let length = int high * 32 + int low
            if rest.Length < length then None
            else fieldsOf (List.skip length rest) ((kind, List.take length rest) :: fields)
        | _ -> None

    // The signature: 64 bytes (r and s) and the recovery id, over the SHA-256 of the prefix and
    // the data before the signature, padded to a whole byte. With an "n" field it must be made by
    // that key, and in low-S form; without, the key it recovers is the payee's.
    let private signerOf (prefix: string) (body: byte list) (signature: byte[]) (payee: byte[] option) =
        let message =
            Array.append (Encoding.UTF8.GetBytes prefix) (Bech32.convertBits body 5 8 Bech32.yesPadding |> List.map byte |> List.toArray)
            |> Security.Cryptography.SHA256.HashData
        let compact = ReadOnlySpan(signature, 0, 64)
        let recoveryId = int signature[64]
        match payee with
        | Some key ->
            match ECPubKey.TryCreate(ReadOnlySpan key, Context.Instance) with
            | true, _, publicKey ->
                match SecpECDSASignature.TryCreateFromCompact compact with
                | true, signature when publicKey.SigVerify(signature, ReadOnlySpan message) -> Some key
                | _ -> None
            | _ -> None
        | None ->
            if recoveryId > 3 then None
            else
                match SecpRecoverableECDSASignature.TryCreateFromCompact(compact, recoveryId) with
                | true, signature ->
                    match ECPubKey.TryRecover(Context.Instance, signature, ReadOnlySpan message) with
                    | true, publicKey -> Some (publicKey.ToBytes true)
                    | _ -> None
                | _ -> None

    /// Reads an invoice, with "lightning:" before it or not, in lowercase or in uppercase (as QR
    /// codes write it). None when it is not one, or one a wallet must refuse: a wrong checksum,
    /// amount or signature; not exactly one payment hash, one secret, and one description or
    /// its hash; a fixed-length field of another length; a description that is not UTF-8.
    /// Feature bits ("9") are left to the wallet that pays it.
    let parse (text: string) : Invoice option =
        let text = if isNull text then "" else text.Trim()
        let text = if text.StartsWith("lightning:", StringComparison.OrdinalIgnoreCase) then text.Substring 10 else text
        let lower = text.ToLowerInvariant()
        let separator = lower.LastIndexOf '1'
        // Bech32 is written in one case
        if (text <> lower && text <> text.ToUpperInvariant()) || separator < 1 then None
        else
        let prefix = lower.Substring(0, separator)
        let prefixMatch = prefixRegex.Match prefix
        let words =
            lower.Substring(separator + 1)
            |> Seq.map (fun c -> if int c < 128 then Bech32.charsetRev[int c] else None)
            |> Seq.toList
        // The date (7 words), the signature (104) and the checksum (6) at least
        if not prefixMatch.Success || words |> List.exists Option.isNone || words.Length < 7 + 104 + 6 then None
        else
        let words = words |> List.choose id
        if not (Bech32.verifyChecksum prefix words) then None
        else
        let data = words |> List.take (words.Length - 6)
        let body = data |> List.take (data.Length - 104)
        let signature = bytesOf (data |> List.skip body.Length)
        let network =
            match prefixMatch.Groups["network"].Value with
            | "bc" -> Bitcoin
            | "tb" -> Testnet
            | "tbs" -> Signet
            | _ -> Regtest
        let amount = amountOf prefixMatch.Groups["amount"].Value prefixMatch.Groups["multiplier"].Value
        let fields = fieldsOf (List.skip 7 body) []
        match amount, fields, numberOf (List.take 7 body) with
        | Some amount, Some fields, Some createdAt ->
            let ofKind kind = fields |> List.filter (fst >> (=) kind) |> List.map snd
            let wrongLength =
                fields |> List.exists (fun (kind, value) ->
                    fixedLengths |> Map.tryFind kind |> Option.exists ((<>) value.Length))
            let text =
                match ofKind description with
                | [ value ] ->
                    try Some (Some (UTF8Encoding(false, true).GetString(bytesOf value)) |> Option.filter ((<>) "")) with _ -> None
                | [] -> Some None
                | _ -> None
            let described = (ofKind description).Length + (ofKind descriptionHash).Length = 1
            let payee = ofKind payeeKey |> List.tryHead |> Option.map bytesOf
            match ofKind paymentHash, ofKind paymentSecret, text with
            | [ hash ], [ _ ], Some text when not wrongLength && described && (ofKind payeeKey).Length <= 1 ->
                signerOf prefix body signature payee
                |> Option.map (fun signer ->
                    let created = DateTimeOffset.FromUnixTimeSeconds(createdAt).UtcDateTime
                    // An hour unless it says, and never past the last date a DateTime holds
                    let seconds =
                        match ofKind expiry with
                        | value :: _ -> numberOf value |> Option.defaultValue Int64.MaxValue
                        | [] -> 3600L
                    let expiresAt =
                        if float seconds >= (DateTime.MaxValue - created).TotalSeconds then DateTime.MaxValue
                        else created.AddSeconds(float seconds)
                    { Text = lower
                      Network = network
                      AmountMillisats = amount
                      CreatedAt = created
                      ExpiresAt = expiresAt
                      Description = text
                      PaymentHash = Utils.toHex (bytesOf hash)
                      Payee = Utils.toHex signer })
            | _ -> None
        | _ -> None

    /// Whether it can no longer be paid
    let isExpired (now: DateTime) (invoice: Invoice) = now >= invoice.ExpiresAt

    /// What a wallet scans in a QR code: the "lightning:" URI in uppercase, which the code holds
    /// in its alphanumeric mode, in fewer modules than lowercase takes
    let uri (invoice: Invoice) = "LIGHTNING:" + invoice.Text.ToUpperInvariant()
