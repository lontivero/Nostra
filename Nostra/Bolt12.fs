namespace Nostra

open System
open System.Text
open System.Text.RegularExpressions
open NBitcoin.Secp256k1

/// Lightning offers (BOLT12, github.com/lightning/bolts/blob/master/12-offer-encoding.md): a code
/// to pay as many times as wanted, which a wallet turns into an invoice of its own each time by
/// asking the issuer over the network. "lno1" then a TLV stream in bech32's letters, without a
/// checksum, possibly split by "+" and spaces. Invoices and invoice requests ("lni", "lnr") travel
/// between wallets, not in notes: they are not read.
module Bolt12 =

    /// What an offer asks for: millisats, or an amount in another currency (ISO 4217), in its
    /// smallest unit (cents for USD), which the issuer turns into millisats when the wallet asks
    type Amount =
        | Millisats of int64
        | InCurrency of currency: string * amount: int64

    type Offer = {
        /// The offer in lowercase, joined where "+" split it, without "lightning:" before it
        Text: string
        /// The network it is paid on: Bitcoin when it names none or Bitcoin among its chains;
        /// None for chains the app does not know (Liquid...)
        Network: Bolt11.Network option
        /// What it asks for each item; None when the payer chooses (a tip, a donation)
        Amount: Amount option
        Description: string option
        /// Who issues it, as they name themselves ("user@domain", a domain, a name)
        Issuer: string option
        /// After when it can no longer be paid; None when it does not expire
        ExpiresAt: DateTime option
        /// How many items one payment can buy: Some 0 for any number; None for one
        QuantityMax: int64 option
    }

    // The chains, by the hash of their genesis block as the spec writes it
    let private chains =
        Map [ "6fe28c0ab6f1b372c1a6a246ae63f74f931e8365e15a089c68d6190000000000", Bolt11.Bitcoin
              "43497fd7f826957108f4a30fd9cec3aeba79972084e90ead01ea330900000000", Bolt11.Testnet
              "f61eee3b63a380a477a063af32b2bbc97c9ff9f01f2c4225e973988108000000", Bolt11.Signet
              "06226e46111a0b59caaf126043eb5bbf28c34f3a5e332a1fc7b2b73cf188910f", Bolt11.Regtest ]

    // A string of bech32's letters, which "+" and spaces after it may split
    let private joinedRegex = Regex(@"^[0-9a-z]+(?:\+\s*[0-9a-z]+)*$", RegexOptions.Compiled ||| RegexOptions.IgnoreCase)
    let private splitRegex = Regex(@"\+\s*", RegexOptions.Compiled)

    // The 5-bit words as bytes. BIP-173: what is left at the end is at most 4 bits, all zero.
    let private bytesOf (words: byte list) =
        let leftover = words.Length * 5 % 8
        let last = words |> List.tryLast |> Option.defaultValue 0uy
        if leftover > 4 || (int last &&& ((1 <<< leftover) - 1)) <> 0 then None
        else Some (Bech32.toBase256 words |> List.toArray)

    // BOLT1's BigSize, minimally written: its value and the bytes it took
    let private bigSize (bytes: byte[]) (index: int) =
        let left = bytes.Length - index
        if left < 1 then None
        else
            let number count = Seq.init count (fun i -> uint64 bytes[index + 1 + i]) |> Seq.fold (fun n b -> n * 256UL + b) 0UL
            match bytes[index] with
            | b when b < 0xfduy -> Some (uint64 b, 1)
            | 0xfduy when left >= 3 -> Some (number 2, 3) |> Option.filter (fun (n, _) -> n >= 0xfdUL)
            | 0xfeuy when left >= 5 -> Some (number 4, 5) |> Option.filter (fun (n, _) -> n >= 0x10000UL)
            | 0xffuy when left >= 9 -> Some (number 8, 9) |> Option.filter (fun (n, _) -> n >= 0x100000000UL)
            | _ -> None

    // The records of a TLV stream, in strictly increasing types
    let private recordsOf (bytes: byte[]) =
        let rec read index (previous: uint64 option) records =
            if index = bytes.Length then Some (List.rev records)
            else
                match bigSize bytes index with
                | Some (kind, typeSize) when previous |> Option.forall (fun p -> kind > p) ->
                    match bigSize bytes (index + typeSize) with
                    | Some (length, lengthSize) when uint64 (bytes.Length - index - typeSize - lengthSize) >= length ->
                        let start = index + typeSize + lengthSize
                        read (start + int length) (Some kind) ((kind, bytes[start .. start + int length - 1]) :: records)
                    | _ -> None
                | _ -> None
        read 0 None []

    // A truncated u64: big-endian, without leading zeros, so zero has no bytes
    let private tu64 (value: byte[]) =
        if value.Length > 8 || (value.Length > 0 && value[0] = 0uy) then None
        else Some (value |> Array.fold (fun n b -> n * 256UL + uint64 b) 0UL)

    let private utf8 (value: byte[]) =
        try Some (UTF8Encoding(false, true).GetString value) with _ -> None

    let private isPoint (value: byte[]) =
        value.Length = 33
        && (match ECPubKey.TryCreate(ReadOnlySpan value, Context.Instance) with
            | true, _, _ -> true
            | _ -> false)

    // The blinded paths to the issuer: each its first node (a short channel id and a direction,
    // 9 bytes, or a key), the key of the path, and its hops (at least one), each a key and the data
    // encrypted for it. None when one is cut short or holds a key that is no point.
    let private pathsAreRight (value: byte[]) =
        let rec hops index count =
            if count = 0 then Some index
            elif value.Length - index < 35 || not (isPoint value[index .. index + 32]) then None
            else
                let length = int value[index + 33] * 256 + int value[index + 34]
                if value.Length - index - 35 < length then None else hops (index + 35 + length) (count - 1)
        let rec paths index count =
            if index = value.Length then count > 0
            else
                let firstNode =
                    match value[index] with
                    | 0uy | 1uy when value.Length - index >= 9 -> Some 9
                    | 2uy | 3uy when value.Length - index >= 33 && isPoint value[index .. index + 32] -> Some 33
                    | _ -> None
                match firstNode with
                | Some size when value.Length - index - size >= 34 && isPoint value[index + size .. index + size + 32] ->
                    let numberOfHops = int value[index + size + 33]
                    if numberOfHops = 0 then false
                    else
                        match hops (index + size + 34) numberOfHops with
                        | Some next -> paths next (count + 1)
                        | None -> false
                | _ -> false
        paths 0 0

    // The fields the spec defines; another of an even type must be understood, so the offer is refused
    let private known = set [ 2UL; 4UL; 6UL; 8UL; 10UL; 12UL; 14UL; 16UL; 18UL; 20UL; 22UL ]

    /// Reads an offer, with "lightning:" before it or not, in lowercase or uppercase (not mixed),
    /// "+" and the spaces after it removed. None when it is not one, or one a wallet must not answer:
    /// fields out of order or outside the offers' ranges, unknown even fields, a field cut short,
    /// text that is not UTF-8, keys that are no points, an amount of zero or without a
    /// description, a currency without an amount, no issuer key and no path to it, no chains.
    /// Feature bits are left to the wallet that pays it, as for BOLT11 invoices. Whether it
    /// expired is not judged here (`isExpired`).
    let parse (text: string) : Offer option =
        let text = if isNull text then "" else text.Trim()
        let text = if text.StartsWith("lightning:", StringComparison.OrdinalIgnoreCase) then text.Substring 10 else text
        if not (joinedRegex.IsMatch text) || (text <> text.ToLowerInvariant() && text <> text.ToUpperInvariant()) then None
        else
        let joined = splitRegex.Replace(text, "").ToLowerInvariant()
        if not (joined.StartsWith "lno1") then None
        else
        let words = joined.Substring 4 |> Seq.map (fun c -> Bech32.charsetRev[int c]) |> Seq.toList
        if words |> List.exists Option.isNone then None
        else
        match bytesOf (words |> List.choose id) |> Option.bind recordsOf with
        | None | Some [] -> None
        | Some records ->
            let field kind = records |> List.tryPick (fun (k, value) -> if k = kind then Some value else None)
            let inRange (kind: uint64) = (kind >= 1UL && kind <= 79UL) || (kind >= 1_000_000_000UL && kind <= 1_999_999_999UL)
            let allowed = records |> List.forall (fun (kind, _) -> inRange kind && (kind % 2UL = 1UL || known.Contains kind))
            let textField kind = match field kind with Some value -> utf8 value |> Option.map Some | None -> Some None
            let numberField kind = match field kind with Some value -> tu64 value |> Option.map Some | None -> Some None
            let network =
                match field 2UL with
                | None -> Some (Some Bolt11.Bitcoin)
                | Some value when value.Length > 0 && value.Length % 32 = 0 ->
                    let named = value |> Array.chunkBySize 32 |> Array.choose (fun hash -> chains |> Map.tryFind (Utils.toHex hash))
                    if named |> Array.contains Bolt11.Bitcoin then Some (Some Bolt11.Bitcoin)
                    else Some (Array.tryHead named)
                | Some _ -> None
            let issuerId = field 22UL
            let paths = field 16UL
            match network, textField 6UL, numberField 8UL, textField 10UL, textField 18UL, numberField 14UL, numberField 20UL with
            | Some network, Some currency, Some amount, Some description, Some issuer, Some expiry, Some quantity
                when allowed
                     && (amount.IsNone || (amount <> Some 0UL && description.IsSome))
                     && (currency.IsNone || amount.IsSome)
                     && (issuerId.IsSome || paths.IsSome)
                     && issuerId |> Option.forall isPoint
                     && paths |> Option.forall pathsAreRight
                     && amount |> Option.forall (fun a -> a <= uint64 Int64.MaxValue)
                     && quantity |> Option.forall (fun q -> q <= uint64 Int64.MaxValue) ->
                Some {
                    Text = joined
                    Network = network
                    Amount =
                        amount |> Option.map (fun amount ->
                            match currency with
                            | Some code -> InCurrency (code, int64 amount)
                            | None -> Millisats (int64 amount))
                    Description = description |> Option.filter ((<>) "")
                    Issuer = issuer |> Option.filter ((<>) "")
                    // Never past the last date a DateTime holds
                    ExpiresAt = expiry |> Option.map (fun e -> DateTimeOffset.FromUnixTimeSeconds(int64 (min e 253_402_300_799UL)).UtcDateTime)
                    QuantityMax = quantity |> Option.map int64
                }
            | _ -> None

    /// Whether it can no longer be paid: it has an expiry, and that is past
    let isExpired (now: DateTime) (offer: Offer) =
        offer.ExpiresAt |> Option.exists (fun expiry -> now >= expiry)

    /// What a wallet scans in a QR code: the offer in uppercase, as the spec advises for QR codes
    let qrText (offer: Offer) = offer.Text.ToUpperInvariant()
