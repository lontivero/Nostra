# Zaps (NIP-57)

A zap button is a bolt: after React on every note card a reply can be made to and in a thread's
counts row (`NoteActions.zapButton`, with the sats the note was zapped after it, see Counts), and
on an author's page before their Lightning address, under their NIP-05, which zaps their profile
(`NoteActions.zapProfileButton`, see Author page; an LNURL, lud06, is shown shortened). A click
opens a picker under it, as the react button's (`zapButtonFor`): "Zap X", Public or Private
(`Common.switch`), a button for each amount of App settings > Zaps, and a box for any amount
(Enter or Zap; `ZapAmounts.parse`, with the same reason as App settings > Zaps when it is none,
`ZapAmounts.refusal`). An amount chosen opens the zap dialog over the columns (`ZapDialog.fs`,
Home's `Model.Zap`), which asks the payee's Lightning server for an invoice and shows it as a QR
code for a wallet to scan, with a copy button and "Open in wallet" (a `lightning:` link).
- The button is disabled, with the reason, when the payee's profile has no Lightning address
  (`NoteActions.cannotZap`; `Domain.Profile.Lightning`, `UserProfile.Lightning`: its lud16, else
  its lud06, the first that `Lnurl.payUrl` reads), else when the account cannot sign
  (`Common.needsSecretKey`), as Reply and React are (see Acting as an account). An author page
  acts as its column's account.
- `Feed.ZapRequested` becomes `Feed.Zap`, with a `ZapTarget` (`ZapNote`, `ZapProfile`) and a
  `Nostra.Zap.Privacy`; Home opens the dialog (each with an id, `NextZapId`) and asks App
  (`Home.AskZapInvoice` with the dialog). App's `AppHome` calls `NostrService.zapInvoice` off the
  UI thread (`Lnurl.zapInvoice`, in Nostra): the pay request (LUD-06), its bounds, a zap request
  (kind 9734, not published) sent to the callback, and the invoice checked for the amount asked.
  The request lists where the receipt goes (`App.readRelaysOf`): the payee's read relays, the
  account's, the note's, the shared ones, 10 at most. The answer (`ZapDialog.InvoiceReceived`)
  counts only for the dialog's id: a zap replaced before its invoice came does not show the old one.
- Private: the request is signed with a key made for the zap from the account's secret key, the
  note's id (the profile's key) and the time, and carries the account's own request (kind 9733,
  with the comment) encrypted for the payee in its "anon" tag (`Zap.createPrivateRequest`), as
  Damus and Amethyst make them; the payee reads who paid in those apps, everyone else sees an
  anonymous zap. Receipts of anonymous and private zaps have no `Sender` (a thread says
  "Anonymous"). `Zap.openPrivate` reads one with the payee's or the payer's key; the app does not
  yet, so private zaps to an account, or its own, show as anonymous.
- A server without `allowsNostr` gets no zap request: it gives a plain invoice, and the dialog says
  that no app will count it as a zap (`ZapInvoice.Receipter` None).
- Paid: while the dialog is open App waits for receipts (kind 9735) to the payee on the relays the
  request names (`NostrService.subscribeZapReceipts`, id `zap-receipts-<dialog id>`, closed on
  `Home.ZapClosed`): nothing else asks for the receipt of a profile zap. A receipt from any
  subscription reaches the dialog through `Feed.ZapReceived`; one whose bolt11 is the invoice shown
  (`Zap.Invoice`) and that the payee's server signed (`Zap.Receipter`, the pay request's
  nostrPubkey) turns it to "Paid". A note counts it as any zap; a profile zap counts for no note.
- The invoice says when it expires; once expired, as it expires on screen
  (`LightningInvoice.untilExpiry`, as an invoice's card does), it offers "New invoice"
  (`ZapDialog.Retry`), as a failure does ("No invoice: ...", `Lnurl`'s reason).
- The amounts (`Settings.ZapsTab`, App settings > Zaps) are the app's, for every account:
  `ZapAmounts.defaults` (21, 42, 100, 500, 1000, 2100) until changed, 1 to 1,000,000 sats, 12 at
  most, in order, at least one (`ZapAmounts.normalize`). Saved in settings.json ("zapAmounts");
  App passes them to the feed (`Feed.ZapAmountsChanged`, `FeedRow.ZapAmounts`).
- There is no comment yet (the request's content is empty).
