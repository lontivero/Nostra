# Nostra.Tests

xUnit + FsUnit. Depends on Nostra, Nostra.Ndk and Nostra.Relay, not on Nostra.Desktop.
Run with `dotnet test Nostra.Tests`; filter with `--filter "FullyQualifiedName~Ndk"`.

- One file of tests per module of Nostra (`Bolt11Tests.fs`, `PrivateMessageTests.fs`...).
- `NdkTests.fs` tests Ndk's pure `Update.update`; `EventIndexTests.fs` its index;
  `SpamRulesTests.fs` its CEL rules and the app's default ones (`Nostra.Desktop/spam-rules.cel`,
  linked into `TestData`).
- `TestData/`: the specs' test vectors (BOLT11, BOLT12, NIP-17, NIP-44, NIP-59).
- `FakeHttp.fs`, `EchoServer.fs`: servers on localhost (`HttpListener`) for the HTTP and websocket
  tests (Blossom, NIP-05, NIP-11, LNURL-pay, the relay client).
- Fake relays (`RelayClient`) in Ndk's tests:
  - A fake `RelayClient` in a test must not return from `startListening` while its connection should
    stay open: Ndk takes that for the relay closing it.
  - A fake `RelayClient` in a test has an `authenticate`; `wantingLogin` in `NdkTests.fs` is a
    fake relay that wants a login for everything.
