# secretspec-ipc

A Haskell client for the [SecretSpec resolver protocol](https://secretspec.dev/reference/resolver-protocol/)
on Linux and macOS. Add `secretspec-ipc` to your Cabal `build-depends` and install
SecretSpec 0.21 or newer at runtime.

## Read a credential

Pass absolute paths to a trusted `secretspec` executable and the project manifest.
This example checks whether the project supplies a token without printing it.

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Data.Maybe (isJust)
import SecretSpec.IPC

hasToken :: FilePath -> FilePath -> IO Bool
hasToken binary project = do
  let options = Options
        { executable = binary
        , clientName = "example"
        , clientVersion = "1.0"
        , manifest = Path project
        , provider = Nothing
        , profile = Nothing
        , scope = Nothing
        , reason = Just "Check access"
        }
  withResolver options ReadOnly $ \resolver ->
    isJust <$> get resolver (Purpose "example" "check") "API_TOKEN"
```

## Sessions and errors

Each `withResolver` launches a private process for one manifest, profile, provider,
scope and audit reason. `ReadOnly` starts `serve --read-only`. `ReadWrite` verifies
write support before entering the callback. Requests run one at a time.
`get` accepts inline text values and returns `Nothing` for missing or undeclared
names. `set` succeeds only after a stored response. A lost reply leaves the
write outcome unknown, so the client never retries it. Handle `ResolverError`
to report failures without exposing provider diagnostics.

The client supports local stdio sessions and value credentials. Path leases,
interactive callbacks, deletion and remote transports are outside this subset.
