# Test data from Nix

The files in this directory are copies of test data from
[Nix](https://github.com/NixOS/nix), commit `406cb26` (version 2.37.0).
The tests in `test/Cachix/Nix` read these files to make sure that cachix-api
uses the same formats as Nix.

| Directory      | Source in Nix                                           |
| -------------- | ------------------------------------------------------- |
| `realisation`  | `src/libstore-tests/data/realisation`                   |
| `signature-v2` | `doc/manual/source/protocols/json/schema/signature-v2`  |
| `store-path`   | `src/libstore-tests/data/store-path`                    |

The files in `realisation` are also the examples of the `build-trace-entry-v3`
JSON schema in `doc/manual/source/protocols/json/schema`.

Nix made the signatures in the `*-sig.json` files with the test key
`testSecretKey` in `src/libstore-tests/realisation.cc`.

Do not edit these files. To update them, copy them again from Nix and record
the new commit here.
