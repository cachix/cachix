# Release Checklist

- Edit [CHANGELOG.md](./cachix/CHANGELOG.md)

  Diff: https://github.com/cachix/cachix/compare \
  Fetch messages: `git log --ancestry-path <old_tag>..HEAD`
- Update the [README.md](./README.md) with any `cachix --help` changes
- Bump cachix/cachix.cabal and cachix-api/cachix-api.cabal versions and commit
- Push to GitHub `git push`
- Update link to `https://cachix.org/api/v1/install`

## Releasing secretspec-ipc

The library has its own version. Update its [changelog](./secretspec-ipc/CHANGELOG.md)
and bump the version in [secretspec-ipc.cabal](./secretspec-ipc/secretspec-ipc.cabal)
when releasing changes. Check the dependency bounds in [cachix.cabal](./cachix/cachix.cabal).
Run `cabal check` and `cabal sdist --ignore-project` in `secretspec-ipc/`.

After the builds on `master` pass, the release workflow publishes new versions
to Hackage and tags them as `secretspec-ipc-v<version>`. This does not require
a Cachix version bump or move the Cachix `latest` tag.
