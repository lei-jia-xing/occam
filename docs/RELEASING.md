# Releasing Occam

## Baseline and version policy

The first release uses the SemVer tag `v0.1.0`. That historical commit still
says `0.1.0.0` in Cabal, so its binary reports `Occam v0.1.0.0`. Do not retag
it or create a four-component alias. For later releases, the version in Cabal
and the Nix derivation matches the exact three-component tag without its
leading `v`. The Release Please manifest records the previous release as
`0.1.0`. The `simple` release strategy also updates the plain `version.txt`
file; the executable still takes its version from Cabal.

Merge the integration after the first GitHub release is published.
[Release Please's version parser][version-parser] takes the first three
version components, and its [manifest lookup][manifest] expects the normalized
tag. The inline and block markers let its Generic updater update the Cabal and
Nix versions along with the changelog and manifest. The working tree begins
with three-component versions so the updater does not leave a trailing `.0`.

## Normal release

1. Once GitHub Actions is available, the repository owner must explicitly
   allow **GitHub Actions to create and approve pull requests** in the Actions
   workflow permissions. This permits creation of the Release PR; the workflow
   does not approve it. An organization policy may prevent enabling this
   setting. No personal access token or other secret is required.
2. Conventional commits on `main` update one Release PR. Review the
   changelog and version changes; **merge the Release PR only when ready to
   release**. Release Please then creates the tag at that commit and a draft
   GitHub release.
3. The same workflow invokes the Linux asset build. Do not wait for a tag
   push workflow: [GitHub suppresses most downstream workflow events][token]
   caused by `GITHUB_TOKEN`. Verify any required checks on a bot-created
   Release PR before merging; depending on repository settings, a workflow
   run may require approval or a manual run.

The build checks out the tag (not the later tip of `main`), verifies the
commit and binary version, and stages
`occam-vMAJOR.MINOR.PATCH-linux-x86_64.tar.gz` and its `.sha256` sidecar.
The release stays a draft until both uploaded asset digests match the files
the workflow verified. It does not overwrite published assets.

## Recovery

If build or upload fails, the tag and draft can remain. Resolve the failure
and run **Release** manually from `main` with the existing `tag_name`.
A retry reuses a matching draft upload; a conflicting asset is an error,
not silently replaced. Inspect the draft and remove only incorrect draft
assets before retrying. A published release with both expected assets
needs no update; a partial already-published release needs manual
inspection. The workflow never makes up a tag or replaces a conflicting one.

If Actions cannot run, this integration cannot open a PR or publish
assets. It does not bypass billing or approval settings. The maintainer can
still release manually: build from the verified tag, include the executable,
README and license in the Linux archive, generate its SHA-256 sidecar, and
upload both files to a draft before publishing it.

[version-parser]: https://github.com/googleapis/release-please/blob/main/src/version.ts
[manifest]: https://github.com/googleapis/release-please/blob/main/docs/manifest-releaser.md
[token]: https://docs.github.com/en/actions/how-tos/write-workflows/choose-when-workflows-run/trigger-a-workflow#triggering-a-workflow-from-a-workflow
