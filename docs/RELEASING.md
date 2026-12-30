# Releasing Occam

## Version policy

Releases use three-component SemVer tags (`vMAJOR.MINOR.PATCH`). Cabal, the Nix
derivation, the Release Please manifest, and `version.txt` track that exact
version without the leading `v` (the executable reads its version from Cabal).
The historical `v0.1.0` commit still says `0.1.0.0` in Cabal, so do not retag
it or add a four-component alias.

[Release Please's version parser][version-parser] takes the first three
components, and its [manifest lookup][manifest] expects the normalized tag.
Inline and block markers keep Cabal and Nix in sync with the changelog and
manifest.

## Normal release

1. Repository Actions settings must allow **GitHub Actions to create and
   approve pull requests** so Release Please can open the Release PR (no PAT
   or extra secret is needed).
2. Conventional commits on `main` update one Release PR. Check required CI
   checks (bot-created PRs may need approval), review the changelog and
   version bumps, and **merge only when ready to release**. Release Please
   then tags that commit and creates a draft GitHub release.
3. The same workflow builds the Linux release assets rather than relying on a
   tag-push workflow, because [GitHub suppresses most downstream events][token]
   triggered by `GITHUB_TOKEN`.

The build checks out the tag, verifies the commit and binary version, and
uploads `occam-vMAJOR.MINOR.PATCH-linux-x86_64.tar.gz` plus its `.sha256`
sidecar. The release stays a draft until both uploaded digests match, and it
never overwrites published assets.

After publication, [update and validate the Arch package](../packaging/aur/occam-bin/README.md#update-for-a-new-release).
Release Please does not update the AUR recipe or its copy in this repository.

## Recovery

If build or upload fails, run **Release** manually from `main` with the
existing `tag_name`. Matching draft uploads are reused; conflicting assets
fail instead of being replaced, so remove only incorrect draft assets before
retrying. A partial already-published release requires manual inspection.

For a manual release without Actions, build from the verified tag, archive the
executable with `README.md` and `LICENSE`, generate the `.sha256` sidecar, and
upload both to a draft before publishing.

[version-parser]: https://github.com/googleapis/release-please/blob/main/src/version.ts
[manifest]: https://github.com/googleapis/release-please/blob/main/docs/manifest-releaser.md
[token]: https://docs.github.com/en/actions/how-tos/write-workflows/choose-when-workflows-run/trigger-a-workflow#triggering-a-workflow-from-a-workflow
