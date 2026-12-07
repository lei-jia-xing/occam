# Occam on the Arch User Repository

`occam-bin` repackages the official x86-64 Linux release without building Occam.
DuckDB is optional: install Arch's `duckdb` package for the native DuckDB result
oracle, or set `OCCAM_DUCKDB_LIB` to a compatible shared library. DuckDB parsing
does not need the library.

## Validate on Arch Linux

From this directory, run:

```sh
makepkg --verifysource
makepkg --syncdeps
makepkg --printsrcinfo | diff -u .SRCINFO -
```

For a local install, run `makepkg --install`, then check `occam --version`.

## Update for a new release

1. Update `pkgver` to match the GitHub release tag without its leading `v`,
   and reset `pkgrel` to 1 for a new upstream version.
2. Download the published tarball and its `.sha256` file. Verify the archive
   with `sha256sum -c` and pin its digest in `sha256sums_x86_64`. Check that its
   shared-library requirements still match the package dependencies.
3. Regenerate metadata with `makepkg --printsrcinfo > .SRCINFO`, then run the
   checks above. When ready to publish, copy only `PKGBUILD` and `.SRCINFO` to
   the [AUR package](https://aur.archlinux.org/packages/occam-bin) repository
   (`ssh://aur@aur.archlinux.org/occam-bin.git`, `master` branch).
