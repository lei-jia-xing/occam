{ lib, haskellPackages, haskell, buck2, fetchurl, runCommand, gnutar, gzip }:

# Build the tools in one coherent Haskell package scope, separate from
# Occam's GHC/HLS packages. Cabal-syntax types (e.g. PackageIdentifier)
# are shared with hackage-security, and must have the same unit identity.
let
  toolPackages = haskellPackages.override (old: {
    overrides = lib.composeExtensions (old.overrides or (_: _: { })) (self: super:
      let
        # Bootstrap tool executables only; Occam's tests are unchanged.
        mkWithFlags = pkg: ver: hash: flags: deps:
          let
            name = "${pkg}-${ver}";
            archive = fetchurl {
              url = "https://hackage-content.haskell.org/package/${name}/${name}.tar.gz";
              inherit hash;
            };
            # Verify the actual source tarball's flat hash before unpacking.
            source = runCommand "${name}-source" {
              nativeBuildInputs = [ gnutar gzip ];
            } ''
              mkdir "$out"
              tar -xzf ${archive} --strip-components=1 -C "$out"
            '';
          in
          haskell.lib.dontCheck (self.callCabal2nixWithOptions pkg source {
            extraCabal2nixOptions = flags;
          } deps);
        mk = pkg: ver: hash: mkWithFlags pkg ver hash "";
      in
      {
        process = super.process_1_6_28_0;

        Cabal-syntax = mk "Cabal-syntax" "3.18.2.0"
          "sha256-yRrZBxXgJLOqRWASv1OlKQCkRyVmhDvN00lq77I2GNI=" { };
        Cabal = mk "Cabal" "3.18.2.0"
          "sha256-DalIYI9r1rN6HNNZkAaKw5DjsZKEFndBN1ckTMP/ef8=" { };
        cabal-install-solver = mk "cabal-install-solver" "3.18.1.0"
          "sha256-xssSR6il3dZfs0CjmoV1GtnKrQgRvTwa3XNN/NBZLMY=" { };
        hooks-exe = mk "hooks-exe" "3.18"
          "sha256-LEi7qSD1fVmFCrP55yPD78npgBCVSogHJuSZ1NXXeEw=" { };
        semaphore-compat = mk "semaphore-compat" "2.0.1"
          "sha256-7Idk0UbbYuil3Fb6eP/9JIeTEjXfDhZRnG+ZPIFCCRk=" { };
        hackage-security = mkWithFlags "hackage-security" "0.6.4.0"
          "sha256-BeGC4aCWgTje3pnk6W7TxHygBW76sBGM40KI4VMSk9E="
          "--flag=Cabal-syntax" { };
        cabal-install = mk "cabal-install" "3.18.1.0"
          "sha256-flw/XlP3yR+f+PD7B1V053JWLQ7rQAxALH2Sd1WPCCE=" {
            # These upstream Cabal self-test libraries are not on Hackage.
            # The locked nixpkgs cabal-install uses the same null arguments.
            Cabal-QuickCheck = null;
            Cabal-described = null;
            Cabal-tests = null;
            Cabal-tree-diff = null;
          };
        cabal-buck2 = mk "cabal-buck2" "0.6.0.0"
          "sha256-twRQI+y09cI69DnOcpOYwn8cY6tCLFmmUgNqXozHvrQ=" { };
      });
  });
in
# Do not silently upgrade the bundled prelude out from under cabal-buck2.
assert buck2.version == "2026-10-15";
[ toolPackages.cabal-install toolPackages.cabal-buck2 buck2 ]
