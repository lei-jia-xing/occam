{ fetchurl, haskell, haskellPackages, lib }:

# Reuse nixpkgs' coherent Cabal 3.18 scope. Only cabal-buck2
# itself is not yet packaged in this nixpkgs snapshot.
let
  hp = haskellPackages;
  cabal = hp.cabal-install;
  scope = cabal.scope;
  version = "0.6.0.0";
  cabal-buck2 = scope.callPackage ({ mkDerivation }: mkDerivation {
    pname = "cabal-buck2";
    inherit version;
    src = fetchurl {
      url = "https://hackage-content.haskell.org/package/cabal-buck2-${version}/cabal-buck2-${version}.tar.gz";
      hash = "sha256-twRQI+y09cI69DnOcpOYwn8cY6tCLFmmUgNqXozHvrQ=";
    };
    isLibrary = true;
    isExecutable = true;
    libraryHaskellDepends = with scope; [
      async base bytestring Cabal Cabal-syntax cabal cabal-install-solver
      containers directory filepath process stm
    ];
    executableHaskellDepends = with scope; [ base Cabal cabal ];
    # Tool bootstrap tests only; Occam's Cabal/Buck2 tests remain enabled.
    doCheck = false;
    description = "Cabal external command for Buck2 builds";
    license = lib.licenses.bsd3;
    mainProgram = "cabal-buck2";
  }) { };
in
haskell.lib.compose.justStaticExecutables cabal-buck2
