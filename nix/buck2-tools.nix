{ toolPkgs, buck2 }:

# Reuse nixpkgs-tools' coherent Cabal 3.18 scope. Only cabal-buck2
# itself is not yet packaged in this nixpkgs snapshot.
let
  hp = toolPkgs.haskellPackages;
  cabal = hp.cabal-install;
  scope = cabal.scope;
  version = "0.6.0.0";
  cabal-buck2 = hp.mkDerivation {
    pname = "cabal-buck2";
    inherit version;
    src = toolPkgs.fetchurl {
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
    license = toolPkgs.lib.licenses.bsd3;
    mainProgram = "cabal-buck2";
  };
  # Expose only the tool executables to the project shell. Their libraries
  # use the separate tool GHC and must not populate Occam's package environment.
  executables = toolPkgs.runCommand "occam-cabal-tools" { } ''
    mkdir -p "$out/bin"
    ln -s ${cabal}/bin/cabal "$out/bin/cabal"
    ln -s ${cabal-buck2}/bin/cabal-buck2 "$out/bin/cabal-buck2"
  '';
in
assert cabal.version == "3.18.1.0";
assert buck2.version == "2026-10-15";
[ executables buck2 ]
