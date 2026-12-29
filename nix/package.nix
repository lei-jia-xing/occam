{ mkDerivation
, aeson
, ansi-terminal
, base
, base16-bytestring
, bytestring
, containers
, cryptohash-sha256
, directory
, duckdb
, fast-logger
, filepath
, hashable
, installShellFiles
, lib
, libpg_query
, makeBinaryWrapper
, optics-core
, optparse-applicative
, process
, QuickCheck
, safe-exceptions
, sqlite
, stdenv
, tasty
, tasty-bench
, tasty-hunit
, tasty-quickcheck
, temporary
, terminal-progress-bar
, text
, time
, transformers
, unix
, unordered-containers
, vector
, enableDuckDB ? true
}:
let
  sharedExt = stdenv.hostPlatform.extensions.sharedLibrary;
  duckdbLibDir = "${lib.getLib duckdb}/lib";
  pgQueryLibDir = "${lib.getLib libpg_query}/lib";
  sqliteLibDir = "${lib.getLib sqlite}/lib";
in
mkDerivation {
  pname = "occam";
  version = "0.5.2"; # x-release-please-version
  src = lib.fileset.toSource {
    root = ./..;
    fileset = lib.fileset.unions [
      ../occam.cabal
      ../cabal.project
      ../LICENSE
      ../README.md
      ../src
      ../app
      ../eval-lib
      ../harness/sqlancer_driver.sh
      ../harness/squirrel_driver.sh
      ../test
      ../bench
      ../benchmarks
      ../completions
      ../config
    ];
  };
  isLibrary = true;
  isExecutable = true;
  enableSeparateDataOutput = false;
  configureFlags = [ "-O2" ];

  libraryHaskellDepends = [
    aeson
    ansi-terminal
    base
    base16-bytestring
    bytestring
    containers
    cryptohash-sha256
    directory
    fast-logger
    filepath
    hashable
    optics-core
    optparse-applicative
    process
    safe-exceptions
    temporary
    terminal-progress-bar
    text
    time
    transformers
    unix
    unordered-containers
    vector
  ];
  executableHaskellDepends = [
    aeson
    base
    bytestring
    containers
    directory
    filepath
    optparse-applicative
    text
    time
    transformers
    unix
  ];
  executableToolDepends = [
    installShellFiles
    makeBinaryWrapper
  ];
  testHaskellDepends = [
    aeson
    base
    bytestring
    containers
    directory
    filepath
    optparse-applicative
    process
    QuickCheck
    safe-exceptions
    tasty
    tasty-hunit
    tasty-quickcheck
    text
    time
    transformers
    unix
    vector
  ];
  testSystemDepends = [
    (lib.getLib duckdb)
    (lib.getLib libpg_query)
    (lib.getLib sqlite)
  ];
  testToolDepends = [
    sqlite
  ];
  benchmarkHaskellDepends = [
    aeson
    base
    bytestring
    containers
    directory
    filepath
    tasty-bench
    text
    transformers
    unix
  ];

  preCheck = ''
    export OCCAM_BIN="$PWD/dist/build/occam/occam"
    export OCCAM_HARNESS_BIN="$PWD/dist/build/occam-harness/occam-harness"
    export OCCAM_DUCKDB_LIB="${duckdbLibDir}/libduckdb${sharedExt}"
    export OCCAM_PG_QUERY_LIB="${pgQueryLibDir}/libpg_query${sharedExt}"
    export OCCAM_SQLITE_LIB="${sqliteLibDir}/libsqlite3${sharedExt}"
  '';

  postInstall = ''
    installShellCompletion --cmd occam \
      --bash completions/occam.bash \
      --zsh completions/_occam \
      --fish completions/occam.fish
    wrapProgram "$out/bin/occam" \
      --set-default OCCAM_SQLITE_LIB "${sqliteLibDir}/libsqlite3${sharedExt}"${lib.optionalString enableDuckDB '' \
      --set-default OCCAM_DUCKDB_LIB "${duckdbLibDir}/libduckdb${sharedExt}"''}
  '';

  homepage = "https://github.com/lei-jia-xing/occam";
  description = "A Dependency-Aware Minimizer for Multi-Statement SQL";
  license = lib.licenses.mit;
  mainProgram = "occam";
}
