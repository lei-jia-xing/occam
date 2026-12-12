{
  lib,
  stdenv,
  fetchurl,
  makeWrapper,
  patchelf,
  python3,
}:
let
  version = "2.0.1";
  # Use the same upstream release for the CLI and the test suite's C API.
  assets = {
    x86_64-linux = {
      platform = "linux-amd64";
      cliHash = "sha256-tnYmi+TTnk5BqQRELJeWyZFOZFzAhcdQXwSPLJkrXso=";
      libraryHash = "sha256-4lUCYS/tUzokO2HyOipXTarQMOfoiQYiKl8Ksw0Gdp4=";
    };
    aarch64-linux = {
      platform = "linux-arm64";
      cliHash = "sha256-hON4kfzEXIh+MCIPUaSRSZXNgXQTnof479MRrIPJVqc=";
      libraryHash = "sha256-gR6LTQIm9eUx9YOq3HmAcP+zOzUOOCO+VjouvrLGhZM=";
    };
    x86_64-darwin = {
      platform = "osx-amd64";
      cliHash = "sha256-9jExtuHmne0aVeC5by8dd2WOTPW2ZjRkh8knggpNU8U=";
      libraryHash = "sha256-4S8XTvAVdVkOxuJ6XUdTCGgKnhUpJpFiPZhIwPxam6g=";
    };
    aarch64-darwin = {
      platform = "osx-arm64";
      cliHash = "sha256-eAncHqkhXbU/dr3VOeOBhsIxC2o7WABYG/ZYdgSFVqo=";
      libraryHash = "sha256-1x5IADUPETW8P4Ci5cvMAeGZygN1nt9aN22zCLUUs0E=";
    };
  };
  asset = assets.${stdenv.hostPlatform.system};
  archive = component: hash: fetchurl {
    url = "https://github.com/duckdb/duckdb/releases/download/v${version}/duckdb-${component}-${asset.platform}.tar.gz";
    inherit hash;
  };
  cli = archive "cli" asset.cliHash;
  library = archive "shared-libs" asset.libraryHash;
  sharedLibrary = "libduckdb${stdenv.hostPlatform.extensions.sharedLibrary}";
in
stdenv.mkDerivation {
  pname = "duckdb-test-engine";
  inherit version;
  dontUnpack = true;
  dontStrip = true;
  dontPatchELF = true;
  nativeBuildInputs = lib.optionals stdenv.hostPlatform.isLinux [ makeWrapper patchelf ];

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/bin" "$out/lib"
    tar -xf ${cli}
    tar -xf ${library}
    install -m755 "${sharedLibrary}" "$out/lib/${sharedLibrary}"
    ${if stdenv.hostPlatform.isLinux then ''
      # Rewriting the upstream CLI's ELF interpreter crashes it on x86_64.
      # Invoke the Nix loader explicitly and patch only the library's rpath.
      mkdir -p "$out/libexec"
      install -m755 duckdb "$out/libexec/duckdb"
      makeWrapper ${stdenv.cc.bintools.dynamicLinker} "$out/bin/duckdb" \
        --add-flags "--library-path ${stdenv.cc.cc.lib}/lib $out/libexec/duckdb"
      patchelf --set-rpath "${stdenv.cc.cc.lib}/lib" "$out/lib/${sharedLibrary}"
    '' else ''
      install -m755 duckdb "$out/bin/duckdb"
    ''}
    runHook postInstall
  '';

  doInstallCheck = stdenv.buildPlatform.canExecute stdenv.hostPlatform;
  installCheckPhase = ''
    runHook preInstallCheck
    export HOME="$TMPDIR"
    cliVersion=$("$out/bin/duckdb" -no-agent -batch -csv -noheader :memory: 'SELECT version()')
    echo "DuckDB CLI: $cliVersion"
    test "$cliVersion" = "v${version}"

    # Occam loads libduckdb directly; a working CLI alone is insufficient.
    ${python3.interpreter} - "$out/lib/${sharedLibrary}" <<'PY'
    import ctypes, sys
    db = ctypes.CDLL(sys.argv[1])
    db.duckdb_library_version.restype = ctypes.c_char_p
    version = db.duckdb_library_version().decode()
    print("DuckDB C API:", version)
    if version != "v${version}":
        sys.exit("unexpected libduckdb version")
    PY
    runHook postInstallCheck
  '';
}
