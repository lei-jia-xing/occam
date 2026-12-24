{ buck2, fetchurl, stdenv }:

# cabal-buck2 0.6.0.0 bundles a prelude incompatible with Buck2 2026-12-01.
# Keep the tested release until an upstream generator release supports newer Buck2.
let
  version = "2026-10-15";
  binaries = {
    x86_64-linux = {
      platform = "x86_64-unknown-linux-gnu";
      hashes = {
        buck2 = "sha256-8PIaMe0uJCi2oLRyKoI3KGEFEALUwMyV23kG4zEZ46M=";
        rust-project = "sha256-rAZ+ij8rxCHjYj6Il/QdoqUd7eA/suaHHdE9+Jmdwn0=";
        starlark_fmt = "sha256-7P2tsuZCM18W3lpOkcN6pO1mOFeLi2OH6aC0tyu6cvk=";
      };
    };
    aarch64-linux = {
      platform = "aarch64-unknown-linux-gnu";
      hashes = {
        buck2 = "sha256-DWtEIPXM7cxGycygkYNEjFI8de+zew+OYnpjw0Sz2Aw=";
        rust-project = "sha256-9Ci0JKq/cb8/Fkg7yZh8hxSrs0XKXtmd1cdYAycouIA=";
        starlark_fmt = "sha256-CaBcgdcQjjfIYnF1g371a88Ia3X1+OYfFyI8I0e9D1A=";
      };
    };
  }.${stdenv.hostPlatform.system};
in
buck2.overrideAttrs (old: {
  inherit version;
  srcs = builtins.attrValues (builtins.mapAttrs
    (name: hash: fetchurl {
      url = "https://github.com/facebook/buck2/releases/download/${version}/${name}-${binaries.platform}.zst";
      inherit hash;
    })
    binaries.hashes);
  passthru = old.passthru // {
    prelude = fetchurl {
      url = "https://github.com/facebook/buck2-prelude/archive/9ebf1e1c3d174cabf9886c884ab547cfa64acc81.tar.gz";
      hash = "sha256-wf7UIGPKBeNTSovfZJbiHolkACt7jcIk7Rv9eCb6WYE=";
    };
  };
})
