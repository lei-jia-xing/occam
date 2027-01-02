{
  description = "Occam: Cross-Platform Dependency-Aware SQL Test Case Minimizer";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
  };

  outputs = { self, nixpkgs }:
    let
      supportedSystems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = nixpkgs.lib.genAttrs supportedSystems;
    in
    {
      packages = forAllSystems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          rawPkg = pkgs.haskellPackages.callPackage ./nix/package.nix {
            sqlite = pkgs.sqlite;
          };
          occam = pkgs.haskell.lib.compose.justStaticExecutables rawPkg;
        in
        {
          inherit occam;
          duckdb-test-engine = pkgs.callPackage ./nix/duckdb-test-engine.nix { };
          sqlite-test-engine = pkgs.lib.getLib pkgs.sqlite;
          default = occam;
        }
      );

      apps = forAllSystems (system: {
        occam = {
          type = "app";
          program = "${self.packages.${system}.occam}/bin/occam";
          meta.description = "Cross-Platform Dependency-Aware SQL Test Case Minimizer";
        };
        default = self.apps.${system}.occam;
      });

      overlays.default = final: _prev: {
        occam = self.packages.${final.stdenv.hostPlatform.system}.occam;
      };

      checks = forAllSystems (system: {
        occam = self.packages.${system}.occam;
      });

      devShells = forAllSystems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          duckdb = self.packages.${system}.duckdb-test-engine;
          baseHook = ''
            export OCCAM_DUCKDB_LIB="${duckdb}/lib/libduckdb${pkgs.stdenv.hostPlatform.extensions.sharedLibrary}"
            export OCCAM_PG_QUERY_LIB="${pkgs.libpg_query}/lib/libpg_query${pkgs.stdenv.hostPlatform.extensions.sharedLibrary}"
            export OCCAM_SQLITE_LIB="${pkgs.lib.getLib pkgs.sqlite}/lib/libsqlite3${pkgs.stdenv.hostPlatform.extensions.sharedLibrary}"
            if [ -d .githooks ]; then
              git config core.hooksPath .githooks
            fi
            echo "Occam dev environment ready (GHC $(ghc --numeric-version), Cabal $(cabal --numeric-version))"
          '';
          dhallInputs = with pkgs; [ dhall dhall-json ];
          docInputs = with pkgs; [ lychee rumdl vale typos ];
          # The Buck2 generator still uses Cabal to solve dependencies.
          # Keep the Cabal fallback on Darwin, where the experimental
          # Haskell per-module workflow has not been validated.
          buildTools =
            if pkgs.stdenv.hostPlatform.isLinux
            then [ (pkgs.callPackage ./nix/buck2.nix { }) (pkgs.callPackage ./nix/cabal-buck2.nix { }) ]
            else [ ];
          baseInputs = with pkgs; [
            ghc
            cabal-install
            haskell-language-server
            fourmolu
            hlint
            haskellPackages.cabal-gild
            haskellPackages.weeder
            haskellPackages.stan
            elan
            dhall-yaml
            libpg_query
            sqlite
            pkg-config
            bashInteractive
          ] ++ [ duckdb ] ++ dhallInputs ++ docInputs ++ buildTools;
        in
        {
          dhall = pkgs.mkShell {
            name = "occam-dhall";
            nativeBuildInputs = dhallInputs;
          };

          docs = pkgs.mkShell {
            name = "occam-docs";
            nativeBuildInputs = docInputs;
          };

          default = pkgs.mkShell {
            name = "occam-dev";
            nativeBuildInputs = baseInputs;
            shellHook = baseHook;
          };

          # Full multi-engine syntax conformance shell (zero Dockerfiles; uses
          # prebuilt Nix binaries for ClickHouse 26.8, MySQL 8.4, and MariaDB 11.4).
          syntax = pkgs.mkShell {
            name = "occam-syntax";
            nativeBuildInputs =
              baseInputs
              ++ [
                pkgs.mysql84
                pkgs.mariadb
              ]
              ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [ pkgs.clickhouse-lts ];
            shellHook = ''
              ${baseHook}
              export OCCAM_MYSQLD_BIN="${pkgs.mysql84}/bin/mysqld"
              export OCCAM_MYSQL_CLIENT_BIN="${pkgs.mysql84}/bin/mysql"
              export OCCAM_MARIADBD_BIN="${pkgs.mariadb}/bin/mariadbd"
              export OCCAM_MARIADB_CLIENT_BIN="${pkgs.mariadb}/bin/mariadb"
              export OCCAM_MARIADB_INSTALL_DB_BIN="${pkgs.mariadb}/bin/mariadb-install-db"
              ${pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isLinux ''
                export OCCAM_CLICKHOUSE_BIN="${pkgs.clickhouse-lts}/bin/clickhouse"
              ''}
              echo "Syntax conformance tools ready (MySQL ${pkgs.mysql84.version}, MariaDB ${pkgs.mariadb.version}${pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isLinux ", ClickHouse ${pkgs.clickhouse-lts.version}"})"
            '';
          };
        }
      );
    };
}
