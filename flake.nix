{
  description = "wisp - a Lisp-to-WebAssembly compiler";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    rust-overlay = {
      url = "github:oxalica/rust-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Current upstream main, verified 2026-10-05. Keep its own build inputs.
    theater.url = "github:colinrozzi/theater/e2546700e00cb8c4a8050f27c62388bd57646483";
  };

  outputs = { self, nixpkgs, flake-utils, rust-overlay, theater }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        overlays = [ (import rust-overlay) ];
        pkgs = import nixpkgs {
          inherit system overlays;
        };

        # Rust toolchain with WASM target
        rustToolchain = pkgs.rust-bin.stable.latest.default.override {
          extensions = [ "rust-src" "rust-analyzer" ];
          targets = [ "wasm32-unknown-unknown" ];
        };

        # Build inputs
        buildInputs = with pkgs; [
          openssl
        ] ++ lib.optionals stdenv.isDarwin [
          darwin.apple_sdk.frameworks.Security
          darwin.apple_sdk.frameworks.SystemConfiguration
        ];

        nativeBuildInputs = with pkgs; [
          pkg-config
          rustToolchain
        ];

      in {
        devShells.default = pkgs.mkShell {
          inherit buildInputs nativeBuildInputs;

          packages = with pkgs; [
            rustToolchain
            pkg-config
            openssl
            wasmtime
            # wasm-merge: legacy-host's build and `theater-repl bundle` compose the actor
            # with granite-crypto (Pack's compose)
            binaryen
          ];

          shellHook = ''
            echo "wisp development environment"
            echo "  cargo build --release     Build wisp compiler"
            echo "  cargo run -- compile X    Compile a .wisp file"
            echo "  cargo test                Run tests"
          '';
        };

        # The compiler: nix profile install github:colinrozzi/wisp
        packages.default = pkgs.rustPlatform.buildRustPackage {
          pname = "granite";
          version = "0.1.0";

          src = pkgs.lib.cleanSourceWith {
            src = ./.;
            filter = path: type:
              pkgs.lib.cleanSourceFilter path type
              && !(builtins.elem (builtins.baseNameOf path)
                [ "target" "compiled" ".direnv" ".jj" ]);
          };

          cargoLock = {
            lockFile = ./Cargo.lock;
          };

          inherit nativeBuildInputs buildInputs;

          # CI runs the tests; here they would be most of the time an install takes.
          doCheck = false;

          meta = with pkgs.lib; {
            description = "Granite, a typed S-expression language that compiles to WebAssembly";
            license = licenses.mit;
            mainProgram = "granite";
          };
        };

        packages.granite = self.packages.${system}.default;

        # The released theater-repl: a static musl binary, built from the
        # pinned flake.lock and Cargo.lock so that any builder (the desktop's
        # runner, GitHub's Actions) makes the same bytes, and a release can be
        # checked by comparing sha256s (experiment field/SPEC-release.md).
        # The version stamp comes from THEATER_REPL_VERSION, the release tag:
        #   THEATER_REPL_VERSION=v0.1.N nix build --impure .#theater-repl-static
        packages.theater-repl-static = let
          version = let v = builtins.getEnv "THEATER_REPL_VERSION"; in if v == "" then "v0.0.0-dev" else v;
          spkgs = pkgs.pkgsStatic;
        in spkgs.rustPlatform.buildRustPackage {
          pname = "theater-repl";
          inherit version;
          src = pkgs.lib.cleanSourceWith {
            src = ./.;
            filter = path: type:
              pkgs.lib.cleanSourceFilter path type
              && !(builtins.elem (builtins.baseNameOf path)
                [ "target" "compiled" ".direnv" ".jj" "result" ]);
          };
          buildAndTestSubdir = "wisp/actor/legacy-host";
          cargoRoot = "wisp/actor/legacy-host";
          cargoLock = {
            lockFile = ./wisp/actor/legacy-host/Cargo.lock;
            allowBuiltinFetchGit = true;
          };
          nativeBuildInputs = with pkgs; [ cmake perl pkg-config binaryen ];
          THEATER_REPL_VERSION = version;
          doCheck = false;
          postInstall = ''
            mv $out/bin/theater-repl $out/bin/theater-repl-linux-x86_64
            mv $out/bin/theater-repl-mcp $out/bin/theater-repl-mcp-linux-x86_64
          '';
          meta.mainProgram = "theater-repl-linux-x86_64";
        };

        packages.theater = theater.packages.${system}.theater;
        # the wasm-merge every build composes the actor with, pinned by flake.lock (release.yml)
        packages.binaryen = pkgs.binaryen;

        apps.theater = {
          type = "app";
          program = "${self.packages.${system}.theater}/bin/theater";
        };

        devShells.theater = pkgs.mkShell {
          inputsFrom = [ self.devShells.${system}.default ];
          packages = [ self.packages.${system}.theater ];
        };

          packages.update-theater = pkgs.writeShellScriptBin "update-theater" ''
            set -e
            VERSION="''${1:?Usage: nix run .#update-theater <version> (e.g. v0.3.1)}"

            echo "Updating theater to $VERSION..."

            # Update all Cargo.toml files
            find . -name "Cargo.toml" -not -path "*/target/*" \
              -exec ${pkgs.gnused}/bin/sed -i \
                "s|colinrozzi/theater\.git\", tag = \"[^\"]*\"|colinrozzi/theater.git\", tag = \"$VERSION\"|g" {} \;
            echo "  Updated Cargo.toml files"

            echo ""
            echo "Theater updated to $VERSION. Changes:"
            git diff --stat
          '';
      });
}
