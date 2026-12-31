{
  description = "wisp - a Lisp-to-WebAssembly compiler";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    rust-overlay = {
      url = "github:oxalica/rust-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    crane.follows = "theater/crane";
    # Current upstream main, verified 2026-10-05. Keep its own build inputs.
    theater.url = "github:colinrozzi/theater/e2546700e00cb8c4a8050f27c62388bd57646483";
  };

  outputs = { self, nixpkgs, flake-utils, rust-overlay, theater, crane }:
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

        # What CI's cargo commands compile that isn't this repo's: every dependency, built by those
        # same commands over empty crates. It changes with the Cargo.tomls, the Cargo.locks and the
        # toolchain, not with the code. There's one for each workspace, Granite's (the shell
        # .#ci), Wisp's compiler's (.#ci-wisp) and the daemon's (.#ci-daemon). The shell has it as
        # $CI_DEPS, and tools/ci-cargo.sh puts it in the workspace's target/.
        craneLib = (crane.mkLib pkgs).overrideToolchain rustToolchain;
        manifests = pkgs.lib.fileset.toSource {
          root = ./.;
          fileset = pkgs.lib.fileset.unions [
            ./Cargo.toml ./Cargo.lock ./src ./wisp-repl
            ./wisp/compiler/Cargo.toml ./wisp/compiler/Cargo.lock ./wisp/compiler/src
            ./wisp/actor/theater-repl/Cargo.toml ./wisp/actor/theater-repl/Cargo.lock
            ./wisp/actor/theater-repl/src ./wisp/actor/theater-repl/build.rs
          ];
        };
        # It's built in the dev shell's environment, so a build script finds nothing changed there.
        ciDeps = { name, dir, cargoLock, commands }:
          self.devShells.${system}.default.overrideAttrs (old: {
          name = "${name}-ci-deps";
          src = craneLib.mkDummySrc { src = manifests; };
          inherit cargoLock;
          nativeBuildInputs = old.nativeBuildInputs ++ [ pkgs.zstd ];
          vendor = craneLib.vendorCargoDeps { inherit cargoLock; };
          phases = [ "unpackPhase" "buildPhase" "installPhase" ];
          buildPhase = ''
            # A build script can name a file by its path here, and cargo then looks whether it is
            # still there: so target/ is made where it stays
            export CARGO_HOME=$PWD/cargo-home CARGO_TARGET_DIR=$out/target
            mkdir -p $CARGO_HOME
            cp $vendor/config.toml $CARGO_HOME/
            cd ${dir}
            cp --no-preserve=mode $cargoLock Cargo.lock
            ${commands}
          '';
          installPhase = ''
            cp $vendor/config.toml $out/
            # without what the empty crates made
            find $out/target \( -name 'granite*' -o -name 'libgranite*' -o -name 'wisp[-_]repl*' \
              -o -name 'wisp[-_]compiler*' -o -name 'libwisp_compiler*' \
              -o -name 'theater[-_]repl*' -o -name 'libtheater_repl*' \) -prune -exec rm -rf {} +
            tar -C $out/target -c . | zstd -T0 -10 -o $out/target.tar.zst
            find $out/target -type f -not -path "*/build/*/out/*" -delete
            find $out/target -type d -empty -delete
          '';
        });
        graniteDeps = ciDeps {
          name = "granite";
          dir = ".";
          cargoLock = ./Cargo.lock;
          commands = ''
            cargo clippy --locked --workspace --all-targets --all-features
            cargo test --locked --no-run --workspace
          '';
        };
        wispDeps = ciDeps {
          name = "wisp-compiler";
          dir = "wisp/compiler";
          cargoLock = ./wisp/compiler/Cargo.lock;
          commands = ''
            cargo clippy --locked --all-targets
            cargo test --locked --no-run
          '';
        };
        daemonDeps = ciDeps {
          name = "theater-repl";
          dir = "wisp/actor/theater-repl";
          cargoLock = ./wisp/actor/theater-repl/Cargo.lock;
          commands = ''
            cargo clippy --locked --all-targets
            cargo test --locked --no-run
          '';
        };
        ciShell = deps: dir: self.devShells.${system}.default.overrideAttrs (old: {
          nativeBuildInputs = old.nativeBuildInputs ++ [ pkgs.zstd ];
          CI_DEPS = "${deps}";
          CI_DIR = dir;
        });

      in {
        devShells.default = pkgs.mkShell {
          inherit buildInputs nativeBuildInputs;

          packages = with pkgs; [
            rustToolchain
            pkg-config
            openssl
            wasmtime
            # wasm-merge: theater-repl's build and `theater-repl bundle` compose the actor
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

        # The dev shell, and a workspace's dependencies, compiled
        devShells.ci = ciShell graniteDeps ".";
        devShells.ci-wisp = ciShell wispDeps "wisp/compiler";
        devShells.ci-daemon = ciShell daemonDeps "wisp/actor/theater-repl";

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
          buildAndTestSubdir = "wisp/actor/theater-repl";
          cargoRoot = "wisp/actor/theater-repl";
          cargoLock = {
            lockFile = ./wisp/actor/theater-repl/Cargo.lock;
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
      });
}
