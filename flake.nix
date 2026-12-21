{
  description = "Hebi4 scripting language";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    rust-overlay = {
      url = "github:oxalica/rust-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = { self, nixpkgs, rust-overlay }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = fn:
        nixpkgs.lib.genAttrs systems (system:
          let
            pkgs = import nixpkgs {
              inherit system;
              overlays = [ (import rust-overlay) ];
            };
          in
          fn pkgs);
    in
    {
      packages = forAllSystems (pkgs:
        let
          stableToolchain = pkgs.rust-bin.stable.latest.default;
          rustPlatform = pkgs.makeRustPlatform {
            cargo = stableToolchain;
            rustc = stableToolchain;
          };
        in
        {
          default = rustPlatform.buildRustPackage {
            pname = "hebi4";
            version = "0.1.0";
            src = self;
            cargoLock.lockFile = ./Cargo.lock;
            cargoBuildFlags = [ "-p" "hebi4-cli" ];
            doCheck = false;
          };
        });

      devShells = forAllSystems (pkgs:
        let
          stableToolchain = pkgs.rust-bin.stable.latest.default.override {
            extensions = [ "rust-src" "clippy" "rust-analyzer" ];
            targets = [ "wasm32-unknown-unknown" ];
          };
          nightlyToolchain = pkgs.rust-bin.nightly.latest.default.override {
            extensions = [ "rust-src" "clippy" "miri" "rust-analyzer" ];
            targets = [ "wasm32-unknown-unknown" ];
          };
          rustWrapper = pkgs.symlinkJoin {
            name = "rust-toolchain-wrapper";
            paths = map (bin: pkgs.writeShellScriptBin bin ''
              case "''${1:-}" in
                +nightly)
                  shift
                  export PATH="${nightlyToolchain}/bin:$PATH"
                  exec "${nightlyToolchain}/bin/${bin}" "$@"
                  ;;
                +stable)
                  shift
                  export PATH="${stableToolchain}/bin:$PATH"
                  exec "${stableToolchain}/bin/${bin}" "$@"
                  ;;
                +*)
                  echo "error: unknown toolchain '$1' (supported: +stable, +nightly)" >&2
                  exit 1
                  ;;
                *)
                  export PATH="${stableToolchain}/bin:$PATH"
                  exec "${stableToolchain}/bin/${bin}" "$@"
                  ;;
              esac
            '') [ "cargo" "rustc" "rustfmt" "rustdoc" ];
          };
          commonTools = with pkgs; [
            just
            cargo-nextest
            cargo-insta
            cargo-deny
            cargo-shear
            wasm-pack
            mdbook
            nodejs
            python3
            lua5_5
            hyperfine
          ] ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [
            pkgs.binutils
          ];
        in
        {
          default = pkgs.mkShell {
            packages = [
              rustWrapper
              stableToolchain
            ] ++ commonTools;
          };
        });
    };
}
