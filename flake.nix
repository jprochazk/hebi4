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
          nightlyRustfmt = pkgs.rust-bin.nightly.latest.rustfmt;
          nightlyToolchain = pkgs.rust-bin.nightly.latest.default.override {
            extensions = [ "rust-src" "clippy" "miri" "rust-analyzer" ];
            targets = [ "wasm32-unknown-unknown" ];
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
              # Put nightly rustfmt before stable so unstable rustfmt flags work in `just fmt`.
              nightlyRustfmt
              stableToolchain
            ] ++ commonTools;
          };

          nightly = pkgs.mkShell {
            packages = [
              nightlyToolchain
            ] ++ commonTools;
          };
        });
    };
}
