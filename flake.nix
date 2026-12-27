{
  description = "Non-blocking LSP client for many servers per buffer";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    treefmt-nix.url = "github:numtide/treefmt-nix";
    keg.url = "github:conao3/keg.el";
    elsmith.url = "github:conao3/rust-elsmith";
    elsmith.inputs.nixpkgs.follows = "nixpkgs";
    touchstone.url = "github:conao3/rust-lsp-touchstone";
    touchstone.inputs.nixpkgs.follows = "nixpkgs";
    vow = {
      url = "github:conao3/vow.el";
      flake = false;
    };
  };

  outputs =
    inputs@{ self, flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "x86_64-linux"
        "aarch64-darwin"
      ];

      imports = [ inputs.treefmt-nix.flakeModule ];

      perSystem =
        { pkgs, system, ... }:
        let
          emacs = pkgs.emacs31;
          vow = emacs.pkgs.trivialBuild {
            pname = "vow";
            version = "0.2.0";
            src = inputs.vow;
          };
          pkg = emacs.pkgs.trivialBuild {
            pname = "vowls";
            version = "0.2.1";
            packageRequires = [ vow ];
            src = pkgs.lib.cleanSourceWith {
              src = ./.;
              filter =
                path: _:
                !(builtins.elem (baseNameOf path) [
                  "test"
                  "test-out"
                  "bench"
                  ".claude-dev"
                  ".github"
                  "docs"
                  "images"
                ]);
            };
          };
          emacsWithPackage = emacs.pkgs.withPackages (_: [ pkg ]);
          # The Emacs the benchmark runs: eglot and lsp-mode from nixpkgs (their versions
          # are recorded in the results), lsp-mode byte-compiled with plists as its
          # performance guide recommends.
          benchEmacs = emacs.pkgs.withPackages (
            epkgs: with epkgs; [
              corfu
              rust-mode
              eglot
              eglot-booster
              (lsp-mode.overrideAttrs (old: {
                env = (old.env or { }) // {
                  LSP_USE_PLISTS = "true";
                };
              }))
              pkg
            ]
          );
          bench = pkgs.writeShellApplication {
            name = "vowls-bench";
            runtimeInputs = [
              pkgs.git
              pkgs.xvfb
              pkgs.openbox
              pkgs.python3
              pkgs.emacs-lsp-booster
              pkgs.coreutils
              pkgs.gnugrep
              pkgs.gnused
              pkgs.gawk
              pkgs.xdotool
            ];
            text = ''
              export VOWLS_BENCH_EMACS=${benchEmacs}/bin/emacs
              export VOWLS_BENCH_NIXPKGS_REV=${inputs.nixpkgs.rev}
              export VOWLS_BENCH_REV="''${VOWLS_BENCH_REV:-${self.shortRev or self.dirtyShortRev or "unknown"}}"
              export VOWLS_BENCH_DIR="''${VOWLS_BENCH_DIR:-${./bench}}"
              exec bash ${./bench/vowls-bench} "$@"
            '';
          };
        in
        {
          checks.default = pkg;

          packages.default = pkgs.writeShellApplication {
            name = "vowls";
            text = ''exec ${emacsWithPackage}/bin/emacs -Q --eval "(require 'vowls)" "$@"'';
          };

          packages.bench = bench;
          apps.bench = {
            type = "app";
            program = "${bench}/bin/vowls-bench";
          };

          devShells.default = pkgs.mkShell {
            packages = [
              emacs
              pkgs.gnumake
              pkgs.jq
              pkgs.python3
              pkgs.ruff
              pkgs.ty
              (inputs.elsmith.packages.${system}.default.overrideAttrs { doCheck = false; })
              inputs.keg.packages.${system}.default
              (inputs.touchstone.packages.${system}.default.overrideAttrs { doCheck = false; })
            ];
          };

          treefmt.programs.nixfmt.enable = true;
        };
    };
}
