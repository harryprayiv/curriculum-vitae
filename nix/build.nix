{ inputs }:

let
  inherit (inputs) haskellNix purs-nix;

  name = "curriculum-vitae";

  perSystem = system:
    let
      pkgs = import haskellNix.inputs.nixpkgs-unstable {
        inherit system;
        inherit (haskellNix) config;
        overlays = [ haskellNix.overlay ];
      };
      lib = pkgs.lib;

      # ── Haskell ─────────────────────────────────────────────────────────
      haskellProject = pkgs.haskell-nix.project' {
        src = ../backend;
        compiler-nix-name = "ghc910";
        inputMap = {
          "https://hackage.haskell.org/" = inputs.hackage;
        };
        shell = {
          tools = {
            cabal = { };
            haskell-language-server = { };
            fourmolu = { };
          };
          buildInputs = with pkgs; [ pkg-config postgresql.lib zlib ];
        };
        modules = [{
          packages.postgresql-libpq.flags.use-pkg-config = true;
        }];
      };

      backendFlake = haskellProject.flake { };
      backend = backendFlake.packages."${name}:exe:${name}";

      # ── PureScript ──────────────────────────────────────────────────────
      purs-nix-instance = purs-nix { inherit system; };

      inherit (inputs.ps-tools.legacyPackages.${system}.for-0_15)
        purescript purs-tidy purescript-language-server;

      psDependencies = import ./purs-deps.nix { inherit inputs purs-nix-instance; };

      ps = purs-nix-instance.purs {
        dir = ../frontend;
        dependencies = psDependencies;
        inherit purescript;
        nodejs = pkgs.nodejs;
      };

      # The built frontend: index.html, app.css and one bundled app.js.
      # Compiled by purs through purs-nix and bundled by esbuild. No npm.
      frontend = pkgs.runCommand "${name}-frontend" {
        nativeBuildInputs = [ (ps.command { }) purescript pkgs.nodejs pkgs.esbuild ];
        src = lib.cleanSourceWith {
          src = ../frontend;
          filter = path: _type:
            let base = baseNameOf path;
            in !(builtins.elem base [ "output" "dist" ".spago" "node_modules" ]);
        };
      } ''
        set -euo pipefail
        cp -r "$src/." workdir
        chmod -R +w workdir
        cd workdir
        purs-nix compile
        test -f output/Main/index.js
        printf 'import { main } from "./output/Main/index.js";\nmain();\n' > entry.js
        mkdir -p "$out"
        esbuild entry.js --bundle --format=iife --platform=browser --minify --outfile="$out/app.js"
        cp static/index.html static/app.css "$out/"
      '';

      templates = ../backend/templates;

      dev = import ./dev.nix { inherit pkgs name; psCommand = ps.command { }; };

    in
    {
      packages = {
        default = backend;
        inherit backend frontend;
      };

      checks = {
        backend-tests = backendFlake.packages."${name}:test:${name}-tests";
        inherit frontend;
      };

      devShells.default = pkgs.mkShell {
        inherit name;
        inputsFrom = [ backendFlake.devShells.default ];
        buildInputs = [
          (ps.command { })
          purescript
          purs-tidy
          purescript-language-server
          pkgs.esbuild
          pkgs.nodejs
          pkgs.typst
          pkgs.postgresql
        ] ++ dev.scripts;
        shellHook = ''
          echo "curriculum-vitae dev shell. Commands: cv-db-start, cv-db-stop, cv-backup, cv-restore, cv-frontend, cv-run, cv-test"
        '';
      };

      # What the NixOS module needs besides the two packages.
      legacyPackages.${name} = {
        inherit templates;
        typst = pkgs.typst;
      };
    };

in
{
  inherit perSystem;
  systems = [ "x86_64-linux" "aarch64-linux" ];
}
