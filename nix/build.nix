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

      # The fonts the templates use beside the ones built into Typst: Inter
      # and Source Serif 4, both under the SIL Open Font License. Typst is
      # run with --ignore-system-fonts and this directory as its font path,
      # so a PDF is set in the same fonts on every machine that runs the
      # same flake.lock. The files are copied, not linked, into one flat
      # directory.
      fonts = pkgs.runCommand "${name}-fonts" { } ''
        mkdir -p "$out"
        find ${pkgs.inter}/share/fonts ${pkgs.source-serif}/share/fonts \
          -type f \( -name '*.ttc' -o -name '*.otf' -o -name '*.ttf' \) \
          -exec cp {} "$out/" \;
        test -n "$(ls -A "$out")"
      '';

      # Every template compiled against a sample document, with the same
      # Typst flags the backend uses. A template that stops compiling
      # fails `nix flake check` instead of failing at publish time.
      templateCheck = pkgs.runCommand "${name}-templates" { nativeBuildInputs = [ pkgs.typst pkgs.jq ]; } ''
        set -euo pipefail
        for id in $(jq -r '.[].templateTypst' ${templates}/templates.json); do
          work="$(mktemp -d)"
          cp ${templates}/_shared/* "$work/"
          cp ${templates}/"$id"/* "$work/"
          cp ${../backend/test/fixtures/sample-document.json} "$work/document.json"
          typst compile --root "$work" --ignore-system-fonts --font-path ${fonts} "$work/main.typ" "$work/out.pdf"
          test -s "$work/out.pdf"
          echo "compiled $id"
        done
        mkdir -p "$out"
      '';

      # The place search's data: the world's cities, towns and villages
      # from GeoNames (geonames.org, CC BY 4.0), as three tab-separated
      # files the backend reads at start. The source is the geonamescache
      # 3.0.2 wheel on PyPI, which packages the GeoNames dumps as JSON; it
      # is fetched once by hash at build time, and only its data files are
      # used. GeoNames' own download address is not used because the file
      # there changes daily and cannot be pinned by hash. At run time the
      # place search reads these files and makes no request to anywhere.
      geonamesData = pkgs.fetchurl {
        url = "https://files.pythonhosted.org/packages/48/c2/52f1b29de8839b4b55cd2641dfd722a6a94953d74fa82514e26084a92318/geonamescache-3.0.2-py3-none-any.whl";
        hash = "sha256-uDDolC8tWMfmh4Lc9N/y/+jEEEo17oge0a1AI87826Q=";
      };

      gazetteer = pkgs.runCommand "${name}-gazetteer" { nativeBuildInputs = [ pkgs.unzip pkgs.jq ]; } ''
        bash ${./gazetteer.sh} ${geonamesData} ${./gazetteer-regions.tsv} "$out"
      '';

      dev = import ./dev.nix { inherit pkgs name fonts gazetteer; psCommand = ps.command { }; };

    in
    {
      packages = {
        default = backend;
        inherit backend frontend;
      };

      checks = {
        backend-tests = backendFlake.packages."${name}:test:${name}-tests";
        inherit frontend;
        templates = templateCheck;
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
          pkgs.pandoc
          pkgs.postgresql
        ] ++ dev.scripts;
        shellHook = ''
          echo "curriculum-vitae dev shell. Commands: cv-db-start, cv-db-stop, cv-backup, cv-restore, cv-frontend, cv-run, cv-test"
        '';
      };

      # What the NixOS module needs besides the two packages.
      legacyPackages.${name} = {
        inherit templates fonts gazetteer;
        typst = pkgs.typst;
        pandoc = pkgs.pandoc;
      };
    };

in
{
  inherit perSystem;
  systems = [ "x86_64-linux" "aarch64-linux" ];
}
