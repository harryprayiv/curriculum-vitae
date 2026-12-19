# Development commands. Each one runs from anywhere inside the repository.
#
#   cv-db-start   start a private PostgreSQL in .dev/pg, socket only, and
#                 create the curriculum_vitae database
#   cv-db-stop    stop it
#   cv-frontend   compile the frontend and bundle it into frontend/dist
#   cv-run        run the backend against the dev database, serving
#                 frontend/dist on http://127.0.0.1:8080. A GitHub token in
#                 .dev/github-token, a TMDb key in .dev/tmdb-key and the
#                 work calendar's published link in .dev/work-calendar-url
#                 are used when those files exist.
#   cv-test       run the backend tests
{ pkgs, name, psCommand }:

let
  root = ''
    ROOT="$(${pkgs.git}/bin/git rev-parse --show-toplevel 2>/dev/null || pwd)"
    DEV="$ROOT/.dev"
    mkdir -p "$DEV"
  '';

  cv-db-start = pkgs.writeShellApplication {
    name = "cv-db-start";
    runtimeInputs = [ pkgs.postgresql pkgs.coreutils ];
    text = ''
      ${root}
      export PGDATA="$DEV/pg"
      if [ ! -f "$PGDATA/PG_VERSION" ]; then
        initdb --auth=trust --username="$USER" --encoding=UTF8 >/dev/null
        {
          echo "listen_addresses = '''"
          echo "unix_socket_directories = '$PGDATA'"
        } >> "$PGDATA/postgresql.conf"
      fi
      if ! pg_ctl status >/dev/null 2>&1; then
        pg_ctl start --wait --log="$PGDATA/server.log" >/dev/null
      fi
      if ! psql --host="$PGDATA" --dbname=postgres --tuples-only --command="SELECT 1 FROM pg_database WHERE datname = 'curriculum_vitae'" | grep -q 1; then
        createdb --host="$PGDATA" curriculum_vitae
      fi
      echo "PostgreSQL is running. Socket directory: $PGDATA"
    '';
  };

  cv-db-stop = pkgs.writeShellApplication {
    name = "cv-db-stop";
    runtimeInputs = [ pkgs.postgresql ];
    text = ''
      ${root}
      PGDATA="$DEV/pg" pg_ctl stop --wait
    '';
  };

  cv-frontend = pkgs.writeShellApplication {
    name = "cv-frontend";
    runtimeInputs = [ psCommand pkgs.esbuild pkgs.nodejs pkgs.coreutils ];
    text = ''
      ${root}
      cd "$ROOT/frontend"
      purs-nix compile
      # entry.js sits inside output/, so the import is relative to output/.
      printf 'import { main } from "./Main/index.js";\nmain();\n' > output/entry.js
      mkdir -p dist
      esbuild output/entry.js --bundle --format=iife --platform=browser --outfile=dist/app.js
      cp static/index.html static/app.css dist/
      echo "Frontend built in $ROOT/frontend/dist"
    '';
  };

  cv-run = pkgs.writeShellApplication {
    name = "cv-run";
    runtimeInputs = [ pkgs.typst pkgs.coreutils ];
    text = ''
      ${root}
      if [ ! -f "$DEV/share-secret" ]; then
        head -c 48 /dev/urandom > "$DEV/share-secret"
        chmod 600 "$DEV/share-secret"
      fi
      export CV_DATABASE_URL="host=$DEV/pg dbname=curriculum_vitae"
      export CV_SECRET_FILE="$DEV/share-secret"
      export CV_TYPST_BIN="${pkgs.typst}/bin/typst"
      export CV_TEMPLATE_DIR="$ROOT/backend/templates"
      export CV_STATIC_DIR="$ROOT/frontend/dist"
      if [ -s "$DEV/github-token" ]; then
        export CV_GITHUB_TOKEN_FILE="$DEV/github-token"
        echo "Using the GitHub token in $DEV/github-token"
      else
        echo "No GitHub token in $DEV/github-token: GitHub allows 60 requests an hour, one per repository on import"
      fi
      if [ -s "$DEV/tmdb-key" ]; then
        export CV_TMDB_KEY_FILE="$DEV/tmdb-key"
      fi
      if [ -s "$DEV/work-calendar-url" ]; then
        export CV_WORK_CALENDAR_URL_FILE="$DEV/work-calendar-url"
        echo "Using the work calendar link in $DEV/work-calendar-url"
      else
        echo "No work calendar link in $DEV/work-calendar-url: calendar sync is off; .ics upload still works"
      fi
      cd "$ROOT/backend"
      exec cabal run ${name}
    '';
  };

  cv-test = pkgs.writeShellApplication {
    name = "cv-test";
    text = ''
      ${root}
      cd "$ROOT/backend"
      exec cabal test --test-show-details=direct
    '';
  };

in
{
  scripts = [ cv-db-start cv-db-stop cv-frontend cv-run cv-test ];
}
