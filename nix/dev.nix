# Development commands. Each one runs from anywhere inside the repository.
#
#   cv-db-start   start a private PostgreSQL in .dev/pg, socket only, and
#                 create the curriculum_vitae database
#   cv-db-stop    stop it
#   cv-backup     dump the dev database into a directory and verify the
#                 dump by restoring it into a scratch database. The
#                 directory is the argument, or the first line of
#                 .dev/backup-dir. Keeps the newest 30 dumps there, or the
#                 number in .dev/backup-keep.
#   cv-restore    restore a dump into the dev database. The database it
#                 replaces is kept under another name, never dropped.
#   cv-frontend   compile the frontend and bundle it into frontend/dist
#   cv-run        run the backend against the dev database, serving
#                 frontend/dist on http://127.0.0.1:8080. When
#                 .dev/backup-dir exists it runs cv-backup first. A GitHub
#                 token in .dev/github-token, a TMDb key in .dev/tmdb-key
#                 and the work calendar's published link in
#                 .dev/work-calendar-url are used when those files exist.
#                 The place search answers from the local gazetteer and
#                 sends nothing anywhere, unless .dev/geocoder-url holds
#                 the address of a Photon server.
{ pkgs, name, psCommand, fonts, gazetteer }:

let
  inherit (pkgs) lib;

  postgresql = pkgs.postgresql;
  major = lib.versions.major postgresql.version;
  tools = import ./backup.nix { inherit pkgs postgresql; };

  root = ''
    ROOT="$(${pkgs.git}/bin/git rev-parse --show-toplevel 2>/dev/null || pwd)"
    DEV="$ROOT/.dev"
    mkdir -p "$DEV"
  '';

  # A PostgreSQL data directory opens only with the major version that
  # made it. A nixpkgs update can move pkgs.postgresql to a new major, and
  # then this shell cannot start .dev/pg. Nothing is lost when that
  # happens; this guard stops before touching the directory and prints the
  # steps that move the data across with cv-backup and cv-restore.
  versionGuard = ''
    export PGDATA="$DEV/pg"
    if [ -f "$PGDATA/PG_VERSION" ]; then
      made="$(cat "$PGDATA/PG_VERSION")"
      if [ "$made" != "${major}" ]; then
        cat >&2 <<EOF
    The database in $PGDATA was made by PostgreSQL $made.
    This shell has PostgreSQL ${major}, which cannot open it. Nothing was changed.

    To move the data to PostgreSQL ${major}, run these from the repository, in order:
      nix shell nixpkgs#postgresql_$made --command pg_ctl --pgdata=$PGDATA --log=$PGDATA/server.log start
      cv-backup
      nix shell nixpkgs#postgresql_$made --command pg_ctl --pgdata=$PGDATA stop
      mv $PGDATA $PGDATA-$made
      cv-db-start
      cv-restore <the dump that cv-backup printed>

    cv-backup uses pg_dump ${major}, which reads older servers. The old directory stays at $PGDATA-$made until you remove it.
    EOF
        exit 1
      fi
    fi
  '';

  cv-db-start = pkgs.writeShellApplication {
    name = "cv-db-start";
    runtimeInputs = [ postgresql pkgs.coreutils pkgs.gnugrep ];
    text = ''
      ${root}
      ${versionGuard}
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
      echo "PostgreSQL ${major} is running. Socket directory: $PGDATA"
    '';
  };

  cv-db-stop = pkgs.writeShellApplication {
    name = "cv-db-stop";
    runtimeInputs = [ postgresql pkgs.coreutils ];
    text = ''
      ${root}
      ${versionGuard}
      pg_ctl stop --wait
    '';
  };

  cv-backup = pkgs.writeShellApplication {
    name = "cv-backup";
    runtimeInputs = [ tools.backup postgresql pkgs.coreutils ];
    text = ''
      ${root}
      host="$DEV/pg"
      if [ "$#" -gt 1 ]; then
        echo "usage: cv-backup [DIRECTORY]" >&2
        exit 2
      fi
      directory="''${1:-}"
      if [ -z "$directory" ] && [ -s "$DEV/backup-dir" ]; then
        directory="$(head -n 1 "$DEV/backup-dir")"
      fi
      if [ -z "$directory" ]; then
        echo "Name a directory: cv-backup DIRECTORY." >&2
        echo "Or write one into $DEV/backup-dir; it becomes the default, and cv-run then backs up at every start." >&2
        exit 2
      fi
      directory="''${directory/#\~/$HOME}"
      keep=30
      if [ -s "$DEV/backup-keep" ]; then
        keep="$(head -n 1 "$DEV/backup-keep")"
      fi
      if ! pg_isready --host="$host" --quiet; then
        echo "The dev database is not running. Start it with cv-db-start." >&2
        exit 1
      fi
      exec cv-pg-backup --host "$host" --database curriculum_vitae --directory "$directory" --keep "$keep"
    '';
  };

  cv-restore = pkgs.writeShellApplication {
    name = "cv-restore";
    runtimeInputs = [ tools.restore postgresql pkgs.coreutils ];
    text = ''
      ${root}
      ${versionGuard}
      if [ "$#" -ne 1 ]; then
        echo "usage: cv-restore FILE" >&2
        exit 2
      fi
      if ! pg_isready --host="$PGDATA" --quiet; then
        echo "The dev database is not running. Start it with cv-db-start." >&2
        exit 1
      fi
      exec cv-pg-restore --host "$PGDATA" --database curriculum_vitae "$1"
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
    runtimeInputs = [ pkgs.typst pkgs.pandoc pkgs.coreutils cv-backup ];
    text = ''
      ${root}
      if [ -s "$DEV/backup-dir" ]; then
        echo "Backing up before start, into the directory named in $DEV/backup-dir"
        if ! cv-backup; then
          echo "WARNING: the backup above failed. Starting anyway; run cv-backup by hand once the cause is fixed." >&2
        fi
      else
        echo "No backup directory in $DEV/backup-dir: cv-run does not back up at start"
      fi
      if [ ! -f "$DEV/share-secret" ]; then
        head -c 48 /dev/urandom > "$DEV/share-secret"
        chmod 600 "$DEV/share-secret"
      fi
      export CV_DATABASE_URL="host=$DEV/pg dbname=curriculum_vitae"
      export CV_SECRET_FILE="$DEV/share-secret"
      export CV_TYPST_BIN="${pkgs.typst}/bin/typst"
      export CV_TEMPLATE_DIR="$ROOT/backend/templates"
      export CV_STATIC_DIR="$ROOT/frontend/dist"
      export CV_FONT_DIR="${fonts}"
      export CV_PANDOC_BIN="${pkgs.pandoc}/bin/pandoc"
      export CV_GAZETTEER_DIR="${gazetteer}"
      # The place search answers from the gazetteer above with no request
      # to anywhere. Only a server address in .dev/geocoder-url sends it
      # elsewhere.
      if [ -s "$DEV/geocoder-url" ] && [ "$(head -n 1 "$DEV/geocoder-url")" != "off" ]; then
        CV_GEOCODER_URL="$(head -n 1 "$DEV/geocoder-url")"
        export CV_GEOCODER_URL
        echo "Place search: the Photon server at $CV_GEOCODER_URL (from $DEV/geocoder-url). What you type in a place box is sent there. Delete that file to search on this machine only."
      else
        echo "Place search: local, from the gazetteer in the Nix store. Nothing is sent anywhere."
      fi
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
  scripts = [ cv-db-start cv-db-stop cv-backup cv-restore cv-frontend cv-run cv-test ];
}
