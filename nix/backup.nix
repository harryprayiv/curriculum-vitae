# Backup and restore tools for the curriculum-vitae database.
#
#   cv-pg-backup  --host SOCKET_DIR --database NAME --directory DIR [--keep N]
#   cv-pg-restore --host SOCKET_DIR --database NAME [--owner ROLE] FILE
#
# Used by the dev shell (nix/dev.nix) and by the NixOS module
# (nix/module.nix). Each caller passes the PostgreSQL its server runs, so
# the dump tools always match the server's major version.
#
# A backup is a pg_dump custom-format archive of the whole database: the
# event log, snapshots with their PDFs, share tokens, applications and
# import staging. Before a dump is kept it is restored into a scratch
# database, that copy is dumped again, and the two dumps must have the
# same content. A dump that does not restore is reported as an error and
# deleted.
#
# A restore never overwrites anything. The dump goes into a new database,
# and only when that succeeds are the names swapped in one transaction:
# the old database is renamed NAME_before_<time> and kept.
{ pkgs, postgresql }:

let
  common = ''
    umask 077

    fail() {
      echo "error: $*" >&2
      exit 1
    }

    # Runs one SQL statement against the maintenance database, with psql
    # variables, so names are quoted by psql and never pasted into SQL.
    sql() {
      local statement="$1"
      shift
      printf '%s\n' "$statement" | psql --host="$host" --dbname=postgres --no-psqlrc --quiet --tuples-only --no-align --set=ON_ERROR_STOP=1 "$@"
    }

    database_exists() {
      [ "$(sql "SELECT count(*) FROM pg_database WHERE datname = :'name'" --set=name="$1")" = "1" ]
    }

    # One line per table in the public schema: name and row count.
    row_counts() {
      local query
      query="$(psql --host="$host" --dbname="$1" --no-psqlrc --tuples-only --no-align --set=ON_ERROR_STOP=1 --command="SELECT string_agg(format('SELECT %L AS t, count(*) AS n FROM public.%I', tablename, tablename), ' UNION ALL ') FROM pg_tables WHERE schemaname = 'public'")"
      if [ -z "$query" ]; then
        echo "  (no tables)"
        return
      fi
      psql --host="$host" --dbname="$1" --no-psqlrc --tuples-only --no-align --field-separator=' ' --set=ON_ERROR_STOP=1 --command="SELECT t, n FROM ($query) AS c ORDER BY t" | sed 's/^/  /'
    }
  '';

  backup = pkgs.writeShellApplication {
    name = "cv-pg-backup";
    runtimeInputs = [ postgresql pkgs.coreutils pkgs.findutils pkgs.gnugrep pkgs.gnused ];
    text = ''
      ${common}

      usage() {
        echo "usage: cv-pg-backup --host SOCKET_DIR --database NAME --directory DIR [--keep N]" >&2
        echo "  --keep N  after a good backup, delete all but the newest N dumps in DIR (0 keeps all)" >&2
        exit 2
      }

      host=""
      database=""
      directory=""
      keep="0"
      while [ "$#" -gt 0 ]; do
        case "$1" in
          --host) host="''${2:-}"; shift 2 || usage ;;
          --database) database="''${2:-}"; shift 2 || usage ;;
          --directory) directory="''${2:-}"; shift 2 || usage ;;
          --keep) keep="''${2:-}"; shift 2 || usage ;;
          *) usage ;;
        esac
      done
      if [ -z "$host" ] || [ -z "$database" ] || [ -z "$directory" ]; then
        usage
      fi
      case "$keep" in
        "" | *[!0-9]*) usage ;;
      esac

      database_exists "$database" || fail "there is no database $database at $host"

      # The directory must exist already. Creating it here would write into
      # an empty mount point when a NAS or external disk is not mounted.
      [ -d "$directory" ] || fail "$directory does not exist. Create it once yourself; it is not created here, so an unmounted disk is never written under."
      stamp="$(date -u +%Y%m%dT%H%M%SZ)"
      final="$directory/curriculum-vitae-$stamp.dump"
      partial="$final.partial"
      check="''${database}_backup_check_$$"
      work="$(mktemp -d)"

      cleanup() {
        rm -f "$partial"
        rm -rf "$work"
        dropdb --host="$host" --if-exists "$check" >/dev/null 2>&1 || true
      }
      trap cleanup EXIT

      [ ! -e "$final" ] || fail "$final already exists"

      pg_dump --host="$host" --format=custom --no-owner --no-privileges --file="$partial" "$database"

      # Restore into a scratch database and dump that again. The two
      # dumps, read back as SQL, must be the same. \restrict lines carry a
      # random key that differs on every dump, so they are left out.
      createdb --host="$host" "$check"
      pg_restore --host="$host" --exit-on-error --single-transaction --no-owner --no-privileges --dbname="$check" "$partial"
      pg_dump --host="$host" --format=custom --no-owner --no-privileges --file="$work/recheck.dump" "$check"
      content() {
        pg_restore --file=- "$1" | grep -v -e '^\\restrict ' -e '^\\unrestrict ' | sha256sum | cut -d ' ' -f 1
      }
      original="$(content "$partial")"
      again="$(content "$work/recheck.dump")"
      [ "$original" = "$again" ] || fail "the dump did not restore to the same content; nothing was kept"

      counts="$(row_counts "$check")"
      mv "$partial" "$final"

      echo "Backed up $database to $final ($(du -h "$final" | cut -f 1))"
      echo "Verified: restored into a scratch database and dumped again with the same content. Rows:"
      echo "$counts"

      if [ "$keep" -gt 0 ]; then
        find "$directory" -maxdepth 1 -type f -name 'curriculum-vitae-*.dump' -printf '%f\n' \
          | sort -r \
          | tail -n "+$((keep + 1))" \
          | while read -r old; do
              rm -f "$directory/$old"
              echo "Deleted old backup $directory/$old"
            done
      fi
    '';
  };

  restore = pkgs.writeShellApplication {
    name = "cv-pg-restore";
    runtimeInputs = [ postgresql pkgs.coreutils pkgs.gnused ];
    text = ''
      ${common}

      usage() {
        echo "usage: cv-pg-restore --host SOCKET_DIR --database NAME [--owner ROLE] FILE" >&2
        exit 2
      }

      host=""
      database=""
      owner=""
      file=""
      while [ "$#" -gt 0 ]; do
        case "$1" in
          --host) host="''${2:-}"; shift 2 || usage ;;
          --database) database="''${2:-}"; shift 2 || usage ;;
          --owner) owner="''${2:-}"; shift 2 || usage ;;
          -*) usage ;;
          *)
            if [ -n "$file" ]; then
              usage
            fi
            file="$1"
            shift
            ;;
        esac
      done
      if [ -z "$host" ] || [ -z "$database" ] || [ -z "$file" ]; then
        usage
      fi
      [ -f "$file" ] || fail "$file is not a file"
      pg_restore --list "$file" >/dev/null || fail "$file is not a pg_dump custom-format archive"

      connected="$(sql "SELECT count(*) FROM pg_stat_activity WHERE datname = :'name'" --set=name="$database")"
      [ "$connected" = "0" ] || fail "$connected connection(s) to $database are open. Stop the backend (cv-run, or the curriculum-vitae service) first."

      stamp="$(date -u +%Y%m%dT%H%M%SZ)"
      incoming="''${database}_restoring_$$"
      before="''${database}_before_$stamp"
      swapped=0

      cleanup() {
        if [ "$swapped" = "0" ]; then
          dropdb --host="$host" --if-exists "$incoming" >/dev/null 2>&1 || true
        fi
      }
      trap cleanup EXIT

      owner_args=()
      role_args=()
      if [ -n "$owner" ]; then
        owner_args=(--owner="$owner")
        role_args=(--role="$owner")
      fi

      createdb --host="$host" "''${owner_args[@]}" "$incoming"
      pg_restore --host="$host" --exit-on-error --single-transaction --no-owner --no-privileges "''${role_args[@]}" --dbname="$incoming" "$file"

      # Both renames in one transaction: either the restored database
      # takes the name and the old one is kept under another, or nothing
      # changes.
      if database_exists "$database"; then
        printf '%s\n' 'ALTER DATABASE :"old" RENAME TO :"kept";' 'ALTER DATABASE :"new" RENAME TO :"old";' \
          | psql --host="$host" --dbname=postgres --no-psqlrc --quiet --single-transaction --set=ON_ERROR_STOP=1 \
              --set=old="$database" --set=kept="$before" --set=new="$incoming"
        swapped=1
        echo "Restored $file into $database."
        echo "The database it replaced is kept as $before. Remove it when you no longer need it:"
        echo "  dropdb --host=$host $before"
      else
        printf '%s\n' 'ALTER DATABASE :"new" RENAME TO :"old";' \
          | psql --host="$host" --dbname=postgres --no-psqlrc --quiet --set=ON_ERROR_STOP=1 \
              --set=old="$database" --set=new="$incoming"
        swapped=1
        echo "Restored $file into $database."
      fi
      echo "Rows:"
      row_counts "$database"
    '';
  };

in
{
  inherit backup restore;
}
