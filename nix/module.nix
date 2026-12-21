# NixOS module.
#
#   services.curriculum-vitae.enable = true;
#   services.curriculum-vitae.secretFile = config.sops.secrets."curriculum-vitae/share-secret".path;
#   services.curriculum-vitae.editor.host = "192.168.1.10";
#   services.curriculum-vitae.editor.openFirewallInterfaces = [ "enp3s0" ];
#
# Backups are on by default: a verified dump into backup.directory every
# day, keeping the newest 30. Restore one with
#
#   sudo systemctl stop curriculum-vitae
#   sudo -u postgres curriculum-vitae-restore /var/backup/curriculum-vitae/curriculum-vitae-<time>.dump
#   sudo systemctl start curriculum-vitae
#
# On a machine whose root is wiped at boot, the PostgreSQL data directory
# and backup.directory must both be persisted. When environment.persistence
# (the impermanence module) is in use and either is missing from it, this
# module adds a warning to the build.
#
# The editor has no authentication. This module never opens the editor
# port on every interface: it is opened only on the interfaces listed in
# editor.openFirewallInterfaces. The share port is opened only when
# share.openFirewall is set.
{ self }:
{ config, lib, pkgs, ... }:

let
  cfg = config.services.curriculum-vitae;
  system = pkgs.stdenv.hostPlatform.system;
  extras = self.legacyPackages.${system}.curriculum-vitae;
  inherit (lib) mkEnableOption mkIf mkOption types;

  # The dump tools come from the PostgreSQL the server runs.
  tools = import ./backup.nix {
    inherit pkgs;
    postgresql = config.services.postgresql.package;
  };

  restoreCommand = pkgs.writeShellApplication {
    name = "curriculum-vitae-restore";
    runtimeInputs = [ tools.restore pkgs.coreutils ];
    text = ''
      if [ "$(id -un)" != "postgres" ]; then
        echo "Run this as the postgres user: sudo -u postgres curriculum-vitae-restore FILE" >&2
        exit 1
      fi
      if [ "$#" -ne 1 ]; then
        echo "usage: curriculum-vitae-restore FILE" >&2
        exit 2
      fi
      exec cv-pg-restore --host /run/postgresql --database curriculum-vitae --owner curriculum-vitae "$1"
    '';
  };

  # Whether a path is inside a directory listed in environment.persistence.
  # The option exists only when the impermanence module is imported.
  persistenceStores = lib.filter (store: store.enable or true) (lib.attrValues (config.environment.persistence or { }));
  persisted = path: lib.any
    (store: lib.any
      (entry:
        let dir = if builtins.isString entry then entry else entry.directory;
        in path == dir || lib.hasPrefix (dir + "/") path)
      (store.directories or [ ]))
    persistenceStores;
in
{
  options.services.curriculum-vitae = {
    enable = mkEnableOption "curriculum-vitae";

    package = mkOption {
      type = types.package;
      default = self.packages.${system}.backend;
      description = "The backend.";
    };

    frontend = mkOption {
      type = types.package;
      default = self.packages.${system}.frontend;
      description = "The built frontend, served by the editor listener.";
    };

    typst = mkOption {
      type = types.package;
      default = extras.typst;
      description = "The Typst used to render PDFs. Pinned by this flake's lock file.";
    };

    templates = mkOption {
      type = types.path;
      default = extras.templates;
      description = "Directory holding templates.json and one directory per template.";
    };

    fonts = mkOption {
      type = types.path;
      default = extras.fonts;
      description = "Directory of font files given to Typst beside its built-in fonts. Pinned by this flake's lock file.";
    };

    pandoc = mkOption {
      type = types.package;
      default = extras.pandoc;
      description = "The pandoc that makes the docx, odt and rtf downloads.";
    };

    gazetteer = mkOption {
      type = types.path;
      default = extras.gazetteer;
      description = ''
        Directory holding cities.tsv, countries.tsv and regions.tsv. The
        place search answers from it with no request to anywhere. Built by
        this flake from GeoNames data (CC BY 4.0).
      '';
    };

    geocoderUrl = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "http://localhost:2322";
      description = ''
        null, the default, keeps the place search on this machine. Set to
        the address of a Photon server, with no trailing slash, to ask
        that server over HTTP instead; what is typed into a place box is
        then sent to it.
      '';
    };

    secretFile = mkOption {
      type = types.path;
      description = "File of at least 32 random bytes. Signs share tokens. Readable by the service user.";
    };

    githubTokenFile = mkOption {
      type = types.nullOr types.path;
      default = null;
      description = "Optional GitHub token for the import adapter.";
    };

    tmdbKeyFile = mkOption {
      type = types.nullOr types.path;
      default = null;
      description = "Optional TMDb API key for the import adapter.";
    };

    workCalendarUrlFile = mkOption {
      type = types.nullOr types.path;
      default = null;
      description = "Optional file holding the published link of the work calendar, for calendar sync on the work log. Anyone with the link can read the calendar, so keep the file out of the Nix store.";
    };

    editor = {
      host = mkOption {
        type = types.str;
        default = "127.0.0.1";
        description = "Address the editor listens on. Use a LAN address, never a public one.";
      };
      port = mkOption {
        type = types.port;
        default = 8080;
      };
      openFirewallInterfaces = mkOption {
        type = types.listOf types.str;
        default = [ ];
        description = "LAN interfaces on which to open the editor port.";
      };
    };

    backup = {
      enable = mkOption {
        type = types.bool;
        default = true;
        description = "Dump the database on a schedule. Each dump is restored into a scratch database and dumped again before it is kept, and the two must match.";
      };
      directory = mkOption {
        type = types.str;
        default = "/var/backup/curriculum-vitae";
        description = "Where dumps are written, owned by postgres with mode 0700. Persist it on a machine whose root is wiped at boot, and copy it off the machine as well.";
      };
      startAt = mkOption {
        type = types.str;
        default = "daily";
        description = "When to back up, as a systemd calendar expression.";
      };
      keep = mkOption {
        type = types.ints.positive;
        default = 30;
        description = "How many dumps to keep in the directory. Older ones are deleted after each good backup.";
      };
    };

    share = {
      host = mkOption {
        type = types.str;
        default = "127.0.0.1";
        description = "Address the share listener listens on.";
      };
      port = mkOption {
        type = types.port;
        default = 8081;
      };
      baseUrl = mkOption {
        type = types.str;
        default = "http://localhost:8081";
        description = "How share links are reached from outside, without a trailing slash.";
      };
      openFirewall = mkOption {
        type = types.bool;
        default = false;
        description = "Open the share port on every interface.";
      };
    };
  };

  config = mkIf cfg.enable {
    users.users.curriculum-vitae = {
      isSystemUser = true;
      group = "curriculum-vitae";
    };
    users.groups.curriculum-vitae = { };

    services.postgresql = {
      enable = true;
      ensureDatabases = [ "curriculum-vitae" ];
      ensureUsers = [{
        name = "curriculum-vitae";
        ensureDBOwnership = true;
      }];
    };

    systemd.services.curriculum-vitae = {
      description = "curriculum-vitae";
      wantedBy = [ "multi-user.target" ];
      after = [ "postgresql.service" "network.target" ];
      requires = [ "postgresql.service" ];
      environment = {
        CV_DATABASE_URL = "host=/run/postgresql dbname=curriculum-vitae user=curriculum-vitae";
        CV_EDITOR_HOST = cfg.editor.host;
        CV_EDITOR_PORT = toString cfg.editor.port;
        CV_SHARE_HOST = cfg.share.host;
        CV_SHARE_PORT = toString cfg.share.port;
        CV_SHARE_BASE_URL = cfg.share.baseUrl;
        CV_SECRET_FILE = toString cfg.secretFile;
        CV_TYPST_BIN = "${cfg.typst}/bin/typst";
        CV_TEMPLATE_DIR = toString cfg.templates;
        CV_STATIC_DIR = toString cfg.frontend;
        CV_FONT_DIR = toString cfg.fonts;
        CV_PANDOC_BIN = "${cfg.pandoc}/bin/pandoc";
        CV_GAZETTEER_DIR = toString cfg.gazetteer;
        CV_GEOCODER_URL = if cfg.geocoderUrl == null then "off" else cfg.geocoderUrl;
      }
      // lib.optionalAttrs (cfg.githubTokenFile != null) { CV_GITHUB_TOKEN_FILE = toString cfg.githubTokenFile; }
      // lib.optionalAttrs (cfg.tmdbKeyFile != null) { CV_TMDB_KEY_FILE = toString cfg.tmdbKeyFile; }
      // lib.optionalAttrs (cfg.workCalendarUrlFile != null) { CV_WORK_CALENDAR_URL_FILE = toString cfg.workCalendarUrlFile; };
      serviceConfig = {
        ExecStart = "${cfg.package}/bin/curriculum-vitae";
        User = "curriculum-vitae";
        Group = "curriculum-vitae";
        Restart = "on-failure";
        NoNewPrivileges = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectKernelTunables = true;
        ProtectKernelModules = true;
        ProtectControlGroups = true;
        RestrictAddressFamilies = [ "AF_UNIX" "AF_INET" "AF_INET6" ];
        LockPersonality = true;
      };
    };

    environment.systemPackages = [ restoreCommand ];

    systemd.tmpfiles.rules = lib.optional cfg.backup.enable "d ${cfg.backup.directory} 0700 postgres postgres - -";

    systemd.services.curriculum-vitae-backup = mkIf cfg.backup.enable {
      description = "Back up the curriculum-vitae database";
      after = [ "postgresql.service" ];
      requires = [ "postgresql.service" ];
      startAt = cfg.backup.startAt;
      script = ''
        ${tools.backup}/bin/cv-pg-backup --host /run/postgresql --database curriculum-vitae --directory ${lib.escapeShellArg cfg.backup.directory} --keep ${toString cfg.backup.keep}
      '';
      serviceConfig = {
        Type = "oneshot";
        User = "postgres";
        Group = "postgres";
        NoNewPrivileges = true;
        ProtectSystem = "strict";
        ReadWritePaths = [ cfg.backup.directory ];
        ProtectHome = true;
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectKernelTunables = true;
        ProtectKernelModules = true;
        ProtectControlGroups = true;
        RestrictAddressFamilies = [ "AF_UNIX" ];
        LockPersonality = true;
      };
    };

    systemd.timers.curriculum-vitae-backup = mkIf cfg.backup.enable {
      timerConfig.Persistent = true;
    };

    warnings =
      lib.optional (persistenceStores != [ ] && !persisted config.services.postgresql.dataDir)
        "services.curriculum-vitae: environment.persistence is in use but does not list ${config.services.postgresql.dataDir} or a directory above it. The curriculum-vitae database will be wiped at boot."
      ++ lib.optional (persistenceStores != [ ] && cfg.backup.enable && !persisted cfg.backup.directory)
        "services.curriculum-vitae: environment.persistence is in use but does not list ${cfg.backup.directory} or a directory above it. The curriculum-vitae backups will be wiped at boot.";

    networking.firewall.interfaces = lib.genAttrs cfg.editor.openFirewallInterfaces (_: {
      allowedTCPPorts = [ cfg.editor.port ];
    });
    networking.firewall.allowedTCPPorts = lib.optional cfg.share.openFirewall cfg.share.port;
  };
}
