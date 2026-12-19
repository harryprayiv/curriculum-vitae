# NixOS module.
#
#   services.curriculum-vitae.enable = true;
#   services.curriculum-vitae.secretFile = config.sops.secrets."curriculum-vitae/share-secret".path;
#   services.curriculum-vitae.editor.host = "192.168.1.10";
#   services.curriculum-vitae.editor.openFirewallInterfaces = [ "enp3s0" ];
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

    networking.firewall.interfaces = lib.genAttrs cfg.editor.openFirewallInterfaces (_: {
      allowedTCPPorts = [ cfg.editor.port ];
    });
    networking.firewall.allowedTCPPorts = lib.optional cfg.share.openFirewall cfg.share.port;
  };
}
