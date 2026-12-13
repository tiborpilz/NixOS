{ config, lib, pkgs, ... }:
with lib;
with lib.my;

let
  cfg = config.modules.services.media.suwayomi;
  flaresolverr = config.modules.services.media.flaresolverr;

  # UID of the image's non-root "suwayomi" user.
  uid = "1000";
in
{
  options.modules.services.media.suwayomi = {
    enable = mkBoolOpt false;
    publicPort = mkOption {
      type = types.int;
      default = 4567;
    };
    dataDir = mkOption {
      type = types.str;
      default = "/data/suwayomi";
    };
    downloadDir = mkOption {
      type = types.str;
      default = "/data/media/komga/suwayomi";
      description = "Directory chapters are downloaded to.";
    };
  };

  config = mkIf cfg.enable {
    virtualisation.quadlet.containers.suwayomi = {
      containerConfig = {
        image = "ghcr.io/suwayomi/suwayomi-server:v2.4.2373";
        publishPorts = [
          "${toString cfg.publicPort}:4567"
        ];
        volumes = [
          "${cfg.dataDir}:/home/suwayomi/.local/share/Tachidesk"
          "${cfg.downloadDir}:/home/suwayomi/.local/share/Tachidesk/downloads"
        ];
        # These override whatever is set in the web UI on every start.
        environments = {
          TZ = "Europe/Berlin";
          DOWNLOAD_AS_CBZ = "true";
          FLARESOLVERR_ENABLED = boolToString flaresolverr.enable;
          FLARESOLVERR_URL = "http://host.containers.internal:8191";
        };
      };
    };

    systemd.services.suwayomi = ensureDirs pkgs [
      { path = cfg.dataDir; user = uid; }
      { path = cfg.downloadDir; user = uid; }
    ];

    modules.services.reverseProxy.proxies.suwayomi = {
      publicPort = cfg.publicPort;
    };
  };
}
