{ options, config, lib, pkgs, ... }:
with lib;
with lib.my;

let
  guacamolePort = 9531;
  calibrePort = 9532;
  calibreWebPort = 8083;
  calibreConfigDir = "/var/lib/calibre/config";
  calibreWebConfigDir = "/var/lib/calibre-web/config";
  mediaDir = "/data/media";
  cfg = config.modules.services.media.calibre;
in
{
  options.modules.services.media.calibre = {
    enable = mkBoolOpt false;

    ingestDir = mkOption {
      type = types.str;
      default = "/data/calibre-web/ingest";
      description = "Calibre-Web-Automated ingest directory; files placed here are imported into the library and then deleted";
    };

    uid = mkOption {
      type = types.int;
      default = 0;
      description = "UID Calibre-Web-Automated runs as and assigns to the library, config and ingest directories";
    };

    gid = mkOption {
      type = types.int;
      default = 0;
      description = "GID Calibre-Web-Automated runs as and assigns to the library, config and ingest directories";
    };
  };

  config = mkIf cfg.enable {
    systemd.services."podman-calibre" = ensureDirs pkgs [
      calibreConfigDir
      "${mediaDir}/books"
    ];
    systemd.services."podman-calibre-web" = ensureDirs pkgs [
      calibreWebConfigDir
      "${mediaDir}/books"
      cfg.ingestDir
    ];

    virtualisation.oci-containers.containers.calibre = {
      image = "lscr.io/linuxserver/calibre:latest";
      ports = [
        "${toString guacamolePort}:8080"
        "${toString calibrePort}:8081"
      ];
      volumes = [
        "${calibreConfigDir}:/config"
        "${mediaDir}/books:/books"
      ];
      environment = {
        "TZ" = "Europe/Berlin";
        "PUID" = "0";
        "PGID" = "0";
      };
    };

    virtualisation.oci-containers.containers.calibre-web = {
      image = "docker.io/crocodilestick/calibre-web-automated:v4.0.8";
      ports = [
        "${toString calibreWebPort}:8083"
      ];
      volumes = [
        "${calibreWebConfigDir}:/config"
        "${mediaDir}/books:/calibre-library"
        "${cfg.ingestDir}:/cwa-book-ingest"
      ];
      environment = {
        "TZ" = "Europe/Berlin";
        "PUID" = toString cfg.uid;
        "PGID" = toString cfg.gid;
        "OAUTHLIB_RELAX_TOKEN_SCOPE" = "1";
      };
    };
    modules.services.reverseProxy.proxies.calibre.publicPort = guacamolePort;
    modules.services.reverseProxy.proxies.calibre-web.publicPort = calibreWebPort;
    modules.services.reverseProxy.proxies.calibre-web.auth = false;
  };
}
