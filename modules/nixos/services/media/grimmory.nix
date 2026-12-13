{ config, lib, pkgs, ... }:
with lib;
with lib.my;

let
  cfg = config.modules.services.media.grimmory;

  db_user = "grimmory";
  db_password = "grimmory";
  db_db = "grimmory";

  # Created at container start rather than in an activation script: a switch
  # can unmount /data while activation runs, and the directories then land on
  # the root filesystem underneath the mount.
  mkDirs = dirs: "${pkgs.coreutils}/bin/mkdir -p ${concatStringsSep " " dirs}";
in
{
  options.modules.services.media.grimmory = {
    enable = mkBoolOpt false;
    publicPort = mkOption {
      type = types.int;
      default = 6060;
    };
    dataDir = mkOption {
      type = types.str;
      default = "/data/grimmory";
    };
    libraries = mkOption {
      type = types.attrsOf types.str;
      default = {
        ebooks = "/data/media/books";
        comics = "/data/media/komga";
      };
    };
  };

  config = mkIf cfg.enable {
    virtualisation.quadlet =
      let inherit (config.virtualisation.quadlet) pods; in
      {
        containers.grimmory-db = {
          containerConfig = {
            image = "lscr.io/linuxserver/mariadb:11.4.8";
            volumes = [
              "${cfg.dataDir}/mariadb:/config"
            ];
            environments = {
              PUID = "0";
              PGID = "0";
              TZ = "Europe/Berlin";
              MYSQL_ROOT_PASSWORD = db_password;
              MYSQL_DATABASE = db_db;
              MYSQL_USER = db_user;
              MYSQL_PASSWORD = db_password;
            };
            healthCmd = "mariadb-admin ping -h localhost";
            healthInterval = "5s";
            healthRetries = 10;
            notify = "healthy";
            pod = pods.grimmory-pod.ref;
          };
          unitConfig.RequiresMountsFor = [ cfg.dataDir ];
          serviceConfig.ExecStartPre = mkDirs [ "${cfg.dataDir}/mariadb" ];
        };

        containers.grimmory = {
          containerConfig = {
            image = "ghcr.io/grimmory-tools/grimmory:v3.6.0";
            volumes = [
              "${cfg.dataDir}/app:/app/data"
              "${cfg.dataDir}/library:/books/grimmory"
              "${cfg.dataDir}/bookdrop:/bookdrop"
            ] ++ mapAttrsToList (name: path: "${path}:/books/${name}:ro") cfg.libraries;
            environments = {
              USER_ID = "0";
              GROUP_ID = "0";
              TZ = "Europe/Berlin";
              DATABASE_URL = "jdbc:mariadb://localhost:3306/${db_db}";
              DATABASE_USERNAME = db_user;
              DATABASE_PASSWORD = db_password;
              SWAGGER_ENABLED = "false";
            };
            pod = pods.grimmory-pod.ref;
          };
          unitConfig = {
            Requires = [ "grimmory-db.service" ];
            After = [ "grimmory-db.service" ];
            RequiresMountsFor = [ cfg.dataDir ] ++ attrValues cfg.libraries;
          };
          serviceConfig.ExecStartPre = mkDirs [
            "${cfg.dataDir}/app"
            "${cfg.dataDir}/library"
            "${cfg.dataDir}/bookdrop"
          ];
        };

        pods.grimmory-pod.podConfig = {
          publishPorts = [
            "${toString cfg.publicPort}:6060"
          ];
        };
      };

    modules.services.reverseProxy.proxies.grimmory = {
      publicPort = cfg.publicPort;
      auth = false;
    };
  };
}
