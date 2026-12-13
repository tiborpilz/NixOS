{ config, lib, pkgs, ... }:
with lib;
with lib.my;
let
  publicPort = 8013;
  db_user = "paperless";
  db_password = "paperless";
  db_db = "paperless";
  cfg = config.modules.services.paperless;

  oidcApp = config.modules.services.authentik.applications.paperless or null;
  oidcEnabled = oidcApp != null;
  oidcProviderId = "authentik";
  paperlessHost = "paperless.${config.modules.services.reverseProxy.hostname}";
  authHost = "auth.${config.modules.services.reverseProxy.hostname}";
  oidcServerUrl = "https://${authHost}/application/o/paperless/.well-known/openid-configuration";

  oidcProvidersJson = builtins.toJSON {
    openid_connect = {
      APPS = [{
        provider_id = oidcProviderId;
        name = "Authentik";
        client_id = "%CLIENT_ID%";
        secret = "%CLIENT_SECRET%";
        settings.server_url = oidcServerUrl;
      }];
    };
  };
in
{
  options.modules.services.paperless = {
    enable = mkBoolOpt false;
  };

  config = mkIf cfg.enable (mkMerge [
    {
      systemd.services."paperless-ngx-pod-pod" = ensureDirs pkgs [
        "/var/lib/paperless/data"
        "/data/media/paperless/consume"
        "/data/media/paperless/export"
        "/data/media/paperless/media"
      ];

      virtualisation.quadlet =
        let
          inherit (config.virtualisation.quadlet) network pods;
        in
        {
          containers = {
            paperless-ngx-broker.containerConfig = {
              image = "docker.io/redis:6.2";
              volumes = [
                "paperless-redis:/data"
              ];
              pod = pods.paperless-ngx-pod.ref;
            };

            paperless-ngx-db.containerConfig = {
              image = "docker.io/postgres:15";
              volumes = [
                "paperless-pgdata:/var/lib/postgresql/data"
              ];
              environments = {
                POSTGRES_USER = db_user;
                POSTGRES_PASSWORD = db_password;
                POSTGRES_DB = db_db;
              };
              pod = pods.paperless-ngx-pod.ref;
            };

            paperless-ngx-webserver.containerConfig = {
              image = "ghcr.io/paperless-ngx/paperless-ngx:2.16.0";
              volumes = [
                "/var/lib/paperless/data:/usr/src/paperless/data"
                "/data/media/paperless/media:/usr/src/paperless/media"
                "/data/media/paperless/consume:/usr/src/paperless/consume"
                "/data/media/paperless/export:/usr/src/paperless/export"
              ];
              environments = {
                PAPERLESS_AUDIT_LOG_ENABLED = "true";
                PAPERLESS_REDIS = "redis://localhost:6379";
                PAPERLESS_DBHOST = "localhost";
                PAPERLESS_CONSUMPTION_DIR = "/usr/src/paperless/consume";
                PAPERLESS_OCR_LANGUAGE = "deu";
                PAPERLESS_TIKA_ENABLED = "1";
                PAPERLESS_TIKA_GOTENBERG_ENDPOINT = "http://localhost:3000";
                PAPERLESS_TIKA_ENDPOINT = "http://localhost:9998";
                DJANGO_SUPERUSER_PASSOWRD = "Password";
                PAPERLESS_ADMIN_USER = "tibor";
                PAPERLESS_ADMIN_PASSWORD = "changeme";
                PAPERLESS_URL = "https://${paperlessHost}";
              };
              pod = pods.paperless-ngx-pod.ref;
            };

            paperless-ngx-gotenberg.containerConfig = {
              image = "docker.io/thecodingmachine/gotenberg:8.11.1";
              environments = {
                DISABLE_GOOGLE_CHROME = "1";
              };
              pod = pods.paperless-ngx-pod.ref;
            };

            paperless-ngx-tika.containerConfig = {
              image = "ghcr.io/paperless-ngx/tika:latest";
              pod = pods.paperless-ngx-pod.ref;
            };
          };

          pods.paperless-ngx-pod.podConfig = {
            publishPorts = [
              "${toString publicPort}:8000"
            ];
          };
        };

      modules.services.reverseProxy.proxies.paperless = {
        publicPort = publicPort;
        auth = false;
      };
    }

    (mkIf oidcEnabled {
      sops.templates."paperless-oidc.env" = {
        content = ''
          PAPERLESS_APPS=allauth.socialaccount.providers.openid_connect
          PAPERLESS_SOCIALACCOUNT_PROVIDERS=${
            builtins.replaceStrings
              [ "%CLIENT_ID%" "%CLIENT_SECRET%" ]
              [
                config.sops.placeholder."authentik_paperless_client_id"
                config.sops.placeholder."authentik_paperless_client_secret"
              ]
              oidcProvidersJson
          }
        '';
      };

      virtualisation.quadlet.containers.paperless-ngx-webserver.containerConfig.environmentFiles = [
        config.sops.templates."paperless-oidc.env".path
      ];
    })
  ]);
}
