{ config, lib, pkgs, ... }:
with lib;
with lib.my;

let
  cfg = config.modules.services.media.shelfarr;
  authHost = "auth.${config.modules.services.reverseProxy.hostname}";
  oidcEnabled = config.modules.services.authentik.applications ? shelfarr;
  oidcIssuer = "https://${authHost}/application/o/shelfarr/";

  media = config.modules.services.media;
  hostUrl = port: "http://host.containers.internal:${toString port}";
  # Deluge sees cfg.downloadsDir at this same path, so the paths it reports
  # resolve inside Shelfarr without a remote path mapping.
  downloadsMount = "/data";
  jackettServerConfig = "/var/lib/jackett/config/Jackett/ServerConfig.json";

  # Settings and download clients live in Shelfarr's database, and apart from
  # OIDC none of them are SHELFARR_SETTING_* overridable, so they are written
  # through the app's own models on every start. UI edits to these are
  # overwritten on the next restart.
  provisionEnv = optionalAttrs media.jackett.enable {
    JACKETT_URL = hostUrl 9117;
  } // optionalAttrs media.flaresolverr.enable {
    FLARESOLVERR_URL = hostUrl 8191;
  } // optionalAttrs media.deluge.enable {
    DELUGE_URL = hostUrl 8112;
    DELUGE_PASSWORD = media.deluge.delugePassword;
  };
  provisionEnvNames = attrNames provisionEnv
    ++ optional media.jackett.enable "JACKETT_API_KEY"
    ++ optionals (cfg.sourcesEnvFile != null) [
      "ANNA_ARCHIVE_API_KEY"
      "ZLIBRARY_EMAIL"
      "ZLIBRARY_PASSWORD"
    ];

  provisionScript = pkgs.writeText "shelfarr-provision.rb" ''
    settings = {}
    if ENV["JACKETT_URL"]
      settings[:indexer_provider] = "jackett"
      settings[:jackett_url] = ENV["JACKETT_URL"]
      settings[:jackett_api_key] = ENV.fetch("JACKETT_API_KEY")
    end
    settings[:download_local_path] = "${downloadsMount}"
    settings[:ebook_path_template] = ""
    settings[:flaresolverr_url] = ENV["FLARESOLVERR_URL"] if ENV["FLARESOLVERR_URL"]

    if (key = ENV["ANNA_ARCHIVE_API_KEY"].presence)
      settings[:anna_archive_enabled] = true
      settings[:anna_archive_api_key] = key
    end

    email = ENV["ZLIBRARY_EMAIL"].presence
    password = ENV["ZLIBRARY_PASSWORD"].presence
    if email && password
      settings[:zlibrary_enabled] = true
      settings[:zlibrary_email] = email
      settings[:zlibrary_password] = password
    end

    settings.each do |key, value|
      SettingsService.set(key, value) unless SettingsService.get(key) == value
    end

    if ENV["DELUGE_URL"]
      DownloadClient.find_or_initialize_by(name: "Deluge").update!(
        client_type: "deluge",
        url: ENV["DELUGE_URL"],
        password: ENV.fetch("DELUGE_PASSWORD"),
        category: "shelfarr",
        enabled: true
      )
    end
  '';
in
{
  options.modules.services.media.shelfarr = {
    enable = mkBoolOpt false;

    publicPort = mkOption {
      type = types.port;
      default = 5056;
      description = "Loopback host port for the Shelfarr web interface";
    };

    proxyAuth = mkOption {
      type = types.bool;
      default = true;
      description = "Keep Caddy basic authentication in front of Shelfarr during bootstrap";
    };

    image = mkOption {
      type = types.str;
      default = "ghcr.io/pedro-revez-silva/shelfarr:2026.12.14.1";
      description = "Pinned Shelfarr container image";
    };

    dataDir = mkOption {
      type = types.str;
      default = "/var/lib/shelfarr";
      description = "Persistent Shelfarr application data directory";
    };

    ebooksDir = mkOption {
      type = types.str;
      default = "/data/shelfarr/ebooks";
      description = "Host-side staging directory for acquired ebooks";
    };

    audiobooksDir = mkOption {
      type = types.str;
      default = "/data/shelfarr/audiobooks";
      description = "Host-side staging directory for acquired audiobooks";
    };

    sourcesEnvFile = mkOption {
      type = types.nullOr types.str;
      default = null;
      description = ''
        Environment file with direct download source credentials:
        ANNA_ARCHIVE_API_KEY (Anna's Archive member key), ZLIBRARY_EMAIL and
        ZLIBRARY_PASSWORD. A source is enabled when its variables are set.
      '';
    };

    downloadsDir = mkOption {
      type = types.str;
      default = "/data/downloads/deluge";
      description = "Host-side Deluge data directory";
    };
  };

  config = mkIf cfg.enable (mkMerge [
    {
      systemd.services."podman-shelfarr" = ensureDirs pkgs [
        cfg.dataDir
        cfg.ebooksDir
        cfg.audiobooksDir
      ];

      virtualisation.oci-containers.containers.shelfarr = {
        image = cfg.image;
        ports = [ "127.0.0.1:${toString cfg.publicPort}:80" ];
        volumes = [
          "${cfg.dataDir}:/rails/storage"
          "${cfg.ebooksDir}:/ebooks"
          "${cfg.audiobooksDir}:/audiobooks"
          "${cfg.downloadsDir}:${downloadsMount}"
        ];
        environment = {
          PUID = "0";
          PGID = "0";
          CHOWN_ON_START = "never";
          TZ = "Europe/Berlin";
          HTTP_PORT = "80";
          SOLID_QUEUE_IN_PUMA = "1";
        };
        extraOptions = [
          "--add-host=host.containers.internal:host-gateway"
        ] ++ optional oidcEnabled "--add-host=${authHost}:host-gateway";
      };

      modules.services.reverseProxy.proxies.shelfarr = {
        publicPort = cfg.publicPort;
        auth = cfg.proxyAuth;
      };
    }

    {
      systemd.services.shelfarr-provision = {
        description = "Write Shelfarr indexer and download client connections";
        after = [ "podman-shelfarr.service" ] ++ optional media.jackett.enable "podman-jackett.service";
        bindsTo = [ "podman-shelfarr.service" ];
        wantedBy = [ "podman-shelfarr.service" ];
        path = [ config.virtualisation.podman.package pkgs.curl pkgs.jq ];
        serviceConfig = {
          Type = "oneshot";
          TimeoutStartSec = "5min";
          EnvironmentFile = mkIf (cfg.sourcesEnvFile != null) cfg.sourcesEnvFile;
        };
        environment = provisionEnv;
        script = ''
          # The entrypoint migrates the database before the server listens.
          until curl -fs -o /dev/null http://127.0.0.1:${toString cfg.publicPort}/up; do
            sleep 2
          done

          ${optionalString media.jackett.enable ''
            JACKETT_API_KEY=$(jq -er .APIKey ${jackettServerConfig})
            export JACKETT_API_KEY
          ''}

          # The runner needs the keys the entrypoint generated into storage.
          podman exec -i \
            ${concatMapStringsSep " " (v: "-e ${v}") provisionEnvNames} \
            shelfarr bash -c '
              source /rails/storage/.encryption_keys
              SECRET_KEY_BASE=$(cat /rails/storage/.secret_key_base)
              export SECRET_KEY_BASE
              exec gosu rails bin/rails runner -
            ' < ${provisionScript}
        '';
      };
    }

    (mkIf oidcEnabled {
      sops.templates."shelfarr-oidc.env" = {
        restartUnits = [ "podman-shelfarr.service" ];
        content = ''
          SHELFARR_SETTING_OIDC_ENABLED=true
          SHELFARR_SETTING_OIDC_AUTO_REDIRECT=false
          SHELFARR_SETTING_OIDC_PROVIDER_NAME=Authentik
          SHELFARR_SETTING_OIDC_ISSUER=${oidcIssuer}
          SHELFARR_SETTING_OIDC_CLIENT_ID=${config.sops.placeholder."authentik_shelfarr_client_id"}
          SHELFARR_SETTING_OIDC_CLIENT_SECRET=${config.sops.placeholder."authentik_shelfarr_client_secret"}
          SHELFARR_SETTING_OIDC_SCOPES=openid profile email
          SHELFARR_SETTING_OIDC_LINK_EXISTING_USERS=false
          SHELFARR_SETTING_OIDC_AUTO_CREATE_USERS=true
          SHELFARR_SETTING_OIDC_DEFAULT_ROLE=user
        '';
      };

      virtualisation.oci-containers.containers.shelfarr.environmentFiles = [
        config.sops.templates."shelfarr-oidc.env".path
      ];
    })
  ]);
}
