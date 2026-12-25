{ config, lib, pkgs, ... }:
with lib;
with lib.my;

let
  delugeConfigDir = "/var/lib/deluge/config";
  delugeDataDir = "/data/downloads/deluge";
  vpnStateDir = "/var/lib/deluge-vpn";
  publicPort = 8112;

  cfg = config.modules.services.media.deluge;
in
{
  options.modules.services.media.deluge = {
    enable = mkBoolOpt false;
    autoStart = mkBoolOpt true;
    vpnLocations = mkOption {
      type = types.listOf types.str;
      default = [ "nl_amsterdam" ];
      description = ''
        PIA location ids in order of preference. Later entries are fallbacks
        for when registration with an earlier one fails.
      '';
    };
    localNetworks = mkOption {
      type = types.listOf types.str;
      default = [
        "192.168.1.0/24"
        "100.64.0.0/10" # tailscale
      ];
      description = "Networks that can reach deluge directly, outside the VPN tunnel";
    };
    credentialsFile = mkOption {
      type = types.nullOr types.str;
      default = null;
      description = ''
        Path to a sops-encrypted env file containing OPENVPN_USER and
        OPENVPN_PASSWORD (PIA account credentials).
      '';
    };
    delugePassword = mkOption {
      type = types.str;
      default = "deluge";
      description = ''
        The password for the deluge web interface.
      '';
    };
  };

  config = mkIf cfg.enable {
    systemd.services."podman-deluge-vpn" = ensureDirs pkgs [
      { path = vpnStateDir; mode = "0700"; }
    ];
    systemd.services."podman-deluge" = ensureDirs pkgs [
      delugeConfigDir
      delugeDataDir
    ];

    # VPN sidecar.
    virtualisation.oci-containers.containers.deluge-vpn = {
      # Upstream publishes no version tags.
      image = "ghcr.io/thrnz/docker-wireguard-pia@sha256:151bb03d939e375655c24090ab33f19a201f243855c6e429b2bbae43b3c54fa7";
      # All ports for the shared network namespace are published here,
      # not on the deluge container.
      ports = [
        "8112:8112" # deluge web UI
        "58846:58846" # deluge daemon RPC (sonarr/radarr)
      ];
      volumes = [
        "${vpnStateDir}:/pia"
      ];
      environment = {
        "LOC" = concatStringsSep "," cfg.vpnLocations;
        "LOCAL_NETWORK" = concatStringsSep "," cfg.localNetworks;
        "PRE_UP" = "USER=$OPENVPN_USER PASS=$OPENVPN_PASSWORD";
        # The uplink's path MTU is below 1460. At wg-quick's default of 1420,
        # encapsulated packets exceed it and throughput collapses.
        "MTU" = "1340";
        "KEEPALIVE" = "25";
        "EXIT_ON_FATAL" = "1";
        "PORT_FORWARDING" = "1";
        "PORT_PERSIST" = "1";
        # Written to ${vpnStateDir}/forwarded_port on the host. Deluge's
        # listen port has to be pointed at it for incoming peers.
        "PORT_FILE" = "/pia/forwarded_port";
      };
      environmentFiles = [
        cfg.credentialsFile
      ];
      # Deluge starts only once the tunnel passes traffic.
      podman.sdnotify = "healthy";
      extraOptions = [
        "--cap-add=NET_ADMIN"
        "--sysctl=net.ipv4.conf.all.src_valid_mark=1"
        "--sysctl=net.ipv6.conf.all.disable_ipv6=1"
        # A dead endpoint is replaced by restarting the unit. The image's own
        # RECONNECT lets root processes, deluge included, bypass the tunnel.
        # PORT_FORWARDING=0 keeps a lost port from counting as a dead tunnel.
        "--health-cmd=PORT_FORWARDING=0 ACTIVE_HEALTHCHECKS=1 /scripts/healthcheck.sh"
        "--health-interval=20s"
        "--health-retries=3"
        "--health-start-period=30s"
        "--health-on-failure=kill"
      ];
    };

    virtualisation.oci-containers.containers.deluge = {
      image = "lscr.io/linuxserver/deluge:2.2.0";
      inherit (cfg) autoStart;
      dependsOn = [ "deluge-vpn" ];
      volumes = [
        "${delugeDataDir}:/data"
        "${delugeConfigDir}:/config"
        "/etc/localtime:/etc/localtime:ro"
      ];
      environment = {
        "PUID" = "0";
        "PGID" = "0";
        "UMASK" = "000";
        "DELUGE_LOGLEVEL" = "info";
      };
      extraOptions = [
        "--network=container:deluge-vpn"
      ];
    };

    modules.services.reverseProxy.proxies.deluge.publicPort = publicPort;
  };
}
