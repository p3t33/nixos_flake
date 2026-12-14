{ ... }:
{
  flake.modules.nixos.home-assistant =
    { config, lib, ... }:
    {
      config = lib.mkIf config.services.home-assistant.enable {

        services.postgresql.enable = true;

        services.home-assistant = {
          # Home Assistant runs in an isolated NixOS service environment, so system-wide
          # Python packages are not available to it. We must explicitly declare additional
          # dependencies here to ensure they are available in Home Assistant's runtime.
          #
          # Without numpy Home Assistant is stuck on the "loading data" welcome screen.
          # Check journalctl -u home-assistant -f for missing packages over time.
          extraPackages =
            python3Packages: with python3Packages; [
              numpy
              zlib-ng
              aiohttp-fast-zlib
              isal
              psycopg2
              hassil
            ];

          extraComponents = [
            "sun" # sunrise/sunset, used by automations
            "met" # free weather forecast, no API key needed
            "mobile_app" # companion app on your phone
            "zeroconf" # mDNS — advertises HA on the LAN for mobile app discovery
            "isal" # compression performance improvement
            "camera" # core component — pulls in pyturbojpeg
            "conversation" # core component — pulls in hassil + home-assistant-intents
            "roomba" # iRobot Roomba vacuum
          ]
          ++ lib.optional config.services.mosquitto.enable "mqtt";

          config = {
            homeassistant = {
              name = "Home";
              unit_system = "metric";
              time_zone = "${config.time.timeZone}";
              temperature_unit = "C";
            };
            http = {
              server_host = config.custom.shared.lan.hosts.home-assistant.ipv4Address;
              server_port = 8123;
            };
            # Use PostgreSQL instead of the default SQLite for better performance
            # and reliability with large history datasets.
            # Connects via Unix socket using peer auth (hass user → hass db).
            recorder.db_url = "postgresql://@/hass";
            # history depends on recorder and enables the History panel
            # and statistics-graph cards in Lovelace
            history = { };
            # extraComponents installs Python deps but does not enable domains
            # in configuration.yaml — these entries are required for that.
            mobile_app = { }; # companion app on your phone
            zeroconf = { }; # mDNS — required even though HA uses python-zeroconf, not Avahi
          };
        };

        networking.firewall.extraInputRules = ''
          ip saddr ${config.custom.shared.lan.hosts.nas.ipv4Address} tcp dport ${builtins.toString config.services.home-assistant.config.http.server_port} accept
        '';
      };
    };
}
