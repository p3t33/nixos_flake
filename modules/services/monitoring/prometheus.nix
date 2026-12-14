{ ... }:
{
  flake.modules.nixos.prometheus =
    {
      config,
      pkgs,
      lib,
      ...
    }:
    {
      config = lib.mkIf config.services.prometheus.enable {
        services.prometheus = {
          listenAddress = config.custom.shared.localHostIPv4;
          port = 9090;
          retentionTime = "7d";
          extraFlags = [
            "--storage.tsdb.retention.size=5GB"
          ];

          globalConfig.scrape_interval = "10s"; # Scrape metrics every 10 seconds

          # Responsible to collect and provide metrics to the scrapers
          exporters = {
            # collects systemd metrics (CPU, RAM, etc.).
            node = {
              enable = true;
              listenAddress = config.custom.shared.localHostIPv4;
              extraFlags = [ "--collector.cpu" ];
              port = 9100;
            };

            # http, TCP, DNS, ICMP, gRPC (experimental), useful for service health status.
            blackbox = {
              enable = true;
              listenAddress = config.custom.shared.localHostIPv4;
              port = 9115;
              configFile = pkgs.writeText "blackbox.yaml" ''
                modules:
                  http_2xx:
                    prober: http
                    timeout: 5s
                    http:
                      valid_http_versions: ["HTTP/1.1", "HTTP/2"]
                      method: GET
                  icmp_probe:
                    prober: icmp
                    timeout: 5s
                    icmp:
                      preferred_ip_protocol: ip4
                  tcp_connect:
                    prober: tcp
                    timeout: 5s
                    tcp:
                      preferred_ip_protocol: ip4
              '';
            };

            # sonarr metrics
            # exportarr-sonarr = lib.mkIf config.services.sonarr.enable {
            #   enable = true;
            #   url = "http://${config.custom.shared.localHostIPv4}:${builtins.toString config.services.sonarr.settings.server.port}${config.services.sonarr.settings.server.urlbase}";
            #   port = 9707;
            #   apiKeyFile = config.sops.secrets."sonarr/api_key".path;
            #   openFirewall = true;
            # };
            #
          };

          # responsible to scrape the data from the exporters.
          scrapeConfigs =
            [ ]
            # sonarr health check.
            ++
              lib.optionals
                (config.services.sonarr.enable && config.services.prometheus.exporters.blackbox.enable)
                [
                  {
                    job_name = "blackbox_sonarr";
                    metrics_path = "/probe";
                    params.module = [ "http_2xx" ];
                    static_configs = [
                      {
                        targets = [
                          "http://${config.custom.shared.localHostIPv4}:${builtins.toString config.services.sonarr.settings.server.port}${config.services.sonarr.settings.server.urlbase}"
                        ];
                      }
                    ];
                    relabel_configs = [
                      {
                        source_labels = [ "__address__" ];
                        target_label = "__param_target";
                      }
                      {
                        source_labels = [ "__param_target" ];
                        target_label = "instance";
                      }
                      {
                        target_label = "__address__";
                        replacement = "${config.custom.shared.localHostIPv4}:${builtins.toString config.services.prometheus.exporters.blackbox.port}";
                      }
                    ];
                  }
                ]
            # sonarr metrics.
            ++ lib.optionals config.services.prometheus.exporters.exportarr-sonarr.enable [
              {
                job_name = "sonarr";
                static_configs = [
                  {
                    targets = [
                      "${config.custom.shared.localHostIPv4}:${builtins.toString config.services.prometheus.exporters.exportarr-sonarr.port}"
                    ];
                  }
                ];
              }
            ]
            ++ lib.optionals config.services.prometheus.exporters.node.enable [
              {
                job_name = "node_exporter";
                static_configs = [
                  {
                    targets = [
                      "${config.custom.shared.localHostIPv4}:${builtins.toString config.services.prometheus.exporters.node.port}"
                    ];
                  }
                ];
              }
            ]
            ++ lib.optionals config.services.restic.server.enable [
              {
                job_name = "restic";
                metrics_path = "/metrics";
                static_configs = [ { targets = [ "${config.custom.shared.localHostIPv4}:9005" ]; } ];
              }
            ];
        };
      };
    };
}
