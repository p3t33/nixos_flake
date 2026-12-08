{ config, lib, ... }:
{
  services = {
    zfs.autoScrub.enable = true;
    nginx.enable = true;
    syncthing.enable = true;
    homepage-dashboard.enable = true;
    calibre-web.enable = true;
    audiobookshelf.enable = true;
    jellyfin.enable = true;
    kavita.enable = true;
    prowlarr.enable = true;
    # jackett.enable = true; # No real need for now
    sonarr.enable = true;
    radarr.enable = true;
    recyclarr.enable = true;
  # bazarr.enable = true; # needs to be added at a later point
    deluge.enable = true;
    sabnzbd.enable = true;
    gatus.enable = true;
    samba.enable = true;
    paperless.enable = true;
    postgresql.enable = true;
    postgresqlBackup.enable = true;
    immich.enable = true;
    n8n.enable = true; # Revisit on NixOS 26.11 upgrade: pnpm dependency hash mismatch.
    minecraft-server.enable = true;
  };

  systemd.tmpfiles.rules = lib.mkIf config.services.syncthing.enable [
      "d ${config.custom.services.syncthing.syncDir} 0770 ${config.services.syncthing.user} ${config.custom.shared.dataGroup} -"
  ];

  custom = {
    security.acme.enable = true;

    profiles.systemServices = {
      core.enable = true;
      server.enable = true;
      monitoring.enable = true;
    };

    services = {
      avahi.publisher.enable  = true;
      printing.server.enable  = true;
      restic.enable = true;
      qbittorrent.enable = true;

      sftpBackup = {
        enable = true;
        authorizedKeys = [
          ''from="192.168.1.1" ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVA51jGSNV9/54byOvbdYn4ByoUc13shz6bYu6/StHl0bUqAci/bqhPvZrLTZE6UNysDJhYofkJUlzv0WN3ORC+7fVoDJ9B5+Q0Vv4S50dIusprcv4bVreZkKMFHMWEUBtE8afT/AjPfHit73NiszKk3lSzYsyCSPrndo9awrxVKm6EShz8CUkOZ7sdChmmKu9S9c9H7YdiaLXp46IOVCxrGVIDclHARopar9LIGFni3zkCIORRf7rKKLbNdA7ehisp7271eQ0KsfVh6B7OUDnyegzohgAFhjCMDD3uoTq/RX4Tw/kLMzOqDgUGXI88R+WU42YIcQ65sHOgV9X8n1OPrYmMhhAqC16aHb0tnx79kWOvKO164ICE+/0TTqX/ZESRHWiiy46MBaZjxX1cfsF9jfqukAeGNM7ZPvfRKylFhj1mPpkWdcaF88RrXOTappyhskx6ewcRi/XqeaZqCjA3g5yvUvL0tFQZ+xWetPQetYq8MLyRA1PeQ7F0raLlDEqAg/UfGsQ0jm4FaFRVsxri0dptO8P07hILZzdeDv72pC29GwH1T/dtvjL4fDoANhudh9slGyPpKUWR+5JLaMGtNg4ke9W0Fwm00GZbYzQyUnqA68gC94GlpWN2KYEzWuvFQ3GltlqbM8DdGUPwVXYiAqhHWhdCNGux0MVS+P7C+X2/kTdf5Dh4Lu9FHKBzsor1O89OxOxCGoSJBbn3XIZQz5Mv4ZFD6JNwIwNBzOQb4CxL2JbhXkTOZ+r+2iZiUnXAFe37YPwVLp0O2JQMFVNV1OtzJuK83rcNRSAghiKfDo3scizcf5rfj3nW4E/jeAGkTm7qZ0LYi76ADyGR/aFjidfGc7I664QZv+NxgR8o7vagQO3GB702AIHzSp9PJJbAfDv3I8CtJlhvuydOsH5y92mNBUM4NpzR9BEdiPqJl37ol7MF0Ucm+JJfhgERdF4tLg2DZ2uPAkcrFVhm6iukIIr7/yBQJdqhbrx2b9XDY2l+9nNaCH9zEIH8ZgK6GNDFQj07tEYanZEfK7HuwhtB4Z74UBh+5VTi9ltIgBNRZn0872UXlWnV30zagdNNRyj/cex/x1mvClHvwNA7j4cafV1O826xCVFh+KGIPn/2dPOw+VsCbSEPEL27EtsmgxzNw3NtqUJXlw1pd0z0czT1FNVspUtdsSm0Y9qJdX/3VQU1mprfJZocwPF7HEDsX+lI16htJ+2PIo0TGZA457pvoieJNL44LxrfUOSvQZIB4MfgynNZF4T2ZK1WQcZyad550g1NPwvFgr3gWChC/a8DTJ4TT+FNTZTeJJ/QhjnGg6Vxm2UFYd4PCOZbPwKpGoYOvqi7e0pMhjrHW/WiLHi8dqA+bMBEpqCZhxCkAeiMM2sBKxpzJQgZ1GgBcsq08tAdMVF8wJETnbgstSV7KwFl1QuZqB4Cs409htFysijFAowhrfiLV0cG1aEuqCpOK54DGwb2cpbUhReKvPUkhtCJCbCdt+jzKvcHf13X7BwdeyJb0AksFeD8NDr6GmAoz5C24ByYYALQUmW9Gx9++0Sn/+mNysHr5j4YvtHTe9BOm+xl0h60LLPc4tht4QjV2lY1TYkIegMKEVt6KFsgmc6hiowOSHytNWw34iyo9y+LO0x8GlTsg/UWhRJMHvcnKLTlMQT0/Teem0E9SB25YRMbD3auZlBqMnhYM1t3VDT1iXAH3ckIheast/Po9+QOEAac+bVkHqdgNDkoBHfc/zoziodqmwB8fIWSh0Bz8iXcRFYxVWPoikVmxdmy7K39NJYQ opnsense-nas-backup''
        ];
      };

      syncthing = {
        syncDir = "${config.custom.shared.pathToDataDirectory}/syncthing";
        user = "syncthing";
        simpleFileVersioningForBackUpMachinesOnly = {
          type = "simple";
          params = {
            keep = "5";
            cleanoutDays = "10";
          };
          cleanupIntervalS = 3600;
        };

        settings = {
          devices = {
            home-desktop.enable = true;
            work-pc.enable = true;
          };

          folders = {
            taskwarrior = {
              enable = true;
              devices = [
                "${config.services.syncthing.settings.devices.home-desktop.name}"
                "${config.services.syncthing.settings.devices.work-pc.name}"
              ];
            };

            database = {
              enable = true;
              devices = [
                "${config.services.syncthing.settings.devices.home-desktop.name}"
              ];
            };

            documents = {
              enable = true;
              devices = [
                "${config.services.syncthing.settings.devices.home-desktop.name}"
              ];
            };

            study = {
              enable = true;
              devices = [
                "${config.services.syncthing.settings.devices.home-desktop.name}"
              ];
            };

            dev_resources = {
              enable = true;
              devices = [
                "${config.services.syncthing.settings.devices.home-desktop.name}"
                "${config.services.syncthing.settings.devices.work-pc.name}"
              ];
            };
          };
        };
      };
    };
  };
}
