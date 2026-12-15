{ ... }:
{
  flake.modules.nixos.calibre-web =
    {
      pkgs,
      lib,
      config,
      ...
    }:

    let
      calibreLibraryPath = "${config.custom.shared.pathToMediaDirectory}/calibre";
      dummyBookPath = "/tmp/calibre_dummy_book.txt";
    in
    {
      config = lib.mkIf config.services.calibre-web.enable {
        environment.systemPackages = with pkgs; [
          calibre
          sqlite
        ];

        # create directory for calibre database if it does not exist yet.
        systemd.tmpfiles.rules = [
          "d ${calibreLibraryPath} 2770 ${config.services.calibre-web.user} ${config.custom.shared.mediaGroup} -"
        ];

        # Calibre-web is just a web based gui front end that requires an actual database to work
        # it will not create one if it does not exist.
        #
        # This one shot service is responsible for creating that database, and works around some
        # limitations of the calibredb cli tool. For database to be created form the cli a single
        # book needs to exist at the time of the creation of the database.
        #
        # So this one shot service:
        # 1. checks if there is an existing database.
        # 2. If there is no database, creates dummy book and uses it to initialize the database.
        # 3. Waits for a few seconds and then removes the database database so the user will
        # see a clean slate first time he opens Calibre-web.
        systemd.services.initCalibreLibrary = {
          description = "Initialize Calibre library with a dummy book if metadata.db is missing";
          after = [ "network.target" ];
          wantedBy = [ "multi-user.target" ];

          serviceConfig = {
            Type = "oneshot";
            ExecStart = pkgs.writeShellScript "init-calibre-library" ''
              set -euo pipefail

              echo "Checking for Calibre metadata.db in ${calibreLibraryPath}"
              if [ ! -f "${calibreLibraryPath}/metadata.db" ]; then
                echo "No metadata.db found, initializing Calibre library..."

                touch ${dummyBookPath}
                echo "Adding dummy book to trigger metadata.db creation"
                ${lib.getExe' pkgs.util-linux "runuser"} -u ${config.services.calibre-web.user} -- \
                  ${lib.getExe' pkgs.calibre "calibredb"} add ${dummyBookPath} \
                  --with-library ${calibreLibraryPath}
                sleep 2

                echo "Find id of dummy book to be removed"
                book_id=$(${lib.getExe' pkgs.util-linux "runuser"} -u ${config.services.calibre-web.user} -- \
                  ${lib.getExe' pkgs.calibre "calibredb"} list --with-library ${calibreLibraryPath} \
                  | ${pkgs.gawk}/bin/awk '/calibre_dummy_book/{print $1}')

                if [ -n "$book_id" ]; then
                  ${lib.getExe' pkgs.util-linux "runuser"} -u ${config.services.calibre-web.user} -- \
                    ${lib.getExe' pkgs.calibre "calibredb"} remove "$book_id" --with-library ${calibreLibraryPath}
                  echo "Dummy book removed (id=$book_id)."
                else
                  echo "No dummy book found to remove."
                fi

                rm -f ${dummyBookPath}
                echo "Calibre library initialized successfully."
              else
                echo "Calibre library already exists, skipping initialization."
              fi
            '';
          };
        };

        systemd.services.calibre-web.serviceConfig.SystemCallFilter = lib.mkAfter [ "setpriority" ];

        services.calibre-web = {
          package = pkgs.calibre-web.overridePythonAttrs (old: {
            pythonRelaxDeps = (old.pythonRelaxDeps or [ ]) ++ [ "requests" ];
            # Calibre-Web skips the Amazon metadata provider if it cannot import bs4.
            dependencies = (old.dependencies or [ ]) ++ [ pkgs.python3Packages.beautifulsoup4 ];
          });
          user = "calibre-web";
          group = config.custom.shared.mediaGroup;
          dataDir = "/var/lib/calibre-web";
          listen = {
            ip = config.custom.shared.localHostIPv4;
            port = 8083;
          };
          openFirewall = false;
          options = {
            calibreLibrary = calibreLibraryPath;
            enableBookUploading = true;
            enableBookConversion = true;
          };
        };
      };
    };
}
