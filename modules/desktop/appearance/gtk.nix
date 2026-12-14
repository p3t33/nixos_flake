{ ... }:
{
  flake.modules = {
    homeManager.gtk =
      {
        config,
        lib,
        pkgs,
        ...
      }:

      {

        config = lib.mkIf config.gtk.enable {
          home.packages = with pkgs; [
            arc-theme
            arc-icon-theme
            # papirus-icon-theme
            # tela-icon-theme
          ];

          gtk = {
            colorScheme = "dark";

            font = {
              name = config.custom.shared.font.sansSerif;
              size = 12;
            };

            theme = {
              name = "Nordic-darker";
              package = pkgs.nordic;
            };

            iconTheme = {
              name = "Nordic-bluish";
              package = pkgs.nordic;
            };

            gtk4.theme = config.gtk.theme;
            cursorTheme = {
              name = "Adwaita";
              package = pkgs.adwaita-icon-theme;
            };
          };
        };
      };
  };
}
