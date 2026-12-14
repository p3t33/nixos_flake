{ ... }:
{
  flake.modules = {
    homeManager.qt =
      {
        config,
        lib,
        pkgs,
        ...
      }:
      {

        config = lib.mkIf config.qt.enable {
          home.packages = with pkgs; [
            nordic
          ];

          qt = {
            platformTheme.name = "gtk3";

            style.name = "kvantum";
            # Doens not require to setup xdg.configFile."Kvantum/kvantum.kvconfig".text = ''
            # style = {
            #   name = "adwaita-dark";
            #   package = pkgs.adwaita-qt;
            # };
          };

          xdg.configFile."Kvantum/kvantum.kvconfig".text = ''
            [General]
            theme=Nordic-Darker
          '';
        };
      }

    ;
  };
}
