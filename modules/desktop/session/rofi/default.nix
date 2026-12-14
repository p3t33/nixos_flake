{ ... }:
{
  flake.modules.homeManager.rofi =
    {
      config,
      pkgs,
      lib,
      ...
    }:

    let

      palette = config.custom.shared.omarchyColors;
      colors = {
        bg0 = config.custom.shared.surfaceBackground;
        bg1 = "${palette.selection}80";
        bg2 = "#363a42";
        fg0 = "#d8dee9";
        fg1 = palette.accent;
        fg2 = "#4c566a80";
        accent = palette.accent;
      };
    in
    {
      config = lib.mkIf config.programs.rofi.enable {

        home.packages = [ pkgs.rofimoji ];

        programs.rofi = {
          plugins = with pkgs; [
            rofi-calc
            rofi-power-menu
          ];

          theme =
            let
              mkL = config.lib.formats.rasi.mkLiteral;
            in
            {
              "*" = {
                bg0 = mkL colors.bg0;
                bg1 = mkL colors.bg1;
                bg2 = mkL colors.bg2;
                fg0 = mkL colors.fg0;
                fg1 = mkL colors.fg1;
                fg2 = mkL colors.fg2;
                accent = mkL colors.accent;

                background-color = mkL "transparent";
                text-color = mkL "@fg0";

                margin = 0;
                padding = 0;
                spacing = 0;

              };

              window = {
                background-color = mkL "@bg0";
                location = mkL "center";
                width = 400;
                border = mkL "2px";
                border-color = mkL config.custom.shared.outlineColors.active;
                border-radius = 0;
              };

              inputbar = {
                padding = mkL "12px";
                spacing = mkL "12px";
                children = map mkL [
                  "textbox-search"
                  "entry"
                ];
              };

              textbox-search = {
                expand = false;
                content = "❯";
                text-color = mkL "#88c0d0";
                vertical-align = mkL "0.5";
              };

              entry = {
                placeholder = "Search";
                placeholder-color = mkL "@fg2";
                vertical-align = mkL "0.5";
              };

              message = {
                border = mkL "2px 0 0";
                border-color = mkL "@bg1";
                background-color = mkL "@bg1";
              };

              textbox = {
                padding = mkL "8px 24px";
              };

              listview = {
                lines = 10;
                columns = 1;
                fixed-height = false;
                border = mkL "1px 0 0";
                border-color = mkL "@bg1";
              };

              element = {
                padding = mkL "16px 16px";
                spacing = mkL "16px";
                background-color = mkL "transparent";
              };

              element-icon = {
                size = mkL "1em";
                vertical-align = mkL "0.5";
              };

              element-text = {
                text-color = mkL "inherit";
                vertical-align = mkL "0.5";
              };

              "element normal active" = {
                text-color = mkL "@accent";
              };

              "element selected normal" = {
                background-color = mkL "@bg2";
                text-color = mkL "@fg1";
              };

              "element selected active" = {
                background-color = mkL "@bg2";
                text-color = mkL "@fg1";
              };
            };

          settings = {
            font = "${config.custom.shared.font.sansSerif} 20";
            show-icons = true;
            # I am using # as a delimiter because this is the recommendation on rofi man page for i3wm
            # This is the default list of models that will be available.
            modi = "drun#ssh#calc#power-menu:${lib.getExe pkgs.rofi-power-menu}#buku-bookmarks:rofi-buku-bookmakrs";
            terminal = lib.getExe config.programs.wezterm.package;
            ssh-command = "{terminal} start -- {ssh-client} {host} [-p {port}]";
            run-shell-command = "{terminal} start -- {cmd}";
            sort = true;
            matching = "fuzzy";
            tokenize = true;
          };
        };
      };
    };
}
