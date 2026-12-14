{ ... }:
{
  flake.modules.nixos.packages-gui =
    {
      config,
      lib,
      pkgs,
      pkgs-unstable,
      ...
    }:

    let
      cfg = config.custom.apps.gui;
    in
    {
      options.custom.apps.gui.enable =
        lib.mkEnableOption "Enable GUI utilities and graphical system tools";

      config = lib.mkIf cfg.enable {
        environment.systemPackages = with pkgs; [

          # web browser
          firefox

          # messaging
          telegram-desktop

          # graphics
          gimp
          vlc

          # note taking
          cherrytree

          # terminal
          alacritty

          gparted

          gpick # color picker.
          pcmanfm

          # Media
          obs-studio # video recorder / live streming.
          audacity # audio editing
          kdePackages.kdenlive # video editing.

          # Remote control
          tigervnc
          pkgs-unstable.nomachine-client

          # pdf annotation
          xournalpp
          # pdf viewer
          zathura

          # diagram
          drawio

          # comics readar
          foliate
          mcomix
        ];
      };
    };
}
