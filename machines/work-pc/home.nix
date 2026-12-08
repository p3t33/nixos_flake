{ config, inputs, ... }:
let
  gpt-reasoning = "gpt-6.2-sol";
  gpt-workhorse = "gpt-6.1-terra";
in
{
  imports = [
    ./sops-home.nix
    inputs.self.modules.homeManager.profile-home-manager # imported via default.nix
  ];

  programs.antigravity-cli.enable = true;
  programs.gpg.enable = true;
  programs.git.signing.key = "1E92367826110BFDA2FE9A81C48C785D88D4E818!";
  programs.wezterm.enable = true;

  custom = {
    programs = {
      pi = {
        defaultProvider = "github-copilot";
        defaultModel = gpt-reasoning;
        models = {
          reasoning = "${config.custom.programs.pi.defaultProvider}/${gpt-reasoning}";
          workhorse = "${config.custom.programs.pi.defaultProvider}/${gpt-workhorse}";
        };
        defaultThinkingLevel = "medium";
      };
      gitCommitSignaturesWithGpg.enable = true;
      glabels.enable = true;
    };

    profiles.homeManager = {
      core.enable = true;
      desktop = {
        common.enable = true;
        wayland.enable = true;
      };
    };

    scripts.displayRecovery = {
      enable = true;
      builtInOutput = "eDP-1";
      expectedExternalDisplays = 2;
    };

    file.smartcardPublicKey = {
      enable = true;
      value = config.custom.shared.sshPublicKeys.work-pc.key;
    };

    desktop.wallpaper.name = "watchtower.png";

    waybar = {
      enableWlan = true;
      enableBattery = true;
      enableAllenTxTime = true;
    };
  };

  wayland.windowManager.sway.config.output = {
    "eDP-1".enable = "";
    "HP Inc. HP E273 CNK944188X" = {
      mode = "1920x1080@60Hz";
      position = "0 0";
      scale = "1";
      transform = "normal";
    };
    "HP Inc. HP E273 CNK944188W" = {
      mode = "1920x1080@60Hz";
      position = "1920 0";
      scale = "1";
      transform = "normal";
    };
  };
}
