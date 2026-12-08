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
  programs.git.signing.key = "706318AA6E7AAE5B940C1D34A2615571865FB116!";
  programs.wezterm.enable = true;

  custom = {
    programs = {
      pi = {
        defaultModel = gpt-reasoning;
        models = {
          reasoning = "${config.custom.programs.pi.defaultProvider}/${gpt-reasoning}";
          workhorse = "${config.custom.programs.pi.defaultProvider}/${gpt-workhorse}";
        };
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

    file.smartcardPublicKey = {
      enable = true;
      value = config.custom.shared.sshPublicKeys.home-desktop.key;
    };

    desktop.wallpaper.name = "crane_at_night.png";
  };
}
