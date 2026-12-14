{ ... }:
{
  flake.modules.nixos.sound =
    { config, lib, ... }:
    {

      config = lib.mkIf config.services.pipewire.enable {
        # Enable sound
        # sound.enable = true;
        #need to be false or it will conflict with PipeWire..
        services.pulseaudio.enable = false;
        security.rtkit.enable = true;
        services.pipewire = {
          alsa.enable = true;
          alsa.support32Bit = true;
          # Used with pavucontrol
          pulse.enable = true;

          # If you want to use JACK applications, uncomment t    his
          #jack.enable = true;

          # use the example session manager (no others are packaged yet so this is enabled by default,
          # no need to redefine it in your config for now)
          #media-session.enable = true;
        };
      };
    };
}
