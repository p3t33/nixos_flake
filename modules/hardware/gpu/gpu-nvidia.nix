{ ... }:
{
  flake.modules.nixos.gpu-nvidia =
    { config, lib, ... }:

    let
      cfg = config.custom.hardware.nvidia;
    in
    {
      options.custom.hardware.nvidia.enable =
        lib.mkEnableOption "Enable NVIDIA proprietary driver configuration";

      config = lib.mkIf cfg.enable {
        # As I am using nvidia proproitnery drivers
        # I don't need to install mesa.drivers and rocm-opencl-icd
        # as they are already part of the driver.

        services.xserver.videoDrivers = [
          "modesetting"
          "nvidia"
        ];

        hardware.nvidia = {
          modesetting.enable = true;
          open = false;
          nvidiaSettings = true;
          package = config.boot.kernelPackages.nvidiaPackages.stable;
        };

        # Note there is also an option to add the driver to load early
        # but this is duggested only as part of Troubleshooting(unlike in the case
        # of amd).
      };
    };
}
