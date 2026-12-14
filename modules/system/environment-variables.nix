{ ... }:
{
  flake.modules.nixos.environment-variables =
    { ... }:
    {
      environment.variables.EDITOR = "nvim";
    };
}
