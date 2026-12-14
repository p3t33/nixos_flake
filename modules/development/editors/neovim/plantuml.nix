{ lib, ... }:
{
  flake.modules.homeManager.neovim = lib.mkOrder 800 (
    {
      config,
      lib,
      pkgs,
      ...
    }:
    {
      config = lib.mkIf config.programs.neovim.enable {
        programs.neovim.extraPackages = [ pkgs.graphviz ];
        programs.neovim.plugins = lib.mkOrder 800 (
          with pkgs.vimPlugins;
          [
            plantuml-syntax
            open-browser-vim
            {
              plugin = plantuml-previewer-vim.overrideAttrs (old: {
                postPatch = (old.postPatch or "") + ''
                  substituteInPlace autoload/plantuml_previewer.vim \
                    --replace-fail "'/tmp/plantuml-previewer'" 'tempname()'
                '';
              });
              type = "lua";
              config = ''
                vim.g['plantuml_previewer#java_path'] = '${pkgs.jre}/bin/java'
                vim.g['plantuml_previewer#plantuml_jar_path'] = '${pkgs.plantuml}/lib/plantuml.jar'
                vim.g['plantuml_previewer#viewer_path'] = vim.fn.tempname()
              '';
            }
          ]
        );
      };
    }
  );
}
