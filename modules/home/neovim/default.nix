{ pkgs, ... }:

{
  programs.neovim = {
    enable = true;
    viAlias = true;
    vimAlias = true;

    # No plugins here need the python/ruby providers. Set explicitly
    # because the default changed in home-manager 26.05.
    withPython3 = false;
    withRuby = false;

    # Plain vimscript, kept in its own file so it gets syntax
    # highlighting and can be edited without touching nix.
    extraConfig = builtins.readFile ./vimrc;

    plugins = with pkgs.vimPlugins; [
    ];
  };
}
