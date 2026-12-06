{
  config,
  osConfig,
  lib,
  pkgs,
  inputs,
  ...
}:

let
  DOOMLOCALDIR = "${config.xdg.dataHome}/doom";
  DOOMDIR = "${config.xdg.configHome}/doom";
  inherit (pkgs.stdenv.hostPlatform) isLinux;
in
{
  home = {
    packages =
      with pkgs;
      [
        nixfmt

        shellcheck
        shfmt

        yaml-language-server
        editorconfig-checker
        editorconfig-core-c

        gopls
        gomodifytags
        gotests
        gore

        nodejs_22

        python3
        terraform

        rustc
        cargo
        html-tidy
        stylelint
        js-beautify

        terraform-ls

        (pkgs.makeDesktopItem {
          name = "Emacs";
          exec = "emacs";
          comment = "Editor";
          desktopName = "Emacs";
          genericName = "Editor";
        })
      ]
      ++ (lib.optionals isLinux [
        haskellPackages.haskell-language-server
        haskellPackages.hoogle
        haskellPackages.cabal-install
      ]);

    sessionVariables = { inherit DOOMLOCALDIR DOOMDIR; };
    sessionPath = [ "${config.xdg.configHome}/emacs/bin" ];
  };

  programs.emacs = lib.mkIf isLinux {
    enable = true;
    package = pkgs.emacs30-pgtk;
  };

  systemd.user.sessionVariables = { inherit DOOMLOCALDIR DOOMDIR; };

  xdg.configFile = {
    "emacs" = {
      source = pkgs.applyPatches {
        name = "doom-emacs-source";
        src = inputs.doom-emacs;
      };
      recursive = true;
    };

    "doom" = {
      recursive = true;
      source = ../configs/doom.d;
      force = true;
    };

    "doom/extra.el".text = ''
      (setq wakatime-cli-path "${pkgs.wakatime-cli}/bin/wakatime-cli")

      (let ((font-family "Essential PragmataPro"))
        (setq doom-variable-pitch-font (font-spec :family "IBM Plex Sans Condensed")
              doom-font (font-spec :family font-family :size 14)
              doom-big-font (font-spec :family font-family :size 24)))
    '';
  };

}
