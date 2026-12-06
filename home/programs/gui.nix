{
  config,
  pkgs,
  inputs,
  lib,
  ...
}:

let
  inherit (pkgs.stdenv.hostPlatform) isLinux;
  flexokiGtk = pkgs.stdenvNoCC.mkDerivation {
    pname = "flexoki-gtk";
    version = "2026-03-07";
    src = pkgs.fetchFromGitHub {
      owner = "kepano";
      repo = "flexoki";
      rev = "8d723bac4a9ac46adfdf99d42155286977aac72a";
      hash = "sha256-IxnvoZ9hGEvwq/PBbHTL5L2a2kxMSXSINIfd5Dg9ttA=";
    };
    installPhase = ''
      mkdir -p $out/share/themes/flexoki
      cp -r gtk/. $out/share/themes/flexoki
    '';
  };
in
(lib.mkIf isLinux {

  gtk = {
    enable = true;
    iconTheme = {
      package = pkgs.numix-icon-theme-square;
      name = "Numix-Square";
    };
    font = {
      name = "IBM Plex Sans Text";
      package = pkgs.ibm-plex;
      size = 11;
    };
    theme = {
      package = flexokiGtk;
      name = "flexoki";
    };
  };

  fonts.fontconfig.enable = true;

  home = {
    pointerCursor = {
      x11.enable = true;
      package = pkgs.bibata-cursors;
      name = "Bibata_Oil";
      size = 48;
    };
  };
})
