{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:

{
  home.packages =
    with pkgs;
    let
      inherit (pkgs.stdenv.hostPlatform) isDarwin isLinux;
      commonPackages = [
        vscode-extensions.vscodevim.vim
        pi-coding-agent
        agent-browser

        wget
        curl
        ack
        tree
        fd
        ripgrep
        bc
        gnupg
        zip
        unzip
        rsync
        htop
        gotop
        lsof
        pstree
        inetutils
        tcpdump
        dnsutils
        mtr
        docker-compose
        mage
        unrar
        tldr
        librsvg
        gnumake
        cmake
        killall
        libnotify
        gcc
        pkg-config
        openconnect
        jre
        # python
        openvpn
        # dbeaver
        git
        tig
        bat
        pass
        colordiff
        nmap
        # evince  # Linux only - pulls in gnome-desktop which fails on Darwin
        # postman
        # brogue
        fastfetch
        kubectl
        (lib.lowPrio minikube)
        kompose
        k9s
        kubernetes-helm
        (google-cloud-sdk.withExtraComponents [ google-cloud-sdk.components.gke-gcloud-auth-plugin ])
        # ansible

        prettier
        # ccls  # Linux only - conflicts with haskell packages on Darwin
        clang-tools
        wakatime-cli
        texliveMedium

        pandoc

        yt-dlp
        hunspell
        hunspellDicts.en-ca
        hunspellDicts.fr-any
        aspell
        aspellDicts.en
        aspellDicts.fr
        delta
        dive
        delve
        pdftk
        jq
        nixfmt
        nix-index
        asciinema
        tmux
        kotlin
        figlet
        ripgrep
        sqlite
        wordnet
        delve
        awscli2

        # (retroarch.override {
        #   cores = with libretro; [
        #     bsnes-mercury
        #     mgba
        #     mupen64plus

        #     snes9x
        #     snes9x2010
        #     yabause
        #   ];
        # })

        # Discord doesnt work? fix is where in this line lol
        # (import inputs.nixpkgs-discord { inherit (pkgs) config system; }).discord
      ];
      linuxPackages = [
        vscode
        spotify
        slack
        audacity
        jetbrains.idea
        jetbrains.goland
        jetbrains.datagrip
        _1password-cli
        _1password-gui
        # rustdesk
        gnome-tweaks
        kdePackages.kdenlive
        lxappearance
        vlc
        libreoffice
        pomodoro

        finger_bsd
        parted
        xhost
        xmessage
        pciutils
        dmenu
        #
        chromium
        firefox
        discord
        # docker-compose
        # xorg.xhost
        # mage
        # unrar
        woeusb
        # xorg.xmessage
        # pciutils
        # openconnect
        # openvpn
        vagrant
        gedit
        gimp
        krita
        obs-studio
        arandr
        peek
        scrot
        rhythmbox
        nomacs
        # minikube
        # kompose
        gnomeExtensions.dash-to-dock
        gnomeExtensions.caffeine
        gnomeExtensions.system-monitor
        gnomeExtensions.appindicator
        gnomeExtensions.paperwm
        gnomeExtensions.gtile
        # texlive.combined.scheme-medium
        zoom-us
        nitrogen
        # pdftk
        # nix-index
        # kdenlive
        # pdftk
        volumeicon
        networkmanager_dmenu
        # dmenu
        blueman
        ccls
        evince
        (import inputs.nixpkgs-stable {
          system = pkgs.stdenv.hostPlatform.system;
        }).screenkey
      ];
      darwinPackages = [
        # Add macOS-specific packages here
      ];
    in
    commonPackages ++ lib.optionals isLinux linuxPackages ++ lib.optionals isDarwin darwinPackages;

}
