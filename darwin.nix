{
  config,
  pkgs,
  lib,
  isWork,
  ...
}:

# defaults write com.microsoft.VSCode ApplePressAndHoldEnabled -bool false

let
  inherit (pkgs.stdenv.hostPlatform) isDarwin isLinux;

in
(builtins.trace "Base system imports was set to Darwin" {

  nix.nixPath = [ "nixpkgs=${pkgs.path}" ];

  nixpkgs.config.allowUnfree = true;

  home-manager.useGlobalPkgs = true;
  home-manager.useUserPackages = true;

  # List packages installed in system profile. To search by name, run:
  # $ nix-env -qaP | grep wget
  environment.systemPackages = [ pkgs.vim ];
  # networking.hosts = {
  #   "192.168.2.64" = [ "r630.local" "traduir.notarock.lol" ];
  # };

  fonts = {
    packages = with pkgs; [
      dejavu_fonts
      open-sans
      font-awesome
      ibm-plex
      nerd-fonts.symbols-only
    ];
  };

  environment.variables = {
    EDITOR = "vim";
  };

  programs.zsh.enable = true;
  programs.zsh.loginShellInit = ''
    eval "$(/opt/homebrew/bin/brew shellenv)"
  '';

  programs.gnupg.agent = {
    enable = true;
    enableSSHSupport = true;
  };

  nix = {
    gc.automatic = true;
    optimise.automatic = true;
    settings = {
      # package = pkgs;
      max-jobs = lib.mkDefault 8;

      sandbox = false;
      extra-sandbox-paths = [
        "/System/Library/Frameworks"
        "/System/Library/PrivateFrameworks"
        "/usr/lib"
        "/private/tmp"
        "/private/var/tmp"
        "/usr/bin/env"
      ];
      extra-experimental-features = [
        "nix-command"
        "flakes"
      ];
    };
  };

  # Used for backwards compatibility, please read the changelog before changing.
  # $ darwin-rebuild changelog
  system.stateVersion = 5;

  # Set the primary user for user-specific options (can be overridden per-host in flake.nix)

  system.keyboard.enableKeyMapping = true;

  system.defaults.NSGlobalDomain."com.apple.keyboard.fnState" = true;

  system.defaults.NSGlobalDomain.NSDocumentSaveNewDocumentsToCloud = false;

  system.defaults.NSGlobalDomain.NSNavPanelExpandedStateForSaveMode = true;
  system.defaults.NSGlobalDomain.NSNavPanelExpandedStateForSaveMode2 = true;

  system.defaults.dock.wvous-tr-corner = 12; # Top left -> Notification Center
  system.defaults.dock.wvous-tl-corner = 11; # Top Right -> Launchpad

  system.defaults.NSGlobalDomain.AppleInterfaceStyleSwitchesAutomatically = true; # Light / Dark modes

  system.defaults.NSGlobalDomain.AppleShowAllExtensions = true;
  system.defaults.finder = {
    ShowStatusBar = true;
    _FXShowPosixPathInTitle = true;
    ShowPathbar = true;
    FXPreferredViewStyle = "Nlsv";
    AppleShowAllExtensions = true;
  };

  system.defaults.".GlobalPreferences"."com.apple.sound.beep.sound" =
    "/System/Library/Sounds/Frog.aiff";

  system.defaults.dock.show-recents = false;
  services.skhd.enable = false;

  # Homebrew integration
  homebrew = {
    enable = true;
    # brewPrefix = "/usr/local/bin";
    brews = [
      "argocd"
      "java"
      "neovim"
      "cocoapods"
      "ffmpeg"
      "herdr"
      "kubetail"
      "ncdu"
      "ncurses"
      "syncthing"
      "terminal-notifier"
      "yq"
      "asdf"
      "doctl"
      "glab"
      "libnghttp3"
      "libngtcp2"
      "libpq"
      "mcp-grafana"
      "node"
      "opencode"
      "pnpm"
      "portaudio"
      "uv"
      "watch"
      "watchman"
    ]
    ++ lib.optionals isWork [
      "auth0/auth0-cli/auth0"
      "cloudflared"
      "schpet/tap/linear"
    ];
    onActivation = {
      cleanup = "none";
      autoUpdate = false;
      upgrade = false;
    };
    taps = lib.optionals isWork [
      "auth0/auth0-cli"
      "schpet/tap"
    ];
    casks = [
      "audacity"
      "balenaetcher"
      "chatgpt"
      "emacs-app"
      "flutter"
      "claude-code"
      "obs"
      "gimp"
      "nextcloud"
      "krita"
      "visual-studio-code"
      # "yubico-yubikey-manager"
      "steam"
      "raycast"
      "1password"
      "discord"
      "spotify"
      "slack"
      "kitty"
      "rectangle"
      "firefox"
      "google-chrome"
      "lens"
      # "mpv"
      "yubico-authenticator"
      "ghostty"
      "lm-studio"
      "claude"
      "docker-desktop"
      "zulu@17"
    ]
    ++ lib.optionals isWork [
      "android-studio"
      "dbeaver-community"
      "linear"
      "notion"
    ];
  };

})
