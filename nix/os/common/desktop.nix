{ inputs, config, pkgs, ... }:

let
  unstable = import inputs.nixos-unstable {
    system = pkgs.stdenv.hostPlatform.system;
    config = config.nixpkgs.config;
  };
  pkgs-26_05 = import inputs.nixos-26_05 {
    system = pkgs.stdenv.hostPlatform.system;
    config = config.nixpkgs.config;
  };

  # Keep notifications and bar popouts aligned with windows when the bar has a
  # negative bottomGap.  Upstream: duxlabs-dev/dux-shell#4600.
  # The QML tree is copied in postInstall, so patch it there.
  dms = inputs.dms.packages.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
    postInstall = (old.postInstall or "") + ''
      patch -p2 --no-backup-if-mismatch -d $out/share/quickshell/dms < ${./dms-popup-bottom-gap.patch}
    '';
  });

  arximboldi-overlay = self: super: {
    # fix broken for now
    dracula-icon-theme = super.dracula-icon-theme.overrideAttrs {
      version = "0-unstable-2025-08-2";
      src = self.fetchFromGitHub {
        owner  = "m4thewz";
        repo   = "dracula-icons";
        rev    = "de2a8edd94608ba0ac4dcf5a187af0ffaa511ebc";
        sha256 = "sha256-JUjC6oalD7teSzzdMqLTXn7eJTZQbPP/oDeLBC7bG6E=";
      };
    };

    # Optimize rubberband as much as possible... it seems to really ba
    # slow library not sure what more we can do about this...
    # rubberband = unstable.rubberband.overrideAttrs (attrs: {
    #   NIX_ENFORCE_NO_NATIVE = false;
    #   mesonFlags = ["-Dtests=disabled"
    #                 "--buildtype=release"
    #                 "--optimization=3"
    #                 "-Dcpp_args='-march=native'"];
    #   hardeningDisable = [ "all" ];
    # });

    # Compile Mixxx using a PortAudio build that supports JACK
    # Overriding PortAudio globally causes an expensive rebuild I want
    # to avoid until the change is merged upstream...
    # https://github.com/NixOS/nixpkgs/pull/157561
    # mixxx = (unstable.mixxx.override {
    #   rubberband = self.rubberband;
    # }).overrideAttrs (attrs: {
    #   NIX_ENFORCE_NO_NATIVE = false;
    #   cmakeFlags = attrs.cmakeFlags ++ ["-DOPTIMIZE=native"];
    #   hardeningDisable = [ "all" ];
    # });

    polkit-gnome-alias = self.runCommand "polkit-gnome-alias" {} ''
      mkdir -p $out/bin
      ln -s ${self.polkit_gnome}/libexec/polkit-gnome-authentication-agent-1 $out/bin/
    '';

    xdotool-arximboldi = with super; xdotool.overrideDerivation (attrs: rec {
      name = "xdotool-${version}";
      version = "git";
      src = fetchFromGitHub {
        owner = "arximboldi";
        repo = "xdotool";
        rev = "61ac3d0bad281e94a5d7b33316a72d48444aa60d";
        sha256 = "198944p7bndxbv41wrgjdkkrwnvddhk8dx6ldk0mad6c8p5gjdk1";
      };
    });

    mako = with super; mako.overrideDerivation (attrs: rec {
      name = "mako-${version}";
      version = "arximboldi-git";
      src = fetchFromGitHub {
        owner = "arximboldi";
        repo = "mako";
        rev = "ad04199c40844d50136c255d33a68bffb541496f";
        sha256 = "sha256-x4+J1RigiSlXlmFKJT01FhmdKZPPTeAtymHZiiecBho=";
      };
    });

    hyprland = unstable.hyprland;

    # broken with python 3.14 in nixos-26.11 (and unstable)
    mypaint = pkgs-26_05.mypaint;
  };

in
{

  i18n.extraLocaleSettings = {
    LC_TIME = "en_GB.UTF-8";
    LC_MEASUREMENT = "en_GB.UTF-8";
  };


  nixpkgs.overlays = [ arximboldi-overlay ];

  programs.hyprland.enable = true;
  # programs.niri.enable = true;

  hardware.opentabletdriver.enable = true;

  #xdg.portal = {
  #  enable = true;
  #  config.common.default = [ "hyprland" "gtk" ];
  #  extraPortals = [
  #    pkgs.xdg-desktop-portal-gtk
  #    pkgs.xdg-desktop-portal-hyprland
  #  ];
  #};

  #imports = [
  #  inputs.dms.nixosModules.greeter
  #];
  #programs.dank-material-shell.greeter = {
  #  enable = true;
  #  compositor.name = "hyprland";
  #  configHome = "/home/raskolnikov";
  #  quickshell.package = inputs.dms.inputs.quickshell.packages.${pkgs.stdenv.hostPlatform.system}.default;
  #  logs = {
  #    save = true;
  #    path = "/tmp/dms-greeter.log";
  #  };
  #};
  services.fprintd.enable = true;
  security.pam.services.greetd.fprintAuth = false;
  security.pam.services.login.fprintAuth = true;
  # Since nixos-26.11 ly's PAM stack just substacks `login`, so
  # ly.fprintAuth has no effect and the greeter waits on the fingerprint
  # reader before checking the password.  Point ly's auth at a login-like
  # stack without fprintd instead.
  security.pam.services.ly-auth = {
    fprintAuth = false;
    enableGnomeKeyring = true;
  };
  security.pam.services.ly.rules = {
    auth.login.modulePath = pkgs.lib.mkForce "ly-auth";
    password.login.modulePath = pkgs.lib.mkForce "ly-auth";
  };
  services.displayManager = {
    # gdm.enable = true;
    # lightdm.enable = true;
    # lightdm.greeters.enso.enable = false;
    # gdm.enable = true;
    ly.enable = true;
    ly.settings = {
      animation = "matrix";
      bigclock = true;
      default_input = "password";
      # auto_login_session = "hyprland";
      # auto_login_user = "raskolnikov";
    };
    # lightdm.enable = true;
    # lightdm.greeters.enso.enable = false;
  };

  # List packages installed in system profile. To search, run:
  # $ nix search wget
  environment.systemPackages = with pkgs; [
    # programming
    puredata

    # ai stuff
    # unstable.aider-chat-full

    # gnomeExtensions.x11-gestures # gone in nixos-26.11
    gnomeExtensions.tactile
    # gnomeExtensions.reorder-workspaces # gone in nixos-26.11
    gnomeExtensions.syncthing-toggle
    gnomeExtensions.astra-monitor
    gnomeExtensions.xwayland-indicator
    # gnomeExtensions.syncthing-indicator
    # gnomeExtensions.current-screen-only-for-alternate-tab
    touchegg

    obs-studio
    dconf-editor

    keepassxc
    pam_u2f

    # media
    smplayer
    mpv
    mplayer
    vlc
    jellyfin-desktop
    # audacious
    ffmpeg-full
    mkvtoolnix
    calibre
    qjackctl
    jack2
    # cheese
    sound-juicer
    soundconverter
    lame
    audacity
    gthumb
    gpodder
    # anbox
    # subberthehut
    # subdl
    python3Packages.subliminal
    easytag
    picard
    # vokoscreen

    # music
    unstable.mixxx
    helm
    vkeybd
    vmpk
    bitwig-studio

    # editing
    gimp-with-plugins
    krita
    inkscape
    # onlyoffice-desktopeditors
    libreoffice
    onlyoffice-desktopeditors
    #wpsoffice
    #softmaker-office-nx
    xournalpp
    pdftk
    gcolor3
    eyedropper
    blender
    imagemagickBig
    #okular
    poppler-utils
    dia
    figma-linux
    davinci-resolve
    # houdini
    kdePackages.kruler
    kdePackages.kmag
    tuhi
    inklingreader
    # kdePackages.wacomtablet # removed in nixos-26.11 (X11 only)
    mypaint
    libwacom
    # libwacom-surface
    # kdePackages.wacomtablet # removed in nixos-26.11 (X11 only)
    # haskellPackages.wacom-daemon
    pantheon.switchboard
    pantheon.switchboard-plug-wacom
    libinput
    input-remapper
    opentabletdriver
    rnote
    osu-lazer-bin

    # utils
    # gksu
    gnome-terminal
    stow
    usbutils
    trash-cli
    psmisc
    mesa-demos
    htop
    ntfs3g
    xkill
    appimage-run
    lsof
    #virtualbox
    lm_sensors
    stress-ng
    pv
    progress
    # alarm-clock-applet
    xmagnify
    wallutils
    xwallpaper
    gnome-network-displays
    smartmontools

    # partition manager
    gparted
    exfatprogs
    hfsprogs
    exfat
    exfatprogs

    # desktop
    numix-gtk-theme
    numix-cursor-theme
    numix-icon-theme
    numix-icon-theme-circle
    adementary-theme
    # lounge-gtk-theme # removed in nixos-26.11 (gtk2)
    yaru-remix-theme
    # stilo-themes # removed in nixos-26.11 (gtk2)
    # gradience
    themechanger
    adw-gtk3
    adwaita-qt
    adwaita-qt6
    darkly
    dracula-theme
    dracula-icon-theme
    kdePackages.qt6ct
    qt6Packages.qtstyleplugin-kvantum
    libsForQt5.qtstyleplugin-kvantum

    # plasma5.plasma-workspace # for xembedsniproxy
    haskellPackages.status-notifier-item
    # rofi
    (rofi.override {
      plugins = [
        rofi-calc
        rofi-bluetooth
        rofi-file-browser
        rofi-emoji
        rofi-top
        rofi-emoji
       rofi-pulse-select
        rofi-power-menu
      ];
    })
    rofi-mpd
    # clerk
    emote
    dmenu
    xdotool-arximboldi
    # pa_applet
    # pavucontrol
    pwvucontrol
    qpwgraph
    # helvum
    crosspipe
    pamixer
    gnome-bluetooth
    libnotify
    system-config-printer
    simplescreenrecorder
    vokoscreen-ng
    guvcview
    fswebcam
    # kdePackages.kamoso
    # niri
    # xwayland-satellite
    hyprland
    # hyprpanel # archived in nixos-26.11; using dms
    hyprpaper
    hyprpicker
    hyprsunset
    hypridle
    hyprlock
    sunsetr
    hyprshot
    kooha
    gtklock
    wev

    # unstable.quickshell
    wofi
    wofi-emoji
    wofi-power-menu
    bemenu
    bemoji
    # waybar
    playerctl
    brightnessctl
    wlprop
    wl-clipboard
    swaybg
    # mako
    # dmenu-wayland
    ydotool
    wtype
    wmctrl
    # dunst
    xhost
    xvkbd
    xbindkeys
    xautomation
    xmacro
    xsettingsd
    sway
    unetbootin
    # picom
    gnome-tweaks
    pango
    kitty
    gdm-settings
    # blueman
    # blueberry
    swayosd
    nwg-displays
    nwg-look
    # wlogout
    # wlock
    # mess with auto-start
    # picom
    # pasystray
    # mpdris2
    # blueberry
    polkit-gnome-alias
    networkmanagerapplet

    # nice shells
    # unstable.dms-shell
    dms
    unstable.dux-gop
    unstable.quickshell
    cava
    # matugen # causes generation of lots of files
    # quickshell
    # inputs.noctalia.packages.${pkgs.stdenv.hostPlatform.system}.default
    # unstable.noctalia-shell

    # https://github.com/NixOS/nixpkgs/issues/43836#issuecomment-419217138
    hicolor-icon-theme
    # gnome-icon-theme # removed in nixos-26.11 (gtk2)
  ];

  services.input-remapper.enable = true;

  security.pam.services.gtklock = {};

  programs.gdk-pixbuf.modulePackages = [ pkgs.librsvg ];
  gtk.iconCache.enable = true;

  # https://nixos.wiki/wiki/Fonts
  fonts = {
    enableDefaultPackages = true;
    fontDir.enable = true;
    enableGhostscriptFonts = true;
    packages = with pkgs; [
      corefonts
      vista-fonts
      inconsolata
      cantarell-fonts
      jetbrains-mono
      libertine
      nerd-fonts.jetbrains-mono
      nerd-fonts.zed-mono
      nerd-fonts.victor-mono
      nerd-fonts.iosevka
      ubuntu-classic
      dejavu_fonts
      noto-fonts
      noto-fonts-color-emoji
      openmoji-color
      fira
      fira-mono
      fira-code
      fira-code-symbols
      twemoji-color-font
      source-sans-pro
      roboto
      roboto-mono
      source-code-pro
      helvetica-neue-lt-std
      aileron
      inter
    ];
    fontconfig.useEmbeddedBitmaps = true;
    # fontconfig.localConf = builtins.readFile ./fontconfig.xml;
    # fontconfig.defaultFonts = {
    #   emoji = [ "Noto Color Emoji" ];
    #   monospace = [ "Noto Sans Mono" "emoji" ];
    #   sansSerif = [ "Noto Sans" "emoji" ];
    #   serif = [ "Noto Serif" "emoji" ];
    # };
    # fontconfig.defaultFonts = {
    #   emoji = [ "Noto Color Emoji" ];
    #   monospace = [  ];
    #   sansSerif = [  ];
    #   serif = [  ];
    # };
    # fontconfig.defaultFonts.emoji = ["OpenMoji Color"];
  };

  nixpkgs.config.retroarch = {
    enableNeoCD = true;
    enableFBNeo = true;
    enableFBAlpha2012 = true;
    enableMGBA = false;
    enableMAME = false;
    enableGenesisPlusGX = true;
    enableBeetleSNES = true;
    enableSnes9x = true;
    enableBeetleSaturnHW = true;
    enableBeetlePSXHW = true;
    enableDOSBox = true;
    enableMupen64Plus = true;
    enableParallelN64 = true;
    enableNestopia = true;
  };

  programs.evince.enable = true;
  programs.bash.completion.enable = true;
  programs.gnupg.agent = {
    enable = true;
    enableSSHSupport = true;
    pinentryPackage = pkgs.pinentry-gnome3;
  };

  services.openssh.enable = true;
  # services.tailscale.enable = true;
  services.sysprof.enable = true;
  # services.picom.enable = true;
  # services.picom.vSync = true;

  #virtualisation.virtualbox.host.enable = true;
  virtualisation.docker.enable = true;

  # services.blueman.enable = true;
  # services.touchegg.enable = true;

  services.flatpak.enable = true;

  hardware.graphics.enable32Bit = true;
  hardware.bluetooth.enable = true;

  services.gnome.tinysparql.enable = true;
  services.gnome.localsearch.enable = true;
  # deprecated?
  # xdg.portal.gtkUsePortal = true;

  programs.sway.enable = false;

  services.pantheon.apps.enable = false;
  # programs.pantheon-tweaks.enable = true;

  services.desktopManager = {
    gnome.enable = true;
    # pantheon.enable = false;
    # xfce.enable = false;
  };

  services.xserver = {
    enable = true;
    xkb.layout = "us";
    xkb.options = "eurosign:e";
    windowManager.xmonad = {
      enable = false;
      enableContribAndExtras = true;
      # haskellPackages = pkgs.haskell.packages.ghc8107;
      extraPackages = hs: [hs.taffybar];
    };
  };

  # qt.platformTheme = "gnome";
  xdg.icons.fallbackCursorThemes = ["Adwaita"];

  # add wayland support for slack et al
  environment.sessionVariables.NIXOS_OZONE_WL = "1";
  # environment.sessionVariables.QT_QPA_PLATFORM = "wayland";
  programs.xwayland.enable = true;

  # services.xserver.desktopManager.gnome.flashback.customSessions = [
  #   {
  #     wmName = "xmonad";
  #     wmLabel = "XMonad";
  #     wmCommand = "${pkgs.haskellPackages.xmonad}/bin/xmonad";
  #     enableGnomePanel = false;
  #   }
  # ];

  programs.dconf.enable = true;
  programs.seahorse.enable = true;
  security.pam.services.lightdm.enableGnomeKeyring = true;
  security.pam.services.gdm.enableGnomeKeyring = true;
  security.pam.services.sddm.enableGnomeKeyring = true;
  services.dbus.packages = [ pkgs.gnome-keyring pkgs.gcr_3 ];
  services.gnome.gnome-keyring.enable = true;

  security.pam.u2f.enable = true;
  services.udev.extraRules = ''
    KERNEL=="hidraw*", SUBSYSTEM=="hidraw", MODE="0664", GROUP="plugdev", TAG+="uaccess"
  '';

  # make sure tmp folder is big enough
  services.logind.settings.Login.RuntimeDirectorySize = ''4G'';

  security.sudo.extraConfig = ''
    Defaults timestamp_timeout=1440
  '';  # 60 * 24 -- one day
}
