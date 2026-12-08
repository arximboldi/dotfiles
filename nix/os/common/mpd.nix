{ inputs, config, pkgs, ... }@arg:
let
  unstable = import inputs.nixos-unstable {
    system = pkgs.stdenv.hostPlatform.system;
    config = config.nixpkgs.config;
  };

  overlay = self: super: {
    # latest version for workaround

    covergrid = with super;  python3Packages.buildPythonApplication rec {
      pname = "covergrid";
      version = "3.2.1";
      src = fetchGit {
        url = "https://gitlab.com/coderkun/mcg.git";
        rev = "75b99e5820f0f28f5cfb52507c9fb20f15b454fb";
      };
      postInstall = ''
         cp -r data $out/lib/python3.8/site-packages/mcg/
         glib-compile-schemas $out/share/glib-2.0/schemas
      '';
      nativeBuildInputs = [ glib wrapGAppsHook ];
      buildInputs = [ glib gtk3 gobject-introspection ];
      propagatedBuildInputs = with python3Packages; [
        glib gtk3
        pygobject3
        keyring
        avahi
      ];
      strictDeps = false;
    };

    cantata = inputs.cantata.packages.${pkgs.stdenv.hostPlatform.system}.default;

    # not in nixpkgs, upstream only ships electron bundles
    beacon = let
      pname = "beacon";
      version = "1.15.0";
      src = super.fetchurl {
        url = "https://github.com/mihaitom/beacon/releases/download/v${version}/Beacon-linux-x86_64.AppImage";
        hash = "sha256-0yoeGdFEHK4zIloxvoIFPdPc/H2m+C/vrAyDpN3r6Vk=";
      };
      contents = super.appimageTools.extractType2 { inherit pname version src; };
    in super.appimageTools.wrapType2 {
      inherit pname version src;
      extraInstallCommands = ''
        install -Dm444 ${contents}/beacon.desktop -t $out/share/applications
        substituteInPlace $out/share/applications/beacon.desktop \
          --replace-fail 'Exec=AppRun --no-sandbox' 'Exec=beacon'
        cp -r ${contents}/usr/share/icons $out/share
      '';
    };

    cantata-latest = super.cantata.overrideAttrs (attrs: rec {
      version = "3.4.0";
      patches = [];
      src = super.fetchFromGitHub {
        owner = "nullobsi";
        repo = "cantata";
        rev = "v3.4.0";
        sha256 = "sha256-jwIsuNgsd1TFb1Zkyen/AulGQfVY2RWKfAJaWvg4WMI=";
      };
      cmakeFlags = attrs.cmakeFlags ++ [
        "-DBUNDLED_KCATEGORIZEDVIEW=on"
        "-DBUNDLED_KARCHIVE=on"
        "-DBUNDLED_FONTAWESOME=on"
      ];
    });
  };

in
{
  nixpkgs.overlays = [ overlay ];

  # https://nixos.wiki/wikui/MPD
  services.mpd = {
    enable = true;
    user = "raskolnikov";
    dataDir = "/home/raskolnikov/.config/mpd";
    openFirewall = false;
    settings = {
      bind_to_address = "any";
      music_directory = "/home/raskolnikov/media/music/mpd";
      audio_output = [{
        type = "pipewire";
        name = "PipeWire Output";
      }];
    };
  };
  systemd.services.mpd.environment = {
    # https://gitlab.freedesktop.org/pipewire/pipewire/-/issues/609
    XDG_RUNTIME_DIR = "/run/user/${toString config.users.users.raskolnikov.uid}";
  };

  # in your configuration
  imports = [ inputs.media-logger.nixosModules.default ];

  services.media-logger = {
    enable = true;
    logsRoot = "%h/sync/doc/media-logs";   # systemd specifiers expand
    ignoreStreams = [ "telegram" "zapzap" ];
  };

  environment.systemPackages = with pkgs; [
    mpd

    mpd-sima
    inputs.mpd-sima-gui.packages.${pkgs.stdenv.hostPlatform.system}.default

    # clients
    cantata # qt 6
    inputs.nori.packages.${pkgs.stdenv.hostPlatform.system}.nori-desktop
    inputs.nori.packages.${pkgs.stdenv.hostPlatform.system}.nori-cli
    unstable.rufin
    beacon
    feishin

    amberol
    gapless
    tauon
    euphonica
    # gmpc
    plattenalbum
    ymuse
    # covergrid
    ncmpc
    ncmpcpp
    ario
    sonata
    # clerk
    mmtc
    mpc

    # integrations
    mpdris2-rs
    mpdas

    # library management
    beets
    tmsu
  ];
}
