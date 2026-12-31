# Edit this configuration file to define what should be installed on
# your system.  Help is available in the configuration.nix(5) man page
# and in the NixOS manual (accessible by running ‘nixos-help’).

let
  nix-flatpak = (import <nixpkgs> {}).fetchFromGitHub {
    owner = "gmodena";
    repo = "nix-flatpak";
    rev = "v0.7.0";
    hash = "sha256-7ZCulYUD9RmJIDULTRkGLSW1faMpDlPKcbWJLYHoXcs=";
  };
in

{ config, pkgs, ... }:

let
  allowUnfreePredicate = pkg: builtins.elem (pkgs.lib.getName pkg) [
    "slack"
    "discord"
    "zoom"
    "steam"
    "steam-original"
    "steam-unwrapped"
    "steam-run"
    "android-studio-stable"
    "snes9x-gtk"

    "nvidia-x11"
    "nvidia-settings"
    "nvidia-kernel-modules"
    "corefonts"

    "open-webui"
  ];

  unstable = import <nixos-unstable> { config.allowUnfreePredicate = allowUnfreePredicate; };

  # Override llama-cpp to latest version with CUDA support
  llama-cpp =
    (pkgs.llama-cpp.override {
      cudaSupport = false;
      rocmSupport = false;
      metalSupport = false;
      # vulkanSupport = true;
      # Enable BLAS for optimized CPU layer performance (OpenBLAS)
      blasSupport = true;
    }).overrideAttrs
      (oldAttrs: rec {
        # version = "7205";
        version = "9433";
        src = pkgs.fetchFromGitHub {
          owner = "ggml-org";
          repo = "llama.cpp";
          tag = "b${version}";
          hash = "sha256-AKfjMx9SF4qyiSDRJqZN29fFJq7bMHpwguDuO6tQuf8=";
          leaveDotGit = true;
          postFetch = ''
            git -C "$out" rev-parse --short HEAD > $out/COMMIT
            find "$out" -name .git -print0 | xargs -0 rm -rf
          '';
        };
        # Enable native CPU optimizations (AVX, AVX2, etc.)
        cmakeFlags = (oldAttrs.cmakeFlags or []) ++ [
          "-DGGML_NATIVE=ON"
          "-DLLAMA_BUILD_EXAMPLES=ON"
        ];
        # nativeBuildInputs = (oldAttrs.nativeBuildInputs or []) ++ [
        #   pkgs.spirv-headers
        # ];
        # Disable Nix's march=native stripping
        preConfigure = ''
          export NIX_ENFORCE_NO_NATIVE=0
          ${oldAttrs.preConfigure or ""}
        '';
      });

  litarvanTheme = pkgs.buildNpmPackage {
    pname = "lightdm-webkit-theme-litarvan";
    version = "unstable-2023-03-10";

    # Compatibility fork used by the existing Sea Greeter packaging.
    src = pkgs.fetchFromGitHub {
      owner = "dragonfly1033";
      repo = "lightdm-webkit-theme-litarvan";
      rev = "e4e977239156f415a8e1c511317bcf73cfb4015f";
      hash = "sha256-03ttvg+w2Ikh/FfX0fgeL/KTy+C2DRaBXMwfMB+cppw=";
    };

    npmDepsHash =
      "sha256-+gaS/8Dr35lMKqfH9NKlCgJTpaqA0AlWS3Cx5TNrWyk=";

    installPhase = ''
      runHook preInstall

      mkdir -p "$out"
      cp -r dist/. "$out/"

      # Sea Greeter expects this file even when index.html is conventional.
      if [[ ! -e "$out/index.yml" ]]; then
        cat > "$out/index.yml" <<'EOF'
primary_html: index.html
EOF
      fi

      runHook postInstall
    '';
  };

  seaGreeter = pkgs.stdenv.mkDerivation {
    pname = "sea-greeter";
    version = "unstable-2024-02-03";

    src = pkgs.fetchFromGitHub {
      owner = "JezerM";
      repo = "sea-greeter";
      rev = "ffd2f3c52601127a46d478cd2cd4a9e03719c73f";
      hash = "sha256-jAk1DTftPtG9mj0NmDX0zhzRZkHAFpdAklRgBE3Orrc=";
      fetchSubmodules = true;
    };

    nativeBuildInputs = with pkgs; [
      meson
      ninja
      pkg-config
      typescript
      # makeWrapper
    ];

    buildInputs = with pkgs; [
      gtk3
      webkitgtk_4_1
      lightdm
      glib
      libyaml
    ];

    postPatch = ''
      substituteInPlace src/meson.build \
        --replace-fail "webkit2gtk-4.0" "webkit2gtk-4.1" \
        --replace-fail "webkit2gtk-web-extension-4.0" \
                       "webkit2gtk-web-extension-4.1"

      substituteInPlace src/theme.c \
        --replace-fail "/usr/share/web-greeter/themes/" \
                       "$out/usr/share/web-greeter/themes/"

      substituteInPlace src/settings.c \
        --replace-fail "/etc/lightdm/web-greeter.yml" \
                       "$out/etc/lightdm/web-greeter.yml" \
        --replace-fail "/usr/share/web-greeter/themes/" \
                       "$out/usr/share/web-greeter/themes/"

      substituteInPlace data/web-greeter.yml \
        --replace-fail "theme: gruvbox" "theme: litarvan" \
        --replace-fail "/usr/share/" "$out/usr/share/"
    '';

    configurePhase = ''
      runHook preConfigure

      meson setup build \
        --prefix=/usr \
        -Dwith-webext-dir="$out/usr/lib/sea-greeter"

      runHook postConfigure
    '';

    buildPhase = ''
      runHook preBuild
      ninja -C build
      runHook postBuild
    '';

    installPhase = ''
      runHook preInstall

      meson install -C build --destdir="$out"

      mkdir -p "$out/usr/share/web-greeter/themes"
      ln -s ${litarvanTheme} \
        "$out/usr/share/web-greeter/themes/litarvan"

      # wrapProgram "$out/usr/bin/sea-greeter" \
      #   --set WEBKIT_DISABLE_DMABUF_RENDERER 1

      substituteInPlace \
        "$out/usr/share/xgreeters/sea-greeter.desktop" \
        --replace-fail \
          "Exec=sea-greeter" \
          "Exec=$out/usr/bin/sea-greeter"

      # Required by NixOS's generic LightDM greeter option.
      ln -s \
        "$out/usr/share/xgreeters/sea-greeter.desktop" \
        "$out/sea-greeter.desktop"

      runHook postInstall
    '';
  };
in
{
  imports =
    [
      "${nix-flatpak}/modules/nixos.nix"

      # Include the results of the hardware scan.
      ./hardware-configuration.nix
      # Include machine-local configuration.
      ./local-configuration.nix
    ];

  # nixpkgs.overlays = [
  #   (self: super: { nix-direnv = super.nix-direnv.override { enableFlakes = true; }; })
  # ];

  # Use the systemd-boot EFI boot loader.
  boot.loader.systemd-boot.enable = true;
  boot.loader.systemd-boot.configurationLimit = 42;
  boot.loader.systemd-boot.memtest86.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;
  # boot.kernelPackages = pkgs.linuxPackages_6_0;
  # boot.kernelPackages = pkgs.linuxPackages_latest;

  # "silent" boot:
  boot.plymouth = {
    enable = true;
    # theme = "spinner";  # solar
    # theme = "cuts_alt";
    # theme = "connect";
    # theme = "hexagon_dots";
    theme = "hexagon_dots_alt";
    themePackages = [ pkgs.adi1090x-plymouth-themes ];
    extraConfig = ''DeviceScale=1'';
  };
  boot.consoleLogLevel = 0;
  boot.initrd.verbose = false;
  boot.kernelParams = [ "quiet" "splash" "boot.shell_on_fail" "loglevel=3" "rd.systemd.show_status=false" "rd.udev.log_level=3" "udev.log_priority=3" ];
  boot.initrd.systemd.enable = true;

  # Setup a swapfile
  swapDevices = [
    { device = "/swapfile"; }
  ];

  networking.hostName = pkgs.lib.removeSuffix "\n" (pkgs.lib.readFile /etc/nixos/hostname);
  # networking.wireless.enable = true;  # Enables wireless support via wpa_supplicant.
  networking.networkmanager.enable = true;

  environment.etc.hosts.mode = "0644"; # make /etc/hosts editable by root for vpn-slice

  # hardware.enableAllFirmware = true;
  # hardware.firmware = [ pkgs.linux-firmware ];
  # hardware.enableRedistributableFirmware = true;

  services.udisks2.enable = true;

  hardware.bluetooth.enable = true;
  services.blueman.enable = true;
  systemd.user.services.mpris-proxy2 = {
    enable = true;
    description = "Mpris proxy";
    after = [ "network.target" "sound.target" ];
    wantedBy = [ "default.target" ];
    serviceConfig.ExecStart = "${pkgs.bluez}/bin/mpris-proxy";
  };

  virtualisation.libvirtd = {
    enable = true;
    qemu = {
      package = pkgs.qemu_kvm;
      # runAsRoot = true;
      swtpm.enable = true;
    };
  };

  # # Set your time zone.
  # time.timeZone = "America/Sao_Paulo";
  services.automatic-timezoned.enable = true;

  # The global useDHCP flag is deprecated, therefore explicitly set to false here.
  # Per-interface useDHCP will be mandatory in the future, so this generated config
  # replicates the default behaviour.
  networking.useDHCP = false;

  # Configure network proxy if necessary
  # networking.proxy.default = "http://user:password@proxy:port/";
  # networking.proxy.noProxy = "127.0.0.1,localhost,internal.domain";

  # Select internationalisation properties.
  # i18n.defaultLocale = "en_US.UTF-8";
  # console = {
  #   font = "Lat2-Terminus16";
  #   keyMap = "us";
  # };

  # Setup Vulkan
  hardware.graphics.enable = true;
  hardware.graphics.extraPackages = with pkgs; [
    intel-media-driver
  ];

  # # Setup Intel GPU
  # services.xserver.videoDrivers = [ "intel" ];
  # hardware.graphics.extraPackages = with pkgs; [
  #   vpl-gpu-rt
  #   libvdpau-va-gl
  #   intel-media-driver
  #   intel-compute-runtime
  # ];
  # hardware.graphics.extraPackages32 = with pkgs.pkgsi686Linux; [ intel-vaapi-driver ];

  # # Setup NVIDIA GPU
  # services.xserver.videoDrivers = [ "nvidia" ];
  # # hardware.opengl = {
  # #   enable = true;
  # #   driSupport = true;
  # #   driSupport32Bit = true;
  # # };
  # hardware.nvidia = {
  #   package = config.boot.kernelPackages.nvidiaPackages.stable;
  #
  #   # modesetting.enable = false;  # true;
  #   modesetting.enable = true;
  #   powerManagement.enable = false;
  #   powerManagement.finegrained = false;  # TODO  probably want to set this to `true`
  #   open = true;
  #   nvidiaSettings = true;
  #
  #   # # For laptop:
  #   # prime = {
  #   #   intelBusId = "PCI:0:2:0";  # pci@0000:00:02.0 ==> 00:02.0 ==> 0:2:0
  #   #   nvidiaBusId = "PCI:1:0:0";  # pci@0000:01:00.0 ==> 01:00.0 ==> 1:0:0
  #   #
  #   #   # sync.enable = true;
  #   #   reverseSync.enable = true;
  #   #   allowExternalGpu = false;
  #   # };
  # };
  # assertions = [
  #   {
  #     assertion = pkgs.lib.versionAtLeast config.hardware.nvidia.package.version "570.86.16";
  #     message = ''
  #       The RTX 5090 requires NVIDIA Linux driver 570.86.16 or newer.
  #       Update the NixOS/nixpkgs channel or select a newer NVIDIA package.
  #     '';
  #   }
  # ];

  # Enable the X11 windowing system.
  services.xserver.enable = true;
  # services.displayManager.ly = {
  #   enable = true;
  #   settings = {
  #     asterisk = "0x2022";
  #     # bigclock = "en";
  #     clear_password = true;
  #     margin_box_h = 4;
  #     margin_box_v = 1;
  #     blank_box = false;
  #     hide_borders = true;
  #     hide_version_string = true;
  #     brightness_up_key = null;
  #     brightness_down_key = null;
  #   };
  # };
  services.xserver.displayManager.lightdm = {
    enable = true;
    greeters.gtk.enable = false;
    greeter = {
      enable = true;
      name = "sea-greeter";
      package = seaGreeter;
    };
  };
  services.accounts-daemon.enable = true;
  # services.xserver.desktopManager.gnome.enable = true;
  services.xserver.windowManager.xmonad = {
    enable = true;
    enableContribAndExtras = true;
    haskellPackages = pkgs.haskellPackages // {
      ghcWithPackages = pkgs.haskellPackages.ghcWithPackages.override {
        postBuild = ''
          wrapProgram "$out/bin/ghc" \
            --add-flags "-L${pkgs.libxfixes}/lib -lXfixes" \
            --add-flags "-optl-Wl,-rpath,${pkgs.libxfixes}/lib"
        '';
      };
    };
    extraPackages = haskellPackages: with haskellPackages; [
      aeson
      utf8-string
      process_1_6_28_0
      xmobar
      bimap
      JuicyPixels
    ];
  };
  services.xserver.windowManager.awesome = {
    enable = true;
    luaModules = with pkgs.luaPackages; [
      vicious
    ];
  };
  # services.xserver.desktopManager.gnome.enable = true;

  # Configure keymap in X11
  # services.xserver.layout = "us";
  # services.xserver.xkbOptions = "eurosign:e";

  # Enable CUPS to print documents.
  services.printing = {
    enable = true;
    browsing = true;
    drivers = with pkgs; [ hplip ];
  };
  services.avahi = {
    enable = true;
    nssmdns4 = true;
  };

  # Enable sound.
  # sound.enable = true;
  # services.pulseaudio.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    pulse.enable = true;
    # wireplumber.extraConfig.bluetoothEnhancements = {
    #   "monitor.bluez.properties" = {
    #     "bluez5.enable-sbc-xq" = true;
    #     "bluez5.enable-msbc" = true;
    #     "bluez5.enable-hw-volume" = true;
    #     "bluez5.roles" = [ "hsp_hs" "hsp_ag" "hfp_hf" "hfp_ag" ];
    #   };
    # };
  };
  # hardware.bluetooth.settings = {
  #   General = {
  #     Enable = "Source,Sink,Media,Socket";
  #   };
  # };

  # Enable touchpad support (enabled default in most desktopManager).
  services.libinput.enable = true;
  services.xserver.wacom.enable = true;

  # Define a user account. Don't forget to set a password with ‘passwd’.
  users.users.daniel = {
    description = "Daniel Csillag";
    isNormalUser = true;
    extraGroups = [ "wheel" "networkmanager" "libvirt" "libvirtd" "kvm" "qemu-libvirtd" ]; # Enable ‘sudo’ for the user.
    shell = pkgs.zsh;
  };

  programs.zsh.enable = true;

  # List packages installed in system profile. To search, run:
  # $ nix search wget
  environment.systemPackages = with pkgs; let
    yuescript = stdenv.mkDerivation rec {
      name = "yuescript";
      version = "0.9.5";
      src = fetchFromGitHub {
        owner = "pigpigyyy";
        repo = "Yuescript";
        rev = "738154d37dd4ec20b09acd0f9f81601d0dc069ba";
        sha256 = "XyNczRcNsKWYhcYZN84qqDuvO4O69syuQIR5gT4h68s=";
        fetchSubmodules = true;
      };

      installPhase = ''mkdir -p $out/bin && make install DESTDIR=$out INSTALL_PREFIX= SHELL=${bash}/bin/bash'';
    };

    my-zathura = stdenv.mkDerivation rec {
      name = "zathura";
      version = "nightly-2023-11-27";
      # FIXME new fetch
      src = fetchFromGitHub {
        owner = "pigpigyyy";
        repo = "Yuescript";
        rev = "738154d37dd4ec20b09acd0f9f81601d0dc069ba";
        sha256 = "XyNczRcNsKWYhcYZN84qqDuvO4O69syuQIR5gT4h68s=";
        fetchSubmodules = true;
      };

      installPhase = ''mkdir -p $out/bin && make install DESTDIR=$out INSTALL_PREFIX= SHELL=${bash}/bin/bash'';
    };

    # streambinder-vpnc = stdenv.mkDerivation rec {
    #   name = "vpnc";
    #   version = "0.5.3";
    #   src = fetchFromGitHub {
    #     owner = "streambinder";
    #     repo = "vpnc";
    #     rev = "c8bb5371b881f8853f191c495e762f834c9def5d";
    #     sha256 = "1j1p83nfc2fpwczjcggsby0b44hk97ky0s6vns6md3awlbpgdn57";
    #     fetchSubmodules = true;
    #   };
    #
    #   buildInputs = [ pkg-config perl libgcrypt gnutls ];
    #
    #   postPatch = ''patchShebangs src/makeman.pl'';
    #
    #   makeFlags = [
    #     "PREFIX=$(out)"
    #     "ETCDIR=$(out)/etc/vpnc"
    #     "SCRIPT_PATH=$(out)/etc/vpnc/vpnc-script"
    #   ];
    # };

    # my-eww = rustPlatform.buildRustPackage rec {
    #   pname = "eww";
    #   version = "0.3.0";
    #   src = fetchFromGitHub {
    #     owner = "elkowar";
    #     repo = pname;
    #     rev = "0b0715fd505200db5954432b8a27ed57e3e6a72a";
    #     sha256 = "sha256-wtrq8crcN7fdNAkCqKHrPpptP4FOEQwReUnSFcCMQzs=";
    #   };
    #   cargoSha256 = "sha256-3hGA730g8E4rwQ9V0wSLUcAEmockXi+spwp50cgf0Mw=";
    #   nativeBuildInputs = [ pkg-config ];
    #   buildInputs = [ gtk3 ] ++ lib.optional false gtk-layer-shell;
    #   buildNoDefaultFeatures = false;
    #   buildFeatures = lib.optional false "wayland";
    #   cargoBuildFlags = [ "--bin" "eww" ];
    #   cargoTestFlags = cargoBuildFlags;
    #   RUSTC_BOOTSTRAP = 1;
    # };
    neovim-nightly = (builtins.getFlake "github:neovim/neovim?dir=contrib").packages.x86_64-linux.default;
  in
  [
    linux-firmware

    # Text editor
    vim
    (unstable.neovim.override {
      withPython3 = true;
      extraPython3Packages = p: with p; [
        pynvim
        jupyter-client
        pillow
        cairosvg

        # python-lsp-server
        # pylsp-mypy
        # python-lsp-black
      ];
    })
    yuescript
    unstable.typst

    # LSPs
    rust-analyzer
    zls
    clang-tools # this provides clangd
    lldb
    lua-language-server
    pyright
    # python39Packages.python-lsp-server # already present way later
    haskell-language-server
    texlab
    # TODO vimls
    # rnix-lsp
    unstable.tinymist
    # unstable.aider-chat  # not quite an LSP, but...
    harper
    basedpyright
    typescript-language-server
    unstable.ty

    uv

    # Download tools
    wget
    curl
    #unstable.youtube-dl
    unstable.yt-dlp
    git # ... and git
    git-lfs
    gitoxide
    unstable.jujutsu
    unstable.jjui
    gh

    # Misc linux utils
    lshw
    pciutils
    usbutils
    lsof
    file
    nix-index
    comma
    socat
    nixos-shell

    # Misc tools
    ripgrep
    fd
    procs
    eza
    delta
    bat
    viu
    tokei
    highlight
    tldr
    fzf
    broot
    entr
    jq
    pfetch
    onefetch
    parallel
    sshfs
    rclone
    gpp
    # unstable.taskell
    hyperfine
    zoxide
    unstable.vhs
    # smartcat
    (llm.withPlugins {
      llm-anthropic = true;
      llm-gemini = true;
      llm-groq = true;
      llm-ollama = true;
      llm-jq = true;
    })
    unstable.opencode
    unstable.pi-coding-agent
    (pkgs.callPackage ./pkgs/codex-usage {})
    unstable.gemini-cli
    # llama-cpp
    unstable.runpodctl

    # Development tools
    rustfmt
    clippy
    cargo-edit
    cargo-audit
    cargo-bloat
    #cargo-crev
    cargo-criterion
    #cargo-cross
    cargo-deny
    cargo-expand
    cargo-fuzz
    cargo-license
    cargo-udeps
    cargo-valgrind
    cargo-watch
    cargo-flamegraph
    unstable.cargo-show-asm
    cargo-tarpaulin
    # cargo-llvm-cov
    cargo-nextest
    python3Packages.jupytext

    # Image tools
    imagemagick

    # Archive tools
    atool
    zip
    unzip
    bzip2
    gzip

    # System monitors
    htop
    bottom

    # File manager
    lf
    yazi
    nautilus

    # Calculator
    unstable.numbat

    # Pandoc
    pandoc
    # TODO pandoc-citeproc
    # TODO pandoc-crossref

    # ZSH
    starship
    direnv
    nix-direnv

    # # VPN
    # streambinder-vpnc
    # vpnc-scripts
    # vpn-slice
    unstable.proton-vpn-cli

    # Desktop
    udiskie
    dragon-drop
    pulseaudio
    networkmanagerapplet
    unstable.picom
    xterm
    alacritty
    unstable.kitty
    neovide
    stack
    eww # my-eww
    quickshell
    redshift
    dzen2
    polybar
    rofi
    rofi-pass
    rofi-rbw
    rofi-network-manager
    rofi-bluetooth
    # dunst
    playerctl
    (python3.withPackages (ps: with ps; [
      pynvim
      jupyter-client
      pillow
      cairosvg

      # python-lsp-server
      rope
      # pylsp-mypy
      # python-lsp-ruff
      # python-lsp-black
    ]))
    ueberzugpp
    scrot
    maim
    feh
    zenity
    xmodmap
    xwininfo
    wmctrl
    xdotool
    xdo
    xcape
    xbindkeys
    xclip
    pulsemixer
    libnotify
    libsecret
    brightnessctl
    pamixer
    screenkey
    xlayoutdisplay
    mons
    gnome-boxes
    dnsmasq  # for VM networking
    # bottles
    napari
    galaxy-buds-client

    # GTK themes
    arc-theme
    ayu-theme-gtk
    materia-theme

    # Password manager
    pass
    unstable.rbw
    pinentry-gnome3
    pinentry-tty

    # GUI Programs
    luakit
    # unstable.qutebrowser
    brave
    firefox
    mpv
    libreoffice
    arandr
    pavucontrol
    unstable.nsxiv
    zathura
    pympress
    sioyek
    xournalpp
    rnote
    slack
    unstable.discord
    unstable.mailspring
    gnome-calendar
    geary
    thunderbird
    snes9x-gtk
    ryubing
    unstable.dolphin-emu
    blender

    # Remote access
    sunshine
  ];
  programs.slock.enable = true;

  programs.steam = {
    enable = true;
    remotePlay.openFirewall = true;
    dedicatedServer.openFirewall = true;
    localNetworkGameTransfers.openFirewall = true;
  };

  xdg.mime.defaultApplications = {
    "application/pdf" = "zathura.desktop";
    "image/png" = "nsxiv.desktop";
    "image/jpeg" = "nsxiv.desktop";
    "video/mp4" = "mpv.desktop";
  };

  # trace: warning: xdg-desktop-portal 1.17 reworked how portal implementations are loaded, you
  # should either set `xdg.portal.config` or `xdg.portal.configPackages`
  # to specify which portal backend to use for the requested interface.
  #
  # https://github.com/flatpak/xdg-desktop-portal/blob/1.18.1/doc/portals.conf.rst.in
  #
  # If you simply want to keep the behaviour in < 1.17, which uses the first
  # portal implementation found in lexicographical order, use the following:
  fonts.packages = with pkgs; [
    google-fonts
    corefonts
  ] ++ builtins.filter lib.attrsets.isDerivation (builtins.attrValues nerd-fonts);

  programs.firejail = {
    enable = true;
    wrappedBinaries = {
      zoom = {
        executable = "${unstable.zoom-us}/bin/zoom";
      };
    };
  };

  # Some programs need SUID wrappers, can be configured further or are
  # started in user sessions.
  # programs.mtr.enable = true;
  programs.gnupg.agent = {
    enable = true;
    enableSSHSupport = true;
    #pinentryFlavor = "gnome3";
  };
  services.pcscd.enable = true;

  # List services that you want to enable:

  services.locate.enable = true;

  programs.fuse.userAllowOther = true;
  systemd.services.NetworkManager-wait-online.enable = false;
  # systemd.services.rcloneGDrive = {
  #   wantedBy = [ "default.target" ]; # [ "multi-user.target" ]
  #   after = [ "network-online.target" ];
  #   wants = [ "network-online.target" ];
  #   description = "rclone: Remote FUSE filesystem for cloud storage config mygoogledrive";
  #   serviceConfig = {
  #     Type = "notify";
  #     User = "daniel";
  #     ExecStartPre = ''-${pkgs.coreutils}/bin/mkdir -p /home/daniel/mnt/mygoogledrive'';
  #     # ExecStart = ''${pkgs.rclone}/bin/rclone mount --config=/home/daniel/.config/rclone/rclone.conf --vfs-cache-mode writes --vfs-cache-max-size 100M --log-level INFO --log-file /tmp/rclone-mygoogledrive.log --umask 022 --allow-other mygoogledrive: /home/daniel/mnt/mygoogledrive'';
  #     ExecStart = ''${pkgs.rclone}/bin/rclone mount --config=/home/daniel/.config/rclone/rclone.conf --vfs-cache-mode writes --vfs-cache-max-size 100M --log-level INFO --log-file /tmp/rclone-mygoogledrive.log --umask 022 --allow-other mygoogledrive: /home/daniel/mnt/mygoogledrive'';
  #     ExecStop = ''${pkgs.fuse}/bin/fusermount -u /home/daniel/mnt/mygoogledrive'';
  #     Restart = "always";
  #     RestartSec = "10s";
  #     Environment = [ "PATH=/run/wrappers/bin:$PATH" ];
  #   };
  # };
  security.wrappers = {
    fusermount.source = "${pkgs.fuse}/bin/fusermount";
  };

  # # Configure llama-swap as a systemd service
  # systemd.services.llama-swap = {
  #   description = "llama-swap - OpenAI compatible proxy with automatic model swapping";
  #   after = [ "network.target" ];
  #   wantedBy = [ "multi-user.target" ];
  #
  #   serviceConfig = {
  #     Type = "simple";
  #     User = "daniel";
  #     Group = "users";
  #     # Point to your declarative config file
  #     ExecStart = "${pkgs.llama-swap}/bin/llama-swap --config /etc/llama-swap/config.yaml --listen 0.0.0.0:9292 --watch-config";
  #     Restart = "always";
  #     RestartSec = 10;
  #
  #     # Environment for CUDA support
  #     Environment = [
  #       "PATH=/run/current-system/sw/bin"
  #       "LD_LIBRARY_PATH=/run/opengl-driver/lib:/run/opengl-driver-32/lib"
  #     ];
  #   };
  # };
  # services.llama-cpp = {
  #   package = llama-cpp;
  #   enable = true;
  #   # model = "/home/daniel/library/models/Gemma-4-E4B-It-7.5B-BF16.Q8_0.gguf";
  #   model = "/usr/models/Gemma-4-E4B-It-7.5B-BF16.Q8_0.gguf";
  #   # model = "/usr/models/Gemma-4-E4B-It-7.5B-BF16.Q4_K_M.gguf";
  #   host = "0.0.0.0";
  #   port = 9091;
  # };
  # services.open-webui = {
  #   enable = true;
  #   host = "0.0.0.0";
  #   port = 9090;
  #   environment = {
  #     "WEBUI_AUTH" = "False";
  #   };
  # };

  services.flatpak = {
    enable = true;
    packages = [
      "com.github.tchx84.Flatseal"
      "com.usebottles.bottles"
    ];
  };
  xdg.portal = {
    enable = true;
    extraPortals = [
      pkgs.xdg-desktop-portal-gtk
    ];
    config.common = {
      default = [ "gtk" ];
      "org.freedesktop.impl.portal.FileChooser" = [ "gtk" ];
    };
  };

  # Ollama:
  services.ollama.enable = true;

  # Enable the OpenSSH daemon.
  services.openssh.enable = true;
  services.openssh.settings.X11Forwarding = true;
  # services.openssh.ports = [ 49106 ];
  programs.mosh.enable = true;

  services.tailscale.enable = true;
  networking.firewall.checkReversePath = "loose";

  # # Enable remote desktop
  # services.xrdp = {
  #   enable = true;
  #   defaultWindowManager = "xmonad";
  # };
  # services.x2goserver.enable = true;

  services.libinput = {
    mouse = {
      naturalScrolling = true;
    };
    touchpad = {
      naturalScrolling = true;
      accelProfile = "flat";
      # tappingButtonMap = "lrm";
    };
  };

  # services.redshift = {
  #   enable = true;
  #   temperature.day = 6500;
  #   temperature.night = 4500;  # default is 4500
  # };
  # location.provider = "geoclue2";
  # services.geoclue2 = {
  #   enable = true;
  #   # geoProviderUrl = "https://api.beacondb.net/v1/geolocate";
  #   geoProviderUrl = "https://www.googleapis.com/geolocation/v1/geolocate?key=YOUR_API_KEY_HERE";
  # };
  # services.xserver.displayManager.sessionCommands = ''
  #   # Start the Geoclue authorization agent for Redshift
  #   systemctl --user start geoclue-agent.service &
  # '';

  # Enable the keyring for Mailspring
  services.gnome.gnome-keyring.enable = true;
  security.pam.services.login.enableGnomeKeyring = true;
  programs.seahorse.enable = true;
  services.xserver.updateDbusEnvironment = true;

  # For GNOME Calendar:
  programs.dconf.enable = true;
  services.gnome.evolution-data-server.enable = true;
  services.gnome.gnome-online-accounts.enable = true;

  # Open ports in the firewall.
  networking.firewall.allowedTCPPorts = [ 3389 8080 ];
  networking.firewall.allowedUDPPorts = [ 8080 ];
  # Or disable the firewall altogether.
  # networking.firewall.enable = false;

  # LocalSend
  programs.localsend.enable = true;

  # KDE Connect
  programs.kdeconnect.enable = true;

  # virt-manager
  programs.virt-manager.enable = true;

  # virtualisation.docker = {
  #   enable = true;
  #   rootless = {
  #     enable = true;
  #     setSocketVariable = true;
  #   };
  # };

  programs.nix-ld.enable = true;

  powerManagement.enable = true;
  services.thermald.enable = true;
  services.auto-cpufreq.enable = true;
  services.auto-cpufreq.settings = {
    battery = {
      governor = "powersave";
      turbo = "never";
    };
    charger = {
      governor = "powersave";
      turbo = "auto";
    };
  };

  nixpkgs.config.allowUnfreePredicate = allowUnfreePredicate;
  nix.settings.experimental-features = [ "nix-command" "flakes" ];

  # Upgrade automatically once a day:
  #system.autoUpgrade.enable = true;

  # This value determines the NixOS release from which the default
  # settings for stateful data, like file locations and database versions
  # on your system were taken. It‘s perfectly fine and recommended to leave
  # this value at the release version of the first install of this system.
  # Before changing this value read the documentation for this option
  # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
  system.stateVersion = "21.11"; # Did you read the comment?

}
