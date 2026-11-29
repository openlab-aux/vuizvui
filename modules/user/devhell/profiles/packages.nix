{ config, pkgs, lib, ... }:

let
  cfg = config.vuizvui.user.devhell.profiles.packages;

in {
  options.vuizvui.user.devhell.profiles.packages = {
    enable = lib.mkEnableOption "Packages profile for devhell";
  };

  config = lib.mkIf cfg.enable {
    nixpkgs.overlays = lib.singleton (lib.const (super: {
      ncmpcpp = super.ncmpcpp.override {
        visualizerSupport = true;
        clockSupport = true;
      };

      sox = super.sox.override {
        enableLame = true;
      };
    }));

    nixpkgs.config = {
      allowUnfree = true;

      systemd = {
        enableKDbus = true;
      };

      firefox = {
        enableGTK3 = true;
        enableOfficalBranding = true;
      };

      mpv = {
        youtubeSupport = true;
      };
    };

    environment.etc."mdadm.conf".text = ''
      MAILADDR root
    '';

    environment.systemPackages = with pkgs; [
      #bcal
      #dcfldd
      #dogdns
      #freerdpUnstable
      #gomuks
      #maim
      #mkvtoolnix
      #mnamer
      #netsniff-ng
      #nixopsUnstable
      #onefetch
      #oterm
      #pipr
      #rustdesk
      #spek
      #visidata
      #wordgrinder
      #wtfutil
      #wuzz
      #zotero
      abook
      accountsservice
      adwaita-icon-theme
      alacritty
      apg
      aria2
      ascii
      asn
      aspell
      aspellDicts.de
      aspellDicts.en
      axel
      bandwhich
      bash-language-server
      bc
      beets
      binutils
      bmon
      bottom
      broot
      btdu
      caligula
      catgirl
      catppuccin-cursors.macchiatoDark
      cbonsai
      ccrypt
      chromaprint
      cifs-utils
      cmatrix
      colmena
      cryptsetup
      csvlens
      cuetools
      curlie
      cyme
      ddrescue
      delta
      dhcping
      di
      diskus
      dmidecode
      dos2unix
      dstask
      dua
      duf
      dust
      dysk
      e2fsprogs
      ethtool
      eva
      eww
      exfat
      fastfetch
      fd
      feh
      fend
      ffmpeg-full
      ffsend
      figlet
      file
      filen-cli
      firefox
      flac
      forgejo-cli
      fortune
      fzf
      gcc
      gdb
      gh
      ghostscript
      git
      git-trim
      gitui
      glab
      glow
      gnumake
      gnupg
      gopass
      gpg-tui
      gpgme
      gptfdisk
      graphviz
      grex
      grim
      gurk-rs
      handlr-regex
      hcloud
      hdparm
      hexedit
      hexyl
      hicolor-icon-theme
      hplipWithPlugin
      hpx
      htop
      hwatch
      hydra-check
      hyperfine
      imagemagick
      impala
      inetutils
      ipcalc
      iprange
      iptraf-ng
      ipv6calc
      jq
      jql
      kanshi
      kmon
      lazygit
      lemmeknow
      lftp
      libarchive
      lm_sensors
      lsd
      lsof
      ltex-ls-plus
      lua-language-server
      macchina
      mako
      man-pages
      man-pages-posix
      mapcidr
      marksman
      mdbook
      mdbook-admonish
      mdbook-mermaid
      mediainfo
      menyoki
      miniserve
      mmv
      mosh
      mp3gain
      mpc
      mpv
      msmtp
      navi
      ncdu
      ncmpcpp
      neomutt
      nethack
      nethogs
      netrw
      nix-output-monitor
      nix-update
      nixd
      nixfmt
      nixpkgs-fmt
      nixpkgs-review
      nload
      nmap
      notmuch
      ntfs3g
      ntfsprogs
      nvtopPackages.amd
      oculante
      onefetch
      oneshot
      openssl
      p7zip
      pamixer
      pandoc
      paperkey
      papirus-icon-theme
      pastel
      pbzip2
      pciutils
      peep
      pigz
      pixz
      podman
      podman-compose
      powertop
      procs
      profanity
      pv
      pxz
      pyright
      python314Packages.pynvim
      python3Minimal
      qemu
      qrencode
      radeontop
      rclone
      recode
      reptyr
      restic
      ripgrep
      rofi
      rq
      rsync
      rustcat
      rustic
      rustmission
      rwpspread
      safecopy
      sampler
      screen
      sd
      shellcheck
      shellharden
      signal-desktop
      silicon
      slurp
      smartmontools
      so
      sox
      speedtest-rs
      ssdeep
      starship
      steam-tui
      stow
      strace
      sunsetr
      swaybg
      swayidle
      swaylock-effects
      swtpm
      taplo
      taskwarrior-tui
      taskwarrior3
      tealdeer
      tectonic
      termdown
      terminaltexteffects
      termshark
      termusic
      testdisk
      texlab
      tig
      tinty
      toilet
      tokei
      tree
      tree-sitter
      treefmt
      tty-clock
      tuifeed
      ugrep
      units
      unrar
      unzip
      urlscan
      usbutils
      vale
      vanilla-dmz
      virt-manager
      virt-viewer
      viu
      vlock
      vorbis-tools
      vorbisgain
      w3m
      wavpack
      waybar
      wf-recorder
      wget
      which
      whois
      wiki-tui
      wipe
      wireguard-tools
      wiremix
      wl-clipboard
      wl-mirror
      writedisk
      wthrr
      wttrbar
      xan
      xcp
      xdg-utils
      xfsprogs
      xh
      xwayland-satellite
      yaml-language-server
      yt-dlp
      zathura
      zbar
      zellij
      zip
      zstd
    ];
  };
}
