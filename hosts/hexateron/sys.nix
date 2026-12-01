{ inputs, config, lib, pkgs, ... }:

{
  imports =
    [
      ./hw.nix
      inputs.nixos-hardware.nixosModules.tuxedo-infinitybook-pro15-gen10-amd
      inputs.aerothemeplasma-nix.nixosModules.aerothemeplasma-nix
    ];

  boot = {
    loader = {
      systemd-boot = {
        enable = true;
      };
      efi.canTouchEfiVariables = true;
    };
    initrd = {
      availableKernelModules = [ "xhci_pci" "nvme" "usb_storage" "sd_mod" ];
      kernelModules = [ ];
    };
    kernelModules = [ "kvm-amd" ];
    extraModulePackages = [ ];
    kernelParams = [ "boot.shell_on_fail" ];
    # enable SysRq key
    kernel.sysctl."kernel.sysrq" = 1;
  };

  networking.hostName = "hexateron";
  networking.networkmanager = {
    enable = true;
    # dhcp = "dhcpcd";
    plugins = with pkgs; [
      networkmanager-openvpn
    ];
  };
  # networking.dhcpcd.enable = true;
  # https://github.com/NixOS/nixpkgs/issues/341092
  # networking.useDHCP = lib.mkForce true;
  # systemd.services.dhcpcd.enable = false; # This is the new line
  #environment.etc."dhcpcd.conf".source = let
  #    q = config.systemd.services.dhcpcd.serviceConfig.ExecStart;
  #    l = builtins.split " " q;
  #  in builtins.elemAt l (builtins.length l - 1);
  #environment.etc."dhcpcd.conf".text = ''
  #  # Inform the DHCP server of our hostname for DDNS.
  #  hostname

  #  # A list of options to request from the DHCP server.
  #  option domain_name_servers, domain_name, domain_search
  #  option classless_static_routes, ntp_servers, interface_mtu

  #  # A ServerID is required by RFC2131.
  #  # Commented out because of many non-compliant DHCP servers in the wild :(
  #  #require dhcp_server_identifier

  #  # A hook script is provided to lookup the hostname if not set by
  #  # the DHCP server, but it should not be run by default.
  #  nohook lookup-hostname

  #  # Ignore peth* devices; on Xen, they're renamed physical
  #  # Ethernet cards used for bridging.  Likewise for vif* and tap*
  #  # (Xen) and virbr* and vnet* (libvirt).
  #  denyinterfaces ve-* vb-* lo peth* vif* tap* tun* virbr* vnet* vboxnet* sit*

  #  # Use the list of allowed interfaces if specified


  #  # Immediately fork to background if specified, otherwise wait for IP address to be assigned
  #  waitip

  #  option host_name
  #'';

  # Select internationalisation properties.
  i18n.defaultLocale = "en_US.UTF-8";
  console = {
    font = "Lat2-Terminus16";
    useXkbConfig = true; # use xkb.options in tty.
  };

  security.polkit.extraConfig = ''
    polkit.addRule(function(action, subject) {
      if (action.id.indexOf("org.freedesktop.NetworkManager.") == 0 && subject.isInGroup("network")) {
        return polkit.Result.YES;
      }
    });
  '';


  hardware.tuxedo-rs = {
    enable = true;
    tailor-gui.enable = true;
  };

  services.desktopManager.plasma6.enable = true;
  services.displayManager = {
    enable = true;
    sddm.enable = true;
    defaultSession = "aerothemeplasma";
    sddm.wayland.enable = true;
  };
  # aero theme plasma stuff
  boot.plymouth.enable = true;
  programs.aeroshell = {
    enable = true;
    fonts.segoe.enable = true;
    polkit.enable = true;
    aerothemeplasma = {
        enable = true;
        sddm.enable = true;
        plymouth.enable = true;
    };
  };

  # Configure keymap in X11
  services.xserver.xkb.layout = "us";
  # services.xserver.xkb.options = "eurosign:e,caps:escape";

  # Enable CUPS to print documents.
  # services.printing.enable = true;

  services.pipewire = {
    enable = true;
    pulse.enable = true;
  };

  # Enable touchpad support (enabled default in most desktopManager).
  # services.libinput.enable = true;

  users.users.hexular = {
    isNormalUser = true;
    extraGroups = [ "wheel" "networkmanager" "docker" ];
    shell = pkgs.zsh;
  };

  environment.systemPackages = with pkgs; [
    vim
    wget
    git
    brightnessctl
    networkmanagerapplet
    spotify
    wireshark
    gdb
    gcc
    bcc
    bpftrace
    kdePackages.kdenlive
    lm_sensors
    krita
    # unityhub
    dotnet-sdk
    csharp-ls
    # make rnote work with drawing tablet support (TODO remove)
    (let
      overlay = self: super: {
        # gtk4 = super.gtk4.overrideAttrs(old: {
        #   patches = old.patches ++ [ ./gtk-drawing-tablet-patch.diff ];
        # });
      };
    in (pkgs.extend overlay).rnote)
    janet
    obsidian
    (writeTextFile { name = "requireq"; destination = "/rq/asdf"; text = "hi"; })
  ];

  # services.tailscale = {
  #   enable = true;
  # };

  programs.sway.enable = true;

  networking.firewall.enable = false;

  systemd.oomd.enable = true;

  services.tzupdate = {
    enable = true;
    timer.enable = true;
  };

  services.udev = {
    extraHwdb = ''
      mouse:usb:v0461p4d81:*
        MOUSE_DPI=800@131
    '';
    extraRules = ''
       SUBSYSTEM=="usb", ATTRS{idVendor}=="1038", ATTRS{idProduct}=="227e", MODE="0666", GROUP="users"
       SUBSYSTEM=="hidraw", ATTRS{idVendor}=="1038", MODE="0666", GROUP="users" 
    '';
  };

  programs.steam.enable = true;

  programs.xppen.enable = true;

  hardware.bluetooth.enable = true;

  programs.nix-ld.enable = true;

  programs.kdeconnect.enable = true;

  services.tailscale = {
    enable = true;
  };

  virtualisation.docker = {
      enable = true;
  };

  services.syncthing = {
    enable = true;
    openDefaultPorts = true;
    user = "hexular";
    dataDir = "/home/hexular/syncthing";
    configDir = "/home/hexular/syncthing";
    databaseDir = "/home/hexular/syncthing/db";
  };

  home-manager.extraSpecialArgs = let
      homeDir = config.users.users.hexular.home;
  in {
      inherit inputs homeDir;
      configDir = "${homeDir}/config";
  };
  home-manager.users.hexular = { pkgs, ... }: {
      imports = [
          ./home.nix
      ];
  };

  system.stateVersion = "24.05";

}

