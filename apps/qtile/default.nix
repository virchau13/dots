{ pkgs, config, configDir, ... }:
let
    utils = import ../../util.nix { inherit config pkgs configDir; };
in {
    xdg.configFile = {
        "xdg-desktop-portal/qtile-portals.conf".text = ''
            [preferred]
            default=wlr;gtk
        '';
    } // utils.symlinkDirContents "apps/qtile" "qtile";
}
