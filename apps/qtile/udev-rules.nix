{ stdenv }:
stdenv.mkDerivation {
    name = "qtile-udev-rules";

    dontUnpack = true;
    dontFetch = true;
    dontBuild = true;
    dontConfigure = true;

    installPhase = ''
        mkdir -p $out/lib/udev/rules.d
        cp ${./99-qtile.rules} $out/lib/udev/rules.d
    '';
}
