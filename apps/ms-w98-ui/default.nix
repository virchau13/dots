{ stdenvNoCC, fetchFromGitHub }:
stdenvNoCC.mkDerivation {
    name = "ms-w98-ui";
    dontConfigure = true;
    src = fetchFromGitHub {
        owner = "MARTYR-X-LTD";
        repo = "ms-w98-ui";
        rev = "1333c17aa54f547025679ea05a37eee5a2a26429";
        hash = "sha256-yEbq8Hef4odL3pjGHxjDVE9lRCeiw7eekvUL5SbJ1Zw=";
    };
    installPhase = ''
        mkdir -p $out/share/fonts
        cp -R $src/OTF $out/share/fonts/opentype
        cp -R $src/TTF $out/share/fonts/truetype
    '';
}
