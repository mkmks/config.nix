{ fetchurl, stdenvNoCC }:

stdenvNoCC.mkDerivation rec {
  pname = "shunt";
  version = "0.66.2";
  src = fetchurl {
    url = "https://github.com/pleaseai/shunt/releases/download/v${version}/shunt-linux-x64";
    hash = "sha256-E/btx4rbxfAfMgRnGVOCSzHXNTWnivAb21z2oJLNB28=";
  };
  dontUnpack = true;
  installPhase = ''
    install -Dm755 "$src" "$out/bin/shunt"
  '';
  meta = {
    mainProgram = "shunt";
    platforms = [ "x86_64-linux" ];
  };
}
