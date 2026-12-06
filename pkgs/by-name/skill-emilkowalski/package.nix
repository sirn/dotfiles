{
  lib,
  stdenvNoCC,
  fetchFromGitHub,
}:
let
  sources = lib.importJSON ./sources.json;
in

stdenvNoCC.mkDerivation {
  pname = "skill-emilkowalski";
  inherit (sources) version;

  src = fetchFromGitHub {
    owner = "emilkowalski";
    repo = "skills";
    inherit (sources) rev;
    hash = sources.srcHash;
  };

  installPhase = ''
    runHook preInstall

    mkdir -p $out
    cp -r skills $out/

    runHook postInstall
  '';
  passthru.updateScript = ./update.sh;

  meta = {
    description = "Design and animation agent skills for designers and engineers";
    homepage = "https://github.com/emilkowalski/skills";
    license = lib.licenses.mit;
  };
}
