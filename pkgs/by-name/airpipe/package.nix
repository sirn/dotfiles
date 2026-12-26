{
  lib,
  rustPlatform,
  fetchFromGitHub,
  pkg-config,
  pipewire,
}:

rustPlatform.buildRustPackage rec {
  pname = "airpipe";
  version = "0.4.2";

  src = fetchFromGitHub {
    owner = "kushuh";
    repo = "airpipe";
    tag = "v${version}";
    hash = "sha256-kR0dMmRY/QPzNFAJF5Map6M9geqGfbOhMqAYduTkplU=";
  };

  patches = [ ./stereo-pair.patch ];

  cargoHash = "sha256-YXUZnMESMF54qBZzBfMhFe2rhZGs+cDUrnUGABoVVKw=";

  nativeBuildInputs = [
    pkg-config
    rustPlatform.bindgenHook
  ];

  buildInputs = [ pipewire ];

  meta = {
    description = "Stream Linux system audio from PipeWire to AirPlay 2 speakers";
    homepage = "https://github.com/kushuh/airpipe";
    license = lib.licenses.mit;
    mainProgram = "airpipe";
    platforms = lib.platforms.linux;
  };
}
