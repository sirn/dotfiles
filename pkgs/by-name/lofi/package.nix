{
  lib,
  rustPlatform,
  fetchgit,
}:

rustPlatform.buildRustPackage rec {
  pname = "lofi";
  version = "0.4.0";

  src = fetchgit {
    url = "https://github.com/cakework/lofi";
    rev = "refs/tags/v${version}";
    hash = "sha256-rgUZnPfCbpHcG146z3CPGge7ZWwBZA9mXRRbWIzUPsU=";
  };

  cargoHash = "sha256-2J0+nxRCM9/ntcJ/siBudOYpzdRsarKGHs9mbMddkB8=";

  cargoBuildFlags = [
    "-p"
    "lofi"
  ];

  doCheck = false;

  meta = with lib; {
    description = "Minimal coding-agent harness written in Rust";
    homepage = "https://github.com/cakework/lofi";
    license = licenses.asl20;
    mainProgram = "lofi";
    platforms = platforms.linux ++ platforms.darwin;
  };
}
