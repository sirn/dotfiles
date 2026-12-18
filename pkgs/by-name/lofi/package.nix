{
  lib,
  rustPlatform,
  fetchgit,
}:

rustPlatform.buildRustPackage rec {
  pname = "lofi";
  version = "0.5.0";

  src = fetchgit {
    url = "https://github.com/cakework/lofi";
    rev = "refs/tags/v${version}";
    hash = "sha256-V/5z1jAakh6nDH6MxCfTCOS+0HUJpMRzArydY3mo+dw=";
  };

  cargoHash = "sha256-FJo/0NV8da6Oa45tkGKyWBl6+Zkv49TIBHB5tsX/j44=";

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
