{
  lib,
  rustPlatform,
  fetchgit,
}:

rustPlatform.buildRustPackage rec {
  pname = "lofi";
  version = "0.6.0";

  src = fetchgit {
    url = "https://github.com/cakework/lofi";
    rev = "refs/tags/v${version}";
    hash = "sha256-fuD1xEXkgey5E4zM4gPVUkeMUlmmS8iP60AGd6M5R3Y=";
  };

  cargoHash = "sha256-uD8Ojk4NOvCiDZS6gL55FbOzn19X7SVoIdbzwK2bxXg=";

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
