{
  lib,
  rustPlatform,
  fetchgit,
}:

rustPlatform.buildRustPackage rec {
  pname = "zrex";
  version = "0.8.0";

  src = fetchgit {
    url = "https://github.com/sirn/zrex";
    rev = "refs/tags/v${version}";
    hash = "sha256-wERLHKfTF3mIUneVyyzAXV9vcqFttlBPG2IE0oWcZo8=";
  };

  cargoHash = "sha256-p/ckWBArmOpseHD5+JFwuwRjX/+KpdYSSBbxCdO8CmE=";

  meta = with lib; {
    description = "Command-line client for a Rex server";
    homepage = "https://github.com/sirn/zrex";
    license = licenses.mit;
    mainProgram = "zrex";
    platforms = platforms.unix;
  };
}
