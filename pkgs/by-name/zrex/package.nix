{
  lib,
  rustPlatform,
  fetchgit,
}:

rustPlatform.buildRustPackage rec {
  pname = "zrex";
  version = "0.6.1";

  src = fetchgit {
    url = "https://github.com/sirn/zrex";
    rev = "refs/tags/v${version}";
    hash = "sha256-0M1hLQd8K9UO2qKImaOGVUubU3Iw/2KHihZruywI530=";
  };

  cargoHash = "sha256-bOzCqYMLjXBSpUoHb+ElCe3tKIu60gpxLFmdsMEkSJU=";

  meta = with lib; {
    description = "Command-line client for a Rex server";
    homepage = "https://github.com/sirn/zrex";
    license = licenses.mit;
    mainProgram = "zrex";
    platforms = platforms.unix;
  };
}
