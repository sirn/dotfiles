{
  lib,
  rustPlatform,
  fetchgit,
}:

rustPlatform.buildRustPackage rec {
  pname = "zrex";
  version = "0.4.0";

  src = fetchgit {
    url = "https://github.com/sirn/zrex";
    rev = "refs/tags/v${version}";
    hash = "sha256-rwRCSUpCtUCAmkpIRl7ApGQngFJSpCjFCMj/4BuPbvk=";
  };

  cargoHash = "sha256-Scd7/4SPHa8543TUZ+TPRCa6gVbofr1bTgAbrhH3OYo=";

  meta = with lib; {
    description = "Command-line client for a Rex server";
    homepage = "https://github.com/sirn/zrex";
    license = licenses.mit;
    mainProgram = "zrex";
    platforms = platforms.unix;
  };
}
