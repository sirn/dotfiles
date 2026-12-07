{
  lib,
  rustPlatform,
  fetchgit,
}:

rustPlatform.buildRustPackage rec {
  pname = "zrex";
  version = "0.6.0";

  src = fetchgit {
    url = "https://github.com/sirn/zrex";
    rev = "refs/tags/v${version}";
    hash = "sha256-ols08ivO06OdJ5E64gqMenlWm/m3BJrz8dcRtID0hT0=";
  };

  cargoHash = "sha256-+4t/c1l9drHrby+vL6DgWYUq9h7hkVqURLvJC4rjrHs=";

  meta = with lib; {
    description = "Command-line client for a Rex server";
    homepage = "https://github.com/sirn/zrex";
    license = licenses.mit;
    mainProgram = "zrex";
    platforms = platforms.unix;
  };
}
