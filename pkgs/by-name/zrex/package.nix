{
  lib,
  rustPlatform,
  fetchgit,
}:

rustPlatform.buildRustPackage rec {
  pname = "zrex";
  version = "0.7.0";

  src = fetchgit {
    url = "https://github.com/sirn/zrex";
    rev = "refs/tags/v${version}";
    hash = "sha256-D+lCkHeLfFj+FO8ygGC2BqzMPXhZgzM64ajiyPpWN9s=";
  };

  cargoHash = "sha256-mvJPtshQVHsEusqrY+D85lZcaUjFqJw8fE1HmQbHFEg=";

  meta = with lib; {
    description = "Command-line client for a Rex server";
    homepage = "https://github.com/sirn/zrex";
    license = licenses.mit;
    mainProgram = "zrex";
    platforms = platforms.unix;
  };
}
