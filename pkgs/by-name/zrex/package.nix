{
  lib,
  rustPlatform,
  fetchgit,
}:

rustPlatform.buildRustPackage rec {
  pname = "zrex";
  version = "0.5.0";

  src = fetchgit {
    url = "https://github.com/sirn/zrex";
    rev = "refs/tags/v${version}";
    hash = "sha256-4Vevb9QBuz3OB9lc25D44T93zoIBC7B+Hf68tiAUVko=";
  };

  cargoHash = "sha256-gVpD8JLi3me4KDq/oLl7CvEc+QJ4aEjTKPmEIercQwo=";

  meta = with lib; {
    description = "Command-line client for a Rex server";
    homepage = "https://github.com/sirn/zrex";
    license = licenses.mit;
    mainProgram = "zrex";
    platforms = platforms.unix;
  };
}
