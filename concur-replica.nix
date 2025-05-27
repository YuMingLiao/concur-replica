{ pkgs, mkDerivation, aeson, base, bytestring, containers
, free, lib, mtl, random, stm, text, transformers, wai
, wai-websockets, warp, websockets
}:
with pkgs;
with pkgs.haskellPackages;
let
  replica-src = fetchFromGitHub {
    owner = "pkamenarsky";
    repo = "replica";
    rev = "46d2fd3b2c236d573f1d6002eb58cc95b2ba03b9";
    sha256 = "sha256-YZ2J4A4ySmcunJYSjMdVSBdXryKg81C6qDkrpN5a96w=";
  };

  replica = callCabal2nix "replica" replica-src {};
  concur-src = fetchFromGitHub {
      owner = "pkamenarsky";
      repo = "concur";
      rev = "dc5347b35c79654d58fa95716f425ee7248504fb";
      sha256 = "sha256-aw+xZvlyrIozcOBvH7X5RI6E1ICctAjBntUaKxkS3VA=";
    };
  concur-core = callCabal2nix "concur-core" (concur-src + "/concur-core") {};
in
#  {
#    inherit replica-src replica concur-src concur-core;
#    drv = 
mkDerivation {
  pname = "concur-replica";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson base bytestring concur-core containers free replica stm text
    transformers wai wai-websockets warp websockets
  ];
  executableHaskellDepends = [
    aeson base bytestring concur-core containers free mtl random
    replica stm text transformers wai wai-websockets warp websockets
  ];
  homepage = "https://github.com/pkamenarsky/concur-replica#readme";
  description = "Replica backend for Concur";
  license = lib.licenses.bsd3;
}
