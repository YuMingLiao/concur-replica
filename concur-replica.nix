#bug: replica is broken

with (import <nixpkgs> { });
let
  h = haskellPackages.extend (
    final: prev: {
      concur-replica = let src = fetchgit {
        url = "https://github.com/pkamenarsky/concur-replica.git";
        sha256 = "sha256-G/z7f2DF8M6a1FwGMtjQw5fLpJygje0riOBrAjozJdw=";
      };
      in haskellPackages.callCabal2nix "concur-replica" src { };

    }
  );
in
mkShell {
  buildInputs = [
    (h.ghcWithPackages (p: [ p.concur-replica ]))
  ];
}
