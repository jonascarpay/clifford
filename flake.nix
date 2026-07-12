{
  description = "clifford";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/release-26.05";
  inputs.flake-utils.url = "github:numtide/flake-utils";

  outputs = inputs:
    let
      overlay = final: prev: {
        haskell = prev.haskell // {
          packageOverrides = hfinal: hprev:
            prev.haskell.packageOverrides hfinal hprev // {
              clifford = hfinal.callCabal2nix "clifford" ./. { };
            };
        };
        clifford = final.haskell.lib.compose.justStaticExecutables final.haskellPackages.clifford;
      };
      perSystem = system:
        let
          pkgs = import inputs.nixpkgs { inherit system; overlays = [ overlay ]; };
          hspkgs = pkgs.haskellPackages;
        in
        {
          devShells = rec {
            default = clifford-shell;
            clifford-shell = hspkgs.shellFor {
              withHoogle = true;
              packages = p: [ p.clifford ];
              buildInputs = [
                hspkgs.cabal-install
                hspkgs.haskell-language-server
                hspkgs.hlint
                hspkgs.ormolu
                pkgs.bashInteractive
              ];
            };
          };
          packages = rec {
            default = clifford;
            clifford = pkgs.clifford;
          };
        };
    in
    { inherit overlay; } // inputs.flake-utils.lib.eachDefaultSystem perSystem;
}
