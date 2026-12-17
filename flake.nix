{
  description = "servant-event-stream";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
  };

  outputs =
    { self, nixpkgs, ... }:
    let
      servantEventStream = hpkgs: hpkgs.callCabal2nix "servant-event-stream" ./. { };
      supportedSystems = [ "x86_64-linux" ];
      forallSystems =
        f:
        nixpkgs.lib.genAttrs supportedSystems (
          system:
          f (rec {
            inherit system;
            pkgs = nixpkgsFor system;
            haskellPackages = hpkgsFor system pkgs;
          })
        );
      nixpkgsFor = system: import nixpkgs { inherit system; };
      hpkgsFor =
        system: pkgs:
        with pkgs.haskell.lib;
        pkgs.haskell.packages.ghc9142.override { overrides = self: super: { }; };
    in
    {
      # Built with the default GHC of nixpkgs, because cache.nixos.org has the
      # dependencies only for that one. The dev shell uses a newer GHC.
      packages = forallSystems (
        {
          system,
          pkgs,
          haskellPackages,
        }:
        {
          servant-event-stream = servantEventStream pkgs.haskellPackages;
          default = self.packages.${system}.servant-event-stream;
        }
      );
      devShells = forallSystems (
        {
          system,
          pkgs,
          haskellPackages,
        }:
        {
          servant-event-stream = haskellPackages.shellFor {
            packages = p: [ (servantEventStream p) ];
            buildInputs = with haskellPackages; [
              cabal-install
            ];
            withHoogle = true;
          };
          default = self.devShells.${system}.servant-event-stream;
        }
      );
    };
}
