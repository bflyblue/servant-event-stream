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
        # GHC 9.14.2 and cabal-install 3.18 share semaphore protocol v2.
        pkgs.haskell.packages.ghc9142.override {
          overrides = self: super: {
            # HLS uses Cabal 3.16 internally, which still needs semaphore protocol v1.
            cabal-install_3_16_1_0 = super.cabal-install_3_16_1_0.override {
              # The standalone v1 package's base bound predates GHC 9.14.
              semaphore-compat = pkgs.haskell.lib.doJailbreak self.semaphore-compat_1_0_0;
            };
            # Backport the GHC 9.14.2 compatibility fix from ghc-exactprint 1.14.4.
            ghc-exactprint = pkgs.haskell.lib.appendPatch super.ghc-exactprint (pkgs.fetchpatch {
              url = "https://github.com/alanz/ghc-exactprint/commit/5756101b0cd3d6a4ed3fbb661f9f41fe8b257005.patch";
              includes = [ "src/Language/Haskell/GHC/ExactPrint/ExactPrint.hs" ];
              hash = "sha256-CCpyo2b3oNeQfc2Xc4Fx9YzGBRmFBeDulDXCApQDkRg=";
            });
            # GHC 9.14.2 API and shared unit-index support from HLS PR #5045.
            ghcide = pkgs.haskell.lib.appendPatches super.ghcide [
              (pkgs.fetchpatch {
                url = "https://github.com/haskell/haskell-language-server/commit/361817ca8a5b8eff8b8d0b8fed8b479e4a423d19.patch";
                relative = "ghcide";
                excludes = [ "ghcide.cabal" ];
                hash = "sha256-nb470fWpxtpEqs7I0yjc4UW5kmYczttmjDpYtYGtkhM=";
              })
              (pkgs.fetchpatch {
                url = "https://github.com/haskell/haskell-language-server/commit/5614187b39408f1da207010eb4dd12ed23dc936e.patch";
                relative = "ghcide";
                hash = "sha256-13It+N5qo72QhQrMrlqoXzDeVrSDMGQJM62GiGck9OM=";
              })
            ];
          };
        };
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
              haskell-language-server
            ];
            withHoogle = true;
          };
          default = self.devShells.${system}.servant-event-stream;
        }
      );
    };
}
