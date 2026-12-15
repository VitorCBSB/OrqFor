{
  description = "Orquestrador forense (Physical Analyzer / IPED)";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs { inherit system; };
        hlib = pkgs.haskell.lib;
        # Mesma série do GHC usada no Windows (9.10); o GHC2024 exige 9.10 ou mais novo
        hPkgs = pkgs.haskell.packages.ghc910.override {
          overrides = hself: hsuper: {
            # Os nomes precisam ser os do build-depends dos .cabal ("shared")
            shared = hself.callCabal2nix "shared" ./shared { };
            orchestrator = hself.callCabal2nix "orchestrator" ./orchestrator { };
            worker = hself.callCabal2nix "worker" ./worker { };
          };
        };
        # Só os executáveis, sem as bibliotecas e a documentação: o que vai para
        # a máquina não depende do GHC
        executavel = pacote: hlib.justStaticExecutables pacote;
      in
      {
        packages = {
          shared = hPkgs.shared;
          orchestrator = executavel hPkgs.orchestrator;
          worker = executavel hPkgs.worker;
          default = pkgs.symlinkJoin {
            name = "orquestrador-forense";
            paths = [ self.packages.${system}.orchestrator self.packages.${system}.worker ];
          };
        };

        devShells.default = hPkgs.shellFor {
          packages = p: [ p.shared p.orchestrator p.worker ];
          buildInputs = [
            pkgs.cabal-install
            hPkgs.haskell-language-server
            pkgs.sqlite
            pkgs.pkg-config
          ];
        };
      });
}
