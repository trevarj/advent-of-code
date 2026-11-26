{
  description = "Advent of Code 2026 Python development shell";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";

  outputs = { nixpkgs, ... }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
    in {
      devShells.${system}.default = pkgs.mkShell {
        packages = [
          (pkgs.python3.withPackages (ps: [
            ps.black
            ps.python-lsp-server
            ps.python-lsp-black
            ps.shapely
            ps.scipy
          ]))
        ];
      };
    };
}
