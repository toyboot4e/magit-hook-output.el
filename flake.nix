{
  description = "magit-hook-output.el";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { nixpkgs, ... }:
    let
      forAllSystems = nixpkgs.lib.genAttrs nixpkgs.lib.systems.flakeExposed;
    in
    {
      devShells = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          # For hk's checks; not on PATH, so as not to shadow your own Emacs
          emacs = pkgs.emacs-nox;
        in
        {
          default = pkgs.mkShell {
            packages = [
              pkgs.hk
              pkgs.pkl
            ];
            HK_EMACS = "${emacs}/bin/emacs";
            shellHook = ''
              hk install >/dev/null
            '';
          };
        }
      );
    };
}
