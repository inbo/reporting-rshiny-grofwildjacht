{
  inputs = {
    nixpkgs.url = "https://channels.nixos.org/nixos-26.05/nixexprs.tar.xz";
    rUtils.url = "git+https://scm.openanalytics.eu/git/oa-r-utils-nix.git";
  };

  outputs =
    inputs:
    let
      extrasNotInDescription = pkgs: [
        pkgs.rPackages.devtools
        pkgs.rPackages.languageserver
        pkgs.awscli2
      ];
    in
    {
      devShells = builtins.mapAttrs (
        system: pkgs':
        let
          pkgs = pkgs'.extend (import ./overlay.nix { rUtils = inputs.rUtils; });

        in
        {
          default = inputs.rUtils.lib.mkRShell {
            inherit pkgs;
            shell_name = "default";

            # Using your DESCRIPTION file packages will automatically be installed e.g.:
            descriptionPath = reporting-grofwild/DESCRIPTION;

            # If you want to exclude the Suggests packages:
            # excludeSuggests = true;

            packages = (extrasNotInDescription pkgs) ++ [
              inputs.self.packages.${system}.default
            ];

            vscode = true;

            # Here you can add commands that will run everytime you enter the
            # development shell
            shellHook = "";
          };
          test = inputs.rUtils.lib.mkRShell {
            inherit pkgs;
            shell_name = "test";
            packages = (extrasNotInDescription pkgs) ++ [
              inputs.self.packages.${system}.default
            ];
            shellHook = "";
          };
        }
      ) inputs.nixpkgs.legacyPackages;
      packages = builtins.mapAttrs (
        system: pkgs':
        let
          pkgs = pkgs'.extend (import ./overlay.nix { rUtils = inputs.rUtils; });
        in
        {
          reportingGrofwild = inputs.rUtils.lib.buildRPackage {
            inherit pkgs;
            src = inputs.self + "/reporting-grofwild";
          };
          default = inputs.self.packages.${system}.reportingGrofwild;
        }
      ) inputs.nixpkgs.legacyPackages;
    };
}
