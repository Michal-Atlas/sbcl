{
  description = "SBCL built from this source tree";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});

      # nixpkgs' SBCL with its source replaced by this tree. The stock SBCL
      # from nixpkgs is the bootstrap compiler, which is much faster than
      # the default (ECL).
      sbclFor =
        pkgs:
        (pkgs.sbcl.override {
          bootstrapLisp = "${pkgs.lib.getExe pkgs.sbcl} --disable-debugger --no-userinit --no-sysinit";
        }).overrideAttrs
          (old: {
            version = "2.6.12.${self.shortRev or self.dirtyShortRev or "dirty"}";
            src = self;
            # nixpkgs patches the runtime to read NIX_SBCL_DYNAMIC_SPACE_SIZE,
            # and the tests to match. The test patch is written for a release
            # and doesn't apply to this tree; the runtime patch does.
            patches = builtins.filter (p: !(pkgs.lib.hasSuffix "-tests.patch" (toString p))) (
              old.patches or [ ]
            );
          });
    in
    {
      packages = forAllSystems (pkgs: rec {
        sbcl = sbclFor pkgs;
        default = sbcl;
      });

      apps = forAllSystems (pkgs: rec {
        sbcl = {
          type = "app";
          program = pkgs.lib.getExe self.packages.${pkgs.stdenv.hostPlatform.system}.sbcl;
        };
        default = sbcl;
      });

      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          packages = [ self.packages.${pkgs.stdenv.hostPlatform.system}.sbcl ];
        };
      });
    };
}
