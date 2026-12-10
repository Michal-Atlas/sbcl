{
  description = "SBCL built from this source tree";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});

      overlay = final: prev: {
        sbcl =
          (prev.sbcl.override {
            # Bootstrap with the binary-cached SBCL from nixpkgs rather than ECL.
            bootstrapLisp = "${prev.lib.getExe prev.sbcl} --disable-debugger --no-userinit --no-sysinit";
          }).overrideAttrs
            (old: {
              version = "${old.version}-${self.shortRev or self.dirtyShortRev or "dirty"}";
              src = self;
              # Keep nixpkgs' NIX_SBCL_DYNAMIC_SPACE_SIZE runtime patch; its
              # companion patch to the tests does not apply to this tree.
              patches = builtins.filter (p: !prev.lib.hasSuffix "-tests.patch" (toString p)) old.patches;
              # FLAT-VECTOR requires gencgc; nixpkgs enables mark-region on x86-64.
              markRegionGC = false;
              # The full test suite takes a long time; run it with
              # `nix build .#sbcl-checked`.
              doCheck = false;
            });
      };
    in
    {
      overlays.default = overlay;

      packages = forAllSystems (
        pkgs:
        let
          sbcl = (overlay pkgs pkgs).sbcl;
        in
        {
          inherit sbcl;
          sbcl-checked = sbcl.overrideAttrs { doCheck = true; };
          default = sbcl;
        }
      );

      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell { packages = [ self.packages.${pkgs.system}.sbcl ]; };
      });
    };
}
