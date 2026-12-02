# Hydra jobs for the forge, per flake.
#
# Every flake that imports the forge modules exposes its own jobsets here, so
# jobsets are per target: `templates/cross/riscv64-unknown-linux-gnu` lists the
# packages cross-compiled for riscv64, and this repository's own flake lists
# the native ones. Each target is a flake, so `nix build .#pkgs.<name>` and
# `hydra-eval-jobs` see the same derivations.
#
#   hydraJobs.<system>.forge.<package>     packages this flake publishes
#   hydraJobs.<system>.nixpkgs.<package>   Nixpkgs packages of the team
#
# `forge` is the flake's `.#pkgs` minus the `identity` recipes (plain Nixpkgs
# re-exports, already built as part of Nixpkgs) minus the packages whose
# evaluation fails for the target.
#
# `nixpkgs` is the jobset that `scripts/cross-report.hs --format jobset
# --source nixpkgs` generates; it is checked in as `forge/modules/hydra/nixpkgs.nix`
# and refreshed from time to time, and it builds for whatever
# `forge.crossSystem` this flake sets.
{ lib, config, forge-inputs, ... }:
let
  # Checking the builder forces the derivation, which some recipes fail at for
  # a given target (eg. a dependency without riscv64 support); those cannot be
  # a job, so `tryEval` drops them instead of breaking the whole jobset.
  isJob =
    pkg:
    let
      result = builtins.tryEval ((pkg.forge.builder or "") != "identity");
    in
    result.success && result.value;

  forgeJobs =
    system:
    let
      published = config.allSystems.${system}.packages.pkgs;
    in
    lib.filterAttrs (
      name: pkg: !(lib.elem name [ "all" "name" "type" "system" ]) && isJob pkg
    ) published
    // {
      recurseForDerivations = true;
    };

  nixpkgsJobs =
    system:
    (import ./hydra/nixpkgs.nix {
      # The forge's pinned Nixpkgs: consumers of the modules (`templates/…`)
      # need no `nixpkgs` input of their own.
      nixpkgs = forge-inputs.nixpkgs.outPath;
      inherit system;
      crossSystem = config.allSystems.${system}.forge.crossSystem;
    })
    // {
      recurseForDerivations = true;
    };
in
{
  flake.hydraJobs = lib.genAttrs config.systems (
    system:
    {
      forge = forgeJobs system;
      nixpkgs = nixpkgsJobs system;
      recurseForDerivations = true;
    }
  ) // {
    recurseForDerivations = true;
  };
}
