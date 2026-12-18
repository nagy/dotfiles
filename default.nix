{
  pkgs ? import <nixpkgs> { },
  lib ? pkgs.lib,
}:

let
  # updated 2026-12-18.
  nurPkgs = builtins.getFlake "github:nagy/nur-packages/b9a84be2920e3a741282ea5b005ba2566502d96b";

  scriptFiles = lib.filter (f: lib.hasSuffix ".rs" f) (lib.filesystem.listFilesRecursive ./bin);

  scripts = lib.listToAttrs (
    map (f: {
      name = lib.removeSuffix ".rs" (lib.baseNameOf f);
      # agent is a pass-through wrapper (no clap subcommands), so shell
      # completions have nothing to attach to.
      value = nurPkgs.lib.mkRustScript {
        file = f;
        withCompletions = !lib.hasSuffix "agent.rs" f;
      };
    }) scriptFiles
  );

  # Aggregate of all script binaries. Reuses the individual derivations above,
  # so nothing is built twice.
  bin = pkgs.symlinkJoin {
    name = "bin";
    paths = lib.attrValues scripts;
  };
in
scripts // { inherit bin; }
