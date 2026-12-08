{ pkgs, checks }:
builtins.mapAttrs (name: app: {
  type = "app";
  meta.description = "Run the ${name} check";
  program = pkgs.lib.getExe app;
}) checks.apps
