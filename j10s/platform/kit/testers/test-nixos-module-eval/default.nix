{
  lib,
  path,
  stdenv,
  testAssertions,
}:
{
  name,
  modules,
  specialArgs ? { },
  assertions ? _: [ ],
  expectFailure ? null,
  expectAssertion ? null,
  class ? "nixos",
}:
let
  homeManagerStub = {
    options = {
      assertions = lib.mkOption {
        type = lib.types.listOf lib.types.unspecified;
        default = [ ];
      };
      home.sessionVariables = lib.mkOption {
        type = lib.types.attrsOf lib.types.str;
        default = { };
      };
      home.packages = lib.mkOption {
        type = lib.types.listOf lib.types.package;
        default = [ ];
      };
      xdg.configHome = lib.mkOption {
        type = lib.types.str;
        default = "/home/tester/.config";
      };
      xdg.configFile = lib.mkOption {
        type = lib.types.attrsOf lib.types.anything;
        default = { };
      };
      systemd.user.services = lib.mkOption {
        type = lib.types.attrsOf lib.types.anything;
        default = { };
      };
      systemd.user.sockets = lib.mkOption {
        type = lib.types.attrsOf lib.types.anything;
        default = { };
      };
      programs = lib.mkOption {
        type = lib.types.attrsOf lib.types.anything;
        default = { };
      };
      fonts = lib.mkOption {
        type = lib.types.attrsOf lib.types.anything;
        default = { };
      };
    };
  };

  evaluated =
    {
      nixos = import (path + "/nixos/lib/eval-config.nix") {
        inherit (stdenv.hostPlatform) system;
        inherit modules specialArgs;
      };
      homeManager = lib.evalModules {
        inherit specialArgs;
        modules = [ homeManagerStub ] ++ modules;
      };
    }
    .${class} or (throw "testNixOSModuleEval: unknown class ${class}");

  messages =
    config: map (a: a.message) (lib.filter (a: !a.assertion) config.assertions) ++ assertions config;

  forced = builtins.tryEval (
    let
      result = messages evaluated.config;
    in
    builtins.deepSeq result result
  );

  matches =
    regex: message:
    lib.any (line: builtins.match ".*(${regex}).*" line != null) (lib.splitString "\n" message);

  failures =
    if expectAssertion != null then
      if !forced.success then
        [ "${name}: evaluation failed, run nix eval on the modules to see the error" ]
      else if lib.any (lib.hasInfix expectAssertion) forced.value then
        [ ]
      else
        [
          "${name}: expected a failure message containing '${expectAssertion}', got ${
            if forced.value == [ ] then "none" else lib.concatStringsSep "; " forced.value
          }"
        ]
    else if expectFailure == null then
      if forced.success then
        forced.value
      else
        [ "${name}: evaluation failed, run nix eval on the modules to see the error" ]
    else if !forced.success || lib.any (matches expectFailure) forced.value then
      [ ]
    else
      [
        "${name}: expected an evaluation error or a failure matching '${expectFailure}', got ${
          if forced.value == [ ] then "none" else lib.concatStringsSep "; " forced.value
        }"
      ];
in
testAssertions { inherit name failures; }
