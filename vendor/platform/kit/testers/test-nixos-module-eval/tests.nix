{
  testers,
  testNixOSModuleEval ? testers.testNixOSModuleEval,
}:
let
  base = {
    boot.loader.grub.enable = false;
    fileSystems."/" = {
      device = "/dev/vda";
      fsType = "ext4";
    };
    system.stateVersion = "26.05";
  };
  failing = {
    assertions = [
      {
        assertion = false;
        message = "the option foo conflicts\nwith bar";
      }
    ];
  };
in
{
  passes = testNixOSModuleEval {
    name = "test-nixos-module-eval-passes";
    modules = [
      base
      { networking.hostName = "tester"; }
    ];
    assertions = config: if config.networking.hostName == "tester" then [ ] else [ "hostname lost" ];
  };

  expected-failure = testNixOSModuleEval {
    name = "test-nixos-module-eval-expected-failure";
    modules = [
      base
      failing
    ];
    expectFailure = "foo conflicts";
  };

  fails = testers.testBuildFailure' {
    drv = testNixOSModuleEval {
      name = "test-nixos-module-eval-fails";
      modules = [
        base
        failing
      ];
    };
    expectedBuilderLogEntries = [ "FAIL: the option foo conflicts" ];
  };

  unexpected-success = testers.testBuildFailure' {
    drv = testNixOSModuleEval {
      name = "test-nixos-module-eval-unexpected-success";
      modules = [ base ];
      expectFailure = "foo conflicts";
    };
    expectedBuilderLogEntries = [
      "expected an evaluation error or a failure matching 'foo conflicts'"
    ];
  };

  expected-assertion = testNixOSModuleEval {
    name = "test-nixos-module-eval-expected-assertion";
    modules = [
      base
      failing
    ];
    expectAssertion = "foo conflicts\nwith";
  };

  expected-assertion-missing = testers.testBuildFailure' {
    drv = testNixOSModuleEval {
      name = "test-nixos-module-eval-expected-assertion-missing";
      modules = [ base ];
      expectAssertion = "conflicts with";
    };
    expectedBuilderLogEntries = [ "expected a failure message containing 'conflicts with'" ];
  };

  expected-assertion-eval-error = testers.testBuildFailure' {
    drv = testNixOSModuleEval {
      name = "test-nixos-module-eval-expected-assertion-eval-error";
      modules = [
        base
        { networking.hostName = throw "boom"; }
      ];
      expectAssertion = "conflicts with";
    };
    expectedBuilderLogEntries = [ "evaluation failed" ];
  };

  home-manager = testNixOSModuleEval {
    name = "test-nixos-module-eval-home-manager";
    class = "homeManager";
    modules = [ { home.sessionVariables.FOO = "bar"; } ];
    assertions = config: if config.home.sessionVariables.FOO == "bar" then [ ] else [ "FOO lost" ];
  };
}
