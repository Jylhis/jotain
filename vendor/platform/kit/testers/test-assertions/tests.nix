{
  testers,
  testAssertions ? testers.testAssertions,
}:
{
  passes = testAssertions {
    name = "test-assertions-passes";
    failures = [ ];
  };

  fails = testers.testBuildFailure' {
    drv = testAssertions {
      name = "test-assertions-fails";
      failures = [
        "first problem"
        "second problem"
      ];
    };
    expectedBuilderLogEntries = [
      "FAIL: first problem"
      "FAIL: second problem"
    ];
  };
}
