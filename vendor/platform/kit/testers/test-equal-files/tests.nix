{
  testers,
  writeText,
  linkFarm,
}:
let
  same = writeText "same" "one\n";
  other = writeText "other" "two\n";
  dir = text: linkFarm "dir" { "a.txt" = writeText "a" text; };
in
{
  passes = testers.testEqualFiles {
    assertion = "files";
    actual = same;
    expected = same;
  };

  passesDirectories = testers.testEqualFiles {
    assertion = "directories";
    actual = dir "x\n";
    expected = dir "x\n";
  };

  fails = testers.testBuildFailure' {
    drv = testers.testEqualFiles {
      assertion = "files-differ";
      actual = same;
      expected = other;
      postFailureMessage = "regenerate the file";
    };
    expectedBuilderLogEntries = [
      "FAIL: files-differ: contents differ"
      "-two"
      "+one"
      "regenerate the file"
    ];
  };

  failsDirectories = testers.testBuildFailure' {
    drv = testers.testEqualFiles {
      assertion = "directories-differ";
      actual = dir "x\n";
      expected = dir "y\n";
    };
    expectedBuilderLogEntries = [
      "FAIL: directories-differ: contents differ"
      "-y"
      "+x"
    ];
  };
}
