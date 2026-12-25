{
  lib,
  runCommandLocal,
  diffutils,
}:
{
  assertion,
  actual,
  expected,
  postFailureMessage ? "",
}:
runCommandLocal "equal-files-${assertion}"
  {
    __structuredAttrs = true;
    strictDeps = true;
    nativeBuildInputs = [ diffutils ];
    inherit actual expected postFailureMessage;
    meta.description = "Fails the build with a diff when two files or directories differ";
  }
  ''
    if ! diff -ru -- "$expected" "$actual" > diff.txt; then
      {
        echo "FAIL: ${lib.escapeShellArg assertion}: contents differ (--- expected, +++ actual)"
        cat diff.txt
        [ -z "$postFailureMessage" ] || printf '%s\n' "$postFailureMessage"
      } >&2
      exit 1
    fi
    touch "$out"
  ''
