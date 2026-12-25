{
  lib,
  runCommandLocal,
  writeText,
}:
{
  name,
  failures,
}:
let
  report = writeText "${name}-report" (lib.concatMapStrings (failure: "FAIL: ${failure}\n") failures);
in
runCommandLocal name
  {
    __structuredAttrs = true;
    strictDeps = true;
    meta.description = "Fails the build and prints every entry of a list of failure messages";
  }
  (
    if failures == [ ] then
      ''
        touch "$out"
      ''
    else
      ''
        cat ${report} >&2
        exit 1
      ''
  )
