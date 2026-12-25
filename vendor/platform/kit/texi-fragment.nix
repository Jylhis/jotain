# platform/kit/texi-fragment.nix: post-processing for a pandoc-generated Texinfo fragment.
#
# Pandoc's texinfo writer emits a standalone document (@node/@top/@menu plus @refs
# between those nodes). The callers build their own nodes, so they drop the generated
# ones and flatten the @refs; makeinfo re-derives nodes from the surviving sections.
#
# Shared by the Emacs and Marchyo Info manuals. Both projects are exported alone:
# platform/kit is in every project's source closure (platform/kernel/project-base.nix)
# and Marchyo vendors this file in its publish.vendor.
{
  # awk program: drop the @menu block and every @node / @top line.
  stripScaffolding = ''
    /^@menu$/     { in_menu = 1; next }
    /^@end menu$/ { in_menu = 0; next }
    in_menu       { next }
    /^@node /     { next }
    /^@top /      { next }
    { print }
  '';

  # sed -E script: flatten @ref{name,,text} and @ref{name} to plain text.
  flattenRefs = ''s/@ref\{[^,}]*,,([^}]*)\}/\1/g; s/@ref\{([^}]*)\}/\1/g'';
}
