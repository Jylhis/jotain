{
  meta = {
    name = "design";
    description = "Jylhis design system — tokens-driven themes for terminals, editors, desktops";
    stack = "typescript";
    version = "7.0.0";
    license = "MIT";
    status = "stable";
    platforms = "all";
  };

  package = ./package.nix;

  tests = {
    charm.hermetic = "sandbox";
    fonts.hermetic = "sandbox";
    generated.hermetic = "sandbox";
    hyprland.hermetic = "sandbox";
    palette.hermetic = "sandbox";
    parsers.hermetic = "sandbox";
    validate.hermetic = "sandbox";
  };

  # The public repo is a projection of this tree (DOCTRINE Pillar 2): `just
  # publish design` appends the gated export onto its main. The showcase site ships via
  # Cloudflare (wiring TBD), so no deploy block is declared here yet.
  publish = {
    outward = true;
    repo = "Jylhis/design";
    mode = "append";
    release = "npm";
    exclude = [
      "scripts/lineage.py"
      "scripts/lineage"
      "design-lineage.7"
    ];
  };

  shell.lanes = [
    "go"
    "python"
  ];
}
