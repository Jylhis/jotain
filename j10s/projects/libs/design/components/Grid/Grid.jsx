export function Grid({ min = "15rem", gap = "md", as: Tag = "div", className, style, children, ...rest }) {
  // The system's responsive grid: as many columns as fit at `min` each, one
  // column on a phone, never a horizontal scroll (design(7) Accessibility).
  return (
    <Tag
      className={"ds-grid" + (className ? " " + className : "")}
      style={{ "--ds-grid-min": min, "--ds-grid-gap": `var(--space-${gap})`, ...style }}
      {...rest}
    >
      {children}
    </Tag>
  );
}
