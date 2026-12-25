export function SkipLink({ href = "#main", children = "Skip to content", className, ...rest }) {
  return (
    <a className={"ds-btn ds-btn--ghost ds-skip" + (className ? " " + className : "")}
      href={href} {...rest}>
      {children}
    </a>
  );
}

export function SrOnly({ as: Tag = "span", className, children, ...rest }) {
  return (
    <Tag className={"ds-sr-only" + (className ? " " + className : "")} {...rest}>
      {children}
    </Tag>
  );
}
