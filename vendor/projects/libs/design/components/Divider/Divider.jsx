export function Divider({ label, children, headingLevel, className, ...rest }) {
  const Tag = headingLevel ? `h${headingLevel}` : "div";
  return (
    <Tag
      className={"ds-divider-label" + (className ? " " + className : "")}
      role={headingLevel ? undefined : "separator"}
      aria-label={!headingLevel && typeof label === "string" ? label : undefined}
      {...rest}
    >
      {label || children}
    </Tag>
  );
}
