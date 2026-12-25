export function Halftone({ as: Tag = "aside", children, className, ...rest }) {
  const cls = "ds-halftone" + (className ? " " + className : "");
  return (
    <Tag className={cls} {...rest}>
      <div className="ds-halftone__panel">{children}</div>
    </Tag>
  );
}
