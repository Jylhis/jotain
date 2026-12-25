export function Reading({ as: Tag = "div", className, children, ...rest }) {
  const cls = "ds-reading" + (className ? " " + className : "");
  return (
    <Tag className={cls} {...rest}>
      {children}
    </Tag>
  );
}

export function ReadingMargin({ as: Tag = "div", className, children, ...rest }) {
  const cls = "ds-reading__margin" + (className ? " " + className : "");
  return (
    <Tag className={cls} {...rest}>
      {children}
    </Tag>
  );
}
