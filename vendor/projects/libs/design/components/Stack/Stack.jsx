export function Stack({ gap = "md", direction = "column", wrap = false, align, as: Tag = "div", className, style, children, ...rest }) {
  // One axis, one gap from the spacing scale. A row stack wraps when asked,
  // which is how a toolbar survives a phone.
  return (
    <Tag
      className={"ds-stack ds-stack--" + direction + (wrap ? " ds-stack--wrap" : "") + (className ? " " + className : "")}
      style={{ "--ds-stack-gap": `var(--space-${gap})`, alignItems: align, ...style }}
      {...rest}
    >
      {children}
    </Tag>
  );
}
