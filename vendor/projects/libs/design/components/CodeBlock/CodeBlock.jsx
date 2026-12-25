export function CodeBlock({ filename, label, children, className, ...rest }) {
  // The block scrolls sideways, so it takes focus (the keyboard scrolls it) and a name.
  // Only a named block is a region: several landmarks all called "code" say nothing.
  const name = label ?? filename;
  return (
    <div
      className={
        "ds-codeblock" + (filename ? "" : " ds-codeblock--plain") + (className ? " " + className : "")
      }
      {...rest}
    >
      {filename ? <div className="ds-codeblock__filename">{filename}</div> : null}
      <pre role={name ? "region" : "group"} tabIndex={0} aria-label={name ?? "code"}>
        {children}
      </pre>
    </div>
  );
}
