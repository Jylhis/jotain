export function CodeBlock({ filename, label, children }) {
  // The block scrolls sideways, so it takes focus (the keyboard scrolls it) and a name.
  return (
    <div className={"ds-codeblock" + (filename ? "" : " ds-codeblock--plain")}>
      {filename ? <div className="ds-codeblock__filename">{filename}</div> : null}
      <pre role="region" tabIndex={0} aria-label={label ?? filename ?? "code"}>
        {children}
      </pre>
    </div>
  );
}
