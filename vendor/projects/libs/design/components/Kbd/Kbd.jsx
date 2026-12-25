export function Kbd({ keys, accent = false, children, className, ...rest }) {
  const cls = "ds-kbd" + (accent ? " ds-kbd--accent" : "");
  const extra = className ? " " + className : "";
  if (Array.isArray(keys) && keys.length) {
    return (
      <span className={"ds-kbd-chord" + extra} {...rest}>
        {keys.map((k, index) => (
          <kbd key={index} className={cls}>
            {k}
          </kbd>
        ))}
      </span>
    );
  }
  return (
    <kbd className={cls + extra} {...rest}>
      {children}
    </kbd>
  );
}
