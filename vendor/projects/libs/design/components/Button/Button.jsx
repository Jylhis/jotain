export function Button({ variant = "ghost", kbdHint, loading = false, className, children, ...rest }) {
  const busy = loading ? { "aria-busy": "true", disabled: true } : null;
  if (variant === "search") {
    return (
      <button type="button" className={"ds-btn ds-btn--search" + (className ? " " + className : "")} {...rest} {...busy}>
        <span>{children}</span>
        {kbdHint ? <kbd className="ds-kbd">{kbdHint}</kbd> : null}
      </button>
    );
  }
  return (
    <button type="button" className={"ds-btn ds-btn--" + variant + (className ? " " + className : "")}
      {...rest} {...busy}>
      {children}
    </button>
  );
}
