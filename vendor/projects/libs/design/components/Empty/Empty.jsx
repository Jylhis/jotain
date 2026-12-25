export function Empty({ children, action, className, ...rest }) {
  // One plain sentence. No illustration.
  return (
    <div className={"ds-empty" + (className ? " " + className : "")} {...rest}>
      <p className="ds-empty__note">
        {children}
      </p>
      {action ? <div className="ds-empty__action">{action}</div> : null}
    </div>
  );
}
