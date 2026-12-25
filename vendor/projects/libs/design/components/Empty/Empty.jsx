export function Empty({ children, action }) {
  // One plain sentence. No illustration.
  return (
    <div className="ds-empty">
      <p className="ds-empty__note">
        {children}
      </p>
      {action ? <div className="ds-empty__action">{action}</div> : null}
    </div>
  );
}
