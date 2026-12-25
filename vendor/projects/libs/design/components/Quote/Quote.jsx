export function Quote({ cite, children, ...rest }) {
  return (
    <blockquote className="ds-quote" {...rest}>
      {children}
      {cite ? <footer className="ds-quote__cite">{cite}</footer> : null}
    </blockquote>
  );
}
