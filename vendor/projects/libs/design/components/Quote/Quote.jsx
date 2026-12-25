export function Quote({ cite, children, className, ...rest }) {
  return (
    <blockquote className={"ds-quote" + (className ? " " + className : "")} {...rest}>
      {children}
      {cite ? <footer className="ds-quote__cite">{cite}</footer> : null}
    </blockquote>
  );
}
