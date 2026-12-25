export function SectionHead({ number, as = "h2", className, children, ...rest }) {
  const H = /^h[1-6]$/.test(as) ? as : "h2";
  const cls = "ds-section-head" + (className ? " " + className : "");
  const has = number != null && number !== "";
  return (
    <H className={cls} {...rest}>
      {has ? <span className="ds-section-head__n">{number}</span> : null}
      <span className="ds-section-head__title">{children}</span>
    </H>
  );
}
