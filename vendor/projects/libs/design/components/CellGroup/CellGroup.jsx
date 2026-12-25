export function CellGroup({ label, children, headingLevel = 3, className, ...rest }) {
  const Heading = `h${headingLevel}`;
  return (
    <section className={"ds-cellgroup" + (className ? " " + className : "")} {...rest}>
      {label ? <Heading className="ds-cellgroup__label">{label}</Heading> : null}
      <div className="ds-cellgroup__list">{children}</div>
    </section>
  );
}
