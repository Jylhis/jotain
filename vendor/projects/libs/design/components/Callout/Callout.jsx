export function Callout({ label, items, children, headingLevel = 3, className, ...rest }) {
  const Heading = `h${headingLevel}`;
  return (
    <div className={"ds-callout" + (className ? " " + className : "")} {...rest}>
      {label ? <Heading className="ds-callout__label">{label}</Heading> : null}
      {items?.length ? (
        <ul>
          {items.map((item, index) => (
            <li key={index}>{item}</li>
          ))}
        </ul>
      ) : (
        children
      )}
    </div>
  );
}
