const WIDTHS = ["margin", "wide", "full"];

function figureNumber(number) {
  if (number == null || number === "") return null;
  const text = typeof number === "number" ? "Fig. " + number + "." : number;
  return <b className="ds-figure__n">{text}</b>;
}

export function Figure({ label, number, caption, width, className, children, ...rest }) {
  const mod = WIDTHS.includes(width) ? " ds-figure--" + width : "";
  const cls = "ds-figure" + mod + (className ? " " + className : "");
  const n = figureNumber(number);
  return (
    <figure className={cls} {...rest}>
      <div className="ds-figure__media">{children}</div>
      {label || n || caption ? (
        <figcaption className="ds-figure__caption">
          {n}
          {label ? <b>{label}</b> : null}
          {caption}
        </figcaption>
      ) : null}
    </figure>
  );
}

export function Sidenote(props) {
  const { as: Tag = "span", number, role = "note", className, children, ...rest } = props;
  const has = number != null && number !== "";
  const cls = "ds-sidenote" + (className ? " " + className : "");
  return (
    <Tag className={cls} role={role} data-n={has ? String(number) : undefined} {...rest}>
      {has ? <span className="ds-sidenote__n">{number}</span> : null}
      {children}
    </Tag>
  );
}

export function SidenoteRef({ number, href, className, children, ...rest }) {
  const n = children ?? number;
  return (
    <sup className={"ds-sidenote__ref" + (className ? " " + className : "")} {...rest}>
      {href ? <a href={href}>{n}</a> : n}
    </sup>
  );
}
