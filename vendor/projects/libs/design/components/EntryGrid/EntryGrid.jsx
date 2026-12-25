import { Icon } from "../Icon/Icon.jsx";

export function EntryGrid({ items = [], columns = 4, className, style, ...rest }) {
  return (
    <ul
      className={"ds-entrygrid" + (className ? " " + className : "")}
      style={{ "--ds-entry-cols": columns, ...style }}
      {...rest}
    >
      {items.map((it, i) => (
        <li className="ds-entrygrid__cell" key={i}>
          <a className="ds-entrygrid__link" href={it.href || "#"}>
            <span className="ds-entrygrid__icon">
              <Icon name={it.icon} />
            </span>
            <span className="ds-entrygrid__label">{it.label}</span>
            {it.badge != null ? <span className="ds-entrygrid__badge">{it.badge}</span> : null}
          </a>
        </li>
      ))}
    </ul>
  );
}
