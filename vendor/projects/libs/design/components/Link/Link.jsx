import { Icon } from "../Icon/Icon.jsx";

export function Link({ external = false, externalLabel = "opens in a new tab", className, children, ...rest }) {
  const ext = external ? { target: "_blank", rel: "noopener noreferrer" } : null;
  return (
    <a className={"ds-link" + (className ? " " + className : "")} {...ext} {...rest}>
      {children}
      {external ? <span className="ds-sr-only"> {externalLabel}</span> : null}
      {external ? <Icon name="arrow-up-right" className="ds-link__icon" /> : null}
    </a>
  );
}
