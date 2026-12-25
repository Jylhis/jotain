import { Mark } from "../Mark/Mark.jsx";

export function Footer({ name, children, className, ...rest }) {
  return (
    <footer className={"ds-footer" + (className ? " " + className : "")} {...rest}>
      <span className="ds-footer__start">
        <Mark />
        {name ? <span>{name}</span> : null}
      </span>
      {children ? <span className="ds-footer__end">{children}</span> : null}
    </footer>
  );
}
