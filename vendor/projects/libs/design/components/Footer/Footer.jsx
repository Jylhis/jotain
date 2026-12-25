import { Mark } from "../Mark/Mark.jsx";

export function Footer({ name, children, ...rest }) {
  return (
    <footer className="ds-footer" {...rest}>
      <span className="ds-footer__start">
        <Mark />
        {name ? <span>{name}</span> : null}
      </span>
      {children ? <span className="ds-footer__end">{children}</span> : null}
    </footer>
  );
}
