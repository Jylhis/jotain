import { Icon } from "../Icon/Icon.jsx";

export function Mark({ children = "jy", className, ...rest }) {
  return (
    <span className={"ds-mark" + (className ? " " + className : "")} {...rest}>
      <span>{children}</span>
      <Icon name="chevron-right" className="ds-mark__chevron" />
    </span>
  );
}
