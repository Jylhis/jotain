import { Icon } from "../Icon/Icon.jsx";

export function Mark({ children = "jy" }) {
  return (
    <span className="ds-mark">
      <span>{children}</span>
      <Icon name="chevron-right" className="ds-mark__chevron" />
    </span>
  );
}
