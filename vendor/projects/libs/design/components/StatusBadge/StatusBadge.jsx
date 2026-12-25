import { boxText } from "../Button/box-text.jsx";
import { Icon } from "../Icon/Icon.jsx";

const ICONS = { active: "check", archived: "archive", experimental: "warning", contributed: "code" };

export function StatusBadge({ status, children, className, ...rest }) {
  // A badge marks an exception; with no status there is nothing to mark.
  if (!status) return null;
  // Alert's convention: the icon is aria-hidden; the visible word always carries the meaning.
  // An unknown state gets the neutral icon, never the check of "active".
  const icon = ICONS[status] ?? "info";
  return (
    <span className={"ds-status ds-status--" + status + (className ? " " + className : "")} {...rest}>
      <span className="ds-status__glyph" aria-hidden="true">
        <Icon name={icon} />
      </span>
      {boxText(children || status)}
    </span>
  );
}
