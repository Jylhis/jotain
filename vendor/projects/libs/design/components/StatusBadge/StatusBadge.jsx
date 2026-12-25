import { Icon } from "../Icon/Icon.jsx";

const ICONS = { active: "check", archived: "archive", experimental: "warning", contributed: "code" };

export function StatusBadge({ status, children }) {
  // A badge marks an exception; with no status there is nothing to mark.
  if (!status) return null;
  // Alert's convention: the icon is aria-hidden; the visible word always carries the meaning.
  const icon = ICONS[status] ?? ICONS.active;
  return (
    <span className={"ds-status ds-status--" + status}>
      <span className="ds-status__glyph" aria-hidden="true">
        <Icon name={icon} />
      </span>
      {children || status}
    </span>
  );
}
