import { Icon } from "../Icon/Icon.jsx";

const ICONS = { info: "info", ok: "check", warn: "warning", err: "error" };
const LABELS = { info: "info", ok: "success", warn: "warning", err: "error" };

export function Alert({ kind = "info", title, children, actions, onDismiss, dismissLabel = "dismiss" }) {
  const safeKind = ICONS[kind] ? kind : "info";
  // Per design(7) Accessibility: role="alert" only for blocking errors; other
  // kinds announce politely via aria-live instead of a status role.
  const live = safeKind === "err" ? { role: "alert" } : { "aria-live": "polite" };
  const label = title || LABELS[safeKind];
  return (
    <div className={"ds-alert ds-alert--" + safeKind} {...live}>
      <div className="ds-alert__top">
        <div className="ds-alert__head">
          <span className="ds-alert__glyph" aria-hidden="true">
            <Icon name={ICONS[safeKind]} />
          </span>
          {label}
        </div>
        {onDismiss ? (
          <button
            type="button"
            className="ds-alert__dismiss"
            onClick={onDismiss}
            aria-label={dismissLabel + " " + label}
          >
            <Icon name="close" />
          </button>
        ) : null}
      </div>
      <div className="ds-alert__body">{children}</div>
      {actions ? <div className="ds-alert__actions">{actions}</div> : null}
    </div>
  );
}
