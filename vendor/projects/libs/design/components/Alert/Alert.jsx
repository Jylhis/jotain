import React from "react";
import { Icon } from "../Icon/Icon.jsx";
import { useFocusHandoff } from "../Modal/focus.js";

const ICONS = { info: "info", ok: "check", warn: "warning", err: "error" };
const LABELS = { info: "info", ok: "success", warn: "warning", err: "error" };

export function Alert({
  kind = "info",
  kindLabel,
  title,
  children,
  actions,
  onDismiss,
  dismissLabel = "dismiss",
  className,
  ...rest
}) {
  const safeKind = ICONS[kind] ? kind : "info";
  // Per design(7) Accessibility: role="alert" only for blocking errors; other
  // kinds announce politely via aria-live instead of a status role.
  const live = safeKind === "err" ? { role: "alert" } : { "aria-live": "polite" };
  // The status word always shows, so a title never leaves the colour and the icon alone.
  const word = kindLabel ?? LABELS[safeKind];
  const ref = React.useRef(null);
  const onFocus = useFocusHandoff(ref);
  return (
    <div
      onFocus={onFocus}
      {...live}
      {...rest}
      ref={ref}
      className={"ds-alert ds-alert--" + safeKind + (className ? " " + className : "")}
    >
      <div className="ds-alert__top">
        <div className="ds-alert__head">
          <span className="ds-alert__glyph" aria-hidden="true">
            <Icon name={ICONS[safeKind]} />
          </span>
          <span>{title ? word + ": " : word}{title}</span>
        </div>
        {onDismiss ? (
          <button
            type="button"
            className="ds-btn ds-btn--icon ds-alert__dismiss"
            onClick={onDismiss}
            aria-label={dismissLabel + " " + (title || word)}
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
