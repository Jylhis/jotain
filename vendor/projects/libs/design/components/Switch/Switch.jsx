import React from "react";
export function Switch({ label, help, id, className, "aria-describedby": describedBy, ...rest }) {
  // A real checkbox with role="switch": it toggles a setting that applies at
  // once, with no submit. The track is drawn; the input stays focusable.
  const reactId = React.useId();
  const inputId = id || reactId;
  const helpId = help ? `${inputId}-help` : undefined;
  return (
    <div className="ds-check">
      <label className="ds-check__row ds-switch" htmlFor={inputId}>
        <input
          type="checkbox"
          role="switch"
          id={inputId}
          className={"ds-switch__input" + (className ? " " + className : "")}
          aria-describedby={[describedBy, helpId].filter(Boolean).join(" ") || undefined}
          {...rest}
        />
        <span className="ds-switch__track" aria-hidden="true"></span>
        <span className="ds-check__label">{label}</span>
      </label>
      {help ? (
        <span id={helpId} className="ds-check__help ds-switch__help">
          {help}
        </span>
      ) : null}
    </div>
  );
}
