import React from "react";
export function Progress({
  label,
  value,
  max = 100,
  format,
  workingLabel = "working\u2026",
  className, ...rest }) {
  // Determinate when `value` is set, else indeterminate: a short run that
  // slides along the track (translate only). The reading is text, not hue.
  const indeterminate = value === undefined || value === null || !Number.isFinite(Number(value));
  const top = Number.isFinite(max) && max > 0 ? max : 100;
  const now = indeterminate ? 0 : Math.max(0, Math.min(top, Number(value)));
  const pct = (now / top) * 100;
  const reading = indeterminate ? workingLabel : format ? format(now, top) : `${Math.round(pct)}%`;
  const labelId = React.useId();
  return (
    <div className={"ds-progress" + (className ? " " + className : "")} {...rest}>
      <span className="ds-progress__head">
        <span id={labelId} className="ds-progress__label">
          {label}
        </span>
        <span className="ds-progress__value">{reading}</span>
      </span>
      <span
        className={"ds-progress__track" + (indeterminate ? " is-indeterminate" : "")}
        role="progressbar"
        aria-labelledby={labelId}
        aria-valuemin={indeterminate ? undefined : 0}
        aria-valuemax={indeterminate ? undefined : top}
        aria-valuenow={indeterminate ? undefined : now}
        aria-valuetext={reading}
        aria-busy={indeterminate ? "true" : undefined}
      >
        <span className="ds-progress__fill" style={indeterminate ? undefined : { width: pct + "%" }}></span>
      </span>
    </div>
  );
}
