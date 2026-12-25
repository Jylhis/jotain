import React from "react";
import { FieldHelp } from "../Field/Field.jsx";
// Decimal places of a number from its string form, exponent notation included (1e-7 has 7).
const decimals = (n) => {
  const [mantissa, exp] = String(n).toLowerCase().split("e");
  const places = (mantissa.split(".")[1] || "").length - Number(exp || 0);
  return Math.min(20, Math.max(0, places));
};

// The value a native range input would hold: inside [min, max], on the step grid.
// The steps are counted as an integer, so 0.15 on a 0.1 grid reaches 0.2 and 3e-7 stays 3e-7.
function snap(v, min, max, step) {
  const n = Number.isFinite(Number(v)) ? Number(v) : min;
  const clamped = Math.min(Math.max(n, min), max);
  let steps = Math.floor((clamped - min) / step + 0.5 + 1e-9);
  const places = Math.max(decimals(step), decimals(min));
  // A grid point is compared after rounding, so float noise neither drops an on-grid max
  // nor keeps a point past it; the final clamp holds the result inside [min, max].
  const at = (k) => Number((min + k * step).toFixed(places));
  if (at(steps) > max) steps -= 1;
  return Math.min(Math.max(at(steps), min), max);
}

export function Slider({
  label,
  value,
  defaultValue,
  min = 0,
  max: maxProp = 100,
  step: stepProp = 1,
  onChange,
  format = (v) => String(v),
  id,
  error,
  errorLabel,
  className,
  style,
  children: _children,
  "aria-describedby": describedBy,
  ...rest
}) {
  // `children` is dropped: an <input> takes none.
  // Native range input; the current reading sits in an <output> beside the
  // label, in the numeric face, so the value never rests on the thumb alone.
  const reactId = React.useId();
  const inputId = id || reactId;
  const errorId = error ? `${inputId}-error` : undefined;
  const max = maxProp < min ? min : maxProp;
  const step = Number.isFinite(Number(stepProp)) && Number(stepProp) > 0 ? Number(stepProp) : 1;
  const controlled = value !== undefined;
  const [internal, setInternal] = React.useState(defaultValue ?? min);
  const current = snap(controlled ? value : internal, min, max, step);
  const change = (e) => {
    const v = Number(e.target.value);
    if (!controlled) setInternal(v);
    if (onChange) onChange(v);
  };
  return (
    <div className="ds-field ds-slider">
      <span className="ds-slider__head">
        <label className="ds-field__label" htmlFor={inputId}>
          {label}
        </label>
        <output className="ds-slider__value" htmlFor={inputId}>
          {format(current)}
        </output>
      </span>
      <input
        type="range"
        id={inputId}
        className={"ds-slider__input" + (className ? " " + className : "")}
        min={min}
        max={max}
        step={step}
        value={current}
        aria-valuetext={format(current)}
        style={{ "--ds-fill": `${((current - min) / (max - min || 1)) * 100}%`, ...style }}
        aria-describedby={[describedBy, errorId].filter(Boolean).join(" ") || undefined}
        onChange={change}
        {...rest}
        aria-invalid={error ? "true" : rest["aria-invalid"]}
      />
      <FieldHelp id={errorId} error={error} errorLabel={errorLabel} reserve={false} />
    </div>
  );
}
