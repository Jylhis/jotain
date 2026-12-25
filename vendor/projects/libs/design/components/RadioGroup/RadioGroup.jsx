import React from "react";
import { FieldHelp, RequiredWord } from "../Field/Field.jsx";
export function RadioGroup({
  legend,
  name,
  options = [],
  value,
  defaultValue,
  onChange,
  direction = "column",
  disabled = false,
  error,
  errorLabel,
  required = false,
  requiredLabel = "required",
  className,
  ...rest
}) {
  // A fieldset of native radios: arrow keys, one tab stop and the group name
  // are the browser's. `value` makes it controlled, `defaultValue` does not.
  const reactName = React.useId();
  const group = name || reactName;
  const errorId = error ? `${reactName}-error` : undefined;
  const tooFew = options.length < 2;
  React.useEffect(() => {
    if (tooFew) {
      console.warn("RadioGroup needs at least two options; a single choice is a Checkbox.");
    }
  }, [tooFew]);
  return (
    <fieldset
      className={
        "ds-radios" + (direction === "row" ? " ds-radios--row" : "") + (className ? " " + className : "")
      }
      disabled={disabled}
      {...rest}
      aria-describedby={[rest["aria-describedby"], errorId].filter(Boolean).join(" ") || undefined}
    >
      <legend className="ds-radios__legend">
        {legend}
        <RequiredWord required={required}>{requiredLabel}</RequiredWord>
      </legend>
      <div className="ds-radios__options">
        {options.map((opt, i) => {
          const val = typeof opt === "string" ? opt : opt.value;
          const text = typeof opt === "string" ? opt : opt.label;
          const help = typeof opt === "string" ? null : opt.help;
          const checked = value === undefined ? undefined : value === val;
          const helpId = help ? `${reactName}-${i}-help` : undefined;
          return (
            <div className="ds-check" key={val}>
              <label className="ds-check__row">
                <input
                  type="radio"
                  className="ds-check__input"
                  name={group}
                  value={val}
                  required={required || undefined}
                  checked={checked}
                  defaultChecked={value === undefined ? defaultValue === val : undefined}
                  disabled={typeof opt === "string" ? undefined : opt.disabled}
                  aria-invalid={error ? "true" : undefined}
                  aria-describedby={helpId}
                  onChange={() => onChange && onChange(val)}
                />
                <span className="ds-check__label">{text}</span>
              </label>
              {help ? (
                <span id={helpId} className="ds-check__help">
                  {help}
                </span>
              ) : null}
            </div>
          );
        })}
      </div>
      <FieldHelp id={errorId} error={error} errorLabel={errorLabel} reserve={false} />
    </fieldset>
  );
}
