import React from "react";
import { FieldHelp, RequiredWord } from "../Field/Field.jsx";
export function Select({
  label,
  help,
  error,
  errorLabel,
  id,
  options = [],
  placeholder,
  className,
  required,
  requiredLabel,
  "aria-describedby": describedBy,
  ...rest
}) {
  // The native <select>: on a phone it opens the system picker, which beats
  // any custom list. It wears the Field box and keeps the reserved help line.
  const reactId = React.useId();
  const selectId = id || reactId;
  const helpText = error || help;
  const helpId = `${selectId}-help`;
  // Without a value the browser picks the first enabled option, so the
  // disabled placeholder would never show: start on it.
  const start =
    placeholder && !rest.multiple && rest.value === undefined && rest.defaultValue === undefined
      ? { defaultValue: "" }
      : null;
  return (
    <div className="ds-field">
      <label className="ds-field__label" htmlFor={selectId}>
        {label}
        <RequiredWord required={required}>{requiredLabel}</RequiredWord>
      </label>
      <span className="ds-select">
        <select
          id={selectId}
          className={"ds-field__input ds-select__input" + (className ? " " + className : "")}
          aria-invalid={error ? "true" : undefined}
          aria-describedby={[describedBy, helpText ? helpId : null].filter(Boolean).join(" ") || undefined}
          required={required}
          {...start}
          {...rest}
        >
          {placeholder ? (
            <option value="" disabled>
              {placeholder}
            </option>
          ) : null}
          {options.map((opt) => {
            const val = typeof opt === "string" ? opt : opt.value;
            const text = typeof opt === "string" ? opt : opt.label;
            return (
              <option key={val} value={val} disabled={typeof opt === "string" ? undefined : opt.disabled}>
                {text}
              </option>
            );
          })}
        </select>
      </span>
      <FieldHelp id={helpId} help={help} error={error} errorLabel={errorLabel} />
    </div>
  );
}
