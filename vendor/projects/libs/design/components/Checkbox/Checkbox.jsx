import React from "react";
import { FieldHelp, RequiredWord } from "../Field/Field.jsx";
import { useMergedRef } from "../Modal/focus.js";
// forwardRef, since React 18 does not pass ref as a prop.
export const Checkbox = React.forwardRef(function Checkbox({
  label,
  help,
  error,
  errorLabel,
  indeterminate = false,
  id,
  onChange,
  required,
  requiredLabel = "required",
  className,
  children: _children,
  "aria-describedby": describedBy,
  ...rest
}, outerRef) {
  // `children` is dropped: an <input> takes none, and `label` is the text.
  // The native box: keyboard, form value and screen readers come for free;
  // the drawn box follows the mode tokens. The whole label row is the touch target.
  const ref = React.useRef(null);
  const setRef = useMergedRef(ref, outerRef);
  const reactId = React.useId();
  const inputId = id || reactId;
  const helpId = help || error ? `${inputId}-help` : undefined;
  // The mixed state is a DOM property, held like a controlled value: a click
  // clears it in the browser, so it is set again after every render and
  // change until the parent passes indeterminate={false}.
  React.useEffect(() => {
    if (ref.current) ref.current.indeterminate = indeterminate;
  });
  const handleChange = (e) => {
    if (onChange) onChange(e);
    e.currentTarget.indeterminate = indeterminate;
  };
  return (
    <div className="ds-check">
      <label className="ds-check__row" htmlFor={inputId}>
        <input
          ref={setRef}
          type="checkbox"
          id={inputId}
          className={"ds-check__input" + (className ? " " + className : "")}
          aria-describedby={[describedBy, helpId].filter(Boolean).join(" ") || undefined}
          onChange={handleChange}
          required={required}
          {...rest}
          aria-invalid={error ? "true" : rest["aria-invalid"]}
        />
        <span className="ds-check__label">
          {label}
          <RequiredWord required={required}>{requiredLabel}</RequiredWord>
        </span>
      </label>
      <FieldHelp
        id={helpId}
        help={help}
        error={error}
        errorLabel={errorLabel}
        base="ds-check__help"
        reserve={false}
      />
    </div>
  );
});
