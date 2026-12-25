import React from "react";

// The help/error line of a form control. One shape for Field, Select, Checkbox, RadioGroup
// and Slider: an error replaces the help, leads with a glyph and the word `errorLabel`, and
// is the text aria-describedby points at. `base` is the line's class; the error adds
// `<base>--error`. `reserve` keeps the line's height when there is no message.
export function FieldHelp({
  id,
  help,
  error,
  errorLabel = "error",
  base = "ds-field__help",
  reserve = true,
}) {
  const text = error || help;
  if (!text && !reserve) return null;
  return (
    <span
      id={id}
      className={base + (error ? " " + base + "--error" : "")}
      aria-hidden={text ? undefined : "true"}
    >
      {error ? (
        <>
          <span aria-hidden="true">{"\u2717 "}</span>
          {errorLabel + ": " + error}
        </>
      ) : (
        text || "\u00a0"
      )}
    </span>
  );
}

export function Field({
  label,
  help,
  error,
  errorLabel,
  id,
  type = "text",
  textarea = false,
  className,
  children,
  "aria-describedby": describedBy,
  ...rest
}) {
  // useId keeps label/input pairing unique when several unlabelled fields
  // share a page; `children` is dropped so it never reaches the void <input>.
  const reactId = React.useId();
  const inputId = id || reactId;
  const helpText = error || help;
  // aria-describedby links the help/error text to the input so screen
  // readers announce it; aria-invalid alone only says "invalid". A caller's
  // aria-describedby is joined in front of it, never in its place.
  const helpId = `${inputId}-help`;
  // type="textarea" and the `textarea` flag both select the textarea; the
  // ds-input--<type> class carries the shape of the search, date and file inputs.
  const isTextarea = textarea || type === "textarea";
  const InputTag = isTextarea ? "textarea" : "input";
  const shape = isTextarea ? "textarea" : type;
  return (
    <div className="ds-field">
      <label className="ds-field__label" htmlFor={inputId}>
        {label}
      </label>
      <InputTag
        className={"ds-field__input ds-input ds-input--" + shape + (className ? " " + className : "")}
        id={inputId}
        type={isTextarea ? undefined : type}
        aria-invalid={error ? "true" : undefined}
        aria-describedby={[describedBy, helpText ? helpId : null].filter(Boolean).join(" ") || undefined}
        {...rest}
      ></InputTag>
      {/* The explain line always renders. It holds its height whether or not
          there is a message, so validation never shifts the layout under the
          reader's cursor. */}
      <FieldHelp id={helpId} help={help} error={error} errorLabel={errorLabel} />
    </div>
  );
}
