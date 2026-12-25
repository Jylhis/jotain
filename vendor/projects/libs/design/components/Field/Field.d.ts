import * as React from "react";

/**
 * Extends the input attributes; `rows`/`cols` are added explicitly so they
 * type-check when `textarea` is set (extending both attribute interfaces
 * directly is rejected by TypeScript for non-identical members).
 */
export interface FieldProps extends Omit<React.InputHTMLAttributes<HTMLInputElement>, "type"> {
  /** Standard autocomplete token (name, email, street-address, tel, new-password, current-password); set it so the browser fills what it knows */
  autoComplete?: string;
  /** Any native input type, or "textarea". Search, date and file take their own shape. */
  type?: React.HTMLInputTypeAttribute | "textarea";
  /** Lowercase mono label above the input */
  label: string;
  /** Muted helper line under the input — linked to the input via aria-describedby */
  help?: string;
  /** Error message — replaces help, shown as "✗ error: <message>" in status-err, sets aria-invalid, and is linked via aria-describedby */
  error?: string;
  /** The word before the error message; default "error" */
  errorLabel?: string;
  /** The word after the label of a required control; default "required" */
  requiredLabel?: string;
  /** Render a textarea instead of an input (the same as type="textarea") */
  textarea?: boolean;
  /** Textarea row count (only used when `textarea` is set) */
  rows?: number;
  /** Textarea column count (only used when `textarea` is set) */
  cols?: number;
  /** Added to the input's own classes */
  className?: string;
  /** Joined in front of the id of the help or error line */
  "aria-describedby"?: string;
}

/** Labeled form field: label, recessed native control (text, textarea, search, date, file), help line. The file button is a real keycap; pickers stay native. */
export declare function Field(props: FieldProps): React.JSX.Element;

export interface RequiredWordProps {
  /** Renders nothing when false */
  required?: boolean;
  /** The word; default "required" */
  children?: React.ReactNode;
}
/** The visible word after the label of a required control, shared by Field, Select, Checkbox, RadioGroup and Switch. The control still needs its own `required`. */
export declare function RequiredWord(props: RequiredWordProps): React.JSX.Element | null;

export interface FieldHelpProps {
  /** id of the line; the control's aria-describedby points at it */
  id?: string;
  /** helper text, shown when there is no error */
  help?: string;
  /** error message; replaces help and is shown as "✗ <errorLabel>: <message>" */
  error?: string;
  /** the word before the error message; default "error" */
  errorLabel?: string;
  /** class of the line; the error adds `<base>--error`; default "ds-field__help" */
  base?: string;
  /** keep the line's height when there is no message; default true */
  reserve?: boolean;
}

/** The help or error line shared by Field, Select, Checkbox, RadioGroup and Slider; use it to build a control of your own with the same shape. */
export declare function FieldHelp(props: FieldHelpProps): React.JSX.Element | null;
