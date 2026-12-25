import * as React from "react";

export interface RadioOption {
  value: string;
  label: React.ReactNode;
  /** Muted line under the option, linked to it via aria-describedby */
  help?: string;
  disabled?: boolean;
}

export interface RadioGroupProps {
  /** The question the group answers; rendered as the fieldset legend */
  legend: React.ReactNode;
  /** Shared input name; generated when omitted */
  name?: string;
  options: Array<RadioOption | string>;
  /** Controlled selection */
  value?: string;
  /** Uncontrolled initial selection */
  defaultValue?: string;
  onChange?: (value: string) => void;
  /** "row" lays the options inline; they wrap on narrow screens */
  direction?: "column" | "row";
  disabled?: boolean;
  /** Error message for the group: shown under the options, sets aria-invalid on each radio */
  error?: string;
  /** The word before the error message; default "error" */
  errorLabel?: string;
}

/** One choice from a short list: a fieldset of native radios. Use Select past about six options. */
export declare function RadioGroup(props: RadioGroupProps): React.JSX.Element;
