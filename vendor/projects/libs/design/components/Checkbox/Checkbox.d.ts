import * as React from "react";

export interface CheckboxProps
  extends Omit<React.InputHTMLAttributes<HTMLInputElement>, "type" | "children"> {
  ref?: React.Ref<HTMLInputElement>;
  /** Text beside the box; clicking it toggles the box */
  label: React.ReactNode;
  /** Muted line under the label, linked via aria-describedby */
  help?: string;
  /** Error message: replaces help, sets aria-invalid, linked via aria-describedby */
  error?: string;
  /** The word before the error message; default "error" */
  errorLabel?: string;
  /** The word after the label of a required control; default "required" */
  requiredLabel?: string;
  /** Mixed state ("some of these"), set on the DOM node; it stays until the parent clears it */
  indeterminate?: boolean;
  /** Added to the input's own classes */
  className?: string;
  /** Joined in front of the id of the help or error line */
  "aria-describedby"?: string;
}

/** Drawn square checkbox over a native input, with its label as the touch target. */
export declare function Checkbox(props: CheckboxProps): React.JSX.Element;
