import * as React from "react";

export interface SelectOption {
  value: string;
  label: string;
  disabled?: boolean;
}

export interface SelectProps extends React.SelectHTMLAttributes<HTMLSelectElement> {
  /** Lowercase mono label above the box */
  label: string;
  options: Array<SelectOption | string>;
  /** A disabled first option, selected while no value or defaultValue is given */
  placeholder?: string;
  /** Muted helper line under the box */
  help?: string;
  /** Error message: replaces help, sets aria-invalid */
  error?: string;
  /** The word before the error message; default "error" */
  errorLabel?: string;
  /** The word after the label of a required control; default "required" */
  requiredLabel?: string;
}

/** Native select in the Field box. On phones it opens the system picker. */
export declare function Select(props: SelectProps): React.JSX.Element;
