import * as React from "react";

export interface SliderProps
  extends Omit<React.InputHTMLAttributes<HTMLInputElement>, "type" | "children" | "value" | "defaultValue" | "onChange"> {
  /** Lowercase mono label */
  label: string;
  /** Controlled value */
  value?: number;
  /** Uncontrolled initial value (defaults to min) */
  defaultValue?: number;
  min?: number;
  max?: number;
  step?: number;
  /** Error message: shown under the slider, sets aria-invalid, linked via aria-describedby */
  error?: string;
  /** The word before the error message; default "error" */
  errorLabel?: string;
  onChange?: (value: number) => void;
  /** Turns the number into the reading shown and announced, e.g. (v) => `${v} %` */
  format?: (value: number) => string;
}

/** Native range with a live mono reading. For exact numbers, pair it with a Field. */
export declare function Slider(props: SliderProps): React.JSX.Element;
