import * as React from "react";

export interface SwitchProps
  extends Omit<React.InputHTMLAttributes<HTMLInputElement>, "type" | "role"> {
  /** What the switch turns on */
  label: React.ReactNode;
  /** Muted line under the label, linked via aria-describedby */
  help?: string;
  /** Added to the input's own classes */
  className?: string;
  /** Joined in front of the id of the help line */
  "aria-describedby"?: string;
}

/** An on/off setting that applies at once. For a choice the user submits, use Checkbox. */
export declare function Switch(props: SwitchProps): React.JSX.Element;
