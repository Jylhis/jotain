import * as React from "react";

export interface SegmentedOption {
  value: string;
  label: React.ReactNode;
}

export interface SegmentedProps
  extends Omit<React.HTMLAttributes<HTMLDivElement>, "onChange"> {
  /** Plain strings, or {value,label} pairs */
  options?: (string | SegmentedOption)[];
  value?: string;
  onChange?: (value: string) => void;
  /** Accessible name for the radiogroup */
  label?: string;
}

/** Two to four mutually exclusive choices in one row. The selected option is a sunk bevel with heavier ink; arrows, Home and End move focus and request the selection, which changes only when the caller updates `value`. */
export declare function Segmented(props: SegmentedProps): React.JSX.Element;
