import * as React from "react";

export interface ProgressProps extends React.HTMLAttributes<HTMLDivElement> {
  /** What is progressing */
  label: React.ReactNode;
  /** Current amount, clamped to 0..max; omit for indeterminate work */
  value?: number;
  /** Default 100; a value that is not above 0 counts as 100 */
  max?: number;
  /** Turns value/max into the reading, e.g. (v, m) => `${v} / ${m} files` */
  format?: (value: number, max: number) => string;
  /** The reading of indeterminate work; default "working…" */
  workingLabel?: string;
}

/** A labelled progress bar with a mono reading. For a busy control, use Button loading instead. */
export declare function Progress(props: ProgressProps): React.JSX.Element;
