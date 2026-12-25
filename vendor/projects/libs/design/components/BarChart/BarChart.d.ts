import * as React from "react";

export interface BarChartDatum {
  /** Row label, printed left in mono */
  label: string;
  /** Row value, printed right and used for the bar length. A negative value draws left of zero; a value that is not a finite number has no bar */
  value: number;
}

export interface BarChartProps
  extends React.HTMLAttributes<HTMLElement> {
  /** Rows, in display order */
  data: BarChartDatum[];
  /** Value that fills the track; a larger value in the data wins. Defaults to the largest value */
  max?: number;
  /** Sort rows by value, largest first; keep the order when false */
  sort?: boolean;
  /** Visible figcaption; also the table caption */
  caption?: string;
  /** Accessible summary when there is no caption; defaults to "label value" pairs */
  label?: string;
  /** Column headers of the hidden table; default "Label" and "Value" */
  labelHeader?: string;
  valueHeader?: string;
  /** Printed in place of a value that is not a finite number; default "no data" */
  emptyLabel?: string;
}

/**
 * Horizontal bar chart: flat fills cycling chart-1 to chart-5, printed values,
 * no gridlines and no legend. Carries a visually hidden table for assistive tech.
 * Up to about eight rows; use a Table beyond that.
 */
export declare function BarChart(props: BarChartProps): React.JSX.Element;
