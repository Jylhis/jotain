import * as React from "react";

export interface CellProps
  extends Omit<React.HTMLAttributes<HTMLElement>, "onClick"> {
  /** The record's name — set in mono, in a fixed column */
  label: React.ReactNode;
  /** Optional second line under the label */
  note?: React.ReactNode;
  /** The record's value */
  value?: React.ReactNode;
  /** Renders as a link */
  href?: string;
  /** Renders as a button */
  onClick?: React.MouseEventHandler;
  /** Affordance glyph on an interactive row, in the rule colour so it reads in grayscale */
  affordance?: string;
  /** The selected record of a list: selection ground, marker and aria-current="true" */
  selected?: boolean;
  /** Set the value in the mono face */
  mono?: boolean;
  /** Set the value in the numeric mono face, tabular */
  numeric?: boolean;
}

/**
 * One record per row: label, value, affordance. Use Cell for a list of records
 * and Table for multi-column tabular data — the split is the column count, not
 * the viewport. Rows are --cell-h tall and follow the density scope.
 */
export declare function Cell(props: CellProps): React.JSX.Element;
