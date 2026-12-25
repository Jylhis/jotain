import * as React from "react";

export interface TableColumn {
  /** row-object key this column reads, and the React key for the cell */
  key: string;
  /** column header content */
  label: React.ReactNode;
  /**
   * Plain-text label for the stacked layout's "label  value" lines. Defaults
   * to the text inside `label`; set it when `label` is an icon or other
   * node with no text, or when the stacked line needs a different word.
   */
  labelText?: string;
  /** right-align numeric columns; left is the default */
  align?: "left" | "right";
  /** render cells in the mono/data ink (syntax-string) — hex, ids, code */
  mono?: boolean;
}

export interface TableProps extends React.TableHTMLAttributes<HTMLTableElement> {
  /** column definitions, in display order */
  columns?: TableColumn[];
  /** row objects keyed by column.key; an optional `key` overrides the index */
  rows?: Array<Record<string, React.ReactNode> & { key?: React.Key }>;
  /** rendered as the table's <caption> — the lowercase label above the grid */
  caption?: React.ReactNode;
  /** zebra stripes are retired in 5.0; the prop is kept and has no visual effect */
  zebra?: boolean;
  /**
   * How the table meets a narrow screen (below 40em).
   * "stack" (default): each row becomes a block of "label  value" lines, the
   * first column as its title. For facts read one row at a time.
   * "scroll": the grid keeps its columns and scrolls inside a focusable
   * frame. For wide data compared across rows.
   */
  layout?: "stack" | "scroll";
  /**
   * Render each row's first cell as `<th scope="row">`, the header that names
   * the row for screen readers. Off by default: set it when the first column
   * identifies the row (a name, an id).
   */
  rowHeader?: boolean;
  /** Accessible name of the scrolling frame when there is no caption; default "table" */
  regionLabel?: string;
}

/** Presentational data table. Mono cells, hairline rows between ink rules; stacks or scrolls on phones. No sorting/paging state — the parent owns the data. */
export declare function Table(props: TableProps): React.JSX.Element;
