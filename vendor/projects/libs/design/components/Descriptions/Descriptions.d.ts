import * as React from "react";

export interface DescriptionItem {
  term: React.ReactNode;
  value: React.ReactNode;
  /** Set the value in the numeric mono face, tabular */
  numeric?: boolean;
  /** Column span within the grid */
  span?: number;
}

export interface DescriptionsProps
  extends Omit<React.HTMLAttributes<HTMLDivElement>, "title"> {
  title?: React.ReactNode;
  /** Heading level of the title, so it nests in the page outline; default 3 */
  headingLevel?: 2 | 3 | 4 | 5 | 6;
  items?: DescriptionItem[];
  /** Grid columns; collapses to one below the sm breakpoint */
  columns?: number;
}

/** Read-only key/value detail block — the annotated face of a record. */
export declare function Descriptions(props: DescriptionsProps): React.JSX.Element;
