import * as React from "react";

export interface CellGroupProps
  extends React.HTMLAttributes<HTMLElement> {
  /** Mono lowercase section label sitting above the rail */
  label?: React.ReactNode;
  /** Heading level of the label, so it nests in the page outline; default 3 */
  headingLevel?: 2 | 3 | 4 | 5 | 6;
  /** Cell rows */
  children?: React.ReactNode;
}

/** A titled run of Cell rows on a hairline rail. */
export declare function CellGroup(props: CellGroupProps): React.JSX.Element;
