import * as React from "react";

export interface CellGroupProps {
  /** Mono lowercase section label sitting above the rail */
  label?: React.ReactNode;
  /** Cell rows */
  children?: React.ReactNode;
}

/** A titled run of Cell rows on a hairline rail. */
export declare function CellGroup(props: CellGroupProps): React.JSX.Element;
