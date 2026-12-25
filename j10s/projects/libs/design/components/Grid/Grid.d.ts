import * as React from "react";

export interface GridProps extends React.HTMLAttributes<HTMLElement> {
  /** Narrowest a column may get before the grid drops a column, default 15rem */
  min?: string;
  /** Spacing step between cells */
  gap?: "xs" | "sm" | "md" | "lg" | "xl";
  as?: "div" | "section" | "ul" | "ol";
  children?: React.ReactNode;
}

/** Auto-fit columns: repeat(auto-fit, minmax(min(min, 100%), 1fr)). One column on phones. */
export declare function Grid(props: GridProps): React.JSX.Element;
