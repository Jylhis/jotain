import * as React from "react";

export interface StackProps extends React.HTMLAttributes<HTMLElement> {
  /** Spacing step between children */
  gap?: "2xs" | "xs" | "sm" | "md" | "lg" | "xl" | "2xl" | "3xl";
  direction?: "column" | "row";
  /** Let a row wrap onto more lines on narrow screens */
  wrap?: boolean;
  /** align-items */
  align?: "start" | "center" | "end" | "baseline" | "stretch";
  as?: "div" | "section" | "ul" | "ol" | "nav";
  children?: React.ReactNode;
}

/** Children on one axis with a scale gap. */
export declare function Stack(props: StackProps): React.JSX.Element;
