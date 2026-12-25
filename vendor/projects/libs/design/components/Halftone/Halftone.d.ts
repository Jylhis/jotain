import * as React from "react";

export interface HalftoneProps extends React.HTMLAttributes<HTMLElement> {
  /** Element to render; defaults to "aside" */
  as?: React.ElementType;
  /** Content; sits on a plain panel, never directly on the dots */
  children?: React.ReactNode;
  /** Extra class names */
  className?: string;
}

/** The one dot-screen area per page: a hairline frame around a plain panel. */
export declare function Halftone(props: HalftoneProps): React.JSX.Element;
