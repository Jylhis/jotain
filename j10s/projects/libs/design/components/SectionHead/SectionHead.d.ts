import * as React from "react";

export interface SectionHeadProps extends Omit<React.HTMLAttributes<HTMLHeadingElement>, "title"> {
  /** Mono numeral before the title, e.g. "01" */
  number?: number | string;
  /** Heading element, default h2 */
  as?: "h1" | "h2" | "h3" | "h4" | "h5" | "h6";
  /** The title, set in small caps */
  children?: React.ReactNode;
}

/** Numbered section heading: mono numeral and small-caps title on one baseline over a hairline. */
export declare function SectionHead(props: SectionHeadProps): React.JSX.Element;
