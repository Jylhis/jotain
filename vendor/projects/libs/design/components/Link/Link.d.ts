import * as React from "react";

export interface LinkProps extends React.AnchorHTMLAttributes<HTMLAnchorElement> {
  /** Off-site link: opens in a new tab with rel="noopener noreferrer" and ends with the arrow-up-right icon; visually hidden text "opens in a new tab" follows the label */
  external?: boolean;
  /** The hidden text after an external link; default "opens in a new tab" */
  externalLabel?: string;
  /** Link text names the destination, never "click here" */
  children?: React.ReactNode;
}

/** Link text in the link colour with a 2px underline at 3px offset; on hover the underline, not the text, turns link-underline-hover. */
export declare function Link(props: LinkProps): React.JSX.Element;
