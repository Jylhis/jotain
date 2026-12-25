import * as React from "react";

export interface QuoteProps extends Omit<React.BlockquoteHTMLAttributes<HTMLQuoteElement>, "cite"> {
  /** Source line in mono below the quote, e.g. "Dieter Rams" */
  cite?: React.ReactNode;
  /** The quoted text, usually a <p> */
  children?: React.ReactNode;
}

/** Block quote: italic body text in heading ink with a hanging Jost quote mark in the label colour and the source in mono below. No side stripe. */
export declare function Quote(props: QuoteProps): React.JSX.Element;
