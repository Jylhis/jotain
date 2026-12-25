import * as React from "react";

export interface SkipLinkProps extends React.AnchorHTMLAttributes<HTMLAnchorElement> {
  /** Id of the main landmark; defaults to "#main" */
  href?: string;
  /** Link text; defaults to "Skip to content" */
  children?: React.ReactNode;
}

/** First focusable element on every page: hidden until focused, then shown as a key in the top left. */
export declare function SkipLink(props: SkipLinkProps): React.JSX.Element;

export interface SrOnlyProps extends React.HTMLAttributes<HTMLElement> {
  /** Element to render; defaults to span */
  as?: React.ElementType;
  children?: React.ReactNode;
}

/** Hides text visually but keeps it for screen readers. */
export declare function SrOnly(props: SrOnlyProps): React.JSX.Element;
