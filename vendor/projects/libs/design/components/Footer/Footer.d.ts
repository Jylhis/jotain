import * as React from "react";

export interface FooterProps extends React.HTMLAttributes<HTMLElement> {
  /** Sign-off text after the mark, e.g. a name */
  name?: React.ReactNode;
  /** Right-hand links, e.g. rss · source */
  children?: React.ReactNode;
}

/** Page footer: a 2px rule, then one mono line with the mark sign-off on the left and links on the right. The mark appears once per surface. */
export declare function Footer(props: FooterProps): React.JSX.Element;
