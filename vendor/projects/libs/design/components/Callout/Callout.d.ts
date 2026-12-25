import * as React from "react";

export interface CalloutProps {
  /** Mono lowercase label, e.g. "colophon". No default: without it no heading renders */
  label?: string;
  /** List items, each rendered with a rule-coloured "›" marker */
  items?: React.ReactNode[];
  /** Free-form body used when `items` is not given */
  children?: React.ReactNode;
  /** Heading level for the label — set to place it correctly in the document
   *  outline (avoid skipping levels). Defaults to 3. */
  headingLevel?: 2 | 3 | 4 | 5 | 6;
  /** Extra attributes (id, className …) are passed to the root element */
  [attr: string]: unknown;
}

/** Flat `// note` callout: a rule border and a lowercase mono label. */
export declare function Callout(props: CalloutProps): React.JSX.Element;
