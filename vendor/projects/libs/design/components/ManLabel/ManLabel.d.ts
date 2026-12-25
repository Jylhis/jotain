import * as React from "react";

export interface ManLabelProps
  extends React.HTMLAttributes<HTMLSpanElement> {
  /** Page name — lowercased automatically, e.g. "Notes" → notes(7) */
  title?: string;
  /** Man-page section, e.g. 7 or "3p" */
  section?: number | string;
}

/** Man-page style header label — name(section), lowercase mono (.ds-man-label). */
export declare function ManLabel(props: ManLabelProps): React.JSX.Element;
