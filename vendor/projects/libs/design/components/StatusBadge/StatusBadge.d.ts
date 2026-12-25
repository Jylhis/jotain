import * as React from "react";

export interface StatusBadgeProps
  extends React.HTMLAttributes<HTMLSpanElement> {
  /** Project lifecycle state. Colors come from status tokens; each state renders an aria-hidden Icon before the lowercase word. A badge marks an exception, never the normal state; without a status nothing renders, and an unknown one gets the info icon. */
  status?: "active" | "archived" | "experimental" | "contributed";
  /** Custom label; defaults to the status name */
  children?: React.ReactNode;
}

/** Project-status badge: small Icon and lowercase mono word, status colour on both. Renders nothing without a status. */
export declare function StatusBadge(props: StatusBadgeProps): React.JSX.Element | null;
