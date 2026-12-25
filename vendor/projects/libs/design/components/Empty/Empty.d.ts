import * as React from "react";

export interface EmptyProps
  extends React.HTMLAttributes<HTMLDivElement> {
  /** One plain sentence, such as "Nothing here yet." */
  children?: React.ReactNode;
  /** Optional single control */
  action?: React.ReactNode;
}

/** Empty state as a source comment. Never an illustration, never "check back soon". */
export declare function Empty(props: EmptyProps): React.JSX.Element;
