import * as React from "react";

export interface RowsProps extends React.HTMLAttributes<HTMLUListElement> {
  /** "ledger" adds a 9.5rem mono date column before each row */
  variant?: "ledger";
  children?: React.ReactNode;
}

/** Ruled index list: a top rule, a hairline between rows. */
export declare function Rows(props: RowsProps): React.JSX.Element;

export interface RowProps extends Omit<React.LiHTMLAttributes<HTMLLIElement>, "title"> {
  title: React.ReactNode;
  /** One-line description under the title */
  blurb?: React.ReactNode;
  /** Right-aligned mono text, e.g. a count or a state */
  meta?: React.ReactNode;
  /** Mono date for the ledger column; a Row outside a ledger does not render it */
  date?: React.ReactNode;
  /** Makes the whole row a link with a visible focus state */
  href?: string;
}

/** One row of `Rows`: title, optional blurb, right-aligned mono meta. */
export declare function Row(props: RowProps): React.JSX.Element;
