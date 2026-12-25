import * as React from "react";

export interface CardProps extends Omit<React.HTMLAttributes<HTMLElement>, "title"> {
  /** Heading of the card */
  title?: React.ReactNode;
  /** Mono line under the title: date, kind, count */
  meta?: React.ReactNode;
  /** Makes the whole card one link, through its title */
  href?: string;
  /** Actions or tags along the bottom; they stay clickable over a linked card */
  footer?: React.ReactNode;
  children?: React.ReactNode;
  /** Heading level of the title, so it nests in the page outline; default 3 */
  headingLevel?: 2 | 3 | 4 | 5 | 6;
  /** Element to render, default "article" */
  as?: "article" | "section" | "div" | "li";
}

/**
 * A generic content card (.ds-card.ds-card--box): one ground step up, hairline, 2px corner,
 * no shadow. Lay cards out with Grid.
 */
export declare function Card(props: CardProps): React.JSX.Element;
