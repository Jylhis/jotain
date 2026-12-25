import * as React from "react";

export interface CardProps extends Omit<React.HTMLAttributes<HTMLElement>, "title"> {
  /** Heading of the card (an h3) */
  title?: React.ReactNode;
  /** Mono line under the title: date, kind, count */
  meta?: React.ReactNode;
  /** Makes the whole card one link, through its title */
  href?: string;
  /** Actions or tags along the bottom; they stay clickable over a linked card */
  footer?: React.ReactNode;
  children?: React.ReactNode;
  /** Element to render, default "article" */
  as?: "article" | "section" | "div" | "li";
}

/**
 * A generic content card (.ds-card.ds-card--box): one ground step up, hairline, 2px corner,
 * no shadow. Lay cards out with Grid.
 */
export declare function Card(props: CardProps): React.JSX.Element;
