import * as React from "react";

export interface FigureProps extends React.HTMLAttributes<HTMLElement> {
  /** Mono caption label in the label colour, e.g. "Fig. 2" */
  label?: React.ReactNode;
  /** Caption number: a number renders "Fig. N." in `.ds-figure__n`; a node renders as given */
  number?: number | React.ReactNode;
  /** Caption sentence: say what to see, not what it is */
  caption?: React.ReactNode;
  /** Track inside a `Reading` grid: the margin, measure + margin, or rail to the edge */
  width?: "margin" | "wide" | "full";
  /** The image, chart or diagram */
  children?: React.ReactNode;
}

/** An image, chart or diagram in a hairline frame with a figcaption below. */
export declare function Figure(props: FigureProps): React.JSX.Element;

export interface SidenoteProps extends React.HTMLAttributes<HTMLElement> {
  /** Shown as an italic numeral in the label colour before the note, and as `data-n` */
  number?: number | string;
  /** Element to render; a span by default, so a note is valid inside a paragraph */
  as?: React.ElementType;
  children?: React.ReactNode;
}

/** Sidenote: floats into the margin on wide screens, an inline ruled block below 53.75em. */
export declare function Sidenote(props: SidenoteProps): React.JSX.Element;

export interface SidenoteRefProps extends React.HTMLAttributes<HTMLElement> {
  /** The note's number */
  number?: number | string;
  /** Optional link target, usually the note's id */
  href?: string;
}

/** Superscript reference in the text that cites a `Sidenote`. */
export declare function SidenoteRef(props: SidenoteRefProps): React.JSX.Element;
