import * as React from "react";

export interface ReadingProps extends React.HTMLAttributes<HTMLElement> {
  /** Element to render, default div */
  as?: React.ElementType;
  children?: React.ReactNode;
}

/** Page grid: rail | measure | margin. Children sit in the measure. Put running text with a Sidenote in one element, so a long note leaves no gap under its paragraph. Below 53.75em one column. On a pointer that cannot hover the rail column opens only beside a Rail: nest it, or add the class ds-reading--rail. */
export declare function Reading(props: ReadingProps): React.JSX.Element;

/** A block placed in the margin track beside the text; inline in the column below 53.75em. */
export declare function ReadingMargin(props: ReadingProps): React.JSX.Element;
