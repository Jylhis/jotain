import * as React from "react";

export interface AccordionItem {
  /** React key; defaults to a string title, else the index */
  id?: string;
  title: React.ReactNode;
  /** Mono reading at the end of the row (count, date) */
  meta?: React.ReactNode;
  content: React.ReactNode;
  /** Open on first render */
  open?: boolean;
}

export interface AccordionProps extends React.HTMLAttributes<HTMLDivElement> {
  items: AccordionItem[];
  /** Opening one closes the others */
  exclusive?: boolean;
}

/** Stacked disclosures on native <details>. Good for FAQs and long settings on small screens. */
export declare function Accordion(props: AccordionProps): React.JSX.Element;
