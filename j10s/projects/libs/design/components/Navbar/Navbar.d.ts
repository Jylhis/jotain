import * as React from "react";
import type { BreadcrumbItem } from "../Breadcrumb/Breadcrumb";

export interface NavbarLink {
  href: string;
  label: React.ReactNode;
  /** Column numeral of the "columns" variant, e.g. "01"; defaults to the position */
  number?: string;
}

export interface NavbarProps extends React.HTMLAttributes<HTMLElement> {
  /** Left slot, usually the Mark */
  brand?: React.ReactNode;
  links?: NavbarLink[];
  /** href of the page being shown; that link gets aria-current="page" */
  current?: string;
  /** Right slot: search trigger, mode toggle */
  actions?: React.ReactNode;
  /** Accessible name of the nav landmark */
  label?: string;
  /** Text of the small-screen menu toggle; default "menu" */
  menuLabel?: string;
  /**
   * "columns" is the numbered-columns header (brand, numbered columns, actions). Below 53.75em
   * the columns and the breadcrumb hide: the page must put an IndexButton in `actions` and
   * keep plain links in its footer.
   */
  variant?: "columns";
  /** columns: site name beside the brand */
  name?: React.ReactNode;
  /** columns: small role line under the name */
  tagline?: React.ReactNode;
  /** columns: short bar; the columns give way to the breadcrumb slot */
  compact?: boolean;
  /** columns + compact: Breadcrumb items, or any node for the slot */
  breadcrumb?: BreadcrumbItem[] | React.ReactNode;
}

/**
 * Site header: brand, primary links, actions. Below 40em the links fold into
 * a "menu" disclosure that Escape or a press outside closes. variant="columns"
 * shows numbered columns instead (below 53.75em only brand and actions).
 */
export declare function Navbar(props: NavbarProps): React.JSX.Element;
