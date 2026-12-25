import * as React from "react";

export interface BreadcrumbItem {
  label: string;
  /** Omit on the current page (the last item never links) */
  href?: string;
}

export interface BreadcrumbProps
  extends React.HTMLAttributes<HTMLElement> {
  items?: BreadcrumbItem[];
  /** SPA navigation hook, called instead of following the link; not for modified or non-primary clicks */
  onNavigate?: (href: string, item: BreadcrumbItem, e: React.MouseEvent) => void;
  /** Accessible name of the nav landmark; default "Breadcrumb" */
  label?: string;
}

/** Path breadcrumb: body type, "/" separators, blue links, the current page plain. */
export declare function Breadcrumb(props: BreadcrumbProps): React.JSX.Element;
