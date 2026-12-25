import * as React from "react";

export interface LegendItem {
  /** Role name, e.g. "accent" */
  name: string;
  /** CSS color for the swatch or glyph */
  color: string;
  /** Reading printed under the name; defaults to the color */
  value?: string;
  /** Unicode glyph shown instead of a swatch (status rows) */
  glyph?: string;
}

export interface LegendProps
  extends Omit<React.HTMLAttributes<HTMLDivElement>, "title"> {
  title?: React.ReactNode;
  items?: LegendItem[];
  /** Maximum grid columns, default 3; narrow screens get fewer (each column keeps 8rem) */
  columns?: number;
}

/** The map key — palette roles as swatch + name + reading, ruled with hairlines. */
export declare function Legend(props: LegendProps): React.JSX.Element;
