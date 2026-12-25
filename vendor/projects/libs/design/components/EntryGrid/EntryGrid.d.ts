import * as React from "react";
import type { IconName } from "../Icon/Icon";

export interface EntryGridItem {
  /** An icon of the stroked set; decorative, the label names the entry */
  icon: IconName;
  label: React.ReactNode;
  href?: string;
  /** Small count in the corner */
  badge?: React.ReactNode;
}

export interface EntryGridProps
  extends React.HTMLAttributes<HTMLUListElement> {
  items?: EntryGridItem[];
  columns?: number;
}

/** Icon-and-label launcher grid. Targets hold the density scope's touch floor. */
export declare function EntryGrid(props: EntryGridProps): React.JSX.Element;
