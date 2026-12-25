import * as React from "react";

export interface RailItem {
  /** id of the section; the link is #id */
  id: string;
  /** Mono numeral; defaults to the position from "01" */
  number?: string;
  label: React.ReactNode;
}

export interface RailProps
  extends React.HTMLAttributes<HTMLElement> {
  items?: RailItem[];
  /** id of the section being read; that link gets aria-current="location" */
  activeId?: string;
  /** Reading progress, 0 to 1; set as --p */
  progress?: number;
  /** Accessible name of the nav landmark; default "On this page" */
  label?: string;
  /** SPA navigation hook: called instead of following the #id link; not for modified or non-primary clicks */
  onNavigate?: (id: string, item: RailItem, e: React.MouseEvent) => void;
}

/**
 * The margin table of contents: a narrow numeral list with a progress fill
 * that widens to show labels; a bottom strip below md. Pure: see useScrollSpy.
 */
export declare function Rail(props: RailProps): React.JSX.Element;

/** Tracks the section being read and the page progress; offset is the viewport fraction. */
export declare function useScrollSpy(
  ids: string[],
  options?: { offset?: number },
): { activeId: string | undefined; progress: number };
