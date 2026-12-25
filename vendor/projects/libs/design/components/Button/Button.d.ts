import * as React from "react";

export interface ButtonProps extends React.ButtonHTMLAttributes<HTMLButtonElement> {
  /**
   * primary = the one signal fill, one per page; ghost = raised bevel key (the default);
   * danger = the destructive key; link = text link; search = search trigger with kbd hint;
   * icon = a square key for one Icon, give it an aria-label.
   */
  variant?: "primary" | "ghost" | "danger" | "link" | "search" | "icon";
  /** Shortcut hint shown inside the search variant, e.g. "/" */
  kbdHint?: string;
  /** Sets aria-busy and aria-disabled, ignores clicks and appends a mono ellipsis; the button keeps its focus */
  loading?: boolean;
  children?: React.ReactNode;
}

/** Bevelled button in the body face. Ghost is the default; the primary fill is reserved for the one primary action on a page. */
export declare function Button(props: ButtonProps): React.JSX.Element;
