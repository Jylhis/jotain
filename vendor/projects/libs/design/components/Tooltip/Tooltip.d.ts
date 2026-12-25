import * as React from "react";

export interface TooltipProps
  extends Omit<React.HTMLAttributes<HTMLSpanElement>, "content" | "children"> {
  /** Short supplementary text; never the only place a fact lives */
  content: React.ReactNode;
  /** One focusable element: the trigger */
  children: React.ReactElement;
  /** Where the bubble sits; it keeps to the trigger's start edge */
  side?: "top" | "bottom";
}

/**
 * Hover/focus hint for an icon-only or terse control. The bubble sits in the top
 * layer and stays inside the window. It can be hovered; Escape dismisses it wherever focus is, without closing a
 * surrounding Modal.
 */
export declare function Tooltip(props: TooltipProps): React.JSX.Element;
