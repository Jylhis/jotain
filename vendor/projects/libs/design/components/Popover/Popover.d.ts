import * as React from "react";

export interface PopoverProps {
  /** Content of the trigger button */
  trigger: React.ReactNode;
  /** Accessible name of the panel */
  label: string;
  /** Panel edge that lines up with the trigger */
  align?: "start" | "end";
  /** "dialog" for content panels; Menu passes "menu" */
  role?: "dialog" | "menu";
  /** Called on every open and close; the latest function is used, so it can be inline */
  onOpenChange?: (open: boolean, nodes: { panel: HTMLElement; trigger: HTMLElement }) => void;
  /** Extra attributes for the panel element; a className is added to "ds-popover" */
  panelProps?: React.HTMLAttributes<HTMLDivElement>;
  /** Extra attributes for the trigger button; the native popovertarget opens the panel. A className is added to triggerClassName */
  triggerProps?: React.ButtonHTMLAttributes<HTMLButtonElement>;
  /** Classes of the trigger button, default a ghost Button */
  triggerClassName?: string;
  /**
   * Panel content, or a function of (close, open). When the panel opens, the first element with the
   * `data-autofocus` attribute or the lowercase `autofocus` attribute (on a DOM element) that takes
   * focus gets it; a disabled one is skipped, and a marked wrapper that cannot take focus hands over
   * to its first focusable descendant. React's `autoFocus` prop is not read. Focus already inside
   * the panel is kept.
   */
  children: React.ReactNode | ((close: () => void, open: boolean) => React.ReactNode);
}

/** A non-modal panel on the native popover API: light dismiss, Escape, focus returns. Below 40em it docks as a bottom sheet. */
export declare function Popover(props: PopoverProps): React.JSX.Element;
