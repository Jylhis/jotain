import * as React from "react";

export interface MenuItem {
  label?: React.ReactNode;
  /** Run when chosen; the menu closes first */
  onSelect?: () => void;
  /** Navigate instead of running an action */
  href?: string;
  /** Shortcut hint shown at the end of the row */
  kbd?: string;
  /** Irreversible action: destructive colour, and it should still ask through a Modal */
  destructive?: boolean;
  disabled?: boolean;
  /** Render a hairline instead of an item */
  separator?: boolean;
}

export interface MenuProps {
  /** Content of the trigger button */
  trigger: React.ReactNode;
  /** Accessible name of the menu */
  label: string;
  items: MenuItem[];
  align?: "start" | "end";
}

/**
 * An action menu on Popover: arrow keys, Home/End, typeahead, Escape and Tab
 * close, focus back to the trigger. ArrowDown/ArrowUp on the trigger open it.
 * A bottom sheet on phones. Items run most used first; destructive items sit
 * last after a separator and carry no kbd hint (Rename, Duplicate, separator, Delete).
 */
export declare function Menu(props: MenuProps): React.JSX.Element;
