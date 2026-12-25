import * as React from "react";

export interface IndexItem {
  href: string;
  /** Mono numeral; defaults to the position from "00" */
  number?: string;
  title: React.ReactNode;
  /** Right-aligned mono meta, e.g. a date or a count */
  meta?: React.ReactNode;
  /** The row of the page being shown; gets aria-current="page" */
  current?: boolean;
}

export interface IndexPanelProps
  extends Omit<React.DialogHTMLAttributes<HTMLDialogElement>, "onClose"> {
  ref?: React.Ref<HTMLDialogElement>;
  open: boolean;
  /** Called after Escape, the close button or a backdrop click; the parent sets open=false, or the panel opens again */
  onClose?: () => void;
  items?: IndexItem[];
  /** Pinned under the list: the theme Segmented, a key hint */
  footer?: React.ReactNode;
  /** Accessible name of the dialog; default "Index" */
  label?: string;
  /** Accessible name of the close button; default "close" */
  closeLabel?: string;
  /** Called with the row's href on a plain click on a row, before the panel closes, never for a modified or non-primary one; preventDefault for SPA routing */
  onNavigate?: (href: string, item: IndexItem, event: React.MouseEvent<HTMLAnchorElement>) => void;
  /** Added to the dialog's own classes */
  className?: string;
}

/**
 * A ruled full-width index overlay under the header, on native <dialog>.
 * Escape closes; ArrowUp/ArrowDown move between rows, Home/End jump.
 */
export declare function IndexPanel(props: IndexPanelProps): React.JSX.Element;

export interface IndexButtonProps extends React.ButtonHTMLAttributes<HTMLButtonElement> {
  open?: boolean;
  /** id of the IndexPanel */
  controls?: string;
  /** Key hint shown as <kbd>; default "i", false-y hides it */
  hint?: string;
  /** Added to the button's own classes */
  className?: string;
}

/** The button that opens the IndexPanel: aria-expanded, aria-controls, a key hint. */
export declare function IndexButton(props: IndexButtonProps): React.JSX.Element;

/** Binds the bare "i" key to onTrigger; fields (also in a shadow tree), typeahead widgets, repeats, IME composition and an open overlay are ignored. */
export declare function useIndexHotkey(
  onTrigger: () => void,
  options?: { key?: string; enabled?: boolean },
): void;

/** True for input, textarea, select and contenteditable elements. */
export declare function isTypingTarget(el: EventTarget | null): boolean;
