import * as React from "react";

export interface DrawerProps extends Omit<React.DialogHTMLAttributes<HTMLDialogElement>, "title"> {
  ref?: React.Ref<HTMLDialogElement>;
  open: boolean;
  /** Called after Escape, the close button or a backdrop click; the parent sets open=false, or the drawer opens again */
  onClose?: () => void;
  title: React.ReactNode;
  /** Edge it docks to; "bottom" is a sheet */
  side?: "start" | "end" | "bottom";
  /** Buttons pinned to the bottom of the panel */
  actions?: React.ReactNode;
  /** Accessible name of the close button; default "close" */
  closeLabel?: string;
  children?: React.ReactNode;
}

/** A modal panel docked to an edge, on native <dialog>. Filters, settings, mobile navigation. */
export declare function Drawer(props: DrawerProps): React.JSX.Element;
