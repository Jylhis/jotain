import * as React from "react";

export interface ModalProps extends Omit<React.DialogHTMLAttributes<HTMLDialogElement>, "title"> {
  ref?: React.Ref<HTMLDialogElement>;
  /** controlled visibility — true calls the native dialog.showModal() */
  open: boolean;
  /** fires on ESC, the close button, or backdrop dismissal; the parent sets open=false, or the dialog opens again */
  onClose?: () => void;
  /** dialog title; wired as the accessible name via aria-labelledby */
  title: React.ReactNode;
  /** footer actions (buttons), right-aligned; omit for a message-only dialog */
  actions?: React.ReactNode;
  /** a click outside the dialog closes it (light dismiss); default false, since a modal asks for a decision */
  closeOnBackdrop?: boolean;
  /** CSS selector of the control that takes focus on open; default is the first form field in the body, else the safe action */
  initialFocus?: string;
  /** the confirming action is destructive: focus opens on Cancel (the first action button) instead of the confirm, unless a body field exists (it takes precedence) or initialFocus is set; Enter in any text field of the body is blocked, so it never submits implicitly */
  destructive?: boolean;
  /** accessible name of the close button; default "close" */
  closeLabel?: string;
  children?: React.ReactNode;
}

/** Modal dialog on the native <dialog> element — focus trap, ESC, and inert backdrop come from the platform, not a dependency. Raised surface, hairline and the float shadow over a scrim; Escape closes it, and closeOnBackdrop adds light dismiss. */
export declare function Modal(props: ModalProps): React.JSX.Element;
