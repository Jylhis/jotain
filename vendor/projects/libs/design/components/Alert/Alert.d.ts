import * as React from "react";

export interface AlertProps
  extends Omit<React.HTMLAttributes<HTMLDivElement>, "title"> {
  /** Status kind — each pairs a color with an Icon, so color is never the only signal */
  kind?: "info" | "ok" | "warn" | "err";
  /** The status word, always shown before the title; defaults to info, success, warning or error by kind */
  kindLabel?: string;
  /** Follows the status word in the head: "warning: disk almost full" */
  title?: string;
  children?: React.ReactNode;
  /** Buttons under the message, e.g. a ghost Button "retry" or a link Button "details" */
  actions?: React.ReactNode;
  /** Shows a ✕ in the head; called when the reader dismisses the alert */
  onDismiss?: () => void;
  /** Word before the title (or the status word) in the dismiss button's accessible name; default "dismiss" */
  dismissLabel?: string;
}

/** Status alert — surface and hairline panel, lowercase mono head with Icon,
 * optional actions row and dismiss. */
export declare function Alert(props: AlertProps): React.JSX.Element;
