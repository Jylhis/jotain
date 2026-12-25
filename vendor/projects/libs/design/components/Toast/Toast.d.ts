import * as React from "react";

export interface ToastProps
  extends React.HTMLAttributes<HTMLDivElement> {
  /** Each kind pairs an Icon and a word with its colour */
  kind?: "info" | "ok" | "warn" | "err";
  children?: React.ReactNode;
  /** Adds a dismiss control; the consumer owns dismissal, the system sets no timer */
  onDismiss?: () => void;
  /** The label before the message; defaults to note, done, warning or error by kind */
  kindLabel?: string;
  /** Accessible name of the dismiss button; default "dismiss" */
  dismissLabel?: string;
  /** One action that undoes what the toast reports. The toast stays until dismissed or acted on. */
  action?: { label: string; onClick: () => void };
}

export interface ToastStackProps
  extends React.HTMLAttributes<HTMLDivElement> {
  children?: React.ReactNode;
  position?: "bottom" | "top";
}

/** Transient report with at most one undo action. It never asks a question — that is a Modal. Floats, so it carries --shadow-float. */
export declare function Toast(props: ToastProps): React.JSX.Element;
/** Fixed container stacking toasts at one screen edge. A manual popover: it sits in the top layer above an open Modal or Drawer, and a new toast moves it back on top. */
export declare function ToastStack(props: ToastStackProps): React.JSX.Element;
