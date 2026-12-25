import * as React from "react";

export interface ResultProps
  extends Omit<React.HTMLAttributes<HTMLDivElement>, "title"> {
  kind?: "ok" | "err" | "warn" | "info";
  /** The status word above the title; defaults to success, error, warning or note by kind */
  kindLabel?: string;
  /** errno-style code, e.g. E404; follows the status word */
  code?: string;
  title?: React.ReactNode;
  children?: React.ReactNode;
  action?: React.ReactNode;
}

/** Whole-page outcome: status word and code, fact, pointer. Larger than an Alert and terminal to a flow. */
export declare function Result(props: ResultProps): React.JSX.Element;
