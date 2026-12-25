import * as React from "react";

/** The 35 icon names. */
export type IconName =
  | "archive"
  | "arrow-right"
  | "arrow-up-right"
  | "battery"
  | "bell"
  | "bluetooth"
  | "briefcase"
  | "check"
  | "chevron-right"
  | "clock"
  | "close"
  | "cloud"
  | "code"
  | "copy"
  | "cpu"
  | "download"
  | "drive-restore"
  | "error"
  | "file-text"
  | "gauge"
  | "grid"
  | "info"
  | "mail"
  | "menu"
  | "message-question"
  | "moon"
  | "mute"
  | "rss"
  | "search"
  | "sliders"
  | "sun"
  | "terminal"
  | "volume"
  | "warning"
  | "wifi";

export interface IconProps extends Omit<React.SVGAttributes<SVGSVGElement>, "name"> {
  /** Which icon to draw */
  name: IconName;
  /** Square size in px or any CSS length; defaults to 1.25em through .ds-icon */
  size?: number | string;
  /** Accessible name; without it the icon is decorative (aria-hidden) */
  label?: string;
  /** Extra class names */
  className?: string;
}

/** Stroked icon: 24px grid, 1.75 stroke, square caps, takes the text colour. A numeric size below 21 widens the stroke so it renders at 1.5px at least. */
export declare function Icon(props: IconProps): React.JSX.Element | null;
