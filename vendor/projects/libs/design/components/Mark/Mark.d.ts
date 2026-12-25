import * as React from "react";

export interface MarkProps
  extends React.HTMLAttributes<HTMLSpanElement> {
  /** Mark text; defaults to "jy" */
  children?: React.ReactNode;
}

/**
 * Personal brand mark: "jy" in Plex Mono plus the chevron-right icon in the
 * primary colour (Plex Mono has no ❯ glyph). Once per surface; the font size
 * is clamped to 56px. The text "jy" is its accessible name.
 */
export declare function Mark(props: MarkProps): React.JSX.Element;
