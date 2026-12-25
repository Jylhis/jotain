import * as React from "react";

export interface CodeBlockProps
  extends React.HTMLAttributes<HTMLDivElement> {
  /** File tab above the block, e.g. "config/devenv.nix" */
  filename?: string;
  /** Accessible name of the scrolling block; defaults to the filename. A named block is a region landmark, an unnamed one a group called "code" */
  label?: string;
  /** Code content — plain text, or spans with a .ds-tok-<role> class: keyword, string,
   * number, function, builtin, type, variable, comment, docstring, tag */
  children?: React.ReactNode;
}

/** Fenced code block with optional filename tab. Syntax colours come from the
 * --color-syntax-* tokens through the .ds-tok-* classes, never the accent. */
export declare function CodeBlock(props: CodeBlockProps): React.JSX.Element;
