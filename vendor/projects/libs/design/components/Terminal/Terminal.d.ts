import * as React from "react";

export interface TerminalProps
  extends Omit<React.HTMLAttributes<HTMLDivElement>, "title"> {
  /** Title bar text, e.g. "user@host — zsh". Omit for a bare frame. */
  title?: string;
  /** Show the blinking caret (--color-cursor) on a trailing empty prompt line */
  caret?: boolean;
  /** TerminalLine elements, or any pre-styled mono content */
  children?: React.ReactNode;
}

/**
 * Terminal session frame — the codeblock idiom with a title bar and prompt lines. The prompt
 * chevron takes the frame colour (--color-rule) and the directory the label colour; output
 * colours come from the syntax and status tokens, never the primary signal.
 */
export declare function Terminal(props: TerminalProps): React.JSX.Element;

export interface TerminalLineProps
  extends React.HTMLAttributes<HTMLDivElement> {
  /** The command as typed after the ❯ prompt */
  cmd?: string;
  /** Optional prompt context before the chevron, e.g. "~/code/jylhis" */
  cwd?: string;
  /** Output block below the command: plain text or spans in --color-syntax-* or --color-status-* */
  children?: React.ReactNode;
}

/** One prompt line inside a Terminal: frame-coloured ❯ + command, with optional output block. */
export declare function TerminalLine(props: TerminalLineProps): React.JSX.Element;
