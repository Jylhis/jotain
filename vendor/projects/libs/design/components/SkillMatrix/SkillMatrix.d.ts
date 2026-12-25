import * as React from "react";

export interface SkillGroup {
  /** e.g. "languages" */
  label: string;
  items: string[];
}

export interface SkillMatrixProps
  extends React.HTMLAttributes<HTMLDListElement> {
  /** Either an ordered list of groups, or an object like { languages: ["go","rust"] } */
  groups: SkillGroup[] | Record<string, string[]>;
}

/** A CV's skills block — key/value rows, keys in the label colour, values in ink. */
export declare function SkillMatrix(props: SkillMatrixProps): React.JSX.Element;
