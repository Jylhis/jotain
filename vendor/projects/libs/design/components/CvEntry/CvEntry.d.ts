import * as React from "react";

export interface CvEntryProps
  extends Omit<React.HTMLAttributes<HTMLElement>, "role"> {
  role: string;
  company?: string;
  /** Makes the company name a link */
  companyHref?: string;
  /** "2025" or "2025-05" — drives both the displayed range and the duration */
  start?: string;
  /** "2025-05", or "present" for an ongoing role; the same as leaving it out */
  end?: string | "present";
  /** Pre-formatted range, e.g. "May 2025 to present". Overrides start/end and suppresses the duration. */
  date?: string;
  /** e.g. "Zürich" */
  location?: string;
  /** Show the computed duration ("2y 4m") next to the range. Default true. A range with a bare year has no duration. */
  showDuration?: boolean;
  /** One-line summary, in the body face */
  description?: string;
  /** Achievements, rendered as a real list */
  highlights?: React.ReactNode[];
  /** The date an ongoing role runs to, for the duration; default the current date */
  now?: Date | string | number;
  /** The twelve month names, January first; default "Jan" to "Dec" */
  monthNames?: string[];
  /** The word between the two dates; default "to" */
  toLabel?: string;
  /** The word for an ongoing role; default "present" */
  presentLabel?: string;
  /** Turns whole years and the rest of the months into the duration; default "2y 4m" */
  formatDuration?: (years: number, months: number) => string;
  /** Heading level for the role, so entries nest correctly in a page outline. Default 3. */
  headingLevel?: 1 | 2 | 3 | 4 | 5 | 6;
}

/** One role on a CV — semantic article + heading + list, with the date range right-aligned. */
export declare function CvEntry(props: CvEntryProps): React.JSX.Element;
