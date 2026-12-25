import * as React from "react";

export interface PlateProps
  extends React.HTMLAttributes<HTMLDivElement> {
  /** Left label in the head strip, lowercase mono */
  corner?: React.ReactNode;
  /** Right label in the head strip */
  cornerRight?: React.ReactNode;
  /** Caption under the body; omit to hide it */
  scale?: React.ReactNode;
  children?: React.ReactNode;
}

/** A framed panel: a hairline box with an lowercase mono label strip and an optional caption. */
export declare function Plate(props: PlateProps): React.JSX.Element;
