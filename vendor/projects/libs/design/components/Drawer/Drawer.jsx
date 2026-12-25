import React from "react";
import { Icon } from "../Icon/Icon.jsx";
import { useBackdropDismiss, useDialogSync } from "../Modal/dismiss.js";

export function Drawer({ open, onClose, title, side = "end", actions, closeLabel = "close", className, children, ...rest }) {
  // A Modal that docks to an edge: same native <dialog>, same focus trap,
  // Escape and backdrop. It slides in (translate only). "bottom" is the sheet
  // phones expect; side drawers take the full width below the sm breakpoint.
  const ref = React.useRef(null);
  const titleId = React.useId();
  // If the parent keeps `open` true after onClose, the drawer opens again.
  const handleClose = useDialogSync(ref, open, onClose);
  // A press and click on the backdrop close it: native closedby="any", or the
  // pointer test in dismiss.js where the browser lacks it.
  const dismiss = useBackdropDismiss(ref, true);
  return (
    <dialog
      ref={ref}
      className={"ds-drawer ds-drawer--" + side + (className ? " " + className : "")}
      aria-labelledby={titleId}
      onClose={handleClose}
      {...dismiss}
      closedby="any"
      {...rest}
    >
      <div className="ds-drawer__panel">
        <div className="ds-drawer__head">
          <h2 className="ds-drawer__title" id={titleId}>
            {title}
          </h2>
          <button
            type="button"
            className="ds-drawer__close"
            aria-label={closeLabel}
            onClick={() => ref.current && ref.current.close()}
          >
            <Icon name="close" />
          </button>
        </div>
        <div className="ds-drawer__body">{children}</div>
        {actions ? <div className="ds-drawer__actions">{actions}</div> : null}
      </div>
    </dialog>
  );
}
