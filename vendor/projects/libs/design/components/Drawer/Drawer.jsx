import React from "react";
import { Icon } from "../Icon/Icon.jsx";
import { useBackdropDismiss, useDialogSync } from "../Modal/dismiss.js";
import { useMergedRef } from "../Modal/focus.js";

// forwardRef, since React 18 does not pass ref as a prop.
export const Drawer = React.forwardRef(function Drawer({ open, onClose, title, side = "end", actions, closeLabel = "close", className, children, ...rest }, outerRef) {
  // A Modal that docks to an edge: same native <dialog>, same focus trap,
  // Escape and backdrop. It slides in (translate only). "bottom" is the sheet
  // phones expect; side drawers take the full width below the sm breakpoint.
  const ref = React.useRef(null);
  const setRef = useMergedRef(ref, outerRef);
  const titleId = React.useId();
  // If the parent keeps `open` true after onClose, the drawer opens again.
  const handleClose = useDialogSync(ref, open, onClose, (dlg) => {
    // A panel that scrolls (a short window) takes the browser's opening focus: hand it on.
    if (document.activeElement === dlg.querySelector(".ds-drawer__panel"))
      dlg.querySelector(".ds-drawer__close").focus();
  });
  // A press and click on the backdrop close it: native closedby="any", or the
  // pointer test in dismiss.js where the browser lacks it.
  const dismiss = useBackdropDismiss(ref, true);
  return (
    <dialog
      ref={setRef}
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
            className="ds-btn ds-btn--icon ds-drawer__close"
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
});
