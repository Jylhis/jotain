import React from "react";
import { Icon } from "../Icon/Icon.jsx";
import { useBackdropDismiss, useDialogSync } from "./dismiss.js";
import { useMergedRef } from "./focus.js";

const FIELDS = "input:not([type=hidden]):not([disabled]), textarea:not([disabled]), select:not([disabled])";

const NOT_TEXT = /^(button|submit|reset|image)$/;
const isTextEntry = (el) =>
  el instanceof Element && el.tagName === "INPUT" && !NOT_TEXT.test(el.type);

// A form field in the body, else the safe action: Cancel (the first button)
// when the confirm is destructive, otherwise the primary or last button.
function focusTarget(dlg, initialFocus, destructive) {
  if (initialFocus) return dlg.querySelector(initialFocus);
  const field = dlg.querySelector(".ds-modal__body").querySelector(FIELDS);
  if (field) return field;
  const buttons = dlg.querySelectorAll(".ds-modal__actions button:not([disabled])");
  if (!buttons.length) return null;
  if (destructive) {
    // The danger key never takes the opening focus, also when it is the first or only action.
    const safe = [...buttons].find((b) => !b.classList.contains("ds-btn--danger"));
    return safe || dlg.querySelector(".ds-modal__close");
  }
  return dlg.querySelector(".ds-modal__actions .ds-btn--primary") || buttons[buttons.length - 1];
}

// forwardRef, since React 18 does not pass ref as a prop.
export const Modal = React.forwardRef(function Modal({
  open,
  onClose,
  title,
  actions,
  closeOnBackdrop = false,
  initialFocus,
  destructive = false,
  closeLabel = "close",
  className,
  onKeyDownCapture: consumerCapture,
  children,
  ...rest
}, outerRef) {
  const ref = React.useRef(null);
  const setRef = useMergedRef(ref, outerRef);
  const titleId = React.useId();

  // Sync the `open` prop to the native <dialog>. showModal() gives us the
  // focus trap, ESC handling, and inert backdrop for free: no library. The
  // native 'close' event (ESC, the close button, backdrop dismissal) calls
  // onClose while `open` is true; if the parent keeps `open` true, the dialog
  // opens again.
  const handleClose = useDialogSync(ref, open, onClose, (dlg) => {
    const target = focusTarget(dlg, initialFocus, destructive);
    if (target) target.focus();
  });

  // A destructive dialog must not confirm from a body field: Enter there
  // would submit the form the actions belong to. Capture phase, so a child
  // that stops propagation cannot bypass it.
  const onKeyDownCapture = (e) => {
    if (consumerCapture) consumerCapture(e);
    if (destructive && e.key === "Enter" && isTextEntry(e.target)) e.preventDefault();
  };

  // Opt-in light dismiss. closedby="any" is the native switch; the pointer
  // test in dismiss.js covers browsers without it.
  const dismiss = useBackdropDismiss(ref, closeOnBackdrop);

  return (
    <dialog
      ref={setRef}
      className={"ds-modal" + (className ? " " + className : "")}
      aria-labelledby={titleId}
      onClose={handleClose}
      onKeyDownCapture={onKeyDownCapture}
      {...dismiss}
      closedby={closeOnBackdrop ? "any" : "closerequest"}
      {...rest}
    >
      <div className="ds-modal__head">
        <h2 className="ds-modal__title" id={titleId}>
          {title}
        </h2>
        <button
          type="button"
          className="ds-btn ds-btn--icon ds-modal__close"
          aria-label={closeLabel}
          onClick={() => ref.current && ref.current.close()}
        >
          <Icon name="close" />
        </button>
      </div>
      <div className="ds-modal__body">{children}</div>
      {actions ? <div className="ds-modal__actions">{actions}</div> : null}
    </dialog>
  );
});
