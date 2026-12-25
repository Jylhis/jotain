import React from "react";
import { giveFocusBack } from "./focus.js";
// Light dismiss for a modal <dialog>, shared by Modal and Drawer. Native
// closedby="any" does it right; this is the fallback for browsers without it.
// A click on the backdrop lands on the <dialog> itself, outside its box.

const onBackdrop = (dlg, e) => {
  if (!dlg || e.target !== dlg) return false;
  const r = dlg.getBoundingClientRect();
  const x = e.clientX;
  const y = e.clientY;
  return x < r.left || x > r.right || y < r.top || y > r.bottom;
};

export const nativeClosedBy = () =>
  typeof HTMLDialogElement !== "undefined" && "closedBy" in HTMLDialogElement.prototype;

// Event props for the <dialog>. Both the press and the click must land on the
// backdrop, so a text selection dragged out of the panel does not close it.
export function useBackdropDismiss(ref, enabled) {
  const pressed = React.useRef(false);
  if (!enabled || nativeClosedBy()) return {};
  return {
    onPointerDown: (e) => {
      pressed.current = onBackdrop(ref.current, e);
    },
    onClick: (e) => {
      const hit = pressed.current && onBackdrop(ref.current, e);
      pressed.current = false;
      if (hit) ref.current.close();
    },
  };
}

// Keeps a native <dialog> in step with the controlled `open` prop. The native
// 'close' event (Escape, the close button, a backdrop press) calls onClose
// while `open` is true. If the parent leaves `open` true, the dialog opens
// again, so the prop and the dialog never disagree. The event that follows a
// close() made here is ignored, even when it arrives after a reopen. `onShown` runs after each
// showModal(). Unmounting an open dialog closes it and returns focus to the opener.
export function useDialogSync(ref, open, onClose, onShown) {
  const [again, setAgain] = React.useState(0);
  const shown = React.useRef(onShown);
  shown.current = onShown;
  const quiet = React.useRef(false);
  const opener = React.useRef(null);
  // A dialog that unmounts while open never gets close(), so the browser does not give focus
  // back. Close it here and return focus to the element that had it before it opened.
  React.useLayoutEffect(() => {
    const dlg = ref.current;
    return () => {
      if (!dlg || !dlg.open) return;
      quiet.current = true;
      dlg.close();
      const back = opener.current;
      // After React detaches the dialog, so removing its focused child cannot blur the opener.
      // A view that moved focus in the same commit keeps it: restore only from the dialog or body.
      queueMicrotask(() => {
        const now = document.activeElement;
        if (now && now !== document.body && !dlg.contains(now)) return;
        giveFocusBack(back);
      });
    };
  }, [ref]);
  React.useEffect(() => {
    const dlg = ref.current;
    if (!dlg) return;
    if (open && !dlg.open) {
      opener.current = document.activeElement;
      dlg.showModal();
      if (shown.current) shown.current(dlg);
    } else if (!open && dlg.open) {
      quiet.current = true;
      dlg.close();
      restore();
    }
  }, [ref, open, again]);
  // The browser returns focus on close(), except to an opener that is hidden by now.
  const restore = () => {
    const now = document.activeElement;
    if (!now || now === document.body) giveFocusBack(opener.current);
  };
  return () => {
    if (quiet.current) {
      quiet.current = false;
      return;
    }
    restore();
    if (!open) return;
    if (onClose) onClose();
    setAgain((n) => n + 1);
  };
}
