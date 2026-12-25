import React from "react";
import { Icon } from "../Icon/Icon.jsx";

const TOAST_ICONS = { info: "info", ok: "check", warn: "warning", err: "error" };
const TOAST_WORDS = { info: "note", ok: "done", warn: "warning", err: "failed" };

// ToastStack is the persistent live region (a log announces additions only); a Toast inside it,
// err included, adds no role of its own, so an added toast is announced once. A Toast alone
// keeps its own role.
const InStack = React.createContext(false);

export function Toast({
  kind = "info",
  children,
  onDismiss,
  kindLabel,
  dismissLabel = "dismiss",
  action,
}) {
  // A toast reports and may offer one undo; it never asks a question. A decision is a Modal.
  const safe = TOAST_ICONS[kind] ? kind : "info";
  const inStack = React.useContext(InStack);
  let live = {};
  if (!inStack) live = safe === "err" ? { role: "alert" } : { role: "status", "aria-live": "polite" };
  return (
    <div className={"ds-toast ds-toast--" + safe} {...live}>
      <span className="ds-toast__glyph" aria-hidden="true">
        <Icon name={TOAST_ICONS[safe]} />
      </span>
      <span className="ds-toast__word">{kindLabel ?? TOAST_WORDS[safe]}</span>
      <span className="ds-toast__body">{children}</span>
      {action ? (
        <button type="button" className="ds-toast__action" onClick={action.onClick}>
          {action.label}
        </button>
      ) : null}
      {onDismiss ? (
        <button
          type="button"
          className="ds-toast__dismiss"
          onClick={onDismiss}
          aria-label={dismissLabel}
        >
          <Icon name="close" />
        </button>
      ) : null}
    </div>
  );
}

// The stack is a manual popover, so it sits in the top layer above an open Modal or Drawer
// (a z-index cannot order the top layer). Any toast added to its DOM, a replaced key or one inside
// a fragment included, re-opens it, which moves it above any
// dialog opened since. A modal dialog makes the page behind it inert, so a toast shown over one
// is readable but its Undo is not clickable until the dialog closes.
export function ToastStack({ children, position = "bottom" }) {
  const ref = React.useRef(null);
  React.useEffect(() => {
    const el = ref.current;
    if (!el || typeof el.showPopover !== "function") return;
    const raise = () => {
      if (el.matches(":popover-open")) el.hidePopover();
      el.showPopover();
    };
    raise();
    const isToast = (n) => n.nodeType === 1 && (n.matches(".ds-toast") || n.querySelector(".ds-toast"));
    const watch = new MutationObserver((records) => {
      if (records.some((r) => [...r.addedNodes].some(isToast))) raise();
    });
    watch.observe(el, { childList: true, subtree: true });
    return () => {
      watch.disconnect();
      if (typeof el.hidePopover === "function" && el.matches(":popover-open")) el.hidePopover();
    };
  }, []);
  return (
    <div
      ref={ref}
      popover="manual"
      className={"ds-toast-stack ds-toast-stack--" + position}
      role="log"
      aria-live="polite"
    >
      <InStack.Provider value={true}>{children}</InStack.Provider>
    </div>
  );
}
