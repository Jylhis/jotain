import React from "react";
import { boxText } from "../Button/box-text.jsx";
import { Icon } from "../Icon/Icon.jsx";
import { useFocusHandoff } from "../Modal/focus.js";

const TOAST_ICONS = { info: "info", ok: "check", warn: "warning", err: "error" };
const TOAST_WORDS = { info: "note", ok: "done", warn: "warning", err: "error" };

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
  className,
  ...rest
}) {
  // A toast reports and may offer one undo; it never asks a question. A decision is a Modal.
  const safe = TOAST_ICONS[kind] ? kind : "info";
  const inStack = React.useContext(InStack);
  const ref = React.useRef(null);
  const onFocus = useFocusHandoff(ref, ".ds-toast");
  let live = {};
  if (!inStack) live = safe === "err" ? { role: "alert" } : { role: "status", "aria-live": "polite" };
  return (
    <div
      onFocus={onFocus}
      {...live}
      {...rest}
      ref={ref}
      className={"ds-toast ds-toast--" + safe + (className ? " " + className : "")}
    >
      <span className="ds-toast__glyph" aria-hidden="true">
        <Icon name={TOAST_ICONS[safe]} />
      </span>
      <span className="ds-toast__word">{kindLabel ?? TOAST_WORDS[safe]}</span>
      <span className="ds-toast__body">{children}</span>
      {action ? (
        <button type="button" className="ds-toast__action" onClick={action.onClick}>
          {boxText(action.label)}
        </button>
      ) : null}
      {onDismiss ? (
        <button
          type="button"
          className="ds-btn ds-btn--icon ds-toast__dismiss"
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
export function ToastStack({ children, position = "bottom", className, ...rest }) {
  const ref = React.useRef(null);
  React.useEffect(() => {
    const el = ref.current;
    if (!el || typeof el.showPopover !== "function") return;
    const raise = () => {
      if (el.matches(":popover-open")) el.hidePopover();
      el.showPopover();
      // A stack taller than the window scrolls: keep the newest toast in view.
      // The top stack is a reversed column, whose scroll offsets run negative.
      el.scrollTop = position === "top" ? -el.scrollHeight : el.scrollHeight;
    };
    const toastsIn = (n) =>
      n.nodeType !== 1 ? [] : n.matches(".ds-toast") ? [n] : [...n.querySelectorAll(".ds-toast")];
    // Showing the stack again restarts the entry of every toast in it: only `data-new` ones
    // have an entry (components.css), so the older ones stay where they are.
    const enter = (added) => {
      for (const t of el.querySelectorAll(".ds-toast[data-new]")) delete t.dataset.new;
      for (const t of added) t.dataset.new = "";
      raise();
    };
    enter(toastsIn(el));
    const watch = new MutationObserver((records) => {
      const added = records.flatMap((r) => [...r.addedNodes].flatMap(toastsIn));
      if (added.length) enter(added);
    });
    watch.observe(el, { childList: true, subtree: true });
    return () => {
      watch.disconnect();
      if (typeof el.hidePopover === "function" && el.matches(":popover-open")) el.hidePopover();
    };
  }, [position]);
  return (
    <div
      role="log"
      aria-live="polite"
      {...rest}
      ref={ref}
      popover="manual"
      className={"ds-toast-stack ds-toast-stack--" + position + (className ? " " + className : "")}
    >
      <InStack.Provider value={true}>{children}</InStack.Provider>
    </div>
  );
}
