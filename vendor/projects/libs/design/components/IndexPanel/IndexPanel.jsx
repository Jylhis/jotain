import React from "react";
import { Icon } from "../Icon/Icon.jsx";
import { useBackdropDismiss, useDialogSync } from "../Modal/dismiss.js";
import { useMergedRef } from "../Modal/focus.js";

const ROW = ".ds-index__row";

// True for keys typed into a field: the global hotkey must not steal them.
export function isTypingTarget(el) {
  if (!el || !el.tagName) return false;
  const tag = el.tagName;
  return tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT" || el.isContentEditable === true
    || el.getAttribute("contenteditable") === "" || el.getAttribute("contenteditable") === "true";
}

// An open Modal, Drawer, Popover or Menu owns the keys, except the IndexPanel itself, which the
// same key may close.
const overlayOwnsKeys = () =>
  [...document.querySelectorAll('dialog[open]:not(.ds-index), [popover="auto"]')].some(
    (el) => el.tagName === "DIALOG" || el.matches(":popover-open"),
  );

// A widget that takes letters as typeahead.
const TYPEAHEAD =
  '[role="menu"], [role="menubar"], [role="listbox"], [role="combobox"], [role="tree"], [role="grid"], [role="textbox"]';

// Binds a bare "i" on the document to `onTrigger`. Modified keys, repeats, IME composition
// and key events from inputs, textareas, selects and contenteditable are ignored, also inside a
// shadow tree, and so is the key while an overlay is open.
export function useIndexHotkey(onTrigger, { key = "i", enabled = true } = {}) {
  const latest = React.useRef(onTrigger);
  latest.current = onTrigger;
  React.useEffect(() => {
    if (!enabled) return undefined;
    const onKey = (e) => {
      if (e.key !== key || e.ctrlKey || e.metaKey || e.altKey || e.defaultPrevented) return;
      if (e.repeat || e.isComposing) return;
      // The path reaches inside an open shadow tree, where e.target is only the host.
      const from = e.composedPath()[0] ?? e.target;
      if (isTypingTarget(from) || (from.closest && from.closest(TYPEAHEAD))) return;
      if (overlayOwnsKeys()) return;
      e.preventDefault();
      latest.current();
    };
    document.addEventListener("keydown", onKey);
    return () => document.removeEventListener("keydown", onKey);
  }, [key, enabled]);
}

// The button that opens the panel: aria-expanded, aria-controls and the key hint.
export function IndexButton({ open = false, controls, children = "index", hint = "i", className, ...rest }) {
  return (
    <button
      type="button"
      className={"ds-btn ds-btn--ghost ds-index-btn" + (className ? " " + className : "")}
      aria-expanded={open}
      aria-controls={controls}
      aria-haspopup="dialog"
      {...rest}
    >
      <span>{children}</span>
      {hint ? <kbd className="ds-kbd" aria-hidden="true">{hint}</kbd> : null}
    </button>
  );
}

// A modified or non-primary click is the browser's: open in a new tab, download.
const plain = (e) => e.button === 0 && !(e.metaKey || e.ctrlKey || e.shiftKey || e.altKey);

// ArrowUp/Down move between rows (wrapping at the ends), Home/End jump.
function moveFocus(e) {
  const rows = [...e.currentTarget.querySelectorAll(ROW)];
  if (!rows.length) return;
  const at = rows.indexOf(document.activeElement);
  const last = rows.length - 1;
  const next = {
    ArrowDown: at < 0 || at === last ? 0 : at + 1,
    ArrowUp: at <= 0 ? last : at - 1,
    Home: 0,
    End: last,
  }[e.key];
  if (next === undefined) return;
  e.preventDefault();
  rows[next].focus();
}

// A modal index overlay on native <dialog>, like Drawer and Modal: it reuses
// showModal() (focus trap, inert page, scrim) and useBackdropDismiss from
// Modal/dismiss.js. Closed, the <dialog> holds nothing the user can reach.
// forwardRef, since React 18 does not pass ref as a prop.
export const IndexPanel = React.forwardRef(function IndexPanel({
  open,
  onClose,
  items = [],
  footer,
  label = "Index",
  closeLabel = "close",
  onNavigate,
  id,
  className,
  ...rest
}, outerRef) {
  const ref = React.useRef(null);
  const setRef = useMergedRef(ref, outerRef);
  // If the parent keeps `open` true after onClose, the panel opens again, as a Modal does.
  const handleClose = useDialogSync(ref, open, onClose, (dlg) => {
    const row = dlg.querySelector(`${ROW}[aria-current]`) || dlg.querySelector(ROW);
    if (row) row.focus();
  });
  const onKeyDown = (e) => {
    if (e.key === "Escape") {
      e.preventDefault();
      ref.current.close();
    }
  };
  const dismiss = useBackdropDismiss(ref, true);
  const follow = (it) => (e) => {
    if (!plain(e)) return;
    if (onNavigate) onNavigate(it.href, it, e);
    if (ref.current && ref.current.open) ref.current.close();
  };
  return (
    <dialog
      ref={setRef}
      id={id}
      className={"ds-index" + (className ? " " + className : "")}
      aria-label={label}
      onClose={handleClose}
      onKeyDown={onKeyDown}
      {...dismiss}
      closedby="any"
      {...rest}
    >
      <div className="ds-index__panel" onKeyDown={moveFocus}>
        <button
          type="button"
          className="ds-btn ds-btn--icon ds-index__close"
          aria-label={closeLabel}
          onClick={() => ref.current && ref.current.close()}
        >
          <Icon name="close" />
        </button>
        <ol className="ds-index__list">
          {items.map((it, i) => (
            <li key={it.href}>
              <a
                className="ds-index__row"
                href={it.href}
                aria-current={it.current ? "page" : undefined}
                onClick={follow(it)}
              >
                <span className="ds-index__num">{it.number ?? String(i).padStart(2, "0")}</span>
                <span className="ds-index__title">{it.title}</span>
                {it.meta != null ? <span className="ds-index__meta">{it.meta}</span> : null}
              </a>
            </li>
          ))}
        </ol>
        {footer ? <div className="ds-index__footer">{footer}</div> : null}
      </div>
    </dialog>
  );
});
