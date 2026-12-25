import React from "react";
import { Icon } from "../Icon/Icon.jsx";
import { useBackdropDismiss } from "../Modal/dismiss.js";

const ROW = ".ds-index__row";

// True for keys typed into a field: the global hotkey must not steal them.
export function isTypingTarget(el) {
  if (!el || !el.tagName) return false;
  const tag = el.tagName;
  return tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT" || el.isContentEditable === true
    || el.getAttribute("contenteditable") === "" || el.getAttribute("contenteditable") === "true";
}

// Binds a bare "i" on the document to `onTrigger`. Modified keys, repeats, IME composition
// and key events from inputs, textareas, selects and contenteditable are ignored.
export function useIndexHotkey(onTrigger, { key = "i", enabled = true } = {}) {
  const latest = React.useRef(onTrigger);
  latest.current = onTrigger;
  React.useEffect(() => {
    if (!enabled) return undefined;
    const onKey = (e) => {
      if (e.key !== key || e.ctrlKey || e.metaKey || e.altKey || e.defaultPrevented) return;
      if (e.repeat || e.isComposing) return;
      if (isTypingTarget(e.target)) return;
      e.preventDefault();
      latest.current();
    };
    document.addEventListener("keydown", onKey);
    return () => document.removeEventListener("keydown", onKey);
  }, [key, enabled]);
}

// The button that opens the panel: aria-expanded, aria-controls and the key hint.
export function IndexButton({ open = false, controls, children = "Index", hint = "i", className, ...rest }) {
  return (
    <button
      type="button"
      className={"ds-index-btn" + (className ? " " + className : "")}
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
export function IndexPanel({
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
}) {
  const ref = React.useRef(null);
  React.useEffect(() => {
    const dlg = ref.current;
    if (!dlg) return;
    if (open && !dlg.open) {
      dlg.showModal();
      const row = dlg.querySelector(`${ROW}[aria-current]`) || dlg.querySelector(ROW);
      if (row) row.focus();
    } else if (!open && dlg.open) dlg.close();
  }, [open]);
  const handleClose = () => {
    if (open && onClose) onClose();
  };
  const onKeyDown = (e) => {
    if (e.key === "Escape") {
      e.preventDefault();
      ref.current.close();
    }
  };
  const dismiss = useBackdropDismiss(ref, true);
  const follow = (it) => (e) => {
    if (onNavigate) onNavigate(it.href, it, e);
    if (ref.current && ref.current.open) ref.current.close();
  };
  return (
    <dialog
      ref={ref}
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
          className="ds-index__close"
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
                {it.meta ? <span className="ds-index__meta">{it.meta}</span> : null}
              </a>
            </li>
          ))}
        </ol>
        {footer ? <div className="ds-index__footer">{footer}</div> : null}
      </div>
    </dialog>
  );
}
