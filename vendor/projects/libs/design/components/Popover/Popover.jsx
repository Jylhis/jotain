import React from "react";
// Place the panel under (or above) its trigger, inside the viewport. Below
// the sm breakpoint the CSS ignores these and docks the panel as a sheet.
// With room on neither side the larger side wins and the panel scrolls inside it: the CSS caps
// the desktop panel at --ds-pop-max-h, which is set here and never written to style.maxHeight.
const place = (trigger, panel, align) => {
  const r = trigger.getBoundingClientRect();
  const gap = 4;
  const edge = 8;
  // Lifting the cap to measure lets the browser reset a scrolled panel: keep the position.
  const scrolled = panel.scrollTop;
  panel.style.removeProperty("--ds-pop-max-h");
  const w = panel.offsetWidth;
  const h = panel.offsetHeight;
  let x = align === "end" ? r.right - w : r.left;
  x = Math.max(edge, Math.min(x, window.innerWidth - w - edge));
  const below = window.innerHeight - edge - (r.bottom + gap);
  const above = r.top - gap - edge;
  const useBelow = h <= below || (h > above && below >= above);
  const room = Math.max(0, useBelow ? below : above);
  let height = h;
  if (h > room) {
    height = room;
    panel.style.setProperty("--ds-pop-max-h", `${Math.floor(room)}px`);
  }
  const y = useBelow ? r.bottom + gap : r.top - gap - height;
  panel.style.setProperty("--ds-pop-x", `${Math.round(x)}px`);
  panel.style.setProperty("--ds-pop-y", `${Math.round(y)}px`);
  if (panel.scrollTop !== scrolled) panel.scrollTop = scrolled;
  return useBelow ? "below" : "above";
};

// The native invoker (popovertarget) lets light dismiss tell a click on the
// trigger from a click outside. A script toggle on click would reopen the
// panel that light dismiss closed on pointerdown. The DOM property works on
// React 18 and 19 alike; the click toggle is only a fallback.
// The open handler focuses the first marked element that takes focus. React's autoFocus prop
// sets no attribute, so it is not read; a marked wrapper that cannot take focus hands over to its
// first focusable descendant.
const FOCUSABLE =
  'a[href], area[href], button, input:not([type="hidden"]), select, textarea, summary, ' +
  '[tabindex], [contenteditable]:not([contenteditable="false"])';
const focusMarked = (panel) => {
  for (const mark of panel.querySelectorAll("[autofocus], [data-autofocus]")) {
    for (const el of [mark, ...mark.querySelectorAll("*")]) {
      if (!el.matches(FOCUSABLE) || el.matches(":disabled")) continue;
      el.focus();
      if (document.activeElement === el) return;
    }
  }
};

// A caller className in triggerProps or panelProps is added to the built-in classes.
const join = (...names) => names.filter(Boolean).join(" ");

const hasInvoker = (button) => "popoverTargetElement" in button;

export function Popover({
  trigger,
  label,
  align = "start",
  role = "dialog",
  onOpenChange,
  panelProps,
  triggerProps,
  triggerClassName = "ds-btn ds-btn--ghost",
  children,
}) {
  // The native popover API: top layer, light dismiss, Escape. React only
  // tracks the open state for aria-expanded and for render-prop children.
  const panelRef = React.useRef(null);
  const triggerRef = React.useRef(null);
  const id = React.useId();
  const [open, setOpen] = React.useState(false);
  const [invoker, setInvoker] = React.useState(true);
  // The latest props: the toggle listener is bound once, so an inline
  // onOpenChange does not drop the scroll and resize listeners while open.
  const latest = React.useRef(null);
  latest.current = { align, onOpenChange };

  React.useEffect(() => {
    const button = triggerRef.current;
    const panel = panelRef.current;
    if (!button || !panel) return;
    if (hasInvoker(button)) button.popoverTargetElement = panel;
    else setInvoker(false);
  }, []);

  React.useEffect(() => {
    const panel = panelRef.current;
    if (!panel) return undefined;
    // A scroll inside the panel does not move its trigger: placing it again would fight the reader.
    const reposition = (e) => {
      if (e && e.type === "scroll" && panel.contains(e.target)) return;
      place(triggerRef.current, panel, latest.current.align);
    };
    // The panel extends from its trigger (design(7) Surface motion): `data-side` picks the
    // edge, without a transition, and `data-open` then runs from there.
    const extend = () => {
      panel.dataset.side = place(triggerRef.current, panel, latest.current.align);
      panel.style.transition = "none";
      panel.getBoundingClientRect();
      panel.style.transition = "";
      panel.dataset.open = "";
    };
    // Tab may leave the panel, since it traps no focus; an open panel must not cover what takes
    // focus next, so it closes. No relatedTarget means the window lost focus, or a press on
    // plain text: both keep it open.
    const onFocusOut = (e) => {
      const to = e.relatedTarget;
      if (!to || panel.contains(to) || triggerRef.current.contains(to)) return;
      if (panel.matches(":popover-open")) panel.hidePopover();
    };
    // A closed panel cannot be measured: it opens invisible and is shown once placed,
    // so the first frame never shows it at the previous position.
    const onBeforeToggle = (e) => {
      if (e.newState === "open") panel.style.visibility = "hidden";
      else {
        panel.style.visibility = "";
        delete panel.dataset.open;
      }
    };
    const onToggle = (e) => {
      const isOpen = e.newState === "open";
      setOpen(isOpen);
      try {
        if (isOpen) {
          extend();
          window.addEventListener("resize", reposition);
          window.addEventListener("scroll", reposition, true);
        } else {
          delete panel.dataset.open;
          window.removeEventListener("resize", reposition);
          window.removeEventListener("scroll", reposition, true);
        }
      } finally {
        panel.style.visibility = "";
      }
      if (isOpen) {
        if (!panel.contains(document.activeElement)) focusMarked(panel);
      } else if (panel.contains(document.activeElement)) {
        // Light dismiss and Escape leave focus nowhere; give it back.
        triggerRef.current.focus();
      }
      const cb = latest.current.onOpenChange;
      if (cb) cb(isOpen, { panel, trigger: triggerRef.current });
    };
    panel.addEventListener("beforetoggle", onBeforeToggle);
    panel.addEventListener("toggle", onToggle);
    const button = triggerRef.current;
    panel.addEventListener("focusout", onFocusOut);
    button.addEventListener("focusout", onFocusOut);
    return () => {
      panel.removeEventListener("beforetoggle", onBeforeToggle);
      panel.removeEventListener("toggle", onToggle);
      panel.removeEventListener("focusout", onFocusOut);
      button.removeEventListener("focusout", onFocusOut);
      window.removeEventListener("resize", reposition);
      window.removeEventListener("scroll", reposition, true);
    };
  }, []);

  const close = () => panelRef.current && panelRef.current.hidePopover();
  const onClick = triggerProps && triggerProps.onClick;
  const fallbackToggle = (e) => {
    if (onClick) onClick(e);
    if (!e.defaultPrevented) panelRef.current.togglePopover();
  };
  return (
    <>
      <button
        type="button"
        aria-expanded={open ? "true" : "false"}
        aria-controls={id}
        aria-haspopup={role === "menu" ? "menu" : "dialog"}
        {...triggerProps}
        className={join(triggerClassName, triggerProps && triggerProps.className)}
        ref={triggerRef}
        onClick={invoker ? onClick : fallbackToggle}
      >
        {trigger}
      </button>
      <div
        ref={panelRef}
        id={id}
        popover="auto"
        role={role}
        aria-label={label}
        {...panelProps}
        className={join("ds-popover", panelProps && panelProps.className)}
      >
        {typeof children === "function" ? children(close, open) : children}
      </div>
    </>
  );
}
