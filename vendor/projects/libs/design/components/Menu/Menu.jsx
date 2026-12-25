import React from "react";
import { Icon } from "../Icon/Icon.jsx";
import { Popover } from "../Popover/Popover.jsx";

const enabledItems = (panel) => [
  ...panel.querySelectorAll('[role="menuitem"]:not([aria-disabled="true"])'),
];
const itemText = (el) =>
  (el.querySelector(".ds-menu__label") || el).textContent.trim().toLowerCase();

// The index to focus for a key, or null when the key does not move focus.
// `at` is -1 when no item has focus; an empty list moves nowhere.
const step = (key, at, n) => {
  if (n === 0) return null;
  if (key === "ArrowDown") return at < 0 ? 0 : (at + 1) % n;
  if (key === "ArrowUp") return at < 0 ? n - 1 : (at - 1 + n) % n;
  if (key === "Home") return 0;
  if (key === "End") return n - 1;
  return null;
};

// Typeahead: the next item whose label starts with the typed prefix. A single
// letter starts after the focused item, and a repeated letter that no label
// starts with counts as that single letter, so repeating it cycles.
const seek = (list, at, typed) => {
  const n = list.length;
  const repeated = /^(.)\1+$/.test(typed) && !list.some((el) => itemText(el).startsWith(typed));
  const prefix = repeated ? typed[0] : typed;
  const from = prefix.length === 1 ? at + 1 : Math.max(at, 0);
  for (let k = 0; k < n; k++) {
    const i = (from + k) % n;
    if (itemText(list[i]).startsWith(prefix)) return i;
  }
  return null;
};

export function Menu({ trigger, label, items = [], align = "start", className, triggerClassName, ...rest }) {
  // A Popover with role="menu": arrow keys walk the items, Home/End jump,
  // letters jump by label, Tab or choosing an item closes the menu, and
  // ArrowDown/ArrowUp on the trigger open it on the first/last item.
  const opening = React.useRef("first");
  const revealed = React.useRef(false);
  const typed = React.useRef({ text: "", at: 0 });
  const focusOpening = (panel) => {
    const list = enabledItems(panel);
    const target = opening.current === "last" ? list[list.length - 1] : list[0];
    opening.current = "first";
    if (target) target.focus();
  };
  // Item focus moves only from the open notification that follows the reveal: before it the
  // panel is still hidden and cannot take focus, and a second key press only updates the request.
  const onOpenChange = React.useCallback((open, { panel }) => {
    revealed.current = open;
    if (open) focusOpening(panel);
  }, []);
  const onTriggerKeyDown = (e) => {
    if (e.key !== "ArrowDown" && e.key !== "ArrowUp") return;
    const panel = document.getElementById(e.currentTarget.getAttribute("aria-controls"));
    if (!panel) return;
    e.preventDefault();
    opening.current = e.key === "ArrowUp" ? "last" : "first";
    if (!panel.matches(":popover-open")) panel.showPopover();
    else if (revealed.current) focusOpening(panel);
  };
  const onKeyDown = (e) => {
    const panel = e.currentTarget;
    if (e.key === "Tab") {
      panel.hidePopover();
      return;
    }
    const list = enabledItems(panel);
    const at = list.indexOf(document.activeElement);
    let next = step(e.key, at, list.length);
    if (next === null && e.key.length === 1 && !e.ctrlKey && !e.metaKey && !e.altKey) {
      const now = Date.now();
      const t = typed.current;
      t.text = (now - t.at > 500 ? "" : t.text) + e.key.toLowerCase();
      t.at = now;
      next = seek(list, at, t.text);
      if (next === null) return;
    }
    if (next === null) return;
    e.preventDefault();
    list[next].focus();
  };
  return (
    <Popover
      trigger={trigger}
      label={label}
      role="menu"
      align={align}
      onOpenChange={onOpenChange}
      triggerProps={{ onKeyDown: onTriggerKeyDown }}
      triggerClassName={triggerClassName}
      panelProps={{ ...rest, onKeyDown, className: "ds-menu" + (className ? " " + className : "") }}
    >
      {(close) =>
        items.map((it, i) => {
          if (it.separator) return <div key={i} className="ds-menu__sep" role="separator"></div>;
          const cls = "ds-menu__item" + (it.destructive ? " ds-menu__item--destructive" : "");
          const body = (
            <>
              {it.destructive ? <Icon name="warning" /> : null}
              <span className="ds-menu__label">{it.label}</span>
              {it.kbd ? <kbd className="ds-kbd">{it.kbd}</kbd> : null}
            </>
          );
          const choose = () => {
            if (it.disabled) return;
            close();
            if (it.onSelect) it.onSelect();
          };
          return it.href && !it.disabled ? (
            <a key={i} role="menuitem" tabIndex={-1} className={cls} href={it.href} onClick={close}>
              {body}
            </a>
          ) : (
            <button
              key={i}
              type="button"
              role="menuitem"
              tabIndex={-1}
              className={cls}
              aria-disabled={it.disabled ? "true" : undefined}
              onClick={choose}
            >
              {body}
            </button>
          );
        })
      }
    </Popover>
  );
}
