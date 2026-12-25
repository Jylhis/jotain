import React from "react";
export function Tabs({ tabs = [], defaultValue, value, onChange, variant = "folder", className, ...rest }) {
  const isControlled = value !== undefined;
  const [internal, setInternal] = React.useState(defaultValue ?? (tabs[0] && tabs[0].id));
  const wanted = isControlled ? value : internal;
  // A value that matches no tab falls back to the first, so the list stays reachable.
  const active = tabs.some((t) => t.id === wanted) ? wanted : tabs[0] && tabs[0].id;
  const baseId = React.useId();
  // Ids by position: a caller's id may hold a space, which would split aria-controls in two.
  const at = (id) => tabs.findIndex((t) => t.id === id);
  const tabId = (id) => `${baseId}-tab-${at(id)}`;
  const panelId = (id) => `${baseId}-panel-${at(id)}`;

  const select = (id) => {
    if (!isControlled) setInternal(id);
    if (onChange) onChange(id);
  };

  // Roving tabindex per design-components(7) Keyboard — arrows move + activate, focus
  // follows selection (automatic-activation tablist, WAI-APG).
  const onKeyDown = (e) => {
    // Alt+Left is the browser's Back, and the other modifiers are not ours either.
    if (e.altKey || e.ctrlKey || e.metaKey || e.shiftKey) return;
    // Move from the focused tab: a controlled parent may keep `value` where it was.
    const buttons = [...e.currentTarget.querySelectorAll("[role=tab]")];
    const focused = buttons.indexOf(document.activeElement);
    const idx = focused < 0 ? at(active) : focused;
    // Left and Right follow what the reader sees, so they swap in a right-to-left row.
    const step = getComputedStyle(e.currentTarget).direction === "rtl" ? -1 : 1;
    let next = idx;
    if (e.key === "ArrowRight") next = (idx + step + tabs.length) % tabs.length;
    else if (e.key === "ArrowLeft") next = (idx - step + tabs.length) % tabs.length;
    else if (e.key === "Home") next = 0;
    else if (e.key === "End") next = tabs.length - 1;
    else return;
    e.preventDefault();
    select(tabs[next].id);
    buttons[next].focus();
  };

  const activeTab = tabs.find((t) => t.id === active);
  return (
    <div
      className={"ds-tabs" + (variant === "rail" ? " ds-tabs--rail" : "") + (className ? " " + className : "")}
      {...rest}
    >
      <div role="tablist" className="ds-tabs__list" onKeyDown={onKeyDown}>
        {tabs.map((t) => {
          const selected = t.id === active;
          return (
            <button
              key={t.id}
              id={tabId(t.id)}
              type="button"
              role="tab"
              className="ds-tabs__tab"
              aria-selected={selected ? "true" : "false"}
              aria-controls={selected ? panelId(t.id) : undefined}
              tabIndex={selected ? 0 : -1}
              onClick={() => select(t.id)}
            >
              {t.label}
            </button>
          );
        })}
      </div>
      {activeTab ? (
        <div
          role="tabpanel"
          id={panelId(activeTab.id)}
          aria-labelledby={tabId(activeTab.id)}
          className="ds-tabs__panel"
          tabIndex={0}
        >
          {activeTab.panel}
        </div>
      ) : null}
    </div>
  );
}
