import React from "react";
export function Accordion({ items = [], exclusive = false, className, ...rest }) {
  // Native <details>: no script needed to open, find-in-page reaches closed
  // panels, and `name` makes a group exclusive. The + / − mark is drawn by
  // CSS on the summary, in the frame hue.
  const group = React.useId();
  return (
    <div className={"ds-accordion" + (className ? " " + className : "")} {...rest}>
      {items.map((it, i) => (
        <details
          key={it.id ?? (typeof it.title === "string" ? it.title : i)}
          className="ds-accordion__item"
          name={exclusive ? group : undefined}
          open={it.open || undefined}
        >
          <summary className="ds-accordion__summary">
            <span className="ds-accordion__title">{it.title}</span>
            {it.meta != null ? <span className="ds-accordion__meta">{it.meta}</span> : null}
          </summary>
          <div className="ds-accordion__panel">{it.content}</div>
        </details>
      ))}
    </div>
  );
}
