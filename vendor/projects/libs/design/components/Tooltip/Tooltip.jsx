import React from "react";
export function Tooltip({ content, children, side = "top" }) {
  // Shows on hover and on keyboard focus, hides on Escape (WCAG 1.4.13), and
  // describes its trigger through aria-describedby. Touch screens have no
  // hover, so a tooltip only ever repeats what the trigger already says.
  const id = React.useId();
  const [hidden, setHidden] = React.useState(false);
  const [hover, setHover] = React.useState(false);
  const [focus, setFocus] = React.useState(false);
  const shown = (hover || focus) && !hidden;

  // While the bubble shows, Escape anywhere hides it, even when focus is
  // elsewhere. That Escape stops here, so it does not also close a Modal.
  React.useEffect(() => {
    if (!shown) return undefined;
    const onKey = (e) => {
      if (e.key !== "Escape") return;
      e.preventDefault();
      e.stopPropagation();
      setHidden(true);
    };
    document.addEventListener("keydown", onKey, true);
    return () => document.removeEventListener("keydown", onKey, true);
  }, [shown]);

  const child = React.Children.only(children);
  const trigger = React.cloneElement(child, {
    "aria-describedby": [child.props["aria-describedby"], id].filter(Boolean).join(" "),
  });
  return (
    <span
      className={"ds-tip ds-tip--" + side + (hidden ? " is-hidden" : "")}
      onMouseEnter={() => setHover(true)}
      onMouseLeave={() => {
        setHover(false);
        if (!focus) setHidden(false);
      }}
      onFocus={() => setFocus(true)}
      onBlur={(e) => {
        if (e.currentTarget.contains(e.relatedTarget)) return;
        setFocus(false);
        if (!hover) setHidden(false);
      }}
    >
      {trigger}
      <span role="tooltip" id={id} className="ds-tip__bubble">
        {content}
      </span>
    </span>
  );
}
