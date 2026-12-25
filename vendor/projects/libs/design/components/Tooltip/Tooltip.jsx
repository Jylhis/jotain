import React from "react";

// Put the bubble on `side` of its trigger, or on the other side when only that one has room, and
// keep it inside the window. The trigger is the wrapper's first child.
const place = (tip, bubble, side) => {
  const edge = 8;
  const r = tip.firstElementChild.getBoundingClientRect();
  const gap = parseFloat(getComputedStyle(bubble, "::before").height) || 4;
  const w = bubble.offsetWidth;
  const h = bubble.offsetHeight;
  const above = r.top - gap - h >= edge;
  const below = r.bottom + gap + h <= window.innerHeight - edge;
  const at = side === "top" ? (above || !below ? "top" : "bottom") : below || !above ? "bottom" : "top";
  const start = getComputedStyle(tip).direction === "rtl" ? r.right - w : r.left;
  const x = Math.max(edge, Math.min(start, document.documentElement.clientWidth - w - edge));
  const y = at === "top" ? r.top - gap - h : r.bottom + gap;
  bubble.dataset.side = at;
  bubble.style.setProperty("--ds-tip-x", `${Math.round(x)}px`);
  bubble.style.setProperty("--ds-tip-y", `${Math.round(y)}px`);
};

export function Tooltip({ content, children, side = "top", className, ...rest }) {
  // Shows on hover and on keyboard focus, hides on Escape (WCAG 1.4.13), and
  // describes its trigger through aria-describedby. Touch screens have no
  // hover, so a tooltip only ever repeats what the trigger already says.
  const id = React.useId();
  const tipRef = React.useRef(null);
  const bubbleRef = React.useRef(null);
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

  // The bubble is a manual popover: in the top layer no Modal, Drawer or scrolling box clips it.
  // Hidden it has no box, so it never widens the page.
  React.useLayoutEffect(() => {
    const bubble = bubbleRef.current;
    if (!shown || !bubble) return undefined;
    if (typeof bubble.showPopover === "function") bubble.showPopover();
    const move = () => place(tipRef.current, bubble, side);
    move();
    window.addEventListener("resize", move);
    window.addEventListener("scroll", move, true);
    return () => {
      window.removeEventListener("resize", move);
      window.removeEventListener("scroll", move, true);
      if (typeof bubble.hidePopover === "function" && bubble.isConnected) bubble.hidePopover();
    };
  }, [shown, side, content]);

  const child = React.Children.only(children);
  const trigger = React.cloneElement(child, {
    "aria-describedby": [child.props["aria-describedby"], id].filter(Boolean).join(" "),
  });
  return (
    <span
      {...rest}
      ref={tipRef}
      className={"ds-tip" + (hidden ? " is-hidden" : "") + (className ? " " + className : "")}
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
      <span
        ref={bubbleRef}
        role="tooltip"
        id={id}
        popover="manual"
        className={"ds-tip__bubble" + (shown ? " is-shown" : "")}
      >
        {content}
      </span>
    </span>
  );
}
