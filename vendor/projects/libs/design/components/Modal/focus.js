import React from "react";
// Focus helpers of the overlays and of the controls that remove themselves.

const TABBABLE =
  'a[href], button:not(:disabled), input:not(:disabled):not([type="hidden"]), ' +
  "select:not(:disabled), textarea:not(:disabled), summary, [tabindex]";

const canFocus = (el) =>
  el.tabIndex >= 0 && (typeof el.checkVisibility !== "function" || el.checkVisibility());

// One ref from the component's own and the caller's (an object or a function).
export function useMergedRef(own, outer) {
  return React.useCallback(
    (node) => {
      own.current = node;
      if (typeof outer === "function") {
        const done = outer(node);
        if (typeof done === "function")
          return () => {
            own.current = null;
            done();
          };
      } else if (outer) outer.current = node;
      return undefined;
    },
    [own, outer],
  );
}

// Focus an element, or the trigger of the closed popover that now hides it: a dialog opened from
// a Popover or a Menu closes that panel, and its button can no longer take focus.
export function giveFocusBack(el) {
  if (!el || !el.isConnected || typeof el.focus !== "function") return;
  el.focus();
  if (document.activeElement === el) return;
  const panel = el.closest("[popover]");
  const trigger =
    panel && panel.id && document.querySelector(`[aria-controls="${CSS.escape(panel.id)}"]`);
  if (trigger) trigger.focus();
}

// The nearest element that can take focus once `root` is gone: `prefer` first, else the next
// one in the document, else the one before it.
function neighbour(root, prefer) {
  if (prefer && prefer.isConnected && !root.contains(prefer) && canFocus(prefer)) return prefer;
  const all = [...document.querySelectorAll(TABBABLE)].filter(canFocus);
  const after = Node.DOCUMENT_POSITION_FOLLOWING;
  const outside = all.filter((el) => !root.contains(el));
  return (
    outside.find((el) => root.compareDocumentPosition(el) & after) || outside[outside.length - 1]
  );
}

// When the element that holds focus is removed (a dismissed Alert or Toast), the browser drops
// focus to the body and a keyboard user starts again at the top of the page. Move it instead:
// to a control of a sibling that matches `siblings`, else to where focus came from.
export function useFocusHandoff(ref, siblings) {
  const from = React.useRef(null);
  React.useLayoutEffect(() => {
    const root = ref.current;
    return () => {
      if (!root || !root.contains(document.activeElement)) return;
      const near =
        siblings &&
        (root.nextElementSibling?.matches(siblings)
          ? root.nextElementSibling
          : root.previousElementSibling?.matches(siblings) && root.previousElementSibling);
      const peer = near && [...near.querySelectorAll(TABBABLE)].filter(canFocus).pop();
      const target = peer || neighbour(root, from.current);
      queueMicrotask(() => {
        const now = document.activeElement;
        if (target && target.isConnected && (!now || now === document.body)) target.focus();
      });
    };
  }, [ref, siblings]);
  return (e) => {
    if (e.relatedTarget && !e.currentTarget.contains(e.relatedTarget)) from.current = e.relatedTarget;
  };
}
