import { Icon } from "../Icon/Icon.jsx";
import { boxText } from "./box-text.jsx";

// A busy button stays focusable: `disabled` would drop the keyboard focus to the page the moment
// the work starts. aria-disabled says it, and the click (a form's Enter included) is stopped here.
const stop = (e) => {
  e.preventDefault();
  e.stopPropagation();
};

export function Button({ variant = "ghost", kbdHint, loading = false, className, children, ...rest }) {
  const busy = loading ? { "aria-busy": "true", "aria-disabled": "true", onClick: stop } : null;
  const cls = "ds-btn ds-btn--" + variant + (className ? " " + className : "");
  return (
    <button type="button" className={cls} {...rest} {...busy}>
      {/* An irreversible action carries a glyph beside its colour (design(7) Constraint 3). */}
      {variant === "danger" ? <Icon name="warning" /> : null}
      {variant === "search" ? <span>{boxText(children)}</span> : boxText(children)}
      {variant === "search" && kbdHint ? <kbd className="ds-kbd">{kbdHint}</kbd> : null}
    </button>
  );
}
