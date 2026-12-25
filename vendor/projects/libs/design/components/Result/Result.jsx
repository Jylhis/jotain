import { Icon } from "../Icon/Icon.jsx";

const RESULT_ICONS = { ok: "check", err: "error", warn: "warning", info: "info" };
const RESULT_WORDS = { ok: "success", err: "error", warn: "warning", info: "note" };

export function Result({
  kind = "ok",
  kindLabel,
  code,
  title,
  children,
  action,
  className,
  ...rest
}) {
  const safe = RESULT_ICONS[kind] ? kind : "info"; // an unknown kind never claims success
  return (
    <div className={"ds-result ds-result--" + safe + (className ? " " + className : "")} {...rest}>
      <p className="ds-result__label">
        <span className="ds-result__glyph" aria-hidden="true">
          <Icon name={RESULT_ICONS[safe]} />
        </span>
        <span>{kindLabel ?? RESULT_WORDS[safe]}</span>
        {code ? <span className="ds-result__code">{code}</span> : null}
      </p>
      <h2 className="ds-result__title">{title}</h2>
      {children ? <div className="ds-result__body">{children}</div> : null}
      {action ? <div className="ds-result__action">{action}</div> : null}
    </div>
  );
}
