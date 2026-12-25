import { Icon } from "../Icon/Icon.jsx";

const RESULT_ICONS = { ok: "check", err: "error", warn: "warning", info: "info" };
const RESULT_WORDS = { ok: "success", err: "error", warn: "warning", info: "note" };

export function Result({ kind = "ok", code, title, children, action }) {
  const safe = RESULT_ICONS[kind] ? kind : "ok";
  return (
    <div className={"ds-result ds-result--" + safe}>
      <p className="ds-result__label">
        <span className="ds-result__glyph" aria-hidden="true">
          <Icon name={RESULT_ICONS[safe]} />
        </span>
        {code ? <span className="ds-result__code">{code}</span> : null}
        <span>{RESULT_WORDS[safe]}</span>
      </p>
      <h2 className="ds-result__title">{title}</h2>
      {children ? <div className="ds-result__body">{children}</div> : null}
      {action ? <div className="ds-result__action">{action}</div> : null}
    </div>
  );
}
