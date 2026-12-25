import React from "react";
// Only the ledger has a date column: a plain list drops the date so its two-column grid holds.
const LedgerContext = React.createContext(false);

export function Rows({ variant, className, children, ...rest }) {
  const ledger = variant === "ledger";
  const cls = "ds-rows" + (ledger ? " ds-ledger" : "") + (className ? " " + className : "");
  return (
    <ul className={cls} {...rest}>
      <LedgerContext.Provider value={ledger}>{children}</LedgerContext.Provider>
    </ul>
  );
}

export function Row({ title, blurb, meta, date, href, className, ...rest }) {
  const ledger = React.useContext(LedgerContext);
  const body = (
    <>
      {ledger && date != null ? <time className="ds-row__date">{date}</time> : null}
      <span className="ds-row__main">
        <span className="ds-row__title">{title}</span>
        {blurb ? <span className="ds-row__blurb">{blurb}</span> : null}
      </span>
      {meta != null ? <span className="ds-row__meta">{meta}</span> : null}
    </>
  );
  const cls = "ds-row" + (className ? " " + className : "");
  return (
    <li className={cls} {...rest}>
      {href ? (
        <a className="ds-row__link" href={href}>
          {body}
        </a>
      ) : (
        <div className="ds-row__link">{body}</div>
      )}
    </li>
  );
}
