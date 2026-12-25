import React from "react";
const MONTHS = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"];

function parseMonth(v) {
  if (!v) return null;
  const m = /^(\d{4})(?:-(\d{1,2}))?/.exec(String(v).trim());
  if (!m) return null;
  return { y: +m[1], m: m[2] ? +m[2] - 1 : 0, hasMonth: !!m[2] };
}

function fmtMonth(p) {
  return p.hasMonth ? MONTHS[p.m] + " " + p.y : String(p.y);
}

const iso = (p) =>
  String(p.y).padStart(4, "0") + (p.hasMonth ? "-" + String(p.m + 1).padStart(2, "0") : "");

// A date-only string (YYYY, YYYY-MM or YYYY-MM-DD) is a local calendar date, not UTC midnight. An unreadable `now` gives null.
const DATE_ONLY = /^(\d{4})(?:-(\d{1,2})(?:-(\d{1,2}))?)?$/;
function toMonth(now) {
  let d;
  if (now == null) d = new Date();
  else if (now instanceof Date) d = now;
  else {
    // Only a string is a calendar date: a number is a timestamp, even 2025.
    const m = typeof now === "string" ? DATE_ONLY.exec(now.trim()) : null;
    d = m ? new Date(+m[1], m[2] ? +m[2] - 1 : 0, m[3] ? +m[3] : 1) : new Date(now);
  }
  if (Number.isNaN(d.getTime())) return null;
  return { y: d.getFullYear(), m: d.getMonth(), hasMonth: true };
}

function fmtDuration(start, end) {
  if (!end) return null;
  const months = (end.y - start.y) * 12 + (end.m - start.m) + 1;
  if (months < 1) return null;
  const y = Math.floor(months / 12);
  const mo = months % 12;
  if (y && mo) return y + "y " + mo + "m";
  if (y) return y + "y";
  return mo + "m";
}

export function CvEntry({
  role,
  company,
  companyHref,
  start,
  end,
  date,
  location,
  showDuration = true,
  description,
  highlights = [],
  headingLevel = 3,
  now,
}) {
  const s = parseMonth(start);
  const e = end === "present" || end === true ? "present" : parseMonth(end);
  let range = date;
  let duration = null;
  if (!range && s) {
    const till = e === "present" || !end ? toMonth(now) : e;
    range = (
      <>
        <time dateTime={iso(s)}>{fmtMonth(s)}</time>
        {" — "}
        {e === "present" ? "present" : e ? <time dateTime={iso(e)}>{fmtMonth(e)}</time> : ""}
      </>
    );
    if (showDuration) duration = fmtDuration(s, till);
  }

  const H = "h" + Math.min(6, Math.max(1, headingLevel));
  const companyEl = companyHref ? (
    <a className="ds-cv__company" href={companyHref}>
      {company}
    </a>
  ) : (
    <span className="ds-cv__company">{company}</span>
  );

  return (
    <article className="ds-cv">
      <div className="ds-cv__head">
        <H className="ds-cv__role">{role}</H>
        {range ? (
          <p className="ds-cv__when">
            <span className="ds-cv__range">{range}</span>
            {duration ? <span className="ds-cv__duration">{duration}</span> : null}
          </p>
        ) : null}
      </div>
      {company || location ? (
        <p className="ds-cv__meta">
          {company ? companyEl : null}
          {company && location ? <span className="ds-cv__sep"> · </span> : null}
          {location ? <span className="ds-cv__location">{location}</span> : null}
        </p>
      ) : null}
      {description ? <p className="ds-cv__desc">{description}</p> : null}
      {highlights.length ? (
        <ul className="ds-cv__highlights">
          {highlights.map((hl, i) => (
            <li key={React.isValidElement(hl) && hl.key != null ? hl.key : i} className="ds-cv__hl">
              {hl}
            </li>
          ))}
        </ul>
      ) : null}
    </article>
  );
}
