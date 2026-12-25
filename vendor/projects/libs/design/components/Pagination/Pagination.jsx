import { Icon } from "../Icon/Icon.jsx";

function pageWindow(page, pageCount, siblings) {
  const items = [];
  for (let n = 1; n <= pageCount; n++) {
    const near = n >= page - siblings && n <= page + siblings;
    if (n === 1 || n === pageCount || near) items.push(n);
    else if (items[items.length - 1] !== "gap") items.push("gap");
  }
  return items;
}

const whole = (n, or) => (Number.isFinite(Number(n)) ? Math.round(Number(n)) : or);

export function Pagination({
  page: pageProp,
  pageCount: countProp,
  hrefFor = (n) => `#page-${n}`,
  siblings = 1,
  "aria-label": ariaLabel = "pagination",
  prevLabel = "previous page",
  nextLabel = "next page",
  pageLabel = (n) => `page ${n}`,
  className,
  ...rest
}) {
  // A page read from a URL is a string, and may be out of range.
  const pageCount = whole(countProp, 0);
  if (pageCount <= 1) return null;
  const page = Math.min(pageCount, Math.max(1, whole(pageProp, 1)));
  const prev = page > 1;
  const next = page < pageCount;
  const entries = pageWindow(page, pageCount, siblings).map((item, i) =>
    item === "gap" ? (
      <span key={`gap-${i}`} className="ds-pager__gap" aria-hidden="true">
        …
      </span>
    ) : item === page ? (
      <span key={item} aria-current="page">
        {item}
      </span>
    ) : (
      <a key={item} href={hrefFor(item)} aria-label={pageLabel(item)}>
        {item}
      </a>
    ),
  );
  return (
    <nav className={"ds-pager" + (className ? " " + className : "")} aria-label={ariaLabel} {...rest}>
      {prev ? (
        <a href={hrefFor(page - 1)} className="ds-pager__arrow" aria-label={prevLabel}>
          <Icon name="chevron-right" className="ds-pager__flip" />
        </a>
      ) : (
        <span className="ds-pager__arrow ds-pager__gap" aria-hidden="true">
          <Icon name="chevron-right" className="ds-pager__flip" />
        </span>
      )}
      {entries}
      {next ? (
        <a href={hrefFor(page + 1)} className="ds-pager__arrow" aria-label={nextLabel}>
          <Icon name="chevron-right" />
        </a>
      ) : (
        <span className="ds-pager__arrow ds-pager__gap" aria-hidden="true">
          <Icon name="chevron-right" />
        </span>
      )}
    </nav>
  );
}
