const finite = (v) => typeof v === "number" && Number.isFinite(v);

export function BarChart({
  data = [],
  max,
  sort = false,
  caption,
  label,
  labelHeader = "Label",
  valueHeader = "Value",
  emptyLabel = "no data",
  className,
  ...rest
}) {
  const size = (r) => (finite(r.value) ? r.value : -Infinity);
  const rows = sort ? [...data].sort((a, b) => (size(b) > size(a) ? 1 : size(b) < size(a) ? -1 : 0)) : data;
  // One scale for every bar, always with zero on it: a value above `max` stretches the scale
  // instead of being cut, and a negative value draws to the left of zero. A value that is not a
  // number has no bar and prints `emptyLabel`.
  const values = rows.map((r) => r.value).filter(finite);
  const top = Math.max(0, finite(max) ? max : 0, ...values);
  const low = Math.min(0, ...values);
  const pct = (v) => (top > low ? (v / (top - low)) * 100 : 0);
  const bar = (v) => ({
    marginInlineStart: `${pct(Math.min(v, 0) - low)}%`,
    inlineSize: `${pct(Math.abs(v))}%`,
  });
  const reading = (v) => (finite(v) ? v : emptyLabel);
  const summary = label ?? rows.map((r) => `${r.label} ${reading(r.value)}`).join(", ");
  return (
    <figure
      className={"ds-barchart" + (className ? " " + className : "")}
      aria-label={caption ? undefined : summary}
      {...rest}
    >
      <div className="ds-barchart__rows" aria-hidden="true">
        {rows.map((r, i) => (
          <div className="ds-barchart__row" key={i}>
            <span className="ds-barchart__label">{r.label}</span>
            <div className="ds-barchart__track">
              {finite(r.value) && r.value !== 0 ? (
                <div className="ds-barchart__fill" style={bar(r.value)} />
              ) : null}
            </div>
            <span className="ds-barchart__value">{reading(r.value)}</span>
          </div>
        ))}
      </div>
      {/* A table ignores the 1px box of ds-sr-only, so the box is around it. */}
      <div className="ds-sr-only">
        <table>
          <caption>{caption ?? summary}</caption>
          <thead>
            <tr>
              <th scope="col">{labelHeader}</th>
              <th scope="col">{valueHeader}</th>
            </tr>
          </thead>
          <tbody>
            {rows.map((r, i) => (
              <tr key={i}>
                <th scope="row">{r.label}</th>
                <td>{reading(r.value)}</td>
              </tr>
            ))}
          </tbody>
        </table>
      </div>
      {caption ? <figcaption className="ds-barchart__caption">{caption}</figcaption> : null}
    </figure>
  );
}
