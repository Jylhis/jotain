export function BarChart({ data = [], max, sort = false, caption, label }) {
  const rows = sort ? [...data].sort((a, b) => b.value - a.value) : data;
  const top = max ?? Math.max(0, ...rows.map((r) => r.value));
  const pct = (v) => (top > 0 ? Math.min(100, Math.max(0, (v / top) * 100)) : 0);
  const summary = label ?? rows.map((r) => `${r.label} ${r.value}`).join(", ");
  return (
    <figure className="ds-barchart" aria-label={caption ? undefined : summary}>
      <div className="ds-barchart__rows" aria-hidden="true">
        {rows.map((r) => (
          <div className="ds-barchart__row" key={r.label}>
            <span className="ds-barchart__label">{r.label}</span>
            <div className="ds-barchart__track">
              <div className="ds-barchart__fill" style={{ inlineSize: `${pct(r.value)}%` }} />
            </div>
            <span className="ds-barchart__value">{r.value}</span>
          </div>
        ))}
      </div>
      <table className="ds-sr-only">
        <caption>{caption ?? summary}</caption>
        <thead>
          <tr>
            <th scope="col">Label</th>
            <th scope="col">Value</th>
          </tr>
        </thead>
        <tbody>
          {rows.map((r) => (
            <tr key={r.label}>
              <th scope="row">{r.label}</th>
              <td>{r.value}</td>
            </tr>
          ))}
        </tbody>
      </table>
      {caption ? <figcaption className="ds-barchart__caption">{caption}</figcaption> : null}
    </figure>
  );
}
