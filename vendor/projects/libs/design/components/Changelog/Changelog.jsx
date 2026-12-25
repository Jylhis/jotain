export function Changelog({ entries = [], className, ...rest }) {
  return (
    <div className={"ds-log" + (className ? " " + className : "")} {...rest}>
      {entries.map((entry, index) => (
        <div key={`${entry.date}|${entry.ref ?? ""}|${index}`} className="ds-log__entry">
          <span className="ds-log__date">{entry.date}</span>
          <span className="ds-log__gutter" aria-hidden="true">
            <span className="ds-log__node" />
          </span>
          <div className="ds-log__body">
            <p className="ds-log__what">{entry.what}</p>
            {entry.ref ? <span className="ds-log__ref">{entry.ref}</span> : null}
          </div>
        </div>
      ))}
    </div>
  );
}
