// A modified or non-primary click is the browser's: open in a new tab, download.
const plain = (e) => e.button === 0 && !(e.metaKey || e.ctrlKey || e.shiftKey || e.altKey);

export function Breadcrumb({ items, onNavigate, label = "Breadcrumb", className, ...rest }) {
  const safeItems = items || [];
  return (
    <nav className={"ds-breadcrumb" + (className ? " " + className : "")} aria-label={label} {...rest}>
      {safeItems.map((item, i) => {
        const last = i === safeItems.length - 1;
        return (
          <span key={`${item.href ?? ""}|${item.label}`} style={{ display: "contents" }}>
            {last || !item.href ? (
              <span
                className={last ? "ds-breadcrumb__current" : undefined}
                aria-current={last ? "page" : undefined}
              >
                {item.label}
              </span>
            ) : (
              <a
                href={item.href}
                onClick={
                  onNavigate
                    ? (e) => {
                        if (!plain(e)) return;
                        e.preventDefault();
                        onNavigate(item.href, item, e);
                      }
                    : undefined
                }
              >
                {item.label}
              </a>
            )}
            {!last ? (
              <span className="ds-breadcrumb__sep" aria-hidden="true">
                /
              </span>
            ) : null}
          </span>
        );
      })}
    </nav>
  );
}
