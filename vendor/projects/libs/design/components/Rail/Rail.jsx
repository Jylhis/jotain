import React from "react";
const clamp = (n) => Math.min(1, Math.max(0, Number.isFinite(n) ? n : 0));
// A modified or non-primary click is the browser's: open in a new tab, download.
const plain = (e) => e.button === 0 && !(e.metaKey || e.ctrlKey || e.shiftKey || e.altKey);
const pad = (i) => String(i).padStart(2, "0");

// The margin table of contents with reading progress. A pure component: the
// caller supplies activeId and progress (see useScrollSpy). Links to #id work
// without script. Below md the list is a sheet opened from a bottom strip.
export function Rail({ items = [], activeId, progress = 0, label = "On this page", onNavigate }) {
  const [open, setOpen] = React.useState(false);
  const [ready, setReady] = React.useState(false);
  const listId = React.useId();
  React.useEffect(() => setReady(true), []);
  const at = items.findIndex((it) => it.id === activeId);
  const now = at < 0 ? null : items[at];
  const num = (it, i) => it.number ?? pad(i + 1);
  const go = (it) =>
    onNavigate
      ? (e) => {
          if (plain(e)) {
            e.preventDefault();
            onNavigate(it.id, it, e);
          }
          setOpen(false);
        }
      : () => setOpen(false);
  const cls = "ds-rail" + (ready ? " is-ready" : "") + (open ? " is-open" : "");
  return (
    <nav className={cls} aria-label={label} style={{ "--p": clamp(progress) }}>
      <div className="ds-rail__track" aria-hidden="true">
        <span className="ds-rail__fill" />
      </div>
      <ol className="ds-rail__list" id={listId}>
        {items.map((it, i) => (
          <li key={it.id}>
            <a
              className="ds-rail__link"
              href={"#" + it.id}
              aria-current={it.id === activeId ? "location" : undefined}
              onClick={go(it)}
            >
              <span className="ds-rail__num">{num(it, i)}</span>
              <span className="ds-rail__label">{it.label}</span>
            </a>
          </li>
        ))}
      </ol>
      <div className="ds-rail__strip">
        <button
          type="button"
          className="ds-rail__toggle"
          aria-expanded={open}
          aria-controls={listId}
          onClick={() => setOpen(!open)}
        >
          <span className="ds-rail__num">{now ? num(now, at) : "--"}</span>
          <span className="ds-rail__label">{now ? now.label : label}</span>
        </button>
        <span className="ds-rail__dots" aria-hidden="true">
          {items.map((it, i) => (
            <span key={it.id} className={it.id === activeId ? "is-active" : undefined}>
              {num(it, i)}
            </span>
          ))}
        </span>
        <span className="ds-rail__line" aria-hidden="true" />
      </div>
    </nav>
  );
}

// Which section is being read, and how far down the page: the last id whose
// top has passed `offset` of the viewport height, and scroll / scrollable.
export function useScrollSpy(ids, { offset = 0.38 } = {}) {
  const [state, setState] = React.useState({ activeId: undefined, progress: 0 });
  const key = ids.join("|");
  React.useEffect(() => {
    let frame = 0;
    const measure = () => {
      frame = 0;
      const line = window.innerHeight * offset;
      let activeId;
      for (const id of ids) {
        const el = document.getElementById(id);
        if (el && el.getBoundingClientRect().top <= line) activeId = id;
      }
      // The page bottom reads the last section, even when it is too short to pass the line.
      const room = document.documentElement.scrollHeight - window.innerHeight;
      const progress = room > 0 ? Math.min(1, Math.max(0, window.scrollY / room)) : 0;
      if (progress >= 1 && ids.length) activeId = ids[ids.length - 1];
      const next = { activeId, progress };
      setState((s) => (s.activeId === activeId && s.progress === progress ? s : next));
    };
    const onScroll = () => {
      if (!frame) frame = requestAnimationFrame(measure);
    };
    measure();
    window.addEventListener("scroll", onScroll, { passive: true });
    window.addEventListener("resize", onScroll);
    const ro = typeof ResizeObserver === "function" ? new ResizeObserver(onScroll) : null;
    if (ro) ro.observe(document.body);
    return () => {
      if (ro) ro.disconnect();
      window.removeEventListener("scroll", onScroll);
      window.removeEventListener("resize", onScroll);
      if (frame) cancelAnimationFrame(frame);
    };
  }, [key, offset]);
  return state;
}
