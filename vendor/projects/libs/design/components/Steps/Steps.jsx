import { Icon } from "../Icon/Icon.jsx";

const STATE_WORDS = { done: "done", current: "current", todo: "todo" };

export function Steps({ steps = [], current = 0, orientation = "vertical", stateLabels, className, ...rest }) {
  const words = Object.fromEntries(
    Object.entries(STATE_WORDS).map(([k, w]) => [k, (stateLabels && stateLabels[k]) ?? w]),
  );
  return (
    <ol className={"ds-steps ds-steps--" + orientation + (className ? " " + className : "")} {...rest}>
      {steps.map((s, i) => {
        const state = i < current ? "done" : i === current ? "current" : "todo";
        const glyph =
          state === "done" ? (
            <Icon name="check" />
          ) : state === "current" ? (
            <Icon name="chevron-right" />
          ) : (
            "\u00b7"
          );
        const title = typeof s === "string" ? s : s.title;
        const note = typeof s === "string" ? null : s.note;
        return (
          <li
            className={"ds-steps__step is-" + state}
            key={i}
            aria-current={state === "current" ? "step" : undefined}
          >
            <span className="ds-steps__glyph" aria-hidden="true">
              {glyph}
            </span>
            <span className="ds-steps__index">{String(i + 1).padStart(2, "0")}</span>
            <span className="ds-steps__body">
              <span className="ds-steps__title">{title}</span>
              {note ? <span className="ds-steps__note">{note}</span> : null}
            </span>
            <span className="ds-sr-only">{words[state]}</span>
          </li>
        );
      })}
    </ol>
  );
}
