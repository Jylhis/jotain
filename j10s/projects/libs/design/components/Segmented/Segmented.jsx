const valueOf = (opt) => (typeof opt === "string" ? opt : opt.value);

export function Segmented({ options = [], value, onChange, label }) {
  // Roving selection with a real radiogroup so arrow keys and screen readers
  // behave; the selected option is a sunk bevel (selection ground, pressed edge, heavier
  // ink), and forced colours add a bottom rule.
  // Arrows, Home and End select and move focus, as a native radio group does.
  const matched = options.some((opt) => valueOf(opt) === value);
  const onKeyDown = (e) => {
    if (!options.length || e.altKey || e.ctrlKey || e.metaKey) return;
    const last = options.length - 1;
    const buttons = e.currentTarget.querySelectorAll("[role=radio]");
    const focused = [...buttons].indexOf(document.activeElement);
    const at = focused >= 0 ? focused : options.findIndex((opt) => valueOf(opt) === value);
    const from = at < 0 ? 0 : at;
    const next = {
      ArrowRight: from === last ? 0 : from + 1,
      ArrowDown: from === last ? 0 : from + 1,
      ArrowLeft: from === 0 ? last : from - 1,
      ArrowUp: from === 0 ? last : from - 1,
      Home: 0,
      End: last,
    }[e.key];
    if (next === undefined) return;
    e.preventDefault();
    e.stopPropagation();
    const val = valueOf(options[next]);
    if (onChange) onChange(val);
    if (buttons[next]) buttons[next].focus();
  };
  return (
    <div className="ds-segmented" role="radiogroup" aria-label={label} onKeyDown={onKeyDown}>
      {options.map((opt, i) => {
        const val = valueOf(opt);
        const text = typeof opt === "string" ? opt : opt.label;
        const selected = val === value;
        return (
          <button
            type="button"
            key={val}
            role="radio"
            aria-checked={selected}
            tabIndex={selected || (!matched && i === 0) ? 0 : -1}
            className={"ds-segmented__option" + (selected ? " is-selected" : "")}
            onClick={() => onChange && onChange(val)}
          >
            {text}
          </button>
        );
      })}
    </div>
  );
}
