/** Colour mode helper. Writes `data-mode` and `style.colorScheme` on <html>; follows prefers-color-scheme until a choice is made. A page-set `data-mode` is kept until set() or toggle() is called. */
export declare const mode: {
  /** The mode in effect: "light" or "dark" */
  get(): "light" | "dark";
  /** Choose a mode and remember it; "system" forgets the choice and follows the OS */
  set(value: "light" | "dark" | "system"): void;
  /** Flip between light and dark, remembered */
  toggle(): void;
};

/** Contrast helper. Writes or removes `data-contrast="more"` on <html>; follows prefers-contrast until a choice is made. */
export declare const contrast: {
  get(): "more" | "default";
  /** "more" forces more contrast and remembers it; "system" forgets the choice and follows the OS */
  set(value: "more" | "system"): void;
};

/** Density helper. Writes `data-density` on <html>: control heights and table padding, never type size. */
export declare const density: {
  get(): "compact" | "default" | "comfortable";
  /** "default" removes the attribute; the choice is remembered */
  set(value: "compact" | "default" | "comfortable"): void;
};
