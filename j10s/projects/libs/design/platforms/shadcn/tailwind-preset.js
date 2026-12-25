/** @type {import("tailwindcss").Config} */
export default {
  // dark: follows the token sheet: a .dark or data-mode="dark" ancestor, or the
  // OS preference unless a .light or data-mode="light" ancestor says otherwise.
  // Print is Paper, so neither applies in print. Limit: an ancestor selector
  // cannot pick the nearest scope, so a light panel inside a dark page still
  // matches the first entry.
  darkMode: [
    "variant",
    [
      '@media not print { &:is(.dark *, [data-mode="dark"] *) }',
      "@media not print { @media (prefers-color-scheme: dark) " +
        '{ &:not(.light *, [data-mode="light"] *) } }',
    ],
  ],
  theme: {
    extend: {
      // One corner (5.0): none is 0, everything else the 2px --radius. lg and
      // md follow shadcn's names; sm keeps the square step it always had.
      borderRadius: {
        none: "var(--radius-none)",
        DEFAULT: "var(--radius)",
        lg: "var(--radius)",
        md: "var(--radius)",
        sm: "var(--radius-none)",
        pill: "var(--radius)",
      },
      colors: {
        background: "hsl(var(--background))",
        foreground: "hsl(var(--foreground))",
        card: {
          DEFAULT: "hsl(var(--card))",
          foreground: "hsl(var(--card-foreground))",
        },
        popover: {
          DEFAULT: "hsl(var(--popover))",
          foreground: "hsl(var(--popover-foreground))",
        },
        primary: {
          DEFAULT: "hsl(var(--primary))",
          foreground: "hsl(var(--primary-foreground))",
        },
        secondary: {
          DEFAULT: "hsl(var(--secondary))",
          foreground: "hsl(var(--secondary-foreground))",
        },
        muted: {
          DEFAULT: "hsl(var(--muted))",
          foreground: "hsl(var(--muted-foreground))",
        },
        accent: {
          DEFAULT: "hsl(var(--accent))",
          foreground: "hsl(var(--accent-foreground))",
        },
        destructive: {
          DEFAULT: "hsl(var(--destructive))",
          foreground: "hsl(var(--destructive-foreground))",
        },
        border: "hsl(var(--border))",
        input: "hsl(var(--input))",
        ring: "hsl(var(--ring))",
        "primary-hover": "hsl(var(--primary-hover))",
        heading: "hsl(var(--heading))",
        faint: "hsl(var(--faint))",
        brand: "hsl(var(--brand))",
        "border-strong": "hsl(var(--border-strong))",
        // The one red (design 5.0): bg-signal for the single primary action.
        signal: {
          DEFAULT: "hsl(var(--signal))",
          foreground: "hsl(var(--signal-foreground))",
        },
        decorator: "hsl(var(--decorator))",
        // brand, decorator and contour were retired in 4.0; the token sheet
        // keeps them as aliases (accent, border-strong, text-muted).
        contour: "hsl(var(--contour))",
        status: {
          err: { DEFAULT: "hsl(var(--status-err))", bg: "hsl(var(--status-err-bg))" },
          warn: { DEFAULT: "hsl(var(--status-warn))", bg: "hsl(var(--status-warn-bg))" },
          ok: { DEFAULT: "hsl(var(--status-ok))", bg: "hsl(var(--status-ok-bg))" },
          info: { DEFAULT: "hsl(var(--status-info))", bg: "hsl(var(--status-info-bg))" },
        },
        chart: {
          1: "hsl(var(--chart-1))",
          2: "hsl(var(--chart-2))",
          3: "hsl(var(--chart-3))",
          4: "hsl(var(--chart-4))",
          5: "hsl(var(--chart-5))",
        },
      },
      fontFamily: {
        heading: ["var(--font-heading)"],
        body: ["var(--font-body)"],
        display: ["var(--font-display)"],
        mono: ["var(--font-mono)"],
      },
      keyframes: {
        "accordion-down": {
          from: {
            height: "0",
          },
          to: {
            height: "var(--radix-accordion-content-height)",
          },
        },
        "accordion-up": {
          from: {
            height: "var(--radix-accordion-content-height)",
          },
          to: {
            height: "0",
          },
        },
      },
      animation: {
        "accordion-down": "accordion-down 0.2s ease-out",
        "accordion-up": "accordion-up 0.2s ease-out",
      },
    },
  },
};
