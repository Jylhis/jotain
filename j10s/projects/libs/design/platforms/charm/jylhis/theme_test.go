package jylhis

import (
	"image/color"
	"math"
	"testing"

	"charm.land/lipgloss/v2"
)

var modes = map[string]Mode{
	"Sheet": Sheet, "Field": Field, "SheetContrast": SheetContrast, "FieldContrast": FieldContrast,
}

func luminance(c color.Color) float64 {
	r, g, b, _ := c.RGBA()
	lin := func(v uint32) float64 {
		s := float64(v) / 0xffff
		if s <= 0.04045 {
			return s / 12.92
		}
		return math.Pow((s+0.055)/1.055, 2.4)
	}
	return 0.2126*lin(r) + 0.7152*lin(g) + 0.0722*lin(b)
}

func contrast(a, b color.Color) float64 {
	x, y := luminance(a), luminance(b)
	return (math.Max(x, y) + 0.05) / (math.Min(x, y) + 0.05)
}

func TestModePolarity(t *testing.T) {
	for m, dark := range map[Mode]bool{Sheet: false, Field: true, SheetContrast: false, FieldContrast: true} {
		if m.Dark() != dark {
			t.Errorf("mode %d: Dark() = %v", m, m.Dark())
		}
		if got := m.WithDark(!dark).WithDark(dark); got != m {
			t.Errorf("mode %d: two toggles give %d", m, got)
		}
	}
}

// Everything a person reads keeps 4.5:1 on the ground, and 7:1 with more contrast.
func TestReadableText(t *testing.T) {
	for name, m := range modes {
		th := NewTheme(m)
		floor := 4.5
		if m == SheetContrast || m == FieldContrast {
			floor = 7
		}
		input := TextInput(th, "filter").Styles()
		list, item := ListStyles(th), DelegateStyles(th)
		styles := map[string]lipgloss.Style{
			"body": th.Body, "muted": th.Muted, "subtle": th.Subtle, "help": th.Help, "link": th.Link,
			"placeholder": input.Focused.Placeholder,
			"empty":       list.StatusEmpty, "no items": list.NoItems, "status bar": list.StatusBar,
			"title": item.NormalTitle, "description": item.NormalDesc,
			"dimmed title": item.DimmedTitle, "dimmed description": item.DimmedDesc,
			"ellipsis": Help(th).Styles.Ellipsis,
		}
		for role, s := range styles {
			if got := contrast(s.GetForeground(), lipgloss.Color(th.Palette.Bg)); got < floor {
				t.Errorf("%s: %s is %.2f:1, wants %.1f:1", name, role, got, floor)
			}
			if s.GetFaint() {
				t.Errorf("%s: %s uses the faint attribute, which lowers its contrast", name, role)
			}
		}
	}
}
