// Package jylhis is the Jylhis design system for Charm TUIs.
//
// GENERATED from tokens/*.tokens.json by scripts/generate.mjs. Do not edit by hand.
//
// It exposes the Jylhis palette as lipgloss colors and provides ready-made
// styles for common components (titles, borders, help, selected items, kbd
// hints, status). Works standalone or inside Bubble Tea.
//
// Usage:
//
//	import "github.com/jylhis/design/platforms/charm/jylhis"
//
//	t := jylhis.NewTheme(jylhis.Sheet) // or jylhis.Field
//	fmt.Println(t.Title.Render("Notes"))
//
// For auto light/dark against the terminal background, use
// jylhis.Detect(os.Stdin, os.Stdout) or pair with Bubble Tea's
// tea.BackgroundColorMsg (see bubbletea.go).
package jylhis

import (
	"image/color"

	"charm.land/lipgloss/v2"
)

// Mode selects the light (Sheet) or dark (Field) variant.
type Mode int

const (
	Sheet         Mode = iota // light — Paper
	Field                     // dark, Amber
	SheetContrast             // light, more contrast
	FieldContrast             // dark, more contrast
)

// Palette is the raw Jylhis palette for one mode.
// Values are hex strings; convert to lipgloss.Color with lipgloss.Color(p.Accent).
type Palette struct {
	Bg, BgSubtle, Surface, SurfaceRaised          string
	Text, TextMuted, TextHeading, TextFaint       string
	Accent, AccentHover, Brand                    string
	Primary, OnPrimary, Link, Rule, FocusRing     string
	Border, BorderStrong, Decorator               string
	SynKeyword, SynString, SynNumber, SynFunction string
	SynType, SynBuiltin, SynVariable, SynTag      string
	SynComment, SynDocstring                      string
	StatusErr, StatusWarn, StatusOk, StatusInfo   string
	ANSI                                          [16]string
}

var sheet = Palette{
	Bg:            "#f4efe4",
	BgSubtle:      "#ebe4d5",
	Surface:       "#f8f4ec",
	SurfaceRaised: "#ffffff",
	Text:          "#22201c",
	TextMuted:     "#5e574c",
	TextHeading:   "#1a1814",
	TextFaint:     "#847c6e",
	Accent:        "#1e4f8a",
	AccentHover:   "#1a1814",
	Brand:         "#1e4f8a",
	Primary:       "#eb0000",
	OnPrimary:     "#ffffff",
	Link:          "#1e4f8a",
	Rule:          "#22201c",
	FocusRing:     "#22201c",
	Border:        "#847c6e",
	BorderStrong:  "#5e574c",
	Decorator:     "#847c6e",
	SynKeyword:    "#5f00d6",
	SynString:     "#006500",
	SynNumber:     "#063dea",
	SynFunction:   "#96005a",
	SynType:       "#00675f",
	SynBuiltin:    "#900076",
	SynVariable:   "#00628a",
	SynTag:        "#00675f",
	SynComment:    "#5e574c",
	SynDocstring:  "#515e3a",
	StatusErr:     "#b80000",
	StatusWarn:    "#704f00",
	StatusOk:      "#2d6d3d",
	StatusInfo:    "#00675f",
	ANSI: [16]string{
		"#22201c", "#b80000", "#2d6d3d", "#704f00", "#1e4f8a", "#96005a", "#00628a", "#5e574c",
		"#847c6e", "#c03000", "#006500", "#7d6300", "#063dea", "#900076", "#00675f", "#1a1814",
	},
}

var field = Palette{
	Bg:            "#0b0b0b",
	BgSubtle:      "#141210",
	Surface:       "#1a1713",
	SurfaceRaised: "#221e18",
	Text:          "#f2ede4",
	TextMuted:     "#a39b8e",
	TextHeading:   "#f7f3ec",
	TextFaint:     "#786e60",
	Accent:        "#8ab8ff",
	AccentHover:   "#f7f3ec",
	Brand:         "#8ab8ff",
	Primary:       "#ffa028",
	OnPrimary:     "#0b0b0b",
	Link:          "#8ab8ff",
	Rule:          "#ffa028",
	FocusRing:     "#ffe45c",
	Border:        "#786e60",
	BorderStrong:  "#8a8070",
	Decorator:     "#786e60",
	SynKeyword:    "#ab8fff",
	SynString:     "#00bb18",
	SynNumber:     "#749fff",
	SynFunction:   "#ff6db6",
	SynType:       "#00b78f",
	SynBuiltin:    "#ff5fec",
	SynVariable:   "#00b8c6",
	SynTag:        "#00b78f",
	SynComment:    "#a39b8e",
	SynDocstring:  "#92a37b",
	StatusErr:     "#ff6a5a",
	StatusWarn:    "#ffe45c",
	StatusOk:      "#7fd18a",
	StatusInfo:    "#4fd1bd",
	ANSI: [16]string{
		"#1a1713", "#ff6a5a", "#7fd18a", "#ffe45c", "#8ab8ff", "#ff6db6", "#00b8c6", "#a39b8e",
		"#786e60", "#ff8373", "#00bb18", "#ffa028", "#749fff", "#ff5fec", "#00b78f", "#f7f3ec",
	},
}

var sheetContrast = Palette{
	Bg:            "#f4efe4",
	BgSubtle:      "#ebe4d5",
	Surface:       "#f8f4ec",
	SurfaceRaised: "#ffffff",
	Text:          "#0f0e0c",
	TextMuted:     "#3d382f",
	TextHeading:   "#0f0e0c",
	TextFaint:     "#4f493e",
	Accent:        "#163c6a",
	AccentHover:   "#0f0e0c",
	Brand:         "#163c6a",
	Primary:       "#b80000",
	OnPrimary:     "#ffffff",
	Link:          "#163c6a",
	Rule:          "#22201c",
	FocusRing:     "#22201c",
	Border:        "#5e574c",
	BorderStrong:  "#3d382f",
	Decorator:     "#4f493e",
	SynKeyword:    "#5a00cb",
	SynString:     "#005600",
	SynNumber:     "#002bd9",
	SynFunction:   "#8f0056",
	SynType:       "#004d45",
	SynBuiltin:    "#890070",
	SynVariable:   "#004f71",
	SynTag:        "#004d45",
	SynComment:    "#3d382f",
	SynDocstring:  "#424e2c",
	StatusErr:     "#8e0000",
	StatusWarn:    "#412100",
	StatusOk:      "#1f4d1f",
	StatusInfo:    "#004d45",
	ANSI: [16]string{
		"#22201c", "#8e0000", "#1f4d1f", "#5a3600", "#194a85", "#8f0056", "#004f71", "#3d382f",
		"#4f493e", "#832e00", "#005600", "#5b4700", "#002bd9", "#890070", "#004d45", "#0f0e0c",
	},
}

var fieldContrast = Palette{
	Bg:            "#000000",
	BgSubtle:      "#0b0b0b",
	Surface:       "#141210",
	SurfaceRaised: "#1a1713",
	Text:          "#ffffff",
	TextMuted:     "#d6cfc3",
	TextHeading:   "#ffffff",
	TextFaint:     "#a39b8e",
	Accent:        "#a8ccff",
	AccentHover:   "#ffffff",
	Brand:         "#a8ccff",
	Primary:       "#ffa028",
	OnPrimary:     "#0b0b0b",
	Link:          "#a8ccff",
	Rule:          "#ffb54f",
	FocusRing:     "#ffe45c",
	Border:        "#a39b8e",
	BorderStrong:  "#d6cfc3",
	Decorator:     "#a39b8e",
	SynKeyword:    "#ab8fff",
	SynString:     "#00bb18",
	SynNumber:     "#749fff",
	SynFunction:   "#ff6db6",
	SynType:       "#00b78f",
	SynBuiltin:    "#ff5fec",
	SynVariable:   "#00b8c6",
	SynTag:        "#00b78f",
	SynComment:    "#d6cfc3",
	SynDocstring:  "#92a37b",
	StatusErr:     "#ff8a7d",
	StatusWarn:    "#ffe45c",
	StatusOk:      "#9fe0a8",
	StatusInfo:    "#7ee0d0",
	ANSI: [16]string{
		"#141210", "#ff8a7d", "#7fd18a", "#ffe45c", "#8ab8ff", "#ff6db6", "#00b8c6", "#d6cfc3",
		"#a39b8e", "#ffa294", "#00bb18", "#ffa028", "#749fff", "#ff5fec", "#00b78f", "#ffffff",
	},
}

// PaletteFor returns the raw palette for a mode.
func PaletteFor(m Mode) Palette {
	switch m {
	case Field:
		return field
	case SheetContrast:
		return sheetContrast
	case FieldContrast:
		return fieldContrast
	}
	return sheet
}

// C is a convenience wrapper: lipgloss color from a hex string in the palette.
func C(hex string) color.Color { return lipgloss.Color(hex) }
