---
layout: doc
docType: api
unit: GR32.Text.Win
entity: TWindowsTextProvider
kind: Type
declaration: "TWindowsTextProvider = (wtpAuto, wtpDirectWrite, wtpUniscribeGDI);"
summary: "Selects the Windows text shaping and outline extraction provider."
---

## Description

`TWindowsTextProvider` controls which Windows text engine `TextToolsWin` uses when creating `IFontFace32` and `ITextShaper32` instances:

- `wtpAuto` (default): Uses DirectWrite (`dwrite.dll`) as primary provider with automatic per-font fallback to Uniscribe (`usp10.dll`) + GDI.
- `wtpDirectWrite`: Forces DirectWrite (`TDWriteFontFace32` + `TDWriteTextShaper32`). Supports both TrueType (`.ttf`) and OpenType CFF (`.otf`) outlines.
- `wtpUniscribeGDI`: Forces Uniscribe + GDI (`TGDIFontFace32` + `TUniscribeTextShaper32`).

Use `GetWindowsTextProvider` and `SetWindowsTextProvider` to inspect or change the active provider at runtime.
