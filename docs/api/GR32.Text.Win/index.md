---
layout: doc
docType: api
unit: GR32.Text.Win
entity: GR32.Text.Win
kind: Unit
summary: "Windows text shaping, font face, and text-to-path facade supporting DirectWrite and Uniscribe + GDI providers."
---

## Description

The `GR32.Text.Win` unit provides the Windows text facade (`TextToolsWin`) and provider selection (`TWindowsTextProvider`, `GetWindowsTextProvider`, `SetWindowsTextProvider`).

By default (`wtpAuto`), Graphics32 uses DirectWrite (`GR32.Text.Win.DirectWrite`) as its primary font face and OpenType shaper, falling back transparently per font to Uniscribe + GDI (`GR32.Text.Win.GDI`) when `dwrite.dll` is unavailable or a font cannot be resolved by DirectWrite.

---

[members]
