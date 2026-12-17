---
layout: doc
docType: api
unit: GR32.Text.Types
entity: TShapedGlyph32
kind: Type
declaration: "TShapedGlyph32 = record GlyphID: Cardinal; Cluster: Integer; AdvanceX, AdvanceY, AdvanceOffset, AscenderOffset: Single; Flags: TShapedGlyphFlags; end;"
summary: "Positioned font glyph produced by OpenType GSUB/GPOS text shaping."
---

## Description

`TShapedGlyph32` represents a single shaped glyph within a `TShapedGlyphRun32`:

- `GlyphID`: Font glyph index (`0` = `.notdef`), **not** a Unicode codepoint.
- `Cluster`: 0-based UTF-16 `WideChar` index within the shaped run/paragraph.
- `AdvanceX`: Contextual horizontal advance in pixels (includes `GPOS` kerning).
- `AdvanceY`: Contextual vertical advance (`0` for horizontal scripts).
- `AdvanceOffset`: `GPOS` horizontal placement offset (`du`, positive right).
- `AscenderOffset`: `GPOS` vertical placement offset (`dv`, positive **up**).
- `Flags`: `TShapedGlyphFlags` (`sgfClusterStart`, `sgfUnsafeToBreak`, `sgfWhitespace`, `sgfZeroWidth`).

When rendering a shaped glyph at pen position `(PenX, BaselineY)`, draw `GlyphID` at `(PenX + AdvanceOffset, BaselineY - AscenderOffset)` and then advance `PenX := PenX + AdvanceX`.
