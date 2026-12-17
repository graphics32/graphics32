---
layout: doc
docType: api
unit: GR32.Text.Types
entity: TShapedGlyphRun32
kind: Type
declaration: "TShapedGlyphRun32 = record FontFace: IUnknown; Glyphs: TShapedGlyphs32; Clusters: TTextClusters32; IsRightToLeft: Boolean; end;"
summary: "Output of ITextShaper32.ShapeText containing shaped glyphs, cluster mappings, and font face reference."
---

## Description

`TShapedGlyphRun32` bundles the output of OpenType text shaping:

- `FontFace`: Reference to the `IFontFace32` that produced the glyph IDs.
- `Glyphs`: Array of `TShapedGlyph32` records in visual order.
- `Clusters`: Array of `TTextClusterInfo32` records mapping UTF-16 source text slices (`TextIndex`, `TextLength`) to glyph ranges (`GlyphIndex`, `GlyphCount`), total cluster `AdvanceX`, `IsWhitespace`, `BreakCategory`, and `UnsafeToBreak`.
- `IsRightToLeft`: Reserved for bidirectional text runs (`False` for LTR).
