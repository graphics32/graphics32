---
layout: doc
docType: api
unit: GR32_Paths
parent: TCanvas32
entity: TCanvas32.ShapeText
kind: Method
summary: "Shapes text into a TShapedGlyphRun32 using the backend's OpenType text shaper."
overloads:
  - signature: "function ShapeText(const Text: string; const Layout: TTextLayout; out ShapedRun: TShapedGlyphRun32): boolean;"
    summary: "Shapes Text with the current canvas font and Layout configuration."
    parameters:
      - name: Text
        type: string
        description: "Input text string to shape."
      - name: Layout
        type: TTextLayout
        description: "Layout configuration supplying Kerning, SingleLine, and OpenType Features."
      - name: ShapedRun
        type: TShapedGlyphRun32
        description: "Receives the shaped glyph IDs, cluster mappings, advances, and 2D GPOS offsets."
---

## Description

`ShapeText` delegates to `ITextShapingSupport.ShapeText` on the target [[Bitmap]] backend to perform full OpenType `GSUB`/`GPOS` shaping (ligatures, kerning, mark attachment, and script-specific substitutions).

Use `ShapeText` together with [[RenderShapedGlyph]] when implementing custom text placement (such as text along a path, per-cluster rotation, or SVG `<text>`/`<tspan>` rendering).
