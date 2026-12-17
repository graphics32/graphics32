---
layout: doc
docType: api
unit: GR32_Paths
parent: TCanvas32
entity: TCanvas32.RenderShapedGlyph
kind: Method
summary: "Appends the vector outline of a single shaped font GlyphID to the canvas path."
overloads:
  - signature: "procedure RenderShapedGlyph(GlyphID: Cardinal; X, Y: TFloat);"
    summary: "Appends the outline of GlyphID at baseline position (X, Y)."
    parameters:
      - name: GlyphID
        type: Cardinal
        description: "Font glyph index obtained from TShapedGlyph32.GlyphID or IFontFace32.GetGlyphID."
      - name: X, Y
        type: TFloat
        description: "Baseline placement coordinates. When placing a TShapedGlyph32, pass (PenX + Glyph.AdvanceOffset, BaselineY - Glyph.AscenderOffset)."
---

## Description

`RenderShapedGlyph` appends the vector outline contours of a single font glyph index (`GlyphID`) to the active canvas path via `ITextShapingSupport.GetGlyphOutline`.

Note that `Y` is the **baseline** Y coordinate, and `TShapedGlyph32.AscenderOffset` is positive upwards, so each glyph in a shaped run is positioned at `(PenX + Glyph.AdvanceOffset, BaselineY - Glyph.AscenderOffset)`.

Wrap multiple `RenderShapedGlyph` calls in `BeginUpdate` / `EndUpdate` to batch consecutive glyphs into a single polypolygon before rasterization.
