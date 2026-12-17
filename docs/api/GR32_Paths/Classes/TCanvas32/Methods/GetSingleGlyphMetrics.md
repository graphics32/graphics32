---
layout: doc
docType: api
unit: GR32_Paths
parent: TCanvas32
entity: TCanvas32.GetSingleGlyphMetrics
kind: Method
summary: "Retrieves intrinsic metrics for a single font GlyphID."
overloads:
  - signature: "function GetSingleGlyphMetrics(GlyphID: Cardinal; out Metrics: TGlyphMetrics32): boolean;"
    summary: "Queries intrinsic glyph metrics for GlyphID from the current font."
    parameters:
      - name: GlyphID
        type: Cardinal
        description: "Font glyph index (not a Unicode codepoint)."
      - name: Metrics
        type: TGlyphMetrics32
        description: "Receives the glyph's bounding box, bearings, and nominal advance."
---

## Description

`GetSingleGlyphMetrics` queries `ITextShapingSupport.GetSingleGlyphMetrics` on the target [[Bitmap]] backend to retrieve intrinsic glyph metrics (width, height, bearings, and nominal advance) for a specific font `GlyphID`.

This replaces the deprecated character-based `GetGlyphMetrics` method for callers working with shaped glyph runs.
