---
layout: doc
docType: api
unit: GR32_Backends
entity: ITextShapingSupport
kind: Interface
declaration: "ITextShapingSupport = interface(IUnknown)"
summary: "Backend interface providing shaped glyph-run OpenType text shaping and glyph-ID outline/metrics access."
---

## Description

`ITextShapingSupport` exposes platform complex-text shaping (`GSUB`/`GPOS` OpenType substitutions, ligatures, kerning, and 2D mark positioning) and glyph-ID outline/metrics queries on a bitmap backend.

Backends implementing `ITextShapingSupport` (such as `TGDIBackend` on VCL and `TLCLBackend` on LCL-Win) power `TCustomCanvas32.ShapeText`, `TCustomCanvas32.RenderShapedGlyph`, `TCustomCanvas32.GetSingleGlyphMetrics`, and SVG `<text>`/`<textPath>` rendering.

## Methods

### GetFontFace
```pascal
function GetFontFace: IFontFace32;
```
Returns the backend's `IFontFace32` instance for the current font.

### GetTextShaper
```pascal
function GetTextShaper: ITextShaper32;
```
Returns the `ITextShaper32` shaper matching the backend's current font face.

### ShapeText
```pascal
function ShapeText(const Text: string; const Layout: TTextLayout; out ShapedRun: TShapedGlyphRun32): Boolean;
```
Shapes `Text` according to `Layout` (including `Layout.Kerning` and `Layout.Features`) and returns the resulting glyph IDs, cluster mappings, contextual advances, and 2D `GPOS` offsets in `ShapedRun`.

### ShapedGlyphsToPath
```pascal
procedure ShapedGlyphsToPath(Path: TCustomPath; const X, Y: TFloat; const ShapedRun: TShapedGlyphRun32);
```
Appends vector outlines for every glyph in `ShapedRun` to `Path`, starting at baseline origin `(X, Y)` and applying each glyph's `AdvanceOffset`, `AscenderOffset`, and `AdvanceX`.

### GetGlyphOutline
```pascal
function GetGlyphOutline(GlyphID: Cardinal; Path: TCustomPath; const OffsetX: TFloat = 0; const OffsetY: TFloat = 0): Boolean;
```
Appends the vector outline of a single font `GlyphID` (not a Unicode codepoint) to `Path` at baseline position `(OffsetX, OffsetY)`.

### GetSingleGlyphMetrics
```pascal
function GetSingleGlyphMetrics(GlyphID: Cardinal; out Metrics: TGlyphMetrics32): Boolean;
```
Retrieves the intrinsic `TGlyphMetrics32` (bounding box, bearings, nominal advance) for a single font `GlyphID`.
