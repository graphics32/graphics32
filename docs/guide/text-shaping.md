# Text Shaping & OpenType Typography

Graphics32 renders vector text through a **glyph-based OpenType shaping pipeline** rather than mapping characters 1:1 to glyph outlines. This enables full support for:

- **OpenType `GPOS` kerning** (including modern GPOS-only fonts such as *Segoe UI* and *Calibri*)
- **Standard and contextual ligatures** (`fi`, `fl`, `ffi`, `ffl`)
- **Combining diacritics and mark stacking** with 2D `GPOS` placement offsets (`AdvanceOffset`, `AscenderOffset`)
- **Configurable OpenType feature tags** (`liga`, `smcp`, `tnum`, `onum`, `kern`, etc.)
- **TrueType (`.ttf`) and OpenType CFF (`.otf`) outlines**

The vector based rendering APIs ([[TCanvas32.RenderText]], [[TCanvas32.MeasureText]], and SVG `<text>`/`<tspan>`/`<textPath>`) use this pipeline automatically.

---

## Architecture Overview

```
UTF-16 Text
   │
   ▼
ITextShaper32.ShapeText()        ──► TShapedGlyphRun32
   │                                    ├── Glyphs: TArray<TShapedGlyph32>  (GlyphID, AdvanceX, AdvanceOffset, AscenderOffset)
   │                                    └── Clusters: TArray<TTextClusterInfo32> (UTF-16 slice ↔ glyph range, break flags)
   ▼
LayoutEngine / TCanvas32         ──► Cluster-atomic word wrap, alignment, justification
   │
   ▼
IFontFace32.GetGlyphOutline()    ──► Flattened vector contours (cached by GlyphID in TGlyphCache)
   │
   ▼
VPR Polygon Rasterizer           ──► Anti-aliased or LCD sub-pixel pixels on TBitmap32
```

All `IFontFace32` glyph methods (`GetGlyphMetrics`, `GetGlyphOutline`) take **font glyph indices** (`GlyphID`), never raw Unicode codepoints.

---

## Kerning & OpenType Feature Tags

`TTextLayout` (in `GR32.Text.Types`) exposes two controls for OpenType shaping:

- `Layout.Kerning: Boolean` — deterministically enables (`'kern' = 1`) or disables (`'kern' = 0`) font kerning.
- `Layout.Features: TOpenTypeFeatures` — collection of OpenType feature overrides applied on top of the standard defaults (`'liga' = 1`, `'clig' = 1`, `'calt' = 1`, `'kern' = Ord(Layout.Kerning)`).

```pascal
uses
  GR32, GR32_Paths, GR32_Brushes, GR32.Text.Types;

procedure RenderWithSwash(Canvas: TCanvas32; const Rect: TFloatRect);
var
  Layout: TTextLayout;
begin
  Layout := DefaultTextLayout;
  Layout.Kerning := True;

  Layout.Features['salt'] := True; // Stylistic Alternates
  Layout.Features['swsh'] := True; // Swash

  Canvas.RenderText(Rect, 'Excellence Endures', Layout);
end;
```
![RenderText with feature tags](images/rendertext-with-tags.png)

For alternate-substitution features that accept an alternate index `> 1` (such as `salt`, `cv01`–`cv99`, `nalt`, or `swsh`), set `Layout.Features.Parameter['salt'] := 2` (or call `Layout.Features.Add('salt', 2)`).

Predefined tag constants in `GR32.Text.Types` include `OT_TAG_KERN`, `OT_TAG_LIGA`, `OT_TAG_CLIG`, `OT_TAG_DLIG`, `OT_TAG_CALT`, `OT_TAG_SMCP`, `OT_TAG_TNUM`, and `OT_TAG_ONUM`. Custom 4-character tags can be passed directly as string literals (e.g. `'frac'`, `'swsh'`) via implicit conversion to `TOpenTypeTag`.

See the OpenType documentation for a list of defined feature tags: [Feature Tags](https://learn.microsoft.com/en-us/typography/opentype/spec/featuretags)

---

## Custom Glyph Placement

For custom layout scenarios—such as text along a curve, per-cluster rotation, or SVG rendering—use [[TCustomCanvas32.ShapeText]]` and [[TCustomCanvas32.RenderShapedGlyph|RenderShapedGlyph]]`:

```pascal
var
  Layout: TTextLayout;
  Run: TShapedGlyphRun32;
  PenX, BaselineY: TFloat;
  i: Integer;
begin
  Layout := DefaultTextLayout;
  Layout.SingleLine := True;

  if Canvas.ShapeText('AVATAR fi cafe'#$0301, Layout, Run) then
  begin
    PenX := 20.0;
    BaselineY := 80.0;

    Canvas.BeginUpdate;
    try
      for i := 0 to High(Run.Glyphs) do
      begin
        // AscenderOffset is positive upwards, so subtract it from BaselineY
        Canvas.RenderShapedGlyph(
          Run.Glyphs[i].GlyphID,
          PenX + Run.Glyphs[i].AdvanceOffset,
          BaselineY - Run.Glyphs[i].AscenderOffset);
        PenX := PenX + Run.Glyphs[i].AdvanceX;
      end;
    finally
      Canvas.EndUpdate;
    end;
  end;
end;
```
![ShapeText and RenderShapedGlyph](images/ShapeText-RenderShapedGlyph.png)
Wrapping consecutive `RenderShapedGlyph` calls in `BeginUpdate` / `EndUpdate` batches all glyph contours into a single polypolygon before rasterization.

---

## Windows Text Providers

On Windows (`GR32.Text.Win`), Graphics32 ships with two built-in shaping and outline providers:

| Provider | Enum Value | Notes |
| :--- | :--- | :--- |
| **Auto (default)** | `wtpAuto` | Uses DirectWrite as primary provider with transparent per-font fallback to Uniscribe + GDI. |
| **DirectWrite** | `wtpDirectWrite` | Dynamic `dwrite.dll` (`IDWriteTextAnalyzer` + `IDWriteFontFace`). Supports `.ttf` and CFF `.otf` outlines. |
| **Uniscribe + GDI** | `wtpUniscribeGDI` | Dynamic `usp10.dll` (`ScriptShapeOpenType` / `ScriptPlaceOpenType`) + `GetGlyphOutlineW(GGO_GLYPH_INDEX)`. |

You can inspect or switch the active provider at runtime:

```pascal
uses
  GR32.Text.Win;

SetWindowsTextProvider(wtpUniscribeGDI); // or wtpDirectWrite, wtpAuto
```

See the `Examples/Drawing/TextVPR` demo for an interactive showcase of OpenType feature toggles, combining marks, GPOS kerning, and live provider switching.

---

## Implementing Custom Providers (Non-Windows / Cross-Platform)

Graphics32's layout engine (`GR32.Text.Layout.pas`) depends only on two platform-independent interfaces defined in `GR32.Text.FontFace.pas`:

1. **`IFontFace32`** — Maps Unicode codepoints to glyph IDs (`GetGlyphID`, `GetGlyphIDs`), returns font metrics (`GetFontFaceMetrics`), intrinsic glyph metrics (`GetGlyphMetrics`), and vector outlines (`GetGlyphOutline`) by `GlyphID`.
2. **`ITextShaper32`** — Shapes a UTF-16 slice into a `TShapedGlyphRun32` (glyph IDs, contextual advances, 2D `GPOS` offsets, and cluster break flags).

To plug in an alternative engine (for example, HarfBuzz + FreeType on Linux, or CoreText on macOS), implement `IFontFace32` and `ITextShaper32` and pass them to `LayoutEngine.TextToPath`, or expose them through your backend's `ITextShapingSupport` implementation. For simple 1:1 `cmap` fallback without complex shaping, `TNominalTextShaper32` (in `GR32.Text.FontFace.pas`) works with any `IFontFace32` implementation out of the box.
