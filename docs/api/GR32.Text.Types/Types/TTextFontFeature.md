---
layout: doc
docType: api
unit: GR32.Text.Types
entity: TTextFontFeature
kind: Type
declaration: "TTextFontFeature = record Tag: TOpenTypeTag; Value: Cardinal; end;"
summary: "Configures an individual OpenType feature tag and parameter value for text shaping."
---

## Description

`TTextFontFeature` pairs an OpenType 4-byte `Tag` (`TOpenTypeTag`) with a `Value` (`0` = disabled, `1` = enabled, or an alternate index for stylistic/alternate features).

Use `MakeFontFeature(ATag, AValue)` to construct entries for `TTextLayout.Features`:

```pascal
SetLength(Layout.Features, 2);
Layout.Features[0] := MakeFontFeature(OT_TAG_LIGA, 0); // Disable standard ligatures
Layout.Features[1] := MakeFontFeature(OT_TAG_SMCP, 1); // Enable small capitals
```
