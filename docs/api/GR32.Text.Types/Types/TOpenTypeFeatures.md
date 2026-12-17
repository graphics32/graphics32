---
layout: doc
docType: api
unit: GR32.Text.Types
entity: TOpenTypeFeatures
kind: Type
declaration: "TOpenTypeFeatures = record ... end;"
summary: "Collection of OpenType feature tags and enabled states / parameter values for text shaping."
seealso:
  - "TOpenTypeTag"
  - "[OpenType Feature Tags registry](https://learn.microsoft.com/en-us/typography/opentype/spec/featuretags)"
---

## Description

`TOpenTypeFeatures` stores an unordered set of OpenType feature tags (`TOpenTypeTag`), each associated with a `Cardinal` parameter value (`0` = disabled, `1` = enabled, `> 1` = alternate index for features such as `salt`, `cv01`–`cv99`, `nalt`, or `swsh`).

For the common boolean case, use the default `Enabled[Tag]` indexer, `Add`, `Remove`, `in`, and `+` operators:

```pascal
Layout := DefaultTextLayout;
Layout.Features[OT_TAG_LIGA] := False;  // Disable standard ligatures
Layout.Features[OT_TAG_SMCP] := True;   // Enable small capitals
Layout.Features['swsh'] := True;        // Enable swash
```

For alternate-substitution features that accept a numeric index `> 1`, use the `Parameter[Tag]` property or `Add(Tag, Value)`:

```pascal
Layout.Features.Parameter['salt'] := 2; // Select 2nd stylistic alternate
```

Multiple enabled tags can also be assigned or combined directly:

```pascal
Layout.Features := TTableNames.Create('smcp', 'tnum');
Layout.Features := Layout.Features + 'onum';
```
