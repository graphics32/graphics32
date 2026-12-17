---
layout: doc
docType: api
unit: GR32.Text.Types
entity: TOpenTypeTag
kind: Type
declaration: "TOpenTypeTag = packed record ... end;"
summary: "4-byte OpenType feature or table tag (e.g. 'kern', 'liga', 'smcp', 'tnum', 'onum')."
seealso:
  - "[OpenType Feature Tags registry](https://learn.microsoft.com/en-us/typography/opentype/spec/featuretags)"
---

## Description

`TOpenTypeTag` represents a 4-byte ASCII OpenType tag as a union of `array[0..3] of AnsiChar`, `Cardinal` (`AsCardinal`), and `TByte4` (`AsBytes`).

A few predefined tag constants are provided in `GR32.Text.Types`, including:
- `OT_TAG_KERN` (`'kern'`) — Kerning
- `OT_TAG_LIGA` (`'liga'`) — Standard ligatures
- `OT_TAG_CLIG` (`'clig'`) — Contextual ligatures
- `OT_TAG_DLIG` (`'dlig'`) — Discretionary ligatures
- `OT_TAG_CALT` (`'calt'`) — Contextual alternates
- `OT_TAG_SMCP` (`'smcp'`) — Small capitals
- `OT_TAG_TNUM` (`'tnum'`) — Tabular figures
- `OT_TAG_ONUM` (`'onum'`) — Oldstyle figures

Use `MakeOpenTypeTag` / `TryParseOpenTypeTag` (or implicit conversion from `AnsiString`) to construct custom tags.
