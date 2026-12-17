---
layout: doc
docType: api
unit: GR32.Text.Types
entity: TOpenTypeTag
kind: Type
declaration: "TOpenTypeTag = record ... end;"
summary: "4-byte OpenType feature or table tag (e.g. 'kern', 'liga', 'smcp', 'tnum', 'onum')."
seealso:
  - "[OpenType Feature Tags registry](https://learn.microsoft.com/en-us/typography/opentype/spec/featuretags)"
---

## Description

`TOpenTypeTag` represents a 4-byte ASCII OpenType tag as a union of `TTableName` (`AsTableName`), `Cardinal` (`AsCardinal`), and `Integer` (`AsInteger`).

A few predefined tag constants are provided in `GR32.Text.Types`, including:
- `OT_TAG_KERN` (`'kern'`) — Kerning
- `OT_TAG_LIGA` (`'liga'`) — Standard ligatures
- `OT_TAG_CLIG` (`'clig'`) — Contextual ligatures
- `OT_TAG_DLIG` (`'dlig'`) — Discretionary ligatures
- `OT_TAG_CALT` (`'calt'`) — Contextual alternates
- `OT_TAG_SMCP` (`'smcp'`) — Small capitals
- `OT_TAG_TNUM` (`'tnum'`) — Tabular figures
- `OT_TAG_ONUM` (`'onum'`) — Oldstyle figures

Custom tags can be constructed via `TOpenTypeTag.Create(...)` or implicit conversion from `string`, `AnsiString`, `TTableName`, or `Integer` (short tags are right-padded with spaces).
