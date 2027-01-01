---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.HasName
kind: Property
scope: Public
declaration: "property HasName: Boolean read GetHasName;"
summary: "Indicates whether an explicit Name has been assigned to this implementation."
seealso:
  - "[[IFunctionInfo.Name]]"
---

## Description

`HasName` returns `True` if a non-empty name was explicitly assigned via [[IFunctionInfo.Name]], and `False` if `Name` would fall back to a pointer address string.
