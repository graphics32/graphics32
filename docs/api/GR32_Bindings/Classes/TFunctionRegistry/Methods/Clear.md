---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.Clear
kind: Method
scope: Public
declaration: "procedure Clear;"
summary: "Removes all registered bindings from this registry."
seealso:
  - "[[TFunctionRegistry.RegisterBinding]]"
---

## Description

`Clear` empties the internal binding dictionary, releasing all [[IBindingInfo]] references held by this registry. Bound delegates are not modified.
