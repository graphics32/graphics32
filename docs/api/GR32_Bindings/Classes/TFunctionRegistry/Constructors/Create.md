---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.Create
kind: Constructor
scope: Public
declaration: "constructor Create; virtual;"
summary: "Creates a standalone TFunctionRegistry instance."
seealso:
  - "[[TFunctionRegistry.NewRegistry]]"
  - "[[NewRegistry]]"
---

## Description

`Create` initializes a new `TFunctionRegistry` with an empty binding dictionary. Unlike [[TFunctionRegistry.NewRegistry]], a registry created directly with `Create` is not added to [[TFunctionRegistry.BindingRegistries]] and must be freed by the caller.
