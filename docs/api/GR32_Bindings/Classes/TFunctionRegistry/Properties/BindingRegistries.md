---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.BindingRegistries
kind: Property
scope: Public
declaration: "class property BindingRegistries: TObjectList<TFunctionRegistry> read FBindingRegistries;"
summary: "Global list of all TFunctionRegistry instances created via NewRegistry."
seealso:
  - "[[TFunctionRegistry.NewRegistry]]"
  - "[[TFunctionRegistry.FindRegistry]]"
---

## Description

`BindingRegistries` exposes the global `TObjectList<TFunctionRegistry>` that owns every registry created through [[TFunctionRegistry.NewRegistry]] (or [[NewRegistry]]). It may be `nil` if no registries have been created yet.
