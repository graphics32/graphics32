---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.Name
kind: Property
scope: Public
declaration: "property Name: string read GetName write SetName;"
summary: "Optional human-readable name for this binding, or a fallback hex address string if unnamed."
seealso:
  - "[[IBindingInfo.HasName]]"
  - "[[TFunctionRegistry.FindBinding]]"
---

## Description

`Name` identifies the binding in human-readable form (for example, `'CombineMem'`). If no explicit name was assigned, reading `Name` returns `@<hex-address>`.

::: info Profiling Requirement
A binding must have an explicit `Name` (`HasName = True`) to participate in run-time profiling and INI cache persistence.
:::
