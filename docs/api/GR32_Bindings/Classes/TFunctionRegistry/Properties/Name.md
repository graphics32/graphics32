---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.Name
kind: Property
scope: Public
declaration: "property Name: string read FName write FName;"
summary: "Optional name identifying this registry (typically the owning unit name)."
seealso:
  - "[[TFunctionRegistry.NewRegistry]]"
  - "[[TFunctionRegistry.FindRegistry]]"
---

## Description

`Name` identifies the registry for diagnostics, [[TFunctionRegistry.FindRegistry]] lookups, and profile cache section naming (`[<RegistryName>.<BindingName>]`).
