---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.Name
kind: Property
scope: Public
declaration: "property Name: string read GetName write DoSetName;"
summary: "Human-readable name identifying this implementation, or a fallback hex address string if unnamed."
seealso:
  - "[[IFunctionInfo.HasName]]"
  - "[[IBindingInfo.FindImplementation]]"
---

## Description

`Name` holds an optional descriptive name for the implementation (e.g., `'CombineMem_SSE2'`). If no explicit name has been assigned, reading `Name` returns a fallback string formatted as `@<hex-address>`.

::: info Profiling Requirement
Run-time profiling requires every eligible variant of a binding to have an explicit `Name` (i.e. `HasName = True`) so stable keys—not transient pointer addresses—are stored in the profile cache.
:::
