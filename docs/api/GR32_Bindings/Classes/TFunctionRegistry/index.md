---
layout: doc
docType: api
unit: GR32_Bindings
entity: TFunctionRegistry
kind: Class
declaration: "TFunctionRegistry = class(TPersistent)"
inheritance:
  - TPersistent
  - TFunctionRegistry
summary: "Manages a collection of function bindings (IBindingInfo) and coordinates CPU-aware and profile-guided function dispatch."
seealso:
  - "[[IBindingInfo]]"
  - "[[IFunctionInfo]]"
  - "[[NewRegistry]]"
  - "[Function Bindings Guide](/guide/function-bindings)"
---

## Description

`TFunctionRegistry` is the central container for registering bound functions ([[IBindingInfo]]) and their candidate implementations ([[IFunctionInfo]]). Each Graphics32 subsystem (such as `GR32_Blend`, `GR32_LowLevel`, or `GR32_Resamplers`) creates a named registry via [[TFunctionRegistry.NewRegistry]] (or [[NewRegistry]]), registers its delegates with [[TFunctionRegistry.RegisterBinding]], adds CPU-specific variants via [[IBindingInfo.Add]], and binds them with [[TFunctionRegistry.RebindAll]].

All registries created with `NewRegistry` are tracked globally in [[TFunctionRegistry.BindingRegistries]] and freed automatically at shutdown.

### Class Constants

| Constant | Value | Description |
| --- | --- | --- |
| `INVALID_PRIORITY` | `MaxInt` | Sentinel priority returned by a [[TFunctionPriority]] callback to exclude an ineligible implementation. |
| `BEST_PRIORITY` | `-MaxInt` | Highest possible priority value (smallest integer). |
| `WORST_PRIORITY` | `MaxInt - 1` | Lowest valid priority value (largest integer before `INVALID_PRIORITY`). |

[members]
