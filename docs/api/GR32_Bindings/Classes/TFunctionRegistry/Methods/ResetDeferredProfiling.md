---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.ResetDeferredProfiling
kind: Method
scope: Public
declaration: "class procedure ResetDeferredProfiling;"
summary: "Resets the one-time deferred profiling gate so a future EnsureProfiled call can execute again."
seealso:
  - "[[TFunctionRegistry.EnsureProfiled]]"
  - "[[TFunctionRegistry.HasDeferredProfiled]]"
---

## Description

`ResetDeferredProfiling` resets [[TFunctionRegistry.HasDeferredProfiled]] back to `False`. Primarily useful in test suites or diagnostic tools that need to re-trigger deferred profiling behavior.
