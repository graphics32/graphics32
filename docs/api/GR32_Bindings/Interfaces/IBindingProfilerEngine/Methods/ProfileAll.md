---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingProfilerEngine
entity: IBindingProfilerEngine.ProfileAll
kind: Method
scope: Public
declaration: "procedure ProfileAll(AForce: Boolean = False; AIncludeExplicit: Boolean = False);"
summary: "Profiles benchmarkable bindings across all registered TFunctionRegistry instances."
parameters:
  - name: AForce
    type: Boolean
    description: "If `True`, forces fresh live benchmarking even when cached scores exist. Default is `False`."
  - name: AIncludeExplicit
    type: Boolean
    description: "If `True`, includes bindings with `BenchmarkMode = bmExplicit`. Default is `False`."
seealso:
  - "[[TFunctionRegistry.EnsureProfiled]]"
  - "[[TFunctionRegistry.ReprofileAll]]"
---

## Description

`ProfileAll` iterates over all registries in [[TFunctionRegistry.BindingRegistries]], profiles every eligible binding, rebinds the winning implementations, and atomically persists updated scores to the cache. Called automatically by [[TFunctionRegistry.EnsureProfiled]] on first `TCustomBitmap32` creation.
