---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.ReprofileAll
kind: Method
scope: Public
declaration: "class procedure ReprofileAll(AClearCache: Boolean = False; AIncludeExplicit: Boolean = False);"
summary: "Forces fresh run-time profiling of benchmarkable bindings across all registered registries."
parameters:
  - name: AClearCache
    type: Boolean
    description: "If `True`, deletes the persisted cache file and clears existing scores before re-profiling. Default is `False`."
  - name: AIncludeExplicit
    type: Boolean
    description: "If `True`, also benchmarks bindings with `BenchmarkMode = bmExplicit`. Default is `False`."
seealso:
  - "[[TFunctionRegistry.EnsureProfiled]]"
  - "[[TBindingProfiler.ReprofileAll]]"
---

## Description

`ReprofileAll` marks deferred profiling as complete, optionally clears the profile cache via [[IBindingProfilerEngine.ClearCache]], and invokes `ProfilerEngine.ProfileAll(True, AIncludeExplicit)` under the internal profiling lock. Does nothing if [[TFunctionRegistry.ProfilerEngine]] is `nil` or disabled.
