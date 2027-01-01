---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.ReprofileAll
kind: Method
scope: Public
declaration: "class procedure ReprofileAll(AClearCache: Boolean = False; AIncludeExplicit: Boolean = False); static;"
summary: "Forces fresh run-time profiling of benchmarkable bindings across all registered registries."
parameters:
  - name: AClearCache
    type: Boolean
    description: "If `True`, clears the persisted cache file and in-memory scores before re-profiling. Default is `False`."
  - name: AIncludeExplicit
    type: Boolean
    description: "If `True`, also benchmarks bindings with `BenchmarkMode = bmExplicit`. Default is `False`."
seealso:
  - "[[TFunctionRegistry.ReprofileAll]]"
  - "[[TBindingProfiler.ProfileRegistry]]"
---

## Description

`ReprofileAll` forwards to [[TFunctionRegistry.ReprofileAll]], forcing fresh live benchmarks across all registries and persisting the updated scores to disk.
