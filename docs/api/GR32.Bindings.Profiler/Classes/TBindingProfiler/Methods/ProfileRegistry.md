---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.ProfileRegistry
kind: Method
scope: Public
declaration: "class procedure ProfileRegistry(Registry: TFunctionRegistry; AForce: Boolean = False; AIncludeExplicit: Boolean = True); static;"
summary: "Profiles benchmarkable bindings in a single TFunctionRegistry and rebinds them."
parameters:
  - name: Registry
    type: TFunctionRegistry
    description: "Registry whose bindings should be profiled."
  - name: AForce
    type: Boolean
    description: "If `True`, ignores cached scores and runs fresh live benchmarks. Default is `False`."
  - name: AIncludeExplicit
    type: Boolean
    description: "If `True`, includes bindings with `BenchmarkMode = bmExplicit`. Default is `True`."
seealso:
  - "[[IBindingProfilerEngine.ProfileRegistry]]"
  - "[[TFunctionRegistry.ProfileAll]]"
---

## Description

`ProfileRegistry` profiles eligible bindings in `Registry`, updates their bound delegates to the winning variants, and persists any newly measured results to the cache file.
