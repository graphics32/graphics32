---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingProfilerEngine
entity: IBindingProfilerEngine.ProfileRegistry
kind: Method
scope: Public
declaration: "procedure ProfileRegistry(Registry: TFunctionRegistry; AForce: Boolean = False; AIncludeExplicit: Boolean = True);"
summary: "Profiles benchmarkable bindings within a single function registry and rebinds them."
parameters:
  - name: Registry
    type: TFunctionRegistry
    description: "Registry whose bindings should be profiled."
  - name: AForce
    type: Boolean
    description: "If `True`, forces fresh live benchmarking even when cached scores exist. Default is `False`."
  - name: AIncludeExplicit
    type: Boolean
    description: "If `True`, includes bindings with `BenchmarkMode = bmExplicit`. Default is `True`."
seealso:
  - "[[IBindingProfilerEngine.ProfileAll]]"
  - "[[TFunctionRegistry.ProfileAll]]"
---

## Description

`ProfileRegistry` iterates over all bindings in `Registry` that have a registered [[IBindingInfo.Benchmark]], profiles eligible bindings (loading cached scores for `bmExplicit` bindings when `AIncludeExplicit` is `False`), updates each binding's function pointer, and saves any newly measured results to disk.
