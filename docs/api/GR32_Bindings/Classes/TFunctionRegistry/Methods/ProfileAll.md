---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.ProfileAll
kind: Method
scope: Public
declaration: "procedure ProfileAll(AForce: Boolean = False; AIncludeExplicit: Boolean = True);"
summary: "Profiles benchmarkable bindings in this registry and rebinds them to their fastest variants."
parameters:
  - name: AForce
    type: Boolean
    description: "If `True`, ignores cached scores and runs fresh live benchmarks. Default is `False`."
  - name: AIncludeExplicit
    type: Boolean
    description: "If `True`, includes bindings with `BenchmarkMode = bmExplicit`. Default is `True`."
seealso:
  - "[[IBindingProfilerEngine.ProfileRegistry]]"
  - "[[TFunctionRegistry.ReprofileAll]]"
---

## Description

`ProfileAll` delegates to `ProfilerEngine.ProfileRegistry(Self, AForce, AIncludeExplicit)` if [[TFunctionRegistry.ProfilerEngine]] is assigned and enabled.
