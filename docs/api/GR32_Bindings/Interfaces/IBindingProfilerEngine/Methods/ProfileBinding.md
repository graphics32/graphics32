---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingProfilerEngine
entity: IBindingProfilerEngine.ProfileBinding
kind: Method
scope: Public
declaration: "function ProfileBinding(Registry: TFunctionRegistry; const Binding: IBindingInfo; AForce: Boolean = False): Boolean;"
summary: "Profiles a single binding if eligible, updates candidate scores, and persists the results to cache."
parameters:
  - name: Registry
    type: TFunctionRegistry
    description: "Registry owning the binding."
  - name: Binding
    type: IBindingInfo
    description: "Binding to profile."
  - name: AForce
    type: Boolean
    description: "If `True`, ignores in-memory and on-disk cached scores and runs a fresh live benchmark. Default is `False`."
returns:
  - type: Boolean
    description: "`True` if valid scores were loaded or measured; `False` if the binding is ineligible or benchmarking failed."
seealso:
  - "[[IBindingProfilerEngine.ProfileRegistry]]"
  - "[[IBindingProfilerEngine.TryLoadProfile]]"
---

## Description

`ProfileBinding` collects eligible (CPU-supported, named) implementations for `Binding`. When `AForce` is `False`, it reuses matching in-memory or cached scores; otherwise it executes `Binding.Benchmark`, assigns the resulting [[IFunctionInfo.ProfileScore]] values, updates [[IBindingInfo.ProfiledSignature]], and persists the cache.
