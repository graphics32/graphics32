---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.ProfileBinding
kind: Method
scope: Public
declaration: "class function ProfileBinding(Registry: TFunctionRegistry; const Binding: IBindingInfo; AForce: Boolean = False): Boolean; static;"
summary: "Profiles a single binding (including bmExplicit bindings) and rebinds it to the winning variant."
parameters:
  - name: Registry
    type: TFunctionRegistry
    description: "Registry owning the binding."
  - name: Binding
    type: IBindingInfo
    description: "Binding to profile and rebind."
  - name: AForce
    type: Boolean
    description: "If `True`, ignores cached scores and runs a fresh live benchmark. Default is `False`."
returns:
  - type: Boolean
    description: "`True` if valid scores were loaded or measured and the binding was rebound; otherwise `False`."
seealso:
  - "[[IBindingProfilerEngine.ProfileBinding]]"
  - "[[TBindingProfiler.ProfileRegistry]]"
---

## Description

`ProfileBinding` profiles `Binding` (regardless of whether its [[IBindingInfo.BenchmarkMode]] is `bmAuto` or `bmExplicit`), saves any newly measured scores to the cache, and immediately rebinds `Binding.BindVariable^` to the fastest variant.
