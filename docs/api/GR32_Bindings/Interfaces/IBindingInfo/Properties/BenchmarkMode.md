---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.BenchmarkMode
kind: Property
scope: Public
declaration: "property BenchmarkMode: TBindingBenchmarkMode read GetBenchmarkMode write SetBenchmarkMode;"
summary: "Controls whether this binding is profiled automatically (bmAuto) or only when explicitly requested (bmExplicit)."
seealso:
  - "[[TBindingBenchmarkMode]]"
  - "[[IBindingInfo.RegisterBenchmark]]"
---

## Description

`BenchmarkMode` defaults to `bmAuto`. Set to `bmExplicit` for heavy or specialized bindings that should not run during automatic deferred startup profiling, while still allowing cached scores to be loaded and explicit profiling to be triggered on demand.
