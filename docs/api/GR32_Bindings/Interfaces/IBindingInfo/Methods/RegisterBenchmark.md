---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.RegisterBenchmark
kind: Method
scope: Public
declaration: "function RegisterBenchmark(ABenchmark: TBindingBenchmark; AVersion: Cardinal = 0; AMode: TBindingBenchmarkMode = bmAuto): IBindingInfo;"
summary: "Registers a run-time benchmark callback, version tag, and benchmark mode for this binding."
parameters:
  - name: ABenchmark
    type: TBindingBenchmark
    description: "Benchmark callback procedure to measure candidate implementations."
  - name: AVersion
    type: Cardinal
    description: "Optional revision tag used to invalidate cached profile results when implementations change. Default is `0`."
  - name: AMode
    type: TBindingBenchmarkMode
    description: "Controls whether the binding is profiled automatically (`bmAuto`) or only on explicit request (`bmExplicit`). Default is `bmAuto`."
returns:
  - type: IBindingInfo
    description: "Returns `Self` for convenient chaining."
seealso:
  - "[[TBindingBenchmark]]"
  - "[[TBindingBenchmarkMode]]"
  - "[[IBindingInfo.Benchmark]]"
---

## Description

`RegisterBenchmark` configures [[IBindingInfo.Benchmark]], [[IBindingInfo.BenchmarkVersion]], and [[IBindingInfo.BenchmarkMode]] in a single call, clears [[IBindingInfo.ProfiledSignature]], and sets [[IBindingInfo.NeedRebind]] to `True`.
