---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.Benchmark
kind: Property
scope: Public
declaration: "property Benchmark: TBindingBenchmark read GetBenchmark write DoSetBenchmark;"
summary: "Optional benchmark callback used for run-time profiling of this binding's variants."
seealso:
  - "[[TBindingBenchmark]]"
  - "[[IBindingInfo.RegisterBenchmark]]"
  - "[[IBindingInfo.BenchmarkMode]]"
---

## Description

`Benchmark` holds the [[TBindingBenchmark]] procedure invoked by the profiler engine to empirically time candidate implementations. Assigning `Benchmark` clears [[IBindingInfo.ProfiledSignature]] and sets [[IBindingInfo.NeedRebind]] to `True`.
