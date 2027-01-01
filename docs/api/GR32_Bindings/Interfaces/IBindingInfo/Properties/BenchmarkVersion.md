---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.BenchmarkVersion
kind: Property
scope: Public
declaration: "property BenchmarkVersion: Cardinal read GetBenchmarkVersion write SetBenchmarkVersion;"
summary: "Optional revision number used to invalidate cached profile results when implementations or benchmark workloads change."
seealso:
  - "[[IBindingInfo.RegisterBenchmark]]"
  - "[[IBindingInfo.ProfiledSignature]]"
---

## Description

`BenchmarkVersion` (default `0`) is embedded into the binding's cache signature. Incrementing `BenchmarkVersion` forces the profiler engine to discard previously cached scores for this binding even when the set of variant names and CPU requirements has not changed. Changing `BenchmarkVersion` clears [[IBindingInfo.ProfiledSignature]] and sets `NeedRebind := True`.
