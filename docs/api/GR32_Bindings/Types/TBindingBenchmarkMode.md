---
layout: doc
docType: api
unit: GR32_Bindings
entity: TBindingBenchmarkMode
kind: Type
declaration: "type TBindingBenchmarkMode = (bmAuto, bmExplicit);"
summary: "Controls whether a binding's benchmark is executed automatically or only on explicit request."
seealso:
  - "[[IBindingInfo.BenchmarkMode]]"
  - "[[IBindingInfo.RegisterBenchmark]]"
  - "[[IBindingProfilerEngine]]"
---

## Description

`TBindingBenchmarkMode` determines when the profiler engine runs live benchmarks for a binding that has a registered [[TBindingBenchmark]].

| Value | Description |
| --- | --- |
| `bmAuto` | Profiled automatically during deferred startup ([[TFunctionRegistry.EnsureProfiled]]) and on-demand [[IBindingInfo.Rebind]] calls after deferred profiling has completed. |
| `bmExplicit` | Never profiled automatically. Previously cached scores are still loaded if present, but live benchmarking only runs when explicitly requested (e.g., via [[IBindingProfilerEngine.ProfileBinding]], [[TFunctionRegistry.ProfileAll]], or `AIncludeExplicit = True`). |
