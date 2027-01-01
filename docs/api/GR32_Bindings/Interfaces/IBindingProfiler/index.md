---
layout: doc
docType: api
unit: GR32_Bindings
entity: IBindingProfiler
kind: Interface
declaration: "IBindingProfiler = interface"
summary: "Session interface passed to a TBindingBenchmark callback to drive warmup, interleaved timing, and pause/resume control."
seealso:
  - "[[TBindingBenchmark]]"
  - "[[IBindingProfilerEngine]]"
  - "[[GR32.Bindings.Profiler]]"
---

## Description

`IBindingProfiler` is supplied to a binding's [[TBindingBenchmark]] callback during a run-time profiling session. The benchmark loops while [[IBindingProfiler.Next]] returns `True`, invoking the yielded candidate function pointer on each iteration.

For destructive or in-place benchmarks that must reset test buffers between runs, [[IBindingProfiler.Pause]] and [[IBindingProfiler.Resume]] exclude buffer-reset overhead from the measured execution time.

[members]
