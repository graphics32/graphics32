---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingProfiler
entity: IBindingProfiler.Pause
kind: Method
scope: Public
declaration: "procedure Pause;"
summary: "Temporarily pauses the active invocation timer."
seealso:
  - "[[IBindingProfiler.Resume]]"
  - "[[IBindingProfiler.Next]]"
---

## Description

`Pause` halts the high-resolution timer for the current candidate invocation. Use `Pause` and [[IBindingProfiler.Resume]] inside a [[TBindingBenchmark]] loop when in-place or destructive operations require reinitializing test buffers between iterations without skewing timing measurements.
