---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingProfilerEngine
entity: IBindingProfilerEngine.Enabled
kind: Property
scope: Public
declaration: "property Enabled: Boolean read GetEnabled write SetEnabled;"
summary: "Enables or disables run-time profiling and profile cache loading."
seealso:
  - "[[TBindingProfiler.Enabled]]"
---

## Description

When `Enabled` is `False`, the profiler engine neither loads cached profiles nor runs live benchmarks, causing binding resolution to use static priorities and CPU feature checks only.
