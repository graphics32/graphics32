---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.Enabled
kind: Property
scope: Public
declaration: "class property Enabled: Boolean read GetEnabled write SetEnabled;"
summary: "Runtime enable/disable switch for the default profiler engine. Default is True."
seealso:
  - "[[IBindingProfilerEngine.Enabled]]"
  - "[[TBindingProfiler.ProfileDebugBuilds]]"
---

## Description

`Enabled` controls whether the profiler engine loads cached profiles or runs live benchmarks. Set `TBindingProfiler.Enabled := False` early in application startup (before the first `TCustomBitmap32.Create`) to disable profiling completely at runtime.
