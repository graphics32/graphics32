---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
entity: TBindingProfiler
kind: Class
declaration: "TBindingProfiler = class"
inheritance:
  - TBindingProfiler
summary: "Static control surface for configuring, querying, and invoking the default run-time binding profiler engine."
seealso:
  - "[[IBindingProfilerEngine]]"
  - "[[TFunctionRegistry.ProfilerEngine]]"
  - "[Function Bindings Guide](/guide/function-bindings)"
---

## Description

`TBindingProfiler` exposes class methods and class properties to control the singleton [[IBindingProfilerEngine]] provided by [[GR32.Bindings.Profiler]]. Applications can use `TBindingProfiler` before the first `TCustomBitmap32` is created (or at any time at runtime) to enable/disable profiling, override the cache directory, tune the time budget or noise threshold, clear the cache, or force re-profiling.

[members]
