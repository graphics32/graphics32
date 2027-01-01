---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.Engine
kind: Method
scope: Public
declaration: "class function Engine: IBindingProfilerEngine; static;"
summary: "Returns the singleton IBindingProfilerEngine instance implemented by this unit."
returns:
  - type: IBindingProfilerEngine
    description: "The default profiler engine interface."
seealso:
  - "[[IBindingProfilerEngine]]"
  - "[[TFunctionRegistry.ProfilerEngine]]"
---

## Description

`Engine` lazily creates and returns the singleton [[IBindingProfilerEngine]] instance. When `BINDING_PROFILING` is defined, this instance is automatically assigned to [[TFunctionRegistry.ProfilerEngine]] during unit initialization.
