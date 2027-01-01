---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.ProfilerEngine
kind: Property
scope: Public
declaration: "class property ProfilerEngine: IBindingProfilerEngine read FProfilerEngine write FProfilerEngine;"
summary: "Active IBindingProfilerEngine used for run-time profiling and profile cache loading."
seealso:
  - "[[IBindingProfilerEngine]]"
  - "[[GR32.Bindings.Profiler]]"
  - "[[TFunctionRegistry.EnsureProfiled]]"
---

## Description

`ProfilerEngine` holds the pluggable [[IBindingProfilerEngine]] implementation used by [[IBindingInfo.Rebind]], [[TFunctionRegistry.EnsureProfiled]], [[TFunctionRegistry.ProfileAll]], and [[TFunctionRegistry.ReprofileAll]].

When `BINDING_PROFILING` is defined (the default), [[GR32.Bindings.Profiler]] automatically registers [[TBindingProfiler.Engine]] here during unit initialization. Setting `ProfilerEngine := nil` disables all profiling hooks completely.
