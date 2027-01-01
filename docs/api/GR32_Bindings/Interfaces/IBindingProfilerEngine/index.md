---
layout: doc
docType: api
unit: GR32_Bindings
entity: IBindingProfilerEngine
kind: Interface
declaration: "IBindingProfilerEngine = interface"
summary: "Pluggable engine interface responsible for executing binding benchmarks, persisting profile caches, and loading cached scores."
seealso:
  - "[[TFunctionRegistry.ProfilerEngine]]"
  - "[[IBindingProfiler]]"
  - "[[GR32.Bindings.Profiler]]"
---

## Description

`IBindingProfilerEngine` decouples the core [[GR32_Bindings]] registry from OS-specific profiling, CPU affinity management, and disk caching. The active engine is registered on [[TFunctionRegistry.ProfilerEngine]].

The default implementation is provided by [[GR32.Bindings.Profiler]] and is registered automatically at startup when `BINDING_PROFILING` is defined.

[members]
