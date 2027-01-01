---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.EnsureProfiled
kind: Method
scope: Public
declaration: "class procedure EnsureProfiled;"
summary: "Triggers one-time deferred run-time profiling across all registered registries if not yet completed."
seealso:
  - "[[TFunctionRegistry.HasDeferredProfiled]]"
  - "[[TFunctionRegistry.ReprofileAll]]"
  - "[[TFunctionRegistry.ResetDeferredProfiling]]"
---

## Description

`EnsureProfiled` performs a fast lock-free check on [[TFunctionRegistry.HasDeferredProfiled]]. If deferred profiling has not yet run and an enabled [[TFunctionRegistry.ProfilerEngine]] is installed, it acquires an internal lock, marks deferred profiling as complete (preventing recursion if benchmarks construct bitmaps), and calls `ProfilerEngine.ProfileAll(False)`.

Graphics32 invokes `EnsureProfiled` automatically on the first `TCustomBitmap32.Create` call so that unit `initialization` sections never run live benchmarks. Applications may also call `EnsureProfiled` explicitly at startup after configuring [[TBindingProfiler]] properties.
