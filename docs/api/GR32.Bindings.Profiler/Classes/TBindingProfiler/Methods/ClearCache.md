---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.ClearCache
kind: Method
scope: Public
declaration: "class procedure ClearCache; static;"
summary: "Deletes the persisted cache file for the current environment and clears all in-memory profile scores."
seealso:
  - "[[IBindingProfilerEngine.ClearCache]]"
  - "[[TBindingProfiler.ReprofileAll]]"
---

## Description

`ClearCache` deletes [[TBindingProfiler.CurrentCacheFileName]] if it exists, discards the in-memory INI cache, resets `ProfiledSignature` and `ProfileScore` across all bindings in [[TFunctionRegistry.BindingRegistries]], and marks those bindings with `NeedRebind := True`.
