---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingProfilerEngine
entity: IBindingProfilerEngine.ClearCache
kind: Method
scope: Public
declaration: "procedure ClearCache;"
summary: "Deletes persisted profile cache data for the current environment and clears all in-memory scores."
seealso:
  - "[[TFunctionRegistry.ReprofileAll]]"
  - "[[TBindingProfiler.ClearCache]]"
---

## Description

`ClearCache` removes the persisted cache file for the current environment fingerprint, clears all [[IFunctionInfo.ProfileScore]] and [[IBindingInfo.ProfiledSignature]] values across registered registries, and marks affected bindings with `NeedRebind := True`.
