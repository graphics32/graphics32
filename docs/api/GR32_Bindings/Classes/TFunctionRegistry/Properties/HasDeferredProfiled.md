---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.HasDeferredProfiled
kind: Property
scope: Public
declaration: "class property HasDeferredProfiled: Boolean read GetHasDeferredProfiled;"
summary: "Indicates whether the one-time deferred profiling pass has already executed."
seealso:
  - "[[TFunctionRegistry.EnsureProfiled]]"
  - "[[TFunctionRegistry.ResetDeferredProfiling]]"
---

## Description

`HasDeferredProfiled` returns `True` once [[TFunctionRegistry.EnsureProfiled]] or [[TFunctionRegistry.ReprofileAll]] has executed, and `False` before that (or after [[TFunctionRegistry.ResetDeferredProfiling]]).

While `HasDeferredProfiled` is `False` (such as during unit `initialization`), [[IBindingInfo.Rebind]] only loads cached profiles and never runs live benchmarks. Once `True`, subsequent `Rebind` calls on `bmAuto` bindings can profile newly added variants on demand.
