---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingProfilerEngine
entity: IBindingProfilerEngine.TryLoadProfile
kind: Method
scope: Public
declaration: "function TryLoadProfile(Registry: TFunctionRegistry; const Binding: IBindingInfo): Boolean;"
summary: "Loads cached profile scores for a binding from storage without running live benchmarks."
parameters:
  - name: Registry
    type: TFunctionRegistry
    description: "Registry owning the binding."
  - name: Binding
    type: IBindingInfo
    description: "Binding whose cached profile scores should be loaded."
returns:
  - type: Boolean
    description: "`True` if valid cached scores matching the current eligible variant set were loaded; otherwise `False`."
seealso:
  - "[[IBindingProfilerEngine.ProfileBinding]]"
  - "[[IBindingInfo.Rebind]]"
---

## Description

`TryLoadProfile` attempts to populate [[IFunctionInfo.ProfileScore]] values for all eligible variants of `Binding` from the persisted profile cache. It never executes live benchmarks and is used during unit `initialization` when bindings are first resolved.
