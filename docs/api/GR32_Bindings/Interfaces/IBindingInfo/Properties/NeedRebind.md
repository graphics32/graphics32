---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.NeedRebind
kind: Property
scope: Public
declaration: "property NeedRebind: boolean read GetNeedRebind write SetNeedRebind;"
summary: "Indicates whether this binding has been modified and requires rebinding."
seealso:
  - "[[IBindingInfo.Rebind]]"
  - "[[TFunctionRegistry.NeedRebind]]"
---

## Description

`NeedRebind` is set to `True` when the binding is created, when a new implementation is added, when a benchmark is registered or versioned, or when any child [[IFunctionInfo]] has its `Enabled`, `Priority`, or `Flags` modified. Calling [[IBindingInfo.Rebind]] resets `NeedRebind` to `False`.
