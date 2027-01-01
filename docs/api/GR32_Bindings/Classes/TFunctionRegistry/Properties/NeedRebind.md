---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.NeedRebind
kind: Property
scope: Public
declaration: "property NeedRebind: boolean read GetNeedRebind;"
summary: "Indicates whether any binding in this registry has been modified and requires rebinding."
seealso:
  - "[[IBindingInfo.NeedRebind]]"
  - "[[TFunctionRegistry.RebindAll]]"
---

## Description

`NeedRebind` returns `True` if at least one [[IBindingInfo]] in this registry has `NeedRebind = True`, and `False` when all bindings are up to date.
