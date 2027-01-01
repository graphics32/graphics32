---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.RebindAll
kind: Method
scope: Public
summary: "Rebinds all registered bindings in this registry."
overloads:
  - signature: "procedure RebindAll(PriorityCallback: TFunctionPriority = nil; AForce: boolean = False); overload;"
    summary: "Rebinds all bindings in this registry using an optional PriorityCallback."
    parameters:
      - name: PriorityCallback
        type: TFunctionPriority
        description: "Optional custom priority callback. Pass `nil` for default resolution."
      - name: AForce
        type: boolean
        description: "If `True`, rebinds even bindings whose `NeedRebind` is `False`. Default is `False`."
  - signature: "procedure RebindAll(AForce: boolean; PriorityCallback: TFunctionPriority = nil); overload; deprecated 'Use RebindAll(PriorityCallback, AForce)';"
    summary: "Deprecated overload with reversed parameter order."
    parameters:
      - name: AForce
        type: boolean
        description: "If `True`, forces rebinding of all bindings."
      - name: PriorityCallback
        type: TFunctionPriority
        description: "Optional custom priority callback."
seealso:
  - "[[IBindingInfo.Rebind]]"
  - "[[TFunctionRegistry.NeedRebind]]"
---

## Description

`RebindAll` iterates over every [[IBindingInfo]] in this registry and calls [[IBindingInfo.Rebind]] with `PriorityCallback` and `AForce`.

::: warning Deprecated Overload
The `RebindAll(AForce, PriorityCallback)` overload is deprecated. Use `RebindAll(PriorityCallback, AForce)` instead.
:::
