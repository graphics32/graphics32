---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.Rebind
kind: Method
scope: Public
summary: "Deprecated convenience method to rebind a single binding in this registry."
overloads:
  - signature: "function Rebind(FunctionID: NativeInt; PriorityCallback: TFunctionPriority = nil): boolean; overload; deprecated 'Use Bindings[].Rebind';"
    summary: "Rebinds the binding identified by FunctionID."
    parameters:
      - name: FunctionID
        type: NativeInt
        description: "Identifier of the binding to rebind."
      - name: PriorityCallback
        type: TFunctionPriority
        description: "Optional custom priority callback."
    returns:
      - type: boolean
        description: "`True` if a valid function pointer was bound."
  - signature: "function Rebind(BindVariable: PPointer; PriorityCallback: TFunctionPriority = nil): boolean; overload; deprecated 'Use Bindings[].Rebind';"
    summary: "Rebinds the binding identified by BindVariable."
    parameters:
      - name: BindVariable
        type: PPointer
        description: "Pointer to the bound delegate."
      - name: PriorityCallback
        type: TFunctionPriority
        description: "Optional custom priority callback."
    returns:
      - type: boolean
        description: "`True` if a valid function pointer was bound."
seealso:
  - "[[IBindingInfo.Rebind]]"
  - "[[TFunctionRegistry.Bindings]]"
---

## Description

::: warning Deprecated
`TFunctionRegistry.Rebind` is deprecated. Use `Registry[BindVariable].Rebind(PriorityCallback)` ([[IBindingInfo.Rebind]]) instead.
:::
