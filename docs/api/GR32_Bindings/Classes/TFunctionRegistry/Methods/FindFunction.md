---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.FindFunction
kind: Method
scope: Public
summary: "Deprecated convenience method to find the winning function pointer for a binding."
overloads:
  - signature: "function FindFunction(FunctionID: NativeInt; PriorityCallback: TFunctionPriority = nil): Pointer; overload; deprecated 'Use Bindings[].FindFunction';"
    summary: "Finds the best implementation pointer for the binding identified by FunctionID."
    parameters:
      - name: FunctionID
        type: NativeInt
        description: "Identifier of the target binding."
      - name: PriorityCallback
        type: TFunctionPriority
        description: "Optional custom priority callback."
    returns:
      - type: Pointer
        description: "Pointer to the winning implementation, or `nil`."
  - signature: "function FindFunction(BindVariable: PPointer; PriorityCallback: TFunctionPriority = nil): Pointer; overload; deprecated 'Use Bindings[].FindFunction';"
    summary: "Finds the best implementation pointer for the binding identified by BindVariable."
    parameters:
      - name: BindVariable
        type: PPointer
        description: "Pointer to the bound delegate."
      - name: PriorityCallback
        type: TFunctionPriority
        description: "Optional custom priority callback."
    returns:
      - type: Pointer
        description: "Pointer to the winning implementation, or `nil`."
seealso:
  - "[[IBindingInfo.FindFunction]]"
  - "[[TFunctionRegistry.Bindings]]"
---

## Description

::: warning Deprecated
`TFunctionRegistry.FindFunction` is deprecated. Use `Registry[BindVariable].FindFunction(PriorityCallback)` ([[IBindingInfo.FindFunction]]) instead.
:::
