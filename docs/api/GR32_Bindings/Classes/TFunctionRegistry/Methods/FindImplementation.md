---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.FindImplementation
kind: Method
scope: Public
summary: "Deprecated convenience method to search all bindings in this registry for an implementation."
overloads:
  - signature: "function FindImplementation(const Name: string): IFunctionInfo; overload; deprecated 'Use Bindings[].FindImplementation';"
    summary: "Searches all bindings for an implementation with the specified Name."
    parameters:
      - name: Name
        type: string
        description: "Name of the implementation to locate."
    returns:
      - type: IFunctionInfo
        description: "The first matching [[IFunctionInfo]], or `nil`."
  - signature: "function FindImplementation(Proc: pointer): IFunctionInfo; overload; deprecated 'Use Bindings[].FindImplementation';"
    summary: "Searches all bindings for an implementation with the specified function pointer."
    parameters:
      - name: Proc
        type: Pointer
        description: "Function pointer of the implementation to locate."
    returns:
      - type: IFunctionInfo
        description: "The first matching [[IFunctionInfo]], or `nil`."
seealso:
  - "[[IBindingInfo.FindImplementation]]"
  - "[[TFunctionRegistry.Bindings]]"
---

## Description

::: warning Deprecated
`TFunctionRegistry.FindImplementation` is deprecated. Use `Registry[...].FindImplementation(...)` ([[IBindingInfo.FindImplementation]]) instead.
:::
