---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.FindBinding
kind: Method
scope: Public
summary: "Looks up a registered IBindingInfo by Name, BindVariable, or FunctionID without raising an exception if not found."
overloads:
  - signature: "function FindBinding(const Name: string): IBindingInfo; overload;"
    summary: "Finds a binding by its exact Name."
    parameters:
      - name: Name
        type: string
        description: "Binding name to search for (case-sensitive)."
    returns:
      - type: IBindingInfo
        description: "The matching [[IBindingInfo]], or `nil` if not found."
  - signature: "function FindBinding(BindVariable: PPointer): IBindingInfo; overload;"
    summary: "Finds a binding by its BindVariable pointer."
    parameters:
      - name: BindVariable
        type: PPointer
        description: "Address of the delegate (`@@MyProc`)."
    returns:
      - type: IBindingInfo
        description: "The matching [[IBindingInfo]], or `nil` if not found."
  - signature: "function FindBinding(FunctionID: NativeInt): IBindingInfo; overload;"
    summary: "Finds a binding by its FunctionID key."
    parameters:
      - name: FunctionID
        type: NativeInt
        description: "Integer or pointer-derived function ID."
    returns:
      - type: IBindingInfo
        description: "The matching [[IBindingInfo]], or `nil` if not found."
seealso:
  - "[[TFunctionRegistry.Bindings]]"
  - "[[TFunctionRegistry.RegisterBinding]]"
---

## Description

`FindBinding` searches this registry for an [[IBindingInfo]] matching the supplied key and returns `nil` if no match exists. In contrast, the indexed [[TFunctionRegistry.Bindings]] property raises an exception when the key is not registered.
