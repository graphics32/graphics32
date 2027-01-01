---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.RegisterBinding
kind: Method
scope: Public
summary: "Registers a delegate as a function binding in this registry."
overloads:
  - signature: "function RegisterBinding(FunctionID: NativeInt; BindVariable: PPointer; const Name: string = ''): IBindingInfo; overload;"
    summary: "Registers a binding using an explicit integer FunctionID."
    parameters:
      - name: FunctionID
        type: NativeInt
        description: "Unique identifier key for this binding within the registry."
      - name: BindVariable
        type: PPointer
        description: "Address of the delegate to bind (e.g., `@@MyProc`)."
      - name: Name
        type: string
        description: "Optional human-readable binding name (required for run-time profiling)."
    returns:
      - type: IBindingInfo
        description: "The newly registered [[IBindingInfo]] interface."
  - signature: "function RegisterBinding(BindVariable: PPointer; const Name: string = ''): IBindingInfo; overload;"
    summary: "Registers a binding using NativeInt(BindVariable) as its FunctionID."
    parameters:
      - name: BindVariable
        type: PPointer
        description: "Address of the delegate to bind (e.g., `@@MyProc`)."
      - name: Name
        type: string
        description: "Optional human-readable binding name (required for run-time profiling)."
    returns:
      - type: IBindingInfo
        description: "The newly registered [[IBindingInfo]] interface."
seealso:
  - "[[IBindingInfo]]"
  - "[[IBindingInfo.Add]]"
  - "[[TFunctionRegistry.Bindings]]"
---

## Description

`RegisterBinding` creates a new [[IBindingInfo]] entry associated with `BindVariable`, stores it in the registry under `FunctionID`, and assigns `Name`.

In typical Graphics32 usage, the second overload is preferred and `Name` matches the delegate identifier:

```pascal
MyRegistry.RegisterBinding(@@MyProc, 'MyProc');
MyRegistry[@@MyProc].Add(@MyProc_Pas, [isPascal]).Name := 'MyProc_Pas';
```
