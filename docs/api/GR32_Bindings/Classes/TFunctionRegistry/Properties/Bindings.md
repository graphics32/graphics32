---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.Bindings
kind: Property
scope: Public
aliases:
  - TFunctionRegistry.BindingsByName
  - TFunctionRegistry.BindingsByID
declaration: |
  property Bindings[BindVariable: PPointer]: IBindingInfo read GetBinding; default;
  // Delphi only:
  property Bindings[FunctionID: NativeInt]: IBindingInfo read GetBinding; default;
  property Bindings[const Name: string]: IBindingInfo read GetBinding; default;
  // FPC / C++Builder:
  property BindingsByName[const Name: string]: IBindingInfo read GetBinding;
  property BindingsByID[FunctionID: NativeInt]: IBindingInfo read GetBinding;
summary: "Default indexed property providing access to a registered IBindingInfo by BindVariable, FunctionID, or Name."
seealso:
  - "[[TFunctionRegistry.FindBinding]]"
  - "[[IBindingInfo]]"
---

## Description

`Bindings` retrieves the [[IBindingInfo]] registered under the specified `BindVariable`, `FunctionID`, or `Name`. Unlike [[TFunctionRegistry.FindBinding]], accessing a key that is not registered raises an exception.

::: info Free Pascal / C++Builder Compatibility
Because Free Pascal and C++Builder do not support overloaded default indexed properties, `Bindings[BindVariable]` is available on all compilers, while lookup by name or ID uses `BindingsByName[Name]` and `BindingsByID[FunctionID]` on FPC/BCB (or [[TFunctionRegistry.FindBinding]] portably across all compilers).
:::
