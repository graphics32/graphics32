---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.FunctionID
kind: Property
scope: Public
declaration: "property FunctionID: NativeInt read GetFunctionID;"
summary: "Unique integer or pointer-derived identifier for this binding within its TFunctionRegistry."
seealso:
  - "[[TFunctionRegistry.RegisterBinding]]"
  - "[[TFunctionRegistry.FindBinding]]"
---

## Description

`FunctionID` uniquely identifies the binding inside its owning [[TFunctionRegistry]]. When registered via `RegisterBinding(BindVariable, Name)`, `FunctionID` is set to `NativeInt(BindVariable)`.
