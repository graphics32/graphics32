---
layout: doc
docType: api
unit: GR32_Bindings
entity: IBindingInfo
kind: Interface
declaration: "IBindingInfo = interface"
summary: "Represents a single bound function variable, its registered candidate implementations, benchmark metadata, and rebinding operations."
seealso:
  - "[[TFunctionRegistry]]"
  - "[[IFunctionInfo]]"
  - "[[TFunctionRegistry.RegisterBinding]]"
---

## Description

`IBindingInfo` provides access to the metadata and candidate implementations ([[IFunctionInfo]]) of a single bound function within a [[TFunctionRegistry]].

A binding links a delegate (referenced by [[IBindingInfo.BindVariable]]) to one or more implementations registered via [[IBindingInfo.Add]]. Calling [[IBindingInfo.Rebind]] evaluates the eligible implementations—using run-time profile scores when available, or static priority and CPU instruction support—and writes the winning function pointer into `BindVariable^`.

[members]
