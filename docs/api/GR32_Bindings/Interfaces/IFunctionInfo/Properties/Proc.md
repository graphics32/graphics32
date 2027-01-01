---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.Proc
kind: Property
scope: Public
declaration: "property Proc: Pointer read GetProc;"
summary: "Raw pointer to the implementing procedure or function."
seealso:
  - "[[IBindingInfo.BindVariable]]"
  - "[[IBindingInfo.Add]]"
---

## Description

`Proc` holds the address of the routine implementing the bound function. When this variant is selected by [[IBindingInfo.Rebind]], `Proc` is written to `Binding.BindVariable^`.
