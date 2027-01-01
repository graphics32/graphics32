---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.BindVariable
kind: Property
scope: Public
declaration: "property BindVariable: PPointer read GetBindVariable;"
summary: "Pointer to the delegate that receives the bound implementation address."
seealso:
  - "[[IBindingInfo.Rebind]]"
  - "[[TFunctionRegistry.RegisterBinding]]"
---

## Description

`BindVariable` holds the address of the delegate (typically passed as `@@MyProcVar`) that [[IBindingInfo.Rebind]] updates with the winning implementation's [[IFunctionInfo.Proc]] pointer.
