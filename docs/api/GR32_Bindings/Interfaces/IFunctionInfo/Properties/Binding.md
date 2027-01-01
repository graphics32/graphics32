---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.Binding
kind: Property
scope: Public
declaration: "property Binding: IBindingInfo read GetBinding;"
summary: "Reference to the parent IBindingInfo that this implementation belongs to."
seealso:
  - "[[IBindingInfo]]"
---

## Description

`Binding` returns the owning [[IBindingInfo]] instance with which this implementation was registered via [[IBindingInfo.Add]].
