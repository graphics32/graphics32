---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.HasName
kind: Property
scope: Public
declaration: "property HasName: Boolean read GetHasName;"
summary: "Indicates whether an explicit Name has been assigned to this binding."
seealso:
  - "[[IBindingInfo.Name]]"
---

## Description

`HasName` returns `True` if a non-empty name was explicitly set on this binding via [[TFunctionRegistry.RegisterBinding]] or [[IBindingInfo.Name]].
