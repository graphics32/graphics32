---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.Enabled
kind: Property
scope: Public
declaration: "property Enabled: boolean read GetEnabled write SetEnabled;"
summary: "Controls whether this implementation is eligible for binding selection. Default is True."
seealso:
  - "[[IBindingInfo.Rebind]]"
  - "[[IBindingInfo.NeedRebind]]"
---

## Description

`Enabled` allows temporarily enabling or disabling an individual implementation without removing it from its [[IBindingInfo]]. Changing `Enabled` sets `Binding.NeedRebind := True`.

When a profiled winning variant is disabled and the binding is rebound, selection automatically picks the next-fastest enabled variant using its already-stored [[IFunctionInfo.ProfileScore]] without re-running benchmarks.
