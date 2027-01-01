---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.Flags
kind: Property
scope: Public
declaration: "property Flags: Cardinal read GetFlags write DoSetFlags;"
summary: "Optional user-defined bitmask flags for use in custom TFunctionPriority callbacks."
seealso:
  - "[[TFunctionPriority]]"
  - "[[IBindingInfo.NeedRebind]]"
---

## Description

`Flags` stores an arbitrary 32-bit user-defined value that custom [[TFunctionPriority]] callbacks can inspect when scoring implementations (for example, to prefer or exclude precision modes or experimental variants). Modifying `Flags` sets `Binding.NeedRebind := True`.
