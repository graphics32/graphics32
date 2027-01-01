---
layout: doc
docType: api
unit: GR32_Bindings
entity: DefaultPriority
kind: Variable
declaration: "var DefaultPriority: TFunctionPriority = DefaultPriorityProc;"
summary: "Global default TFunctionPriority callback used when no explicit priority callback is provided."
seealso:
  - "[[DefaultPriorityProc]]"
  - "[[TFunctionPriority]]"
  - "[[IBindingInfo.Rebind]]"
---

## Description

`DefaultPriority` holds the default [[TFunctionPriority]] function used by [[IBindingInfo.FindFunction]] and [[IBindingInfo.Rebind]] when `PriorityCallback` is `nil`. By default it points to [[DefaultPriorityProc]].

Applications can replace `DefaultPriority` globally to alter default binding selection behavior across all registries (for example, to restrict selection to Pure Pascal variants or inspect custom [[IFunctionInfo.Flags]]).
