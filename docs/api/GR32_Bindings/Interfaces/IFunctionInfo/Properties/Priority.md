---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.Priority
kind: Property
scope: Public
declaration: "property Priority: Integer read GetPriority write SetPriority;"
summary: "Static priority value for this implementation, where smaller values represent higher priority."
seealso:
  - "[[Binding Priority Constants]]"
  - "[[DefaultPriorityProc]]"
  - "[[IBindingInfo.NeedRebind]]"
---

## Description

`Priority` determines relative precedence when evaluated by [[DefaultPriorityProc]] (and when breaking ties within the profiler's [[IBindingProfilerEngine.NoiseThreshold]]). Smaller values indicate higher priority (see [[Binding Priority Constants]]).

Changing `Priority` automatically sets `Binding.NeedRebind := True`.
