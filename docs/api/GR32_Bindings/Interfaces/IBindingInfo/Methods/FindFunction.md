---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.FindFunction
kind: Method
scope: Public
declaration: "function FindFunction(PriorityCallback: TFunctionPriority = nil): Pointer;"
summary: "Selects and returns the function pointer of the best eligible implementation without modifying BindVariable."
parameters:
  - name: PriorityCallback
    type: TFunctionPriority
    description: "Optional custom priority callback. When `nil`, uses profiled scores (if complete) or `DefaultPriority`."
returns:
  - type: Pointer
    description: "Pointer to the winning implementation, or `nil` if no enabled, supported implementation exists."
seealso:
  - "[[IBindingInfo.Rebind]]"
  - "[[TFunctionPriority]]"
  - "[[DefaultPriority]]"
---

## Description

`FindFunction` evaluates all enabled implementations registered with this binding and returns the [[IFunctionInfo.Proc]] pointer of the winning candidate without updating `BindVariable^`.

Selection rules:
1. If `PriorityCallback` is `nil` and every enabled, CPU-supported implementation has [[IFunctionInfo.HasProfileScore]] equal to `True`, the lowest `ProfileScore` wins. Any candidate within `BestScore * (1 + NoiseThreshold)` is considered tied and resolved using static `Priority` (lowest wins) and then `UInt64(InstructionSupport)` (highest wins).
2. Otherwise, each enabled candidate is scored by `PriorityCallback` (or [[DefaultPriority]] if `nil`). Candidates returning `TFunctionRegistry.INVALID_PRIORITY` are excluded. The lowest priority score wins, with equal priorities broken by the highest `UInt64(InstructionSupport)` bitmask.
