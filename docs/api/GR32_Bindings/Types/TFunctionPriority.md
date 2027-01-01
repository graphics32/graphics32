---
layout: doc
docType: api
unit: GR32_Bindings
entity: TFunctionPriority
kind: Type
declaration: "type TFunctionPriority = function(const Info: IFunctionInfo): Integer;"
summary: "Callback function type used to evaluate and rank candidate function implementations during binding resolution."
parameters:
  - name: Info
    type: IFunctionInfo
    description: "Metadata describing a candidate implementation."
returns:
  - type: Integer
    description: "Computed priority score (lower is better), or `TFunctionRegistry.INVALID_PRIORITY` to exclude the candidate."
seealso:
  - "[[DefaultPriorityProc]]"
  - "[[DefaultPriority]]"
  - "[[IBindingInfo.Rebind]]"
  - "[[TFunctionRegistry.RebindAll]]"
---

## Description

`TFunctionPriority` is a delegate invoked during [[IBindingInfo.FindFunction]] and [[IBindingInfo.Rebind]] to score each enabled [[IFunctionInfo]] candidate.

Lower return values indicate higher priority. Returning `TFunctionRegistry.INVALID_PRIORITY` (`MaxInt`) disqualifies the implementation. When two candidates return the same priority, the binding system prefers the candidate with the higher `UInt64(InstructionSupport)` bitmask.

Supplying a non-nil custom `TFunctionPriority` callback to `Rebind`, `RebindAll`, or `FindFunction` bypasses run-time profiled scores and evaluates candidates strictly through the callback.
