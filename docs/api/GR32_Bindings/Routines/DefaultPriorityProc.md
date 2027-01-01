---
layout: doc
docType: api
unit: GR32_Bindings
entity: DefaultPriorityProc
kind: Function
declaration: "function DefaultPriorityProc(const Info: IFunctionInfo): Integer;"
summary: "Default TFunctionPriority implementation that filters by host CPU instruction support and returns the implementation's static Priority."
parameters:
  - name: Info
    type: IFunctionInfo
    description: "Candidate implementation metadata to evaluate."
returns:
  - type: Integer
    description: "`Info.Priority` if all required CPU instruction sets are supported by the host; otherwise `TFunctionRegistry.INVALID_PRIORITY`."
seealso:
  - "[[DefaultPriority]]"
  - "[[TFunctionPriority]]"
  - "[[GR32_System.CPU]]"
---

## Description

`DefaultPriorityProc` is the built-in priority evaluator assigned to [[DefaultPriority]]. It checks whether `Info.InstructionSupport` is a subset of `GR32_System.CPU.InstructionSupport`.

If `isReference` is present in `Info.InstructionSupport`, it is treated as implying `isPascal`. If the host CPU supports all required instruction sets, `Info.Priority` is returned; otherwise `TFunctionRegistry.INVALID_PRIORITY` is returned to exclude the variant.
