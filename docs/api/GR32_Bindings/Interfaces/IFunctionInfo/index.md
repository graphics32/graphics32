---
layout: doc
docType: api
unit: GR32_Bindings
entity: IFunctionInfo
kind: Interface
declaration: "IFunctionInfo = interface"
summary: "Describes a single registered implementation variant of a bound function, including its CPU requirements, priority, flags, and profile score."
seealso:
  - "[[IBindingInfo]]"
  - "[[IBindingInfo.Add]]"
  - "[[TFunctionPriority]]"
---

## Description

`IFunctionInfo` encapsulates the metadata for one candidate implementation of a function binding (represented by [[IBindingInfo]]). Each implementation carries its function pointer (`Proc`), required CPU instruction sets (`InstructionSupport`), static `Priority`, optional user `Flags`, `Enabled` state, optional `Name`, and optional run-time `ProfileScore`.

Modifying `Enabled`, `Priority`, or `Flags` automatically marks the owning [[IBindingInfo.NeedRebind]] as `True`.

[members]
