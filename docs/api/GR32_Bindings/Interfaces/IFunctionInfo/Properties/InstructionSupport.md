---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.InstructionSupport
kind: Property
scope: Public
declaration: "property InstructionSupport: TInstructionSupport read GetInstructionSupport;"
summary: "Set of CPU instruction set features required by this implementation."
seealso:
  - "[[GR32.CPUID.TInstructionSupport]]"
  - "[[DefaultPriorityProc]]"
---

## Description

`InstructionSupport` specifies the CPU features (such as `[isPascal]`, `[isAssembler]`, `[isSSE2]`, `[isAVX2]`) required to execute [[IFunctionInfo.Proc]] safely.

During resolution, [[DefaultPriorityProc]] ensures `InstructionSupport` is a subset of `GR32_System.CPU.InstructionSupport`. When two implementations have equal priority, the one with the higher `UInt64(InstructionSupport)` bitmask is preferred.
