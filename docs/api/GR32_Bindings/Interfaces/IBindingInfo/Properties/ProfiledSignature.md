---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.ProfiledSignature
kind: Property
scope: Public
declaration: "property ProfiledSignature: string read GetProfiledSignature write SetProfiledSignature;"
summary: "Hash signature of the benchmark version and eligible variant set matching the currently stored profile scores."
seealso:
  - "[[IBindingInfo.BenchmarkVersion]]"
  - "[[IBindingProfilerEngine]]"
---

## Description

`ProfiledSignature` records the signature string (encoding `BenchmarkVersion`, eligible variant names, and their effective `InstructionSupport` bitmasks) for which current [[IFunctionInfo.ProfileScore]] values were measured or loaded. It is automatically cleared when new variants are added or benchmark settings change.
