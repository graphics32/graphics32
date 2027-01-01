---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.ProfileScore
kind: Property
scope: Public
declaration: "property ProfileScore: Double read GetProfileScore;"
summary: "Measured execution time in nanoseconds per benchmark invocation (lower is better)."
seealso:
  - "[[IFunctionInfo.HasProfileScore]]"
  - "[[IFunctionInfo.SetProfileScore]]"
  - "[[IBindingProfilerEngine.NoiseThreshold]]"
---

## Description

`ProfileScore` holds the empirical execution time (in nanoseconds per invocation) assigned by the profiler engine. Lower scores indicate faster implementations. The value is only meaningful when [[IFunctionInfo.HasProfileScore]] is `True`.
