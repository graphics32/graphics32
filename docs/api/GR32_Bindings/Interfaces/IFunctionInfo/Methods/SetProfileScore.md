---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.SetProfileScore
kind: Method
scope: Public
declaration: "procedure SetProfileScore(Value: Double);"
summary: "Assigns a measured or cached execution score (in nanoseconds) to this implementation and sets HasProfileScore to True."
parameters:
  - name: Value
    type: Double
    description: "Measured execution time in nanoseconds per invocation (lower is better)."
seealso:
  - "[[IFunctionInfo.ProfileScore]]"
  - "[[IFunctionInfo.HasProfileScore]]"
  - "[[IFunctionInfo.ClearProfileScore]]"
---

## Description

`SetProfileScore` records the empirical execution time for this variant and marks [[IFunctionInfo.HasProfileScore]] as `True`. Typically called by an [[IBindingProfilerEngine]] implementation when completing a benchmark or loading cached results.
