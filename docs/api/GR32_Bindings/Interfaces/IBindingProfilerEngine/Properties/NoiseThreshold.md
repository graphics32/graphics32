---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingProfilerEngine
entity: IBindingProfilerEngine.NoiseThreshold
kind: Property
scope: Public
declaration: "property NoiseThreshold: Double read GetNoiseThreshold write SetNoiseThreshold;"
summary: "Relative tolerance margin used to break ties between closely matched profiled variants."
seealso:
  - "[[TBindingProfiler.NoiseThreshold]]"
  - "[[IFunctionInfo.ProfileScore]]"
---

## Description

`NoiseThreshold` specifies the relative performance margin (default `0.03`, i.e. 3%) within which variants are considered tied with the fastest measured score (`ProfileScore <= BestScore * (1 + NoiseThreshold)`).

Among variants within this noise band, binding selection falls back to the static tie-breaking rules: lowest [[IFunctionInfo.Priority]], then highest `UInt64(InstructionSupport)`.
