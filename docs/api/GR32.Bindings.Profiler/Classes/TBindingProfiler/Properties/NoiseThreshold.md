---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.NoiseThreshold
kind: Property
scope: Public
declaration: "class property NoiseThreshold: Double read GetNoiseThreshold write SetNoiseThreshold;"
summary: "Relative tolerance margin for breaking ties between closely matched profiled variants. Default is 0.03 (3%)."
seealso:
  - "[[IBindingProfilerEngine.NoiseThreshold]]"
---

## Description

`NoiseThreshold` defines the relative speed margin within which two profiled variants are treated as tied (`ProfileScore <= BestScore * (1 + NoiseThreshold)`). Ties within this band are broken using static [[IFunctionInfo.Priority]] and then highest `UInt64(InstructionSupport)`.
