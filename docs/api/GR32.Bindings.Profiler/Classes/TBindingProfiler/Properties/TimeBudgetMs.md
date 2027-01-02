---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.TimeBudgetMs
kind: Property
scope: Public
declaration: "class property TimeBudgetMs: Cardinal read GetTimeBudgetMs write SetTimeBudgetMs;"
summary: "Base per-binding time budget in milliseconds for live benchmarking. Default is 12 ms."
seealso:
  - "[[TBindingProfiler.NoiseThreshold]]"
---

## Description

`TimeBudgetMs` sets the target duration (in milliseconds) for timed benchmark rounds per binding (default `12`). Each binding runs at least 3 timed rounds and at most 25 rounds, and may finish before `TimeBudgetMs` expires when clearly slow variants are eliminated early or when the leading variant converges clearly past [[TBindingProfiler.NoiseThreshold]]. For bindings with more than 6 eligible variants, the effective budget scales proportionally up to 4x `TimeBudgetMs` so large variant sets collect enough rounds for stable measurements.
