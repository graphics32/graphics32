---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
entity: GR32.Bindings.Profiler
kind: Unit
summary: "Implements the default run-time binding profiler engine with P-core affinity pinning, interleaved benchmarking, and atomic INI caching."
seealso:
  - "[Function Bindings Guide](/guide/function-bindings)"
  - "[[GR32_Bindings]]"
  - "[[TBindingProfiler]]"
---

## Description

The `GR32.Bindings.Profiler` unit provides the default [[IBindingProfilerEngine]] implementation for Graphics32's run-time function binding system. It empirically benchmarks eligible function variants on the host CPU and persists the measured scores to a per-environment INI cache file.

When the `BINDING_PROFILING` conditional symbol is defined in `GR32.inc` (enabled by default), this unit automatically registers [[TBindingProfiler.Engine]] on [[TFunctionRegistry.ProfilerEngine]] during unit `initialization`.

Key features include:
- **Hybrid-CPU Affinity Pinning**: Pins the benchmarking thread to performance cores (`SetPerformanceAffinityMask`) and briefly warms up the CPU clock before timing.
- **Interleaved Rounds & Lower-Tail Scoring**: Runs warmup plus interleaved round-robin passes within a configurable time budget and aggregates scores using the minimum or 10th percentile to reject OS preemption spikes.
- **Environment-Keyed Atomic Persistence**: Stores scores in an INI file keyed to CPU vendor, CPU signature, supported instruction-set bitmask, target architecture, and compiler/build mode, written atomically via temporary-file replacement.

---

[members]
