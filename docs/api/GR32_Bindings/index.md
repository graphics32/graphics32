---
layout: doc
docType: api
unit: GR32_Bindings
entity: GR32_Bindings
kind: Unit
summary: "Provides the run-time function binding registry, CPU-aware dispatch resolution, and profiling hooks."
seealso:
  - "[Function Bindings Guide](/guide/function-bindings)"
  - "[[GR32.Bindings.Profiler]]"
  - "[[GR32.CPUID]]"
---

## Description

The `GR32_Bindings` unit implements Graphics32's run-time function binding system. It allows multiple implementations of a low-level routine (such as Pure Pascal, x86/x64 assembler, SSE2, SSE4.1, or AVX2 variants) to be registered against a single delegate and automatically bound to the most suitable implementation for the host CPU.

Key components of this unit include:

- **Registries & Bindings**: [[TFunctionRegistry]] manages named collections of [[IBindingInfo]] entries, each holding one or more [[IFunctionInfo]] implementations.
- **Priority & CPU Selection**: [[DefaultPriorityProc]] and [[DefaultPriority]] filter implementations against detected CPU features and select the highest-priority supported variant, with custom selection supported via [[TFunctionPriority]].
- **Run-Time Profiling Hooks**: [[IBindingProfiler]], [[TBindingBenchmark]], [[TBindingBenchmarkMode]], and [[IBindingProfilerEngine]] enable empirical benchmarking and cached ranking of candidate variants (implemented by default in [[GR32.Bindings.Profiler]]).

### CPU Feature Convenience Aliases

For convenience in units that register bindings, `GR32_Bindings` re-exports the most commonly used CPU types and instruction-set constants from [[GR32.CPUID]]:

- **Types**: `TCPU` ([[GR32.CPUID.TCPU]]), `TInstructionSupport` ([[GR32.CPUID.TInstructionSupport]]), `TCPUInstructionSet` ([[GR32.CPUID.TCPUInstructionSet]])
- **Constants**: `isPascal`, `isAssembler`, `isReference`, `isSSE`, `isSSE2`, `isSSE3`, `isSSSE3`, `isSSE41`, `isSSE42`, `isAVX`, `isAVX2`, `isAVX512f` (aliases for members of [[GR32.CPUID.TCPUInstructionSet]])

---

[members]
