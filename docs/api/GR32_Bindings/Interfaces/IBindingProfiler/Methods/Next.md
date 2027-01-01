---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingProfiler
entity: IBindingProfiler.Next
kind: Method
scope: Public
declaration: "function Next(out Proc: Pointer): Boolean;"
summary: "Advances the profiling session to the next candidate invocation and outputs its function pointer."
parameters:
  - name: Proc
    type: Pointer
    description: "Receives the pointer to the next candidate implementation to invoke when `Next` returns `True`, or `nil` when finished."
returns:
  - type: Boolean
    description: "`True` if another warmup or timed invocation should be executed; `False` when all rounds have completed."
seealso:
  - "[[TBindingBenchmark]]"
  - "[[IBindingProfiler.Pause]]"
  - "[[IBindingProfiler.Resume]]"
---

## Description

`Next` stops timing for the previous invocation (recording its elapsed time after warmup), selects the next candidate in interleaved round-robin order, starts the timer, and returns `True`. Once the configured round count or time budget is satisfied, `Next` sets `Proc` to `nil` and returns `False`.
