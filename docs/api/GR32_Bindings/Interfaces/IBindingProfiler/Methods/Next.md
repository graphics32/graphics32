---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingProfiler
entity: IBindingProfiler.Next
kind: Method
scope: Public
declaration: "function Next(out Proc: Pointer; out Iterations: Integer): Boolean;"
summary: "Advances the profiling session to the next candidate invocation and outputs its function pointer and calibrated iteration count."
parameters:
  - name: Proc
    type: Pointer
    description: "Receives the pointer to the next candidate implementation to invoke when `Next` returns `True`, or `nil` when finished."
  - name: Iterations
    type: Integer
    description: "Receives the number of times the benchmark body should execute in a tight loop during this invocation, or `0` when finished."
returns:
  - type: Boolean
    description: "`True` if another warmup or timed invocation should be executed; `False` when all rounds have completed."
seealso:
  - "[[TBindingBenchmark]]"
  - "[[IBindingProfiler.Pause]]"
  - "[[IBindingProfiler.Resume]]"
---

## Description

`Next` stops timing for the previous invocation (calibrating `Iterations` during warmup so each timed call spans enough timer ticks, and recording normalized nanoseconds-per-iteration during timed rounds), selects the next active candidate with per-round order rotation, starts the timer, and returns `True`. Clearly uncompetitive variants are eliminated early so they do not consume the time budget. Once the winning variant converges, only one active candidate remains, or the configured round count or time budget is satisfied, `Next` sets `Proc` to `nil`, `Iterations` to `0`, and returns `False`.
