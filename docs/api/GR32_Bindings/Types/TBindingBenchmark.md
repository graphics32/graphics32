---
layout: doc
docType: api
unit: GR32_Bindings
entity: TBindingBenchmark
kind: Type
declaration: "type TBindingBenchmark = procedure(const Profiler: IBindingProfiler);"
summary: "Procedural callback type used to benchmark candidate implementations of a function binding at run time."
parameters:
  - name: Profiler
    type: IBindingProfiler
    description: "Profiler session interface that yields each candidate function pointer and measures invocation time."
seealso:
  - "[[IBindingProfiler]]"
  - "[[IBindingInfo.RegisterBenchmark]]"
  - "[[TBindingBenchmarkMode]]"
---

## Description

`TBindingBenchmark` defines the signature of a benchmark routine registered on an [[IBindingInfo]] via [[IBindingInfo.RegisterBenchmark]] or [[IBindingInfo.Benchmark]].

A benchmark procedure prepares representative test data once outside the timing loop, then loops on `Profiler.Next(Proc, Iterations)`, casting `Proc` to the binding's procedural type and executing its representative workload `Iterations` times.

## Example

```pascal
procedure Benchmark_CombineMem(const Profiler: IBindingProfiler);
var
  Buf: array[0..1023] of TColor32;
  RawProc: Pointer;
  Proc: TCombineMem;
  i, Iter, Iterations: Integer;
begin
  for i := 0 to High(Buf) do
    Buf[i] := Color32(i and $FF, (i * 3) and $FF, (i * 7) and $FF, $80);

  while Profiler.Next(RawProc, Iterations) do
  begin
    Proc := TCombineMem(RawProc);
    for Iter := 1 to Iterations do
      for i := 0 to High(Buf) do
        Proc($80FF8040, Buf[i], $80);
  end;
end;
```
