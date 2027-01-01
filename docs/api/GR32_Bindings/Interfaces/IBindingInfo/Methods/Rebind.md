---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.Rebind
kind: Method
scope: Public
declaration: "function Rebind(PriorityCallback: TFunctionPriority = nil; AForce: boolean = False): boolean;"
summary: "Resolves the optimal implementation and assigns it to BindVariable^."
parameters:
  - name: PriorityCallback
    type: TFunctionPriority
    description: "Optional custom priority callback. Pass `nil` for default resolution (profiled scores or `DefaultPriority`)."
  - name: AForce
    type: boolean
    description: "If `True`, rebinds even when `NeedRebind` is `False` and `PriorityCallback` is `nil`. Default is `False`."
returns:
  - type: boolean
    description: "`True` if a valid non-nil function pointer was assigned to `BindVariable^`; `False` if skipped or no eligible implementation was found."
seealso:
  - "[[IBindingInfo.FindFunction]]"
  - "[[IBindingInfo.NeedRebind]]"
  - "[[TFunctionRegistry.RebindAll]]"
---

## Description

`Rebind` updates the bound delegate (`BindVariable^`) with the result of [[IBindingInfo.FindFunction]] and clears [[IBindingInfo.NeedRebind]].

If `AForce` is `False`, `NeedRebind` is `False`, and `PriorityCallback` is `nil`, `Rebind` exits early and returns `False`.

When `PriorityCallback` is `nil` and a [[IBindingInfo.Benchmark]] is registered with an enabled [[TFunctionRegistry.ProfilerEngine]]:
- Before deferred profiling has run (e.g., during unit `initialization`), `Rebind` only attempts to load cached scores via [[IBindingProfilerEngine.TryLoadProfile]].
- After deferred profiling has run (`TFunctionRegistry.HasDeferredProfiled = True`) and `BenchmarkMode = bmAuto`, `Rebind` invokes [[IBindingProfilerEngine.ProfileBinding]] on demand (for example, when a new variant is dynamically added at runtime).
