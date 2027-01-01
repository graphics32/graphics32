---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.Add
kind: Method
scope: Public
declaration: "function Add(AProc: Pointer; AInstructionSupport: TInstructionSupport; APriority: Integer = BindingPriorityDefault): IFunctionInfo;"
summary: "Registers a candidate function implementation with this binding."
parameters:
  - name: AProc
    type: Pointer
    description: "Pointer to the implementing procedure or function (e.g., `@MyRoutine_SSE2`)."
  - name: AInstructionSupport
    type: TInstructionSupport
    description: "Set of CPU instruction features required by `AProc` (e.g., `[isSSE2]`)."
  - name: APriority
    type: Integer
    description: "Static priority value (smaller is better). Defaults to `BindingPriorityDefault` (`0`)."
returns:
  - type: IFunctionInfo
    description: "The newly created [[IFunctionInfo]] metadata record for the registered implementation."
seealso:
  - "[[IFunctionInfo]]"
  - "[[Binding Priority Constants]]"
  - "[[IBindingInfo.Rebind]]"
---

## Description

`Add` creates an [[IFunctionInfo]] entry for `AProc` and inserts it into the binding's candidate list (in reverse insertion order so later registrations are visited first during enumeration). It also clears [[IBindingInfo.ProfiledSignature]] and sets [[IBindingInfo.NeedRebind]] to `True`.

To support run-time profiling and named lookups, assign an explicit [[IFunctionInfo.Name]] on the returned interface:

```pascal
var
  Info: IFunctionInfo;
begin
  Info := Registry[@@MyProc].Add(@MyProc_SSE2, [isSSE2]);
  Info.Name := 'MyProc_SSE2';
end;
```
