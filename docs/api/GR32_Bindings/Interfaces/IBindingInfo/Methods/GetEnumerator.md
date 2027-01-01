---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.GetEnumerator
kind: Method
scope: Public
declaration: "function GetEnumerator: TEnumerator<IFunctionInfo>;"
summary: "Returns an enumerator over all registered IFunctionInfo implementations of this binding."
returns:
  - type: "TEnumerator<IFunctionInfo>"
    description: "Enumerator iterating over registered implementations in reverse registration order."
seealso:
  - "[[IFunctionInfo]]"
  - "[[IBindingInfo.Add]]"
---

## Description

`GetEnumerator` enables `for ... in` iteration over all candidate implementations registered with this binding:

```pascal
var
  FuncInfo: IFunctionInfo;
begin
  for FuncInfo in Binding do
    WriteLn(FuncInfo.Name, ': ', FuncInfo.Priority);
end;
```
