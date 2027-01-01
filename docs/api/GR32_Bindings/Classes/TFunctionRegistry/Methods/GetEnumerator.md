---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.GetEnumerator
kind: Method
scope: Public
declaration: "function GetEnumerator: TEnumerator<IBindingInfo>;"
summary: "Returns an enumerator over all IBindingInfo entries registered in this registry."
returns:
  - type: "TEnumerator<IBindingInfo>"
    description: "Enumerator iterating over all registered bindings."
seealso:
  - "[[IBindingInfo]]"
  - "[[IBindingInfo.GetEnumerator]]"
---

## Description

`GetEnumerator` enables `for ... in` iteration over every [[IBindingInfo]] in the registry:

```pascal
var
  Binding: IBindingInfo;
begin
  for Binding in MyRegistry do
    WriteLn(Binding.Name);
end;
```
