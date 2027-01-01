---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.ClearProfileScore
kind: Method
scope: Public
declaration: "procedure ClearProfileScore;"
summary: "Clears any stored profile score and resets HasProfileScore to False."
seealso:
  - "[[IFunctionInfo.SetProfileScore]]"
  - "[[IFunctionInfo.ProfileScore]]"
  - "[[IFunctionInfo.HasProfileScore]]"
---

## Description

`ClearProfileScore` resets [[IFunctionInfo.ProfileScore]] to `0` and sets [[IFunctionInfo.HasProfileScore]] to `False`, causing binding selection to fall back to static priority until the binding is profiled again.
