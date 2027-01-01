---
layout: doc
docType: api
unit: GR32_Bindings
parent: IFunctionInfo
entity: IFunctionInfo.HasProfileScore
kind: Property
scope: Public
declaration: "property HasProfileScore: Boolean read GetHasProfileScore;"
summary: "Indicates whether a run-time ProfileScore has been measured or loaded from cache."
seealso:
  - "[[IFunctionInfo.ProfileScore]]"
  - "[[IFunctionInfo.SetProfileScore]]"
  - "[[IFunctionInfo.ClearProfileScore]]"
---

## Description

`HasProfileScore` is `True` after [[IFunctionInfo.SetProfileScore]] has been called (either by a live benchmark or by loading a cached profile) and `False` initially or after [[IFunctionInfo.ClearProfileScore]].

During default binding resolution, profiled scores are used only when every enabled, CPU-supported implementation of the binding has `HasProfileScore = True`.
