---
layout: doc
docType: api
unit: GR32_Bindings
entity: Binding Priority Constants
kind: Constant
aliases:
  - BindingPriorityDefault
  - BindingPriorityBetter
  - BindingPriorityWorse
declaration: |
  const
    BindingPriorityDefault = 0;   // Default priority
    BindingPriorityBetter = -1;   // Negative = Better
    BindingPriorityWorse = 1;     // Positive = Worse
summary: "Standard priority offset constants used when registering function binding implementations."
seealso:
  - "[[IFunctionInfo.Priority]]"
  - "[[IBindingInfo.Add]]"
  - "[[DefaultPriorityProc]]"
---

## Description

In Graphics32's binding system, lower integer priority values represent higher precedence (smaller is better). These constants provide readable baseline values and offsets when calling [[IBindingInfo.Add]] or adjusting [[IFunctionInfo.Priority]].

| Constant | Value | Description |
| --- | --- | --- |
| `BindingPriorityDefault` | `0` | Default priority assigned to implementations when no explicit priority is specified. |
| `BindingPriorityBetter` | `-1` | Preferred priority offset (negative values are better). Can be added or multiplied to increase precedence. |
| `BindingPriorityWorse` | `1` | Deprioritized offset (positive values are worse). Can be added or multiplied to lower precedence. |
