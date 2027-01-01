---
layout: doc
docType: api
unit: GR32_Bindings
entity: INVALID_PRIORITY
kind: Constant
declaration: "const INVALID_PRIORITY: Integer = MaxInt deprecated 'Use TFunctionRegistry.INVALID_PRIORITY';"
summary: "Deprecated sentinel priority value indicating an unsupported or ineligible function implementation."
seealso:
  - "[[TFunctionRegistry]]"
  - "[[DefaultPriorityProc]]"
---

## Description

::: warning Deprecated
`INVALID_PRIORITY` at unit scope is deprecated. Use `TFunctionRegistry.INVALID_PRIORITY` instead.
:::

Returned by a [[TFunctionPriority]] callback (such as [[DefaultPriorityProc]]) to exclude an implementation from binding selection—for example, when the host CPU does not support the implementation's required instruction sets.
