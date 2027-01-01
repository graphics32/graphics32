---
layout: doc
docType: api
unit: GR32_Bindings
entity: NewRegistry
kind: Function
declaration: "function NewRegistry(const Name: string = ''): TFunctionRegistry;"
summary: "Creates, registers, and returns a new TFunctionRegistry instance."
parameters:
  - name: Name
    type: string
    description: "Optional name identifying the registry (typically the owning unit name). Need not be unique."
returns:
  - type: TFunctionRegistry
    description: "The newly created and globally tracked registry instance."
seealso:
  - "[[TFunctionRegistry.NewRegistry]]"
  - "[[TFunctionRegistry.FindRegistry]]"
  - "[[TFunctionRegistry.BindingRegistries]]"
---

## Description

`NewRegistry` is a standalone convenience wrapper around [[TFunctionRegistry.NewRegistry]]. The returned [[TFunctionRegistry]] is owned by `TFunctionRegistry.BindingRegistries` and is automatically freed at application shutdown.
