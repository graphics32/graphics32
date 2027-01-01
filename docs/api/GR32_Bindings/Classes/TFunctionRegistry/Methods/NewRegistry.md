---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.NewRegistry
kind: Method
scope: Public
declaration: "class function NewRegistry(const Name: string = ''): TFunctionRegistry;"
summary: "Creates a new TFunctionRegistry, registers it in BindingRegistries, and assigns its Name."
parameters:
  - name: Name
    type: string
    description: "Optional name for the registry (typically the owning unit name). Need not be unique."
returns:
  - type: TFunctionRegistry
    description: "The newly created and globally owned registry instance."
seealso:
  - "[[TFunctionRegistry.FindRegistry]]"
  - "[[TFunctionRegistry.BindingRegistries]]"
  - "[[NewRegistry]]"
---

## Description

`NewRegistry` creates a `TFunctionRegistry` instance, adds it to [[TFunctionRegistry.BindingRegistries]], and sets its [[TFunctionRegistry.Name]]. Registries created this way participate in global profiling ([[TFunctionRegistry.EnsureProfiled]], [[TFunctionRegistry.ReprofileAll]]) and are automatically freed when the class destructor runs.
