---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.FindRegistry
kind: Method
scope: Public
declaration: "class function FindRegistry(const Name: string): TFunctionRegistry;"
summary: "Searches BindingRegistries for a registry matching Name (case-insensitive)."
parameters:
  - name: Name
    type: string
    description: "Name of the registry to locate."
returns:
  - type: TFunctionRegistry
    description: "The first matching registry, or `nil` if none is found."
seealso:
  - "[[TFunctionRegistry.NewRegistry]]"
  - "[[TFunctionRegistry.BindingRegistries]]"
---

## Description

`FindRegistry` performs a case-insensitive search (`SameText`) through [[TFunctionRegistry.BindingRegistries]] and returns the first registry whose [[TFunctionRegistry.Name]] matches `Name`, or `nil` if no match exists.
