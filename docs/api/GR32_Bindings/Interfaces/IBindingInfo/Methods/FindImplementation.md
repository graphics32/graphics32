---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingInfo
entity: IBindingInfo.FindImplementation
kind: Method
scope: Public
summary: "Searches this binding's registered implementations by name or function pointer."
overloads:
  - signature: "function FindImplementation(const Name: string): IFunctionInfo; overload;"
    summary: "Finds a registered implementation by its exact Name."
    parameters:
      - name: Name
        type: string
        description: "Name of the implementation to locate."
    returns:
      - type: IFunctionInfo
        description: "The matching [[IFunctionInfo]], or `nil` if not found."
  - signature: "function FindImplementation(Proc: pointer): IFunctionInfo; overload;"
    summary: "Finds a registered implementation by its function pointer."
    parameters:
      - name: Proc
        type: Pointer
        description: "Function pointer (`@Routine`) of the implementation to locate."
    returns:
      - type: IFunctionInfo
        description: "The matching [[IFunctionInfo]], or `nil` if not found."
seealso:
  - "[[IFunctionInfo.Name]]"
  - "[[IFunctionInfo.Proc]]"
---

## Description

`FindImplementation` scans the candidate implementations registered on this binding and returns the first matching [[IFunctionInfo]], or `nil` if no match exists. Name matching is case-sensitive.
