---
layout: doc
docType: api
unit: GR32_Bindings
parent: TFunctionRegistry
entity: TFunctionRegistry.Add
kind: Method
scope: Public
summary: "Deprecated convenience method to add an implementation to a registered binding."
overloads:
  - signature: "function Add(FunctionID: NativeInt; Proc: Pointer; InstructionSupport: TInstructionSupport; Priority: Integer = BindingPriorityDefault; Flags: Cardinal = 0): IFunctionInfo; overload; deprecated 'Use Bindings[].Add';"
    summary: "Adds an implementation to the binding identified by FunctionID."
    parameters:
      - name: FunctionID
        type: NativeInt
        description: "Identifier of the target binding."
      - name: Proc
        type: Pointer
        description: "Pointer to the implementing routine."
      - name: InstructionSupport
        type: TInstructionSupport
        description: "Required CPU instruction sets."
      - name: Priority
        type: Integer
        description: "Static priority (smaller is better). Default is `BindingPriorityDefault`."
      - name: Flags
        type: Cardinal
        description: "Optional user-defined flags. Default is `0`."
    returns:
      - type: IFunctionInfo
        description: "The newly created [[IFunctionInfo]]."
  - signature: "function Add(BindVariable: PPointer; Proc: Pointer; InstructionSupport: TInstructionSupport; Priority: Integer = BindingPriorityDefault; Flags: Cardinal = 0): IFunctionInfo; overload; deprecated 'Use Bindings[].Add';"
    summary: "Adds an implementation to the binding identified by BindVariable."
    parameters:
      - name: BindVariable
        type: PPointer
        description: "Pointer to the bound delegate."
      - name: Proc
        type: Pointer
        description: "Pointer to the implementing routine."
      - name: InstructionSupport
        type: TInstructionSupport
        description: "Required CPU instruction sets."
      - name: Priority
        type: Integer
        description: "Static priority (smaller is better). Default is `BindingPriorityDefault`."
      - name: Flags
        type: Cardinal
        description: "Optional user-defined flags. Default is `0`."
    returns:
      - type: IFunctionInfo
        description: "The newly created [[IFunctionInfo]]."
seealso:
  - "[[IBindingInfo.Add]]"
  - "[[TFunctionRegistry.Bindings]]"
---

## Description

::: warning Deprecated
`TFunctionRegistry.Add` is deprecated. Use `Registry[BindVariable].Add(...)` ([[IBindingInfo.Add]]) instead.
:::

Looks up the target binding and delegates to [[IBindingInfo.Add]], then assigns `Flags` on the returned [[IFunctionInfo]]. If `BINDING_AUTO_REGISTER` is not defined and the binding has not been registered, an exception is raised.
