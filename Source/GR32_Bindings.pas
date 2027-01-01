unit GR32_Bindings;

(* ***** BEGIN LICENSE BLOCK *****
 * Version: MPL 1.1 or LGPL 2.1 with linking exception
 *
 * The contents of this file are subject to the Mozilla Public License Version
 * 1.1 (the "License"); you may not use this file except in compliance with
 * the License. You may obtain a copy of the License at
 * http://www.mozilla.org/MPL/
 *
 * Software distributed under the License is distributed on an "AS IS" basis,
 * WITHOUT WARRANTY OF ANY KIND, either express or implied. See the License
 * for the specific language governing rights and limitations under the
 * License.
 *
 * Alternatively, the contents of this file may be used under the terms of the
 * Free Pascal modified version of the GNU Lesser General Public License
 * Version 2.1 (the "FPC modified LGPL License"), in which case the provisions
 * of this license are applicable instead of those above.
 * Please see the file LICENSE.txt for additional information concerning this
 * license.
 *
 * The Original Code is Run-time Function Bindings for Graphics32
 *
 * The Initial Developer of the Original Code is
 * Mattias Andersson
 * mattias@centaurix.com
 *
 * Portions created by the Initial Developer are Copyright (C) 2005-2010
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

uses
{$if not defined(FRAMEWORK_LCL)}
  System.Generics.Collections,
  System.Classes,
{$else}
  Generics.Collections,
  Classes,
{$ifend}
  GR32.CPUID;

//------------------------------------------------------------------------------
//
//      CPU feature convenience aliases
//
//------------------------------------------------------------------------------
// For use in CPU dispatch bindings
// For the most common usage, these aliases avoids the need to reference the
// GR32.CPUID unit directly.
//------------------------------------------------------------------------------
type
  TCPU = GR32.CPUID.TCPU;
  TInstructionSupport = GR32.CPUID.TInstructionSupport;
  TCPUInstructionSet = GR32.CPUID.TCPUInstructionSet;

const
  isPascal = GR32.CPUID.TCPUInstructionSet.isPascal;
  isAssembler = GR32.CPUID.TCPUInstructionSet.isAssembler;
  isReference = GR32.CPUID.TCPUInstructionSet.isReference;
  isMMX = GR32.CPUID.TCPUInstructionSet.isMMX;
  isExMMX = GR32.CPUID.TCPUInstructionSet.isExMMX;
  isSSE = GR32.CPUID.TCPUInstructionSet.isSSE;
  isSSE2 = GR32.CPUID.TCPUInstructionSet.isSSE2;
  isSSE3 = GR32.CPUID.TCPUInstructionSet.isSSE3;
  isSSSE3 = GR32.CPUID.TCPUInstructionSet.isSSSE3;
  isSSE41 = GR32.CPUID.TCPUInstructionSet.isSSE41;
  isSSE42 = GR32.CPUID.TCPUInstructionSet.isSSE42;
  isAVX = GR32.CPUID.TCPUInstructionSet.isAVX;
  isAVX2 = GR32.CPUID.TCPUInstructionSet.isAVX2;
  isAVX512f = GR32.CPUID.TCPUInstructionSet.isAVX512f;


const
  BindingPriorityDefault = 0;   // Default priority
  BindingPriorityBetter = -1;   // Negative = Better
  BindingPriorityWorse = 1;     // Positive = Worse


//------------------------------------------------------------------------------
//
//      IFunctionInfo
//
//------------------------------------------------------------------------------
// Interface that describes a function implementation.
//------------------------------------------------------------------------------
type
  IBindingInfo = interface;
  TFunctionRegistry = class;

//------------------------------------------------------------------------------
//
//      IBindingProfiler & TBindingBenchmark
//
//------------------------------------------------------------------------------
// Interfaces and callback type for run-time binding profiling.
//------------------------------------------------------------------------------
  IBindingProfiler = interface
    // Advances to the next candidate invocation. Returns False when warmup and
    // timed rounds have completed. On True, Proc is set to the implementation
    // pointer to invoke, and Iterations specifies how many times the benchmark
    // body should execute in a tight loop (calibrated automatically so each
    // timed sample spans enough timer ticks for reliable measurement).
    function Next(out Proc: Pointer; out Iterations: Integer): Boolean;

    // Optional helpers for destructive/in-place benchmarks that must reset
    // test buffers between iterations without skewing the measurement.
    procedure Pause;
    procedure Resume;
  end;

  TBindingBenchmark = procedure(const Profiler: IBindingProfiler);

  TBindingBenchmarkMode = (
    bmAuto,     // Profiled automatically during deferred startup and on-demand Rebind
    bmExplicit  // Never profiled automatically; loaded from cache if present, profiled only when explicitly requested
  );

  IBindingProfilerEngine = interface
    function GetEnabled: Boolean;
    procedure SetEnabled(Value: Boolean);
    function GetNoiseThreshold: Double;
    procedure SetNoiseThreshold(Value: Double);

    // Loads cached profile scores from storage if available and matching the
    // binding's current eligible variant set. Does not run live benchmarks.
    function TryLoadProfile(Registry: TFunctionRegistry; const Binding: IBindingInfo): Boolean;

    // Profiles a single binding (if eligible and not already validly cached),
    // updates scores on IFunctionInfo, and persists to cache.
    function ProfileBinding(Registry: TFunctionRegistry; const Binding: IBindingInfo; AForce: Boolean = False): Boolean;

    // Profiles benchmarkable bindings in a single registry.
    procedure ProfileRegistry(Registry: TFunctionRegistry; AForce: Boolean = False; AIncludeExplicit: Boolean = True);

    // Profiles benchmarkable bindings across all registered registries.
    procedure ProfileAll(AForce: Boolean = False; AIncludeExplicit: Boolean = False);

    // Clears cached profile data (both in-memory and persisted).
    procedure ClearCache;

    property Enabled: Boolean read GetEnabled write SetEnabled;
    property NoiseThreshold: Double read GetNoiseThreshold write SetNoiseThreshold;
  end;

  IFunctionInfo = interface
    function GetBinding: IBindingInfo;
    function GetEnabled: boolean;
    procedure SetEnabled(Value: boolean);
    function GetProc: Pointer;
    function GetInstructionSupport: TInstructionSupport;
    function GetPriority: Integer;
    procedure SetPriority(Value: Integer);
    function GetFlags: Cardinal;
    procedure DoSetFlags(const Value: Cardinal);
    function GetName: string;
    procedure DoSetName(const Value: string);
    function GetHasName: Boolean;
    function GetHasProfileScore: Boolean;
    function GetProfileScore: Double;
    procedure SetProfileScore(Value: Double);
    procedure ClearProfileScore;

    function SetFlags(const Value: Cardinal): IFunctionInfo; experimental; // Fluid API; Do not use
    function SetName(const Value: string): IFunctionInfo; experimental; // Fluid API; Do not use


    // Binding: The binding this function implements
    property Binding: IBindingInfo read GetBinding;

    // Enabled: Used to temporarily enable or disable an implementation. Default True.
    property Enabled: boolean read GetEnabled write SetEnabled;

    // Proc: Pointer to the implementing function
    property Proc: Pointer read GetProc;

    // InstructionSupport: The CPU features required by this implementation
    property InstructionSupport: TInstructionSupport read GetInstructionSupport;

    // Priority: Function priority; Smaller is better. Used by default TFunctionPriority callback
    property Priority: Integer read GetPriority write SetPriority;

    // Flags: Optional, user defined flags for use in a custom TFunctionPriority callback
    property Flags: Cardinal read GetFlags write DoSetFlags;

    // Name: Optional, implementation name
    property Name: string read GetName write DoSetName;

    // HasName: True if an explicit name has been assigned (not a fallback pointer address)
    property HasName: Boolean read GetHasName;

    // HasProfileScore: True if a profiled execution score has been measured or loaded
    property HasProfileScore: Boolean read GetHasProfileScore;

    // ProfileScore: Measured execution time in nanoseconds per invocation (lower is better)
    property ProfileScore: Double read GetProfileScore;
  end;


//------------------------------------------------------------------------------
//
//      TFunctionPriority
//
//------------------------------------------------------------------------------
// Delegate used when evaluating a binding resolution.
//------------------------------------------------------------------------------
  TFunctionPriority = function(const Info: IFunctionInfo): Integer;


//------------------------------------------------------------------------------
//
//      IBindingInfo
//
//------------------------------------------------------------------------------
// Interface that provides access to the function binding meta data.
//
// A binding represents a single function. This function can have one or more
// different implementations. The function registry Rebind function selects
// among these implementation and chooses the one best suitable for the current
// host system.
//------------------------------------------------------------------------------
  IBindingInfo = interface
    function GetFunctionID: NativeInt;
    function GetBindVariable: PPointer;
    function GetName: string;
    procedure SetName(const Value: string);
    function GetHasName: Boolean;
    function GetNeedRebind: boolean;
    procedure SetNeedRebind(Value: boolean);
    function GetBenchmark: TBindingBenchmark;
    procedure DoSetBenchmark(Value: TBindingBenchmark);
    function GetBenchmarkVersion: Cardinal;
    procedure SetBenchmarkVersion(Value: Cardinal);
    function GetBenchmarkMode: TBindingBenchmarkMode;
    procedure SetBenchmarkMode(Value: TBindingBenchmarkMode);
    function GetProfiledSignature: string;
    procedure SetProfiledSignature(const Value: string);

    // FunctionID: Either an ID or a pointer which uniquely identifies the binding
    property FunctionID: NativeInt read GetFunctionID;

    // BindVariable: Pointer to the function delegate
    property BindVariable: PPointer read GetBindVariable;

    // NeedRebind: Indicates if the binding's implementation has been modified
    // so the binding needs to be rebound.
    property NeedRebind: boolean read GetNeedRebind write SetNeedRebind;

    // Name: Optional, binding name
    property Name: string read GetName write SetName;

    // HasName: True if an explicit name has been assigned
    property HasName: Boolean read GetHasName;

    // Benchmark: Optional benchmark callback used for run-time profiling
    property Benchmark: TBindingBenchmark read GetBenchmark write DoSetBenchmark;

    // BenchmarkVersion: Optional revision tag to invalidate cached profile results
    property BenchmarkVersion: Cardinal read GetBenchmarkVersion write SetBenchmarkVersion;

    // BenchmarkMode: Controls whether the binding is profiled automatically (bmAuto)
    // or only when explicitly requested (bmExplicit)
    property BenchmarkMode: TBindingBenchmarkMode read GetBenchmarkMode write SetBenchmarkMode;

    // ProfiledSignature: Variant-set signature matching the currently stored profile scores
    property ProfiledSignature: string read GetProfiledSignature write SetProfiledSignature;

    // Register a custom benchmark callback for run-time profiling
    function RegisterBenchmark(ABenchmark: TBindingBenchmark; AVersion: Cardinal = 0; AMode: TBindingBenchmarkMode = bmAuto): IBindingInfo;

    // Register function binding implementations;
    function Add(AProc: Pointer; AInstructionSupport: TInstructionSupport; APriority: Integer = BindingPriorityDefault): IFunctionInfo;

    function FindImplementation(const Name: string): IFunctionInfo; overload;
    function FindImplementation(Proc: pointer): IFunctionInfo; overload;

    // List of functions implementing this binding.
    function GetEnumerator: TEnumerator<IFunctionInfo>;

    function FindFunction(PriorityCallback: TFunctionPriority = nil): Pointer;
    function Rebind(PriorityCallback: TFunctionPriority = nil; AForce: boolean = False): boolean;
  end;


//------------------------------------------------------------------------------
//
//      TFunctionRegistry
//
//------------------------------------------------------------------------------
// This class fascilitates a registry that allows multiple function to be
// registered together with information about their CPU requirements and
// an additional 'flags' parameter. Functions that share the same FunctionID
// can be assigned to a function variable through the rebind methods.
// A priority callback function is used to assess the most optimal function.
//------------------------------------------------------------------------------
  TFunctionRegistry = class(TPersistent)
  private type
    TBindingInfoList = TDictionary<NativeInt, IBindingInfo>;

  private class var
    FBindingRegistries: TObjectList<TFunctionRegistry>;
    FProfilerEngine: IBindingProfilerEngine;
    FDeferredProfiled: Integer;

  private
    FBindings: TBindingInfoList;
    FName: string;

    class destructor Destroy;
    class function GetHasDeferredProfiled: Boolean; static;

  protected
    function BindVariableToFunctionID(BindVariable: PPointer): NativeInt;
    function GetBinding(const Name: string): IBindingInfo; overload;
    function GetBinding(BindVariable: PPointer): IBindingInfo; overload;
    function GetBinding(FunctionID: NativeInt): IBindingInfo; overload;
    function GetNeedRebind: boolean;

  public const
    INVALID_PRIORITY: Integer = MaxInt;
    BEST_PRIORITY: integer = -MaxInt;
    WORST_PRIORITY: integer = MaxInt-1;

  public
    // Create and register a new binding registry.
    // The name is optional and need not be unique.
    class function NewRegistry(const Name: string = ''): TFunctionRegistry;

    // Search the registry list for a registry with the specified name.
    // Returns the first match or nil if none are found.
    class function FindRegistry(const Name: string): TFunctionRegistry;

    // Deferred run-time profiling support
    class procedure EnsureProfiled;
    class procedure ReprofileAll(AClearCache: Boolean = False; AIncludeExplicit: Boolean = False);
    class procedure ResetDeferredProfiling;

    class property BindingRegistries: TObjectList<TFunctionRegistry> read FBindingRegistries;
    class property ProfilerEngine: IBindingProfilerEngine read FProfilerEngine write FProfilerEngine;
    class property HasDeferredProfiled: Boolean read GetHasDeferredProfiled;

  public
    constructor Create; virtual;
    destructor Destroy; override;

    procedure Clear;


    // Register function bindings;
    // Identify bound function using function IDs
    function RegisterBinding(FunctionID: NativeInt; BindVariable: PPointer; const Name: string = ''): IBindingInfo; overload;
    // Identify bound function using pointer to binding variable
    function RegisterBinding(BindVariable: PPointer; const Name: string = ''): IBindingInfo; overload;

    // Register function binding implementations;
    // Identify bound function using function IDs
    function Add(FunctionID: NativeInt; Proc: Pointer; InstructionSupport: TInstructionSupport; Priority: Integer = BindingPriorityDefault; Flags: Cardinal = 0): IFunctionInfo; overload; deprecated 'Use Bindings[].Add';
    // Identify bound function using pointer to binding variable
    function Add(BindVariable: PPointer; Proc: Pointer; InstructionSupport: TInstructionSupport; Priority: Integer = BindingPriorityDefault; Flags: Cardinal = 0): IFunctionInfo; overload; deprecated 'Use Bindings[].Add';

    // Function rebinding support
    procedure ProfileAll(AForce: Boolean = False; AIncludeExplicit: Boolean = True);
    procedure RebindAll(AForce: boolean; PriorityCallback: TFunctionPriority = nil); overload; deprecated 'Use RebindAll(PriorityCallback, AForce)';
    procedure RebindAll(PriorityCallback: TFunctionPriority = nil; AForce: boolean = False); overload;
    function Rebind(FunctionID: NativeInt; PriorityCallback: TFunctionPriority = nil): boolean; overload; deprecated 'Use Bindings[].Rebind';
    function Rebind(BindVariable: PPointer; PriorityCallback: TFunctionPriority = nil): boolean; overload; deprecated 'Use Bindings[].Rebind';

    function FindFunction(FunctionID: NativeInt; PriorityCallback: TFunctionPriority = nil): Pointer; overload; deprecated 'Use Bindings[].FindFunction';
    function FindFunction(BindVariable: PPointer; PriorityCallback: TFunctionPriority = nil): Pointer; overload; deprecated 'Use Bindings[].FindFunction';

    function FindImplementation(const Name: string): IFunctionInfo; overload; deprecated 'Use Bindings[].FindImplementation';
    function FindImplementation(Proc: pointer): IFunctionInfo; overload; deprecated 'Use Bindings[].FindImplementation';

    function FindBinding(const Name: string): IBindingInfo; overload;
    function FindBinding(BindVariable: PPointer): IBindingInfo; overload;
    function FindBinding(FunctionID: NativeInt): IBindingInfo; overload;

    property Bindings[BindVariable: PPointer]: IBindingInfo read GetBinding; default;
{$if (not defined(FPC)) and (not defined(BCB))}
    property Bindings[FunctionID: NativeInt]: IBindingInfo read GetBinding; default;
    property Bindings[const Name: string]: IBindingInfo read GetBinding; default;
{$else} // Lazarus 2.6/FPC 3.0 broke support for overloaded properties. See FPC #15384
    property BindingsByName[const Name: string]: IBindingInfo read GetBinding;
    property BindingsByID[FunctionID: NativeInt]: IBindingInfo read GetBinding;
{$ifend}


    // List of bindings in this registry.
    function GetEnumerator: TEnumerator<IBindingInfo>;

    property Name: string read FName write FName;
    // NeedRebind: True if any binding has been modified and needs rebinding
    property NeedRebind: boolean read GetNeedRebind;
  end;

const
  INVALID_PRIORITY: Integer = MaxInt deprecated 'Use TFunctionRegistry.INVALID_PRIORITY';


//------------------------------------------------------------------------------
//
//      NewRegistry
//
//------------------------------------------------------------------------------
// Create a new binding registry.
// Same as calling TFunctionRegistry.NewRegistry
//------------------------------------------------------------------------------
function NewRegistry(const Name: string = ''): TFunctionRegistry;


//------------------------------------------------------------------------------

function DefaultPriorityProc(const Info: IFunctionInfo): Integer;

var
  DefaultPriority: TFunctionPriority = DefaultPriorityProc;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
{$if not defined(FRAMEWORK_LCL)}
  System.Math,
  System.SysUtils,
  System.SyncObjs,
{$else}
  Math,
  SysUtils,
  SyncObjs,
{$ifend}
  GR32_System;

const
  DEFAULT_NOISE_THRESHOLD = 0.03;

var
  ProfileLock: TCriticalSection = nil;

//------------------------------------------------------------------------------

function NewRegistry(const Name: string): TFunctionRegistry;
begin
  Result := TFunctionRegistry.NewRegistry(Name);
end;

//------------------------------------------------------------------------------

function DefaultPriorityProc(const Info: IFunctionInfo): Integer;
var
  InstructionSupport: TInstructionSupport;
begin
  InstructionSupport := Info.InstructionSupport;
  // isReference implies Pascal
  if (isReference in InstructionSupport) then
    InstructionSupport := InstructionSupport - [isReference] + [isPascal];

  if (InstructionSupport <= GR32_System.CPU.InstructionSupport) then
    Result := Info.Priority
  else
    Result := TFunctionRegistry.INVALID_PRIORITY;
end;


//------------------------------------------------------------------------------
//
//      IFunctionInfo
//
//------------------------------------------------------------------------------
type
  TFunctionInfo = class(TInterfacedObject, IFunctionInfo)
  private
    FBinding: pointer;// weak reference to a IBindingInfo
    FEnabled: boolean;
    FProc: Pointer;
    FInstructionSupport: TInstructionSupport;
    FPriority: Integer;
    FFlags: Cardinal;
    FName: string;
    FHasProfileScore: Boolean;
    FProfileScore: Double;
  private
    // IFunctionInfo
    function GetBinding: IBindingInfo;
    function GetEnabled: boolean;
    procedure SetEnabled(Value: boolean);
    function GetProc: Pointer;
    function GetInstructionSupport: TInstructionSupport;
    function GetPriority: Integer;
    procedure SetPriority(Value: Integer);
    function GetFlags: Cardinal;
    procedure DoSetFlags(const Value: Cardinal);
    function GetName: string;
    procedure DoSetName(const Value: string);
    function GetHasName: Boolean;
    function GetHasProfileScore: Boolean;
    function GetProfileScore: Double;
    procedure SetProfileScore(Value: Double);
    procedure ClearProfileScore;
    function SetFlags(const Value: Cardinal): IFunctionInfo;
    function SetName(const Value: string): IFunctionInfo;
  private
    property Binding: IBindingInfo read GetBinding;
  public
    constructor Create(const ABinding: IBindingInfo; AProc: Pointer; AInstructionSupport: TInstructionSupport; APriority: Integer);
  end;

//------------------------------------------------------------------------------

constructor TFunctionInfo.Create(const ABinding: IBindingInfo; AProc: Pointer; AInstructionSupport: TInstructionSupport; APriority: Integer);
begin
  inherited Create;
  FBinding := pointer(ABinding);
  FEnabled := True;
  FProc := AProc;
  FInstructionSupport := AInstructionSupport;
  FPriority := APriority;
end;

//------------------------------------------------------------------------------

function TFunctionInfo.GetBinding: IBindingInfo;
begin
  Result := IBindingInfo(FBinding);
end;

function TFunctionInfo.GetEnabled: boolean;
begin
  Result := FEnabled;
end;

function TFunctionInfo.GetFlags: Cardinal;
begin
  Result := FFlags;
end;

function TFunctionInfo.GetInstructionSupport: TInstructionSupport;
begin
  Result := FInstructionSupport;
end;

function TFunctionInfo.GetName: string;
begin
  Result := FName;
  if (Result = '') then
{$if defined(TARGET_x86)} // Issue 362: Older versions of Delphi (XE4 at least) lacks the IntToHex(Value) overload
    Result := '@'+IntToHex(UInt32(Self), 8);
{$elseif defined(TARGET_x64)}
    Result := '@'+IntToHex(UInt64(Self), 16);
{$else}
    Result := '@'+IntToHex(NativeUInt(Self));
{$ifend}
end;

function TFunctionInfo.GetHasName: Boolean;
begin
  Result := (FName <> '');
end;

function TFunctionInfo.GetHasProfileScore: Boolean;
begin
  Result := FHasProfileScore;
end;

function TFunctionInfo.GetProfileScore: Double;
begin
  Result := FProfileScore;
end;

procedure TFunctionInfo.SetProfileScore(Value: Double);
begin
  FProfileScore := Value;
  FHasProfileScore := True;
end;

procedure TFunctionInfo.ClearProfileScore;
begin
  FProfileScore := 0;
  FHasProfileScore := False;
end;

function TFunctionInfo.GetPriority: Integer;
begin
  Result := FPriority;
end;

function TFunctionInfo.GetProc: Pointer;
begin
  Result := FProc;
end;

procedure TFunctionInfo.DoSetFlags(const Value: Cardinal);
begin
  FFlags := Value;
  Binding.NeedRebind := True;
end;

procedure TFunctionInfo.DoSetName(const Value: string);
begin
  FName := Value;
end;

procedure TFunctionInfo.SetEnabled(Value: boolean);
begin
  if (FEnabled = Value) then
    exit;
  FEnabled := Value;
  Binding.NeedRebind := True;
end;

function TFunctionInfo.SetFlags(const Value: Cardinal): IFunctionInfo;
begin
  FFlags := Value;
  Binding.NeedRebind := True;
  Result := Self;
end;

function TFunctionInfo.SetName(const Value: string): IFunctionInfo;
begin
  FName := Value;
  Binding.NeedRebind := True;
  Result := Self;
end;


procedure TFunctionInfo.SetPriority(Value: Integer);
begin
  FPriority := Value;
  Binding.NeedRebind := True;
end;

//------------------------------------------------------------------------------
//
//      IBindingInfo
//
//------------------------------------------------------------------------------
type
  TBindingInfo = class(TInterfacedObject, IBindingInfo)
  private type
    TFunctionInfoList = TList<IFunctionInfo>;

  private
    FRegistry: Pointer;          // weak reference to owning TFunctionRegistry
    FNeedRebind: boolean;
    FFunctionID: NativeInt;      // Either an ID or a pointer
    FBindVariable: PPointer;     // Pointer to the function delegate
    FName: string;
    FFunctions: TFunctionInfoList;
    FBenchmark: TBindingBenchmark;
    FBenchmarkVersion: Cardinal;
    FBenchmarkMode: TBindingBenchmarkMode;
    FProfiledSignature: string;

  private
    function FindBestFunctionInfo(PriorityCallback: TFunctionPriority = nil): IFunctionInfo;

  private
    // IBindingInfo
    function GetFunctionID: NativeInt;
    function GetBindVariable: PPointer;
    function GetNeedRebind: boolean;
    procedure SetNeedRebind(Value: boolean);
    function GetName: string;
    procedure SetName(const Value: string);
    function GetHasName: Boolean;
    function GetBenchmark: TBindingBenchmark;
    procedure DoSetBenchmark(Value: TBindingBenchmark);
    function GetBenchmarkVersion: Cardinal;
    procedure SetBenchmarkVersion(Value: Cardinal);
    function GetBenchmarkMode: TBindingBenchmarkMode;
    procedure SetBenchmarkMode(Value: TBindingBenchmarkMode);
    function GetProfiledSignature: string;
    procedure SetProfiledSignature(const Value: string);
    function RegisterBenchmark(ABenchmark: TBindingBenchmark; AVersion: Cardinal = 0; AMode: TBindingBenchmarkMode = bmAuto): IBindingInfo;
    function Add(AProc: Pointer; AInstructionSupport: TInstructionSupport; APriority: Integer): IFunctionInfo;
    function FindImplementation(const Name: string): IFunctionInfo; overload;
    function FindImplementation(Proc: pointer): IFunctionInfo; overload;
    function GetEnumerator: TEnumerator<IFunctionInfo>;
    function FindFunction(PriorityCallback: TFunctionPriority = nil): Pointer;
    function Rebind(PriorityCallback: TFunctionPriority = nil; AForce: boolean = False): boolean;

  public
    constructor Create(ARegistry: TFunctionRegistry; AFunctionID: NativeInt; ABindVariable: PPointer);
    destructor Destroy; override;
  end;

//------------------------------------------------------------------------------

constructor TBindingInfo.Create(ARegistry: TFunctionRegistry; AFunctionID: NativeInt; ABindVariable: PPointer);
begin
  inherited Create;
  FRegistry := Pointer(ARegistry);
  FFunctions := TFunctionInfoList.Create;
  FFunctionID := AFunctionID;
  FBindVariable := ABindVariable;
  FBenchmarkMode := bmAuto;
  FNeedRebind := True;
end;

destructor TBindingInfo.Destroy;
begin
  FFunctions.Free;
  inherited;
end;

//------------------------------------------------------------------------------

function TBindingInfo.FindBestFunctionInfo(PriorityCallback: TFunctionPriority = nil): IFunctionInfo;
var
  MinPriority, Priority: Integer;
  FunctionInfo: IFunctionInfo;
  UseProfiles: Boolean;
  HasAnyEligible: Boolean;
  BestScore, ScoreLimit, NoiseThreshold: Double;
  Engine: IBindingProfilerEngine;
begin
  Result := nil;

  // When using default resolution (no custom PriorityCallback), prefer
  // profiled scores if every enabled, CPU-supported variant has a score.
  if not Assigned(PriorityCallback) then
  begin
    UseProfiles := True;
    HasAnyEligible := False;
    BestScore := MaxDouble;

    for FunctionInfo in FFunctions do
    begin
      if (not FunctionInfo.Enabled) then
        continue;

      if (DefaultPriority(FunctionInfo) = TFunctionRegistry.INVALID_PRIORITY) then
        continue;

      HasAnyEligible := True;
      if (not FunctionInfo.HasProfileScore) then
      begin
        UseProfiles := False;
        break;
      end;

      if (FunctionInfo.ProfileScore < BestScore) then
        BestScore := FunctionInfo.ProfileScore;
    end;

    if UseProfiles and HasAnyEligible then
    begin
      Engine := TFunctionRegistry.ProfilerEngine;
      if (Engine <> nil) then
        NoiseThreshold := Engine.NoiseThreshold
      else
        NoiseThreshold := DEFAULT_NOISE_THRESHOLD;

      if (NoiseThreshold < 0) then
        NoiseThreshold := 0;

      ScoreLimit := BestScore * (1.0 + NoiseThreshold);
      MinPriority := TFunctionRegistry.INVALID_PRIORITY;

      // Among variants within the noise threshold of the fastest score,
      // tie-break using static Priority and InstructionSupport.
      for FunctionInfo in FFunctions do
      begin
        if (not FunctionInfo.Enabled) then
          continue;

        Priority := DefaultPriority(FunctionInfo);
        if (Priority = TFunctionRegistry.INVALID_PRIORITY) then
          continue;

        if (FunctionInfo.ProfileScore > ScoreLimit) then
          continue;

        if (Priority < MinPriority) or ((Result <> nil) and (Priority = MinPriority) and (UInt64(FunctionInfo.InstructionSupport) > UInt64(Result.InstructionSupport))) then
        begin
          Result := FunctionInfo;
          MinPriority := Priority;
        end;
      end;

      if (Result <> nil) then
        Exit;
    end;

    PriorityCallback := DefaultPriority;
  end;

  MinPriority := TFunctionRegistry.INVALID_PRIORITY;

  for FunctionInfo in FFunctions do
  begin
    if (not FunctionInfo.Enabled) then
      continue;

    Priority := PriorityCallback(FunctionInfo);

    // For functions with equal priority we use the one that has the highest
    // instruction support (e.g. ASM trumps Pascal, SSE trumps MMX, AVX
    // trumps SSE, etc).
    if (Priority < MinPriority) or ((Result <> nil) and (Priority = MinPriority) and (UInt64(FunctionInfo.InstructionSupport) > UInt64(Result.InstructionSupport))) then
    begin
      Result := FunctionInfo;
      MinPriority := Priority;
    end;
  end;
end;

//------------------------------------------------------------------------------

function TBindingInfo.FindFunction(PriorityCallback: TFunctionPriority): Pointer;
var
  Info: IFunctionInfo;
begin
  Info := FindBestFunctionInfo(PriorityCallback);
  if (Info <> nil) then
    Result := Info.Proc
  else
    Result := nil;
end;

//------------------------------------------------------------------------------

function TBindingInfo.Rebind(PriorityCallback: TFunctionPriority; AForce: boolean): boolean;
var
  Engine: IBindingProfilerEngine;
begin
  if (not AForce) and (not FNeedRebind) and (not Assigned(PriorityCallback)) then
    Exit(False);

  // When resolving with default priority and a benchmark is registered:
  // - During unit initialization (before deferred profiling), only load cached scores.
  // - After deferred profiling has run (e.g., dynamically added variants), profile on demand.
  if (not Assigned(PriorityCallback)) and Assigned(FBenchmark) then
  begin
    Engine := TFunctionRegistry.ProfilerEngine;
    if (Engine <> nil) and Engine.Enabled then
    begin
      if TFunctionRegistry.HasDeferredProfiled and (FBenchmarkMode = bmAuto) then
        Engine.ProfileBinding(TFunctionRegistry(FRegistry), Self, False)
      else
        Engine.TryLoadProfile(TFunctionRegistry(FRegistry), Self);
    end;
  end;

  FBindVariable^ := FindFunction(PriorityCallback);
  Result := (FBindVariable^ <> nil);

  FNeedRebind := False;
end;

//------------------------------------------------------------------------------

function TBindingInfo.FindImplementation(Proc: pointer): IFunctionInfo;
var
  FunctionInfo: IFunctionInfo;
begin
  for FunctionInfo in FFunctions do
    if (FunctionInfo.Proc = Proc) then
      Exit(FunctionInfo);
  Result := nil;
end;

function TBindingInfo.FindImplementation(const Name: string): IFunctionInfo;
var
  FunctionInfo: IFunctionInfo;
begin
  for FunctionInfo in FFunctions do
    if (FunctionInfo.Name = Name) then
      Exit(FunctionInfo);
  Result := nil;
end;

//------------------------------------------------------------------------------

function TBindingInfo.Add(AProc: Pointer; AInstructionSupport: TInstructionSupport; APriority: Integer): IFunctionInfo;
begin
  Result := TFunctionInfo.Create(Self, AProc, AInstructionSupport, APriority);

  // We need to get the last first when enumerating, so the list must be in reverse insertion order
  FFunctions.Insert(0, Result);

  FProfiledSignature := '';
  FNeedRebind := True;
end;

//------------------------------------------------------------------------------

function TBindingInfo.GetFunctionID: NativeInt;
begin
  Result := FFunctionID;
end;

function TBindingInfo.GetBindVariable: PPointer;
begin
  Result := FBindVariable;
end;

function TBindingInfo.GetName: string;
begin
  Result := FName;
  if (Result = '') then
{$if defined(TARGET_x86)} // Issue 362: Older versions of Delphi (XE4 at least) lacks the IntToHex(Value) overload
    Result := '@'+IntToHex(UInt32(Self), 8);
{$elseif defined(TARGET_x64)}
    Result := '@'+IntToHex(UInt64(Self), 16);
{$else}
    Result := '@'+IntToHex(NativeUInt(Self));
{$ifend}
end;

function TBindingInfo.GetHasName: Boolean;
begin
  Result := (FName <> '');
end;

function TBindingInfo.GetBenchmark: TBindingBenchmark;
begin
  Result := FBenchmark;
end;

procedure TBindingInfo.DoSetBenchmark(Value: TBindingBenchmark);
begin
  FBenchmark := Value;
  FProfiledSignature := '';
  FNeedRebind := True;
end;

function TBindingInfo.GetBenchmarkVersion: Cardinal;
begin
  Result := FBenchmarkVersion;
end;

procedure TBindingInfo.SetBenchmarkVersion(Value: Cardinal);
begin
  if (FBenchmarkVersion = Value) then
    exit;
  FBenchmarkVersion := Value;
  FProfiledSignature := '';
  FNeedRebind := True;
end;

function TBindingInfo.GetBenchmarkMode: TBindingBenchmarkMode;
begin
  Result := FBenchmarkMode;
end;

procedure TBindingInfo.SetBenchmarkMode(Value: TBindingBenchmarkMode);
begin
  FBenchmarkMode := Value;
end;

function TBindingInfo.GetProfiledSignature: string;
begin
  Result := FProfiledSignature;
end;

procedure TBindingInfo.SetProfiledSignature(const Value: string);
begin
  FProfiledSignature := Value;
end;

function TBindingInfo.RegisterBenchmark(ABenchmark: TBindingBenchmark; AVersion: Cardinal; AMode: TBindingBenchmarkMode): IBindingInfo;
begin
  FBenchmark := ABenchmark;
  FBenchmarkVersion := AVersion;
  FBenchmarkMode := AMode;
  FProfiledSignature := '';
  FNeedRebind := True;
  Result := Self;
end;

function TBindingInfo.GetNeedRebind: boolean;
begin
  Result := FNeedRebind;
end;

procedure TBindingInfo.SetName(const Value: string);
begin
  FName := Value;
end;

procedure TBindingInfo.SetNeedRebind(Value: boolean);
begin
  FNeedRebind := Value;
end;

//------------------------------------------------------------------------------

function TBindingInfo.GetEnumerator: TEnumerator<IFunctionInfo>;
begin
  Result := FFunctions.GetEnumerator;
end;


//------------------------------------------------------------------------------
//
//      TFunctionRegistry
//
//------------------------------------------------------------------------------
constructor TFunctionRegistry.Create;
begin
  FBindings := TBindingInfoList.Create;
end;

destructor TFunctionRegistry.Destroy;
begin
  Clear;
  FBindings.Free;
  inherited;
end;

//------------------------------------------------------------------------------

class destructor TFunctionRegistry.Destroy;
begin
  FProfilerEngine := nil;
  FBindingRegistries.Free;
  FBindingRegistries := nil;
end;

class function TFunctionRegistry.GetHasDeferredProfiled: Boolean;
begin
  Result := (FDeferredProfiled <> 0);
end;

class procedure TFunctionRegistry.EnsureProfiled;
var
  Engine: IBindingProfilerEngine;
begin
  // Fast lock-free check
  if (FDeferredProfiled <> 0) then
    Exit;

  Engine := FProfilerEngine;
  if (Engine = nil) or (not Engine.Enabled) then
    Exit;

  ProfileLock.Enter;
  try
    if (FDeferredProfiled <> 0) then
      Exit;

    // Mark deferred profiling as active/complete BEFORE running benchmarks so
    // any benchmark that instantiates TCustomBitmap32 does not recurse.
    FDeferredProfiled := 1;
    Engine.ProfileAll(False);
  finally
    ProfileLock.Leave;
  end;
end;

class procedure TFunctionRegistry.ReprofileAll(AClearCache: Boolean; AIncludeExplicit: Boolean);
var
  Engine: IBindingProfilerEngine;
begin
  Engine := FProfilerEngine;
  if (Engine = nil) or (not Engine.Enabled) then
    Exit;

  ProfileLock.Enter;
  try
    FDeferredProfiled := 1;
    if AClearCache then
      Engine.ClearCache;
    Engine.ProfileAll(True, AIncludeExplicit);
  finally
    ProfileLock.Leave;
  end;
end;

procedure TFunctionRegistry.ProfileAll(AForce: Boolean; AIncludeExplicit: Boolean);
var
  Engine: IBindingProfilerEngine;
begin
  Engine := FProfilerEngine;
  if (Engine = nil) or (not Engine.Enabled) then
    Exit;

  Engine.ProfileRegistry(Self, AForce, AIncludeExplicit);
end;

class procedure TFunctionRegistry.ResetDeferredProfiling;
begin
  ProfileLock.Enter;
  try
    FDeferredProfiled := 0;
  finally
    ProfileLock.Leave;
  end;
end;

class function TFunctionRegistry.NewRegistry(const Name: string): TFunctionRegistry;
begin
  if (FBindingRegistries = nil) then
    FBindingRegistries := TObjectList<TFunctionRegistry>.Create;

  Result := TFunctionRegistry.Create;
  FBindingRegistries.Add(Result);

  Result.Name := Name;
end;

class function TFunctionRegistry.FindRegistry(const Name: string): TFunctionRegistry;
begin
  if (FBindingRegistries <> nil) then
    for Result in FBindingRegistries do
      if (SameText(Result.Name, Name)) then
        exit;

  Result := nil;
end;

//------------------------------------------------------------------------------

function TFunctionRegistry.Add(BindVariable: PPointer; Proc: Pointer; InstructionSupport: TInstructionSupport; Priority: Integer; Flags: Cardinal): IFunctionInfo;
var
  BindingInfo: IBindingInfo;
  FunctionID: NativeInt;
begin
  BindingInfo := FindBinding(BindVariable);

  if (BindingInfo = nil) then
  begin
    FunctionID := BindVariableToFunctionID(BindVariable);
    if (FunctionID <> -1) then
      BindingInfo := FindBinding(FunctionID);
  end;

{$if defined(BINDING_AUTO_REGISTER)}

  // Auto-register the binding if it isn't already registered
  if (BindingInfo = nil) then
    BindingInfo := RegisterBinding(BindVariable);

{$else}

  if (BindingInfo = nil) then
    raise Exception.CreateFmt('Binding %p not registered', [BindVariable]);

{$ifend}

  Result := BindingInfo.Add(Proc, InstructionSupport, Priority);
  Result.Flags := Flags;
end;

function TFunctionRegistry.Add(FunctionID: NativeInt; Proc: Pointer; InstructionSupport: TInstructionSupport; Priority: Integer; Flags: Cardinal): IFunctionInfo;
var
  BindingInfo: IBindingInfo;
begin
  BindingInfo := GetBinding(FunctionID);

  Result := BindingInfo.Add(Proc, InstructionSupport, Priority);
  Result.Flags := Flags;
end;

//------------------------------------------------------------------------------

procedure TFunctionRegistry.Clear;
begin
  FBindings.Clear;
end;

//------------------------------------------------------------------------------

function TFunctionRegistry.BindVariableToFunctionID(BindVariable: PPointer): NativeInt;
var
  BindingInfo: IBindingInfo;
begin
  Result := -1;
  for BindingInfo in Self do
    if (BindingInfo.BindVariable = BindVariable) then
    begin
      Result := BindingInfo.FunctionID;
      break;
    end;
end;

//------------------------------------------------------------------------------

function TFunctionRegistry.FindFunction(BindVariable: PPointer; PriorityCallback: TFunctionPriority): Pointer;
begin
  Result := Bindings[BindVariable].FindFunction(PriorityCallback);
end;

function TFunctionRegistry.FindFunction(FunctionID: NativeInt; PriorityCallback: TFunctionPriority): Pointer;
begin
  Result := GetBinding(FunctionID).FindFunction(PriorityCallback);
end;

//------------------------------------------------------------------------------

function TFunctionRegistry.GetBinding(const Name: string): IBindingInfo;
begin
  Result := FindBinding(Name);
  if (Result = nil) then
    raise Exception.CreateFmt('Binding "%s" not registered', [Name]);
end;

function TFunctionRegistry.GetBinding(BindVariable: PPointer): IBindingInfo;
begin
  Result := FindBinding(BindVariable);
  if (Result = nil) then
    raise Exception.CreateFmt('Binding "%p" not registered', [BindVariable]);
end;

function TFunctionRegistry.GetBinding(FunctionID: NativeInt): IBindingInfo;
begin
  Result := FindBinding(FunctionID);
  if (Result = nil) then
    raise Exception.CreateFmt('Binding "%d" not registered', [FunctionID]);
end;

//------------------------------------------------------------------------------

function TFunctionRegistry.FindBinding(const Name: string): IBindingInfo;
var
  BindingInfo: IBindingInfo;
begin
  for BindingInfo in Self do
    if (BindingInfo.Name = Name) then
      Exit(BindingInfo);
  Result := nil;
end;

function TFunctionRegistry.FindBinding(BindVariable: PPointer): IBindingInfo;
var
  BindingInfo: IBindingInfo;
begin
  for BindingInfo in Self do
    if (BindingInfo.BindVariable = BindVariable) then
      Exit(BindingInfo);
  Result := nil;
end;

function TFunctionRegistry.FindBinding(FunctionID: NativeInt): IBindingInfo;
begin
  if (not FBindings.TryGetValue(FunctionID, Result)) then
    Result := nil;
end;

//------------------------------------------------------------------------------

function TFunctionRegistry.FindImplementation(const Name: string): IFunctionInfo;
var
  BindingInfo: IBindingInfo;
begin
  for BindingInfo in Self do
  begin
    Result := BindingInfo.FindImplementation(Name);
    if (Result <> nil) then
      exit;
  end;
  Result := nil;
end;

function TFunctionRegistry.FindImplementation(Proc: pointer): IFunctionInfo;
var
  BindingInfo: IBindingInfo;
begin
  for BindingInfo in Self do
  begin
    Result := BindingInfo.FindImplementation(Proc);
    if (Result <> nil) then
      exit;
  end;
  Result := nil;
end;

//------------------------------------------------------------------------------

function TFunctionRegistry.GetEnumerator: TEnumerator<IBindingInfo>;
begin
  Result := FBindings.Values.GetEnumerator;
end;

//------------------------------------------------------------------------------

function TFunctionRegistry.GetNeedRebind: boolean;
var
  BindingInfo: IBindingInfo;
begin
  for BindingInfo in Self do
    if (BindingInfo.NeedRebind) then
      Exit(True);
  Result := False;
end;

//------------------------------------------------------------------------------

function TFunctionRegistry.Rebind(BindVariable: PPointer; PriorityCallback: TFunctionPriority): boolean;
begin
  Result := Bindings[BindVariable].Rebind(PriorityCallback);
end;

function TFunctionRegistry.Rebind(FunctionID: NativeInt; PriorityCallback: TFunctionPriority): boolean;
begin
  Result := GetBinding(FunctionID).Rebind(PriorityCallback);
end;

//------------------------------------------------------------------------------

procedure TFunctionRegistry.RebindAll(AForce: boolean; PriorityCallback: TFunctionPriority);
begin
  RebindAll(PriorityCallback, AForce);
end;

procedure TFunctionRegistry.RebindAll(PriorityCallback: TFunctionPriority; AForce: boolean);
var
  BindingInfo: IBindingInfo;
begin
  for BindingInfo in Self do
    BindingInfo.Rebind(PriorityCallback, AForce);
end;

//------------------------------------------------------------------------------

function TFunctionRegistry.RegisterBinding(BindVariable: PPointer; const Name: string): IBindingInfo;
begin
  Result := RegisterBinding(NativeInt(BindVariable), BindVariable, Name);
end;

function TFunctionRegistry.RegisterBinding(FunctionID: NativeInt; BindVariable: PPointer; const Name: string): IBindingInfo;
begin
  Result := TBindingInfo.Create(Self, FunctionID, BindVariable);
  FBindings.Add(FunctionID, Result);
  Result.Name := Name;
end;

//------------------------------------------------------------------------------

initialization
  ProfileLock := TCriticalSection.Create;

finalization
  TFunctionRegistry.ProfilerEngine := nil;
  FreeAndNil(ProfileLock);

end.
