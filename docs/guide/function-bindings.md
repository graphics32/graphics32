# Function Bindings

Graphics32 achieves high performance across a wide range of processors by providing multiple implementations of critical low-level routines—such as Pure Pascal, x86/x64 assembler, SSE2, SSE4.1, and AVX2 variants—and selecting the fastest supported implementation at run time.

Rather than scattering `if isSSE2 in CPU.InstructionSupport` branches through hot loops, Graphics32 dispatches through **delegates** managed by the **Function Binding System** in [[GR32_Bindings]] (with optional empirical auto-tuning in [[GR32.Bindings.Profiler]]).

---

## Architecture

The binding system organizes dispatchable routines into a three-level hierarchy:

1. **Registry ([[TFunctionRegistry]])**: A named container (typically one per unit, such as `'GR32_Blend'` or `'GR32_LowLevel'`) that holds related bindings. Registries created with [[NewRegistry]] (or [[TFunctionRegistry.NewRegistry]]) are tracked globally in [[TFunctionRegistry.BindingRegistries]] and freed automatically at shutdown.
2. **Binding ([[IBindingInfo]])**: Represents a single bound delegate (e.g., `CombineMem`), identified by its variable address (`BindVariable`, `FunctionID`) and an optional human-readable `Name`. A binding owns a list of candidate implementations and an optional run-time [[TBindingBenchmark]].
3. **Implementation ([[IFunctionInfo]])**: Describes one concrete routine (`Proc`) that implements the binding, along with its required CPU features (`InstructionSupport`), static `Priority`, user `Flags`, `Enabled` state, `Name`, and optional measured `ProfileScore`.

```mermaid
flowchart LR
    Global["TFunctionRegistry.BindingRegistries"] --> Reg["TFunctionRegistry<br>(e.g. GR32_Blend)"]
    Reg --> Bind["IBindingInfo<br>(e.g. CombineMem)"]
    Bind --> F1["IFunctionInfo<br>CombineMem_Pas<br>[isPascal]"]
    Bind --> F2["IFunctionInfo<br>CombineMem_ASM<br>[isAssembler]"]
    Bind --> F3["IFunctionInfo<br>CombineMem_SSE2<br>[isSSE2]"]
    Bind -. "Rebind writes winner" .-> Var["Delegate<br>CombineMem: TCombineMem"]
```

Once bound, calling `CombineMem(...)` is a direct indirect call through the delegate with zero lookup overhead.

---

## Resolution and Priority Rules

When [[IBindingInfo.Rebind]] or [[TFunctionRegistry.RebindAll]] runs, the binding system selects the winning implementation from all candidates where `Enabled = True`.

### Static Priority & CPU Feature Filtering

When no profiled scores are available (or when a custom [[TFunctionPriority]] callback is supplied), each enabled candidate is evaluated by `PriorityCallback` (defaulting to [[DefaultPriority]], which points to [[DefaultPriorityProc]]):

1. **CPU Support Filter**: [[DefaultPriorityProc]] checks whether `Info.InstructionSupport <= GR32_System.CPU.InstructionSupport`. (If `isReference` is present, it is treated as implying `isPascal`.) Unsupported variants return `TFunctionRegistry.INVALID_PRIORITY` and are excluded.
2. **Priority Comparison**: Lower integer values indicate higher priority:
   - `BindingPriorityBetter` (`-1`) — higher precedence
   - `BindingPriorityDefault` (`0`) — standard precedence
   - `BindingPriorityWorse` (`1`) — lower precedence
   - `TFunctionRegistry.BEST_PRIORITY` (`-MaxInt`) / `WORST_PRIORITY` (`MaxInt - 1`)
3. **Instruction-Set Tie-Breaking**: When two eligible candidates have the same priority, the one with the higher `UInt64(InstructionSupport)` bitmask wins (so `isAVX2` beats `isSSE2`, which beats `isAssembler`, which beats `isPascal`).

### Custom Priority Callbacks

Passing a custom [[TFunctionPriority]] function to [[IBindingInfo.Rebind]], [[TFunctionRegistry.RebindAll]], or assigning [[DefaultPriority]] lets applications customize selection—for example, forcing Pure Pascal implementations for debugging, or inspecting user-defined [[IFunctionInfo.Flags]].

::: info Note
Passing a non-nil `PriorityCallback` always bypasses run-time profiled scores and evaluates candidates strictly through the callback.
:::

---

## Run-Time Profiling and Caching

Static priorities work well when newer instruction sets are strictly faster, but real-world CPUs often break that assumption:
- Multiple algorithms targeting the same Instruction Set Architecture (e.g., several Pascal or SSE2 variants) can perform differently across CPU microarchitectures.
- Newer SIMD instructions can occasionally lose to older ones due to frequency throttling, setup overhead on short spans, or memory-bandwidth limits.

To handle this automatically, [[GR32.Bindings.Profiler]] provides an [[IBindingProfilerEngine]] implementation that empirically benchmarks eligible variants on the host machine and caches the results on disk.

### Deferred Profiling Lifecycle

Running live benchmarks inside unit `initialization` sections is unsafe (lookup tables may not be initialized yet, and multiple units may still be registering variants). Instead, Graphics32 uses a two-phase lifecycle:

```mermaid
flowchart TD
    Init["Unit initialization<br>RegisterBinding / Add / RebindAll"] --> CacheCheck{"Cached profile<br>on disk?"}
    CacheCheck -- "Hit" --> BindCached["Load ProfileScores<br>& bind fastest variant"]
    CacheCheck -- "Miss" --> BindStatic["Bind using static Priority<br>& CPU InstructionSupport"]

    BindCached --> FirstBmp["First TCustomBitmap32.Create<br>calls TFunctionRegistry.EnsureProfiled"]
    BindStatic --> FirstBmp

    FirstBmp --> Deferred{"Uncached bmAuto<br>bindings exist?"}
    Deferred -- "No" --> Ready["Ready (fast lock-free gate<br>on subsequent calls)"]
    Deferred -- "Yes" --> Pin["Pin P-core affinity<br>& warm up CPU"]
    Pin --> Bench["Run interleaved benchmarks<br>& compute lower-tail scores"]
    Bench --> Save["Rebind winners & atomically<br>save INI cache"]
    Save --> Ready
```

1. **Unit `initialization`**: `Rebind` / `RebindAll` never runs live benchmarks. It only loads previously cached scores via [[IBindingProfilerEngine.TryLoadProfile]] (if present and valid) and otherwise falls back to static priority.
2. **First `TCustomBitmap32.Create`**: Invokes [[TFunctionRegistry.EnsureProfiled]] through a fast lock-free gate. Any uncached `bmAuto` binding with a registered benchmark, at least 2 CPU-supported variants, and explicit names on the binding and all eligible variants is benchmarked once, rebound, and persisted.
3. **Dynamic Post-Init Additions**: If a plugin or unit calls `Binding.Add(...)` and `Binding.Rebind` *after* deferred profiling has completed (`TFunctionRegistry.HasDeferredProfiled = True`), `Rebind` detects the changed variant-set signature and profiles that single binding on demand (for `bmAuto` bindings).

::: tip
As mentioned, profiling is automatically initiated by the first instantiation of a Graphics32 bitmap.

If you do not create bitmaps, but would still like to have the profiling performed, you can simply call [[TFunctionRegistry.EnsureProfiled]] at a place of your choice. Just avoid doing it from an initialization section unless you are sure that all dependencies have already executed.
Also note that it's safe, and virtually cost-free, to call [[TFunctionRegistry.EnsureProfiled]] multiple times; Only the first invocation will actually perform a profile.
:::

### Benchmark Modes (`bmAuto` vs `bmExplicit`)

Each benchmarked binding has a [[TBindingBenchmarkMode]]:
- **`bmAuto`** (default): Profiled automatically during deferred startup and on-demand `Rebind`.
- **`bmExplicit`**: Never profiled automatically. Cached scores are still loaded if available, but live benchmarking only runs when explicitly requested (e.g., via [[TBindingProfiler.ProfileBinding]], [[TBindingProfiler.ProfileRegistry]], or `ReprofileAll(False, True)`).

### Measurement & Noise-Margin Tie-Breaking

To produce reliable timings on modern desktop and hybrid CPUs:
- **Affinity Pinning & Warmup**: Before the first live benchmark, the profiler pins the thread to performance cores (`SetPerformanceAffinityMask`) and executes a brief CPU warmup loop to ramp out of idle sleep states.
- **Adaptive Iteration Calibration**: During warmup, each candidate's `Iterations` count is calibrated independently (starting at `1` and scaling up until a single call spans at least 100 timer ticks and 20 µs) so fast routines are not skewed by clock quantization while slow routines are not needlessly multiplied. Timed samples are normalized to nanoseconds per single iteration.
- **Rotated Interleaved Rounds**: Timed rounds run candidates in interleaved round-robin order while rotating the starting candidate each round (`FRound mod N`), eliminating systematic cache and branch-predictor order bias. Each binding runs at least 3 timed rounds (up to 25 rounds) within [[TBindingProfiler.TimeBudgetMs]] (default `12 ms`, scaled up to 4x for bindings with more than 6 variants).
- **Early Elimination & Convergence**: After 2 timed rounds, any candidate whose best sample is at least 2.5x slower than the current leader is dropped for subsequent rounds (extreme outliers ≥ 5x slower and ≥ 2 ms are dropped after 1 round), while retaining their collected scores for fallback ordering. After at least 5 timed rounds, the session also stops early if the leader's median time is faster than every other active candidate's minimum time by more than `NoiseThreshold`.
- **Lower-Tail Aggregation**: Scores are computed from the 10th percentile (when ≥ 10 samples) or the minimum sample, rejecting positive latency spikes caused by OS interrupts.
- **Noise Threshold Tie-Breaking**: During selection, any enabled variant within `BestScore * (1 + NoiseThreshold)` (default `0.03`, i.e., 3%) is treated as tied with the fastest variant, and ties are broken using static `Priority` and `UInt64(InstructionSupport)`.
- **Graceful Fallback**: Disabling a winning variant (`Info.Enabled := False`) automatically selects the next-fastest enabled variant using its stored `ProfileScore` without re-benchmarking. Any exception raised by a benchmark is caught and safely falls back to static priorities.

### Cache Fingerprinting & Persistence

Profile scores are saved to a per-environment INI file:

- **Windows**: `%LOCALAPPDATA%\Graphics32\profiles_<fingerprint>.ini`
- **POSIX (FPC/Lazarus)**: `$XDG_CACHE_HOME/graphics32/profiles_<fingerprint>.ini` or `~/.cache/graphics32/profiles_<fingerprint>.ini`

The `<fingerprint>` ([[TBindingProfiler.EnvironmentFingerprint]]) is a 64-bit FNV-1a hash of:
- `CPU.Vendor`, `CPU.Signature`, and `CPU.InstructionSupport`
- Target architecture (`x86`, `x64`, `arm`, `arm64`)
- Compiler version and build mode (e.g., `Delphi-37.0-Release`, `Delphi-37.0-Debug`, `FPC-3.2.2-Release`, `FPC-3.2.2-Debug`)
- [[TBindingProfiler.LibraryVersion]] (set to `Graphics32Version` during `GR32` initialization)

Each binding section `[<RegistryName>.<BindingName>]` stores a `Signature` encoding `BenchmarkVersion` plus the sorted names and instruction masks of all eligible variants, along with a `ProfiledDate` (`YYYY-MM-DD`). Adding, renaming, or changing an eligible variant—or incrementing [[IBindingInfo.BenchmarkVersion]]—invalidates only that binding's cache entry, and entries older than [[TBindingProfiler.CacheMaxAgeDays]] (default `90` days; `0` disables expiration) are automatically re-profiled. Files are written to a temporary file and atomically replaced so concurrent launches never observe partial writes.

### Controlling Profiling

- **Compile-time**: Define or undefine `BINDING_PROFILING` in `GR32.inc` (enabled by default). Undefining it prevents [[GR32.Bindings.Profiler]] from registering its engine at startup.
- **Run-time**: Configure [[TBindingProfiler]] before creating the first `TCustomBitmap32`:
  - `TBindingProfiler.Enabled := False;` — disable profiling completely.
  - `TBindingProfiler.CachePath := '...';` — override the cache directory.
  - `TBindingProfiler.TimeBudgetMs := 20;` — adjust per-binding budget.
  - `TBindingProfiler.NoiseThreshold := 0.05;` — adjust tie-breaking margin.
  - `TBindingProfiler.CacheMaxAgeDays := 90;` — set cache entry TTL in days (`0` disables expiration).
  - `TBindingProfiler.LibraryVersion := '...';` — override the version string included in the environment fingerprint.
  - `TBindingProfiler.ProfileDebugBuilds := True;` — enable profiling in `DEBUG` builds (disabled by default).
  - `TBindingProfiler.ClearCache;` / `TBindingProfiler.ReprofileAll(True);` — clear cache or force fresh profiling.

---

## Practical Examples

### 1. Creating a Custom Registry and Binding

```pascal
unit MyImageOps;

interface

uses
  GR32, GR32_Bindings;

type
  TInvertScanlineProc = procedure(Dest: PColor32; Count: Integer);

var
  InvertScanline: TInvertScanlineProc;
  MyOpsRegistry: TFunctionRegistry;

implementation

procedure InvertScanline_Pas(Dest: PColor32; Count: Integer);
var
  i: Integer;
begin
  for i := 0 to Count - 1 do
  begin
    Dest^ := Dest^ xor $00FFFFFF;
    Inc(Dest);
  end;
end;

procedure InvertScanline_SSE2(Dest: PColor32; Count: Integer);
begin
  // Optimized SSE2 implementation...
end;

initialization
  MyOpsRegistry := NewRegistry('MyImageOps');
  MyOpsRegistry.RegisterBinding(@@InvertScanline, 'InvertScanline');

  MyOpsRegistry[@@InvertScanline].Add(@InvertScanline_Pas, [isPascal]).Name := 'InvertScanline_Pas';
  MyOpsRegistry[@@InvertScanline].Add(@InvertScanline_SSE2, [isSSE2]).Name := 'InvertScanline_SSE2';

  MyOpsRegistry.RebindAll;
end.
```

### 2. Adding a Custom Variant to an Existing Graphics32 Registry

You can register your own optimized variant on any existing Graphics32 registry (such as `GR32_Blend` or `GR32_LowLevel`) without modifying Graphics32 source files:

```pascal
uses
  GR32, GR32_Bindings, GR32_Blend;

procedure MyCustomCombineMem(F: TColor32; var B: TColor32; W: TColor32);
begin
  // Custom implementation...
end;

procedure RegisterCustomBlendVariant;
var
  Binding: IBindingInfo;
  Info: IFunctionInfo;
begin
  Binding := BlendRegistry[@@CombineMem];
  Info := Binding.Add(@MyCustomCombineMem, [isAVX2], BindingPriorityBetter);
  Info.Name := 'CombineMem_MyCustomAVX2';
  Binding.Rebind;
end;
```

### 3. Overriding Selection or Disabling a Specific Variant

To force Pure Pascal implementations (for example, when debugging or comparing output against a reference implementation):

```pascal
function PascalOnlyPriority(const Info: IFunctionInfo): Integer;
begin
  if isPascal in Info.InstructionSupport then
    Result := Info.Priority
  else
    Result := TFunctionRegistry.INVALID_PRIORITY;
end;

procedure UsePascalBlendRoutines;
begin
  BlendRegistry.RebindAll(PascalOnlyPriority, True);
end;
```

To disable a single variant and automatically fall back to the next-best implementation:

```pascal
var
  Binding: IBindingInfo;
  Info: IFunctionInfo;
begin
  Binding := BlendRegistry[@@CombineMem];
  Info := Binding.FindImplementation('CombineMem_SSE2');
  if Info <> nil then
  begin
    Info.Enabled := False;
    Binding.Rebind;
  end;
end;
```

### 4. Writing a Run-Time Benchmark Callback

Use [[IBindingProfiler.Next]] to iterate over candidate variants. For destructive or in-place algorithms, wrap buffer reinitialization between [[IBindingProfiler.Pause]] and [[IBindingProfiler.Resume]]:

```pascal
procedure Benchmark_InvertScanline(const Profiler: IBindingProfiler);
var
  SourceBuf, WorkBuf: array[0..4095] of TColor32;
  RawProc: Pointer;
  Proc: TInvertScanlineProc;
  i, Iter, Iterations: Integer;
begin
  // Initialize reference input once outside the timing loop
  for i := 0 to High(SourceBuf) do
    SourceBuf[i] := Color32(i and $FF, (i * 5) and $FF, (i * 11) and $FF, $FF);

  while Profiler.Next(RawProc, Iterations) do
  begin
    // Exclude buffer reset from the timed measurement
    Profiler.Pause;
    Move(SourceBuf[0], WorkBuf[0], SizeOf(WorkBuf));
    Profiler.Resume;

    Proc := TInvertScanlineProc(RawProc);
    for Iter := 1 to Iterations do
      Proc(@WorkBuf[0], Length(WorkBuf));
  end;
end;

// Register the benchmark on the binding (requires explicit Names on binding and variants)
MyOpsRegistry[@@InvertScanline].RegisterBenchmark(Benchmark_InvertScanline, 1, bmAuto);
```

---

## Built-In Graphics32 Registries

Graphics32 uses named registries across its core subsystems. Any registry can be retrieved at runtime via `TFunctionRegistry.FindRegistry(Name)` or through the unit's exported registry variable/function:

| Registry Name | Unit | Purpose |
| --- | --- | --- |
| `GR32` | [[GR32]] | Core bitmap pixel/scanline operations |
| `GR32_Blend` | [[GR32_Blend]] | Alpha blending, color merging, line combining, and EMMS |
| `GR32_LowLevel` | [[GR32_LowLevel]] | Memory fill, move, clamp, wrap, and low-level array primitives |
| `GR32_Math` | [[GR32_Math]] | Fixed-point and floating-point math routines |
| `GR32_Resamplers` | [[GR32_Resamplers]] | Stretch/resampling kernels and interpolation helpers |
| `GR32_Filters` | [[GR32_Filters]] | Image filter scanline operations |
| `GR32_Transforms` | [[GR32_Transforms]] | Affine and projective coordinate transforms |
| `GR32_ColorGradients` | [[GR32_ColorGradients]] | Gradient lookup and span evaluation |
| `GR32_Polygons` | [[GR32_Polygons]] | Polygon span fillers and rasterization primitives |
| `GR32_Polygons.AggLite` | `GR32_Polygons.AggLite` | AGG-Lite span fill routines |
| `GR32_VPR` | [[GR32_VPR]] | Vectorial Polygon Rasterizer span rendering |
| `GR32_MicroTiles` | `GR32_MicroTiles` | Micro-tile repaint region operations |
| `GR32.Blur` | [[GR32.Blur]] | Blur filter kernels |
| `GR32.Transpose` | [[GR32.Transpose]] | 2D bitmap transpose routines |

---

## See Also

- [CPU Feature Detection](/guide/cpu-feature-detection)
- [SIMD Optimizations](/guide/simd-optimizations)
- [[GR32_Bindings]]
- [[GR32.Bindings.Profiler]]
- [[GR32.CPUID]]
