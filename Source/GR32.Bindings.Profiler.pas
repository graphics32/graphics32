unit GR32.Bindings.Profiler;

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
 * The Original Code is Run-time Function Binding Profiler for Graphics32
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

uses
  GR32_Bindings;

type
  //----------------------------------------------------------------------------
  //
  //      TBindingProfiler
  //
  //----------------------------------------------------------------------------
  // Public control surface for the default run-time binding profiler engine.
  //----------------------------------------------------------------------------
  TBindingProfiler = class
  private
    class function GetEnabled: Boolean; static;
    class procedure SetEnabled(Value: Boolean); static;
    class function GetCachePath: string; static;
    class procedure SetCachePath(const Value: string); static;
    class function GetTimeBudgetMs: Cardinal; static;
    class procedure SetTimeBudgetMs(Value: Cardinal); static;
    class function GetNoiseThreshold: Double; static;
    class procedure SetNoiseThreshold(Value: Double); static;
    class function GetProfileDebugBuilds: Boolean; static;
    class procedure SetProfileDebugBuilds(Value: Boolean); static;
    class function GetLibraryVersion: string; static;
    class procedure SetLibraryVersion(const Value: string); static;
    class function GetCacheMaxAgeDays: Cardinal; static;
    class procedure SetCacheMaxAgeDays(Value: Cardinal); static;
  public
    class function Engine: IBindingProfilerEngine; static;
    class function CurrentCacheFileName: string; static;
    class function EnvironmentFingerprint: string; static;

    // Delete persisted cache file for the current environment and clear in-memory scores.
    class procedure ClearCache; static;

    // Force re-profiling of all benchmarkable bindings across all registries.
    class procedure ReprofileAll(AClearCache: Boolean = False; AIncludeExplicit: Boolean = False); static;

    // Profile all benchmarkable bindings in a single registry (including bmExplicit by default).
    class procedure ProfileRegistry(Registry: TFunctionRegistry; AForce: Boolean = False; AIncludeExplicit: Boolean = True); static;

    // Profile a single binding (including bmExplicit) and rebind it to the winning variant.
    class function ProfileBinding(Registry: TFunctionRegistry; const Binding: IBindingInfo; AForce: Boolean = False): Boolean; static;

    // Runtime enable/disable switch. Default True.
    class property Enabled: Boolean read GetEnabled write SetEnabled;

    // Optional override for the cache directory. Empty = OS per-user cache dir.
    class property CachePath: string read GetCachePath write SetCachePath;

    // Per-binding time budget in milliseconds. Default 12 ms.
    class property TimeBudgetMs: Cardinal read GetTimeBudgetMs write SetTimeBudgetMs;

    // Relative tie-breaking noise threshold (e.g. 0.03 = 3%). Default 0.03.
    class property NoiseThreshold: Double read GetNoiseThreshold write SetNoiseThreshold;

    // Whether profiling runs in DEBUG builds. Default False (Debug builds
    // always use a separate environment fingerprint when enabled).
    class property ProfileDebugBuilds: Boolean read GetProfileDebugBuilds write SetProfileDebugBuilds;

    // Library version included in the environment fingerprint so upgrades
    // automatically invalidate cached profiles. Set by GR32 initialization.
    class property LibraryVersion: string read GetLibraryVersion write SetLibraryVersion;

    // Maximum age of cached per-binding profile entries in days before they are
    // treated as stale and re-profiled. Default 90 days; 0 disables expiration.
    class property CacheMaxAgeDays: Cardinal read GetCacheMaxAgeDays write SetCacheMaxAgeDays;
  end;

implementation

uses
{$if not defined(FRAMEWORK_LCL)}
  {$ifdef MSWINDOWS}
  Winapi.Windows,
  {$endif}
  System.SysUtils,
  System.Classes,
  System.IniFiles,
  System.SyncObjs,
  System.Generics.Collections,
{$else}
  {$ifdef MSWINDOWS}
  Windows,
  {$endif}
  SysUtils,
  Classes,
  IniFiles,
  SyncObjs,
  Generics.Collections,
{$ifend}
  GR32.CPUID,
  GR32_System;

const
  CACHE_FORMAT_VERSION = 1;
  DEFAULT_CACHE_MAX_AGE_DAYS = 90;
  DEFAULT_TIME_BUDGET_MS = 12;
  DEFAULT_NOISE_THRESHOLD = 0.03;
  MIN_TIMED_ROUNDS = 3;
  MAX_TIMED_ROUNDS = 25;
  CPU_WARMUP_MS = 3;
  // Candidate count covered by the base TimeBudgetMs before scaling up for
  // larger experimental variant sets (capped at MAX_BUDGET_SCALE_FACTOR * TimeBudgetMs).
  BASE_BUDGET_CANDIDATES = 6;
  MAX_BUDGET_SCALE_FACTOR = 4;
  // Early elimination (racing) thresholds: drop clearly uncompetitive variants
  // so slow implementations do not consume the per-binding time budget.
  MIN_ELIMINATION_ROUNDS = 2;
  ELIMINATION_FACTOR = 2.5;
  // Minimum timed rounds before checking statistical convergence (leader's
  // median faster than runner-up's minimum by more than NoiseThreshold).
  MIN_CONVERGENCE_ROUNDS = 5;
  // Adaptive iteration calibration thresholds: scale each candidate's inner
  // iteration count during warmup until a single timed call spans enough timer
  // ticks and duration to keep quantization error well below NoiseThreshold.
  MIN_CALIBRATION_TICKS = 100;
  MIN_CALIBRATION_NS = 20000.0; // 20 us
  MAX_CALIBRATION_ITERATIONS = 65536;
  MAX_CALIBRATION_STEPS = 8;
  // Extreme outlier cutoff after 1 timed round when a variant is both much
  // slower than the leader and exceeds a significant absolute duration.
  OUTLIER_ELIMINATION_FACTOR = 5.0;
  OUTLIER_MIN_DURATION_NS = 2.0e6; // 2 ms

var
  // Sink variable used by WarmUpCPU to prevent dead-code elimination.
  GWarmupSink: Cardinal;

// Brief spin loop to ramp the pinned core out of idle P-state / Turbo sleep
// before the first live binding measurement.
procedure WarmUpCPU(DurationMs: Cardinal);
var
  SW: TStopwatch;
  BudgetTicks: Int64;
  i: Integer;
  Acc: Cardinal;
begin
  if (TStopwatch.Frequency <= 0) or (DurationMs = 0) then
    Exit;

  BudgetTicks := (TStopwatch.Frequency * Int64(DurationMs)) div 1000;
  Acc := $12345678;
  SW := TStopwatch.StartNew;
  while (SW.ElapsedTicks < BudgetTicks) do
  begin
    for i := 1 to 1024 do
    begin
      Acc := Acc xor (Acc shl 13);
      Acc := Acc xor (Acc shr 17);
      Acc := Acc xor (Acc shl 5);
    end;
  end;
  GWarmupSink := Acc;
end;

//------------------------------------------------------------------------------
//
//      Helper functions
//
//------------------------------------------------------------------------------

function FNV1a64(const S: UTF8String): UInt64;
var
  i: Integer;
begin
  Result := UInt64($CBF29CE484222325);
  for i := 1 to Length(S) do
  begin
    Result := Result xor Byte(S[i]);
    Result := Result * UInt64($100000001B3);
  end;
end;

function GetTargetArchName: string;
begin
{$if defined(CPUX64) or defined(TARGET_x64) or defined(WIN64)}
  Result := 'x64';
{$elseif defined(CPUX86) or defined(TARGET_x86) or defined(WIN32)}
  Result := 'x86';
{$elseif defined(CPUARM64) or defined(CPUAARCH64)}
  Result := 'arm64';
{$elseif defined(CPUARM)}
  Result := 'arm';
{$else}
  Result := 'other';
{$ifend}
end;

function GetInvariantFormatSettings: TFormatSettings;
begin
  Result := FormatSettings;
  Result.DecimalSeparator := '.';
  Result.ThousandSeparator := #0;
end;

function GetCompilerBuildName: string;
begin
{$if defined(FPC)}
  {$if declared(FPC_FULLVERSION)}
  Result := 'FPC-' +
    IntToStr(FPC_FULLVERSION div 10000) + '.' +
    IntToStr((FPC_FULLVERSION div 100) mod 100) + '.' +
    IntToStr(FPC_FULLVERSION mod 100);
  {$else}
  Result := 'FPC';
  {$ifend}
{$else}
  Result := 'Delphi-' + FloatToStrF(CompilerVersion, ffFixed, 6, 1, GetInvariantFormatSettings);
{$ifend}
{$if defined(DEBUG)}
  Result := Result + '-Debug';
{$else}
  Result := Result + '-Release';
{$ifend}
end;

function FormatISODate(const ADate: TDateTime): string;
var
  Year, Month, Day: Word;
begin
  DecodeDate(ADate, Year, Month, Day);
  Result := Format('%.4d-%.2d-%.2d', [Year, Month, Day]);
end;

function TryParseISODate(const S: string; out ADate: TDateTime): Boolean;
var
  Year, Month, Day: Integer;
begin
  Result := False;
  if (Length(S) <> 10) or (S[5] <> '-') or (S[8] <> '-') then
    Exit;

  if (not TryStrToInt(Copy(S, 1, 4), Year)) or
     (not TryStrToInt(Copy(S, 6, 2), Month)) or
     (not TryStrToInt(Copy(S, 9, 2), Day)) then
    Exit;

  if (Year < 1900) or (Year > 9999) or (Month < 1) or (Month > 12) or (Day < 1) or (Day > 31) then
    Exit;

  Result := TryEncodeDate(Word(Year), Word(Month), Word(Day), ADate);
end;

function GetDefaultCacheDir: string;
{$ifdef MSWINDOWS}
var
  Buf: array[0..MAX_PATH] of Char;
  Len: Cardinal;
{$endif}
begin
{$ifdef MSWINDOWS}
  Result := GetEnvironmentVariable('LOCALAPPDATA');
  if (Result = '') then
  begin
    Len := GetTempPath(MAX_PATH, Buf);
    if (Len > 0) then
      SetString(Result, Buf, Len);
  end;
  if (Result <> '') then
    Result := IncludeTrailingPathDelimiter(Result) + 'Graphics32';
{$else}
  Result := GetEnvironmentVariable('XDG_CACHE_HOME');
  if (Result <> '') then
    Result := IncludeTrailingPathDelimiter(Result) + 'graphics32'
  else
  begin
    Result := GetEnvironmentVariable('HOME');
    if (Result <> '') then
      Result := IncludeTrailingPathDelimiter(Result) + '.cache/graphics32';
  end;
{$endif}
end;

function EffectiveInstructionSupport(const Info: IFunctionInfo): TInstructionSupport;
begin
  Result := Info.InstructionSupport;
  // isReference implies Pascal (matches DefaultPriorityProc)
  if (isReference in Result) then
    Result := Result - [isReference] + [isPascal];
end;

function IsCandidateSupported(const Info: IFunctionInfo): Boolean;
begin
  Result := (EffectiveInstructionSupport(Info) <= GR32_System.CPU.InstructionSupport);
end;

procedure SortDoubles(var Arr: TArray<Double>; Count: Integer);
var
  i, j: Integer;
  Key: Double;
begin
  for i := 1 to Count - 1 do
  begin
    Key := Arr[i];
    j := i - 1;
    while (j >= 0) and (Arr[j] > Key) do
    begin
      Arr[j + 1] := Arr[j];
      Dec(j);
    end;
    Arr[j + 1] := Key;
  end;
end;

procedure SortStringsOrdinal(var Arr: TArray<string>);
var
  i, j: Integer;
  Key: string;
begin
  for i := 1 to High(Arr) do
  begin
    Key := Arr[i];
    j := i - 1;
    while (j >= 0) and (CompareStr(Arr[j], Key) > 0) do
    begin
      Arr[j + 1] := Arr[j];
      Dec(j);
    end;
    Arr[j + 1] := Key;
  end;
end;

procedure SortCandidatesByScore(var Arr: TArray<IFunctionInfo>);
var
  i, j: Integer;
  Key: IFunctionInfo;
begin
  for i := 1 to High(Arr) do
  begin
    Key := Arr[i];
    j := i - 1;
    while (j >= 0) and
          ((Arr[j].ProfileScore > Key.ProfileScore) or
           ((Arr[j].ProfileScore = Key.ProfileScore) and (CompareStr(Arr[j].Name, Key.Name) > 0))) do
    begin
      Arr[j + 1] := Arr[j];
      Dec(j);
    end;
    Arr[j + 1] := Key;
  end;
end;

//------------------------------------------------------------------------------
//
//      TBindingProfilerSession
//
//------------------------------------------------------------------------------
// Implements IBindingProfiler for a single binding's measurement session.
//------------------------------------------------------------------------------
type
  TBindingProfilerSession = class(TInterfacedObject, IBindingProfiler)
  private
    FCandidates: TArray<IFunctionInfo>;
    FSamples: TArray<TArray<Double>>;
    FSampleCounts: TArray<Integer>;
    FMinSample: TArray<Double>;
    FEliminated: TArray<Boolean>;
    FIterations: TArray<Integer>;
    FActiveCount: Integer;
    FInWarmup: Boolean;
    FCalibSteps: Integer;
    FZeroTickSteps: Integer;
    FStepInRound: Integer;
    FRoundOffset: Integer;
    FRound: Integer;
    FActiveIndex: Integer;
    FTimeBudgetNs: Double;
    FNoiseThreshold: Double;
    FTicksToNs: Double;
    FSessionStopwatch: TStopwatch;
    FCallStopwatch: TStopwatch;
    FPaused: Boolean;

    procedure EliminateSlowCandidates;
    function HasConverged: Boolean;
  public
    constructor Create(const ACandidates: TArray<IFunctionInfo>; ATimeBudgetMs: Cardinal; ANoiseThreshold: Double);

    // IBindingProfiler
    function Next(out Proc: Pointer; out Iterations: Integer): Boolean;
    procedure Pause;
    procedure Resume;

    // Computes and assigns ProfileScore for every candidate.
    // Returns False if any candidate received zero timed samples or a
    // degenerate non-positive score.
    function ApplyScores: Boolean;

    // Number of timed rounds completed per candidate.
    property Rounds: Integer read FRound;
  end;

constructor TBindingProfilerSession.Create(const ACandidates: TArray<IFunctionInfo>; ATimeBudgetMs: Cardinal; ANoiseThreshold: Double);
var
  i: Integer;
begin
  inherited Create;
  FCandidates := ACandidates;
  SetLength(FSamples, Length(FCandidates));
  SetLength(FSampleCounts, Length(FCandidates));
  SetLength(FMinSample, Length(FCandidates));
  SetLength(FEliminated, Length(FCandidates));
  SetLength(FIterations, Length(FCandidates));
  FActiveCount := Length(FCandidates);
  for i := 0 to High(FCandidates) do
  begin
    SetLength(FSamples[i], MAX_TIMED_ROUNDS);
    FSampleCounts[i] := 0;
    FMinSample[i] := 0.0;
    FEliminated[i] := False;
    FIterations[i] := 1;
  end;

  FInWarmup := True;
  FCalibSteps := 0;
  FZeroTickSteps := 0;
  FStepInRound := 0;
  FRoundOffset := 0;
  FRound := 0;
  FActiveIndex := -1;
  FTimeBudgetNs := ATimeBudgetMs * 1e6;
  FNoiseThreshold := ANoiseThreshold;
  if (TStopwatch.Frequency > 0) then
    FTicksToNs := 1e9 / TStopwatch.Frequency
  else
    FTicksToNs := 1.0;
  FPaused := False;
end;

procedure TBindingProfilerSession.EliminateSlowCandidates;
var
  i: Integer;
  BestMin: Double;
  HasBest: Boolean;
begin
  if (FActiveCount <= 1) or (FRound < 1) then
    Exit;

  // Find the fastest single-sample time among all still-active candidates.
  HasBest := False;
  BestMin := 0.0;
  for i := 0 to High(FCandidates) do
  begin
    if (not FEliminated[i]) and (FSampleCounts[i] > 0) then
    begin
      if (not HasBest) or (FMinSample[i] < BestMin) then
      begin
        BestMin := FMinSample[i];
        HasBest := True;
      end;
    end;
  end;

  // Guard against zero-tick flukes where BestMin * Factor would be 0.
  if (not HasBest) or (BestMin <= 0.0) then
    Exit;

  if (FRound >= MIN_ELIMINATION_ROUNDS) then
  begin
    for i := 0 to High(FCandidates) do
    begin
      if (not FEliminated[i]) and (FActiveCount > 1) and
         (FMinSample[i] >= BestMin * ELIMINATION_FACTOR) then
      begin
        FEliminated[i] := True;
        Dec(FActiveCount);
      end;
    end;
  end else
  begin
    // Round 1: only drop extreme, slow outliers so a single OS spike on a fast
    // variant cannot eliminate it.
    for i := 0 to High(FCandidates) do
    begin
      if (not FEliminated[i]) and (FActiveCount > 1) and
         (FMinSample[i] >= OUTLIER_MIN_DURATION_NS) and
         (FMinSample[i] >= BestMin * OUTLIER_ELIMINATION_FACTOR) then
      begin
        FEliminated[i] := True;
        Dec(FActiveCount);
      end;
    end;
  end;
end;

function TBindingProfilerSession.HasConverged: Boolean;
var
  i, j, Count, LeaderIndex: Integer;
  Tmp: TArray<Double>;
  Med, LeaderMedian, RunnerUpMin: Double;
  HasRunnerUp: Boolean;
begin
  Result := False;
  if (FRound < MIN_CONVERGENCE_ROUNDS) or (FActiveCount < 2) then
    Exit;

  // Find the active candidate with the lowest median sample time.
  LeaderIndex := -1;
  LeaderMedian := 0.0;
  for i := 0 to High(FCandidates) do
  begin
    if FEliminated[i] then
      continue;
    Count := FSampleCounts[i];
    if (Count < MIN_CONVERGENCE_ROUNDS) then
      Exit;

    SetLength(Tmp, Count);
    for j := 0 to Count - 1 do
      Tmp[j] := FSamples[i][j];
    SortDoubles(Tmp, Count);
    Med := Tmp[Count div 2];

    if (LeaderIndex < 0) or (Med < LeaderMedian) then
    begin
      LeaderIndex := i;
      LeaderMedian := Med;
    end;
  end;

  if (LeaderIndex < 0) or (LeaderMedian <= 0.0) then
    Exit;

  // Find the fastest single sample among all other active candidates.
  HasRunnerUp := False;
  RunnerUpMin := 0.0;
  for i := 0 to High(FCandidates) do
  begin
    if (i = LeaderIndex) or FEliminated[i] or (FSampleCounts[i] <= 0) then
      continue;

    if (not HasRunnerUp) or (FMinSample[i] < RunnerUpMin) then
    begin
      RunnerUpMin := FMinSample[i];
      HasRunnerUp := True;
    end;
  end;

  // Stop early if the leader's typical (median) run is already faster than the
  // runner-up's best single run by more than NoiseThreshold.
  Result := HasRunnerUp and (LeaderMedian * (1.0 + FNoiseThreshold) < RunnerUpMin);
end;

function TBindingProfilerSession.Next(out Proc: Pointer; out Iterations: Integer): Boolean;
var
  ElapsedTicks, NeededByTicks, NeededByNs, Scale, NewIter: Int64;
  ElapsedNs: Double;
  Count: Integer;
begin
  // Finish timing the previous candidate invocation
  if (FActiveIndex >= 0) then
  begin
    if FCallStopwatch.IsRunning then
      FCallStopwatch.Stop;

    ElapsedTicks := FCallStopwatch.ElapsedTicks;

    if FInWarmup then
    begin
      // Adaptive calibration: scale this candidate's iteration count until a
      // single call spans enough ticks and duration to avoid clock quantization.
      ElapsedNs := ElapsedTicks * FTicksToNs;
      if (ElapsedTicks < MIN_CALIBRATION_TICKS) or (ElapsedNs < MIN_CALIBRATION_NS) then
      begin
        if (ElapsedTicks <= 0) then
          Inc(FZeroTickSteps)
        else
          FZeroTickSteps := 0;

        if (FIterations[FActiveIndex] < MAX_CALIBRATION_ITERATIONS) and
           (FCalibSteps < MAX_CALIBRATION_STEPS) and
           (FZeroTickSteps < 3) then
        begin
          if (ElapsedTicks > 0) and (ElapsedNs > 0.0) then
          begin
            NeededByTicks := (MIN_CALIBRATION_TICKS + ElapsedTicks - 1) div ElapsedTicks;
            NeededByNs := Trunc(MIN_CALIBRATION_NS / ElapsedNs) + 1;
            if (NeededByTicks > NeededByNs) then
              Scale := NeededByTicks
            else
              Scale := NeededByNs;
            if (Scale < 2) then
              Scale := 2
            else if (Scale > 16) then
              Scale := 16;
          end else
            Scale := 4;

          NewIter := Int64(FIterations[FActiveIndex]) * Scale;
          if (NewIter > MAX_CALIBRATION_ITERATIONS) then
            NewIter := MAX_CALIBRATION_ITERATIONS;
          FIterations[FActiveIndex] := Integer(NewIter);
          Inc(FCalibSteps);

          // Repeat warmup for the same candidate at the new iteration count
          Proc := FCandidates[FActiveIndex].Proc;
          Iterations := FIterations[FActiveIndex];
          FPaused := False;
          FCallStopwatch := TStopwatch.StartNew;
          Exit(True);
        end;
      end;
      FCalibSteps := 0;
      FZeroTickSteps := 0;
    end else
    begin
      // Normalize elapsed time to nanoseconds per single iteration
      ElapsedNs := (ElapsedTicks * FTicksToNs) / FIterations[FActiveIndex];
      Count := FSampleCounts[FActiveIndex];
      if (Count < Length(FSamples[FActiveIndex])) then
      begin
        FSamples[FActiveIndex][Count] := ElapsedNs;
        if (Count = 0) or (ElapsedNs < FMinSample[FActiveIndex]) then
          FMinSample[FActiveIndex] := ElapsedNs;
        FSampleCounts[FActiveIndex] := Count + 1;
      end;
    end;
  end;

  // Advance to the next candidate. Timed rounds rotate the starting candidate
  // by FRound mod N so no variant systematically inherits cache/branch state
  // from the same predecessor or always runs first after a round boundary.
  if (FActiveIndex < 0) then
  begin
    // First call: start warmup at candidate 0
    FInWarmup := True;
    FCalibSteps := 0;
    FZeroTickSteps := 0;
    FStepInRound := 0;
    FRoundOffset := 0;
    FRound := 0;
  end else
  begin
    Inc(FStepInRound);
    if (not FInWarmup) then
      while (FStepInRound < Length(FCandidates)) and
            FEliminated[(FRoundOffset + FStepInRound) mod Length(FCandidates)] do
        Inc(FStepInRound);

    if (FStepInRound >= Length(FCandidates)) then
    begin
      FStepInRound := 0;
      if FInWarmup then
      begin
        FInWarmup := False;
        FRound := 0;
        FRoundOffset := 0;
        FSessionStopwatch := TStopwatch.StartNew;
      end else
      begin
        Inc(FRound);
        EliminateSlowCandidates;
        if (FRound >= MAX_TIMED_ROUNDS) or
           ((FRound >= MIN_TIMED_ROUNDS) and
            ((FActiveCount <= 1) or
             (FSessionStopwatch.ElapsedTicks * FTicksToNs >= FTimeBudgetNs) or
             HasConverged)) then
        begin
          FActiveIndex := -1;
          Proc := nil;
          Iterations := 0;
          Exit(False);
        end;

        FRoundOffset := FRound mod Length(FCandidates);
        while (FStepInRound < Length(FCandidates)) and
              FEliminated[(FRoundOffset + FStepInRound) mod Length(FCandidates)] do
          Inc(FStepInRound);
        if (FStepInRound >= Length(FCandidates)) then
        begin
          FActiveIndex := -1;
          Proc := nil;
          Iterations := 0;
          Exit(False);
        end;
      end;
    end;
  end;

  FActiveIndex := (FRoundOffset + FStepInRound) mod Length(FCandidates);
  Proc := FCandidates[FActiveIndex].Proc;
  Iterations := FIterations[FActiveIndex];
  FPaused := False;
  FCallStopwatch := TStopwatch.StartNew;
  Result := True;
end;

procedure TBindingProfilerSession.Pause;
begin
  if (not FPaused) and FCallStopwatch.IsRunning then
  begin
    FCallStopwatch.Stop;
    FPaused := True;
  end;
end;

procedure TBindingProfilerSession.Resume;
begin
  if FPaused then
  begin
    FPaused := False;
    FCallStopwatch.Start;
  end;
end;

function TBindingProfilerSession.ApplyScores: Boolean;
var
  i, Count, ScoreIndex: Integer;
  Scores: TArray<Double>;
  MaxScore: Double;
begin
  // Ensure every candidate was timed at least once
  for i := 0 to High(FCandidates) do
    if (FSampleCounts[i] <= 0) then
      Exit(False);

  SetLength(Scores, Length(FCandidates));
  MaxScore := 0.0;

  for i := 0 to High(FCandidates) do
  begin
    Count := FSampleCounts[i];
    SortDoubles(FSamples[i], Count);
    // Use 10th percentile for >= 10 samples, otherwise minimum.
    // OS interrupts/preemptions only add positive latency, so the lower tail
    // best reflects true execution time.
    if (Count >= 10) then
      ScoreIndex := Count div 10
    else
      ScoreIndex := 0;

    Scores[i] := FSamples[i][ScoreIndex];
    if (Scores[i] < 0.0) then
      Exit(False);
    if (Scores[i] > MaxScore) then
      MaxScore := Scores[i];
  end;

  // Guard against degenerate zero-cost / dead-code-eliminated benchmarks where
  // no candidate produced any measurable execution time.
  if (MaxScore <= 0.0) then
    Exit(False);

  for i := 0 to High(FCandidates) do
    FCandidates[i].SetProfileScore(Scores[i]);

  Result := True;
end;


//------------------------------------------------------------------------------
//
//      TBindingProfilerEngine
//
//------------------------------------------------------------------------------
type
  TBindingProfilerEngine = class(TInterfacedObject, IBindingProfilerEngine)
  private
    FLock: TCriticalSection;
    FEnabled: Boolean;
    FCachePath: string;
    FTimeBudgetMs: Cardinal;
    FNoiseThreshold: Double;
    FProfileDebugBuilds: Boolean;
    FLibraryVersion: string;
    FCacheMaxAgeDays: Cardinal;

    FCacheIni: TMemIniFile;
    FLoadedFingerprint: string;
    FLoadedFileName: string;
    FCacheDirty: Boolean;

    function IsActive: Boolean;
    function ComputeEnvironmentFingerprint: string;
    function ResolveCacheFileName(const AFingerprint: string): string;
    procedure EnsureCacheLoaded;
    procedure SaveCacheLocked;
    function CollectEligibleCandidates(const Binding: IBindingInfo; out Candidates: TArray<IFunctionInfo>; out Signature: string): Boolean;
    function GetSectionName(Registry: TFunctionRegistry; const Binding: IBindingInfo): string;
    function TryLoadBindingLocked(Registry: TFunctionRegistry; const Binding: IBindingInfo; const Candidates: TArray<IFunctionInfo>; const Signature: string): Boolean;
    function ProfileBindingLocked(Registry: TFunctionRegistry; const Binding: IBindingInfo; AForce: Boolean;
      AManageAffinity: Boolean; var AAffinityPinned: Boolean; var AWarmedUp: Boolean; out CacheUpdated: Boolean): Boolean;
  public
    constructor Create;
    destructor Destroy; override;

    // IBindingProfilerEngine
    function GetEnabled: Boolean;
    procedure SetEnabled(Value: Boolean);
    function GetNoiseThreshold: Double;
    procedure SetNoiseThreshold(Value: Double);
    function TryLoadProfile(Registry: TFunctionRegistry; const Binding: IBindingInfo): Boolean;
    function ProfileBinding(Registry: TFunctionRegistry; const Binding: IBindingInfo; AForce: Boolean = False): Boolean;
    procedure ProfileRegistry(Registry: TFunctionRegistry; AForce: Boolean = False; AIncludeExplicit: Boolean = True);
    procedure ProfileAll(AForce: Boolean = False; AIncludeExplicit: Boolean = False);
    procedure ClearCache;

    property Enabled: Boolean read GetEnabled write SetEnabled;
    property NoiseThreshold: Double read GetNoiseThreshold write SetNoiseThreshold;
    property CachePath: string read FCachePath write FCachePath;
    property TimeBudgetMs: Cardinal read FTimeBudgetMs write FTimeBudgetMs;
    property ProfileDebugBuilds: Boolean read FProfileDebugBuilds write FProfileDebugBuilds;
    property LibraryVersion: string read FLibraryVersion write FLibraryVersion;
    property CacheMaxAgeDays: Cardinal read FCacheMaxAgeDays write FCacheMaxAgeDays;
  end;

constructor TBindingProfilerEngine.Create;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FEnabled := True;
  FCachePath := '';
  FTimeBudgetMs := DEFAULT_TIME_BUDGET_MS;
  FNoiseThreshold := DEFAULT_NOISE_THRESHOLD;
  FProfileDebugBuilds := False;
  FLibraryVersion := '';
  FCacheMaxAgeDays := DEFAULT_CACHE_MAX_AGE_DAYS;
  FCacheIni := nil;
  FCacheDirty := False;
end;

destructor TBindingProfilerEngine.Destroy;
begin
  FreeAndNil(FCacheIni);
  FreeAndNil(FLock);
  inherited;
end;

function TBindingProfilerEngine.GetEnabled: Boolean;
begin
  Result := FEnabled;
end;

procedure TBindingProfilerEngine.SetEnabled(Value: Boolean);
begin
  FEnabled := Value;
end;

function TBindingProfilerEngine.GetNoiseThreshold: Double;
begin
  Result := FNoiseThreshold;
end;

procedure TBindingProfilerEngine.SetNoiseThreshold(Value: Double);
begin
  FNoiseThreshold := Value;
end;

function TBindingProfilerEngine.IsActive: Boolean;
begin
  if (not FEnabled) then
    Exit(False);
{$if defined(DEBUG)}
  if (not FProfileDebugBuilds) then
    Exit(False);
{$ifend}
  Result := True;
end;

function TBindingProfilerEngine.ComputeEnvironmentFingerprint: string;
var
  KeyStr: string;
  Hash: UInt64;
begin
  KeyStr :=
    IntToStr(Ord(GR32_System.CPU.Vendor)) + '|' +
    IntToHex(GR32_System.CPU.Signature, 8) + '|' +
    IntToHex(UInt64(GR32_System.CPU.InstructionSupport), 16) + '|' +
    GetTargetArchName + '|' +
    GetCompilerBuildName + '|' +
    FLibraryVersion;

  Hash := FNV1a64(UTF8String(KeyStr));
  Result := IntToHex(Hash, 16);
end;

function TBindingProfilerEngine.ResolveCacheFileName(const AFingerprint: string): string;
var
  Dir: string;
begin
  if (FCachePath <> '') then
    Dir := FCachePath
  else
    Dir := GetDefaultCacheDir;

  if (Dir = '') then
    Exit('');

  Result := IncludeTrailingPathDelimiter(Dir) + 'profiles_' + AFingerprint + '.ini';
end;

procedure TBindingProfilerEngine.EnsureCacheLoaded;
var
  Fingerprint, FileName: string;
  Lines: TStringList;
begin
  Fingerprint := ComputeEnvironmentFingerprint;
  FileName := ResolveCacheFileName(Fingerprint);

  if (FCacheIni <> nil) and (FLoadedFingerprint = Fingerprint) and (FLoadedFileName = FileName) then
    Exit;

  FreeAndNil(FCacheIni);
  FCacheIni := TMemIniFile.Create('');
  FLoadedFingerprint := Fingerprint;
  FLoadedFileName := FileName;
  FCacheDirty := False;

  if (FileName = '') or (not FileExists(FileName)) then
    Exit;

  Lines := TStringList.Create;
  try
    try
      Lines.LoadFromFile(FileName);
      FCacheIni.SetStrings(Lines);
      if (FCacheIni.ReadInteger('Meta', 'FormatVersion', 0) <> CACHE_FORMAT_VERSION) then
        FCacheIni.Clear;
    except
      // Ignore corrupt or unreadable cache files
      FCacheIni.Clear;
    end;
  finally
    Lines.Free;
  end;
end;

procedure TBindingProfilerEngine.SaveCacheLocked;
var
  Dir, TmpFile: string;
  Lines: TStringList;
  PID: Cardinal;
begin
  if (not FCacheDirty) or (FCacheIni = nil) or (FLoadedFileName = '') then
    Exit;

  try
    Dir := ExtractFileDir(FLoadedFileName);
    if (Dir <> '') and (not DirectoryExists(Dir)) then
      if not ForceDirectories(Dir) then
        Exit;

    FCacheIni.WriteInteger('Meta', 'FormatVersion', CACHE_FORMAT_VERSION);
    if (FLibraryVersion <> '') then
      FCacheIni.WriteString('Meta', 'LibraryVersion', FLibraryVersion);
    FCacheIni.WriteString('Meta', 'CPU', GR32_System.CPU.VendorName + ' ' + IntToHex(GR32_System.CPU.Signature, 8));
    FCacheIni.WriteString('Meta', 'Arch', GetTargetArchName);
    FCacheIni.WriteString('Meta', 'Build', GetCompilerBuildName);

{$ifdef MSWINDOWS}
    PID := GetCurrentProcessId;
{$else}
    PID := Cardinal(GetProcessID);
{$endif}
    TmpFile := FLoadedFileName + '.' + IntToStr(PID) + '.tmp';

    Lines := TStringList.Create;
    try
      FCacheIni.GetStrings(Lines);
      Lines.SaveToFile(TmpFile);
    finally
      Lines.Free;
    end;

    // Atomic replace so concurrent launches never see a half-written cache
{$ifdef MSWINDOWS}
  {$if not declared(MOVEFILE_WRITE_THROUGH)}
    if not MoveFileEx(PChar(TmpFile), PChar(FLoadedFileName), MOVEFILE_REPLACE_EXISTING or $00000008) then
  {$else}
    if not MoveFileEx(PChar(TmpFile), PChar(FLoadedFileName), MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) then
  {$ifend}
      DeleteFile(TmpFile);
{$else}
    if not RenameFile(TmpFile, FLoadedFileName) then
      DeleteFile(TmpFile);
{$endif}

    FCacheDirty := False;
  except
    // Silently fall back to in-memory results if disk persistence fails
  end;
end;

function TBindingProfilerEngine.CollectEligibleCandidates(const Binding: IBindingInfo; out Candidates: TArray<IFunctionInfo>; out Signature: string): Boolean;
var
  Info: IFunctionInfo;
  List: TList<IFunctionInfo>;
  Entries: TArray<string>;
  RawKey: string;
  i: Integer;
begin
  Candidates := nil;
  Signature := '';

  if (Binding = nil) or (not Assigned(Binding.Benchmark)) or (not Binding.HasName) then
    Exit(False);

  List := TList<IFunctionInfo>.Create;
  try
    for Info in Binding do
    begin
      if not IsCandidateSupported(Info) then
        continue;

      // Require explicit variant names so runtime pointer addresses are never persisted
      if (not Info.HasName) then
        Exit(False);

      List.Add(Info);
    end;

    if (List.Count < 2) then
      Exit(False);

    SetLength(Candidates, List.Count);
    SetLength(Entries, List.Count);
    for i := 0 to List.Count - 1 do
    begin
      Candidates[i] := List[i];
      Entries[i] := List[i].Name + ':' + IntToHex(UInt64(EffectiveInstructionSupport(List[i])), 16);
    end;

    SortStringsOrdinal(Entries);

    RawKey := '';
    for i := 0 to High(Entries) do
      RawKey := RawKey + '|' + Entries[i];

    Signature := 'v' + IntToStr(Binding.BenchmarkVersion) + ':' + IntToHex(FNV1a64(UTF8String(RawKey)), 16);

    Result := True;
  finally
    List.Free;
  end;
end;

function TBindingProfilerEngine.GetSectionName(Registry: TFunctionRegistry; const Binding: IBindingInfo): string;
begin
  if (Registry <> nil) and (Registry.Name <> '') then
    Result := Registry.Name + '.' + Binding.Name
  else
    Result := Binding.Name;
end;

function TBindingProfilerEngine.TryLoadBindingLocked(Registry: TFunctionRegistry; const Binding: IBindingInfo; const Candidates: TArray<IFunctionInfo>; const Signature: string): Boolean;
var
  Section, CachedSig, DateStr, ScoreStr: string;
  ProfiledDate: TDateTime;
  Fmt: TFormatSettings;
  Scores: TArray<Double>;
  i: Integer;
begin
  Result := False;

  EnsureCacheLoaded;
  if (FCacheIni = nil) then
    Exit;

  Section := GetSectionName(Registry, Binding);
  CachedSig := FCacheIni.ReadString(Section, 'Signature', '');
  if (CachedSig <> Signature) then
    Exit;

  // Expire cached entries older than CacheMaxAgeDays (0 disables expiration)
  if (FCacheMaxAgeDays > 0) then
  begin
    DateStr := FCacheIni.ReadString(Section, 'ProfiledDate', '');
    if (not TryParseISODate(DateStr, ProfiledDate)) then
      Exit;
    if (Trunc(Date) - Trunc(ProfiledDate) >= Int64(FCacheMaxAgeDays)) then
      Exit;
  end;

  Fmt := GetInvariantFormatSettings;
  SetLength(Scores, Length(Candidates));

  for i := 0 to High(Candidates) do
  begin
    ScoreStr := FCacheIni.ReadString(Section, Candidates[i].Name, '');
    if (ScoreStr = '') or (not TryStrToFloat(ScoreStr, Scores[i], Fmt)) or (Scores[i] < 0) then
      Exit;
  end;

  for i := 0 to High(Candidates) do
    Candidates[i].SetProfileScore(Scores[i]);

  Binding.ProfiledSignature := Signature;
  Result := True;
end;

function TBindingProfilerEngine.ProfileBindingLocked(Registry: TFunctionRegistry; const Binding: IBindingInfo; AForce: Boolean;
  AManageAffinity: Boolean; var AAffinityPinned: Boolean; var AWarmedUp: Boolean; out CacheUpdated: Boolean): Boolean;
var
  Candidates: TArray<IFunctionInfo>;
  Signature, Section: string;
  Session: TBindingProfilerSession;
  SessionIntf: IBindingProfiler;
  Fmt: TFormatSettings;
  i: Integer;
  Stopwatch: TStopwatch;
  ProfileTimeMs: Double;
  EffectiveBudgetMs, MaxBudgetMs: Cardinal;
begin
  CacheUpdated := False;
  Result := False;

  if not CollectEligibleCandidates(Binding, Candidates, Signature) then
    Exit;

  // Already validly profiled in memory for this exact variant set?
  if (not AForce) and (Binding.ProfiledSignature = Signature) then
    Exit(True);

  // Try persisted cache first unless forcing a fresh benchmark
  if (not AForce) and TryLoadBindingLocked(Registry, Binding, Candidates, Signature) then
    Exit(True);

  // Lazily pin to performance cores and warm up CPU clock on first live miss
  if (not AAffinityPinned) then
    AAffinityPinned := SetPerformanceAffinityMask;

  try
    if (not AWarmedUp) then
    begin
      WarmUpCPU(CPU_WARMUP_MS);
      AWarmedUp := True;
    end;

    // Scale time budget proportionally for large variant sets (> BASE_BUDGET_CANDIDATES)
    // so high-variant bindings still collect enough rounds for stable statistics.
    EffectiveBudgetMs := FTimeBudgetMs;
    if (Length(Candidates) > BASE_BUDGET_CANDIDATES) then
    begin
      EffectiveBudgetMs := (FTimeBudgetMs * Cardinal(Length(Candidates))) div BASE_BUDGET_CANDIDATES;
      MaxBudgetMs := FTimeBudgetMs * MAX_BUDGET_SCALE_FACTOR;
      if (EffectiveBudgetMs > MaxBudgetMs) then
        EffectiveBudgetMs := MaxBudgetMs;
    end;

    // Run live benchmark session
    Stopwatch := TStopwatch.StartNew;
    Session := TBindingProfilerSession.Create(Candidates, EffectiveBudgetMs, FNoiseThreshold);
    SessionIntf := Session; // Keep reference-counted lifetime clean

    try
      Binding.Benchmark(SessionIntf);
    except
      // Never allow a faulty benchmark to crash the application
      for i := 0 to High(Candidates) do
        Candidates[i].ClearProfileScore;
      Binding.ProfiledSignature := '';
      Exit(False);
    end;
    Stopwatch.Stop;
  finally
    if AManageAffinity and AAffinityPinned then
    begin
      RestoreAffinityMask;
      AAffinityPinned := False;
    end;
  end;

  if not Session.ApplyScores then
  begin
    for i := 0 to High(Candidates) do
      Candidates[i].ClearProfileScore;
    Binding.ProfiledSignature := '';
    Exit(False);
  end;

  Binding.ProfiledSignature := Signature;

  if (TStopwatch.Frequency > 0) then
    ProfileTimeMs := (Stopwatch.ElapsedTicks * 1000.0) / TStopwatch.Frequency
  else
    ProfileTimeMs := 0.0;

  // Record in INI cache, sorted best (lowest score) first
  EnsureCacheLoaded;
  if (FCacheIni <> nil) then
  begin
    SortCandidatesByScore(Candidates);
    Section := GetSectionName(Registry, Binding);
    FCacheIni.EraseSection(Section);
    FCacheIni.WriteString(Section, 'Signature', Signature);
    FCacheIni.WriteString(Section, 'ProfiledDate', FormatISODate(Date));
    Fmt := GetInvariantFormatSettings;
    FCacheIni.WriteString(Section, 'ProfileTimeMs', FloatToStrF(ProfileTimeMs, ffFixed, 15, 2, Fmt));
    FCacheIni.WriteInteger(Section, 'Iterations', Session.Rounds);
    for i := 0 to High(Candidates) do
      FCacheIni.WriteString(Section, Candidates[i].Name, FloatToStrF(Candidates[i].ProfileScore, ffFixed, 15, 2, Fmt));
    FCacheDirty := True;
    CacheUpdated := True;
  end;

  Result := True;
end;

function TBindingProfilerEngine.TryLoadProfile(Registry: TFunctionRegistry; const Binding: IBindingInfo): Boolean;
var
  Candidates: TArray<IFunctionInfo>;
  Signature: string;
begin
  if not IsActive then
    Exit(False);

  FLock.Enter;
  try
    if not CollectEligibleCandidates(Binding, Candidates, Signature) then
      Exit(False);

    if (Binding.ProfiledSignature = Signature) then
      Exit(True);

    Result := TryLoadBindingLocked(Registry, Binding, Candidates, Signature);
  finally
    FLock.Leave;
  end;
end;

function TBindingProfilerEngine.ProfileBinding(Registry: TFunctionRegistry; const Binding: IBindingInfo; AForce: Boolean): Boolean;
var
  CacheUpdated, AffinityPinned, WarmedUp: Boolean;
begin
  if not IsActive then
    Exit(False);

  FLock.Enter;
  try
    AffinityPinned := False;
    WarmedUp := False;
    Result := ProfileBindingLocked(Registry, Binding, AForce, True, AffinityPinned, WarmedUp, CacheUpdated);
    if CacheUpdated then
    begin
      // Profiling a single binding invalidates any previously recorded full-pass total
      if (FCacheIni <> nil) then
        FCacheIni.DeleteKey('Meta', 'TotalProfileTimeMs');
      SaveCacheLocked;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TBindingProfilerEngine.ProfileRegistry(Registry: TFunctionRegistry; AForce: Boolean; AIncludeExplicit: Boolean);
var
  Binding: IBindingInfo;
  CacheUpdated, AnyUpdated: Boolean;
  AffinityPinned, WarmedUp: Boolean;
  Candidates: TArray<IFunctionInfo>;
  Signature: string;
begin
  if (not IsActive) or (Registry = nil) then
    Exit;

  FLock.Enter;
  try
    AnyUpdated := False;
    AffinityPinned := False;
    WarmedUp := False;

    try
      for Binding in Registry do
      begin
        if not Assigned(Binding.Benchmark) then
          continue;

        if (Binding.BenchmarkMode = bmExplicit) and (not AIncludeExplicit) then
        begin
          // Still load previously cached results if available
          if CollectEligibleCandidates(Binding, Candidates, Signature) and
             (Binding.ProfiledSignature <> Signature) and
             TryLoadBindingLocked(Registry, Binding, Candidates, Signature) then
          begin
            Binding.BindVariable^ := Binding.FindFunction(nil);
            Binding.NeedRebind := False;
          end;
          continue;
        end;

        if ProfileBindingLocked(Registry, Binding, AForce, False, AffinityPinned, WarmedUp, CacheUpdated) then
        begin
          if CacheUpdated then
            AnyUpdated := True;

          Binding.BindVariable^ := Binding.FindFunction(nil);
          Binding.NeedRebind := False;
        end;
      end;
    finally
      if AffinityPinned then
        RestoreAffinityMask;
    end;

    if AnyUpdated then
    begin
      // Single-registry profile invalidates any full-pass total
      if (FCacheIni <> nil) then
        FCacheIni.DeleteKey('Meta', 'TotalProfileTimeMs');
      SaveCacheLocked;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TBindingProfilerEngine.ProfileAll(AForce: Boolean; AIncludeExplicit: Boolean);
var
  Registries: TObjectList<TFunctionRegistry>;
  Registry: TFunctionRegistry;
  Binding: IBindingInfo;
  CacheUpdated, AnyUpdated, AnyCached: Boolean;
  AffinityPinned, WarmedUp: Boolean;
  TotalStopwatch: TStopwatch;
  TotalTimeMs: Double;
  Fmt: TFormatSettings;
  Candidates: TArray<IFunctionInfo>;
  Signature: string;
begin
  if not IsActive then
    Exit;

  FLock.Enter;
  try
    Registries := TFunctionRegistry.BindingRegistries;
    if (Registries = nil) then
      Exit;

    AnyUpdated := False;
    AnyCached := False;
    AffinityPinned := False;
    WarmedUp := False;
    TotalStopwatch := TStopwatch.StartNew;

    try
      for Registry in Registries do
      begin
        for Binding in Registry do
        begin
          if not Assigned(Binding.Benchmark) then
            continue;

          if (Binding.BenchmarkMode = bmExplicit) and (not AIncludeExplicit) then
          begin
            // Do not run live benchmarks for bmExplicit during automatic passes,
            // but still load and apply cached results if previously profiled.
            if CollectEligibleCandidates(Binding, Candidates, Signature) and
               (Binding.ProfiledSignature <> Signature) and
               TryLoadBindingLocked(Registry, Binding, Candidates, Signature) then
            begin
              Binding.BindVariable^ := Binding.FindFunction(nil);
              Binding.NeedRebind := False;
            end;
            continue;
          end;

          if ProfileBindingLocked(Registry, Binding, AForce, False, AffinityPinned, WarmedUp, CacheUpdated) then
          begin
            if CacheUpdated then
              AnyUpdated := True
            else
              AnyCached := True;

            // Update bound function pointer with the newly profiled winner
            Binding.BindVariable^ := Binding.FindFunction(nil);
            Binding.NeedRebind := False;
          end;
        end;
      end;
    finally
      if AffinityPinned then
        RestoreAffinityMask;
    end;

    TotalStopwatch.Stop;

    if AnyUpdated then
    begin
      if (FCacheIni <> nil) then
      begin
        if (not AnyCached) then
        begin
          if (TStopwatch.Frequency > 0) then
            TotalTimeMs := (TotalStopwatch.ElapsedTicks * 1000.0) / TStopwatch.Frequency
          else
            TotalTimeMs := 0.0;
          Fmt := GetInvariantFormatSettings;
          FCacheIni.WriteString('Meta', 'TotalProfileTimeMs', FloatToStrF(TotalTimeMs, ffFixed, 15, 2, Fmt));
        end else
          // Partial re-profile: remove stale full-pass total
          FCacheIni.DeleteKey('Meta', 'TotalProfileTimeMs');
      end;

      SaveCacheLocked;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TBindingProfilerEngine.ClearCache;
var
  FileName: string;
  Registries: TObjectList<TFunctionRegistry>;
  Registry: TFunctionRegistry;
  Binding: IBindingInfo;
  Info: IFunctionInfo;
begin
  FLock.Enter;
  try
    FileName := ResolveCacheFileName(ComputeEnvironmentFingerprint);
    if (FileName <> '') and FileExists(FileName) then
      DeleteFile(FileName);

    FreeAndNil(FCacheIni);
    FLoadedFingerprint := '';
    FLoadedFileName := '';
    FCacheDirty := False;

    Registries := TFunctionRegistry.BindingRegistries;
    if (Registries <> nil) then
    begin
      for Registry in Registries do
      begin
        for Binding in Registry do
        begin
          Binding.ProfiledSignature := '';
          for Info in Binding do
            Info.ClearProfileScore;
          Binding.NeedRebind := True;
        end;
      end;
    end;
  finally
    FLock.Leave;
  end;
end;


//------------------------------------------------------------------------------
//
//      TBindingProfiler singleton wrapper
//
//------------------------------------------------------------------------------
var
  GProfilerEngineObj: TBindingProfilerEngine = nil;
  GProfilerEngineIntf: IBindingProfilerEngine = nil;

function GetEngineObj: TBindingProfilerEngine;
begin
  if (GProfilerEngineObj = nil) then
  begin
    GProfilerEngineObj := TBindingProfilerEngine.Create;
    GProfilerEngineIntf := GProfilerEngineObj;
  end;
  Result := GProfilerEngineObj;
end;

class function TBindingProfiler.Engine: IBindingProfilerEngine;
begin
  GetEngineObj;
  Result := GProfilerEngineIntf;
end;

class function TBindingProfiler.EnvironmentFingerprint: string;
begin
  Result := GetEngineObj.ComputeEnvironmentFingerprint;
end;

class function TBindingProfiler.CurrentCacheFileName: string;
begin
  Result := GetEngineObj.ResolveCacheFileName(GetEngineObj.ComputeEnvironmentFingerprint);
end;

class function TBindingProfiler.GetEnabled: Boolean;
begin
  Result := GetEngineObj.Enabled;
end;

class procedure TBindingProfiler.SetEnabled(Value: Boolean);
begin
  GetEngineObj.Enabled := Value;
end;

class function TBindingProfiler.GetCachePath: string;
begin
  Result := GetEngineObj.CachePath;
end;

class procedure TBindingProfiler.SetCachePath(const Value: string);
begin
  GetEngineObj.CachePath := Value;
end;

class function TBindingProfiler.GetTimeBudgetMs: Cardinal;
begin
  Result := GetEngineObj.TimeBudgetMs;
end;

class procedure TBindingProfiler.SetTimeBudgetMs(Value: Cardinal);
begin
  GetEngineObj.TimeBudgetMs := Value;
end;

class function TBindingProfiler.GetNoiseThreshold: Double;
begin
  Result := GetEngineObj.NoiseThreshold;
end;

class procedure TBindingProfiler.SetNoiseThreshold(Value: Double);
begin
  GetEngineObj.NoiseThreshold := Value;
end;

class function TBindingProfiler.GetProfileDebugBuilds: Boolean;
begin
  Result := GetEngineObj.ProfileDebugBuilds;
end;

class procedure TBindingProfiler.SetProfileDebugBuilds(Value: Boolean);
begin
  GetEngineObj.ProfileDebugBuilds := Value;
end;

class function TBindingProfiler.GetLibraryVersion: string;
begin
  Result := GetEngineObj.LibraryVersion;
end;

class procedure TBindingProfiler.SetLibraryVersion(const Value: string);
begin
  GetEngineObj.LibraryVersion := Value;
end;

class function TBindingProfiler.GetCacheMaxAgeDays: Cardinal;
begin
  Result := GetEngineObj.CacheMaxAgeDays;
end;

class procedure TBindingProfiler.SetCacheMaxAgeDays(Value: Cardinal);
begin
  GetEngineObj.CacheMaxAgeDays := Value;
end;

class procedure TBindingProfiler.ClearCache;
begin
  GetEngineObj.ClearCache;
end;

class procedure TBindingProfiler.ReprofileAll(AClearCache: Boolean; AIncludeExplicit: Boolean);
begin
  TFunctionRegistry.ReprofileAll(AClearCache, AIncludeExplicit);
end;

class procedure TBindingProfiler.ProfileRegistry(Registry: TFunctionRegistry; AForce: Boolean; AIncludeExplicit: Boolean);
begin
  GetEngineObj.ProfileRegistry(Registry, AForce, AIncludeExplicit);
end;

class function TBindingProfiler.ProfileBinding(Registry: TFunctionRegistry; const Binding: IBindingInfo; AForce: Boolean): Boolean;
begin
  Result := GetEngineObj.ProfileBinding(Registry, Binding, AForce);
  if Result and (Binding <> nil) then
  begin
    Binding.BindVariable^ := Binding.FindFunction(nil);
    Binding.NeedRebind := False;
  end;
end;

//------------------------------------------------------------------------------

initialization
{$if defined(BINDING_PROFILING)}
  TFunctionRegistry.ProfilerEngine := TBindingProfiler.Engine;
{$ifend}

finalization
  if (TFunctionRegistry.ProfilerEngine = GProfilerEngineIntf) then
    TFunctionRegistry.ProfilerEngine := nil;
  GProfilerEngineObj := nil;
  GProfilerEngineIntf := nil;

end.
