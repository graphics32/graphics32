unit TestBindings;

interface

{$include GR32.inc}
{$define TestCacheObliviousTranspose32}

uses
  Classes, Types,
  TestFramework,
  GR32,
  GR32_Bindings,
  GR32.Bindings.Profiler;

type
  TTestBindings = class(TTestCase)
  private
    FRegistry: TFunctionRegistry;
    FTempCacheDir: string;
    FSaveCachePath: string;
    FSaveEnabled: Boolean;
    FSaveProfileDebugBuilds: Boolean;
    FSaveNoiseThreshold: Double;
    FSaveTimeBudgetMs: Cardinal;
    FSaveLibraryVersion: string;
    FSaveCacheMaxAgeDays: Cardinal;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestNewRegistry;
    procedure TestAddByID;
    procedure TestAddByRef;
    procedure TestRebindTiebreak;
    procedure TestSetEnabled;
    procedure TestInstructionSetNames;
    procedure TestProfilerSelectsFastest;
    procedure TestProfilerNoiseTiebreak;
    procedure TestProfilerDisableWinnerFallsBack;
    procedure TestProfilerCustomPriorityCallbackOverrides;
    procedure TestProfilerPersistenceAndCacheHit;
    procedure TestProfilerInvalidatesOnNewVariantSameISA;
    procedure TestProfilerInvalidatesOnBenchmarkVersion;
    procedure TestProfilerInvalidatesOnLibraryVersion;
    procedure TestProfilerInvalidatesOnCacheMaxAge;
    procedure TestProfilerSkipsUnnamedVariants;
    procedure TestProfilerPauseResume;
    procedure TestProfilerExceptionSafety;
    procedure TestProfilerZeroCostRejected;
    procedure TestProfilerEarlyElimination;
    procedure TestProfilerRotatesCandidateOrder;
    procedure TestProfilerEarlyStopOnClearSeparation;
    procedure TestProfilerAdaptiveIterations;
    procedure TestProfilerExplicitMode;
    procedure TestProfilerDeferredTriggerOnBitmapCreate;
    procedure TestBlendRegistryProfiling;
    procedure TestMathRegistryProfiling;
    procedure TestLowLevelRegistryProfiling;
    procedure TestTransposeRegistryProfiling;
  end;

implementation

uses
  GR32_System,
  GR32_Blend,
  GR32_Math,
  GR32_LowLevel,
  GR32.Transpose,
  GR32.CPUID,
  SysUtils,
  IniFiles,
  IOUtils,
  Math;

{$RANGECHECKS OFF}

type
  TProc = procedure(TestCase: TTestCase);

  TProcs = array[0..7] of TProc;

procedure ProcPascal(TestCase: TTestCase);
begin
end;

procedure ProcPascal2(TestCase: TTestCase);
begin
end;

procedure ProcPascal3(TestCase: TTestCase);
begin
end;

procedure ProcAsm(TestCase: TTestCase);
begin
end;

procedure ProcSSE(TestCase: TTestCase);
begin
end;

procedure ProcSSE2(TestCase: TTestCase);
begin
end;

const
  FlagTest = 1;

function FunctionPriorityPascal(const Info: IFunctionInfo): Integer;
begin
  Result := DefaultPriorityProc(Info); // This takes CPU and priority into account
  // Now handle Pascal flag
  if (isPascal in Info.InstructionSupport) then
    Dec(Result, 1024);
end;


procedure TTestBindings.SetUp;
begin
  inherited;

  FSaveCachePath := TBindingProfiler.CachePath;
  FSaveEnabled := TBindingProfiler.Enabled;
  FSaveProfileDebugBuilds := TBindingProfiler.ProfileDebugBuilds;
  FSaveNoiseThreshold := TBindingProfiler.NoiseThreshold;
  FSaveTimeBudgetMs := TBindingProfiler.TimeBudgetMs;
  FSaveLibraryVersion := TBindingProfiler.LibraryVersion;
  FSaveCacheMaxAgeDays := TBindingProfiler.CacheMaxAgeDays;

  FTempCacheDir := TPath.Combine(TPath.GetTempPath, 'GR32_BindingProfilerTest_' + IntToHex(Random(MaxInt), 8));
  TDirectory.CreateDirectory(FTempCacheDir);

  TBindingProfiler.CachePath := FTempCacheDir;
  TBindingProfiler.Enabled := True;
  TBindingProfiler.ProfileDebugBuilds := True;
  TBindingProfiler.NoiseThreshold := 0.03;
  TBindingProfiler.TimeBudgetMs := 12;
  TBindingProfiler.LibraryVersion := Graphics32Version;
  TBindingProfiler.CacheMaxAgeDays := 90;
  TBindingProfiler.ClearCache;

  if (FRegistry = nil) then
    FRegistry := NewRegistry('TestRegistry')
  else
  begin
    FRegistry.Clear;
    FRegistry.Name := 'TestRegistry';
  end;
end;

procedure TTestBindings.TearDown;
begin
  inherited;

  if (FRegistry <> nil) then
    FRegistry.Clear;

  TBindingProfiler.ClearCache;
  TBindingProfiler.CachePath := FSaveCachePath;
  TBindingProfiler.Enabled := FSaveEnabled;
  TBindingProfiler.ProfileDebugBuilds := FSaveProfileDebugBuilds;
  TBindingProfiler.NoiseThreshold := FSaveNoiseThreshold;
  TBindingProfiler.TimeBudgetMs := FSaveTimeBudgetMs;
  TBindingProfiler.LibraryVersion := FSaveLibraryVersion;
  TBindingProfiler.CacheMaxAgeDays := FSaveCacheMaxAgeDays;

  if (FTempCacheDir <> '') and TDirectory.Exists(FTempCacheDir) then
    TDirectory.Delete(FTempCacheDir, True);
end;

procedure TTestBindings.TestNewRegistry;
begin
  var RegistryAnonymous := NewRegistry;
  CheckNotNull(RegistryAnonymous);
  CheckEquals('', RegistryAnonymous.Name);

  var RegistryTest1 := NewRegistry('Test');
  CheckNotNull(RegistryTest1);
  CheckEquals('Test', RegistryTest1.Name);
  CheckTrue(RegistryTest1 <> RegistryAnonymous);

  var RegistryTest2 := NewRegistry(RegistryTest1.Name);
  CheckNotNull(RegistryTest2);
  CheckEquals(RegistryTest1.Name, RegistryTest2.Name);
  CheckTrue(RegistryTest1 <> RegistryTest2);
end;

procedure TTestBindings.TestAddByID;
begin
  var Procs := Default(TProcs);

  for var i := 0 to High(Procs) do
    FRegistry.RegisterBinding(i, @@Procs[i]);

  FRegistry.Add(0, @ProcAsm,     [isAssembler]);                         //
  FRegistry.Add(0, @ProcPascal,  [isPascal],     2,              0);     // Priority, Flags,
  FRegistry.Add(0, @ProcPascal2, [isPascal],     3,              0);     // Priority, Flags,
  FRegistry.Add(0, @ProcPascal3, [isPascal],     0);                     // Priority

  FRegistry.Add(1, @ProcSSE2,   [isSSE2],        0);                    // Priority
  FRegistry.Add(1, @ProcSSE,    [isSSE],         2,             FlagTest);// Priority, Flags,

  FRegistry.Add(2, @ProcSSE2,    [isSSE2],       0,             FlagTest);// Priority, Flags,
  FRegistry.Add(2, @ProcSSE,     [isSSE],        2,             FlagTest);// Priority, Flags,
  FRegistry.Add(2, @ProcPascal,  [isPascal],     3);                    // Priority

  var SaveCPU := GR32_System.CPU;
  try

    CPU.InstructionSupport := [isPascal, isAssembler, isSSE];

    FRegistry.RebindAll(nil, True);

    CheckNotNull(PPointer(@@Procs[0])^);
    CheckNotNull(PPointer(@@Procs[1])^);
    CheckNotNull(PPointer(@@Procs[2])^);
    for var i := 3 to High(Procs) do
      CheckNull(PPointer(@@Procs[i])^);

    // Expect ASM; Better priority
    CheckSame(@ProcAsm, PPointer(@@Procs[0])^);
    // Expect SSE; CPU support
    CheckSame(@ProcSSE, PPointer(@@Procs[1])^);
    CheckSame(@ProcSSE, PPointer(@@Procs[2])^);

    // Rebind to give Pascal priority
    FRegistry.RebindAll(FunctionPriorityPascal);
    // Expect Pascal
    CheckSame(@ProcPascal3, PPointer(@@Procs[0])^);
    // Expect SSE; No pascal variant
    CheckSame(@ProcSSE, PPointer(@@Procs[1])^);
    // Expect Pascal
    CheckSame(@ProcPascal, PPointer(@@Procs[2])^);

  finally
    GR32_System.CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestAddByRef;
begin
  // Almost the same as TestAddByID; We have just replaced the ID with a pointer to the delegate in Add

  var Procs := Default(TProcs);

  for var i := 0 to High(Procs) do
    FRegistry.RegisterBinding(@@Procs[i]);

  FRegistry.Add(@@Procs[0], @ProcAsm,    [isAssembler]);                 //
  FRegistry.Add(@@Procs[0], @ProcPascal, [isPascal],     2,      0);     // Priority, Flags,
  FRegistry.Add(@@Procs[0], @ProcPascal2,[isPascal],     3,      0);     // Priority, Flags,
  FRegistry.Add(@@Procs[0], @ProcPascal3,[isPascal],     0);             // Priority

  // TInstructionSupport
  FRegistry.Add(@@Procs[1], @ProcSSE2,   [isSSE2],       0);             // Priority
  FRegistry.Add(@@Procs[1], @ProcSSE,    [isSSE],        2,     FlagTest);// Priority, Flags,

  FRegistry.Add(@@Procs[2], @ProcSSE2,   [isSSE2],       0,     FlagTest);// Priority, Flags,
  FRegistry.Add(@@Procs[2], @ProcSSE,    [isSSE],        2,     FlagTest);// Priority, Flags,
  FRegistry.Add(@@Procs[2], @ProcPascal, [isPascal],     3);            // Priority

  var SaveCPU := CPU;
  try

    CPU.InstructionSupport := [isPascal, isAssembler, isSSE];

    FRegistry.RebindAll(nil, True);

    CheckNotNull(PPointer(@@Procs[0])^);
    CheckNotNull(PPointer(@@Procs[1])^);
    CheckNotNull(PPointer(@@Procs[2])^);
    for var i := 3 to High(Procs) do
      CheckNull(PPointer(@@Procs[i])^);

    // Expect ASM; Better priority
    CheckSame(@ProcAsm, PPointer(@@Procs[0])^);
    // Expect SSE; CPU support
    CheckSame(@ProcSSE, PPointer(@@Procs[1])^);
    CheckSame(@ProcSSE, PPointer(@@Procs[2])^);


    // Rebind to give Pascal priority
    FRegistry.RebindAll(FunctionPriorityPascal);

    // Expect Pascal
    CheckSame(@ProcPascal3, PPointer(@@Procs[0])^);
    // Expect SSE; No pascal variant
    CheckSame(@ProcSSE, PPointer(@@Procs[1])^);
    // Expect Pascal
    CheckSame(@ProcPascal, PPointer(@@Procs[2])^);

  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestRebindTiebreak;
begin
  var Proc: TProc := nil;
  FRegistry.RegisterBinding(@@Proc);

  FRegistry.Add(@@Proc, @ProcPascal, [isPascal]);
  FRegistry.Add(@@Proc, @ProcAsm,    [isAssembler]);
  FRegistry.Add(@@Proc, @ProcSSE2,   [isSSE2]);
  FRegistry.Add(@@Proc, @ProcSSE,    [isSSE]);

  var SaveCPU := CPU;
  try

    CPU.InstructionSupport := [isPascal, isAssembler, isSSE, isSSE2];

    FRegistry.Bindings[@@Proc].Rebind;

    // All have same priority; Always select best CPU feature (SSE2 in this case)
    CheckSame(@ProcSSE2, PPointer(@@Proc)^);

  finally
    CPU := SaveCPU;
  end;
end;

//------------------------------------------------------------------------------
// Profiler test helpers
//------------------------------------------------------------------------------
type
  TWorkProc = procedure(var Sink: UInt64);

var
  GBenchmarkCallCount: Integer = 0;

procedure WorkFast(var Sink: UInt64);
begin
  Inc(Sink);
end;

procedure WorkMedium(var Sink: UInt64);
var
  i: Integer;
begin
  for i := 1 to 2000 do
    Sink := Sink + UInt64(i);
end;

procedure WorkSlow(var Sink: UInt64);
var
  i: Integer;
begin
  for i := 1 to 25000 do
    Sink := Sink + UInt64(i);
end;

procedure WorkFastest(var Sink: UInt64);
begin
  Sink := Sink xor 1;
end;

procedure BenchmarkWork(const Profiler: IBindingProfiler);
var
  RawProc: Pointer;
  Proc: TWorkProc;
  Sink: UInt64;
  i, Iter, Iterations: Integer;
begin
  Inc(GBenchmarkCallCount);
  Sink := 0;
  while Profiler.Next(RawProc, Iterations) do
  begin
    Proc := TWorkProc(RawProc);
    for Iter := 1 to Iterations do
      for i := 1 to 20 do
        Proc(Sink);
  end;
end;

procedure BenchmarkWorkWithPause(const Profiler: IBindingProfiler);
var
  RawProc: Pointer;
  Proc: TWorkProc;
  Sink: UInt64;
  i, Iter, Iterations: Integer;
begin
  Inc(GBenchmarkCallCount);
  Sink := 0;
  while Profiler.Next(RawProc, Iterations) do
  begin
    Proc := TWorkProc(RawProc);
    // Heavy paused setup only when running WorkFast: must NOT count against WorkFast
    if (RawProc = @WorkFast) then
    begin
      Profiler.Pause;
      for i := 1 to 50000 do
        Sink := Sink + UInt64(i);
      Profiler.Resume;
    end;
    for Iter := 1 to Iterations do
      for i := 1 to 20 do
        Proc(Sink);
  end;
end;

procedure BenchmarkRaisingException(const Profiler: IBindingProfiler);
var
  RawProc: Pointer;
  Iterations: Integer;
begin
  Inc(GBenchmarkCallCount);
  if Profiler.Next(RawProc, Iterations) then
    raise Exception.Create('Simulated benchmark failure');
end;

procedure TTestBindings.TestSetEnabled;
begin
  var Proc: TProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'TestSetEnabled');
  var InfoPas := Binding.Add(@ProcPascal, [isPascal]);
  var InfoSSE2 := Binding.Add(@ProcSSE2, [isSSE2]);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];

    Binding.Rebind;
    CheckSame(@ProcSSE2, PPointer(@@Proc)^);

    // Disable SSE2 -> must fall back to Pascal
    InfoSSE2.Enabled := False;
    CheckFalse(InfoSSE2.Enabled);
    CheckTrue(Binding.NeedRebind);

    Binding.Rebind;
    CheckSame(@ProcPascal, PPointer(@@Proc)^);

    // Re-enable SSE2 -> must select SSE2 again
    InfoSSE2.Enabled := True;
    CheckTrue(InfoSSE2.Enabled);
    Binding.Rebind;
    CheckSame(@ProcSSE2, PPointer(@@Proc)^);

    CheckTrue(InfoPas.Enabled);
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestInstructionSetNames;
begin
  CheckEquals('Reference', TCPU.GetInstructionSetName(isReference));
  CheckEquals('PUREPASCAL', TCPU.GetInstructionSetName(isPascal));
  CheckEquals('Assembler', TCPU.GetInstructionSetName(isAssembler));
end;

procedure TTestBindings.TestProfilerSelectsFastest;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'SelectsFastest');
  // Give the SLOW variant better static priority and higher ISA
  var InfoSlow := Binding.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  InfoSlow.Name := 'WorkSlow_SSE2';
  // Give the FAST variant worse static priority and lower ISA
  var InfoFast := Binding.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  InfoFast.Name := 'WorkFast_Pas';

  Binding.RegisterBenchmark(BenchmarkWork);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;

    TFunctionRegistry.ReprofileAll(True);

    CheckEquals(1, GBenchmarkCallCount);
    CheckTrue(InfoFast.HasProfileScore);
    CheckTrue(InfoSlow.HasProfileScore);
    CheckTrue(InfoFast.ProfileScore < InfoSlow.ProfileScore, 'Expected WorkFast score < WorkSlow score');
    CheckSame(@WorkFast, PPointer(@@Proc)^, 'Profiler should select faster variant despite worse static priority');
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerNoiseTiebreak;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'NoiseTiebreak');
  var InfoPas := Binding.Add(@WorkFast, [isPascal], BindingPriorityDefault);
  InfoPas.Name := 'Pas';
  var InfoSSE2 := Binding.Add(@WorkFastest, [isSSE2], BindingPriorityDefault);
  InfoSSE2.Name := 'SSE2';

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];

    // Manually set scores within 3% noise threshold (Pas slightly lower by 1%)
    InfoPas.SetProfileScore(100.0);
    InfoSSE2.SetProfileScore(101.0);
    Binding.Rebind(nil, True);

    // Within 3% noise -> static tiebreak favors SSE2 over Pascal
    CheckSame(@WorkFastest, PPointer(@@Proc)^);

    // Outside 3% noise -> strictly pick Pas
    InfoSSE2.SetProfileScore(110.0);
    Binding.Rebind(nil, True);
    CheckSame(@WorkFast, PPointer(@@Proc)^);
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerDisableWinnerFallsBack;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'DisableWinner');
  var InfoSlow := Binding.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  InfoSlow.Name := 'Slow';
  var InfoMed := Binding.Add(@WorkMedium, [isAssembler], BindingPriorityDefault);
  InfoMed.Name := 'Medium';
  var InfoFast := Binding.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  InfoFast.Name := 'Fast';
  Binding.RegisterBenchmark(BenchmarkWork);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isAssembler, isSSE2];
    GBenchmarkCallCount := 0;

    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);
    CheckSame(@WorkFast, PPointer(@@Proc)^);

    // Disabling winner must fall back to Medium without re-running benchmark
    InfoFast.Enabled := False;
    Binding.Rebind;
    CheckEquals(1, GBenchmarkCallCount, 'Disabling a variant must not trigger re-profiling');
    CheckSame(@WorkMedium, PPointer(@@Proc)^);

    // Disabling Medium must fall back to Slow
    InfoMed.Enabled := False;
    Binding.Rebind;
    CheckEquals(1, GBenchmarkCallCount);
    CheckSame(@WorkSlow, PPointer(@@Proc)^);
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerCustomPriorityCallbackOverrides;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'CustomCallback');
  var InfoSlow := Binding.Add(@WorkSlow, [isPascal], BindingPriorityDefault);
  InfoSlow.Name := 'SlowPas';
  var InfoFast := Binding.Add(@WorkFast, [isSSE2], BindingPriorityDefault);
  InfoFast.Name := 'FastSSE2';
  Binding.RegisterBenchmark(BenchmarkWork);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    TFunctionRegistry.ReprofileAll(True);
    CheckSame(@WorkFast, PPointer(@@Proc)^);

    // Custom PriorityCallback forcing Pascal must override profiled scores
    Binding.Rebind(FunctionPriorityPascal, True);
    CheckSame(@WorkSlow, PPointer(@@Proc)^);
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerPersistenceAndCacheHit;
begin
  var Proc1: TWorkProc := nil;
  var Binding1 := FRegistry.RegisterBinding(@@Proc1, 'PersistTest');
  var Info1Slow := Binding1.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  Info1Slow.Name := 'Slow';
  var Info1Fast := Binding1.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  Info1Fast.Name := 'Fast';
  Binding1.RegisterBenchmark(BenchmarkWork);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;

    // First run: benchmarks and writes cache file
    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);
    CheckSame(@WorkFast, PPointer(@@Proc1)^);
    CheckTrue(FileExists(TBindingProfiler.CurrentCacheFileName), 'Cache INI file should exist');

    // Verify compact hashed signature format (v<version>:<16-hex>), timing metadata, and best-first ordering
    var Ini := TMemIniFile.Create(TBindingProfiler.CurrentCacheFileName);
    var Keys := TStringList.Create;
    try
      var Section := FRegistry.Name + '.PersistTest';
      var Sig := Ini.ReadString(Section, 'Signature', '');
      CheckEquals('v0:', Copy(Sig, 1, 3), 'Signature should start with version prefix');
      CheckEquals(3 + 16, Length(Sig), 'Signature should be v<version>:<16-hex-hash>');
      CheckTrue(Ini.ValueExists('Meta', 'TotalProfileTimeMs'), 'Full ProfileAll should record Meta.TotalProfileTimeMs');
      CheckEquals(Graphics32Version, Ini.ReadString('Meta', 'LibraryVersion', ''), 'Meta.LibraryVersion should match Graphics32Version');
      CheckTrue(Pos('-', Ini.ReadString('Meta', 'Build', '')) > 0, 'Meta.Build should include compiler version');

      Ini.ReadSection(Section, Keys);
      CheckEquals(6, Keys.Count);
      CheckEquals('Signature', Keys[0]);
      CheckEquals('ProfiledDate', Keys[1], 'Per-binding ProfiledDate should be recorded');
      CheckEquals(10, Length(Ini.ReadString(Section, 'ProfiledDate', '')), 'ProfiledDate should be YYYY-MM-DD');
      CheckEquals('ProfileTimeMs', Keys[2], 'Per-binding ProfileTimeMs should be recorded');
      CheckEquals('Iterations', Keys[3], 'Per-binding Iterations should be recorded');
      CheckTrue(Ini.ReadInteger(Section, 'Iterations', 0) >= 3, 'Iterations should be >= MIN_TIMED_ROUNDS');
      CheckEquals('Fast', Keys[4], 'Fastest variant should be listed first');
      CheckEquals('Slow', Keys[5], 'Slower variant should be listed after faster variant');
    finally
      Keys.Free;
      Ini.Free;
    end;

    // Simulate a fresh run by clearing the registry and re-registering the same binding
    FRegistry.Clear;
    var Proc2: TWorkProc := nil;
    var Binding2 := FRegistry.RegisterBinding(@@Proc2, 'PersistTest');
    var Info2Slow := Binding2.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
    Info2Slow.Name := 'Slow';
    var Info2Fast := Binding2.Add(@WorkFast, [isPascal], BindingPriorityWorse);
    Info2Fast.Name := 'Fast';
    Binding2.RegisterBenchmark(BenchmarkWork);

    // Rebind must load from disk cache WITHOUT invoking BenchmarkWork again
    Binding2.Rebind;
    CheckEquals(1, GBenchmarkCallCount, 'Second run should hit persisted cache without re-benchmarking');
    CheckTrue(Info2Fast.HasProfileScore);
    CheckTrue(Info2Slow.HasProfileScore);
    CheckSame(@WorkFast, PPointer(@@Proc2)^);
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerInvalidatesOnNewVariantSameISA;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'InvalidateSameISA');
  var InfoSlow := Binding.Add(@WorkSlow, [isPascal], BindingPriorityBetter);
  InfoSlow.Name := 'Slow_Pas';
  var InfoMed := Binding.Add(@WorkMedium, [isPascal], BindingPriorityDefault);
  InfoMed.Name := 'Med_Pas';
  Binding.RegisterBenchmark(BenchmarkWork);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal];
    GBenchmarkCallCount := 0;

    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);
    CheckSame(@WorkMedium, PPointer(@@Proc)^);

    // Add a third variant with the EXACT SAME InstructionSupport ([isPascal])
    var InfoFast := Binding.Add(@WorkFast, [isPascal], BindingPriorityWorse);
    InfoFast.Name := 'Fast_Pas';

    // Rebind must detect the new variant name, invalidate cache, and re-profile
    Binding.Rebind;
    CheckEquals(2, GBenchmarkCallCount, 'Adding a variant with same ISA must invalidate cache and re-profile');
    CheckTrue(InfoFast.HasProfileScore);
    CheckSame(@WorkFast, PPointer(@@Proc)^);

    // Single-binding re-profile must delete Meta.TotalProfileTimeMs
    var Ini := TMemIniFile.Create(TBindingProfiler.CurrentCacheFileName);
    try
      CheckFalse(Ini.ValueExists('Meta', 'TotalProfileTimeMs'), 'Single-binding re-profile must delete Meta.TotalProfileTimeMs');
    finally
      Ini.Free;
    end;
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerInvalidatesOnBenchmarkVersion;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'InvalidateVersion');
  var InfoSlow := Binding.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  InfoSlow.Name := 'Slow';
  var InfoFast := Binding.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  InfoFast.Name := 'Fast';
  Binding.RegisterBenchmark(BenchmarkWork, 1);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;

    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);

    // Bumping BenchmarkVersion must invalidate cache and re-profile on Rebind
    Binding.BenchmarkVersion := 2;
    Binding.Rebind;
    CheckEquals(2, GBenchmarkCallCount, 'Bumping BenchmarkVersion must trigger re-profiling');
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerInvalidatesOnLibraryVersion;
begin
  var Proc1: TWorkProc := nil;
  var Binding1 := FRegistry.RegisterBinding(@@Proc1, 'InvalidateLibVer');
  var Info1Slow := Binding1.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  Info1Slow.Name := 'Slow';
  var Info1Fast := Binding1.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  Info1Fast.Name := 'Fast';
  Binding1.RegisterBenchmark(BenchmarkWork);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;

    TBindingProfiler.LibraryVersion := '4.0';
    var Fingerprint40 := TBindingProfiler.EnvironmentFingerprint;
    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);

    // Changing LibraryVersion must produce a different environment fingerprint
    // and miss the previous version's cache on a fresh binding.
    TBindingProfiler.LibraryVersion := '4.1';
    var Fingerprint41 := TBindingProfiler.EnvironmentFingerprint;
    CheckNotEquals(Fingerprint40, Fingerprint41, 'Different LibraryVersion must produce a different fingerprint');

    FRegistry.Clear;
    var Proc2: TWorkProc := nil;
    var Binding2 := FRegistry.RegisterBinding(@@Proc2, 'InvalidateLibVer');
    var Info2Slow := Binding2.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
    Info2Slow.Name := 'Slow';
    var Info2Fast := Binding2.Add(@WorkFast, [isPascal], BindingPriorityWorse);
    Info2Fast.Name := 'Fast';
    Binding2.RegisterBenchmark(BenchmarkWork);

    Binding2.Rebind;
    CheckEquals(2, GBenchmarkCallCount, 'Changing LibraryVersion must miss old cache and re-profile');
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerInvalidatesOnCacheMaxAge;
begin
  var Proc1: TWorkProc := nil;
  var Binding1 := FRegistry.RegisterBinding(@@Proc1, 'ExpireTest');
  var Info1Slow := Binding1.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  Info1Slow.Name := 'Slow';
  var Info1Fast := Binding1.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  Info1Fast.Name := 'Fast';
  Binding1.RegisterBenchmark(BenchmarkWork);

  var SaveCPU := CPU;
  var Dir2 := TPath.Combine(FTempCacheDir, 'reload_expired');
  var Dir3 := TPath.Combine(FTempCacheDir, 'reload_noexpire');
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;

    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);

    var OrigFile := TBindingProfiler.CurrentCacheFileName;
    var FileNameOnly := ExtractFileName(OrigFile);
    var Section := FRegistry.Name + '.ExpireTest';

    // Copy cache to two fresh directories and backdate ProfiledDate to 2020-01-01
    TDirectory.CreateDirectory(Dir2);
    TDirectory.CreateDirectory(Dir3);
    var ExpiredFile := TPath.Combine(Dir2, FileNameOnly);
    var NoExpireFile := TPath.Combine(Dir3, FileNameOnly);
    TFile.Copy(OrigFile, ExpiredFile, True);
    TFile.Copy(OrigFile, NoExpireFile, True);

    var Ini := TMemIniFile.Create(ExpiredFile);
    try
      Ini.WriteString(Section, 'ProfiledDate', '2020-01-01');
      Ini.UpdateFile;
    finally
      Ini.Free;
    end;

    Ini := TMemIniFile.Create(NoExpireFile);
    try
      Ini.WriteString(Section, 'ProfiledDate', '2020-01-01');
      Ini.UpdateFile;
    finally
      Ini.Free;
    end;

    // 1. With CacheMaxAgeDays = 0 (expiration disabled), backdated entry must still hit cache
    TBindingProfiler.CacheMaxAgeDays := 0;
    TBindingProfiler.CachePath := Dir3;
    FRegistry.Clear;
    var Proc2: TWorkProc := nil;
    var Binding2 := FRegistry.RegisterBinding(@@Proc2, 'ExpireTest');
    var Info2Slow := Binding2.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
    Info2Slow.Name := 'Slow';
    var Info2Fast := Binding2.Add(@WorkFast, [isPascal], BindingPriorityWorse);
    Info2Fast.Name := 'Fast';
    Binding2.RegisterBenchmark(BenchmarkWork);

    Binding2.Rebind;
    CheckEquals(1, GBenchmarkCallCount, 'CacheMaxAgeDays=0 must not expire old entries');

    // 2. With CacheMaxAgeDays = 90, backdated entry must expire and re-profile
    TBindingProfiler.CacheMaxAgeDays := 90;
    TBindingProfiler.CachePath := Dir2;
    FRegistry.Clear;
    var Proc3: TWorkProc := nil;
    var Binding3 := FRegistry.RegisterBinding(@@Proc3, 'ExpireTest');
    var Info3Slow := Binding3.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
    Info3Slow.Name := 'Slow';
    var Info3Fast := Binding3.Add(@WorkFast, [isPascal], BindingPriorityWorse);
    Info3Fast.Name := 'Fast';
    Binding3.RegisterBenchmark(BenchmarkWork);

    Binding3.Rebind;
    CheckEquals(2, GBenchmarkCallCount, 'Expired ProfiledDate must trigger re-profiling');
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerSkipsUnnamedVariants;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'UnnamedTest');
  var InfoSlow := Binding.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  InfoSlow.Name := 'Named_Slow';
  // Second variant deliberately left unnamed
  var InfoFast := Binding.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  Binding.RegisterBenchmark(BenchmarkWork);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;

    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(0, GBenchmarkCallCount, 'Bindings with unnamed eligible variants must skip profiling');
    CheckFalse(InfoSlow.HasProfileScore);
    CheckFalse(InfoFast.HasProfileScore);
    // Falls back to static priority (WorkSlow has better static priority)
    Binding.Rebind(nil, True);
    CheckSame(@WorkSlow, PPointer(@@Proc)^);
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerPauseResume;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'PauseResumeTest');
  var InfoSlow := Binding.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  InfoSlow.Name := 'Slow';
  var InfoFast := Binding.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  InfoFast.Name := 'Fast';
  Binding.RegisterBenchmark(BenchmarkWorkWithPause);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;

    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);
    CheckTrue(InfoFast.ProfileScore < InfoSlow.ProfileScore, 'Paused work must be excluded from timing');
    CheckSame(@WorkFast, PPointer(@@Proc)^);
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerExceptionSafety;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'ExceptionTest');
  var InfoSlow := Binding.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  InfoSlow.Name := 'Slow';
  var InfoFast := Binding.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  InfoFast.Name := 'Fast';
  Binding.RegisterBenchmark(BenchmarkRaisingException);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;

    // Must not raise; must fall back to static priority
    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);
    CheckFalse(InfoSlow.HasProfileScore);
    CheckFalse(InfoFast.HasProfileScore);

    Binding.Rebind(nil, True);
    CheckSame(@WorkSlow, PPointer(@@Proc)^);
  finally
    CPU := SaveCPU;
  end;
end;

procedure BenchmarkZeroCost(const Profiler: IBindingProfiler);
var
  RawProc: Pointer;
  Iterations: Integer;
begin
  Inc(GBenchmarkCallCount);
  while Profiler.Next(RawProc, Iterations) do
  begin
    // Pause immediately so elapsed time is 0 ticks
    Profiler.Pause;
  end;
end;

procedure TTestBindings.TestProfilerZeroCostRejected;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'ZeroCostTest');
  var InfoSlow := Binding.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  InfoSlow.Name := 'Slow';
  var InfoFast := Binding.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  InfoFast.Name := 'Fast';
  Binding.RegisterBenchmark(BenchmarkZeroCost);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;

    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);
    CheckFalse(InfoSlow.HasProfileScore, 'Zero-cost benchmark must be rejected');
    CheckFalse(InfoFast.HasProfileScore, 'Zero-cost benchmark must be rejected');

    // Must fall back to static priority
    Binding.Rebind(nil, True);
    CheckSame(@WorkSlow, PPointer(@@Proc)^);
  finally
    CPU := SaveCPU;
  end;
end;

var
  GSlowCalls: Integer = 0;
  GMediumACalls: Integer = 0;
  GMediumBCalls: Integer = 0;

procedure WorkMediumB(var Sink: UInt64);
var
  i: Integer;
begin
  for i := 1 to 2000 do
    Sink := Sink + UInt64(i xor 1);
end;

procedure BenchmarkCountCalls(const Profiler: IBindingProfiler);
var
  RawProc: Pointer;
  Proc: TWorkProc;
  Sink: UInt64;
  i, Iter, Iterations: Integer;
begin
  Inc(GBenchmarkCallCount);
  Sink := 0;
  while Profiler.Next(RawProc, Iterations) do
  begin
    if (RawProc = @WorkSlow) then
      Inc(GSlowCalls)
    else if (RawProc = @WorkMedium) then
      Inc(GMediumACalls)
    else if (RawProc = @WorkMediumB) then
      Inc(GMediumBCalls);

    Proc := TWorkProc(RawProc);
    for Iter := 1 to Iterations do
      for i := 1 to 20 do
        Proc(Sink);
  end;
end;

procedure TTestBindings.TestProfilerEarlyElimination;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'EarlyElimination');
  var InfoSlow := Binding.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  InfoSlow.Name := 'Slow';
  var InfoMedA := Binding.Add(@WorkMedium, [isPascal], BindingPriorityDefault);
  InfoMedA.Name := 'MedA';
  var InfoMedB := Binding.Add(@WorkMediumB, [isPascal], BindingPriorityWorse);
  InfoMedB.Name := 'MedB';
  Binding.RegisterBenchmark(BenchmarkCountCalls);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;
    GSlowCalls := 0;
    GMediumACalls := 0;
    GMediumBCalls := 0;

    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);

    // Slow variant (>10x slower) must be eliminated early (1 warmup + 1..2 timed = <= 3 calls)
    // while the two close contenders continue racing for many more rounds.
    CheckTrue(GSlowCalls <= 3, Format('Slow variant should be eliminated early (was called %d times)', [GSlowCalls]));
    CheckTrue(GMediumACalls > GSlowCalls, Format('Close contenders should run more rounds than eliminated variant (MedA=%d, Slow=%d)', [GMediumACalls, GSlowCalls]));
    CheckTrue(GMediumBCalls > GSlowCalls, Format('Close contenders should run more rounds than eliminated variant (MedB=%d, Slow=%d)', [GMediumBCalls, GSlowCalls]));

    // All variants (including the eliminated one) must still receive valid scores
    CheckTrue(InfoSlow.HasProfileScore);
    CheckTrue(InfoMedA.HasProfileScore);
    CheckTrue(InfoMedB.HasProfileScore);
    CheckTrue(InfoSlow.ProfileScore > InfoMedA.ProfileScore);
    CheckTrue((PPointer(@@Proc)^ = @WorkMedium) or (PPointer(@@Proc)^ = @WorkMediumB));
  finally
    CPU := SaveCPU;
  end;
end;

var
  GOrderLog: TArray<Pointer>;

procedure WorkMediumC(var Sink: UInt64);
var
  i: Integer;
begin
  for i := 1 to 2000 do
    Sink := Sink + UInt64(i xor 2);
end;

procedure BenchmarkRecordOrder(const Profiler: IBindingProfiler);
var
  RawProc: Pointer;
  Proc: TWorkProc;
  Sink: UInt64;
  i, Iter, Iterations, Len: Integer;
begin
  Inc(GBenchmarkCallCount);
  Sink := 0;
  while Profiler.Next(RawProc, Iterations) do
  begin
    Len := Length(GOrderLog);
    // Collapse consecutive duplicate entries from warmup calibration retries
    if (Len = 0) or (GOrderLog[Len - 1] <> RawProc) then
    begin
      SetLength(GOrderLog, Len + 1);
      GOrderLog[Len] := RawProc;
    end;

    Proc := TWorkProc(RawProc);
    for Iter := 1 to Iterations do
      for i := 1 to 20 do
        Proc(Sink);
  end;
end;

procedure TTestBindings.TestProfilerRotatesCandidateOrder;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'RotateOrder');
  var InfoA := Binding.Add(@WorkMedium, [isPascal], BindingPriorityDefault);
  InfoA.Name := 'A';
  var InfoB := Binding.Add(@WorkMediumB, [isPascal], BindingPriorityDefault);
  InfoB.Name := 'B';
  var InfoC := Binding.Add(@WorkMediumC, [isPascal], BindingPriorityDefault);
  InfoC.Name := 'C';
  Binding.RegisterBenchmark(BenchmarkRecordOrder);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal];
    GBenchmarkCallCount := 0;
    GOrderLog := nil;

    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);

    // Expect at least warmup (3) + 3 timed rounds (9) = 12 invocations
    CheckTrue(Length(GOrderLog) >= 12, Format('Expected >= 12 invocations, got %d', [Length(GOrderLog)]));

    // Warmup visits all 3 distinct candidates in base order [C0, C1, C2]
    var C0 := GOrderLog[0];
    var C1 := GOrderLog[1];
    var C2 := GOrderLog[2];
    CheckTrue((C0 <> C1) and (C1 <> C2) and (C0 <> C2), 'Warmup must visit all 3 distinct candidates');

    // Timed round 0: C0, C1, C2
    CheckSame(C0, GOrderLog[3]);
    CheckSame(C1, GOrderLog[4]);
    CheckSame(C2, GOrderLog[5]);

    // Timed round 1: C1, C2, C0 (rotated by 1)
    CheckSame(C1, GOrderLog[6]);
    CheckSame(C2, GOrderLog[7]);
    CheckSame(C0, GOrderLog[8]);

    // Timed round 2: C2, C0, C1 (rotated by 2)
    CheckSame(C2, GOrderLog[9]);
    CheckSame(C0, GOrderLog[10]);
    CheckSame(C1, GOrderLog[11]);
  finally
    CPU := SaveCPU;
  end;
end;

procedure WorkMedium175x(var Sink: UInt64);
var
  i: Integer;
begin
  // ~1.75x slower than WorkMedium: below the 2.5x elimination cutoff, but
  // clearly separated beyond the 3% noise threshold so convergence stops early.
  for i := 1 to 3500 do
    Sink := Sink + UInt64(i);
end;

procedure TTestBindings.TestProfilerEarlyStopOnClearSeparation;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'EarlyConverge');
  var InfoSlower := Binding.Add(@WorkMedium175x, [isSSE2], BindingPriorityBetter);
  InfoSlower.Name := 'Slower175x';
  var InfoFaster := Binding.Add(@WorkMedium, [isPascal], BindingPriorityWorse);
  InfoFaster.Name := 'Faster100x';
  Binding.RegisterBenchmark(BenchmarkWork);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    TBindingProfiler.TimeBudgetMs := 50;
    GBenchmarkCallCount := 0;

    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);
    CheckSame(@WorkMedium, PPointer(@@Proc)^);

    var Ini := TMemIniFile.Create(TBindingProfiler.CurrentCacheFileName);
    try
      var Section := FRegistry.Name + '.EarlyConverge';
      var Iterations := Ini.ReadInteger(Section, 'Iterations', 0);
      CheckTrue(Iterations >= 5, Format('Expected >= 5 rounds before convergence, got %d', [Iterations]));
      CheckTrue(Iterations < 25, Format('Expected early convergence before MAX_TIMED_ROUNDS (25), got %d', [Iterations]));
    finally
      Ini.Free;
    end;
  finally
    CPU := SaveCPU;
  end;
end;

var
  GMaxIterFast: Integer = 0;
  GMaxIterSlow: Integer = 0;

procedure BenchmarkTrackIterations(const Profiler: IBindingProfiler);
var
  RawProc: Pointer;
  Proc: TWorkProc;
  Sink: UInt64;
  Iter, Iterations: Integer;
begin
  Inc(GBenchmarkCallCount);
  Sink := 0;
  while Profiler.Next(RawProc, Iterations) do
  begin
    if (RawProc = @WorkFast) and (Iterations > GMaxIterFast) then
      GMaxIterFast := Iterations
    else if (RawProc = @WorkSlow) and (Iterations > GMaxIterSlow) then
      GMaxIterSlow := Iterations;

    Proc := TWorkProc(RawProc);
    for Iter := 1 to Iterations do
      Proc(Sink);
  end;
end;

procedure TTestBindings.TestProfilerAdaptiveIterations;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'AdaptiveIter');
  var InfoSlow := Binding.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  InfoSlow.Name := 'Slow';
  var InfoFast := Binding.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  InfoFast.Name := 'Fast';
  Binding.RegisterBenchmark(BenchmarkTrackIterations);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;
    GMaxIterFast := 0;
    GMaxIterSlow := 0;

    TFunctionRegistry.ReprofileAll(True);
    CheckEquals(1, GBenchmarkCallCount);

    // Tiny WorkFast must scale up Iterations > 1 during calibration, while
    // WorkSlow (already long enough) should stay at fewer iterations (or 1).
    CheckTrue(GMaxIterFast > 1, Format('Fast variant should calibrate to Iterations > 1 (got %d)', [GMaxIterFast]));
    CheckTrue(GMaxIterFast > GMaxIterSlow, Format('Fast variant should use more iterations than slow variant (Fast=%d, Slow=%d)', [GMaxIterFast, GMaxIterSlow]));
    CheckTrue(InfoFast.HasProfileScore);
    CheckTrue(InfoSlow.HasProfileScore);
    CheckTrue(InfoFast.ProfileScore < InfoSlow.ProfileScore, 'Normalized per-iteration score must favor Fast');
    CheckSame(@WorkFast, PPointer(@@Proc)^);
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerExplicitMode;
begin
  var Proc1: TWorkProc := nil;
  var Binding1 := FRegistry.RegisterBinding(@@Proc1, 'ExplicitTest');
  var Info1Slow := Binding1.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  Info1Slow.Name := 'Slow';
  var Info1Fast := Binding1.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  Info1Fast.Name := 'Fast';
  Binding1.RegisterBenchmark(BenchmarkWork, 0, bmExplicit);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;

    // Automatic profiling passes (EnsureProfiled, ReprofileAll default, Rebind) must NOT run bmExplicit
    TFunctionRegistry.ReprofileAll(True, False);
    CheckEquals(0, GBenchmarkCallCount, 'ReprofileAll(AIncludeExplicit=False) must skip bmExplicit');
    Binding1.Rebind(nil, True);
    CheckEquals(0, GBenchmarkCallCount, 'Rebind must not auto-profile bmExplicit');
    CheckSame(@WorkSlow, PPointer(@@Proc1)^, 'Unprofiled bmExplicit must use static priority');

    // Explicit registry profile MUST run bmExplicit and rebind to the faster variant
    FRegistry.ProfileAll;
    CheckEquals(1, GBenchmarkCallCount, 'Explicit ProfileAll on registry must run bmExplicit');
    CheckTrue(Info1Fast.HasProfileScore);
    CheckSame(@WorkFast, PPointer(@@Proc1)^);

    // Simulate a fresh run: Rebind must load the cached bmExplicit result without re-running benchmark
    FRegistry.Clear;
    var Proc2: TWorkProc := nil;
    var Binding2 := FRegistry.RegisterBinding(@@Proc2, 'ExplicitTest');
    var Info2Slow := Binding2.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
    Info2Slow.Name := 'Slow';
    var Info2Fast := Binding2.Add(@WorkFast, [isPascal], BindingPriorityWorse);
    Info2Fast.Name := 'Fast';
    Binding2.RegisterBenchmark(BenchmarkWork, 0, bmExplicit);

    Binding2.Rebind;
    CheckEquals(1, GBenchmarkCallCount, 'Cached bmExplicit must load from disk without re-benchmarking');
    CheckTrue(Info2Fast.HasProfileScore);
    CheckSame(@WorkFast, PPointer(@@Proc2)^);

    // ReprofileAll with AIncludeExplicit=True must re-profile bmExplicit
    TBindingProfiler.ReprofileAll(True, True);
    CheckEquals(2, GBenchmarkCallCount, 'ReprofileAll(AIncludeExplicit=True) must profile bmExplicit');
    CheckSame(@WorkFast, PPointer(@@Proc2)^);
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestProfilerDeferredTriggerOnBitmapCreate;
begin
  var Proc: TWorkProc := nil;
  var Binding := FRegistry.RegisterBinding(@@Proc, 'DeferredTrigger');
  var InfoSlow := Binding.Add(@WorkSlow, [isSSE2], BindingPriorityBetter);
  InfoSlow.Name := 'Slow';
  var InfoFast := Binding.Add(@WorkFast, [isPascal], BindingPriorityWorse);
  InfoFast.Name := 'Fast';
  Binding.RegisterBenchmark(BenchmarkWork);

  var SaveCPU := CPU;
  try
    CPU.InstructionSupport := [isPascal, isSSE2];
    GBenchmarkCallCount := 0;

    // Simulate unit initialization state (before deferred profiling has run)
    TFunctionRegistry.ResetDeferredProfiling;

    // Rebind during initialization must NOT run live benchmark; uses static priority
    Binding.Rebind;
    CheckEquals(0, GBenchmarkCallCount, 'Rebind before deferred trigger must not run live benchmark');
    CheckSame(@WorkSlow, PPointer(@@Proc)^);

    // Instantiating TBitmap32 triggers EnsureProfiled and rebinds to the faster variant
    var Bmp := TBitmap32.Create;
    try
      CheckTrue(TFunctionRegistry.HasDeferredProfiled);
      CheckEquals(1, GBenchmarkCallCount, 'First TBitmap32.Create must trigger deferred profiling');
      CheckSame(@WorkFast, PPointer(@@Proc)^);
    finally
      Bmp.Free;
    end;
  finally
    CPU := SaveCPU;
  end;
end;

procedure TTestBindings.TestBlendRegistryProfiling;
var
  Binding: IBindingInfo;
  Info: IFunctionInfo;
  SupportedCount, ProfiledBindings: Integer;
begin
  // Every binding in BlendRegistry should have a registered benchmark and name
  for Binding in BlendRegistry do
  begin
    CheckTrue(Binding.HasName, 'BlendRegistry binding missing name');
    CheckTrue(Assigned(Binding.Benchmark), 'BlendRegistry binding missing benchmark: ' + Binding.Name);
  end;

  // Profile all BlendRegistry bindings into the temporary test cache
  TBindingProfiler.ClearCache;
  TFunctionRegistry.EnsureProfiled;
  BlendRegistry.RebindAll;

  ProfiledBindings := 0;
  for Binding in BlendRegistry do
  begin
    SupportedCount := 0;
    for Info in Binding do
    begin
      if (Info.InstructionSupport - [isReference] <= CPU.InstructionSupport) then
        Inc(SupportedCount);
    end;

    if (SupportedCount >= 2) then
    begin
      Inc(ProfiledBindings);
      for Info in Binding do
      begin
        if (Info.InstructionSupport - [isReference] <= CPU.InstructionSupport) then
        begin
          CheckTrue(Info.HasProfileScore, Format('Missing profile score for %s.%s', [Binding.Name, Info.Name]));
          CheckTrue(Info.ProfileScore > 0, Format('Non-positive profile score for %s.%s', [Binding.Name, Info.Name]));
        end;
      end;
    end;
  end;

  CheckTrue(ProfiledBindings >= 20, Format('Expected >= 20 profiled BlendRegistry bindings, got %d', [ProfiledBindings]));
end;

procedure TTestBindings.TestMathRegistryProfiling;
var
  Binding: IBindingInfo;
  Info: IFunctionInfo;
  SupportedCount, ProfiledBindings: Integer;
begin
  for Binding in MathRegistry do
  begin
    CheckTrue(Binding.HasName, 'MathRegistry binding missing name');
    CheckTrue(Assigned(Binding.Benchmark), 'MathRegistry binding missing benchmark: ' + Binding.Name);
  end;

  TBindingProfiler.ClearCache;
  TFunctionRegistry.EnsureProfiled;
  MathRegistry.RebindAll;

  ProfiledBindings := 0;
  for Binding in MathRegistry do
  begin
    SupportedCount := 0;
    for Info in Binding do
      if (Info.InstructionSupport - [isReference] <= CPU.InstructionSupport) then
        Inc(SupportedCount);

    if (SupportedCount >= 2) then
    begin
      Inc(ProfiledBindings);
      for Info in Binding do
        if (Info.InstructionSupport - [isReference] <= CPU.InstructionSupport) then
        begin
          CheckTrue(Info.HasProfileScore, Format('Missing profile score for %s.%s', [Binding.Name, Info.Name]));
          CheckTrue(Info.ProfileScore > 0, Format('Non-positive profile score for %s.%s', [Binding.Name, Info.Name]));
        end;
    end;
  end;

  CheckTrue(ProfiledBindings >= 7, Format('Expected >= 7 profiled MathRegistry bindings, got %d', [ProfiledBindings]));
end;

procedure TTestBindings.TestLowLevelRegistryProfiling;
var
  Binding: IBindingInfo;
  Info: IFunctionInfo;
  SupportedCount, ProfiledBindings: Integer;
begin
  for Binding in LowLevelRegistry do
  begin
    CheckTrue(Binding.HasName, 'LowLevelRegistry binding missing name');
    CheckTrue(Assigned(Binding.Benchmark), 'LowLevelRegistry binding missing benchmark: ' + Binding.Name);
  end;

  TBindingProfiler.ClearCache;
  TFunctionRegistry.EnsureProfiled;
  LowLevelRegistry.RebindAll;

  ProfiledBindings := 0;
  for Binding in LowLevelRegistry do
  begin
    SupportedCount := 0;
    for Info in Binding do
      if (Info.InstructionSupport - [isReference] <= CPU.InstructionSupport) then
        Inc(SupportedCount);

    if (SupportedCount >= 2) then
    begin
      Inc(ProfiledBindings);
      for Info in Binding do
        if (Info.InstructionSupport - [isReference] <= CPU.InstructionSupport) then
        begin
          CheckTrue(Info.HasProfileScore, Format('Missing profile score for %s.%s', [Binding.Name, Info.Name]));
          CheckTrue(Info.ProfileScore > 0, Format('Non-positive profile score for %s.%s', [Binding.Name, Info.Name]));
        end;
    end;
  end;

  CheckTrue(ProfiledBindings >= 7, Format('Expected >= 7 profiled LowLevelRegistry bindings, got %d', [ProfiledBindings]));
end;

procedure TTestBindings.TestTransposeRegistryProfiling;
var
  Binding: IBindingInfo;
  Info: IFunctionInfo;
  SupportedCount, ProfiledBindings: Integer;
begin
  for Binding in TransposeRegistry do
  begin
    CheckTrue(Binding.HasName, 'TransposeRegistry binding missing name');
    CheckTrue(Assigned(Binding.Benchmark), 'TransposeRegistry binding missing benchmark: ' + Binding.Name);
  end;

  TBindingProfiler.ClearCache;
  TFunctionRegistry.EnsureProfiled;
  TransposeRegistry.RebindAll;

  ProfiledBindings := 0;
  for Binding in TransposeRegistry do
  begin
    SupportedCount := 0;
    for Info in Binding do
      if (Info.InstructionSupport - [isReference] <= CPU.InstructionSupport) then
        Inc(SupportedCount);

    if (SupportedCount >= 2) then
    begin
      Inc(ProfiledBindings);
      for Info in Binding do
        if (Info.InstructionSupport - [isReference] <= CPU.InstructionSupport) then
        begin
          CheckTrue(Info.HasProfileScore, Format('Missing profile score for %s.%s', [Binding.Name, Info.Name]));
          CheckTrue(Info.ProfileScore > 0, Format('Non-positive profile score for %s.%s', [Binding.Name, Info.Name]));
        end;
    end;
  end;

  CheckTrue(ProfiledBindings >= 3, Format('Expected >= 3 profiled TransposeRegistry bindings, got %d', [ProfiledBindings]));
end;

initialization
  RegisterTest(TTestBindings.Suite);
end.


