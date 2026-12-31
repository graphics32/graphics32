unit GR32.Blend.FidelityReport;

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
 * The Original Code is Blend Fidelity Reporter for Graphics32
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$I ..\..\Source\GR32.inc}

uses
{$IFDEF FPC}
  SysUtils,
  Classes,
  Generics.Collections,
{$ELSE}
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
{$ENDIF}
  GR32_Bindings;

type
  TBlendFidelityRecord = record
    BindingName: string;
    ImplName: string;
    InstructionSupport: TInstructionSupport;
    TestCount: Int64;
    ErrorPixelCount: Int64;
    DiffChannelCount: Int64;
    AbsDiffSum: Int64;
    SignedDiffSum: Int64;
    MaxError: Integer;
    MaxErrorLimit: Integer;
    ContractViolations: Int64;
    Passed: Boolean;
    FailureSummary: string;

    function ErrorPct: Double;
    function AvgAbsErr: Double;
    function MeanBias: Double;
    function ISALabel: string;
  end;

  TBlendFidelityCollector = class
  private
    class var FRecords: TList<TBlendFidelityRecord>;
    class var FBindingOrder: TList<string>;

    class constructor Create;
    class destructor Destroy;

    class function GetArchTag: string; static;
    class function GetBuildTag: string; static;
    class function GetDefaultReportDir: string; static;
    class function ParseReportDirArg: string; static;
    class function FindMatchingProfileIni(const ASearchDir: string; out AIniPath: string; out AIniMeta: string): Boolean; static;
    class function LoadProfileTimings(const AIniPath: string): TDictionary<string, Double>; static;
  public
    class procedure Clear; static;
    class procedure RecordResult(const ARecord: TBlendFidelityRecord); static;
    class function Count: Integer; static;

    // Writes BlendFidelity_<Arch>.md and BlendFidelity_<Arch>.csv to AOutputDir
    // (or --report-dir CLI arg, or %LOCALAPPDATA%\Graphics32\ by default).
    // Returns the full path of the generated Markdown report.
    class function WriteReports(const AOutputDir: string = ''; APrintConsole: Boolean = False): string; static;
  end;

implementation

uses
{$IFDEF FPC}
  IniFiles,
  Math,
  StrUtils,
{$ELSE}
  System.IniFiles,
  System.IOUtils,
  System.Math,
  System.StrUtils,
  System.Generics.Defaults,
{$ENDIF}
  GR32_System,
  GR32.Bindings.Profiler;

const
  NOISE_RATIO = 0.03; // 3% tie threshold matching TBindingProfiler
  MICRO_SIGN = #$00B5;
  EM_DASH = #$2014;

function ISARank(const ASupport: TInstructionSupport): Integer;
begin
  if isAVX512F in ASupport then Result := 11
  else if isAVX2 in ASupport then Result := 10
  else if isAVX in ASupport then Result := 9
  else if isSSE42 in ASupport then Result := 8
  else if isSSE41 in ASupport then Result := 7
  else if isSSSE3 in ASupport then Result := 6
  else if isSSE3 in ASupport then Result := 5
  else if isSSE2 in ASupport then Result := 4
  else if isSSE in ASupport then Result := 3
  else if isMMX in ASupport then Result := 2
  else if isAssembler in ASupport then Result := 1
  else Result := 0; // Pascal
end;

{ TBlendFidelityRecord }

function TBlendFidelityRecord.ErrorPct: Double;
begin
  if TestCount > 0 then
    Result := (ErrorPixelCount / TestCount) * 100.0
  else
    Result := 0.0;
end;

function TBlendFidelityRecord.AvgAbsErr: Double;
begin
  if DiffChannelCount > 0 then
    Result := AbsDiffSum / DiffChannelCount
  else
    Result := 0.0;
end;

function TBlendFidelityRecord.MeanBias: Double;
begin
  if TestCount > 0 then
    Result := SignedDiffSum / (TestCount * 4.0)
  else
    Result := 0.0;
end;

function TBlendFidelityRecord.ISALabel: string;
begin
  if isAVX512F in InstructionSupport then
    Result := 'AVX512'
  else if isAVX2 in InstructionSupport then
    Result := 'AVX2'
  else if isAVX in InstructionSupport then
    Result := 'AVX'
  else if isSSE42 in InstructionSupport then
    Result := 'SSE4.2'
  else if isSSE41 in InstructionSupport then
    Result := 'SSE4.1'
  else if isSSSE3 in InstructionSupport then
    Result := 'SSSE3'
  else if isSSE3 in InstructionSupport then
    Result := 'SSE3'
  else if isSSE2 in InstructionSupport then
    Result := 'SSE2'
  else if isSSE in InstructionSupport then
    Result := 'SSE'
  else if isMMX in InstructionSupport then
    Result := 'MMX'
  else if isAssembler in InstructionSupport then
    Result := 'ASM'
  else
    Result := 'Pas';
end;

{ TBlendFidelityCollector }

class constructor TBlendFidelityCollector.Create;
begin
  FRecords := TList<TBlendFidelityRecord>.Create;
  FBindingOrder := TList<string>.Create;
end;

class destructor TBlendFidelityCollector.Destroy;
begin
  FBindingOrder.Free;
  FRecords.Free;
end;

class procedure TBlendFidelityCollector.Clear;
begin
  FRecords.Clear;
  FBindingOrder.Clear;
end;

class function TBlendFidelityCollector.Count: Integer;
begin
  Result := FRecords.Count;
end;

class procedure TBlendFidelityCollector.RecordResult(const ARecord: TBlendFidelityRecord);
var
  i: Integer;
begin
  if not FBindingOrder.Contains(ARecord.BindingName) then
    FBindingOrder.Add(ARecord.BindingName);

  // Replace existing entry for same (BindingName, ImplName) if re-run
  for i := 0 to FRecords.Count - 1 do
    if SameText(FRecords[i].BindingName, ARecord.BindingName) and
       SameText(FRecords[i].ImplName, ARecord.ImplName) then
    begin
      FRecords[i] := ARecord;
      Exit;
    end;

  FRecords.Add(ARecord);
end;

class function TBlendFidelityCollector.GetArchTag: string;
begin
{$IFDEF CPUX64}
  Result := 'x64';
{$ELSE}
  Result := 'x86';
{$ENDIF}
end;

class function TBlendFidelityCollector.GetBuildTag: string;
begin
{$IFDEF FPC}
  {$IFDEF DEBUG}
  Result := 'FPC-Debug';
  {$ELSE}
  Result := 'FPC-Release';
  {$ENDIF}
{$ELSE}
  {$IFDEF DEBUG}
  Result := 'Delphi-Debug';
  {$ELSE}
  Result := 'Delphi-Release';
  {$ENDIF}
{$ENDIF}
end;

class function TBlendFidelityCollector.GetDefaultReportDir: string;
var
  CacheFile: string;
begin
  CacheFile := TBindingProfiler.CurrentCacheFileName;
  if CacheFile <> '' then
    Result := ExtractFileDir(CacheFile)
  else
  begin
    Result := GetEnvironmentVariable('LOCALAPPDATA');
    if Result <> '' then
      Result := IncludeTrailingPathDelimiter(Result) + 'Graphics32'
    else
      Result := ExtractFileDir(ParamStr(0));
  end;
end;

class function TBlendFidelityCollector.ParseReportDirArg: string;
var
  i: Integer;
  Arg: string;
const
  PREFIX_EQ = '--report-dir=';
  PREFIX_COLON = '-report-dir:';
begin
  Result := '';
  for i := 1 to ParamCount do
  begin
    Arg := ParamStr(i);
    if StartsText(PREFIX_EQ, Arg) then
      Exit(Copy(Arg, Length(PREFIX_EQ) + 1, MaxInt))
    else if StartsText(PREFIX_COLON, Arg) then
      Exit(Copy(Arg, Length(PREFIX_COLON) + 1, MaxInt));
  end;
end;

class function TBlendFidelityCollector.FindMatchingProfileIni(const ASearchDir: string; out AIniPath: string; out AIniMeta: string): Boolean;
var
  Candidate, Arch, TargetArch, Build, CPUName, BestRelease, BestAny: string;
  SR: TSearchRec;
  Ini: TMemIniFile;
begin
  Result := False;
  AIniPath := '';
  AIniMeta := '';
  TargetArch := GetArchTag;

  // 1. Prefer the exact cache file for the current environment if it exists
  Candidate := TBindingProfiler.CurrentCacheFileName;
  if (Candidate <> '') and FileExists(Candidate) then
  begin
    Ini := TMemIniFile.Create(Candidate);
    try
      CPUName := Ini.ReadString('Meta', 'CPU', '');
      Arch := Ini.ReadString('Meta', 'Arch', '');
      Build := Ini.ReadString('Meta', 'Build', '');
      AIniPath := Candidate;
      AIniMeta := Format('%s (%s, %s, %s)', [ExtractFileName(Candidate), CPUName, Arch, Build]);
      Exit(True);
    finally
      Ini.Free;
    end;
  end;

  // 2. Otherwise scan ASearchDir for profiles_*.ini matching current Arch
  //    (preferring a Release build so Debug test runs still show Release timings)
  BestRelease := '';
  BestAny := '';
  if (ASearchDir <> '') and DirectoryExists(ASearchDir) then
  begin
    if FindFirst(IncludeTrailingPathDelimiter(ASearchDir) + 'profiles_*.ini', faAnyFile and not faDirectory, SR) = 0 then
    try
      repeat
        Candidate := IncludeTrailingPathDelimiter(ASearchDir) + SR.Name;
        Ini := TMemIniFile.Create(Candidate);
        try
          Arch := Ini.ReadString('Meta', 'Arch', '');
          Build := Ini.ReadString('Meta', 'Build', '');
          if SameText(Arch, TargetArch) then
          begin
            if Pos('Release', Build) > 0 then
              BestRelease := Candidate
            else if BestAny = '' then
              BestAny := Candidate;
          end;
        finally
          Ini.Free;
        end;
      until FindNext(SR) <> 0;
    finally
      FindClose(SR);
    end;
  end;

  if BestRelease <> '' then
    Candidate := BestRelease
  else
    Candidate := BestAny;

  if Candidate <> '' then
  begin
    Ini := TMemIniFile.Create(Candidate);
    try
      CPUName := Ini.ReadString('Meta', 'CPU', '');
      Arch := Ini.ReadString('Meta', 'Arch', '');
      Build := Ini.ReadString('Meta', 'Build', '');
      AIniPath := Candidate;
      AIniMeta := Format('%s (%s, %s, %s)', [ExtractFileName(Candidate), CPUName, Arch, Build]);
      Result := True;
    finally
      Ini.Free;
    end;
  end;
end;

class function TBlendFidelityCollector.LoadProfileTimings(const AIniPath: string): TDictionary<string, Double>;
var
  Ini: TMemIniFile;
  Sections, Keys: TStringList;
  i, j: Integer;
  Sec, Binding, Key, ValStr: string;
  Val: Double;
  FS: TFormatSettings;
begin
  Result := TDictionary<string, Double>.Create;
  if (AIniPath = '') or (not FileExists(AIniPath)) then
    Exit;

  FS := TFormatSettings.Invariant;
  Ini := TMemIniFile.Create(AIniPath);
  Sections := TStringList.Create;
  Keys := TStringList.Create;
  try
    Ini.ReadSections(Sections);
    for i := 0 to Sections.Count - 1 do
    begin
      Sec := Sections[i];
      if not StartsText('GR32_Blend.', Sec) then
        Continue;
      Binding := Copy(Sec, Length('GR32_Blend.') + 1, MaxInt);
      Keys.Clear;
      Ini.ReadSection(Sec, Keys);
      for j := 0 to Keys.Count - 1 do
      begin
        Key := Keys[j];
        if SameText(Key, 'Signature') or SameText(Key, 'ProfileTimeMs') or SameText(Key, 'Iterations') then
          Continue;
        ValStr := Ini.ReadString(Sec, Key, '');
        if TryStrToFloat(ValStr, Val, FS) then
          Result.AddOrSetValue(LowerCase(Binding + '.' + Key), Val);
      end;
    end;
  finally
    Keys.Free;
    Sections.Free;
    Ini.Free;
  end;
end;

type
  TBindingRow = record
    Rec: TBlendFidelityRecord;
    HasTime: Boolean;
    TimeNs: Double;
    Status: string;
  end;

function CompareBindingRows(const Left, Right: TBindingRow): Integer;
begin
  // Passed before Failed
  if Left.Rec.Passed <> Right.Rec.Passed then
  begin
    if Left.Rec.Passed then
      Exit(-1)
    else
      Exit(1);
  end;

  // Timed before untimed, faster before slower
  if Left.HasTime and Right.HasTime then
  begin
    if Left.TimeNs < Right.TimeNs then
      Exit(-1)
    else if Left.TimeNs > Right.TimeNs then
      Exit(1);
  end
  else if Left.HasTime <> Right.HasTime then
  begin
    if Left.HasTime then
      Exit(-1)
    else
      Exit(1);
  end;

  // Lower MaxError, then lower ErrorPct, then lower Abs(MeanBias)
  if Left.Rec.MaxError <> Right.Rec.MaxError then
    Exit(Left.Rec.MaxError - Right.Rec.MaxError);

  if Left.Rec.ErrorPct < Right.Rec.ErrorPct then
    Exit(-1)
  else if Left.Rec.ErrorPct > Right.Rec.ErrorPct then
    Exit(1);

  Result := CompareText(Left.Rec.ImplName, Right.Rec.ImplName);
end;

function StrictlyDominates(const A, B: TBindingRow; AHasTiming: Boolean): Boolean;
var
  ASpeedBetter, ASpeedNotWorse: Boolean;
  AFidelityBetter, AFidelityNotWorse: Boolean;
begin
  // Only passing variants can dominate another passing variant
  if (not A.Rec.Passed) or (not B.Rec.Passed) then
    Exit(False);

  // A must not require a newer ISA tier than B (e.g., SSE4.1 cannot dominate
  // an SSE2 or Pascal fallback because CPUs without SSE4.1 still need B).
  if ISARank(A.Rec.InstructionSupport) > ISARank(B.Rec.InstructionSupport) then
    Exit(False);

  AFidelityNotWorse :=
    (A.Rec.MaxError < B.Rec.MaxError) or
    ((A.Rec.MaxError = B.Rec.MaxError) and (A.Rec.ErrorPct <= B.Rec.ErrorPct + 0.05));

  AFidelityBetter :=
    (A.Rec.MaxError < B.Rec.MaxError) or
    ((A.Rec.MaxError = B.Rec.MaxError) and (A.Rec.ErrorPct < B.Rec.ErrorPct - 0.05));

  if not AFidelityNotWorse then
    Exit(False);

  if AHasTiming and A.HasTime and B.HasTime then
  begin
    ASpeedNotWorse := A.TimeNs <= B.TimeNs * (1.0 + NOISE_RATIO);
    ASpeedBetter := A.TimeNs < B.TimeNs * (1.0 - NOISE_RATIO);
    Result := ASpeedNotWorse and (ASpeedBetter or AFidelityBetter);
  end
  else
  begin
    // Without timing, never mark dominated on fidelity alone (would hide faster variants)
    Result := False;
  end;
end;

function FormatSigned(const AValue: Double; const FS: TFormatSettings): string;
begin
  if AValue > 0.00005 then
    Result := '+' + Format('%.4f', [AValue], FS)
  else if AValue < -0.00005 then
    Result := Format('%.4f', [AValue], FS)
  else
    Result := '0.0000';
end;

function CsvEscape(const S: string): string;
begin
  if (Pos(',', S) > 0) or (Pos('"', S) > 0) or (Pos(#10, S) > 0) or (Pos(#13, S) > 0) then
    Result := '"' + StringReplace(S, '"', '""', [rfReplaceAll]) + '"'
  else
    Result := S;
end;

class function TBlendFidelityCollector.WriteReports(const AOutputDir: string; APrintConsole: Boolean): string;
var
  OutDir, CliDir, ArchTag, BuildTag, IniPath, IniMeta, MdPath, CsvPath: string;
  Timings: TDictionary<string, Double>;
  HasTiming: Boolean;
  Md, Csv, SummaryMd: TStringList;
  FS: TFormatSettings;
  TotalPassed, TotalFailed: Integer;
  bIdx, rIdx, i, j: Integer;
  BindingName, Key, TimeStr, VsBestStr, BestFastName, BestFidelityName: string;
  Rows: TArray<TBindingRow>;
  RowCount: Integer;
  BestPassTimeNs, BestFastTimeNs, BestFidErrPct: Double;
  BestFidMaxErr, PassCount, FailCount: Integer;
  Dominated: Boolean;
  TimeNs: Double;
begin
  Result := '';
  if FRecords.Count = 0 then
    Exit;

  FS := TFormatSettings.Invariant;
  ArchTag := GetArchTag;
  BuildTag := GetBuildTag;

  CliDir := ParseReportDirArg;
  if CliDir <> '' then
    OutDir := CliDir
  else if AOutputDir <> '' then
    OutDir := AOutputDir
  else
    OutDir := GetDefaultReportDir;

  if (OutDir <> '') and (not DirectoryExists(OutDir)) then
    ForceDirectories(OutDir);

  HasTiming := FindMatchingProfileIni(GetDefaultReportDir, IniPath, IniMeta);
  if (not HasTiming) and (not SameText(OutDir, GetDefaultReportDir)) then
    HasTiming := FindMatchingProfileIni(OutDir, IniPath, IniMeta);

  Timings := LoadProfileTimings(IniPath);
  Md := TStringList.Create;
  SummaryMd := TStringList.Create;
  Csv := TStringList.Create;
  try
    TotalPassed := 0;
    TotalFailed := 0;
    for i := 0 to FRecords.Count - 1 do
      if FRecords[i].Passed then
        Inc(TotalPassed)
      else
        Inc(TotalFailed);

    // CSV header
    Csv.Add('Binding,Variant,ISA,Passed,Status,TimeUs,VsBest,MaxErr,MaxErrLimit,ErrPct,AvgAbsErr,MeanBias,TestCount,ErrorPixels,ContractViolations,FailureSummary');

    // Overview table header
    SummaryMd.Add('## At-a-Glance Overview');
    SummaryMd.Add('');
    if HasTiming then
    begin
      SummaryMd.Add('| Binding | Pass / Total | Fastest Passing | Time (' + MICRO_SIGN + 's) | Highest Fidelity | MaxErr / Err% |');
      SummaryMd.Add('|---|---:|---|---:|---|---:|');
    end
    else
    begin
      SummaryMd.Add('| Binding | Pass / Total | Highest Fidelity | MaxErr / Err% |');
      SummaryMd.Add('|---|---:|---|---:|');
    end;

    // Build per-binding detail sections
    for bIdx := 0 to FBindingOrder.Count - 1 do
    begin
      BindingName := FBindingOrder[bIdx];

      // Gather rows for this binding
      RowCount := 0;
      SetLength(Rows, FRecords.Count);
      for rIdx := 0 to FRecords.Count - 1 do
        if SameText(FRecords[rIdx].BindingName, BindingName) then
        begin
          Rows[RowCount].Rec := FRecords[rIdx];
          Key := LowerCase(BindingName + '.' + FRecords[rIdx].ImplName);
          Rows[RowCount].HasTime := Timings.TryGetValue(Key, TimeNs);
          if Rows[RowCount].HasTime then
            Rows[RowCount].TimeNs := TimeNs
          else
            Rows[RowCount].TimeNs := 0.0;
          Inc(RowCount);
        end;
      SetLength(Rows, RowCount);

      // Sort rows: Passed first, then fastest, then best fidelity
      for i := 0 to RowCount - 2 do
        for j := i + 1 to RowCount - 1 do
          if CompareBindingRows(Rows[j], Rows[i]) < 0 then
          begin
            var Tmp := Rows[i];
            Rows[i] := Rows[j];
            Rows[j] := Tmp;
          end;

      // Best passing time for vs-Best ratio
      BestPassTimeNs := 0.0;
      PassCount := 0;
      FailCount := 0;
      BestFastName := EM_DASH;
      BestFastTimeNs := 0.0;
      BestFidelityName := EM_DASH;
      BestFidMaxErr := MaxInt;
      BestFidErrPct := 101.0;

      for i := 0 to RowCount - 1 do
      begin
        if Rows[i].Rec.Passed then
        begin
          Inc(PassCount);
          if Rows[i].HasTime and ((BestPassTimeNs = 0.0) or (Rows[i].TimeNs < BestPassTimeNs)) then
          begin
            BestPassTimeNs := Rows[i].TimeNs;
            BestFastTimeNs := Rows[i].TimeNs;
            BestFastName := Rows[i].Rec.ImplName;
          end;
          if (Rows[i].Rec.MaxError < BestFidMaxErr) or
             ((Rows[i].Rec.MaxError = BestFidMaxErr) and (Rows[i].Rec.ErrorPct < BestFidErrPct)) then
          begin
            BestFidMaxErr := Rows[i].Rec.MaxError;
            BestFidErrPct := Rows[i].Rec.ErrorPct;
            BestFidelityName := Rows[i].Rec.ImplName;
          end;
        end
        else
          Inc(FailCount);
      end;

      // Compute Pareto status
      for i := 0 to RowCount - 1 do
      begin
        if not Rows[i].Rec.Passed then
          Rows[i].Status := 'Failed'
        else if not HasTiming then
          Rows[i].Status := 'Pass'
        else
        begin
          Dominated := False;
          for j := 0 to RowCount - 1 do
            if (i <> j) and StrictlyDominates(Rows[j], Rows[i], HasTiming) then
            begin
              Dominated := True;
              Break;
            end;
          if Dominated then
            Rows[i].Status := 'Dominated'
          else
            Rows[i].Status := 'Finalist';
        end;
      end;

      // Overview row
      if HasTiming then
      begin
        if BestFastTimeNs > 0.0 then
          TimeStr := Format('%.1f', [BestFastTimeNs / 1000.0], FS)
        else
          TimeStr := EM_DASH;
        if BestFidelityName <> EM_DASH then
          SummaryMd.Add(Format('| `%s` | %d / %d | `%s` | %s | `%s` | %d / %.1f%% |',
            [BindingName, PassCount, RowCount, BestFastName, TimeStr, BestFidelityName, BestFidMaxErr, BestFidErrPct], FS))
        else
          SummaryMd.Add(Format('| `%s` | %d / %d | %s | %s | %s | %s |',
            [BindingName, PassCount, RowCount, EM_DASH, EM_DASH, EM_DASH, EM_DASH], FS));
      end
      else
      begin
        if BestFidelityName <> EM_DASH then
          SummaryMd.Add(Format('| `%s` | %d / %d | `%s` | %d / %.1f%% |',
            [BindingName, PassCount, RowCount, BestFidelityName, BestFidMaxErr, BestFidErrPct], FS))
        else
          SummaryMd.Add(Format('| `%s` | %d / %d | %s | %s |',
            [BindingName, PassCount, RowCount, EM_DASH, EM_DASH], FS));
      end;

      // Detail section
      Md.Add(Format('### `%s`', [BindingName]));
      Md.Add('');
      if HasTiming then
      begin
        Md.Add('| Variant | ISA | Time (' + MICRO_SIGN + 's) | vs Best | MaxErr | Limit | Err % | AvgAbsErr | MeanBias | Status |');
        Md.Add('|---|---|---:|---:|---:|---:|---:|---:|---:|---|');
      end
      else
      begin
        Md.Add('| Variant | ISA | MaxErr | Limit | Err % | AvgAbsErr | MeanBias | Status |');
        Md.Add('|---|---|---:|---:|---:|---:|---:|---|');
      end;

      for i := 0 to RowCount - 1 do
      begin
        if Rows[i].HasTime then
        begin
          TimeStr := Format('%.1f', [Rows[i].TimeNs / 1000.0], FS);
          if BestPassTimeNs > 0.0 then
            VsBestStr := Format('%.2fx', [Rows[i].TimeNs / BestPassTimeNs], FS)
          else
            VsBestStr := EM_DASH;
        end
        else
        begin
          TimeStr := EM_DASH;
          VsBestStr := EM_DASH;
        end;

        if HasTiming then
          Md.Add(Format('| `%s` | %s | %s | %s | %d | %d | %.2f%% | %.2f | %s | %s |',
            [Rows[i].Rec.ImplName, Rows[i].Rec.ISALabel, TimeStr, VsBestStr,
             Rows[i].Rec.MaxError, Rows[i].Rec.MaxErrorLimit,
             Rows[i].Rec.ErrorPct, Rows[i].Rec.AvgAbsErr, FormatSigned(Rows[i].Rec.MeanBias, FS),
             Rows[i].Status], FS))
        else
          Md.Add(Format('| `%s` | %s | %d | %d | %.2f%% | %.2f | %s | %s |',
            [Rows[i].Rec.ImplName, Rows[i].Rec.ISALabel,
             Rows[i].Rec.MaxError, Rows[i].Rec.MaxErrorLimit,
             Rows[i].Rec.ErrorPct, Rows[i].Rec.AvgAbsErr, FormatSigned(Rows[i].Rec.MeanBias, FS),
             Rows[i].Status], FS));

        // CSV row
        Csv.Add(Format('%s,%s,%s,%s,%s,%s,%s,%d,%d,%.4f,%.4f,%.6f,%d,%d,%d,%s',
          [CsvEscape(BindingName),
           CsvEscape(Rows[i].Rec.ImplName),
           CsvEscape(Rows[i].Rec.ISALabel),
           BoolToStr(Rows[i].Rec.Passed, True),
           CsvEscape(Rows[i].Status),
           IfThen(Rows[i].HasTime, Format('%.2f', [Rows[i].TimeNs / 1000.0], FS), ''),
           IfThen(Rows[i].HasTime and (BestPassTimeNs > 0.0), Format('%.4f', [Rows[i].TimeNs / BestPassTimeNs], FS), ''),
           Rows[i].Rec.MaxError,
           Rows[i].Rec.MaxErrorLimit,
           Rows[i].Rec.ErrorPct,
           Rows[i].Rec.AvgAbsErr,
           Rows[i].Rec.MeanBias,
           Rows[i].Rec.TestCount,
           Rows[i].Rec.ErrorPixelCount,
           Rows[i].Rec.ContractViolations,
           CsvEscape(Rows[i].Rec.FailureSummary)], FS));
      end;

      // Append failure details underneath the table if any variant failed
      if FailCount > 0 then
      begin
        Md.Add('');
        for i := 0 to RowCount - 1 do
          if (not Rows[i].Rec.Passed) and (Rows[i].Rec.FailureSummary <> '') then
            Md.Add(Format('- **%s failure**: %s', [Rows[i].Rec.ImplName, Rows[i].Rec.FailureSummary]));
      end;

      Md.Add('');
    end;

    // Prepend header + overview before detail sections
    var FinalMd := TStringList.Create;
    try
      FinalMd.Add(Format('# Graphics32 Blend Fidelity Report (%s)', [ArchTag]));
      FinalMd.Add('');
      FinalMd.Add('| Parameter | Value |');
      FinalMd.Add('|---|---|');
      FinalMd.Add(Format('| **Architecture** | `%s` |', [ArchTag]));
      FinalMd.Add(Format('| **Build** | `%s` |', [BuildTag]));
      FinalMd.Add(Format('| **Bindings Tested** | %d |', [FBindingOrder.Count]));
      FinalMd.Add(Format('| **Variants Tested** | %d (%d passed, %d failed) |', [FRecords.Count, TotalPassed, TotalFailed]));
      if HasTiming then
        FinalMd.Add(Format('| **Profiler Timings** | `%s` |', [IniMeta]))
      else
        FinalMd.Add('| **Profiler Timings** | *(none found)* |');
      FinalMd.Add('');
      FinalMd.Add('**Column Guide:**');
      FinalMd.Add('- **MaxErr**: Maximum absolute single-channel difference vs. reference across all tested pixels.');
      FinalMd.Add('- **Err %**: Percentage of tested pixels with at least one differing channel.');
      FinalMd.Add('- **AvgAbsErr**: Mean absolute error across differing channels (unsigned).');
      FinalMd.Add('- **MeanBias**: Mean signed error (`Actual - Expected`) across all tested channels; `0.0000` is unbiased, negative indicates systematic darkening.');
      if HasTiming then
        FinalMd.Add('- **Status**: `Finalist` = Pareto-optimal for its ISA tier (not strictly beaten in both speed and fidelity by an equal-or-lower ISA variant); `Dominated` = strictly beaten by another passing variant of equal or lower ISA; `Failed` = exceeded `MaxErr` or violated contract.');
      FinalMd.Add('');
      FinalMd.AddStrings(SummaryMd);
      FinalMd.Add('');
      FinalMd.Add('---');
      FinalMd.Add('');
      FinalMd.Add('## Detailed Results by Binding');
      FinalMd.Add('');
      FinalMd.AddStrings(Md);

      MdPath := IncludeTrailingPathDelimiter(OutDir) + Format('BlendFidelity_%s.md', [ArchTag]);
      CsvPath := IncludeTrailingPathDelimiter(OutDir) + Format('BlendFidelity_%s.csv', [ArchTag]);

      FinalMd.SaveToFile(MdPath, TEncoding.UTF8);
      Csv.SaveToFile(CsvPath, TEncoding.UTF8);
      Result := MdPath;

      if APrintConsole then
      begin
        WriteLn;
        WriteLn('================================================================================');
        WriteLn(Format('Blend Fidelity Summary (%s) - %d bindings, %d variants (%d passed, %d failed)',
          [ArchTag, FBindingOrder.Count, FRecords.Count, TotalPassed, TotalFailed]));
        if HasTiming then
          WriteLn('Timings merged from: ', IniMeta);
        WriteLn('================================================================================');
        for i := 2 to SummaryMd.Count - 1 do
          WriteLn(SummaryMd[i]);
        WriteLn('--------------------------------------------------------------------------------');
        WriteLn('Markdown report: ', MdPath);
        WriteLn('CSV report:      ', CsvPath);
      end;
    finally
      FinalMd.Free;
    end;
  finally
    Csv.Free;
    SummaryMd.Free;
    Md.Free;
    Timings.Free;
  end;
end;

end.
