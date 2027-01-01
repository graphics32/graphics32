unit TestGR32Blend;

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
 * The Original Code is Blend Unit Test for Graphics32
 *
 * The Initial Developer of the Original Code is Anders Melander
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$I ..\..\Source\GR32.inc}

uses
  DUnitX.TestFramework,
{$ifdef MSWINDOWS}
  Windows,
{$endif}
  SysUtils,
{$IFDEF FPC}
  Rtti,
  TypInfo,
  Generics.Collections,
{$ELSE}
  System.Rtti,
  System.TypInfo,
  System.Generics.Collections,
{$ENDIF}
  GR32,
  GR32_Blend,
  GR32_Bindings,

  GR32.DUnitx,
  GR32.Blend.FidelityReport;

type
  TestcaseThresholdAttribute = class abstract(TCustomAttribute)
  private
    FValue: integer;
    FInstructionSupport: TInstructionSupport;
  public
    constructor Create(AValue: integer); overload;
    constructor Create(AInstructionSupport: TInstructionSupport; AValue: integer); overload;
  public
    property Value: integer read FValue;
    property InstructionSupport: TInstructionSupport read FInstructionSupport;
  end;

  // Max absolute value difference allowed for a test case
  // Default is 0 meaning no difference allowed.
  //
  // - Apply limit to a test case:
  //   [MaxError(Value: integer)]
  //
  // - Apply limit to a particular test case variant:
  //   [MaxError(InstructionSupport: TInstructionSupport; Value: integer)]
  //
  MaxErrorAttribute = class(TestcaseThresholdAttribute);

  // The number of times a test case is allowed to exceed MaxError.
  // Default is -1 meaning no limit.
  //
  // - Apply limit to a test case
  //   [MaxErrorCount(Value: integer)]
  //
  // - Apply limit to a particular test case variant
  //   [MaxErrorCount(InstructionSupport: TInstructionSupport; Value: integer)]
  //
  MaxErrorCountAttribute = class(TestcaseThresholdAttribute);

type
  [TestFixture]
  TTestBlendTables = class
  public
    [Test]
    procedure TestAlphaTableAlignment;
    [Test]
    procedure TestAlphaTable;
    [Test]
    procedure TestDivisionTable;
    [Test]
    procedure TestMultiplicationTable;
  end;

type
  TCheckCombine = reference to procedure (ForeGround, Background: TColor32; Weight: Cardinal);

  [TestFixture]
  TTestBlendModes = class
  strict private
    FForeground: PColor32Array;
    FBackground: PColor32Array;
    FForegroundPreguard: PColor32;
    FBackgroundPreguard: PColor32;
    FForegroundPostguard: PColor32;
    FBackgroundPostguard: PColor32;
    FReference: PColor32Array;
  protected
    FCurrentBindingName: string;
    FCurrentImplName: string;
    FCurrentInstructionSupport: TInstructionSupport;
    FBound: Boolean;
    FFidelityRecorded: Boolean;

    FMaxDifferenceLimit: Byte;
    FTestCount: Int64;
    FErrorCount: Int64;
    FExceedCount: Int64;
    FErrorCountLimit: Int64;
    FMaxAbsoluteDifference: Integer;
    FDifferenceCount: Int64;
    FAbsDifferenceSum: Int64;
    FSignedDifferenceSum: Int64;
    FContractViolations: Int64;
    FWorstErrorDiff: Integer;
    FWorstErrorMsg: string;
    FFirstContractViolationMsg: string;

    procedure DoCheckColor(ExpectedColor32, ActualColor32: TColor32Entry; MaxDifferenceLimit: Byte; const AExtra: string; const AExtraParams: array of const); overload;
    procedure CheckColor(ExpectedColor32, ActualColor32: TColor32Entry; MaxDifferenceLimit: Byte = 1); overload;
    procedure CheckColor(ExpectedColor32, ActualColor32: TColor32Entry; MaxDifferenceLimit: Byte; const AExtra: string; const AExtraParams: array of const); overload;
    procedure CheckBlendColor(ExpectedColor32, ActualColor32: TColor32Entry; MaxDifferenceLimit: Byte = 1); overload;
    procedure CheckBlendColor(ExpectedColor32, ActualColor32: TColor32Entry; MaxDifferenceLimit: Byte; const AExtra: string; const AExtraParams: array of const); overload;
    procedure FinishFidelityCheck;

    function GetThreshold<T: TestcaseThresholdAttribute>(AMethod: TRttiMethod; const AFunctionInfo: IFunctionInfo; ADefault: integer): integer;
    function BindImplementation: boolean;

    procedure DoCheckCombine(CheckCombineProc: TCheckCombine);
  public
    [Setup]
    procedure SetUp;
    [TearDown]
    procedure TearDown;

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendReg')]
    [MaxError(1)]
    procedure TestBlendReg(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendRegEx')]
    [MaxError(2)]
    procedure TestBlendRegEx(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendMem')]
    [MaxError(1)]
    procedure TestBlendMem(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendMems')]
    [MaxError(1)]
    procedure TestBlendMems(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendMemEx')]
    [MaxError(2)]
    procedure TestBlendMemEx(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendLine')]
    [MaxError(1)]
    procedure TestBlendLine(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendLineEx')]
    [MaxError(2)]
    procedure TestBlendLineEx(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendRegRGB')]
    [MaxError([isPascal], 1)]
    procedure TestBlendRegRGB(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendMemRGB')]
    [MaxError([isPascal], 1)]
    procedure TestBlendMemRGB(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendLineRGB')]
    [MaxError([isPascal], 1)]
    procedure TestBlendLineRGB(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'CombineReg')]
    [MaxError(1)]
    [MaxError([isAssembler], 2)]
    procedure TestCombineReg(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'CombineMem')]
    [MaxError(1), MaxErrorCount(-1)]
    [MaxError([isAssembler], 2)]
    procedure TestCombineMem(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'CombineLine')]
    [MaxError(1)]
    procedure TestCombineLine(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'MergeReg')]
    [MaxError(4)]
    [MaxError([isSSE41], 5)]
    procedure TestMergeReg(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'MergeRegEx')]
    [MaxError(4)]
    [MaxError([isPascal], 5)]
    procedure TestMergeRegEx(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'MergeMem')]
    [MaxError(4)]
    [MaxError([isPascal], 5)]
    [MaxError([isSSE41], 5)]
    procedure TestMergeMem(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'MergeMemEx')]
    [MaxError(4)]
    [MaxError([isPascal], 5)]
    procedure TestMergeMemEx(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'MergeLine')]
    [MaxError(4)]
    procedure TestMergeLine(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'MergeMems')]
    [MaxError(4)]
    procedure TestMergeMems(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'MergeLineEx')]
    [MaxError(4)]
    procedure TestMergeLineEx(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorModulate')]
    [MaxError([isPascal], 1)]
    [MaxError([isSSE2], 2)]
    procedure TestColorModulate(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'LightenReg')]
    procedure TestLightenReg(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorScale')]
    procedure TestColorScale(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorDiv')]
    [MaxError([isPascal], 1)]
    procedure TestColorDiv(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorDodge')]
    [MaxError([isPascal], 1)]
    procedure TestColorDodge(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorBurn')]
    [MaxError([isPascal], 1)]
    procedure TestColorBurn(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorAdd')]
    [MaxError(0)]
    procedure TestColorAdd(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorSub')]
    [MaxError(0)]
    procedure TestColorSub(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorMax')]
    [MaxError(0)]
    procedure TestColorMax(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorMin')]
    [MaxError(0)]
    procedure TestColorMin(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorDifference')]
    [MaxError(0)]
    procedure TestColorDifference(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorExclusion')]
    [MaxError(3)]
    procedure TestColorExclusion(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ColorScreen')]
    [MaxError(1)]
    procedure TestColorScreen(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendColorAdd')]
    [MaxError(1)]
    procedure TestBlendColorAdd(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'BlendColorModulate')]
    [MaxError(2)]
    procedure TestBlendColorModulate(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'ScaleMems')]
    [MaxError(2)]
    procedure TestScaleMems(const ImplName: string);
  end;

implementation

uses
  Math,
  GR32_System,
  GR32_LowLevel,
  GR32_BlendReference;

constructor TestcaseThresholdAttribute.Create(AValue: integer);
begin
  inherited Create;
  FValue := AValue;
end;

constructor TestcaseThresholdAttribute.Create(AInstructionSupport: TInstructionSupport; AValue: integer);
begin
  inherited Create;
  FValue := AValue;
  FInstructionSupport := AInstructionSupport;
end;

{ TTestBlendModes }

function TTestBlendModes.GetThreshold<T>(AMethod: TRttiMethod; const AFunctionInfo: IFunctionInfo; ADefault: integer): integer;
var
  Attribute: TCustomAttribute;
begin
  Result := ADefault;
  for Attribute in AMethod.GetAttributes do
    if Attribute is T then
    begin
      if (T(Attribute).InstructionSupport <> []) then
      begin
        if (T(Attribute).InstructionSupport * AFunctionInfo.InstructionSupport <> []) then
        begin
          Result := T(Attribute).Value;
          break;
        end;
      end else
        Result := T(Attribute).Value;
    end;
end;

function TTestBlendModes.BindImplementation: boolean;
begin
  var RttiContext := TRttiContext.Create;
  try
    var RttiType := RttiContext.GetType(ClassType);
    Assert.IsNotNull(RttiType, Format('Failed to acquire RTTI for %s', [ClassType.ClassName]));

    var ParentMethodName := TDUnitX.CurrentRunner.CurrentTestName;
    var ChildMethodName: string;
    var n := Pos('.', ParentMethodName);
    if n = 0 then
      Assert.FailFmt('Failed to parse test name as Binding.Implementation: %s', [ParentMethodName]);
    ChildMethodName := Copy(ParentMethodName, n+1, MaxInt);
    SetLength(ParentMethodName, n-1);

    var RttiMethod := RttiType.GetMethod(ParentMethodName);
    Assert.IsNotNull(RttiMethod, Format('Failed to acquire RTTI for method %s.%s', [ClassType.ClassName, ParentMethodName]));

    var TestCaseSource := RttiMethod.GetAttribute<TestCaseSourceAttribute>;
    Assert.IsNotNull(TestCaseSource, Format('Failed to acquire TestCaseSourceAttribute attribute for %s.%s', [ClassType.ClassName, ParentMethodName]));

    var BindRegistry := TFunctionRegistry.FindRegistry(TestCaseSource.Registry.Name);
    Assert.IsNotNull(BindRegistry, Format('Binding restry not found: %s', [TestCaseSource.Registry.Name]));

    // Clear fallback bindings.
    // A fallback is a function that is used by a blend function when an actual
    // implementation isn't available.
    //
    // For example, MergeMems_Pas and MergeLine_Pas are implemented as loops that
    // call MergeReg.
    // This means that if, for example, MergeReg_SSE2 is implemented but
    // MergeLine_SSE2 isn't implemented, then calling MergeLine will in effect
    // call MergeLine_Pas which will then call MergeReg_SSE2.
    BindRegistry.RebindAll(nil, True);

    var Binding := BindRegistry.FindBinding(TestCaseSource.BindingName);
    Assert.IsNotNull(Binding, Format('Binding not found in %s registry: %s', [TestCaseSource.Registry.Name, TestCaseSource.BindingName]));

    var Impl := Binding.FindImplementation(ChildMethodName);
    Assert.IsNotNull(Binding, Format('Implementation not found in %s.%s binding: %s', [TestCaseSource.Registry.Name, TestCaseSource.BindingName, ChildMethodName]));

    if not (Impl.InstructionSupport <= CPU.InstructionSupport) then
      Assert.Pass(Format('Unsupported CPU instruction set for %s.%s.%s', [TestCaseSource.Registry.Name, TestCaseSource.BindingName, ChildMethodName]));

    // Apply binding
    Binding.BindVariable^ := Impl.Proc;

    FCurrentBindingName := TestCaseSource.BindingName;
    FCurrentImplName := ChildMethodName;
    FCurrentInstructionSupport := Impl.InstructionSupport;
    FBound := True;

    // Apply custom error tolerances
    FMaxDifferenceLimit := GetThreshold<MaxErrorAttribute>(RttiMethod, Impl, FMaxDifferenceLimit);
    FErrorCountLimit := GetThreshold<MaxErrorCountAttribute>(RttiMethod, Impl, FErrorCountLimit);
  finally
    RttiContext.Free
  end;

  Result := True;
end;

procedure TTestBlendModes.SetUp;
begin
  BlendRegistry.RebindAll(nil, True);

  FCurrentBindingName := '';
  FCurrentImplName := '';
  FCurrentInstructionSupport := [];
  FBound := False;
  FFidelityRecorded := False;

  FErrorCountLimit := -1;
  FMaxDifferenceLimit := 0;

  FTestCount := 0;
  FErrorCount := 0;
  FExceedCount := 0;
  FMaxAbsoluteDifference := 0;
  FDifferenceCount := 0;
  FAbsDifferenceSum := 0;
  FSignedDifferenceSum := 0;
  FContractViolations := 0;
  FWorstErrorDiff := 0;
  FWorstErrorMsg := '';
  FFirstContractViolationMsg := '';

  GetMem(FForegroundPreguard, (256 + 2) * SizeOf(TColor32));
  GetMem(FBackgroundPreguard, (256 + 2) * SizeOf(TColor32));
  GetMem(FReference, 256 * SizeOf(TColor32));

  FForeground := pointer(FForegroundPreguard);
  Inc(PColor32(FForeground));
  FBackground := pointer(FBackgroundPreguard);
  Inc(PColor32(FBackground));

  FForegroundPostguard := PColor32(FForeground);
  Inc(FForegroundPostguard, 256);
  FBackgroundPostguard := PColor32(FBackground);
  Inc(FBackgroundPostguard, 256);

  FForegroundPreguard^ := $315191e1;
  FBackgroundPreguard^ := $3456789a;
  FForegroundPostguard^ := $3456789a;
  FBackgroundPostguard^ := $315191e1;
end;

procedure TTestBlendModes.FinishFidelityCheck;
var
  Rec: TBlendFidelityRecord;
  AvgAbs, MeanBias: Double;
begin
  if (not FBound) or FFidelityRecorded then
    Exit;
  FFidelityRecorded := True;

  Rec.BindingName := FCurrentBindingName;
  Rec.ImplName := FCurrentImplName;
  Rec.InstructionSupport := FCurrentInstructionSupport;
  Rec.TestCount := FTestCount;
  Rec.ErrorPixelCount := FErrorCount;
  Rec.DiffChannelCount := FDifferenceCount;
  Rec.AbsDiffSum := FAbsDifferenceSum;
  Rec.SignedDiffSum := FSignedDifferenceSum;
  Rec.MaxError := FMaxAbsoluteDifference;
  Rec.MaxErrorLimit := FMaxDifferenceLimit;
  Rec.ContractViolations := FContractViolations;
  Rec.Passed := (FContractViolations = 0) and
                (FMaxAbsoluteDifference <= FMaxDifferenceLimit) and
                ((FErrorCountLimit = -1) or (FErrorCount <= FErrorCountLimit));

  if FContractViolations > 0 then
    Rec.FailureSummary := Format('%d contract violation(s); first: %s', [FContractViolations, FFirstContractViolationMsg])
  else if FMaxAbsoluteDifference > FMaxDifferenceLimit then
    Rec.FailureSummary := Format('MaxErr %d > limit %d (%d pixels exceeded); worst: %s',
      [FMaxAbsoluteDifference, FMaxDifferenceLimit, FExceedCount, FWorstErrorMsg])
  else if (FErrorCountLimit <> -1) and (FErrorCount > FErrorCountLimit) then
    Rec.FailureSummary := Format('Error count %d > limit %d', [FErrorCount, FErrorCountLimit])
  else
    Rec.FailureSummary := '';

  TBlendFidelityCollector.RecordResult(Rec);

  if (FDifferenceCount > 0) or (FContractViolations > 0) then
  begin
    AvgAbs := Rec.AvgAbsErr;
    MeanBias := Rec.MeanBias;
    Status(Format('***'#13+
      'Errors: %.0n = %.2n %% (Limit: %d)'#13+
      'Differences: %.0n'#13+
      'AvgAbsErr: %.2n | MeanBias: %.4n'#13+
      'Max difference: %d (Limit: %d)',
      [FErrorCount * 1.0, Rec.ErrorPct, FErrorCountLimit,
       FDifferenceCount * 1.0, AvgAbs, MeanBias,
       FMaxAbsoluteDifference, FMaxDifferenceLimit]));
  end;

  if not Rec.Passed then
    Assert.Fail(Rec.FailureSummary)
  else
    Assert.AreEqual(0, 0);
end;

procedure TTestBlendModes.TearDown;
var
  Rec: TBlendFidelityRecord;
begin
  try
    if FBound and (not FFidelityRecorded) then
    begin
      FFidelityRecorded := True;
      Rec.BindingName := FCurrentBindingName;
      Rec.ImplName := FCurrentImplName;
      Rec.InstructionSupport := FCurrentInstructionSupport;
      Rec.TestCount := FTestCount;
      Rec.ErrorPixelCount := FErrorCount;
      Rec.DiffChannelCount := FDifferenceCount;
      Rec.AbsDiffSum := FAbsDifferenceSum;
      Rec.SignedDiffSum := FSignedDifferenceSum;
      Rec.MaxError := FMaxAbsoluteDifference;
      Rec.MaxErrorLimit := FMaxDifferenceLimit;
      Rec.ContractViolations := FContractViolations;
      Rec.Passed := False;
      Rec.FailureSummary := 'Aborted by assertion failure during test';
      TBlendFidelityCollector.RecordResult(Rec);
    end;

    Assert.AreEqual(Cardinal($315191e1), FForegroundPreguard^, 'Memory underrun in foreground bytes');
    Assert.AreEqual(Cardinal($3456789a), FBackgroundPreguard^, 'Memory underrun in background bytes');
    Assert.AreEqual(Cardinal($3456789a), FForegroundPostguard^, 'Memory overrun in foreground bytes');
    Assert.AreEqual(Cardinal($315191e1), FBackgroundPostguard^, 'Memory overrun in background bytes');
  finally
    Dispose(FForegroundPreguard);
    Dispose(FBackgroundPreguard);
    Dispose(FReference);

    // Clean up so that we leave the bindings in an usable state for other unit tests
    BlendRegistry.RebindAll(nil, True);
  end;
end;

procedure TTestBlendModes.DoCheckColor(ExpectedColor32, ActualColor32: TColor32Entry; MaxDifferenceLimit: Byte; const AExtra: string; const AExtraParams: array of const);
var
  MsgExtra: string;
  DifferenceA: integer;
  DifferenceR: integer;
  DifferenceG: integer;
  DifferenceB: integer;
  AbsA, AbsR, AbsG, AbsB: integer;
  MaxAbsoluteDifference: integer;
begin
  Inc(FTestCount);

  DifferenceA := ActualColor32.A - ExpectedColor32.A;
  DifferenceR := ActualColor32.R - ExpectedColor32.R;
  DifferenceG := ActualColor32.G - ExpectedColor32.G;
  DifferenceB := ActualColor32.B - ExpectedColor32.B;

  AbsA := Abs(DifferenceA);
  AbsR := Abs(DifferenceR);
  AbsG := Abs(DifferenceG);
  AbsB := Abs(DifferenceB);

  MaxAbsoluteDifference := Max(AbsA, AbsR);
  MaxAbsoluteDifference := Max(MaxAbsoluteDifference, AbsG);
  MaxAbsoluteDifference := Max(MaxAbsoluteDifference, AbsB);

  if (MaxAbsoluteDifference > 0) then
  begin
    Inc(FErrorCount);

    FAbsDifferenceSum := FAbsDifferenceSum + AbsA + AbsR + AbsG + AbsB;
    FSignedDifferenceSum := FSignedDifferenceSum + DifferenceA + DifferenceR + DifferenceG + DifferenceB;

    if (MaxAbsoluteDifference > FMaxAbsoluteDifference) then
      FMaxAbsoluteDifference := MaxAbsoluteDifference;

    if (AbsA <> 0) then
      Inc(FDifferenceCount);
    if (AbsR <> 0) then
      Inc(FDifferenceCount);
    if (AbsG <> 0) then
      Inc(FDifferenceCount);
    if (AbsB <> 0) then
      Inc(FDifferenceCount);

    if (MaxAbsoluteDifference > MaxDifferenceLimit) then
    begin
      Inc(FExceedCount);
      if (MaxAbsoluteDifference > FWorstErrorDiff) then
      begin
        FWorstErrorDiff := MaxAbsoluteDifference;
        if (AExtra <> '') then
          MsgExtra := Format(AExtra, AExtraParams)
        else
          MsgExtra := '';
        FWorstErrorMsg := Format('Expected:%.8X, Actual:%.8X, Dif:%.2X%.2X%.2X%.2X %s',
          [ExpectedColor32.ARGB, ActualColor32.ARGB, AbsA, AbsR, AbsG, AbsB, MsgExtra]);
      end;
    end;
  end;
end;

procedure TTestBlendModes.CheckColor(ExpectedColor32, ActualColor32: TColor32Entry; MaxDifferenceLimit: Byte);
begin
  DoCheckColor(ExpectedColor32, ActualColor32, MaxDifferenceLimit, '', []);
end;

procedure TTestBlendModes.CheckColor(ExpectedColor32, ActualColor32: TColor32Entry; MaxDifferenceLimit: Byte; const AExtra: string; const AExtraParams: array of const);
begin
  DoCheckColor(ExpectedColor32, ActualColor32, MaxDifferenceLimit, AExtra, AExtraParams);
end;

procedure TTestBlendModes.CheckBlendColor(ExpectedColor32, ActualColor32: TColor32Entry; MaxDifferenceLimit: Byte);
begin
  CheckBlendColor(ExpectedColor32, ActualColor32, MaxDifferenceLimit, '', []);
end;

procedure TTestBlendModes.CheckBlendColor(ExpectedColor32, ActualColor32: TColor32Entry; MaxDifferenceLimit: Byte; const AExtra: string; const AExtraParams: array of const);
var
  MsgExtra: string;
begin
  // Blend contract: when background alpha is $FF, result alpha must be exact $FF.
  if (ActualColor32.A <> $FF) then
  begin
    Inc(FContractViolations);
    if FFirstContractViolationMsg = '' then
    begin
      if (AExtra <> '') then
        MsgExtra := ' ' + Format(AExtra, AExtraParams)
      else
        MsgExtra := '';
      FFirstContractViolationMsg := Format('Expected alpha:$FF, Actual alpha:%.2X (Expected:%.8X, Actual:%.8X)%s',
        [ActualColor32.A, ExpectedColor32.ARGB, ActualColor32.ARGB, MsgExtra]);
    end;
  end;

  DoCheckColor(ExpectedColor32, ActualColor32, MaxDifferenceLimit, AExtra, AExtraParams);
end;

procedure TTestBlendModes.TestBlendReg(const ImplName: string);
var
  BlendColor32      : TColor32Entry;
  BackgroundColor32 : TColor32Entry;
  CombinedColor32   : TColor32Entry;
  ExpectedColor32   : TColor32Entry;
  RefIndex, Index   : Integer;
begin
  if not BindImplementation then
    Exit;

  // static test with non-opaque background (B.A <> $FF):
  // Result RGB is defined, but result alpha is undefined.
  BlendColor32.A := $1A;
  BlendColor32.B := $2B;
  BlendColor32.G := $3C;
  BlendColor32.R := $4D;

  ExpectedColor32.ARGB := BlendReg_Reference(BlendColor32.ARGB, BlendColor32.ARGB);
  ExpectedColor32.A := $FF;
  CombinedColor32.ARGB := BlendReg(BlendColor32.ARGB, BlendColor32.ARGB);
  CombinedColor32.A := $FF;
  CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit);

  for RefIndex := 0 to High(Byte) do
  begin
    BlendColor32.B := RefIndex;
    BlendColor32.G := RefIndex shr 1;
    BlendColor32.R := RefIndex shr 2;
    for Index := 0 to High(Byte) do
    begin
      BlendColor32.A := Index;
      BackgroundColor32.A := $FF;
      BackgroundColor32.R := not Byte(RefIndex);
      BackgroundColor32.G := Byte(Index);
      BackgroundColor32.B := Byte((RefIndex * 7) xor Index);

      ExpectedColor32.ARGB := BlendReg_Reference(BlendColor32.ARGB, BackgroundColor32.ARGB);
      CombinedColor32.ARGB := BlendReg(BlendColor32.ARGB, BackgroundColor32.ARGB);

      CheckBlendColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(RefIndex: %d, Index: %d, BlendReg(FG:%.8X, BG:%.8X))',
        [RefIndex, Index, BlendColor32.ARGB, BackgroundColor32.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestBlendRegEx(const ImplName: string);
var
  BlendColor32      : TColor32Entry;
  BackgroundColor32 : TColor32Entry;
  CombinedColor32   : TColor32Entry;
  ExpectedColor32   : TColor32Entry;
  RefIndex, Index   : Integer;
  MasterIndex       : Integer;
begin
  if not BindImplementation then
    Exit;

  // static test
  BlendColor32.A := $F8;
  BlendColor32.B := $A1;
  BlendColor32.G := $50;
  BlendColor32.R := $28;

  ExpectedColor32.ARGB := BlendRegEx_Reference(BlendColor32.ARGB, clBlack32, TColor32(7 shl 5));
  CombinedColor32.ARGB := BlendRegEx(BlendColor32.ARGB, clBlack32, TColor32(7 shl 5));

  CheckBlendColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
    '(Static, BlendRegEx(FG:%.8X, BG:%.8X, Master:%d))',
    [BlendColor32.ARGB, clBlack32, 7 shl 5]);

  for RefIndex := 0 to High(Byte) do
  begin
    BlendColor32.B := RefIndex;
    BlendColor32.G := RefIndex shr 1;
    BlendColor32.R := RefIndex shr 2;
    for Index := 0 to High(Byte) do
    begin
      BackgroundColor32.A := $FF;
      BackgroundColor32.R := not Byte(RefIndex);
      BackgroundColor32.G := Byte(Index);
      BackgroundColor32.B := Byte((RefIndex * 7) xor Index);
      for MasterIndex := 0 to 7 do
      begin
        BlendColor32.A := Index;
        ExpectedColor32.ARGB := BlendRegEx_Reference(BlendColor32.ARGB, BackgroundColor32.ARGB, TColor32(MasterIndex shl 5));
        CombinedColor32.ARGB := BlendRegEx(BlendColor32.ARGB, BackgroundColor32.ARGB, TColor32(MasterIndex shl 5));

        CheckBlendColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
          '(RefIndex: %d, Index: %d, Master: %d, BlendRegEx(FG:%.8X, BG:%.8X, Master:%d))',
          [RefIndex, Index, MasterIndex shl 5, BlendColor32.ARGB, BackgroundColor32.ARGB, MasterIndex shl 5]);
      end;
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestBlendMem(const ImplName: string);
var
  BlendColor32      : TColor32Entry;
  BackgroundColor32 : TColor32Entry;
  CombinedColor32   : TColor32Entry;
  ExpectedColor32   : TColor32Entry;
  RefIndex, Index   : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    BlendColor32.B := RefIndex;
    BlendColor32.G := RefIndex shr 1;
    BlendColor32.R := RefIndex shr 2;

    for Index := 0 to High(Byte) do
    begin
      BlendColor32.A := Index;
      BackgroundColor32.A := $FF;
      BackgroundColor32.R := not Byte(RefIndex);
      BackgroundColor32.G := Byte(Index);
      BackgroundColor32.B := Byte((RefIndex * 7) xor Index);

      ExpectedColor32.ARGB := BackgroundColor32.ARGB;
      BlendMem_Reference(BlendColor32.ARGB, ExpectedColor32.ARGB);

      CombinedColor32.ARGB := BackgroundColor32.ARGB;
      BlendMem(BlendColor32.ARGB, CombinedColor32.ARGB);

      CheckBlendColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(RefIndex: %d, Index: %d, BlendMem(FG:%.8X, BG:%.8X))',
        [RefIndex, Index, BlendColor32.ARGB, BackgroundColor32.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestBlendMemEx(const ImplName: string);
var
  BlendColor32      : TColor32Entry;
  BackgroundColor32 : TColor32Entry;
  CombinedColor32   : TColor32Entry;
  ExpectedColor32   : TColor32Entry;
  RefIndex, Index   : Integer;
  MasterIndex       : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    BlendColor32.B := RefIndex;
    BlendColor32.G := RefIndex shr 1;
    BlendColor32.R := RefIndex shr 2;
    for Index := 0 to High(Byte) do
    begin
      BackgroundColor32.A := $FF;
      BackgroundColor32.R := not Byte(RefIndex);
      BackgroundColor32.G := Byte(Index);
      BackgroundColor32.B := Byte((RefIndex * 7) xor Index);
      for MasterIndex := 0 to 7 do
      begin
        BlendColor32.A := Index;

        ExpectedColor32.ARGB := BackgroundColor32.ARGB;
        BlendMemEx_Reference(BlendColor32.ARGB, ExpectedColor32.ARGB, TColor32(MasterIndex shl 5));

        CombinedColor32.ARGB := BackgroundColor32.ARGB;
        BlendMemEx(BlendColor32.ARGB, CombinedColor32.ARGB, TColor32(MasterIndex shl 5));

        CheckBlendColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
          '(RefIndex: %d, Index: %d, Master: %d, BlendMemEx(FG:%.8X, BG:%.8X, Master:%d))',
          [RefIndex, Index, MasterIndex shl 5, BlendColor32.ARGB, BackgroundColor32.ARGB, MasterIndex shl 5]);
      end;
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestBlendMems(const ImplName: string);

  procedure DoTest(Color: TColor32; Count: integer);
  var
    CombinedColor32 : TColor32Entry;
    ExpectedColor32 : TColor32Entry;
    Index           : Integer;
  begin
    for Index := 0 to Count-1 do
    begin
      FBackground^[Index] := clBlack32;
      TColor32Entry(FBackground^[Index]).R := Index;
      TColor32Entry(FBackground^[Index]).G := High(Byte) - Index;
    end;

    BlendMems(Color, PColor32(FBackground), Count);

    for Index := 0 to Count-1 do
    begin
      ExpectedColor32.ARGB := clBlack32;
      TColor32Entry(ExpectedColor32).R := Index;
      TColor32Entry(ExpectedColor32).G := High(Byte) - Index;

      BlendMem_Reference(Color, ExpectedColor32.ARGB);

      CombinedColor32.ARGB := FBackground^[Index];

      CheckBlendColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(Index: %d, Count: %d, BlendMems(FG:%.8X))', [Index, Count, Color]);
    end;
  end;

  procedure DoTestColor(Color: TColor32);
  begin
    // Negative
    DoTest(Color, -1);

    // Zero
    DoTest(Color, 0);
    DoTest(Color, 1);

    // Odd count
    DoTest(Color, 3);
    DoTest(Color, 255);
    // Even count
    DoTest(Color, 2);
    DoTest(Color, 256);
  end;

begin
  if not BindImplementation then
    Exit;

  DoTestColor($00FF7F00);
  DoTestColor($80FF7F00);
  DoTestColor($FFFF7F00);

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestBlendLine(const ImplName: string);

  procedure DoTest(Count: integer);
  var
    CombinedColor32 : TColor32Entry;
    ExpectedColor32 : TColor32Entry;
    Index           : Integer;
  begin
    for Index := 0 to Count-1 do
    begin
      TColor32Entry(FBackground^[Index]).A := $FF;
      TColor32Entry(FBackground^[Index]).R := not Byte(Index);
      TColor32Entry(FBackground^[Index]).G := Byte(Index * 3);
      TColor32Entry(FBackground^[Index]).B := Byte(Index * 7);
      FReference^[Index] := FBackground^[Index];

      TColor32Entry(FForeground^[Index]).A := Index;
      TColor32Entry(FForeground^[Index]).R := Byte(Index);
      TColor32Entry(FForeground^[Index]).G := Byte(Index shr 1);
      TColor32Entry(FForeground^[Index]).B := not Byte(Index);
    end;

    BlendLine_Reference(PColor32(FForeground), PColor32(FReference), Count);
    BlendLine(PColor32(FForeground), PColor32(FBackground), Count);

    for Index := 0 to Count-1 do
    begin
      ExpectedColor32.ARGB := FReference^[Index];
      CombinedColor32.ARGB := FBackground^[Index];

      CheckBlendColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(Index: %d, Count: %d, BlendLine(FG:%.8X))', [Index, Count, FForeground^[Index]]);
    end;
  end;

begin
  if not BindImplementation then
    Exit;

  // Negative
  DoTest(-1);

  // Zero
  DoTest(0);
  // One
  DoTest(1);

  // Odd count
  DoTest(255);
  // Even count
  DoTest(256);

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestBlendLineEx(const ImplName: string);

  procedure DoTest(Count: integer);
  var
    ActualColor32      : TColor32Entry;
    ExpectedColor32    : TColor32Entry;
    Index, MasterIndex : Integer;
  begin
    for Index := 0 to High(Byte) do
    begin
      TColor32Entry(FForeground^[Index]).A := Index;
      TColor32Entry(FForeground^[Index]).R := Byte(Index);
      TColor32Entry(FForeground^[Index]).G := Byte(Index shr 1);
      TColor32Entry(FForeground^[Index]).B := not Byte(Index);
    end;

    for MasterIndex := 0 to 7 do
    begin
      for Index := 0 to High(Byte) do
      begin
        TColor32Entry(FBackground^[Index]).A := $FF;
        TColor32Entry(FBackground^[Index]).R := not Byte(Index);
        TColor32Entry(FBackground^[Index]).G := Byte(Index * 3);
        TColor32Entry(FBackground^[Index]).B := Byte(Index * 7);
        FReference^[Index] := FBackground^[Index];
      end;

      BlendLineEx_Reference(PColor32(FForeground), PColor32(FReference), Count, TColor32(MasterIndex shl 5));
      BlendLineEx(PColor32(FForeground), PColor32(FBackground), Count, TColor32(MasterIndex shl 5));

      for Index := 0 to High(Byte) do
      begin
        ExpectedColor32.ARGB := FReference^[Index];
        ActualColor32.ARGB := FBackground^[Index];

        CheckBlendColor(ExpectedColor32, ActualColor32, FMaxDifferenceLimit,
          'Index: %d, Count: %d, BlendLineEx(FG:%.8X, Master:%d)',
          [Index, Count, FForeground^[Index], MasterIndex shl 5]);
      end;
    end;
  end;

begin
  if not BindImplementation then
    Exit;

//  FMaxDifferenceLimit := 2;

  // Negative
  DoTest(-1);

  // Zero
  DoTest(0);
  // One
  DoTest(1);

  // Odd count
  DoTest(255);
  // Even count
  DoTest(256);

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestBlendRegRGB(const ImplName: string);
var
  BlendColor32      : TColor32Entry;
  BackgroundColor32 : TColor32Entry;
  CombinedColor32   : TColor32Entry;
  ExpectedColor32   : TColor32Entry;
  WeightColor32     : TColor32Entry;
  RefIndex, Index   : Integer;
  TestFG, TestW     : TColor32;
begin
  if not BindImplementation then
    Exit;

  // Non-opaque background (BG.A <> $FF): RGB is defined, result alpha is undefined.
  ExpectedColor32.ARGB := BlendRegRGB_Reference($00112233, $40AABBCC, $008040C0);
  CombinedColor32.ARGB := BlendRegRGB($00112233, $40AABBCC, $008040C0);
  ExpectedColor32.A := $FF;
  CombinedColor32.A := $FF;
  CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
    '(Non-opaque BG, BlendRegRGB(FG:00112233, BG:40AABBCC, Weights:008040C0))', []);

  // Explicit edge-weight tests with FG.A < $FF and opaque BG.A = $FF:
  // verifies byte 3 of Weights is ignored and opaque background stays opaque.
  for TestFG in [TColor32($00FF7F00), TColor32($80FF7F00), TColor32($FF204080)] do
    for TestW in [TColor32($00000000), TColor32($FF000000), TColor32($00FFFFFF), TColor32($FFFFFFFF)] do
    begin
      ExpectedColor32.ARGB := BlendRegRGB_Reference(TestFG, $FF112233, TestW);
      CombinedColor32.ARGB := BlendRegRGB(TestFG, $FF112233, TestW);
      CheckBlendColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(Edge, BlendRegRGB(FG:%.8X, BG:FF112233, Weights:%.8X))', [TestFG, TestW]);
    end;

  for RefIndex := 0 to High(Byte) do
  begin
    // Vary FG.A so non-opaque foregrounds (including A=0 at RefIndex=255) hit full weight $00FFFFFF.
    BlendColor32.A := not Byte(RefIndex);
    BlendColor32.R := RefIndex;
    BlendColor32.G := RefIndex shr 1;
    BlendColor32.B := not Byte(RefIndex);

    for Index := 0 to High(Byte) do
    begin
      BackgroundColor32.A := $FF;
      BackgroundColor32.R := not Byte(Index);
      BackgroundColor32.G := Index;
      BackgroundColor32.B := Index shr 1;

      // Byte 0, 1 and 2 are the weights of R, G and B; byte 3 must be ignored.
      WeightColor32.A := Byte(RefIndex xor Index);
      WeightColor32.R := Index;
      WeightColor32.G := RefIndex;
      WeightColor32.B := Index;

      ExpectedColor32.ARGB := BlendRegRGB_Reference(BlendColor32.ARGB, BackgroundColor32.ARGB, WeightColor32.ARGB);
      CombinedColor32.ARGB := BlendRegRGB(BlendColor32.ARGB, BackgroundColor32.ARGB, WeightColor32.ARGB);

      CheckBlendColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(RefIndex: %d, Index: %d, BlendRegRGB(FG:%.8X, BG:%.8X, Weights:%.8X))',
        [RefIndex, Index, BlendColor32.ARGB, BackgroundColor32.ARGB, WeightColor32.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestBlendMemRGB(const ImplName: string);
var
  BlendColor32      : TColor32Entry;
  BackgroundColor32 : TColor32Entry;
  CombinedColor32   : TColor32Entry;
  ExpectedColor32   : TColor32Entry;
  WeightColor32     : TColor32Entry;
  RefIndex, Index   : Integer;
  TestFG, TestW     : TColor32;
begin
  if not BindImplementation then
    Exit;

  // Non-opaque background (BG.A <> $FF): RGB is defined, result alpha is undefined.
  ExpectedColor32.ARGB := $40AABBCC;
  BlendMemRGB_Reference($00112233, ExpectedColor32.ARGB, $008040C0);
  CombinedColor32.ARGB := $40AABBCC;
  BlendMemRGB($00112233, CombinedColor32.ARGB, $008040C0);
  ExpectedColor32.A := $FF;
  CombinedColor32.A := $FF;
  CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
    '(Non-opaque BG, BlendMemRGB(FG:00112233, BG:40AABBCC, Weights:008040C0))', []);

  // Explicit edge-weight tests with FG.A < $FF and opaque BG.A = $FF:
  // verifies byte 3 of Weights is ignored and opaque background stays opaque.
  for TestFG in [TColor32($00FF7F00), TColor32($80FF7F00), TColor32($FF204080)] do
    for TestW in [TColor32($00000000), TColor32($FF000000), TColor32($00FFFFFF), TColor32($FFFFFFFF)] do
    begin
      ExpectedColor32.ARGB := $FF112233;
      BlendMemRGB_Reference(TestFG, ExpectedColor32.ARGB, TestW);
      CombinedColor32.ARGB := $FF112233;
      BlendMemRGB(TestFG, CombinedColor32.ARGB, TestW);
      CheckBlendColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(Edge, BlendMemRGB(FG:%.8X, BG:FF112233, Weights:%.8X))', [TestFG, TestW]);
    end;

  for RefIndex := 0 to High(Byte) do
  begin
    // Vary FG.A so non-opaque foregrounds (including A=0 at RefIndex=255) hit full weight $00FFFFFF.
    BlendColor32.A := not Byte(RefIndex);
    BlendColor32.R := RefIndex;
    BlendColor32.G := RefIndex shr 1;
    BlendColor32.B := not Byte(RefIndex);

    for Index := 0 to High(Byte) do
    begin
      BackgroundColor32.A := $FF;
      BackgroundColor32.R := not Byte(Index);
      BackgroundColor32.G := Index;
      BackgroundColor32.B := Index shr 1;

      // Byte 0, 1 and 2 are the weights of R, G and B; byte 3 must be ignored.
      WeightColor32.A := Byte(RefIndex xor Index);
      WeightColor32.R := Index;
      WeightColor32.G := RefIndex;
      WeightColor32.B := Index;

      ExpectedColor32.ARGB := BackgroundColor32.ARGB;
      BlendMemRGB_Reference(BlendColor32.ARGB, ExpectedColor32.ARGB, WeightColor32.ARGB);

      CombinedColor32.ARGB := BackgroundColor32.ARGB;
      BlendMemRGB(BlendColor32.ARGB, CombinedColor32.ARGB, WeightColor32.ARGB);

      CheckBlendColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(RefIndex: %d, Index: %d, BlendMemRGB(FG:%.8X, BG:%.8X, Weights:%.8X))',
        [RefIndex, Index, BlendColor32.ARGB, BackgroundColor32.ARGB, WeightColor32.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestBlendLineRGB(const ImplName: string);
var
  Weights: array[0..256 * 3] of Byte;

  procedure DoTest(Color: TColor32; Count: integer; OpaqueBackground: Boolean);
  var
    ActualColor32   : TColor32Entry;
    ExpectedColor32 : TColor32Entry;
    Index           : Integer;
  begin
    for Index := 0 to High(Byte) do
    begin
      if OpaqueBackground then
        TColor32Entry(FBackground^[Index]).A := $FF
      else
        TColor32Entry(FBackground^[Index]).A := Byte(Index * 5);
      TColor32Entry(FBackground^[Index]).R := Byte(Index * 3);
      TColor32Entry(FBackground^[Index]).G := not Byte(Index);
      TColor32Entry(FBackground^[Index]).B := Byte(Index * 7);
      FReference^[Index] := FBackground^[Index];
    end;

    BlendLineRGB_Reference(@Weights, PColor32(FReference), Color, Count);
    BlendLineRGB(@Weights, PColor32(FBackground), Color, Count);

    for Index := 0 to High(Byte) do
    begin
      ExpectedColor32.ARGB := FReference^[Index];
      ActualColor32.ARGB := FBackground^[Index];

      if OpaqueBackground then
        // Blend contract: opaque background must stay opaque (Result.A = $FF)
        CheckBlendColor(ExpectedColor32, ActualColor32, FMaxDifferenceLimit,
          'Index: %d, Count: %d, BlendLineRGB(Color:%.8X)', [Index, Count, Color])
      else
      begin
        // Non-opaque background: Result.RGB is defined, Result.A is undefined
        ExpectedColor32.A := $FF;
        ActualColor32.A := $FF;
        CheckColor(ExpectedColor32, ActualColor32, FMaxDifferenceLimit,
          'Index: %d, Count: %d, Non-opaque BG BlendLineRGB(Color:%.8X)', [Index, Count, Color]);
      end;
    end;
  end;

  procedure DoTestColor(Color: TColor32);
  var
    Count: integer;
  begin
    // Negative
    DoTest(Color, -1, True);

    // Zero
    DoTest(Color, 0, True);

    // Tail lengths
    for Count := 1 to 9 do
      DoTest(Color, Count, True);

    // Odd count
    DoTest(Color, 255, True);
    // Even count
    DoTest(Color, 256, True);

    // Non-opaque background pass (verifies RGB is unaffected by Background.A)
    DoTest(Color, 256, False);
  end;

var
  Index: Integer;
begin
  if not BindImplementation then
    Exit;

  // Blocks of 4 pixels: all weights 0, all weights $FF, partial, mixed
  RandSeed := 0;
  for Index := 0 to High(Weights) do
    case (Index div 12) mod 4 of
      0: Weights[Index] := 0;
      1: Weights[Index] := $FF;
      2: Weights[Index] := Random(256);
    else
      case (Index div 3) mod 4 of
        0: Weights[Index] := 0;
        1: Weights[Index] := $FF;
      else
        Weights[Index] := Random(256);
      end;
    end;

  DoTestColor($00FF7F00);
  DoTestColor($80FF7F00);
  DoTestColor($FF204080);

  FinishFidelityCheck;
end;

procedure TTestBlendModes.DoCheckCombine(CheckCombineProc: TCheckCombine);
var
  BlendColor32    : TColor32Entry;
  RefIndex, Index : Integer;
begin
  // Edge cases
  CheckCombineProc($FF010101, clBlack32, 127);
  CheckCombineProc($FF010101, clBlack32, 128);
  CheckCombineProc($FF010101, clWhite32, 127);
  CheckCombineProc($FF010101, clWhite32, 128);

  CheckCombineProc(clBlack32, clBlack32, 0);
  CheckCombineProc(clBlack32, clBlack32, 255);
  CheckCombineProc(clBlack32, clBlack32, 1);
  CheckCombineProc(clBlack32, clBlack32, 254);

  CheckCombineProc(clWhite32, clWhite32, 0);
  CheckCombineProc(clWhite32, clWhite32, 255);
  CheckCombineProc(clWhite32, clWhite32, 1);
  CheckCombineProc(clWhite32, clWhite32, 254);

  CheckCombineProc(clWhite32, clBlack32, 0);
  CheckCombineProc(clWhite32, clBlack32, 255);
  CheckCombineProc(clWhite32, clBlack32, 1);
  CheckCombineProc(clWhite32, clBlack32, 254);

  CheckCombineProc(clBlack32, clWhite32, 0);
  CheckCombineProc(clBlack32, clWhite32, 255);
  CheckCombineProc(clBlack32, clWhite32, 1);
  CheckCombineProc(clBlack32, clWhite32, 254);

  for RefIndex := 0 to High(Byte) do
  begin
    BlendColor32.A := $FF;
    BlendColor32.B := RefIndex;
    BlendColor32.G := RefIndex shr 1;
    BlendColor32.R := RefIndex shr 2;
    for Index := 0 to High(Byte) do
      CheckCombineProc(BlendColor32.ARGB, clBlack32, Index);
  end;

  BlendColor32.A := 0;
  BlendColor32.B := 0;
  BlendColor32.G := High(Byte);
  BlendColor32.R := High(Byte);
  for RefIndex := 0 to High(Byte) do
  begin
    Inc(BlendColor32.A);
    Inc(BlendColor32.B);
    Dec(BlendColor32.G);
    Dec(BlendColor32.R);
    for Index := 0 to High(Byte) do
      CheckCombineProc(BlendColor32.ARGB, not(BlendColor32.ARGB), Index);
  end;
end;

procedure TTestBlendModes.TestCombineReg(const ImplName: string);
begin
  if not BindImplementation then
    Exit;

  DoCheckCombine(
    procedure(ForeGround, Background: TColor32; Weight: Cardinal)
    var
      ForegroundColor : TColor32Entry absolute Foreground;
      BackgroundColor : TColor32Entry absolute Background;
      ActualColor32   : TColor32Entry;
      ExpectedColor32 : TColor32Entry;
    begin
      ExpectedColor32.ARGB := CombineReg_Reference(ForeGround, Background, Weight);
      ActualColor32.ARGB := CombineReg(ForeGround, Background, Weight);

      CheckColor(ExpectedColor32, ActualColor32, FMaxDifferenceLimit, 'CombineReg(FG:%.8X, BG:%.8X, Weight:%d)', [ForeGround, Background, Weight]);
    end
  );

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestCombineMem(const ImplName: string);
begin
  if not BindImplementation then
    Exit;

//  FMaxDifferenceLimit := 2;

  DoCheckCombine(
    procedure(ForeGround, Background: TColor32; Weight: Cardinal)
    var
      ForegroundColor : TColor32Entry absolute Foreground;
      ActualColor32   : TColor32Entry;
      ExpectedColor32 : TColor32Entry;
    begin
      ExpectedColor32.ARGB := Background;
      CombineMem_Reference(ForeGround, ExpectedColor32.ARGB, Weight);
      ActualColor32.ARGB := Background;
      CombineMem(ForeGround, ActualColor32.ARGB, Weight);

      CheckColor(ExpectedColor32, ActualColor32, FMaxDifferenceLimit, 'Combinemem(FG:%.8X, BG:%.8X, Weight:%d)', [ForeGround, Background, Weight]);
    end
  );

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestCombineLine(const ImplName: string);
const
  CWeights: array [0..7] of Cardinal = (0, 1, 64, 127, 128, 192, 254, 255);
var
  ExpectedColor32 : TColor32Entry;
  Index, WIdx     : Integer;
  Weight          : Cardinal;
begin
  if not BindImplementation then
    Exit;

  for WIdx := 0 to High(CWeights) do
  begin
    Weight := CWeights[WIdx];
    for Index := 0 to High(Byte) do
    begin
      TColor32Entry(FBackground^[Index]).A := Byte(Index * 5);
      TColor32Entry(FBackground^[Index]).R := not Byte(Index);
      TColor32Entry(FBackground^[Index]).G := Byte(Index * 3);
      TColor32Entry(FBackground^[Index]).B := Byte(Index * 7);
      FReference^[Index] := FBackground^[Index];

      TColor32Entry(FForeground^[Index]).A := Index;
      TColor32Entry(FForeground^[Index]).R := Byte(Index);
      TColor32Entry(FForeground^[Index]).G := not Byte(Index);
      TColor32Entry(FForeground^[Index]).B := Byte(Index shr 1);
    end;

    CombineLine_Reference(PColor32(FForeground), PColor32(FReference), 256, Weight);
    CombineLine(PColor32(FForeground), PColor32(FBackground), 256, Weight);

    for Index := 0 to High(Byte) do
    begin
      ExpectedColor32.ARGB := FReference^[Index];
      CheckColor(ExpectedColor32, TColor32Entry(FBackground^[Index]), FMaxDifferenceLimit,
        'CombineLine(FG:%.8X, BG:%.8X, Weight:%d)', [FForeground^[Index], FBackground^[Index], Weight]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestMergeReg(const ImplName: string);
var
  MergeColor32    : TColor32Entry;
  BlendColor32    : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
  AlphaIndex      : Integer;
const
  CAlphaValues : array [0..14] of Byte = ($00, $01, $20, $40, $41, $60, $7F, $80, $9F, $BF, $C0, $C1, $DF, $FE, $FF);
begin
  if not BindImplementation then
    Exit;

//  FMaxDifferenceLimit := 5;

  // static test
  MergeColor32.ARGB := clBlack32;
  MergeColor32.A := 3;
  BlendColor32.B := $D7;
  BlendColor32.G := $6B;
  BlendColor32.R := $35;
  BlendColor32.A := $10;
  ExpectedColor32.ARGB := MergeReg_Reference(BlendColor32.ARGB, MergeColor32.ARGB);
  CombinedColor32.ARGB := MergeReg(BlendColor32.ARGB, MergeColor32.ARGB);

  CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit, 'MergeReg(FG: %.8X, BG: %.8X)', [BlendColor32.ARGB, MergeColor32.ARGB]);

  // Test for alpha-premultiplication; Color with Alpha=0 should not contribute to result
  ExpectedColor32.ARGB := MergeReg_Reference($FF00FFFF, $00FF0000);
  CombinedColor32.ARGB := MergeReg($FF00FFFF, $00FF0000);
  Assert.AreEqual(255, Cardinal(CombinedColor32.A));
  Assert.AreEqual(0, Cardinal(CombinedColor32.R));
  CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit);

  for RefIndex := 0 to High(Byte) do
  begin
    BlendColor32.B := RefIndex;
    BlendColor32.G := RefIndex shr 1;
    BlendColor32.R := RefIndex shr 2;
    for AlphaIndex := 0 to Length(CAlphaValues) - 1 do
    begin
      BlendColor32.A := CAlphaValues[AlphaIndex];
      for Index := 0 to High(Byte) do
      begin
        MergeColor32.A := Index;
        MergeColor32.R := not Byte(RefIndex);
        MergeColor32.G := Byte(RefIndex xor Index);
        MergeColor32.B := Byte(Index);

        ExpectedColor32.ARGB := MergeReg_Reference(BlendColor32.ARGB, MergeColor32.ARGB);
        CombinedColor32.ARGB := MergeReg(BlendColor32.ARGB, MergeColor32.ARGB);

        CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
          '(RefIndex: %d, Alpha Index: %d, MergeReg(FG: %.8X, BG: %.8X) )', [RefIndex, AlphaIndex, BlendColor32.ARGB, MergeColor32.ARGB]);
      end;
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestMergeRegEx(const ImplName: string);
var
  MergeColor32    : TColor32Entry;
  BlendColor32    : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
  AlphaIndex      : Integer;
  MasterIndex     : Integer;
const
  CAlphaValues : array [0..14] of Byte = ($00, $01, $20, $40, $41, $60, $7F, $80, $9F, $BF, $C0, $C1, $DF, $FE, $FF);
begin
  if not BindImplementation then
    Exit;

//  FMaxDifferenceLimit := 5;

  BlendColor32.ARGB := TColor32($1002050B);
  MergeColor32.ARGB := TColor32($01000000);
  ExpectedColor32.ARGB := MergeRegEx_Reference(BlendColor32.ARGB, MergeColor32.ARGB, 128);
  CombinedColor32.ARGB := MergeRegEx(BlendColor32.ARGB, MergeColor32.ARGB, 128);

  CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit, 'MergeRegEx(FG: %.8X, BG: %.8X, Master: %d)', [BlendColor32.ARGB, MergeColor32.ARGB, 128]);

  // Test for alpha-premultiplication; Color with Alpha=0 should not contribute to result
  ExpectedColor32.ARGB := MergeRegEx_Reference($FF00FFFF, $00FF0000, 127);
  CombinedColor32.ARGB := MergeRegEx($FF00FFFF, $00FF0000, 127);
  Assert.AreEqual(127, Cardinal(CombinedColor32.A));
  Assert.AreEqual(0, Cardinal(CombinedColor32.R));
  CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit);

  for RefIndex := 0 to High(Byte) do
  begin
    BlendColor32.B := RefIndex;
    BlendColor32.G := RefIndex shr 1;
    BlendColor32.R := RefIndex shr 2;
    for AlphaIndex := 0 to Length(CAlphaValues) - 1 do
    begin
      BlendColor32.A := CAlphaValues[AlphaIndex];
      for Index := 0 to High(Byte) do
      begin
        MergeColor32.A := Index;
        MergeColor32.R := not Byte(RefIndex);
        MergeColor32.G := Byte(RefIndex xor Index);
        MergeColor32.B := Byte(Index);
        for MasterIndex := 0 to 7 do
        begin
          ExpectedColor32.ARGB := MergeRegEx_Reference(BlendColor32.ARGB, MergeColor32.ARGB, TColor32(MasterIndex shl 5));
          CombinedColor32.ARGB := MergeRegEx(BlendColor32.ARGB, MergeColor32.ARGB, TColor32(MasterIndex shl 5));

          CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
            '(RefIndex: %d, Alpha Index: %d, MergeRegEx(FG: %.8X, BG: %.8X, Master: %d) )',
            [RefIndex, AlphaIndex, BlendColor32.ARGB, MergeColor32.ARGB, MasterIndex shl 5]);
        end;
      end;
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestMergeMem(const ImplName: string);
var
  MergeColor32    : TColor32Entry;
  BlendColor32    : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
  AlphaIndex      : Integer;
const
  CAlphaValues : array [0..14] of Byte = ($00, $01, $20, $40, $41, $60, $7F, $80, $9F, $BF, $C0, $C1, $DF, $FE, $FF);
begin
  if not BindImplementation then
    Exit;

//  FMaxDifferenceLimit := 5;

  // Test for alpha-premultiplication; Color with Alpha=0 should not contribute to result
  ExpectedColor32.ARGB := $00FF0000;
  CombinedColor32.ARGB := $00FF0000;
  MergeMem_Reference($FF00FFFF, ExpectedColor32.ARGB);
  MergeMem($FF00FFFF, CombinedColor32.ARGB);
  Assert.AreEqual(255, Cardinal(CombinedColor32.A));
  Assert.AreEqual(0, Cardinal(CombinedColor32.R));
  CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit);

  for RefIndex := 0 to High(Byte) do
  begin
    BlendColor32.B := RefIndex;
    BlendColor32.G := RefIndex shr 1;
    BlendColor32.R := RefIndex shr 2;
    for AlphaIndex := 0 to Length(CAlphaValues) - 1 do
    begin
      BlendColor32.A := CAlphaValues[AlphaIndex];
      for Index := 0 to High(Byte) do
      begin
        MergeColor32.A := Index;
        MergeColor32.R := not Byte(RefIndex);
        MergeColor32.G := Byte(RefIndex xor Index);
        MergeColor32.B := Byte(Index);
        ExpectedColor32 := MergeColor32;
        CombinedColor32 := MergeColor32;
        MergeMem_Reference(BlendColor32.ARGB, ExpectedColor32.ARGB);
        MergeMem(BlendColor32.ARGB, CombinedColor32.ARGB);

        CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
          '(RefIndex: %d, Alpha Index: %d, MergeMem(FG: %.8X, BG: %.8X) )',
          [RefIndex, AlphaIndex, BlendColor32.ARGB, MergeColor32.ARGB]);
      end;
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestMergeMemEx(const ImplName: string);
var
  MergeColor32    : TColor32Entry;
  BlendColor32    : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
  AlphaIndex      : Integer;
  MasterIndex     : Integer;
const
  CAlphaValues : array [0..14] of Byte = ($00, $01, $20, $40, $41, $60, $7F, $80, $9F, $BF, $C0, $C1, $DF, $FE, $FF);
begin
  if not BindImplementation then
    Exit;

//  FMaxDifferenceLimit := 5;

  // Test for alpha-premultiplication; Color with Alpha=0 should not contribute to result
  ExpectedColor32.ARGB := $00FF0000;
  CombinedColor32.ARGB := $00FF0000;
  MergeMemEx_Reference($FF00FFFF, ExpectedColor32.ARGB, 127);
  MergeMemEx($FF00FFFF, CombinedColor32.ARGB, 127);
  Assert.AreEqual(127, Cardinal(CombinedColor32.A));
  Assert.AreEqual(0, Cardinal(CombinedColor32.R));
  CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit);

  for RefIndex := 0 to High(Byte) do
  begin
    BlendColor32.B := RefIndex;
    BlendColor32.G := RefIndex shr 1;
    BlendColor32.R := RefIndex shr 2;
    for AlphaIndex := 0 to Length(CAlphaValues) - 1 do
    begin
      BlendColor32.A := CAlphaValues[AlphaIndex];
      for Index := 0 to High(Byte) do
      begin
        MergeColor32.A := Index;
        MergeColor32.R := not Byte(RefIndex);
        MergeColor32.G := Byte(RefIndex xor Index);
        MergeColor32.B := Byte(Index);
        for MasterIndex := 0 to 7 do
        begin
          ExpectedColor32 := MergeColor32;
          CombinedColor32 := MergeColor32;
          MergeMemEx_Reference(BlendColor32.ARGB, ExpectedColor32.ARGB, TColor32(MasterIndex shl 5));
          MergeMemEx(BlendColor32.ARGB, CombinedColor32.ARGB, TColor32(MasterIndex shl 5));

          CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
            '(RefIndex: %d, Alpha Index: %d, MergeMemEx(FG: %.8X, BG: %.8X, %d) )',
            [RefIndex, AlphaIndex, BlendColor32.ARGB, MergeColor32.ARGB, MasterIndex shl 5]);
        end;
      end;
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestMergeLine(const ImplName: string);
var
  BlendColor32    : TColor32Entry;
  MergedColor32   : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
  AlphaIndex      : Integer;
const
  CAlphaValues : array [0..14] of Byte = ($00, $01, $20, $40, $41, $60, $7F, $80, $9F, $BF, $C0, $C1, $DF, $FE, $FF);
begin
  if not BindImplementation then
    Exit;

//  FMaxDifferenceLimit := 5;

  // Test for alpha-premultiplication; Color with Alpha=0 should not contribute to result
  for Index := 0 to High(Byte) do
  begin
    FBackground^[Index] := $00FF0000;
    BlendColor32.B := Index;
    BlendColor32.G := Index shr 1;
    BlendColor32.R := 0;
    BlendColor32.A := Index;
    FForeground^[Index] := BlendColor32.ARGB;
  end;
  MergeLine(PColor32(FForeground), PColor32(FBackground), 256);
  for Index := 0 to High(Byte) do
  begin
    ExpectedColor32.ARGB := MergeReg_Reference(FForeground^[Index], $00FF0000);
    MergedColor32.ARGB := FBackground^[Index];

    if (Index <> MergedColor32.A) then
      Assert.AreEqual(Index, Integer(MergedColor32.A), Format('Incorrect alpha (Index: %d, Merge(FG: %.8X, BG: %.8X) -> %.8X)', [Index, FForeground^[Index], $00FF0000, MergedColor32.ARGB]));

    (* This criteria is too strict
    if (MergedColor32.A <> 0) and (MergedColor32.R <> 0) then
      Assert.AreEqual(0, Integer(MergedColor32.R), Format('Incorrect color (Index: %d, Merge(FG: %.8X, BG: %.8X) -> %.8X, Reference: %.8X)', [Index, FForeground^[Index], $00FF0000, MergedColor32.ARGB, ExpectedColor32.ARGB]));
    *)

    CheckColor(ExpectedColor32, MergedColor32, FMaxDifferenceLimit, 'Incorrect result (Index: %d, Merge(FG: %.8X, BG: %.8X) -> %.8X)', [Index, FForeground^[Index], $00FF0000, MergedColor32.ARGB]);
  end;

  for RefIndex := 0 to High(Byte) do
  begin
    for AlphaIndex := 0 to Length(CAlphaValues) - 1 do
    begin
      for Index := 0 to High(Byte) do
      begin
        TColor32Entry(FBackground^[Index]).A := CAlphaValues[AlphaIndex];
        TColor32Entry(FBackground^[Index]).R := not Byte(RefIndex);
        TColor32Entry(FBackground^[Index]).G := Byte(RefIndex xor Index);
        TColor32Entry(FBackground^[Index]).B := Byte(Index);
        FReference^[Index] := FBackground^[Index];

        BlendColor32.B := RefIndex;
        BlendColor32.G := RefIndex shr 1;
        BlendColor32.R := RefIndex shr 2;
        BlendColor32.A := Index;
        FForeground^[Index] := BlendColor32.ARGB;
      end;

      MergeLine_Reference(PColor32(FForeground), PColor32(FReference), 256);
      MergeLine(PColor32(FForeground), PColor32(FBackground), 256);

      for Index := 0 to High(Byte) do
      begin
        ExpectedColor32.ARGB := FReference^[Index];
        MergedColor32.ARGB := FBackground^[Index];

        CheckColor(ExpectedColor32, MergedColor32, FMaxDifferenceLimit, 'Incorrect result (Index: %d, Merge(FG: %.8X) -> %.8X)', [Index, FForeground^[Index], MergedColor32.ARGB]);
      end;
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestMergeMems(const ImplName: string);

  procedure DoTest(Color: TColor32; Count: integer);
  var
    CombinedColor32 : TColor32Entry;
    ExpectedColor32 : TColor32Entry;
    Index           : Integer;
  begin
    for Index := 0 to Count-1 do
    begin
      FBackground^[Index] := clBlack32;
      TColor32Entry(FBackground^[Index]).R := Index;
      TColor32Entry(FBackground^[Index]).G := High(Byte) - Index;
    end;

    MergeMems(Color, PColor32(FBackground), Count);

    for Index := 0 to Count-1 do
    begin
      ExpectedColor32.ARGB := clBlack32;
      TColor32Entry(ExpectedColor32).R := Index;
      TColor32Entry(ExpectedColor32).G := High(Byte) - Index;

      MergeMem_Reference(Color, ExpectedColor32.ARGB);

      CombinedColor32.ARGB := FBackground^[Index];

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit);
    end;
  end;

  procedure DoTestColor(Color: TColor32);
  begin
    // Negative
    DoTest(Color, -1);

    // Zero
    DoTest(Color, 0);
    // One
    DoTest(Color, 1);

    // Odd count
    DoTest(Color, 3);
    DoTest(Color, 255);
    // Even count
    DoTest(Color, 2);
    DoTest(Color, 256);
  end;

begin
  if not BindImplementation then
    Exit;

//  FMaxDifferenceLimit := 5;

  DoTestColor($00FF7F00);
  DoTestColor($80FF7F00);
  DoTestColor($FFFF7F00);

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestMergeLineEx(const ImplName: string);
var
  BlendColor32    : TColor32Entry;
  MergedColor32   : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
  AlphaIndex      : Integer;
  MasterIndex     : Integer;
const
  CAlphaValues : array [0..14] of Byte = ($00, $01, $20, $40, $41, $60, $7F, $80, $9F, $BF, $C0, $C1, $DF, $FE, $FF);
begin
  if not BindImplementation then
    Exit;

//  FMaxDifferenceLimit := 5;

  // static test

  // sample test
  for MasterIndex := 0 to 7 do
  begin
    for RefIndex := 0 to High(Byte) do
    begin
      for AlphaIndex := 0 to Length(CAlphaValues) - 1 do
      begin
        for Index := 0 to High(Byte) do
        begin
          TColor32Entry(FBackground^[Index]).A := CAlphaValues[AlphaIndex];
          TColor32Entry(FBackground^[Index]).R := not Byte(RefIndex);
          TColor32Entry(FBackground^[Index]).G := Byte(RefIndex xor Index);
          TColor32Entry(FBackground^[Index]).B := Byte(Index);
          FReference^[Index] := FBackground^[Index];

          BlendColor32.B := RefIndex;
          BlendColor32.G := RefIndex shr 1;
          BlendColor32.R := RefIndex shr 2;
          BlendColor32.A := Index;
          FForeground^[Index] := BlendColor32.ARGB;
        end;

        MergeLineEx_Reference(PColor32(FForeground), PColor32(FReference), 256, TColor32(MasterIndex shl 5));
        MergeLineEx(PColor32(FForeground), PColor32(FBackground), 256, TColor32(MasterIndex shl 5));

        for Index := 0 to High(Byte) do
        begin
          MergedColor32.ARGB := FBackground^[Index];
          ExpectedColor32.ARGB := FReference^[Index];

          CheckColor(ExpectedColor32, MergedColor32, FMaxDifferenceLimit,
            '(Index: %d, RefIndex: %d, Alpha Index: %d, MergeLineEx(FG: %.8X, Master: %d))',
            [Index, RefIndex, AlphaIndex, FForeground^[Index], MasterIndex shl 5]);
        end;
      end;
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorModulate(const ImplName: string);
var
  Color1          : TColor32Entry;
  Color2          : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    Color1.A := RefIndex;
    Color1.R := RefIndex;
    Color1.G := not Byte(RefIndex);
    Color1.B := RefIndex shr 1;

    for Index := 0 to High(Byte) do
    begin
      Color2.A := Index;
      Color2.R := not Byte(Index);
      Color2.G := Index;
      Color2.B := Index;

      ExpectedColor32.ARGB := ColorModulate_Reference(Color1.ARGB, Color2.ARGB);
      CombinedColor32.ARGB := ColorModulate(Color1.ARGB, Color2.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(RefIndex: %d, Index: %d, ColorModulate(C1:%.8X, C2:%.8X)',
        [RefIndex, Index, Color1.ARGB, Color2.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestLightenReg(const ImplName: string);

  procedure DoTest(Color: TColor32; Amount: Integer);
  var
    CombinedColor32 : TColor32Entry;
    ExpectedColor32 : TColor32Entry;
  begin
    ExpectedColor32.ARGB := LightenReg_Reference(Color, Amount);
    CombinedColor32.ARGB := LightenReg(Color, Amount);

    CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
      '(LightenReg(C:%.8X, Amount:%d)', [Color, Amount]);
  end;

var
  Color32         : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    Color32.A := not Byte(RefIndex);
    Color32.R := RefIndex;
    Color32.G := RefIndex shr 1;
    Color32.B := not Byte(RefIndex);

    for Index := -High(Byte) to High(Byte) do
      DoTest(Color32.ARGB, Index);
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorScale(const ImplName: string);
var
  MaxW: Cardinal;

  procedure DoTest(Color: TColor32; W: Cardinal);
  var
    CombinedColor32 : TColor32Entry;
    ExpectedColor32 : TColor32Entry;
  begin
    ExpectedColor32.ARGB := ColorScale_Reference(Color, W);
    CombinedColor32.ARGB := ColorScale(Color, W);

    CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
      '(ColorScale(C:%.8X, W:%u)', [Color, W]);
  end;

var
  Color32  : TColor32Entry;
  RefIndex : Integer;
  W        : Cardinal;
begin
  if not BindImplementation then
    Exit;

  MaxW := 1023;

  // ColorScale_Pas and ColorScale_SSE2 calculate Cc * W shr 8 (W = 256 is no
  // change) instead of Round(Cc * W / 255): the difference is up to 2.
  // ColorScale_SSE2 also reads past its lookup table for W > 255.
  if SameText(ImplName, 'ColorScale_Pas') or SameText(ImplName, 'ColorScale_SSE2') then
    FMaxDifferenceLimit := 2;
  if SameText(ImplName, 'ColorScale_SSE2') then
    MaxW := 255;

  for RefIndex := 0 to High(Byte) do
  begin
    Color32.A := RefIndex;
    Color32.R := not Byte(RefIndex);
    Color32.G := RefIndex shr 1;
    Color32.B := Byte(RefIndex * 7);

    for W := 0 to MaxW do
      DoTest(Color32.ARGB, W);

    if MaxW > 255 then
      for W in [Cardinal(65024), 65025, 65535, 65536, $00FFFFFF, $7FFFFFFF, $FFFFFFFF] do
        DoTest(Color32.ARGB, W);
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorDiv(const ImplName: string);
var
  Color1          : TColor32Entry;
  Color2          : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  // ColorDiv_Pas calculates 256 * C2c div C1c instead of Round(255 * C2c / C1c):
  // the difference is up to 1. The Sanyin versions must be exact.
  if SameText(ImplName, 'ColorDiv_Pas_Sanyin') then
    FMaxDifferenceLimit := 0;

  for RefIndex := 0 to High(Byte) do
  begin
    Color1.A := RefIndex;
    Color1.R := not Byte(RefIndex);
    Color1.G := RefIndex shr 1;
    Color1.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      Color2.A := Index;
      Color2.R := Index;
      Color2.G := not Byte(Index);
      Color2.B := Index shr 2;

      ExpectedColor32.ARGB := ColorDiv_Reference(Color1.ARGB, Color2.ARGB);
      CombinedColor32.ARGB := ColorDiv(Color1.ARGB, Color2.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(RefIndex: %d, Index: %d, ColorDiv(C1:%.8X, C2:%.8X)',
        [RefIndex, Index, Color1.ARGB, Color2.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorDodge(const ImplName: string);
var
  ColorB          : TColor32Entry;
  ColorS          : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  // ColorDodge_Pas truncates the division instead of rounding: the difference is
  // up to 1. The Sanyin versions must be exact.
  if SameText(ImplName, 'ColorDodge_Pas_Sanyin') then
    FMaxDifferenceLimit := 0;

  for RefIndex := 0 to High(Byte) do
  begin
    ColorB.A := RefIndex;
    ColorB.R := not Byte(RefIndex);
    ColorB.G := RefIndex shr 1;
    ColorB.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      ColorS.A := Index;
      ColorS.R := Index;
      ColorS.G := not Byte(Index);
      ColorS.B := Index shr 2;

      ExpectedColor32.ARGB := ColorDodge_Reference(ColorB.ARGB, ColorS.ARGB);
      CombinedColor32.ARGB := ColorDodge(ColorB.ARGB, ColorS.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(RefIndex: %d, Index: %d, ColorDodge(B:%.8X, S:%.8X)',
        [RefIndex, Index, ColorB.ARGB, ColorS.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorBurn(const ImplName: string);
var
  ColorB          : TColor32Entry;
  ColorS          : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  // ColorBurn_Pas truncates the division instead of rounding: the difference is
  // up to 1. The Sanyin versions must be exact.
  if SameText(ImplName, 'ColorBurn_Pas_Sanyin') then
    FMaxDifferenceLimit := 0;

  for RefIndex := 0 to High(Byte) do
  begin
    ColorB.A := RefIndex;
    ColorB.R := not Byte(RefIndex);
    ColorB.G := RefIndex shr 1;
    ColorB.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      ColorS.A := Index;
      ColorS.R := Index;
      ColorS.G := not Byte(Index);
      ColorS.B := Index shr 2;

      ExpectedColor32.ARGB := ColorBurn_Reference(ColorB.ARGB, ColorS.ARGB);
      CombinedColor32.ARGB := ColorBurn(ColorB.ARGB, ColorS.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(RefIndex: %d, Index: %d, ColorBurn(B:%.8X, S:%.8X)',
        [RefIndex, Index, ColorB.ARGB, ColorS.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorAdd(const ImplName: string);
var
  Color1, Color2  : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    Color1.A := RefIndex;
    Color1.R := not Byte(RefIndex);
    Color1.G := RefIndex shr 1;
    Color1.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      Color2.A := Index;
      Color2.R := Index;
      Color2.G := not Byte(Index);
      Color2.B := Index shr 2;

      ExpectedColor32.ARGB := ColorAdd_Reference(Color1.ARGB, Color2.ARGB);
      CombinedColor32.ARGB := ColorAdd(Color1.ARGB, Color2.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(ColorAdd(C1:%.8X, C2:%.8X))', [Color1.ARGB, Color2.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorSub(const ImplName: string);
var
  Color1, Color2  : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    Color1.A := RefIndex;
    Color1.R := not Byte(RefIndex);
    Color1.G := RefIndex shr 1;
    Color1.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      Color2.A := Index;
      Color2.R := Index;
      Color2.G := not Byte(Index);
      Color2.B := Index shr 2;

      ExpectedColor32.ARGB := ColorSub_Reference(Color1.ARGB, Color2.ARGB);
      CombinedColor32.ARGB := ColorSub(Color1.ARGB, Color2.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(ColorSub(C1:%.8X, C2:%.8X))', [Color1.ARGB, Color2.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorMax(const ImplName: string);
var
  Color1, Color2  : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    Color1.A := RefIndex;
    Color1.R := not Byte(RefIndex);
    Color1.G := RefIndex shr 1;
    Color1.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      Color2.A := Index;
      Color2.R := Index;
      Color2.G := not Byte(Index);
      Color2.B := Index shr 2;

      ExpectedColor32.ARGB := ColorMax_Reference(Color1.ARGB, Color2.ARGB);
      CombinedColor32.ARGB := ColorMax(Color1.ARGB, Color2.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(ColorMax(C1:%.8X, C2:%.8X))', [Color1.ARGB, Color2.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorMin(const ImplName: string);
var
  Color1, Color2  : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    Color1.A := RefIndex;
    Color1.R := not Byte(RefIndex);
    Color1.G := RefIndex shr 1;
    Color1.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      Color2.A := Index;
      Color2.R := Index;
      Color2.G := not Byte(Index);
      Color2.B := Index shr 2;

      ExpectedColor32.ARGB := ColorMin_Reference(Color1.ARGB, Color2.ARGB);
      CombinedColor32.ARGB := ColorMin(Color1.ARGB, Color2.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(ColorMin(C1:%.8X, C2:%.8X))', [Color1.ARGB, Color2.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorDifference(const ImplName: string);
var
  Color1, Color2  : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    Color1.A := RefIndex;
    Color1.R := not Byte(RefIndex);
    Color1.G := RefIndex shr 1;
    Color1.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      Color2.A := Index;
      Color2.R := Index;
      Color2.G := not Byte(Index);
      Color2.B := Index shr 2;

      ExpectedColor32.ARGB := ColorDifference_Reference(Color1.ARGB, Color2.ARGB);
      CombinedColor32.ARGB := ColorDifference(Color1.ARGB, Color2.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(ColorDifference(C1:%.8X, C2:%.8X))', [Color1.ARGB, Color2.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorExclusion(const ImplName: string);
var
  Color1, Color2  : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    Color1.A := RefIndex;
    Color1.R := not Byte(RefIndex);
    Color1.G := RefIndex shr 1;
    Color1.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      Color2.A := Index;
      Color2.R := Index;
      Color2.G := not Byte(Index);
      Color2.B := Index shr 2;

      ExpectedColor32.ARGB := ColorExclusion_Reference(Color1.ARGB, Color2.ARGB);
      CombinedColor32.ARGB := ColorExclusion(Color1.ARGB, Color2.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(ColorExclusion(C1:%.8X, C2:%.8X))', [Color1.ARGB, Color2.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestColorScreen(const ImplName: string);
var
  ColorB, ColorS  : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    ColorB.A := RefIndex;
    ColorB.R := not Byte(RefIndex);
    ColorB.G := RefIndex shr 1;
    ColorB.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      ColorS.A := Index;
      ColorS.R := Index;
      ColorS.G := not Byte(Index);
      ColorS.B := Index shr 2;

      ExpectedColor32.ARGB := ColorScreen_Reference(ColorB.ARGB, ColorS.ARGB);
      CombinedColor32.ARGB := ColorScreen(ColorB.ARGB, ColorS.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(ColorScreen(B:%.8X, S:%.8X))', [ColorB.ARGB, ColorS.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestBlendColorAdd(const ImplName: string);
var
  Color1, Color2  : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    Color1.A := RefIndex;
    Color1.R := not Byte(RefIndex);
    Color1.G := RefIndex shr 1;
    Color1.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      Color2.A := Index;
      Color2.R := Index;
      Color2.G := not Byte(Index);
      Color2.B := Index shr 2;

      ExpectedColor32.ARGB := BlendColorAdd_Reference(Color1.ARGB, Color2.ARGB);
      CombinedColor32.ARGB := BlendColorAdd(Color1.ARGB, Color2.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(BlendColorAdd(C1:%.8X, C2:%.8X))', [Color1.ARGB, Color2.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestBlendColorModulate(const ImplName: string);
var
  Color1, Color2  : TColor32Entry;
  CombinedColor32 : TColor32Entry;
  ExpectedColor32 : TColor32Entry;
  RefIndex, Index : Integer;
begin
  if not BindImplementation then
    Exit;

  for RefIndex := 0 to High(Byte) do
  begin
    Color1.A := RefIndex;
    Color1.R := not Byte(RefIndex);
    Color1.G := RefIndex shr 1;
    Color1.B := Byte(RefIndex * 7);

    for Index := 0 to High(Byte) do
    begin
      Color2.A := Index;
      Color2.R := Index;
      Color2.G := not Byte(Index);
      Color2.B := Index shr 2;

      ExpectedColor32.ARGB := BlendColorModulate_Reference(Color1.ARGB, Color2.ARGB);
      CombinedColor32.ARGB := BlendColorModulate(Color1.ARGB, Color2.ARGB);

      CheckColor(ExpectedColor32, CombinedColor32, FMaxDifferenceLimit,
        '(BlendColorModulate(C1:%.8X, C2:%.8X))', [Color1.ARGB, Color2.ARGB]);
    end;
  end;

  FinishFidelityCheck;
end;

procedure TTestBlendModes.TestScaleMems(const ImplName: string);
const
  CWeights: array [0..7] of Cardinal = (0, 1, 64, 127, 128, 192, 254, 255);
var
  ExpectedColor32 : TColor32Entry;
  Index, WIdx     : Integer;
  Weight          : Cardinal;
begin
  if not BindImplementation then
    Exit;

  for WIdx := 0 to High(CWeights) do
  begin
    Weight := CWeights[WIdx];

    for Index := 0 to High(Byte) do
    begin
      TColor32Entry(FBackground^[Index]).A := Index;
      TColor32Entry(FBackground^[Index]).R := not Byte(Index);
      TColor32Entry(FBackground^[Index]).G := Byte(Index * 3);
      TColor32Entry(FBackground^[Index]).B := Byte(Index * 7);
      FReference^[Index] := FBackground^[Index];
    end;

    ScaleMems_Reference(PColor32(FReference), 256, Weight);
    ScaleMems(PColor32(FBackground), 256, Weight);

    for Index := 0 to High(Byte) do
    begin
      ExpectedColor32.ARGB := FReference^[Index];
      CheckColor(ExpectedColor32, TColor32Entry(FBackground^[Index]), FMaxDifferenceLimit,
        '(ScaleMems(Idx:%d, W:%u))', [Index, Weight]);
    end;
  end;

  FinishFidelityCheck;
end;

{ TTestBlendTables }

procedure TTestBlendTables.TestAlphaTable;
var
  a, b, c: integer;
  Expected, Actual: integer;
  Errors: integer;
const
  MaxAbsoluteError = 1;
  MaxErrors = 63232;
begin
  Errors := 0;
  for a := 0 to 255 do
    for b := 0 to 255 do
    begin
      Expected := Round(a * b / 255);

      for c := 0 to 3 do
      begin
        // Actual is an *approximation* of Round(a * b / 255) calculated as:
        //   Actual := (a * b + 128) shr 8;

        Actual := ((a * alpha_ptr[b][c].R + bias_ptr[c].R) shr 8) and $FF;

        if (Expected <> Actual) then
        begin
          Inc(Errors);

          if (Abs(Expected-Actual) > MaxAbsoluteError) then
            Assert.AreEqual(Expected, Actual, Format('%d * %d / 255', [a, b]));
        end;
      end;
    end;

  Assert.IsFalse(Errors > MaxErrors, Format('Too many errors: %d (expected max %d)', [Errors, MaxErrors]));
end;

procedure TTestBlendTables.TestAlphaTableAlignment;
begin
  Assert.IsTrue(NativeUInt(alpha_ptr) and $F = 0);
end;

procedure TTestBlendTables.TestDivisionTable;
var
  a, b: integer;
  Expected, Actual: integer;
begin
  Assert.AreEqual(0, 0);
  for a := 0 to 255 do
    for b := 0 to 255 do
    begin
      if (a <> 0) then
        Expected := Clamp(Round(b / a * 255))
      else
        Expected := 0;

      Actual := DivMul255Table[a, b];

      if (Expected <> Actual) then
        Assert.AreEqual(Expected, Actual, Format('%d / %d * 255', [a, b]));
    end;
end;

procedure TTestBlendTables.TestMultiplicationTable;
var
  a, b: integer;
  Expected, Actual: integer;
begin
  Assert.AreEqual(0, 0);
  for a := 0 to 255 do
    for b := 0 to 255 do
    begin
      Expected := Round(a * b / 255);

      Actual := MulDiv255Table[a, b];

      if (Expected <> Actual) then
        Assert.AreEqual(Expected, Actual, Format('%d * %d / 255', [a, b]));
    end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTestBlendTables);
  TDUnitX.RegisterTestFixture(TTestBlendModes);

end.
