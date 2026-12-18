unit TestDraftBlur;

interface

uses
  TestFramework, GR32, GR32.Blur, GR32.Blur.DraftBlur, GR32_OrdinalMaps, GR32_Bindings;

// ----------------------------------------------------------------------------
//
// TBindingTestCase
//
// ----------------------------------------------------------------------------
// Copied from TestGR32_LowLevel
// ----------------------------------------------------------------------------
type
  TBindingTestCase = class abstract(TTestCase)
  private
  protected
    class function FunctionRegistry: TFunctionRegistry; virtual; abstract;
    class function PriorityProc: TFunctionPriority; virtual; abstract;

    class function PriorityProcPas(const Info: IFunctionInfo): Integer; static;
    class function PriorityProcAsm(const Info: IFunctionInfo): Integer; static;
    class function PriorityProcSSE2(const Info: IFunctionInfo): Integer; static;
    class function PriorityProcSSE41(const Info: IFunctionInfo): Integer; static;

    function Rebind(FunctionID: Integer; RequireImplementation: boolean = False): boolean; overload;
    function Rebind(AName: string = ''; APriorityProc: TFunctionPriority = nil; ARequireImplementation: boolean = True): boolean; overload;
  public
    procedure SetUp; override;
    procedure TearDown; override;
  end;

type
  TCustomTestDraftBlur = class(TBindingTestCase)
  private
  protected
    class function FunctionRegistry: TFunctionRegistry; override;
  public
    procedure SetUp; override;
    procedure TearDown; override;
  published
  end;

type
  TTestDraftBlur = class(TCustomTestDraftBlur)
  private
  protected
  public
  published
    procedure TestDraftBlur32SigmaAccuracy;
  end;

type
  TTestDraftBlurPas = class(TTestDraftBlur)
  protected
    class function PriorityProc: TFunctionPriority; override;
  end;

  TTestDraftBlurAsm = class(TTestDraftBlur)
  protected
    class function PriorityProc: TFunctionPriority; override;
  end;

  TTestDraftBlurSSE2 = class(TTestDraftBlur)
  protected
    class function PriorityProc: TFunctionPriority; override;
  end;

  TTestDraftBlurSSE41 = class(TTestDraftBlur)
  protected
    class function PriorityProc: TFunctionPriority; override;
  end;

type
  TTestDraftBlurEquivalence = class(TCustomTestDraftBlur)
  private
    FBitmapPas, FBitmapSIMD: TBitmap32;
    FByteMapPas, FByteMapSIMD: TByteMap;
  protected
    class function PriorityProc: TFunctionPriority; override;
    procedure Rebind(APriorityProc: TFunctionPriority = nil);
  public
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDraftBlur32Equivalence;
    procedure TestDraftAlphaBlur32Equivalence;
    procedure TestDraftBlur8Equivalence;
  end;

implementation

uses
  SysUtils,
  GR32_System;

{$WARN SYMBOL_PLATFORM OFF}

// ----------------------------------------------------------------------------
//
// TBindingTestCase
//
// ----------------------------------------------------------------------------
class function TBindingTestCase.PriorityProcPas(const Info: IFunctionInfo): Integer;
begin
  if (isPascal in Info.InstructionSupport) then
    Result := 0
  else
    Result := MaxInt-1;//INVALID_PRIORITY;
end;

class function TBindingTestCase.PriorityProcAsm(const Info: IFunctionInfo): Integer;
begin
  if (isAssembler in Info.InstructionSupport) then
    Result := 0
  else
    Result := TFunctionRegistry.INVALID_PRIORITY;
end;

class function TBindingTestCase.PriorityProcSSE2(const Info: IFunctionInfo): Integer;
begin
  if (isSSE2 in Info.InstructionSupport) then
    Result := 0
  else
    Result := TFunctionRegistry.INVALID_PRIORITY;
end;

class function TBindingTestCase.PriorityProcSSE41(const Info: IFunctionInfo): Integer;
begin
  if (isSSE41 in Info.InstructionSupport) then
    Result := 0
  else
    Result := TFunctionRegistry.INVALID_PRIORITY;
end;

function TBindingTestCase.Rebind(AName: string; APriorityProc: TFunctionPriority;
  ARequireImplementation: boolean): boolean;
var
  Proc: TFunctionPriority;
begin
  if (AName = '') then
  begin
    FunctionRegistry.RebindAll(nil, True);
    Exit(True);
  end;

{$ifndef FPC}
  if (not Assigned(APriorityProc)) then
    APriorityProc := pointer(PriorityProc);
  Proc := @APriorityProc;
{$else}
  if (not Assigned(APriorityProc)) then
    APriorityProc := PriorityProc;
  Proc := APriorityProc;
{$endif}

  Result := FunctionRegistry.Bindings[AName].Rebind(pointer(@Proc));

  if (ARequireImplementation) and (not Result) then
  begin
{$ifndef FPC}
    Enabled := False;
{$endif}
{$ifdef FAIL_NOT_IMPLEMENTED}
{$ifndef FPC}
    // Not really an error but we need to indicate that nothing was tested
    Fail('Not implemented');
{$else}
    Ignore('Not implemented');
{$endif}
{$endif}
  end;
end;

function TBindingTestCase.Rebind(FunctionID: Integer; RequireImplementation: boolean): boolean;
var
  Proc: TFunctionPriority;
begin
{$ifndef FPC}
  Proc := pointer(PriorityProc);
{$else}
  Proc := PriorityProc;
{$endif}

  Result := FunctionRegistry.Bindings[FunctionID].Rebind(pointer(@Proc));

  if (RequireImplementation) and (not Result) then
  begin
{$ifndef FPC}
    Enabled := False;
{$endif}
{$ifdef FAIL_NOT_IMPLEMENTED}
{$ifndef FPC}
    // Not really an error but we need to indicate that nothing was tested
    Fail('Not implemented');
{$else}
    Ignore('Not implemented');
{$endif}
{$endif}
  end;
end;

procedure TBindingTestCase.SetUp;
var
  Proc: TFunctionPriority;
begin
  inherited;
  RandSeed := 0;

{$ifndef FPC}
  Proc := pointer(PriorityProc);
{$else}
  Proc := PriorityProc;
{$endif}

  FunctionRegistry.RebindAll(pointer(@Proc), True);
end;

procedure TBindingTestCase.TearDown;
begin
  inherited;
  FunctionRegistry.RebindAll(nil, True);
end;

{ TCustomTestDraftBlur }

class function TCustomTestDraftBlur.FunctionRegistry: TFunctionRegistry;
begin
  Result := BlurRegistry;
end;

procedure TCustomTestDraftBlur.SetUp;
begin
  inherited;
end;

procedure TCustomTestDraftBlur.TearDown;
begin
  inherited;
end;

{ TCustomTestDraftBlur }

procedure TTestDraftBlur.TestDraftBlur32SigmaAccuracy;
var
  Binding: IBindingInfo;
  bmp: TBitmap32;
  x, y, LeftVal, RightVal: Integer;
begin

  Binding := BlurRegistry.FindBinding('DraftBlurRow32');
  Check(Binding <> nil);
  Check(Binding.BindVariable^ <> nil, 'DraftBlurRow32 not implemented');

  // Step edge at x=100 blurred with requested sigma=10.0:
  // At x=90 (d = -1*sigma), Phi(-1) ≈ 0.1587 -> ~40
  // At x=110 (d = +1*sigma), Phi(+1) ≈ 0.8413 -> ~215
  // (With the previous 1/sqrt(2) sigma bug these were ~20 and ~239.)
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(201, 32);
    for y := 0 to bmp.Height - 1 do
      for x := 0 to bmp.Width - 1 do
        if x < 100 then
          bmp.Pixel[x, y] := 0
        else
          bmp.Pixel[x, y] := $FFFFFFFF;

    DraftBlur32(bmp, 10.0 * GaussianSigmaToRadius);

    LeftVal := RedComponent(bmp.Pixel[90, 16]);
    RightVal := RedComponent(bmp.Pixel[110, 16]);

    Check((LeftVal >= 30) and (LeftVal <= 50),
      Format('Expected step-edge value at -1*sigma in [30..50], got %d', [LeftVal]));
    Check((RightVal >= 205) and (RightVal <= 225),
      Format('Expected step-edge value at +1*sigma in [205..225], got %d', [RightVal]));
  finally
    bmp.Free;
  end;
end;

{ TTestDraftBlurPas }

class function TTestDraftBlurPas.PriorityProc: TFunctionPriority;
begin
  Result := PriorityProcPas;
end;

{ TTestDraftBlurAsm }

class function TTestDraftBlurAsm.PriorityProc: TFunctionPriority;
begin
  Result := PriorityProcAsm;
end;

{ TTestDraftBlurSSE2 }

class function TTestDraftBlurSSE2.PriorityProc: TFunctionPriority;
begin
  Result := PriorityProcSSE2;
end;

{ TTestDraftBlurSSE41 }

class function TTestDraftBlurSSE41.PriorityProc: TFunctionPriority;
begin
  Result := PriorityProcSSE41;
end;

{ TTestDraftBlurEquivalence }

class function TTestDraftBlurEquivalence.PriorityProc: TFunctionPriority;
begin
  Result := nil;
end;

procedure TTestDraftBlurEquivalence.Rebind(APriorityProc: TFunctionPriority);
begin
  if (not Assigned(APriorityProc)) then
  begin
    inherited Rebind();
    exit;
  end;
  inherited Rebind('DraftBlurRow32', APriorityProc, True);
  inherited Rebind('DraftBlurRow8', APriorityProc, True);
end;

procedure TTestDraftBlurEquivalence.SetUp;
begin
  inherited;
  FBitmapPas := TBitmap32.Create;
  FBitmapSIMD := TBitmap32.Create;
  FByteMapPas := TByteMap.Create;
  FByteMapSIMD := TByteMap.Create;
end;

procedure TTestDraftBlurEquivalence.TearDown;
begin
  inherited;
  FBitmapPas.Free;
  FBitmapSIMD.Free;
  FByteMapPas.Free;
  FByteMapSIMD.Free;
end;

procedure TTestDraftBlurEquivalence.TestDraftAlphaBlur32Equivalence;
var
  x, y, i: Integer;
  Radius: Single;
  Radii: array[0..2] of Single;
  MaxDiff, Diff, c: Integer;
  p1, p2: PColor32Entry;
begin
  Radii[0] := 2.0;
  Radii[1] := 8.0;
  Radii[2] := 16.0;

  for i := 0 to High(Radii) do
  begin
    Radius := Radii[i];

    FBitmapPas.SetSize(32, 32);
    FBitmapSIMD.SetSize(32, 32);

    for y := 0 to FBitmapPas.Height - 1 do
      for x := 0 to FBitmapPas.Width - 1 do
      begin
        FBitmapPas.Pixel[x, y] := Color32((x * 11) mod 256, (y * 17) mod 256, (x + y) mod 256, (x * 8 + y * 8) mod 256);
        FBitmapSIMD.Pixel[x, y] := FBitmapPas.Pixel[x, y];
      end;

    Rebind(PriorityProcPas);
    DraftAlphaBlur32(FBitmapPas, Radius);

    Rebind(PriorityProcSSE41);
    DraftAlphaBlur32(FBitmapSIMD, Radius);

    MaxDiff := 0;
    p1 := PColor32Entry(FBitmapPas.Bits);
    p2 := PColor32Entry(FBitmapSIMD.Bits);
    for x := 0 to FBitmapPas.Width * FBitmapPas.Height - 1 do
    begin
      for c := 0 to 3 do
      begin
        Diff := Abs(Integer(p1.Planes[c]) - Integer(p2.Planes[c]));
        if Diff > MaxDiff then
          MaxDiff := Diff;
      end;
      Inc(p1);
      Inc(p2);
    end;

    Check(MaxDiff <= 1, Format('DraftAlphaBlur32 SIMD vs Pas max diff %d exceeded 1 at radius %.1f', [MaxDiff, Radius]));
  end;

  Rebind;
end;

procedure TTestDraftBlurEquivalence.TestDraftBlur32Equivalence;
var
  x, y, i: Integer;
  Radius: Single;
  Radii: array[0..3] of Single;
  MaxDiff, Diff, c: Integer;
  p1, p2: PColor32Entry;
begin
  Radii[0] := 1.5;
  Radii[1] := 4.0;
  Radii[2] := 10.0;
  Radii[3] := 25.0;

  for i := 0 to High(Radii) do
  begin
    Radius := Radii[i];

    FBitmapPas.SetSize(64, 48);
    FBitmapSIMD.SetSize(64, 48);

    // Populate test patterns
    for y := 0 to FBitmapPas.Height - 1 do
      for x := 0 to FBitmapPas.Width - 1 do
      begin
        FBitmapPas.Pixel[x, y] := Color32((x * 7 + y * 13) mod 256, (x * 19 + y * 5) mod 256, (x * 3 + y * 23) mod 256, 255);
        FBitmapSIMD.Pixel[x, y] := FBitmapPas.Pixel[x, y];
      end;

    // Run Pascal implementation
    Rebind(PriorityProcPas);
    DraftBlur32(FBitmapPas, Radius);

    // Run SIMD implementation
    Rebind(PriorityProcSSE41);
    DraftBlur32(FBitmapSIMD, Radius);

    // Verify bit-exact or near-exact match (within rounding tolerance <= 1)
    MaxDiff := 0;
    p1 := PColor32Entry(FBitmapPas.Bits);
    p2 := PColor32Entry(FBitmapSIMD.Bits);
    for x := 0 to FBitmapPas.Width * FBitmapPas.Height - 1 do
    begin
      for c := 0 to 3 do
      begin
        Diff := Abs(Integer(p1.Planes[c]) - Integer(p2.Planes[c]));
        if Diff > MaxDiff then
          MaxDiff := Diff;
      end;
      Inc(p1);
      Inc(p2);
    end;

    Check(MaxDiff <= 1, Format('DraftBlur32 SIMD vs Pas max diff %d exceeded 1 at radius %.1f', [MaxDiff, Radius]));
  end;

  Rebind;
end;

procedure TTestDraftBlurEquivalence.TestDraftBlur8Equivalence;
var
  x, y, i: Integer;
  Radius: Single;
  Radii: array[0..2] of Single;
  MaxDiff, Diff: Integer;
  p1, p2: PByte;
begin
  Radii[0] := 1.5;
  Radii[1] := 5.0;
  Radii[2] := 12.0;

  for i := 0 to High(Radii) do
  begin
    Radius := Radii[i];

    FByteMapPas.SetSize(40, 40);
    FByteMapSIMD.SetSize(40, 40);

    for y := 0 to FByteMapPas.Height - 1 do
      for x := 0 to FByteMapPas.Width - 1 do
      begin
        FByteMapPas.Value[x, y] := (x * 13 + y * 7) mod 256;
        FByteMapSIMD.Value[x, y] := FByteMapPas.Value[x, y];
      end;

    Rebind(PriorityProcPas);
    DraftBlur8(FByteMapPas, Radius);

    Rebind(PriorityProcSSE41);
    DraftBlur8(FByteMapSIMD, Radius);

    MaxDiff := 0;
    p1 := PByte(FByteMapPas.Bits);
    p2 := PByte(FByteMapSIMD.Bits);
    for x := 0 to FByteMapPas.Width * FByteMapPas.Height - 1 do
    begin
      Diff := Abs(Integer(p1^) - Integer(p2^));
      if Diff > MaxDiff then
        MaxDiff := Diff;
      Inc(p1);
      Inc(p2);
    end;

    Check(MaxDiff <= 1, Format('DraftBlur8 SIMD vs Pas max diff %d exceeded 1 at radius %.1f', [MaxDiff, Radius]));
  end;

  Rebind;
end;

initialization
//  RegisterTest(TTestDraftBlur.Suite);
  RegisterTest(TTestDraftBlurEquivalence.Suite);
//(*
  RegisterTest(TTestDraftBlurPas.Suite);

  if isAssembler in GR32_System.CPU.InstructionSupport then
    RegisterTest(TTestDraftBlurAsm.Suite);

  if isSSE2 in GR32_System.CPU.InstructionSupport then
    RegisterTest(TTestDraftBlurSSE2.Suite);

  if isSSE41 in GR32_System.CPU.InstructionSupport then
    RegisterTest(TTestDraftBlurSSE41.Suite);
//*)
end.
