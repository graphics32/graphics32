unit TestGR32Premultiply;

interface

{$I ..\..\Source\GR32.inc}

uses
  DUnitX.TestFramework,
  Classes, SysUtils, Math,
{$IFDEF FPC}
  Generics.Collections,
{$ELSE}
  System.Generics.Collections,
{$ENDIF}
  GR32,
  GR32_Blend,
  GR32_Bindings,
  GR32_LowLevel,
  GR32.DUnitx,
  GR32.Blend.FidelityReport;

type
  [TestFixture]
  TTestPremultiply = class
  private
    procedure ReferencePremultiply(Color: PColor32Entry; Count: Integer);
    procedure ReferenceUnpremultiply(Color: PColor32Entry; Count: Integer);

    procedure CheckImplementation(const Name: string; PremultProc, UnpremultProc: TPremultiplyMem);
    procedure CheckLineImplementation(const Name: string; PremultProc, UnpremultProc: TPremultiplyLine);
    procedure CheckAllCombinations(const Name: string; PremultProc, UnpremultProc: TPremultiplyMem);
    procedure CheckAllCombinationsLine(const Name: string; PremultProc, UnpremultProc: TPremultiplyLine);
    procedure RecordAndAssertFidelity(const ABindingName, AImplName: string;
      AISA: TInstructionSupport; Expected, Actual: TBitmap32; AMaxLoss: Integer);
  public
    [Test]
    [TestCaseSource('GR32_Blend', 'PremultiplyMem')]
    procedure TestPremultiplyMemFidelity(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'UnpremultiplyMem')]
    procedure TestUnpremultiplyMemFidelity(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'PremultiplyLine')]
    procedure TestPremultiplyLineFidelity(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'UnpremultiplyLine')]
    procedure TestUnpremultiplyLineFidelity(const ImplName: string);

    [Test]
    [TestCaseSource('GR32_Blend', 'PremultiplyMem')]
    procedure TestPremultiplyVariant(const ImplName: string);

    [Test]
    procedure TestAllColorAlphaCombinations;
    [Test]
    procedure TestBinding;
    [Test]
    procedure TestPascal;
    [Test]
    procedure TestLineBinding;
    [Test]
    procedure TestLinePascal;
{$if not defined(PUREPASCAL)}
    [Test]
    procedure TestSSE2;
    [Test]
    procedure TestSSE41;
    [Test]
    procedure TestLineSSE41;
{$ifend}
  end;

implementation

uses
  GR32_System,
  GR32.Blend.Pascal,
  GR32.Blend.SSE2;

{ TTestPremultiply }

procedure TTestPremultiply.ReferencePremultiply(Color: PColor32Entry; Count: Integer);
var
  i: Integer;
begin
  for i := 0 to Count - 1 do
  begin
    if Color.A = 0 then
      Color.ARGB := 0
    else
    if Color.A < 255 then
    begin
      Color.R := Round(Color.R * Color.A / 255.0);
      Color.G := Round(Color.G * Color.A / 255.0);
      Color.B := Round(Color.B * Color.A / 255.0);
    end;
    Inc(Color);
  end;
end;

procedure TTestPremultiply.ReferenceUnpremultiply(Color: PColor32Entry; Count: Integer);
var
  i: Integer;
begin
  for i := 0 to Count - 1 do
  begin
    if Color.A = 0 then
      Color.ARGB := 0
    else
    if Color.A < 255 then
    begin
      Color.R := Clamp(Round(Color.R * 255.0 / Color.A));
      Color.G := Clamp(Round(Color.G * 255.0 / Color.A));
      Color.B := Clamp(Round(Color.B * 255.0 / Color.A));
    end;
    Inc(Color);
  end;
end;

procedure TTestPremultiply.CheckImplementation(const Name: string; PremultProc, UnpremultProc: TPremultiplyMem);
var
  Reference, Expected, Actual, Source: TBitmap32;
  x, y: Integer;
  C1, C2, C3: TColor32Entry;
  r, g, b, a: Byte;
  fracX, fracY: Double;
  Pixel_Ref, Pixel_Exp, Pixel_Act: TColor32Entry;
begin
  Reference := TBitmap32.Create(256, 256);
  Expected := TBitmap32.Create(256, 256);
  Actual := TBitmap32.Create(256, 256);
  Source := TBitmap32.Create(256, 256);
  try
    for y := 0 to 255 do
    begin
      fracY := y / 255.0;
      for x := 0 to 255 do
      begin
        fracX := x / 255.0;

        // Gradient X: $FFFF00FF (Magenta) to $0000FF00 (Green)
        a := Round(255 * (1.0 - fracX));
        r := Round(255 * (1.0 - fracX));
        g := Round(255 * fracX);
        b := Round(255 * (1.0 - fracX));
        C1.A := a; C1.R := r; C1.G := g; C1.B := b;

        // Gradient Y: $FF00FF00 (Green) to $00FF00FF (Magenta)
        a := Round(255 * (1.0 - fracY));
        r := Round(255 * fracY);
        g := Round(255 * (1.0 - fracY));
        b := Round(255 * fracY);
        C2.A := a; C2.R := r; C2.G := g; C2.B := b;

        // Combine for variety
        C3.A := (C1.A + C2.A) div 2;
        C3.R := (C1.R + C2.R) div 2;
        C3.G := (C1.G + C2.G) div 2;
        C3.B := (C1.B + C2.B) div 2;

        Reference.Pixel[x, y] := C3.ARGB;
        Expected.Pixel[x, y] := C3.ARGB;
        Actual.Pixel[x, y] := C3.ARGB;
      end;
    end;

    Reference.CopyMapTo(Source);

    // 2. Premultiply expected using reference
    ReferencePremultiply(pointer(Expected.Bits), 256 * 256);

    // 3. Premultiply actual using tested
    PremultProc(pointer(Actual.Bits), 256 * 256);

    // 4. Compare Premultiply results
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        const MaxPremultiplyLoss = 1;
        Pixel_Exp.ARGB := Expected.Pixel[x, y];
        Pixel_Act.ARGB := Actual.Pixel[x, y];
        if (Abs(Pixel_Exp.A - Pixel_Act.A) > 0) or
           (Abs(Pixel_Exp.R - Pixel_Act.R) > MaxPremultiplyLoss) or
           (Abs(Pixel_Exp.G - Pixel_Act.G) > MaxPremultiplyLoss) or
           (Abs(Pixel_Exp.B - Pixel_Act.B) > MaxPremultiplyLoss) then
          Assert.Fail(Format('%s: Premultiply failure [%.8X] at (%d,%d). Expected %.8X, Actual %.8X', [Name, Source.Pixel[x, y], x, y, Pixel_Exp.ARGB, Pixel_Act.ARGB]));
      end;

    // Unpremultiply reference's multiplied to avoid error accumulation
    Expected.CopyMapTo(Source);
    Source.CopyMapTo(Actual);

    // 5. Unpremultiply expected using reference
    ReferenceUnpremultiply(pointer(Expected.Bits), 256 * 256);

    // 6. Unpremultiply actual using tested
    UnpremultProc(pointer(Actual.Bits), 256 * 256);

    // 7. Compare Unpremultiply results
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        const MaxUnpremultiplyLoss = 2;
        Pixel_Exp.ARGB := Expected.Pixel[x, y];
        Pixel_Act.ARGB := Actual.Pixel[x, y];
        if (Abs(Pixel_Exp.A - Pixel_Act.A) > 0) or
           (Abs(Pixel_Exp.R - Pixel_Act.R) > MaxUnpremultiplyLoss) or
           (Abs(Pixel_Exp.G - Pixel_Act.G) > MaxUnpremultiplyLoss) or
           (Abs(Pixel_Exp.B - Pixel_Act.B) > MaxUnpremultiplyLoss) then
          Assert.Fail(Format('%s: Unpremultiply failure [%.8X] at (%d,%d). Expected %.8X, Actual %.8X', [Name, Source.Pixel[x, y], x, y, Pixel_Exp.ARGB, Pixel_Act.ARGB]));
      end;

    // 8. Compare reference bitmap against actual (Round-trip check)
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Pixel_Ref.ARGB := Reference.Pixel[x, y];
        Pixel_Act.ARGB := Actual.Pixel[x, y];

        // Alpha should always be perfectly preserved
        if Pixel_Ref.A <> Pixel_Act.A then
          Assert.Fail(Format('%s: Alpha preservation failure [%.8X] at (%d,%d). RefAlpha %d, ActAlpha %d', [Name, Reference.Pixel[x, y], x, y, Pixel_Ref.A, Pixel_Act.A]));

        if Pixel_Ref.A = 0 then
        begin
          if Pixel_Act.ARGB <> 0 then
            Assert.Fail(Format('%s: Zero Alpha failure at %d,%d. Expected 0, Actual %.8X', [Name, Reference.Pixel[x, y], x, y, Pixel_Act.ARGB]));
        end else
        begin
          var MaxLoss: integer;
          // Check lossy round-trip only for high enough alpha
          case Pixel_Ref.A of
            0..5:
              MaxLoss := 255;
            6..7:
              MaxLoss := 20;
            8..15:
              MaxLoss := 15;
            16..19:
              MaxLoss := 8;
            20..22:
              MaxLoss := 6;
            23..29:
              MaxLoss := 5;
            30..199:
              MaxLoss := 4;
            200..254:
              MaxLoss := 1;
          else
            MaxLoss := 0;
          end;

          if (Abs(Pixel_Ref.R - Pixel_Act.R) > MaxLoss) or
             (Abs(Pixel_Ref.G - Pixel_Act.G) > MaxLoss) or
             (Abs(Pixel_Ref.B - Pixel_Act.B) > MaxLoss) then
            Assert.Fail(Format('%s: Lossy Premult/Unpremult failure [%.8X] at (%d,%d). Ref %.8X, Actual %.8X', [Name, Reference.Pixel[x, y], x, y, Pixel_Ref.ARGB, Pixel_Act.ARGB]));
        end;
      end;

  finally
    Reference.Free;
    Expected.Free;
    Actual.Free;
    Source.Free;
  end;
end;

procedure TTestPremultiply.RecordAndAssertFidelity(const ABindingName, AImplName: string;
  AISA: TInstructionSupport; Expected, Actual: TBitmap32; AMaxLoss: Integer);
var
  Rec: TBlendFidelityRecord;
  x, y: Integer;
  ExpPx, ActPx: TColor32Entry;
  dA, dR, dG, dB, AbsA, AbsR, AbsG, AbsB, MaxDiff, WorstDiff: Integer;
  ExceedCount: Int64;
  WorstMsg, FirstAlphaMsg: string;
begin
  Rec := Default(TBlendFidelityRecord);
  Rec.BindingName := ABindingName;
  Rec.ImplName := AImplName;
  Rec.InstructionSupport := AISA;
  Rec.MaxErrorLimit := AMaxLoss;

  WorstDiff := 0;
  ExceedCount := 0;
  WorstMsg := '';
  FirstAlphaMsg := '';

  for y := 0 to 255 do
    for x := 0 to 255 do
    begin
      Inc(Rec.TestCount);
      ExpPx.ARGB := Expected.Pixel[x, y];
      ActPx.ARGB := Actual.Pixel[x, y];

      dA := ActPx.A - ExpPx.A;
      dR := ActPx.R - ExpPx.R;
      dG := ActPx.G - ExpPx.G;
      dB := ActPx.B - ExpPx.B;

      AbsA := Abs(dA);
      AbsR := Abs(dR);
      AbsG := Abs(dG);
      AbsB := Abs(dB);

      if AbsA > 0 then
      begin
        Inc(Rec.ContractViolations);
        if FirstAlphaMsg = '' then
          FirstAlphaMsg := Format('Alpha mismatch at (Color=%d, Alpha=%d): Expected %.8X, Actual %.8X',
            [x, y, ExpPx.ARGB, ActPx.ARGB]);
      end;

      MaxDiff := Max(Max(AbsA, AbsR), Max(AbsG, AbsB));
      if MaxDiff > 0 then
      begin
        Inc(Rec.ErrorPixelCount);
        Rec.AbsDiffSum := Rec.AbsDiffSum + AbsA + AbsR + AbsG + AbsB;
        Rec.SignedDiffSum := Rec.SignedDiffSum + dA + dR + dG + dB;
        if MaxDiff > Rec.MaxError then
          Rec.MaxError := MaxDiff;
        if AbsA <> 0 then Inc(Rec.DiffChannelCount);
        if AbsR <> 0 then Inc(Rec.DiffChannelCount);
        if AbsG <> 0 then Inc(Rec.DiffChannelCount);
        if AbsB <> 0 then Inc(Rec.DiffChannelCount);

        if MaxDiff > AMaxLoss then
        begin
          Inc(ExceedCount);
          if MaxDiff > WorstDiff then
          begin
            WorstDiff := MaxDiff;
            WorstMsg := Format('Expected:%.8X, Actual:%.8X at (Color=%d, Alpha=%d)',
              [ExpPx.ARGB, ActPx.ARGB, x, y]);
          end;
        end;
      end;
    end;

  Rec.Passed := (Rec.ContractViolations = 0) and (Rec.MaxError <= AMaxLoss);
  if Rec.ContractViolations > 0 then
    Rec.FailureSummary := Format('%d alpha contract violation(s); first: %s', [Rec.ContractViolations, FirstAlphaMsg])
  else if Rec.MaxError > AMaxLoss then
    Rec.FailureSummary := Format('MaxErr %d > limit %d (%d pixels exceeded); worst: %s',
      [Rec.MaxError, AMaxLoss, ExceedCount, WorstMsg])
  else
    Rec.FailureSummary := '';

  TBlendFidelityCollector.RecordResult(Rec);

  if not Rec.Passed then
    Assert.Fail(Rec.FailureSummary)
  else
    Assert.AreEqual(0, 0);
end;

procedure TTestPremultiply.TestPremultiplyMemFidelity(const ImplName: string);
var
  Binding: IBindingInfo;
  Impl: IFunctionInfo;
  Expected, Actual: TBitmap32;
  x, y: Integer;
  RefVal: Byte;
begin
  Binding := BlendRegistry.FindBinding('PremultiplyMem');
  Assert.IsNotNull(Binding, 'PremultiplyMem binding not registered');
  Impl := Binding.FindImplementation(ImplName);
  Assert.IsNotNull(Impl, 'Implementation not found: ' + ImplName);
  if not (Impl.InstructionSupport <= CPU.InstructionSupport) then
  begin
    Assert.Pass('Unsupported CPU instruction set for ' + ImplName);
    Exit;
  end;

  Expected := TBitmap32.Create(256, 256);
  Actual := TBitmap32.Create(256, 256);
  try
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Actual.Pixel[x, y] := Color32(x, x, x, y);
        if y = 0 then
          Expected.Pixel[x, y] := 0
        else
        begin
          RefVal := Round(x * y / 255.0);
          Expected.Pixel[x, y] := Color32(RefVal, RefVal, RefVal, y);
        end;
      end;

    TPremultiplyMem(Impl.Proc)(pointer(Actual.Bits), 256 * 256);
    RecordAndAssertFidelity('PremultiplyMem', ImplName, Impl.InstructionSupport, Expected, Actual, 1);
  finally
    Expected.Free;
    Actual.Free;
  end;
end;

procedure TTestPremultiply.TestUnpremultiplyMemFidelity(const ImplName: string);
var
  Binding: IBindingInfo;
  Impl: IFunctionInfo;
  Expected, Actual: TBitmap32;
  x, y: Integer;
  ExpVal: Byte;
begin
  Binding := BlendRegistry.FindBinding('UnpremultiplyMem');
  Assert.IsNotNull(Binding, 'UnpremultiplyMem binding not registered');
  Impl := Binding.FindImplementation(ImplName);
  Assert.IsNotNull(Impl, 'Implementation not found: ' + ImplName);
  if not (Impl.InstructionSupport <= CPU.InstructionSupport) then
  begin
    Assert.Pass('Unsupported CPU instruction set for ' + ImplName);
    Exit;
  end;

  Expected := TBitmap32.Create(256, 256);
  Actual := TBitmap32.Create(256, 256);
  try
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Actual.Pixel[x, y] := Color32(x, x, x, y);
        if y = 0 then
          Expected.Pixel[x, y] := 0
        else
        begin
          ExpVal := Clamp(Round(x * 255.0 / y));
          Expected.Pixel[x, y] := Color32(ExpVal, ExpVal, ExpVal, y);
        end;
      end;

    TPremultiplyMem(Impl.Proc)(pointer(Actual.Bits), 256 * 256);
    RecordAndAssertFidelity('UnpremultiplyMem', ImplName, Impl.InstructionSupport, Expected, Actual, 2);
  finally
    Expected.Free;
    Actual.Free;
  end;
end;

procedure TTestPremultiply.TestPremultiplyLineFidelity(const ImplName: string);
var
  Binding: IBindingInfo;
  Impl: IFunctionInfo;
  Source, Expected, Actual: TBitmap32;
  x, y: Integer;
  RefVal: Byte;
begin
  Binding := BlendRegistry.FindBinding('PremultiplyLine');
  Assert.IsNotNull(Binding, 'PremultiplyLine binding not registered');
  Impl := Binding.FindImplementation(ImplName);
  Assert.IsNotNull(Impl, 'Implementation not found: ' + ImplName);
  if not (Impl.InstructionSupport <= CPU.InstructionSupport) then
  begin
    Assert.Pass('Unsupported CPU instruction set for ' + ImplName);
    Exit;
  end;

  Source := TBitmap32.Create(256, 256);
  Expected := TBitmap32.Create(256, 256);
  Actual := TBitmap32.Create(256, 256);
  try
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Source.Pixel[x, y] := Color32(x, x, x, y);
        if y = 0 then
          Expected.Pixel[x, y] := 0
        else
        begin
          RefVal := Round(x * y / 255.0);
          Expected.Pixel[x, y] := Color32(RefVal, RefVal, RefVal, y);
        end;
      end;

    TPremultiplyLine(Impl.Proc)(pointer(Source.Bits), pointer(Actual.Bits), 256 * 256);
    RecordAndAssertFidelity('PremultiplyLine', ImplName, Impl.InstructionSupport, Expected, Actual, 1);
  finally
    Source.Free;
    Expected.Free;
    Actual.Free;
  end;
end;

procedure TTestPremultiply.TestUnpremultiplyLineFidelity(const ImplName: string);
var
  Binding: IBindingInfo;
  Impl: IFunctionInfo;
  Source, Expected, Actual: TBitmap32;
  x, y: Integer;
  ExpVal: Byte;
begin
  Binding := BlendRegistry.FindBinding('UnpremultiplyLine');
  Assert.IsNotNull(Binding, 'UnpremultiplyLine binding not registered');
  Impl := Binding.FindImplementation(ImplName);
  Assert.IsNotNull(Impl, 'Implementation not found: ' + ImplName);
  if not (Impl.InstructionSupport <= CPU.InstructionSupport) then
  begin
    Assert.Pass('Unsupported CPU instruction set for ' + ImplName);
    Exit;
  end;

  Source := TBitmap32.Create(256, 256);
  Expected := TBitmap32.Create(256, 256);
  Actual := TBitmap32.Create(256, 256);
  try
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Source.Pixel[x, y] := Color32(x, x, x, y);
        if y = 0 then
          Expected.Pixel[x, y] := 0
        else
        begin
          ExpVal := Clamp(Round(x * 255.0 / y));
          Expected.Pixel[x, y] := Color32(ExpVal, ExpVal, ExpVal, y);
        end;
      end;

    TPremultiplyLine(Impl.Proc)(pointer(Source.Bits), pointer(Actual.Bits), 256 * 256);
    RecordAndAssertFidelity('UnpremultiplyLine', ImplName, Impl.InstructionSupport, Expected, Actual, 2);
  finally
    Source.Free;
    Expected.Free;
    Actual.Free;
  end;
end;

procedure TTestPremultiply.TestPremultiplyVariant(const ImplName: string);
var
  PremultBinding, UnpremultBinding: IBindingInfo;
  PremultImpl, UnpremultImpl: IFunctionInfo;
  UnpremultImplName: string;
  PProc, UProc: TPremultiplyMem;
begin
  PremultBinding := BlendRegistry.FindBinding('PremultiplyMem');
  UnpremultBinding := BlendRegistry.FindBinding('UnpremultiplyMem');

  Assert.IsNotNull(PremultBinding, 'Premultiply bindings not registered');
  Assert.IsNotNull(UnpremultBinding, 'Unpremultiply bindings not registered');

  PremultImpl := PremultBinding.FindImplementation(ImplName);
  Assert.IsNotNull(PremultImpl, 'Implementation not found: ' + ImplName);

  if not (PremultImpl.InstructionSupport <= CPU.InstructionSupport) then
  begin
    Assert.Pass('Unsupported CPU instruction set for ' + ImplName);
    Exit;
  end;

  UnpremultImplName := StringReplace(ImplName, 'Premultiply', 'Unpremultiply', [rfReplaceAll]);
  UnpremultImpl := UnpremultBinding.FindImplementation(UnpremultImplName);
  // if UnpremultImpl = nil then
  //  UnpremultImpl := UnpremultBinding.FindImplementation('UnpremultiplyMem_Pas');

  Assert.IsNotNull(UnpremultImpl, 'Unpremultiply implementation not found for ' + ImplName);

  PProc := TPremultiplyMem(PremultImpl.Proc);
  UProc := TPremultiplyMem(UnpremultImpl.Proc);

  CheckImplementation(ImplName, PProc, UProc);
end;

procedure TTestPremultiply.CheckAllCombinations(const Name: string; PremultProc, UnpremultProc: TPremultiplyMem);
var
  Expected, Actual: TBitmap32;
  x, y: Integer;
  Pixel_Exp, Pixel_Act: TColor32Entry;
  RefVal, ExpVal: Byte;
const
  MaxPremultiplyLoss = 1;
  MaxUnpremultiplyLoss = 2;
begin
  Expected := TBitmap32.Create(256, 256);
  Actual := TBitmap32.Create(256, 256);
  try
    // Part 1: Test Premultiply on all (Color=x, Alpha=y) combinations
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Actual.Pixel[x, y] := Color32(x, x, x, y);
        RefVal := Round(x * y / 255.0);
        Expected.Pixel[x, y] := Color32(RefVal, RefVal, RefVal, y);
      end;

    PremultProc(pointer(Actual.Bits), 256 * 256);

    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Pixel_Exp.ARGB := Expected.Pixel[x, y];
        Pixel_Act.ARGB := Actual.Pixel[x, y];
        if (Abs(Pixel_Exp.A - Pixel_Act.A) > 0) or
           (Abs(Pixel_Exp.R - Pixel_Act.R) > MaxPremultiplyLoss) or
           (Abs(Pixel_Exp.G - Pixel_Act.G) > MaxPremultiplyLoss) or
           (Abs(Pixel_Exp.B - Pixel_Act.B) > MaxPremultiplyLoss) then
          Assert.Fail(Format('%s (256x256): Premultiply failure for Color=%d Alpha=%d. Expected %.8X, Actual %.8X', [Name, x, y, Pixel_Exp.ARGB, Pixel_Act.ARGB]));
      end;

    // Part 2: Test Unpremultiply on all (PremultColor=x, Alpha=y) combinations
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Actual.Pixel[x, y] := Color32(x, x, x, y);
        if y = 0 then
          ExpVal := 0
        else
          ExpVal := Clamp(Round(x * 255.0 / y));
        Expected.Pixel[x, y] := Color32(ExpVal, ExpVal, ExpVal, y);
      end;

    UnpremultProc(pointer(Actual.Bits), 256 * 256);

    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Pixel_Exp.ARGB := Expected.Pixel[x, y];
        Pixel_Act.ARGB := Actual.Pixel[x, y];
        if (Abs(Pixel_Exp.A - Pixel_Act.A) > 0) or
           (Abs(Pixel_Exp.R - Pixel_Act.R) > MaxUnpremultiplyLoss) or
           (Abs(Pixel_Exp.G - Pixel_Act.G) > MaxUnpremultiplyLoss) or
           (Abs(Pixel_Exp.B - Pixel_Act.B) > MaxUnpremultiplyLoss) then
          Assert.Fail(Format('%s (256x256): Unpremultiply failure for PremultColor=%d Alpha=%d. Expected %.8X, Actual %.8X', [Name, x, y, Pixel_Exp.ARGB, Pixel_Act.ARGB]));
      end;
  finally
    Expected.Free;
    Actual.Free;
  end;
end;

procedure TTestPremultiply.CheckAllCombinationsLine(const Name: string; PremultProc, UnpremultProc: TPremultiplyLine);
var
  Expected, Actual, Source: TBitmap32;
  x, y: Integer;
  Pixel_Exp, Pixel_Act: TColor32Entry;
  RefVal, ExpVal: Byte;
const
  MaxPremultiplyLoss = 1;
  MaxUnpremultiplyLoss = 2;
begin
  Expected := TBitmap32.Create(256, 256);
  Actual := TBitmap32.Create(256, 256);
  Source := TBitmap32.Create(256, 256);
  try
    // Part 1: Test PremultiplyLine on all (Color=x, Alpha=y) combinations
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Source.Pixel[x, y] := Color32(x, x, x, y);
        RefVal := Round(x * y / 255.0);
        Expected.Pixel[x, y] := Color32(RefVal, RefVal, RefVal, y);
      end;

    PremultProc(pointer(Source.Bits), pointer(Actual.Bits), 256 * 256);

    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Pixel_Exp.ARGB := Expected.Pixel[x, y];
        Pixel_Act.ARGB := Actual.Pixel[x, y];
        if (Abs(Pixel_Exp.A - Pixel_Act.A) > 0) or
           (Abs(Pixel_Exp.R - Pixel_Act.R) > MaxPremultiplyLoss) or
           (Abs(Pixel_Exp.G - Pixel_Act.G) > MaxPremultiplyLoss) or
           (Abs(Pixel_Exp.B - Pixel_Act.B) > MaxPremultiplyLoss) then
          Assert.Fail(Format('%s Line (256x256): Premultiply failure for Color=%d Alpha=%d. Expected %.8X, Actual %.8X', [Name, x, y, Pixel_Exp.ARGB, Pixel_Act.ARGB]));
      end;

    // Part 2: Test UnpremultiplyLine on all (PremultColor=x, Alpha=y) combinations
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Source.Pixel[x, y] := Color32(x, x, x, y);
        if y = 0 then
          ExpVal := 0
        else
          ExpVal := Clamp(Round(x * 255.0 / y));
        Expected.Pixel[x, y] := Color32(ExpVal, ExpVal, ExpVal, y);
      end;

    UnpremultProc(pointer(Source.Bits), pointer(Actual.Bits), 256 * 256);

    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Pixel_Exp.ARGB := Expected.Pixel[x, y];
        Pixel_Act.ARGB := Actual.Pixel[x, y];
        if (Abs(Pixel_Exp.A - Pixel_Act.A) > 0) or
           (Abs(Pixel_Exp.R - Pixel_Act.R) > MaxUnpremultiplyLoss) or
           (Abs(Pixel_Exp.G - Pixel_Act.G) > MaxUnpremultiplyLoss) or
           (Abs(Pixel_Exp.B - Pixel_Act.B) > MaxUnpremultiplyLoss) then
          Assert.Fail(Format('%s Line (256x256): Unpremultiply failure for PremultColor=%d Alpha=%d. Expected %.8X, Actual %.8X', [Name, x, y, Pixel_Exp.ARGB, Pixel_Act.ARGB]));
      end;
  finally
    Expected.Free;
    Actual.Free;
    Source.Free;
  end;
end;

procedure TTestPremultiply.TestAllColorAlphaCombinations;
begin
  CheckAllCombinations('Pascal 256x256', TPremultiplyMem(@PremultiplyMem_Pas), TPremultiplyMem(@UnpremultiplyMem_Pas));
  CheckAllCombinationsLine('Pascal Line 256x256', TPremultiplyLine(@PremultiplyLine_Pas), TPremultiplyLine(@UnpremultiplyLine_Pas));
{$if not defined(PUREPASCAL)}
  if (isSSE41 in CPU.InstructionSupport) then
  begin
    CheckAllCombinations('SSE4.1 256x256', TPremultiplyMem(@PremultiplyMem_SSE41), TPremultiplyMem(@UnpremultiplyMem_SSE41));
    CheckAllCombinationsLine('SSE4.1 Line 256x256', TPremultiplyLine(@PremultiplyLine_SSE41), TPremultiplyLine(@UnpremultiplyLine_SSE41));
  end;
{$ifend}
  Assert.Pass;
end;

procedure TTestPremultiply.TestBinding;
begin
  CheckImplementation('Auto', TPremultiplyMem(@PremultiplyMem), TPremultiplyMem(@UnpremultiplyMem));
  Assert.Pass;
end;

procedure TTestPremultiply.CheckLineImplementation(const Name: string; PremultProc, UnpremultProc: TPremultiplyLine);
var
  Reference, Expected, Actual, Source, ActualInPlace: TBitmap32;
  x, y: Integer;
  C1, C2, C3: TColor32Entry;
  r, g, b, a: Byte;
  fracX, fracY: Double;
  Pixel_Exp, Pixel_Act: TColor32Entry;
const
  MaxPremultiplyLoss = 1;
  MaxUnpremultiplyLoss = 2;
begin
  Reference := TBitmap32.Create(256, 256);
  Expected := TBitmap32.Create(256, 256);
  Actual := TBitmap32.Create(256, 256);
  ActualInPlace := TBitmap32.Create(256, 256);
  Source := TBitmap32.Create(256, 256);
  try
    for y := 0 to 255 do
    begin
      fracY := y / 255.0;
      for x := 0 to 255 do
      begin
        fracX := x / 255.0;

        // Gradient X: $FFFF00FF (Magenta) to $0000FF00 (Green)
        a := Round(255 * (1.0 - fracX));
        r := Round(255 * (1.0 - fracX));
        g := Round(255 * fracX);
        b := Round(255 * (1.0 - fracX));
        C1.A := a; C1.R := r; C1.G := g; C1.B := b;

        // Gradient Y: $FF00FF00 (Green) to $00FF00FF (Magenta)
        a := Round(255 * (1.0 - fracY));
        r := Round(255 * fracY);
        g := Round(255 * (1.0 - fracY));
        b := Round(255 * fracY);
        C2.A := a; C2.R := r; C2.G := g; C2.B := b;

        // Combine for variety
        C3.A := (C1.A + C2.A) div 2;
        C3.R := (C1.R + C2.R) div 2;
        C3.G := (C1.G + C2.G) div 2;
        C3.B := (C1.B + C2.B) div 2;

        Reference.Pixel[x, y] := C3.ARGB;
        Expected.Pixel[x, y] := C3.ARGB;
        Actual.Pixel[x, y] := C3.ARGB;
        ActualInPlace.Pixel[x, y] := C3.ARGB;
      end;
    end;

    Reference.CopyMapTo(Source);

    // 1. Premultiply expected using reference
    ReferencePremultiply(pointer(Expected.Bits), 256 * 256);

    // 2. Premultiply separate buffer using tested PremultProc
    PremultProc(pointer(Source.Bits), pointer(Actual.Bits), 256 * 256);

    // Compare separate buffer Premultiply results
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Pixel_Exp.ARGB := Expected.Pixel[x, y];
        Pixel_Act.ARGB := Actual.Pixel[x, y];
        if (Abs(Pixel_Exp.A - Pixel_Act.A) > 0) or
           (Abs(Pixel_Exp.R - Pixel_Act.R) > MaxPremultiplyLoss) or
           (Abs(Pixel_Exp.G - Pixel_Act.G) > MaxPremultiplyLoss) or
           (Abs(Pixel_Exp.B - Pixel_Act.B) > MaxPremultiplyLoss) then
          Assert.Fail(Format('%s (Line separate): Premultiply failure [%.8X] at (%d,%d). Expected %.8X, Actual %.8X', [Name, Source.Pixel[x, y], x, y, Pixel_Exp.ARGB, Pixel_Act.ARGB]));
      end;

    // 3. Premultiply in-place buffer using tested PremultProc
    PremultProc(pointer(ActualInPlace.Bits), pointer(ActualInPlace.Bits), 256 * 256);

    // Compare in-place Premultiply results
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Pixel_Exp.ARGB := Expected.Pixel[x, y];
        Pixel_Act.ARGB := ActualInPlace.Pixel[x, y];
        if (Abs(Pixel_Exp.A - Pixel_Act.A) > 0) or
           (Abs(Pixel_Exp.R - Pixel_Act.R) > MaxPremultiplyLoss) or
           (Abs(Pixel_Exp.G - Pixel_Act.G) > MaxPremultiplyLoss) or
           (Abs(Pixel_Exp.B - Pixel_Act.B) > MaxPremultiplyLoss) then
          Assert.Fail(Format('%s (Line in-place): Premultiply failure [%.8X] at (%d,%d). Expected %.8X, Actual %.8X', [Name, Source.Pixel[x, y], x, y, Pixel_Exp.ARGB, Pixel_Act.ARGB]));
      end;

    // Unpremultiply expected using reference
    Expected.CopyMapTo(Source);
    Source.CopyMapTo(Actual);
    Source.CopyMapTo(ActualInPlace);

    ReferenceUnpremultiply(pointer(Expected.Bits), 256 * 256);

    // 4. Unpremultiply separate buffer using tested UnpremultProc
    UnpremultProc(pointer(Source.Bits), pointer(Actual.Bits), 256 * 256);

    // Compare separate buffer Unpremultiply results
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Pixel_Exp.ARGB := Expected.Pixel[x, y];
        Pixel_Act.ARGB := Actual.Pixel[x, y];
        if (Abs(Pixel_Exp.A - Pixel_Act.A) > 0) or
           (Abs(Pixel_Exp.R - Pixel_Act.R) > MaxUnpremultiplyLoss) or
           (Abs(Pixel_Exp.G - Pixel_Act.G) > MaxUnpremultiplyLoss) or
           (Abs(Pixel_Exp.B - Pixel_Act.B) > MaxUnpremultiplyLoss) then
          Assert.Fail(Format('%s (Line separate): Unpremultiply failure [%.8X] at (%d,%d). Expected %.8X, Actual %.8X', [Name, Source.Pixel[x, y], x, y, Pixel_Exp.ARGB, Pixel_Act.ARGB]));
      end;

    // 5. Unpremultiply in-place buffer using tested UnpremultProc
    UnpremultProc(pointer(ActualInPlace.Bits), pointer(ActualInPlace.Bits), 256 * 256);

    // Compare in-place Unpremultiply results
    for y := 0 to 255 do
      for x := 0 to 255 do
      begin
        Pixel_Exp.ARGB := Expected.Pixel[x, y];
        Pixel_Act.ARGB := ActualInPlace.Pixel[x, y];
        if (Abs(Pixel_Exp.A - Pixel_Act.A) > 0) or
           (Abs(Pixel_Exp.R - Pixel_Act.R) > MaxUnpremultiplyLoss) or
           (Abs(Pixel_Exp.G - Pixel_Act.G) > MaxUnpremultiplyLoss) or
           (Abs(Pixel_Exp.B - Pixel_Act.B) > MaxUnpremultiplyLoss) then
          Assert.Fail(Format('%s (Line in-place): Unpremultiply failure [%.8X] at (%d,%d). Expected %.8X, Actual %.8X', [Name, Source.Pixel[x, y], x, y, Pixel_Exp.ARGB, Pixel_Act.ARGB]));
      end;

  finally
    Reference.Free;
    Expected.Free;
    Actual.Free;
    ActualInPlace.Free;
    Source.Free;
  end;
end;

procedure TTestPremultiply.TestPascal;
begin
{$if declared(PremultiplyMem_Pas) and declared(UnpremultiplyMem_Pas)}
  if (isPascal in CPU.InstructionSupport) then
    CheckImplementation('Pascal', TPremultiplyMem(@PremultiplyMem_Pas), TPremultiplyMem(@UnpremultiplyMem_Pas))
  else
    Status('Pascal not supported');
{$else}
  Assert.Fail('PremultiplyMem_Pas or UnpremultiplyMem_Pas not implemented');
{$ifend}
  Assert.Pass;
end;

procedure TTestPremultiply.TestLineBinding;
begin
  CheckLineImplementation('Auto', TPremultiplyLine(@PremultiplyLine), TPremultiplyLine(@UnpremultiplyLine));
  Assert.Pass;
end;

procedure TTestPremultiply.TestLinePascal;
begin
{$if declared(PremultiplyLine_Pas) and declared(UnpremultiplyLine_Pas)}
  if (isPascal in CPU.InstructionSupport) then
    CheckLineImplementation('Pascal', TPremultiplyLine(@PremultiplyLine_Pas), TPremultiplyLine(@UnpremultiplyLine_Pas))
  else
    Status('Pascal not supported');
{$else}
  Assert.Fail('PremultiplyLine_Pas or UnpremultiplyLine_Pas not implemented');
{$ifend}
  Assert.Pass;
end;

{$if not defined(PUREPASCAL)}
procedure TTestPremultiply.TestSSE2;
begin
{$if declared(PremultiplyMem_SSE2) and declared(UnpremultiplyMem_SSE2)}
  if (isSSE2 in CPU.InstructionSupport) then
    CheckImplementation('SSE2', TPremultiplyMem(@PremultiplyMem_SSE2), TPremultiplyMem(@UnpremultiplyMem_SSE2))
  else
    Status('SSE2 not supported');
{$else}
  Assert.Fail('PremultiplyMem_SSE2 or UnpremultiplyMem_SSE2 not implemented');
{$ifend}
  Assert.Pass;
end;

procedure TTestPremultiply.TestSSE41;
begin
{$if declared(PremultiplyMem_SSE41) and declared(UnpremultiplyMem_SSE41)}
  if (isSSE41 in CPU.InstructionSupport) then
    CheckImplementation('SSE4.1', TPremultiplyMem(@PremultiplyMem_SSE41), TPremultiplyMem(@UnpremultiplyMem_SSE41))
  else
    Status('SSE4.1 not supported');
{$else}
  Fail('PremultiplyMem_SSE41 or UnpremultiplyMem_SSE41 not implemented');
{$ifend}
  Assert.Pass;
end;

procedure TTestPremultiply.TestLineSSE41;
begin
{$if declared(PremultiplyLine_SSE41) and declared(UnpremultiplyLine_SSE41)}
  if (isSSE41 in CPU.InstructionSupport) then
    CheckLineImplementation('SSE4.1', TPremultiplyLine(@PremultiplyLine_SSE41), TPremultiplyLine(@UnpremultiplyLine_SSE41))
  else
    Status('SSE4.1 not supported');
{$else}
    Assert.Fail('PremultiplyLine_SSE41 or UnpremultiplyLine_SSE41 not implemented');
{$ifend}
  Assert.Pass;
end;
{$ifend}

initialization
  TDUnitX.RegisterTestFixture(TTestPremultiply);

end.
