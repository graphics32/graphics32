program Benchmark.Blend.BlendReg;

{$APPTYPE CONSOLE}

{$I GR32.inc}

// TEST_BOUNDARY: Validate handling of boundary conditions: F.A=0 and F.A=255
{-$define TEST_BOUNDARY}
// TEST_OPAQUE: Benchmark blend opaque onto opaque
{-$define TEST_OPAQUE}
// TEST_REFERENCE: Validate result against reference blend
{-$define TEST_REFERENCE}

uses
  SysUtils,
  Math,
  Spring.Benchmark,
  GR32,
  GR32_LowLevel,
  GR32_Bindings,
  GR32_Blend,
  GR32.Blend.Pascal,
  GR32.Blend.Assembler,
  GR32.Blend.SSE2,
  GR32.Blend.Experimental in '..\Blend.Generic\GR32.Blend.Experimental.pas',
  GR32.Types.SIMD;

//------------------------------------------------------------------------------

function BlendReg_Reference(Foreground, Background: TColor32): TColor32;
const
  COne255th: Double = 1 / 255;
var
  ForegroundColor: TColor32Entry absolute Foreground;
  BackgroundColor: TColor32Entry absolute Background;
  ScaleF: Double;
  ScaleB: Double;
begin
  if ForegroundColor.A = 0 then
  begin
    Result := Background;
  end else
  if ForegroundColor.A = $FF then
  begin
    Result := Foreground;
  end else
  begin
    ScaleF := ForegroundColor.A * COne255th;
    ScaleB := 1 - ScaleF;

    TColor32Entry(Result).R := Clamp(Round(ScaleB * BackgroundColor.R + ScaleF * ForegroundColor.R));
    TColor32Entry(Result).G := Clamp(Round(ScaleB * BackgroundColor.G + ScaleF * ForegroundColor.G));
    TColor32Entry(Result).B := Clamp(Round(ScaleB * BackgroundColor.B + ScaleF * ForegroundColor.B));
  end;
  TColor32Entry(Result).A := 255;
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

procedure BM_BlendReg(const state: TState);
begin
  var BlendRegProc: TBlendReg := TBlendReg(state[0]);

{$ifdef TEST_BOUNDARY} // Validate handling of boundary conditions
  var BoundaryTest := ' Boundary: ';
  if (BlendRegProc(0, clRed32) = clRed32) then
    BoundaryTest := BoundaryTest + 'Pass'
  else
    BoundaryTest := BoundaryTest + 'Fail';
  if (BlendRegProc(clBlue32, clRed32) = clBlue32) then
    BoundaryTest := BoundaryTest + ', Pass'
  else
    BoundaryTest := BoundaryTest + ', Fail';
  state.SetLabel(BoundaryTest);
{$endif}

{$ifdef TEST_REFERENCE}
  var Failures := 0;
  var MaxDiff := 0;
  var AlphaFailures := 0;
{$endif}

  for var _ in state do
  begin
{$ifdef TEST_OPAQUE} // Benchmark blend opaque onto opaque
    var Alpha := 255;
    for var xxx := 0 to 255 do
{$else}
    for var Alpha := 0 to 255 do
{$endif}
      for var F := 0 to $FF do
      begin
        var ColorFG: TColor32 := (Alpha shl 24) or F or (F shl 8) or (F shl 16);
        for var B := 0 to $FF do
        begin
          var ColorBG: TColor32 := $FF000000 or B or (B shl 8) or (B shl 16);

          var Actual: TColor32Entry := TColor32Entry(BlendRegProc(ColorFG, ColorBG));

{$ifdef TEST_REFERENCE}
          var Expected: TColor32Entry := TColor32Entry(BlendReg_Reference(ColorFG, ColorBG));
          if (Actual.ARGB <> Expected.ARGB) then
          begin
            if (Actual.A <> 255) then
              Inc(AlphaFailures);

            var Diff := Abs(Actual.R-Expected.R);
            if (Diff <> 0) then
            begin
              MaxDiff := Max(MaxDiff, Diff);
              Inc(Failures);
            end;

            Diff := Abs(Actual.G-Expected.G);
            if (Diff <> 0) then
            begin
              MaxDiff := Max(MaxDiff, Diff);
              Inc(Failures);
            end;

            Diff := Abs(Actual.B-Expected.B);
            if (Diff <> 0) then
            begin
              MaxDiff := Max(MaxDiff, Diff);
              Inc(Failures);
            end;
          end;
{$endif}
        end;
      end;
  end;
{$ifdef TEST_REFERENCE}
  if (Failures > 0) or (AlphaFailures > 0) then
    state.SetLabel(Format(' Failures: %10.0n (%4.1n%%%%), Max: %d, Alpha: %.0n', [Failures * 1.0, 100/(state.Iterations*256*256*256*3)*Failures, MaxDiff, AlphaFailures * 1.0]));
{$endif}
end;

procedure Main;
begin
  Spring.Benchmark.benchmark_format_args := False;

  var Binding := BlendRegistry.FindBinding('BlendReg');
  Assert(Binding <> nil);

  for var Implement in Binding do
  begin
    var bm := Spring.Benchmark.Benchmark(BM_BlendReg, Implement.Name).Args([Int64(Implement.Proc)]);
    bm.TimeUnit(kMillisecond);
{$if (not defined(TEST_REFERENCE)) and (not defined(TEST_BOUNDARY))} // No point in waiting 10 seconds when we can't use the timing
    bm.MinTime(10); // seconds
{$ifend}
  end;

  Spring.Benchmark.Benchmark_Main;
end;

begin
  try
    Main;
    WriteLn('Done');
    ReadLn;
  except
    on E: Exception do
      Writeln(E.ClassName, ': ', E.Message);
  end;
end.
