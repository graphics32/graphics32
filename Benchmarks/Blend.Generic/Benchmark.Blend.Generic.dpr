program Benchmark.Blend.Generic;

{-$define GR32_BLEND_EXPERIMENTAL}

{$APPTYPE CONSOLE}

{$I GR32.inc}

uses
  SysUtils,
  StrUtils,
  Spring.Benchmark,
  GR32,
  GR32_Blend,
  GR32.Blend.Pascal,
  GR32.Blend.Assembler,
  GR32.Blend.SSE2
{$ifdef GR32_BLEND_EXPERIMENTAL}
  , GR32.Blend.Experimental in 'GR32.Blend.Experimental.pas'
{$endif};

//------------------------------------------------------------------------------
// TBlendMem
//------------------------------------------------------------------------------
procedure BM_BlendMem(const state: TState);
begin
  var BlendMemProc := TBlendMem(state[0]);

  for var _ in state do
  begin
    for var F := 0 to $2FFF do
    begin
      var ColorFG: TColor32 := F or (F shl 16);
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B shl 24);
        BlendMemProc(ColorFG, ColorBG);
      end;
    end;
  end;
end;

procedure BM_BlendMemExit(const state: TState);
begin
  var BlendMemProc := TBlendMem(state[0]);

  for var _ in state do
  begin
    for var F_A: byte in [0, $80, $FF] do
    for var F := 0 to $2FF do
    begin
      var ColorFG: TColor32 := F or (F shl 16) or (F_A shl 24);
      for var B_A: byte in [0, $80, $FF] do
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B_A shl 24);
        BlendMemProc(ColorFG, ColorBG);
      end;
    end;
  end;
end;

//------------------------------------------------------------------------------
// TBlendMems
//------------------------------------------------------------------------------
procedure BM_BlendMems(const state: TState);
const
  Count = $3000;
begin
  var BlendMemsProc := TBlendMems(state[0]);

  var ColorBG: PColor32Array;
  GetMem(ColorBG, Count*SizeOf(TColor32));

  for var B := 0 to Count-1 do
    ColorBG[B] := TColor32(($FFFF-B) or (($FFFF-B) shl 16));

  for var _ in state do
  begin
    for var n := 0 to 999 do
    begin
      var F := n * $C; // 0..$2FF4, same range as the other benchmarks
      var ColorFG: TColor32 := F or (F shl 16);
      BlendMemsProc(ColorFG, PColor32(ColorBG), Count);
    end;
  end;

  FreeMem(ColorBG);
end;

procedure BM_BlendMemsExit(const state: TState);
const
  Count = $3000;
begin
  var BlendMemsProc := TBlendMems(state[0]);

  var ColorBG: PColor32Array;
  GetMem(ColorBG, Count*SizeOf(TColor32));

  for var B := 0 to Count-1 do
    ColorBG[B] := TColor32(($FFFF-B) or (($FFFF-B) shl 16));

  for var _ in state do
  begin
    for var F_A: byte in [0, $80, $FF] do
      for var B_A: byte in [0, $80, $FF] do
      begin
        state.PauseTiming;
        begin

          for var B := 0 to Count-1 do
            ColorBG[B] := ColorBG[B] and $00FFFFFF or (B_A shl 24);

        end;
        state.ResumeTiming;

        var ColorFG: TColor32 := TColor32($2FFF or ($2FFF shl 16)) and $00FFFFFF or (F_A shl 24);
        BlendMemsProc(ColorFG, PColor32(ColorBG), Count);
      end;
  end;

  FreeMem(ColorBG);
end;

//------------------------------------------------------------------------------
// TBlendMemEx
//------------------------------------------------------------------------------
procedure BM_BlendMemEx(const state: TState);
const
  M = $80;
begin
  var BlendMemExProc := TBlendMemEx(state[0]);

  for var _ in state do
  begin
    for var F := 0 to $2FFF do
    begin
      var ColorFG: TColor32 := F or (F shl 16);
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B shl 24);
        BlendMemExProc(ColorFG, ColorBG, M);
      end;
    end;
  end;
end;

procedure BM_BlendMemExExit(const state: TState);
const
  M = $80;
begin
  var BlendMemExProc := TBlendMemEx(state[0]);

  for var _ in state do
  begin
    for var F_A: byte in [0, $80, $FF] do
    for var F := 0 to $2FF do
    begin
      var ColorFG: TColor32 := F or (F shl 16) or (F_A shl 24);
      for var B_A: byte in [0, $80, $FF] do
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B_A shl 24);
        BlendMemExProc(ColorFG, ColorBG, M);
      end;
    end;
  end;
end;

//------------------------------------------------------------------------------
// TBlendReg
//------------------------------------------------------------------------------
procedure BM_BlendReg(const state: TState);
begin
  var BlendRegProc: TBlendReg := TBlendReg(state[0]);

  for var _ in state do
  begin
    for var F := 0 to $2FFF do
    begin
      var ColorFG: TColor32 := F or (F shl 16);
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B shl 24);
        BlendRegProc(ColorFG, ColorBG);
      end;
    end;
  end;
end;

procedure BM_BlendRegExit(const state: TState);
begin
  var BlendRegProc: TBlendReg := TBlendReg(state[0]);

  for var _ in state do
  begin
    for var F_A: byte in [0, $80, $FF] do
    for var F := 0 to $2FF do
    begin
      var ColorFG: TColor32 := F or (F shl 16) or (F_A shl 24);
      for var B_A: byte in [0, $80, $FF] do
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B_A shl 24);
        BlendRegProc(ColorFG, ColorBG);
      end;
    end;
  end;
end;

//------------------------------------------------------------------------------
// TBlendRegEx
//------------------------------------------------------------------------------
procedure BM_BlendRegEx(const state: TState);
const
  M = $80;
begin
  var BlendRegExProc: TBlendRegEx := TBlendRegEx(state[0]);

  for var _ in state do
  begin
    for var F := 0 to $2FFF do
    begin
      var ColorFG: TColor32 := F or (F shl 16);
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B shl 24);
        BlendRegExProc(ColorFG, ColorBG, M);
      end;
    end;
  end;
end;

procedure BM_BlendRegExExit(const state: TState);
const
  M = $80;
begin
  var BlendRegExProc: TBlendRegEx := TBlendRegEx(state[0]);

  for var _ in state do
  begin
    for var F_A: byte in [0, $80, $FF] do
    for var F := 0 to $2FF do
    begin
      var ColorFG: TColor32 := F or (F shl 16) or (F_A shl 24);
      for var B_A: byte in [0, $80, $FF] do
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B_A shl 24);
        BlendRegExProc(ColorFG, ColorBG, M);
      end;
    end;
  end;
end;

//------------------------------------------------------------------------------
// TBlendLine
//------------------------------------------------------------------------------
procedure BM_BlendLine(const state: TState);
const
  Count = $3000;
begin
  var BlendLineProc := TBlendLine(state[0]);

  var ColorFG: PColor32Array;
  GetMem(ColorFG, Count*SizeOf(TColor32));

  for var F := 0 to Count-1 do
    ColorFG[F] := TColor32(F or (F shl 16));

  var ColorBG: PColor32Array;
  GetMem(ColorBG, Count*SizeOf(TColor32));

  for var B := 0 to Count-1 do
    ColorBG[B] := TColor32(($FFFF-B) or (($FFFF-B) shl 16));

  for var _ in state do
  begin
    for var n := 0 to 999 do
      BlendLineProc(PColor32(ColorFG), PColor32(ColorBG), Count);
  end;

  FreeMem(ColorBG);
  FreeMem(ColorFG);
end;

procedure BM_BlendLineExit(const state: TState);
const
  Count = $3000;
begin
  var BlendLineProc := TBlendLine(state[0]);

  var ColorFG: PColor32Array;
  GetMem(ColorFG, Count*SizeOf(TColor32));

  for var F := 0 to Count-1 do
    ColorFG[F] := TColor32(F or (F shl 16));

  var ColorBG: PColor32Array;
  GetMem(ColorBG, Count*SizeOf(TColor32));

  for var B := 0 to Count-1 do
    ColorBG[B] := TColor32(($FFFF-B) or (($FFFF-B) shl 16));

  for var _ in state do
  begin
    for var F_A: byte in [0, $80, $FF] do
      for var B_A: byte in [0, $80, $FF] do
      begin
        state.PauseTiming;
        begin

          for var F := 0 to Count-1 do
            ColorFG[F] := ColorFG[F] and $00FFFFFF or (F_A shl 24);

          for var B := 0 to Count-1 do
            ColorBG[B] := ColorBG[B] and $00FFFFFF or (B_A shl 24);

        end;
        state.ResumeTiming;

        BlendLineProc(PColor32(ColorFG), PColor32(ColorBG), Count);
      end;
  end;

  FreeMem(ColorBG);
  FreeMem(ColorFG);
end;

//------------------------------------------------------------------------------
// TBlendLineEx
//------------------------------------------------------------------------------
procedure BM_BlendLineEx(const state: TState);
const
  Count = $3000;
  M = $80;
begin
  var BlendLineExProc := TBlendLineEx(state[0]);

  var ColorFG: PColor32Array;
  GetMem(ColorFG, Count*SizeOf(TColor32));

  for var F := 0 to Count-1 do
    ColorFG[F] := TColor32(F or (F shl 16));

  var ColorBG: PColor32Array;
  GetMem(ColorBG, Count*SizeOf(TColor32));

  for var B := 0 to Count-1 do
    ColorBG[B] := TColor32(($FFFF-B) or (($FFFF-B) shl 16));

  for var _ in state do
  begin
    for var n := 0 to 999 do
      BlendLineExProc(PColor32(ColorFG), PColor32(ColorBG), Count, M);
  end;

  FreeMem(ColorBG);
  FreeMem(ColorFG);
end;

procedure BM_BlendLineExExit(const state: TState);
const
  Count = $3000;
  M = $80;
begin
  var BlendLineExProc := TBlendLineEx(state[0]);

  var ColorFG: PColor32Array;
  GetMem(ColorFG, Count*SizeOf(TColor32));

  for var F := 0 to Count-1 do
    ColorFG[F] := TColor32(F or (F shl 16));

  var ColorBG: PColor32Array;
  GetMem(ColorBG, Count*SizeOf(TColor32));

  for var B := 0 to Count-1 do
    ColorBG[B] := TColor32(($FFFF-B) or (($FFFF-B) shl 16));

  for var _ in state do
  begin
    for var F_A: byte in [0, $80, $FF] do
      for var B_A: byte in [0, $80, $FF] do
      begin
        state.PauseTiming;
        begin

          for var F := 0 to Count-1 do
            ColorFG[F] := ColorFG[F] and $00FFFFFF or (F_A shl 24);

          for var B := 0 to Count-1 do
            ColorBG[B] := ColorBG[B] and $00FFFFFF or (B_A shl 24);

        end;
        state.ResumeTiming;

        BlendLineExProc(PColor32(ColorFG), PColor32(ColorBG), Count, M);
      end;
  end;

  FreeMem(ColorBG);
  FreeMem(ColorFG);
end;

//------------------------------------------------------------------------------
// TBlendLineRGB
//------------------------------------------------------------------------------
procedure BM_BlendLineRGB(const state: TState);
const
  Count = $3000;
  Color = $FF204080;
begin
  var BlendLineRGBProc := TBlendLineRGB(state[0]);

  var Weights: PByteArray;
  GetMem(Weights, Count*3+1);

  for var W := 0 to Count*3 do
    case (W div 24) mod 4 of
      0: Weights[W] := 0;
      1: Weights[W] := $FF;
    else
      Weights[W] := Byte(W * 37);
    end;

  var ColorBG: PColor32Array;
  GetMem(ColorBG, Count*SizeOf(TColor32));

  for var B := 0 to Count-1 do
    ColorBG[B] := TColor32(($FFFF-B) or (($FFFF-B) shl 16));

  for var _ in state do
  begin
    for var n := 0 to 999 do
      BlendLineRGBProc(Weights, PColor32(ColorBG), Color, Count);
  end;

  FreeMem(ColorBG);
  FreeMem(Weights);
end;

procedure BM_BlendLineRGBExit(const state: TState);
const
  Count = $3000;
  Color = $FF204080;
begin
  var BlendLineRGBProc := TBlendLineRGB(state[0]);

  var Weights: PByteArray;
  GetMem(Weights, Count*3+1);

  var ColorBG: PColor32Array;
  GetMem(ColorBG, Count*SizeOf(TColor32));

  for var B := 0 to Count-1 do
    ColorBG[B] := TColor32(($FFFF-B) or (($FFFF-B) shl 16));

  for var _ in state do
  begin
    for var W_A: byte in [0, $FF] do
    begin
      state.PauseTiming;
      FillChar(Weights^, Count*3+1, W_A);
      state.ResumeTiming;

      BlendLineRGBProc(Weights, PColor32(ColorBG), Color, Count);
    end;
  end;

  FreeMem(ColorBG);
  FreeMem(Weights);
end;

//------------------------------------------------------------------------------
// TBlendReg (F is color, B is weight)
//------------------------------------------------------------------------------
procedure BM_BlendRegWeight(const state: TState);
begin
  var BlendRegProc: TBlendReg := TBlendReg(state[0]);

  for var _ in state do
  begin
    for var F := 0 to $2FFF do
    begin
      var ColorFG: TColor32 := F or (F shl 16);
      for var B := 0 to $FF do
      begin
        BlendRegProc(ColorFG, B);
      end;
    end;
  end;
end;


//------------------------------------------------------------------------------
// TBlendRegRGB / TBlendMemRGB (W = separate weights for R, G and B)
//------------------------------------------------------------------------------
procedure BM_BlendRegRGB(const state: TState);
begin
  var BlendRegRGBProc: TBlendRegRGB := TBlendRegRGB(state[0]);

  for var _ in state do
  begin
    for var F := 0 to $2FFF do
    begin
      var ColorFG: TColor32 := F or (F shl 16) or $FF000000;
      var W: Cardinal := (Cardinal(F) * $00010307) and $00FFFFFF;
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B shl 24);
        BlendRegRGBProc(ColorFG, ColorBG, W xor Cardinal(B));
      end;
    end;
  end;
end;

procedure BM_BlendMemRGB(const state: TState);
begin
  var BlendMemRGBProc: TBlendMemRGB := TBlendMemRGB(state[0]);

  for var _ in state do
  begin
    for var F := 0 to $2FFF do
    begin
      var ColorFG: TColor32 := F or (F shl 16) or $FF000000;
      var W: Cardinal := (Cardinal(F) * $00010307) and $00FFFFFF;
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B shl 24);
        BlendMemRGBProc(ColorFG, ColorBG, W xor Cardinal(B));
      end;
    end;
  end;
end;

//------------------------------------------------------------------------------
// TCombineReg / TCombineMem (W = weight of X, 0..255)
//------------------------------------------------------------------------------
procedure BM_CombineReg(const state: TState);
begin
  var CombineRegProc: TCombineReg := TCombineReg(state[0]);

  for var _ in state do
  begin
    for var F := 0 to $2FFF do
    begin
      var ColorFG: TColor32 := F or (F shl 16);
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B shl 24);
        CombineRegProc(ColorFG, ColorBG, Cardinal(F + B) and $FF);
      end;
    end;
  end;
end;

procedure BM_CombineMem(const state: TState);
begin
  var CombineMemProc: TCombineMem := TCombineMem(state[0]);

  for var _ in state do
  begin
    for var F := 0 to $2FFF do
    begin
      var ColorFG: TColor32 := F or (F shl 16);
      for var B := 0 to $FF do
      begin
        var ColorBG: TColor32 := B or (B shl 8) or (B shl 16) or (B shl 24);
        CombineMemProc(ColorFG, ColorBG, Cardinal(F + B) and $FF);
      end;
    end;
  end;
end;

//------------------------------------------------------------------------------
// TScaleMems
//------------------------------------------------------------------------------
procedure BM_ScaleMems(const state: TState);
const
  Count = $3000;
begin
  var ScaleMemsProc := TScaleMems(state[0]);

  var Source: PColor32Array;
  GetMem(Source, Count*SizeOf(TColor32));

  for var i := 0 to Count-1 do
    Source[i] := TColor32(i or (i shl 16) or (($FF - (i and $7F)) shl 24));

  var Pixels: PColor32Array;
  GetMem(Pixels, Count*SizeOf(TColor32));

  for var _ in state do
  begin
    for var n := 0 to 999 do
    begin
      // Weight 223..254, so the colors do not fade to 0; refresh them every 8 calls
      if (n and 7 = 0) then
      begin
        state.PauseTiming;
        Move(Source^, Pixels^, Count*SizeOf(TColor32));
        state.ResumeTiming;
      end;
      ScaleMemsProc(PColor32(Pixels), Count, 223 + Cardinal(n and 31));
    end;
  end;

  FreeMem(Pixels);
  FreeMem(Source);
end;


procedure Main;
begin
  Spring.Benchmark.benchmark_format_args := False;
  Spring.Benchmark.benchmark_strict_parameters := False; // We need to be able to handle our own command line parameters

  var MinTime: integer := 10;
  var s: string;
  if (FindCmdLineSwitch('benchmark', s, True, [clstValueAppended])) then
    MinTime := StrToIntDef(s, MinTime);

  var Target: string := '';
  FindCmdLineSwitch('target', Target, True, [clstValueAppended]);

  (*
  ** BlendMem/MergeMem
  *)
  for var Name in ['BlendMem', 'MergeMem'] do
  begin
    if (Target <> '') and (not SameText(Target, Name)) then
      continue;

    var Binding := BlendRegistry.FindBinding(Name);
    Assert(Binding <> nil);

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendMem, Implement.Name).Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendMemExit, Implement.Name+'(early exit)').Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;
  end;

  (*
  ** BlendMems/MergeMems
  *)
  for var Name in ['BlendMems', 'MergeMems'] do
  begin
    if (Target <> '') and (not SameText(Target, Name)) then
      continue;

    var Binding := BlendRegistry.FindBinding(Name);
    Assert(Binding <> nil);

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendMems, Implement.Name).Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendMemsExit, Implement.Name+'(early exit)').Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;
  end;

  (*
  ** BlendMemEx/MergeMemEx
  *)
  for var Name in ['BlendMemEx', 'MergeMemEx'] do
  begin
    if (Target <> '') and (not SameText(Target, Name)) then
      continue;

    var Binding := BlendRegistry.FindBinding(Name);
    Assert(Binding <> nil);

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendMemEx, Implement.Name).Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendMemExExit, Implement.Name+'(early exit)').Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;
  end;

  (*
  ** BlendLine/MergeLine
  *)
  for var Name in ['BlendLine', 'MergeLine'] do
  begin
    if (Target <> '') and (not SameText(Target, Name)) then
      continue;

    var Binding := BlendRegistry.FindBinding(Name);
    Assert(Binding <> nil);

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendLine, Implement.Name).Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendLineExit, Implement.Name+'(early exit)').Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;
  end;

  (*
  ** BlendLineEx/MergeLineEx
  *)
  for var Name in ['BlendLineEx', 'MergeLineEx'] do
  begin
    if (Target <> '') and (not SameText(Target, Name)) then
      continue;

    var Binding := BlendRegistry.FindBinding(Name);
    Assert(Binding <> nil);

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendLineEx, Implement.Name).Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendLineExExit, Implement.Name+'(early exit)').Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;
  end;

  (*
  ** BlendLineRGB
  *)
  for var Name in ['BlendLineRGB'] do
  begin
    if (Target <> '') and (not SameText(Target, Name)) then
      continue;

    var Binding := BlendRegistry.FindBinding(Name);
    Assert(Binding <> nil);

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendLineRGB, Implement.Name).Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendLineRGBExit, Implement.Name+'(early exit)').Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;
  end;

  (*
  ** BlendReg/MergeReg
  *)
  for var Name in [
    'BlendReg', 'MergeReg',
    'ColorAdd', 'ColorSub', 'ColorDiv', 'ColorModulate', 'ColorMax', 'ColorMin', 'ColorDifference',
    'ColorAverage', 'ColorExclusion', 'ColorScreen', 'ColorDodge', 'ColorBurn',
    'BlendColorAdd', 'BlendColorModulate'
    ] do
  begin
    if (Target <> '') and (not SameText(Target, Name)) then
      continue;

    var Binding := BlendRegistry.FindBinding(Name);
    Assert(Binding <> nil);

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendReg, Implement.Name).Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendRegExit, Implement.Name+'(early exit)').Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;
  end;

  (*
  ** BlendRegEx/MergeRegEx
  *)
  for var Name in ['BlendRegEx', 'MergeRegEx'] do
  begin
    if (Target <> '') and (not SameText(Target, Name)) then
      continue;

    var Binding := BlendRegistry.FindBinding(Name);
    Assert(Binding <> nil);

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendRegEx, Implement.Name).Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendRegExExit, Implement.Name+'(early exit)').Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;
  end;

  (*
  ** BlendRegRGB, BlendMemRGB, CombineReg, CombineMem, ScaleMems
  *)
  for var Name in ['BlendRegRGB', 'BlendMemRGB', 'CombineReg', 'CombineMem', 'ScaleMems'] do
  begin
    if (Target <> '') and (not SameText(Target, Name)) then
      continue;

    var Binding := BlendRegistry.FindBinding(Name);
    Assert(Binding <> nil);

    for var Implement in Binding do
    begin
      var bm: TBenchmark;
      if (Name = 'BlendRegRGB') then
        bm := Spring.Benchmark.Benchmark(BM_BlendRegRGB, Implement.Name)
      else
      if (Name = 'BlendMemRGB') then
        bm := Spring.Benchmark.Benchmark(BM_BlendMemRGB, Implement.Name)
      else
      if (Name = 'CombineReg') then
        bm := Spring.Benchmark.Benchmark(BM_CombineReg, Implement.Name)
      else
      if (Name = 'CombineMem') then
        bm := Spring.Benchmark.Benchmark(BM_CombineMem, Implement.Name)
      else
        bm := Spring.Benchmark.Benchmark(BM_ScaleMems, Implement.Name);
      bm.Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;
  end;

  (*
  ** ColorScale
  *)
  for var Name in [
    'ColorScale', 'LightenReg'
    ] do
  begin
    if (Target <> '') and (not SameText(Target, Name)) then
      continue;

    var Binding := BlendRegistry.FindBinding(Name);
    Assert(Binding <> nil);

    for var Implement in Binding do
    begin
      var bm := Spring.Benchmark.Benchmark(BM_BlendRegWeight, Implement.Name).Args([Int64(Implement.Proc)]);
      bm.MinTime(MinTime); // seconds
      bm.TimeUnit(kMillisecond);
    end;
  end;

  Spring.Benchmark.Benchmark_Main;
end;

begin
  try
    Main;
    WriteLn('Done');
  except
    on E: Exception do
      Writeln(E.ClassName, ': ', E.Message);
  end;
  ReadLn;
end.

