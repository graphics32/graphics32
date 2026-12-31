unit GR32_Blend;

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
 * The Original Code is Graphics32
 *
 * The Initial Developer of the Original Code is
 * Alex A. Denisov
 *
 * Portions created by the Initial Developer are Copyright (C) 2000-2009
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

uses
  GR32,
  GR32_Bindings;


//------------------------------------------------------------------------------
//
//      Alpha Composition
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// Blend
//------------------------------------------------------------------------------
//
// The Blend operation mixes a foreground color (F) onto a background color (B),
// using the alpha channel value of F:
//
//   Result Z = Fa * (Fargb - Bargb) + Bargb
//            = Fa * Fargb + (1 - Fa) * Bargb
//
// The background color is assumed to be fully opaque (i.e. Ba=255).
// If the alpha of the background is to be taken into account, the Merge
// operation should be used instead.
//
// The blend operation is commonly just referred to as "alpha blending".
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// Merge
//------------------------------------------------------------------------------
//
// The Merge operation is based on a formula described in a paper by Bruce
// Wallace in 1981.
//
// Merging is associative, that is, A over (B over C) = (A over B) over C.
//
// The formula is,
//
//      Ra = Fa + Ba * (1 - Fa)
//      Rc = (Fa * (Fc - Bc * Ba) + Bc * Ba) / Ra
//
//    where
//
//      Rc is the resultant color,
//      Ra is the resultant alpha,
//      Fc is the foreground color,
//      Fa is the foreground alpha,
//      Bc is the background color,
//      Ba is the background alpha.
//
//    Implementation:
//
//      Ra := 1 - (1 - Fa) * (1 - Ba);
//      Wa := Fa / Ra;
//      Rc := Bc + Wa * (Fc - Bc);
//
//      (1 - Fa) * (1 - Ba) = 1 - Fa - Ba + Fa * Ba = (1 - Ra)
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// Combine
//------------------------------------------------------------------------------
//
// The Combine operation performs linear interpolation, commonly referred to as
// "Lerp", between two colors (X and Y), given a weight (W):
//
//   Result Z = W * X + (1 - W) * Y
//            = W * (X - Y) + Y
//
// All channels are combined, including the alpha channel.
//
//------------------------------------------------------------------------------


//------------------------------------------------------------------------------
//
//      Function Prototypes
//
//------------------------------------------------------------------------------
type
//------------------------------------------------------------------------------
// Blend & Merge
//------------------------------------------------------------------------------
  TBlendReg    = function(F, B: TColor32): TColor32;
  TBlendMem    = procedure(F: TColor32; var B: TColor32);
  TBlendMems   = procedure(F: TColor32; B: PColor32; Count: Integer);
  TBlendRegEx  = function(F, B: TColor32; M: Cardinal): TColor32;
  TBlendMemEx  = procedure(F: TColor32; var B: TColor32; M: Cardinal);
  TBlendRegRGB = function(F, B: TColor32; W: Cardinal): TColor32;
  TBlendMemRGB = procedure(F: TColor32; var B: TColor32; W: Cardinal);
{$IFDEF TEST_BLENDMEMRGB128SSE4}
  TBlendMemRGB128 = procedure(F: TColor32; var B: TColor32; W: UInt64);
{$ENDIF}
  TBlendLine   = procedure(Src, Dst: PColor32; Count: Integer);
  TBlendLineEx = procedure(Src, Dst: PColor32; Count: Integer; M: Cardinal);
  TBlendLineRGB = procedure(Weights: Pointer; Dst: PColor32; Color: TColor32; Count: Integer);
  TBlendLine1  = TBlendMems deprecated 'Use TBlendMems';
//------------------------------------------------------------------------------
// Combine
//------------------------------------------------------------------------------
  TCombineReg  = function(X, Y: TColor32; W: Cardinal): TColor32;
  TCombineMem  = procedure(X: TColor32; var Y: TColor32; W: Cardinal);
  TCombineLine = procedure(Src, Dst: PColor32; Count: Integer; W: Cardinal);
//------------------------------------------------------------------------------
// Misc
//------------------------------------------------------------------------------
  TLightenReg  = function(C: TColor32; Amount: Integer): TColor32;
  TScaleMems = procedure(Dst: PColor32; Count: Integer; Weight: Cardinal);
//------------------------------------------------------------------------------
// Misc
//------------------------------------------------------------------------------
  TPremultiplyMem = procedure(Pixels: PColor32; Count: Integer);
  TPremultiplyLine = procedure(Src, Dst: PColor32; Count: Integer);


//------------------------------------------------------------------------------
//
//      Function variables (i.e. delegates)
//
//------------------------------------------------------------------------------
var
//------------------------------------------------------------------------------
// Blend
//------------------------------------------------------------------------------
  BlendReg: TBlendReg;
  BlendMem: TBlendMem;
  BlendMems: TBlendMems;

  BlendRegEx: TBlendRegEx;
  BlendMemEx: TBlendMemEx;

  BlendRegRGB: TBlendRegRGB;
  BlendMemRGB: TBlendMemRGB;
{$IFDEF TEST_BLENDMEMRGB128SSE4}
  BlendMemRGB128: TBlendMemRGB128;
{$ENDIF}

  BlendLine: TBlendLine;
  BlendLineEx: TBlendLineEx;
  BlendLineRGB: TBlendLineRGB;

//------------------------------------------------------------------------------
// Merge
//------------------------------------------------------------------------------
  MergeReg: TBlendReg;
  MergeMem: TBlendMem;
  MergeMems: TBlendMems;

  MergeRegEx: TBlendRegEx;
  MergeMemEx: TBlendMemEx;

  MergeLine: TBlendLine;
  MergeLineEx: TBlendLineEx;

//------------------------------------------------------------------------------
// Combine
//------------------------------------------------------------------------------
  CombineReg: TCombineReg;
  CombineMem: TCombineMem;
  CombineLine: TCombineLine;

//------------------------------------------------------------------------------
// Color algebra
//------------------------------------------------------------------------------
  ColorAdd: TBlendReg;
  ColorSub: TBlendReg;
  ColorDiv: TBlendReg;
  ColorModulate: TBlendReg;
  ColorMax: TBlendReg;
  ColorMin: TBlendReg;
  ColorDifference: TBlendReg;
  ColorAverage: TBlendReg;
  ColorExclusion: TBlendReg;
  ColorScale: TBlendReg;
  ColorScreen: TBlendReg;
  ColorDodge: TBlendReg;
  ColorBurn: TBlendReg;

//------------------------------------------------------------------------------
// Blended color algebra
//------------------------------------------------------------------------------
  BlendColorAdd: TBlendReg;
  BlendColorModulate: TBlendReg;

//------------------------------------------------------------------------------
// Misc
//------------------------------------------------------------------------------
  LightenReg: TLightenReg;
  Lighten: TLightenReg absolute LightenReg; // Lighten is an alias for LightenReg
  ScaleMems: TScaleMems;

//------------------------------------------------------------------------------
// Premultiply/Unpremultiply
//------------------------------------------------------------------------------
// Alpha Premultiplication:
//   In a premultiplied alpha color format, the RGB components are multiplied
//   by the alpha component:
//
//     C' = C * A
//
//     C' = (C * A + 127) div 255
//
//   This operation is commonly used to simplify compositing and filtering.
//
// Alpha Unpremultiplication:
//   Converts premultiplied alpha colors back to straight alpha:
//
//     C = C' / A
//
//     C = (C' * 255 + A/2) div A
//
//   RGB result is defined as 0 if A = 0.
//
// The original Alpha channel is always preserved for both premultiplication and
// unpremultiplication.
//------------------------------------------------------------------------------
  PremultiplyMem: TPremultiplyMem;
  UnpremultiplyMem: TPremultiplyMem;
  PremultiplyLine: TPremultiplyLine;
  UnpremultiplyLine: TPremultiplyLine;

//------------------------------------------------------------------------------
//
//      Access to alpha composite functions corresponding to a combine mode
//
//------------------------------------------------------------------------------
type
  PBlendReg = ^TBlendReg;
  PBlendMem = ^TBlendMem;
  PBlendRegEx = ^TBlendRegEx;
  PBlendMemEx = ^TBlendMemEx;
  PBlendLine = ^TBlendLine;
  PBlendLineEx = ^TBlendLineEx;

  TBlendRegCombineModeArray = array[TCombineMode] of PBlendReg;
  TBlendMemCombineModeArray = array[TCombineMode] of PBlendMem;
  TBlendRegExCombineModeArray = array[TCombineMode] of PBlendRegEx;
  TBlendMemExCombineModeArray = array[TCombineMode] of PBlendMemEx;
  TBlendLineCombineModeArray = array[TCombineMode] of PBlendLine;
  TBlendLineExCombineModeArray = array[TCombineMode] of PBlendLineEx;

const
  BLEND_REG: TBlendRegCombineModeArray = ((@@BlendReg),(@@MergeReg));
  BLEND_MEM: TBlendMemCombineModeArray = ((@@BlendMem),(@@MergeMem));
  BLEND_REG_EX: TBlendRegExCombineModeArray = ((@@BlendRegEx),(@@MergeRegEx));
  BLEND_MEM_EX: TBlendMemExCombineModeArray = ((@@BlendMemEx),(@@MergeMemEx));
  BLEND_LINE: TBlendLineCombineModeArray = ((@@BlendLine),(@@MergeLine));
  BLEND_LINE_EX: TBlendLineExCombineModeArray = ((@@BlendLineEx),(@@MergeLineEx));


//------------------------------------------------------------------------------
//
//      Function bindings
//
//------------------------------------------------------------------------------
function BlendRegistry: TFunctionRegistry;

const
  FID_EMMS              = 0 deprecated;
  FID_MERGEREG          = 1;
  FID_MERGEMEM          = 2;
  FID_MERGELINE         = 3;
  FID_MERGEMEMS         = 4;
  FID_MERGELINE1        = FID_MERGEMEMS deprecated;
  FID_MERGEREGEX        = 5;
  FID_MERGEMEMEX        = 6;
  FID_MERGELINEEX       = 7;
  FID_COMBINEREG        = 8;
  FID_COMBINEMEM        = 9;
  FID_COMBINELINE       = 10;

  FID_BLENDREG          = 11;
  FID_BLENDMEM          = 12;
  FID_BLENDMEMS         = 13;
  FID_BLENDLINE         = 14;
  FID_BLENDREGEX        = 15;
  FID_BLENDMEMEX        = 16;
  FID_BLENDLINEEX       = 17;
  FID_BLENDLINE1        = 18 deprecated;

  FID_COLORMAX          = 19;
  FID_COLORMIN          = 20;
  FID_COLORAVERAGE      = 21;
  FID_COLORADD          = 22;
  FID_COLORSUB          = 23;
  FID_COLORDIV          = 24;
  FID_COLORMODULATE     = 25;
  FID_COLORDIFFERENCE   = 26;
  FID_COLOREXCLUSION    = 27;
  FID_COLORSCALE        = 28;
  FID_COLORSCREEN       = 29;
  FID_COLORDODGE        = 30;
  FID_COLORBURN         = 31;
  FID_BLENDCOLORADD     = 32;
  FID_BLENDCOLORMODULATE= 33;
  FID_LIGHTEN           = 34;

  FID_BLENDREGRGB       = 35;
  FID_BLENDMEMRGB       = 36;
{$IFDEF TEST_BLENDMEMRGB128SSE4}
  FID_BLENDMEMRGB128    = 37;
{$ENDIF}
  FID_BLENDLINERGB      = 38;


//------------------------------------------------------------------------------
//
//      Blending related lookup tables
//
//------------------------------------------------------------------------------
type
  TLUT8 = array[byte] of byte;
  PLUT8 = ^TLUT8;
  TLUT88 = array [byte] of TLUT8;

var
  //
  // DivMul255Table contains the result of a *division* of two values, specified
  // in the byte range:
  //
  //   DivMul255Table[a, b] = Round(b * 255 / a)
  //
  // It is commonly used to perform the division of the merge operation:
  //
  //   ResultColor = DivMul255Table[ResultAlpha, Color] = Color / ResultAlpha
  //
  // or unpremultiplication:
  //
  //   Color = DivMul255Table[Alpha, PremultColor] = PremultColor / Alpha
  //
  {$REGION 'Documentation'}
  /// <summary>
  /// DivMul255Table[a, b] = Round(b * 255 / a)
  /// </summary>
  {$ENDREGION}
  DivMul255Table: TLUT88;

  //
  // MulDiv255Table contains the result of a *multiplication* of two values,
  // specified in the byte range:
  //
  //   MulDiv255Table[a, b] = Round(a * b / 255)
  //
  // It is commonly used to perform the multiplications of the blend or merge operations:
  //
  //   TempColor = MulDiv255Table[Color, Alpha] = Color * Alpha
  //
  // or premultiplication:
  //
  //   PremultColor = MulDiv255Table[Color, Alpha] = Color * Alpha
  //
  {$REGION 'Documentation'}
  /// <summary>
  /// MulDiv255Table[a, b] = Round(a * b / 255)
  /// </summary>
  {$ENDREGION}
  MulDiv255Table: TLUT88;

  //
  // MergeInvWeightTable contains the inverse weight of the merge operation,
  // scaled to 256 and calculated from the exact (unrounded) result alpha:
  //
  //   Ra = Fa + Ba * (255 - Fa) / 255
  //   MergeInvWeightTable[Fa, Ba] = 256 - Round(Fa * 256 / Ra)
  //
  // It is used to merge the color channels with a single rounding:
  //
  //   ResultColor = (F * (256 - InvW) + B * InvW + 128) shr 8
  //
  // The entries for Fa = 0 are not used.
  //
  {$REGION 'Documentation'}
  /// <summary>
  /// MergeInvWeightTable[Fa, Ba] = 256 - Round(Fa * 256 / (Fa + Ba * (255 - Fa) / 255))
  /// </summary>
  {$ENDREGION}
  MergeInvWeightTable: TLUT88;


// RcTable and DivTable are the old names of the above two tables.
// They are kept for backward compatibility and should be considered deprecated.
var
  RcTable: TLUT88 absolute DivMul255Table;
  DivTable: TLUT88 absolute MulDiv255Table;


//------------------------------------------------------------------------------

type
  TMultEntry = array[0..3] of TColor32Entry;
  PMultEntry = ^TMultEntry;
  TMultTable = array[byte] of TMultEntry;
  PMultTable = ^TMultTable;

var
  //
  // alpha_ptr: Pointer to a 16-byte aligned array[256] of 4 cardinal values.
  // The table is used to implement vectorized division by 255 in SIMD functions:
  //
  //   (x div 255) = ((x + 128) shr 8)
  //               = ((alpha_ptr[x] + bias_ptr^) shr 8)
  //
  alpha_ptr: PMultTable;

  //
  // bias_ptr points to the middle entry of the alpha_ptr table.
  // The entry contains the 4 cardinal values 00000080 00000080 00000080 00000080.
  //
  bias_ptr: PMultEntry;


//------------------------------------------------------------------------------
// Premultiply/Unpremultiply utilities
//------------------------------------------------------------------------------
procedure Premultiply32(Bitmap: TCustomBitmap32);
procedure Unpremultiply32(Bitmap: TCustomBitmap32);


//------------------------------------------------------------------------------
//
//      Backward compatibility
//
//------------------------------------------------------------------------------
procedure MergeLine1(F: TColor32; B: PColor32; Count: Integer); {$IFDEF USEINLINING} inline; {$ENDIF} deprecated 'Use MergeMems';
procedure BlendLine1(F: TColor32; B: PColor32; Count: Integer); {$IFDEF USEINLINING} inline; {$ENDIF} deprecated 'Use BlendMems';
procedure EMMS; {$if defined(PUREPASCAL) or ((not defined(TARGET_X64)) and (not defined(TARGET_X86)))} {$IFDEF USEINLINING} inline; {$ENDIF} {$ifend} deprecated 'Graphics32 no longer supports MMX so calling EMMS is not necessary anymore';


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  GR32_System,
  GR32_LowLevel,
{$IFNDEF PUREPASCAL}
  GR32.Blend.Assembler,
{$IFNDEF OMIT_SSE2}
  GR32.Blend.SSE2,
{$ENDIF}
{$ENDIF}
  GR32.Blend.Pascal;


const
  OneOver255x255 = 1 / (255 * 255);

//------------------------------------------------------------------------------
//
//      GenAlphaTable
//
//------------------------------------------------------------------------------
var
  AlphaTable: Pointer;

procedure GenAlphaTable;
var
  i: Integer;
  Color: TColor32Entry;
begin
  GetMem(AlphaTable, SizeOf(TMultTable) + 16); // + 16 bytes for alignment

  // Align to 16 bytes
  alpha_ptr := pointer((NativeUInt(AlphaTable) + $F) and (not $F));

  // Values for division by 255: (x div 255) = ((alpha_ptr[x] + 128) shl 8)
  // Originally 2 entries per value for ASM and MMX.
  // Later expanded to 4 entries per value so the table can also be used with SSE.
  for i := Low(TMultTable) to High(TMultTable) do
  begin
    Color.Planes[0] := i;
    Color.Planes[1] := 0;
    Color.Planes[2] := i;
    Color.Planes[3] := 0;

    alpha_ptr[i][0] := Color;
    alpha_ptr[i][1] := Color;
    alpha_ptr[i][2] := Color;
    alpha_ptr[i][3] := Color;
  end;

  // bias_ptr points to ($80, 0, $80, 0)
  bias_ptr := @alpha_ptr[128][0];
end;

procedure FreeAlphaTable;
begin
  if (AlphaTable <> nil) then
    FreeMem(AlphaTable);
end;


//------------------------------------------------------------------------------
//
//      MakeMergeTables
//
//------------------------------------------------------------------------------
procedure MakeMergeTables;
var
  i, j: Integer;
  Ra: Double;
begin
  for j := 0 to 255 do
  begin
    for i := j to 255 do
    begin
      MulDiv255Table[i, j] := Round(i * j * COne255th);
      if (i <> j) then
        MulDiv255Table[j, i] := MulDiv255Table[i, j]; // a*b = b*a
    end;

    DivMul255Table[0, j] := 0;
    for i := 1 to 255 do
    begin
      if i > j then
        DivMul255Table[i, j] := Round(j * 255 / i)
      else
        DivMul255Table[i, j] := 255;
    end;
  end;

  // MergeInvWeightTable[Fa, Ba]
  FillChar(MergeInvWeightTable[0], SizeOf(TLUT8), 255);
  for i := 1 to 255 do
    for j := 0 to 255 do
    begin
      Ra := 255 - (255 - i) * (255 - j) / 255.0;
      MergeInvWeightTable[i, j] := 256 - Round(i * 256 / Ra);
    end;
end;


//------------------------------------------------------------------------------
//
//      Backward compatibility
//
//------------------------------------------------------------------------------
procedure MergeLine1(F: TColor32; B: PColor32; Count: Integer);
begin
  MergeMems(F, B, Count);
end;

procedure BlendLine1(F: TColor32; B: PColor32; Count: Integer);
begin
  BlendMems(F, B, Count);
end;

{$if defined(PUREPASCAL) or ((not defined(TARGET_X64)) and (not defined(TARGET_X86)))}
procedure EMMS;
begin
end;
{$else}
procedure EMMS; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
  EMMS
end;
{$ifend}


//------------------------------------------------------------------------------
// Premultiply/Unpremultiply utilities
//------------------------------------------------------------------------------
procedure Premultiply32(Bitmap: TCustomBitmap32);
begin
  PremultiplyMem(pointer(Bitmap.Bits), Bitmap.Width*Bitmap.Height);
  Bitmap.Changed;
end;

procedure Unpremultiply32(Bitmap: TCustomBitmap32);
begin
  UnpremultiplyMem(pointer(Bitmap.Bits), Bitmap.Width*Bitmap.Height);
  Bitmap.Changed;
end;



//------------------------------------------------------------------------------
//
//      Binding profiler benchmarks
//
//------------------------------------------------------------------------------
{$if defined(BINDING_PROFILING)}
const
  // Pixel counts sized to fit in L1/L2 cache while giving each Profiler.Next
  // sample >= ~15-20 us even for the fastest SIMD variants (minimizing 100 ns
  // timer quantization noise) and keeping cold-start profiling fast.
  BENCHMARK_REG_COUNT = 16384;
  BENCHMARK_LINE_SLICE = 4096;
  BENCHMARK_LINE_SLICES = 16;
  BENCHMARK_LINE_COUNT = BENCHMARK_LINE_SLICE * BENCHMARK_LINE_SLICES;

var
  // Sink variable to prevent dead-code elimination of pure function results.
  BenchmarkSink: Cardinal;

// Populates a deterministic, representative pixel buffer containing runs of
// transparent (A=0), opaque (A=255), and semi-transparent (A=1..254) pixels
// with varied RGB channels. When Premultiplied is True, RGB <= A is enforced.
procedure InitBenchmarkColors(Dest: PColor32; Count: Integer; Seed: Cardinal; Premultiplied: Boolean = False);
var
  i: Integer;
  State: Cardinal;
  A, R, G, B: Byte;
begin
  State := Seed;
  for i := 0 to Count - 1 do
  begin
    // xorshift32 PRNG
    State := State xor (State shl 13);
    State := State xor (State shr 17);
    State := State xor (State shl 5);

    // 16-pixel runs: 12.5% transparent, 12.5% opaque, 75% semi-transparent
    case (i shr 4) and 7 of
      0: A := 0;
      1: A := 255;
    else
      // Map to 1..254 so general-case alpha path is exercised
      A := Byte(1 + ((State shr 24) mod 254));
    end;

    R := Byte(State shr 16);
    G := Byte(State shr 8);
    B := Byte(State);

    if Premultiplied then
    begin
      R := MulDiv255Table[R, A];
      G := MulDiv255Table[G, A];
      B := MulDiv255Table[B, A];
    end;

    Dest^ := (Cardinal(A) shl 24) or (Cardinal(R) shl 16) or (Cardinal(G) shl 8) or Cardinal(B);
    Inc(Dest);
  end;
end;

//------------------------------------------------------------------------------
// TBlendReg (two TColor32 arguments)
// Shared by: BlendReg, MergeReg, ColorMax, ColorMin, ColorAverage, ColorAdd,
//   ColorSub, ColorDiv, ColorModulate, ColorDifference, ColorExclusion,
//   ColorScreen, ColorDodge, ColorBurn, BlendColorAdd, BlendColorModulate
//------------------------------------------------------------------------------
procedure Benchmark_BlendReg(const Profiler: IBindingProfiler);
var
  Src, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendReg;
  i: Integer;
  Acc: Cardinal;
begin
  GetMem(Src, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_REG_COUNT, $13579BDF);
    InitBenchmarkColors(PColor32(Dst), BENCHMARK_REG_COUNT, $2468ACE1);

    Acc := 0;
    while Profiler.Next(RawProc) do
    begin
      Proc := TBlendReg(RawProc);
      for i := 0 to BENCHMARK_REG_COUNT - 1 do
        Acc := Acc xor Proc(Src[i], Dst[i]);
    end;
    BenchmarkSink := Acc;
  finally
    FreeMem(Dst);
    FreeMem(Src);
  end;
end;

//------------------------------------------------------------------------------
// TBlendReg with weight 0..255 as 2nd parameter
// Used by: ColorScale
//------------------------------------------------------------------------------
procedure Benchmark_ColorScale(const Profiler: IBindingProfiler);
var
  Src: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendReg;
  i: Integer;
  Acc: Cardinal;
begin
  GetMem(Src, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_REG_COUNT, $13579BDF);

    Acc := 0;
    while Profiler.Next(RawProc) do
    begin
      Proc := TBlendReg(RawProc);
      for i := 0 to BENCHMARK_REG_COUNT - 1 do
        Acc := Acc xor Proc(Src[i], Cardinal(i) and $FF);
    end;
    BenchmarkSink := Acc;
  finally
    FreeMem(Src);
  end;
end;

//------------------------------------------------------------------------------
// TBlendMem
// Shared by: BlendMem, MergeMem
//------------------------------------------------------------------------------
procedure Benchmark_BlendMem(const Profiler: IBindingProfiler);
var
  Src, DstInit, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendMem;
  i: Integer;
begin
  GetMem(Src, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(DstInit, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_REG_COUNT, $13579BDF);
    InitBenchmarkColors(PColor32(DstInit), BENCHMARK_REG_COUNT, $2468ACE1);

    while Profiler.Next(RawProc) do
    begin
      Profiler.Pause;
      Move(DstInit^, Dst^, BENCHMARK_REG_COUNT * SizeOf(TColor32));
      Profiler.Resume;

      Proc := TBlendMem(RawProc);
      for i := 0 to BENCHMARK_REG_COUNT - 1 do
        Proc(Src[i], Dst[i]);
    end;
    BenchmarkSink := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(DstInit);
    FreeMem(Src);
  end;
end;

//------------------------------------------------------------------------------
// TBlendMems
// Shared by: BlendMems, MergeMems
//------------------------------------------------------------------------------
procedure Benchmark_BlendMems(const Profiler: IBindingProfiler);
const
  ForegroundColors: array[0..3] of TColor32 = (
    $804080C0, // semi-transparent
    $C0A06020, // semi-transparent
    $FF20C040, // opaque
    $40E020A0  // semi-transparent
  );
var
  DstInit, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendMems;
  s: Integer;
begin
  GetMem(DstInit, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(DstInit), BENCHMARK_LINE_COUNT, $2468ACE1);

    while Profiler.Next(RawProc) do
    begin
      Profiler.Pause;
      Move(DstInit^, Dst^, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
      Profiler.Resume;

      Proc := TBlendMems(RawProc);
      for s := 0 to BENCHMARK_LINE_SLICES - 1 do
        Proc(ForegroundColors[s and 3], @Dst[s * BENCHMARK_LINE_SLICE], BENCHMARK_LINE_SLICE);
    end;
    BenchmarkSink := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(DstInit);
  end;
end;

//------------------------------------------------------------------------------
// TBlendLine
// Shared by: BlendLine, MergeLine
//------------------------------------------------------------------------------
procedure Benchmark_BlendLine(const Profiler: IBindingProfiler);
var
  Src, DstInit, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendLine;
  s: Integer;
begin
  GetMem(Src, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  GetMem(DstInit, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_LINE_COUNT, $13579BDF);
    InitBenchmarkColors(PColor32(DstInit), BENCHMARK_LINE_COUNT, $2468ACE1);

    while Profiler.Next(RawProc) do
    begin
      Profiler.Pause;
      Move(DstInit^, Dst^, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
      Profiler.Resume;

      Proc := TBlendLine(RawProc);
      for s := 0 to BENCHMARK_LINE_SLICES - 1 do
        Proc(@Src[s * BENCHMARK_LINE_SLICE], @Dst[s * BENCHMARK_LINE_SLICE], BENCHMARK_LINE_SLICE);
    end;
    BenchmarkSink := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(DstInit);
    FreeMem(Src);
  end;
end;

//------------------------------------------------------------------------------
// TBlendRegEx / TCombineReg
// Shared by: BlendRegEx, MergeRegEx, CombineReg
//------------------------------------------------------------------------------
procedure Benchmark_BlendRegEx(const Profiler: IBindingProfiler);
var
  Src, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendRegEx;
  i: Integer;
  Acc: Cardinal;
begin
  GetMem(Src, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_REG_COUNT, $13579BDF);
    InitBenchmarkColors(PColor32(Dst), BENCHMARK_REG_COUNT, $2468ACE1);

    Acc := 0;
    while Profiler.Next(RawProc) do
    begin
      Proc := TBlendRegEx(RawProc);
      for i := 0 to BENCHMARK_REG_COUNT - 1 do
        Acc := Acc xor Proc(Src[i], Dst[i], Cardinal(i) and $FF);
    end;
    BenchmarkSink := Acc;
  finally
    FreeMem(Dst);
    FreeMem(Src);
  end;
end;

//------------------------------------------------------------------------------
// TBlendMemEx / TCombineMem
// Shared by: BlendMemEx, MergeMemEx, CombineMem
//------------------------------------------------------------------------------
procedure Benchmark_BlendMemEx(const Profiler: IBindingProfiler);
var
  Src, DstInit, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendMemEx;
  i: Integer;
begin
  GetMem(Src, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(DstInit, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_REG_COUNT, $13579BDF);
    InitBenchmarkColors(PColor32(DstInit), BENCHMARK_REG_COUNT, $2468ACE1);

    while Profiler.Next(RawProc) do
    begin
      Profiler.Pause;
      Move(DstInit^, Dst^, BENCHMARK_REG_COUNT * SizeOf(TColor32));
      Profiler.Resume;

      Proc := TBlendMemEx(RawProc);
      for i := 0 to BENCHMARK_REG_COUNT - 1 do
        Proc(Src[i], Dst[i], Cardinal(i) and $FF);
    end;
    BenchmarkSink := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(DstInit);
    FreeMem(Src);
  end;
end;

//------------------------------------------------------------------------------
// TBlendLineEx / TCombineLine
// Shared by: BlendLineEx, MergeLineEx, CombineLine
//------------------------------------------------------------------------------
procedure Benchmark_BlendLineEx(const Profiler: IBindingProfiler);
const
  MasterAlphas: array[0..3] of Cardinal = ($80, $C0, $40, $FF);
var
  Src, DstInit, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendLineEx;
  s: Integer;
begin
  GetMem(Src, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  GetMem(DstInit, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_LINE_COUNT, $13579BDF);
    InitBenchmarkColors(PColor32(DstInit), BENCHMARK_LINE_COUNT, $2468ACE1);

    while Profiler.Next(RawProc) do
    begin
      Profiler.Pause;
      Move(DstInit^, Dst^, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
      Profiler.Resume;

      Proc := TBlendLineEx(RawProc);
      for s := 0 to BENCHMARK_LINE_SLICES - 1 do
        Proc(@Src[s * BENCHMARK_LINE_SLICE], @Dst[s * BENCHMARK_LINE_SLICE], BENCHMARK_LINE_SLICE, MasterAlphas[s and 3]);
    end;
    BenchmarkSink := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(DstInit);
    FreeMem(Src);
  end;
end;

//------------------------------------------------------------------------------
// TBlendRegRGB
// Used by: BlendRegRGB
//------------------------------------------------------------------------------
procedure Benchmark_BlendRegRGB(const Profiler: IBindingProfiler);
var
  Src, Dst, Weights: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendRegRGB;
  i: Integer;
  Acc: Cardinal;
begin
  GetMem(Src, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(Weights, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_REG_COUNT, $13579BDF);
    InitBenchmarkColors(PColor32(Dst), BENCHMARK_REG_COUNT, $2468ACE1);
    for i := 0 to BENCHMARK_REG_COUNT - 1 do
      Weights[i] := (Cardinal(i) * $00010307) and $00FFFFFF;

    Acc := 0;
    while Profiler.Next(RawProc) do
    begin
      Proc := TBlendRegRGB(RawProc);
      for i := 0 to BENCHMARK_REG_COUNT - 1 do
        Acc := Acc xor Proc(Src[i], Dst[i], Weights[i]);
    end;
    BenchmarkSink := Acc;
  finally
    FreeMem(Weights);
    FreeMem(Dst);
    FreeMem(Src);
  end;
end;

//------------------------------------------------------------------------------
// TBlendMemRGB
// Used by: BlendMemRGB
//------------------------------------------------------------------------------
procedure Benchmark_BlendMemRGB(const Profiler: IBindingProfiler);
var
  Src, DstInit, Dst, Weights: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendMemRGB;
  i: Integer;
begin
  GetMem(Src, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(DstInit, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(Weights, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_REG_COUNT, $13579BDF);
    InitBenchmarkColors(PColor32(DstInit), BENCHMARK_REG_COUNT, $2468ACE1);
    for i := 0 to BENCHMARK_REG_COUNT - 1 do
      Weights[i] := (Cardinal(i) * $00010307) and $00FFFFFF;

    while Profiler.Next(RawProc) do
    begin
      Profiler.Pause;
      Move(DstInit^, Dst^, BENCHMARK_REG_COUNT * SizeOf(TColor32));
      Profiler.Resume;

      Proc := TBlendMemRGB(RawProc);
      for i := 0 to BENCHMARK_REG_COUNT - 1 do
        Proc(Src[i], Dst[i], Weights[i]);
    end;
    BenchmarkSink := Dst[0];
  finally
    FreeMem(Weights);
    FreeMem(Dst);
    FreeMem(DstInit);
    FreeMem(Src);
  end;
end;

{$IFDEF TEST_BLENDMEMRGB128SSE4}
//------------------------------------------------------------------------------
// TBlendMemRGB128
// Used by: BlendMemRGB128
//------------------------------------------------------------------------------
procedure Benchmark_BlendMemRGB128(const Profiler: IBindingProfiler);
var
  Src, DstInit, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendMemRGB128;
  i: Integer;
  W: UInt64;
begin
  GetMem(Src, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(DstInit, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_REG_COUNT, $13579BDF);
    InitBenchmarkColors(PColor32(DstInit), BENCHMARK_REG_COUNT, $2468ACE1);

    while Profiler.Next(RawProc) do
    begin
      Profiler.Pause;
      Move(DstInit^, Dst^, BENCHMARK_REG_COUNT * SizeOf(TColor32));
      Profiler.Resume;

      Proc := TBlendMemRGB128(RawProc);
      for i := 0 to BENCHMARK_REG_COUNT - 1 do
      begin
        W := (UInt64(Byte(i * 3)) shl 32) or (UInt64(Byte(i * 5)) shl 16) or UInt64(Byte(i * 7));
        Proc(Src[i], Dst[i], W);
      end;
    end;
    BenchmarkSink := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(DstInit);
    FreeMem(Src);
  end;
end;
{$ENDIF}

//------------------------------------------------------------------------------
// TBlendLineRGB
// Used by: BlendLineRGB
//------------------------------------------------------------------------------
procedure Benchmark_BlendLineRGB(const Profiler: IBindingProfiler);
const
  Color = $FF204080;
var
  Weights: PByteArray;
  DstInit, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TBlendLineRGB;
  i, s: Integer;
begin
  // + 4 bytes padding so 32-bit reads at the end of the weight stream are safe
  GetMem(Weights, BENCHMARK_LINE_COUNT * 3 + 4);
  GetMem(DstInit, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  try
    for i := 0 to BENCHMARK_LINE_COUNT * 3 + 3 do
      case (i div 24) and 3 of
        0: Weights[i] := 0;
        1: Weights[i] := $FF;
      else
        Weights[i] := Byte(i * 37);
      end;
    InitBenchmarkColors(PColor32(DstInit), BENCHMARK_LINE_COUNT, $2468ACE1);

    while Profiler.Next(RawProc) do
    begin
      Profiler.Pause;
      Move(DstInit^, Dst^, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
      Profiler.Resume;

      Proc := TBlendLineRGB(RawProc);
      for s := 0 to BENCHMARK_LINE_SLICES - 1 do
        Proc(@Weights[s * BENCHMARK_LINE_SLICE * 3], @Dst[s * BENCHMARK_LINE_SLICE], Color, BENCHMARK_LINE_SLICE);
    end;
    BenchmarkSink := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(DstInit);
    FreeMem(Weights);
  end;
end;

//------------------------------------------------------------------------------
// TLightenReg
// Used by: LightenReg
//------------------------------------------------------------------------------
procedure Benchmark_LightenReg(const Profiler: IBindingProfiler);
var
  Src: PColor32Array;
  RawProc: Pointer;
  Proc: TLightenReg;
  i: Integer;
  Acc: Cardinal;
begin
  GetMem(Src, BENCHMARK_REG_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_REG_COUNT, $13579BDF);

    Acc := 0;
    while Profiler.Next(RawProc) do
    begin
      Proc := TLightenReg(RawProc);
      for i := 0 to BENCHMARK_REG_COUNT - 1 do
        // Exercise both darkening (negative) and lightening (positive) amounts
        Acc := Acc xor Proc(Src[i], (i and $1FF) - 255);
    end;
    BenchmarkSink := Acc;
  finally
    FreeMem(Src);
  end;
end;

//------------------------------------------------------------------------------
// TScaleMems
// Used by: ScaleMems
//------------------------------------------------------------------------------
procedure Benchmark_ScaleMems(const Profiler: IBindingProfiler);
const
  Weights: array[0..3] of Cardinal = ($40, $80, $C0, $E0);
var
  DstInit, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TScaleMems;
  s: Integer;
begin
  GetMem(DstInit, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(DstInit), BENCHMARK_LINE_COUNT, $2468ACE1);

    while Profiler.Next(RawProc) do
    begin
      Profiler.Pause;
      Move(DstInit^, Dst^, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
      Profiler.Resume;

      Proc := TScaleMems(RawProc);
      for s := 0 to BENCHMARK_LINE_SLICES - 1 do
        Proc(@Dst[s * BENCHMARK_LINE_SLICE], BENCHMARK_LINE_SLICE, Weights[s and 3]);
    end;
    BenchmarkSink := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(DstInit);
  end;
end;

//------------------------------------------------------------------------------
// TPremultiplyMem
// Shared by: PremultiplyMem, UnpremultiplyMem
//------------------------------------------------------------------------------
procedure Benchmark_PremultiplyMem(const Profiler: IBindingProfiler);
var
  DstInit, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TPremultiplyMem;
  s: Integer;
begin
  GetMem(DstInit, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  try
    // Use valid premultiplied colors (R, G, B <= A) so both Premultiply and
    // Unpremultiply operate on realistic in-range channel values.
    InitBenchmarkColors(PColor32(DstInit), BENCHMARK_LINE_COUNT, $2468ACE1, True);

    while Profiler.Next(RawProc) do
    begin
      Profiler.Pause;
      Move(DstInit^, Dst^, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
      Profiler.Resume;

      Proc := TPremultiplyMem(RawProc);
      for s := 0 to BENCHMARK_LINE_SLICES - 1 do
        Proc(@Dst[s * BENCHMARK_LINE_SLICE], BENCHMARK_LINE_SLICE);
    end;
    BenchmarkSink := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(DstInit);
  end;
end;

//------------------------------------------------------------------------------
// TPremultiplyLine
// Shared by: PremultiplyLine, UnpremultiplyLine
//------------------------------------------------------------------------------
procedure Benchmark_PremultiplyLine(const Profiler: IBindingProfiler);
var
  Src, Dst: PColor32Array;
  RawProc: Pointer;
  Proc: TPremultiplyLine;
  s: Integer;
begin
  GetMem(Src, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  GetMem(Dst, BENCHMARK_LINE_COUNT * SizeOf(TColor32));
  try
    InitBenchmarkColors(PColor32(Src), BENCHMARK_LINE_COUNT, $13579BDF, True);

    while Profiler.Next(RawProc) do
    begin
      Proc := TPremultiplyLine(RawProc);
      for s := 0 to BENCHMARK_LINE_SLICES - 1 do
        Proc(@Src[s * BENCHMARK_LINE_SLICE], @Dst[s * BENCHMARK_LINE_SLICE], BENCHMARK_LINE_SLICE);
    end;
    BenchmarkSink := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(Src);
  end;
end;

procedure RegisterBenchmarks;
begin
  BlendRegistry[@@BlendReg].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@BlendMem].RegisterBenchmark(Benchmark_BlendMem);
  BlendRegistry[@@BlendMems].RegisterBenchmark(Benchmark_BlendMems);
  BlendRegistry[@@BlendLine].RegisterBenchmark(Benchmark_BlendLine);
  BlendRegistry[@@BlendRegEx].RegisterBenchmark(Benchmark_BlendRegEx);
  BlendRegistry[@@BlendMemEx].RegisterBenchmark(Benchmark_BlendMemEx);
  BlendRegistry[@@BlendLineEx].RegisterBenchmark(Benchmark_BlendLineEx);
  BlendRegistry[@@BlendRegRGB].RegisterBenchmark(Benchmark_BlendRegRGB);
  BlendRegistry[@@BlendMemRGB].RegisterBenchmark(Benchmark_BlendMemRGB);
{$IFDEF TEST_BLENDMEMRGB128SSE4}
  BlendRegistry[@@BlendMemRGB128].RegisterBenchmark(Benchmark_BlendMemRGB128);
{$ENDIF}
  BlendRegistry[@@BlendLineRGB].RegisterBenchmark(Benchmark_BlendLineRGB);

  BlendRegistry[@@MergeReg].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@MergeMem].RegisterBenchmark(Benchmark_BlendMem);
  BlendRegistry[@@MergeMems].RegisterBenchmark(Benchmark_BlendMems);
  BlendRegistry[@@MergeLine].RegisterBenchmark(Benchmark_BlendLine);
  BlendRegistry[@@MergeRegEx].RegisterBenchmark(Benchmark_BlendRegEx);
  BlendRegistry[@@MergeMemEx].RegisterBenchmark(Benchmark_BlendMemEx);
  BlendRegistry[@@MergeLineEx].RegisterBenchmark(Benchmark_BlendLineEx);

  BlendRegistry[@@CombineReg].RegisterBenchmark(Benchmark_BlendRegEx);
  BlendRegistry[@@CombineMem].RegisterBenchmark(Benchmark_BlendMemEx);
  BlendRegistry[@@CombineLine].RegisterBenchmark(Benchmark_BlendLineEx);

  BlendRegistry[@@ColorMax].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@ColorMin].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@ColorAverage].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@ColorAdd].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@ColorSub].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@ColorDiv].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@ColorModulate].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@ColorDifference].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@ColorExclusion].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@ColorScale].RegisterBenchmark(Benchmark_ColorScale);
  BlendRegistry[@@ColorScreen].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@ColorDodge].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@ColorBurn].RegisterBenchmark(Benchmark_BlendReg);

  BlendRegistry[@@BlendColorAdd].RegisterBenchmark(Benchmark_BlendReg);
  BlendRegistry[@@BlendColorModulate].RegisterBenchmark(Benchmark_BlendReg);

  BlendRegistry[@@LightenReg].RegisterBenchmark(Benchmark_LightenReg);
  BlendRegistry[@@ScaleMems].RegisterBenchmark(Benchmark_ScaleMems);

  BlendRegistry[@@PremultiplyMem].RegisterBenchmark(Benchmark_PremultiplyMem);
  BlendRegistry[@@UnpremultiplyMem].RegisterBenchmark(Benchmark_PremultiplyMem);
  BlendRegistry[@@PremultiplyLine].RegisterBenchmark(Benchmark_PremultiplyLine);
  BlendRegistry[@@UnpremultiplyLine].RegisterBenchmark(Benchmark_PremultiplyLine);
end;
{$ifend}


//------------------------------------------------------------------------------
//
//      Function bindings
//
//------------------------------------------------------------------------------
procedure RegisterBindings;
begin
  BlendRegistry.RegisterBinding(FID_BLENDREG,           @@BlendReg,     'BlendReg');
  BlendRegistry.RegisterBinding(FID_BLENDMEM,           @@BlendMem,     'BlendMem');
  BlendRegistry.RegisterBinding(FID_BLENDMEMS,          @@BlendMems,    'BlendMems');
  BlendRegistry.RegisterBinding(FID_BLENDLINE,          @@BlendLine,    'BlendLine');
  BlendRegistry.RegisterBinding(FID_BLENDREGEX,         @@BlendRegEx,   'BlendRegEx');
  BlendRegistry.RegisterBinding(FID_BLENDMEMEX,         @@BlendMemEx,   'BlendMemEx');
  BlendRegistry.RegisterBinding(FID_BLENDLINEEX,        @@BlendLineEx,  'BlendLineEx');
  BlendRegistry.RegisterBinding(FID_BLENDREGRGB,        @@BlendRegRGB,  'BlendRegRGB');
  BlendRegistry.RegisterBinding(FID_BLENDMEMRGB,        @@BlendMemRGB,  'BlendMemRGB');
{$IFDEF TEST_BLENDMEMRGB128SSE4}
  BlendRegistry.RegisterBinding(FID_BLENDMEMRGB128,     @@BlendMemRGB128, 'BlendMemRGB128');
{$ENDIF}
  BlendRegistry.RegisterBinding(FID_BLENDLINERGB,       @@BlendLineRGB, 'BlendLineRGB');

  BlendRegistry.RegisterBinding(FID_MERGEREG,           @@MergeReg,     'MergeReg');
  BlendRegistry.RegisterBinding(FID_MERGEMEM,           @@MergeMem,     'MergeMem');
  BlendRegistry.RegisterBinding(FID_MERGEMEMS,          @@MergeMems,    'MergeMems');
  BlendRegistry.RegisterBinding(FID_MERGELINE,          @@MergeLine,    'MergeLine');
  BlendRegistry.RegisterBinding(FID_MERGEREGEX,         @@MergeRegEx,   'MergeRegEx');
  BlendRegistry.RegisterBinding(FID_MERGEMEMEX,         @@MergeMemEx,   'MergeMemEx');
  BlendRegistry.RegisterBinding(FID_MERGELINEEX,        @@MergeLineEx,  'MergeLineEx');

  BlendRegistry.RegisterBinding(FID_COMBINEREG,         @@CombineReg,   'CombineReg');
  BlendRegistry.RegisterBinding(FID_COMBINEMEM,         @@CombineMem,   'CombineMem');
  BlendRegistry.RegisterBinding(FID_COMBINELINE,        @@CombineLine,  'CombineLine');

  BlendRegistry.RegisterBinding(FID_COLORMAX,           @@ColorMax,     'ColorMax');
  BlendRegistry.RegisterBinding(FID_COLORMIN,           @@ColorMin,     'ColorMin');
  BlendRegistry.RegisterBinding(FID_COLORAVERAGE,       @@ColorAverage, 'ColorAverage');
  BlendRegistry.RegisterBinding(FID_COLORADD,           @@ColorAdd,     'ColorAdd');
  BlendRegistry.RegisterBinding(FID_COLORSUB,           @@ColorSub,     'ColorSub');
  BlendRegistry.RegisterBinding(FID_COLORDIV,           @@ColorDiv,     'ColorDiv');
  BlendRegistry.RegisterBinding(FID_COLORMODULATE,      @@ColorModulate, 'ColorModulate');
  BlendRegistry.RegisterBinding(FID_COLORDIFFERENCE,    @@ColorDifference, 'ColorDifference');
  BlendRegistry.RegisterBinding(FID_COLOREXCLUSION,     @@ColorExclusion, 'ColorExclusion');
  BlendRegistry.RegisterBinding(FID_COLORSCALE,         @@ColorScale,   'ColorScale');
  BlendRegistry.RegisterBinding(FID_COLORSCREEN,        @@ColorScreen,  'ColorScreen');
  BlendRegistry.RegisterBinding(FID_COLORDODGE,         @@ColorDodge,   'ColorDodge');
  BlendRegistry.RegisterBinding(FID_COLORBURN,          @@ColorBurn,    'ColorBurn');

  BlendRegistry.RegisterBinding(FID_BLENDCOLORADD,      @@BlendColorAdd, 'BlendColorAdd');
  BlendRegistry.RegisterBinding(FID_BLENDCOLORMODULATE, @@BlendColorModulate, 'BlendColorModulate');

  BlendRegistry.RegisterBinding(FID_LIGHTEN,            @@LightenReg,   'LightenReg');
  BlendRegistry.RegisterBinding(@@ScaleMems,                            'ScaleMems');

  BlendRegistry.RegisterBinding(@@PremultiplyMem,                       'PremultiplyMem');
  BlendRegistry.RegisterBinding(@@UnpremultiplyMem,                     'UnpremultiplyMem');
  BlendRegistry.RegisterBinding(@@PremultiplyLine,                      'PremultiplyLine');
  BlendRegistry.RegisterBinding(@@UnpremultiplyLine,                    'UnpremultiplyLine');

{$if defined(BINDING_PROFILING)}
  RegisterBenchmarks;
{$ifend}
end;

var
  FBlendRegistry: TFunctionRegistry = nil;

function BlendRegistry: TFunctionRegistry;
begin
  if (FBlendRegistry = nil) then
  begin
    FBlendRegistry := NewRegistry('GR32_Blend');
    RegisterBindings;
  end;
  Result := FBlendRegistry;
end;

//------------------------------------------------------------------------------

initialization
  MakeMergeTables;

  AlphaTable := nil;

  if (isSSE2 in CPU.InstructionSupport) then
    GenAlphaTable;

  BlendRegistry.RebindAll;

finalization
  FreeAlphaTable;

end.
