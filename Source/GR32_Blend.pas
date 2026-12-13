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
  BlendRegistry.RebindAll;

  MakeMergeTables;

  AlphaTable := nil;

  if (isSSE2 in CPU.InstructionSupport) then
    GenAlphaTable;

finalization
  FreeAlphaTable;

end.
