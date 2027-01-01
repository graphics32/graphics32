unit GR32.Blend.Pascal;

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
  GR32;

//------------------------------------------------------------------------------
//
//      PUREPASCAL blend implementations
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// Blend
//------------------------------------------------------------------------------
function BlendReg_Pas(F, B: TColor32): TColor32;
function BlendReg_Pas_Sanyin(F, B: TColor32): TColor32;
procedure BlendMem_Pas(F: TColor32; var B: TColor32);
procedure BlendMem_Pas_Sanyin(F: TColor32; var B: TColor32);
procedure BlendMems_Pas(F: TColor32; B: PColor32; Count: Integer);
function BlendRegEx_Pas(F, B: TColor32; M: Cardinal): TColor32;
function BlendRegEx_Pas_Sanyin(F, B: TColor32; M: Cardinal): TColor32;
procedure BlendMemEx_Pas(F: TColor32; var B: TColor32; M: Cardinal);
procedure BlendMemEx_Pas_Sanyin(F: TColor32; var B: TColor32; M: Cardinal);
function BlendRegRGB_Pas(F, B: TColor32; W: Cardinal): TColor32;
function BlendRegRGB_Pas_Sanyin(F, B: TColor32; W: Cardinal): TColor32;
procedure BlendMemRGB_Pas(F: TColor32; var B: TColor32; W: Cardinal);
procedure BlendMemRGB_Pas_Sanyin(F: TColor32; var B: TColor32; W: Cardinal);
procedure BlendLine_Pas(Src, Dst: PColor32; Count: Integer);
procedure BlendLineEx_Pas(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineRGB_Pas(Weights: Pointer; Dst: PColor32; Color: TColor32; Count: Integer);
procedure BlendLineRGB_Pas_Sanyin(Weights: Pointer; Dst: PColor32; Color: TColor32; Count: Integer);


//------------------------------------------------------------------------------
// Merge
//------------------------------------------------------------------------------
// Note that all Merge functions, except MergeReg_pas, are implemented so they
// call MergeReg to perform the actual merge operation. Because of this the
// functions will benefit from ASM, MMX, SSE2, etc. implementations of MergeReg
// ensures that the rest of the library also does so.
//------------------------------------------------------------------------------
function MergeReg_Pas(F, B: TColor32): TColor32;
function MergeReg_Pas_Table_Sanyin_6(F, B: TColor32): TColor32;
function MergeRegEx_Pas(F, B: TColor32; M: Cardinal): TColor32;
procedure MergeMem_Pas(F: TColor32; var B: TColor32);
procedure MergeMems_Pas(F: TColor32; B: PColor32; Count: Integer);
procedure MergeMemEx_Pas(F: TColor32; var B: TColor32; M: Cardinal);
procedure MergeLine_Pas(Src, Dst: PColor32; Count: Integer);
procedure MergeLineEx_Pas(Src, Dst: PColor32; Count: Integer; M: Cardinal);


//------------------------------------------------------------------------------
// Combine
//------------------------------------------------------------------------------
function CombineReg_Pas(X, Y: TColor32; W: Cardinal): TColor32;
function CombineReg_Pas_Sanyin(X, Y: TColor32; W: Cardinal): TColor32;

procedure CombineMem_Pas_Table(X: TColor32; var Y: TColor32; W: Cardinal);
procedure CombineMem_Pas_Div255(X: TColor32; var Y: TColor32; W: Cardinal);
procedure CombineMem_Pas_Retro(X: TColor32; var Y: TColor32; W: Cardinal);
procedure CombineMem_Pas_Sanyin(X: TColor32; var Y: TColor32; W: Cardinal);

procedure CombineLine_Pas(Src, Dst: PColor32; Count: Integer; W: Cardinal);


//------------------------------------------------------------------------------
// Color algebra
//------------------------------------------------------------------------------
function ColorAdd_Pas(C1, C2: TColor32): TColor32;
function ColorAdd_Pas_Sanyin(C1, C2: TColor32): TColor32;
function ColorSub_Pas(C1, C2: TColor32): TColor32;
function ColorSub_Pas_Sanyin(C1, C2: TColor32): TColor32;
function ColorDiv_Pas(C1, C2: TColor32): TColor32;
function ColorDiv_Pas_Sanyin(C1, C2: TColor32): TColor32;
function ColorModulate_Pas(C1, C2: TColor32): TColor32;
function ColorModulate_Pas_Sanyin(C1, C2: TColor32): TColor32;
function ColorMax_Pas(C1, C2: TColor32): TColor32;
function ColorMax_Pas_Sanyin(C1, C2: TColor32): TColor32;
function ColorMin_Pas(C1, C2: TColor32): TColor32;
function ColorMin_Pas_Sanyin(C1, C2: TColor32): TColor32;
function ColorDifference_Pas(C1, C2: TColor32): TColor32;
function ColorDifference_Pas_Sanyin(C1, C2: TColor32): TColor32;
function ColorExclusion_Pas(C1, C2: TColor32): TColor32;
function ColorExclusion_Pas_Sanyin(C1, C2: TColor32): TColor32;
function ColorAverage_Pas(C1, C2: TColor32): TColor32;
function ColorScale_Pas(C: TColor32; W: Cardinal): TColor32;
function ColorScale_Pas_Sanyin(C: TColor32; W: Cardinal): TColor32;
function ColorScreen_Pas(B, S: TColor32): TColor32;
function ColorScreen_Pas_Sanyin(B, S: TColor32): TColor32;
function ColorDodge_Pas(B, S: TColor32): TColor32;
function ColorDodge_Pas_Sanyin(B, S: TColor32): TColor32;
function ColorBurn_Pas(B, S: TColor32): TColor32;
function ColorBurn_Pas_Sanyin(B, S: TColor32): TColor32;


//------------------------------------------------------------------------------
// Blended color algebra
//------------------------------------------------------------------------------
function BlendColorAdd_Pas(C1, C2: TColor32): TColor32;
function BlendColorAdd_Pas_Sanyin(C1, C2: TColor32): TColor32;
function BlendColorModulate_Pas(C1, C2: TColor32): TColor32;
function BlendColorModulate_Pas_Sanyin(C1, C2: TColor32): TColor32;


//------------------------------------------------------------------------------
// Misc
//------------------------------------------------------------------------------
function LightenReg_Pas(C: TColor32; Amount: Integer): TColor32;
function LightenReg_Pas_Sanyin(C: TColor32; Amount: Integer): TColor32;
procedure ScaleMems_Pas(Dst: PColor32; Count: Integer; Weight: Cardinal);


//------------------------------------------------------------------------------
// Premultiply/Unpremultiply
//------------------------------------------------------------------------------
procedure PremultiplyMem_Pas(Pixels: PColor32Entry; Count: Integer);
procedure UnpremultiplyMem_Pas(Pixels: PColor32Entry; Count: Integer);
procedure PremultiplyLine_Pas(Src, Dst: PColor32Entry; Count: Integer);
procedure UnpremultiplyLine_Pas(Src, Dst: PColor32Entry; Count: Integer);


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  SysUtils,
  GR32_Blend,
  GR32_Bindings,
  GR32_LowLevel;

//------------------------------------------------------------------------------
//
//      Blend
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// BlendReg
//------------------------------------------------------------------------------
function BlendReg_Pas(F, B: TColor32): TColor32;
var
  FX: TColor32Entry absolute F;
  BX: TColor32Entry absolute B;
  Af, Ab: PByteArray;
  FA : Byte;
begin
  FA := FX.A;

  if FA = 0 then
  begin
    Result := B;
    Exit;
  end;

  if FA = $FF then
  begin
    Result := F;
    Exit;
  end;

  Af := @MulDiv255Table[FA];
  Ab := @MulDiv255Table[not FA];
  with BX do
  begin
    R := Af[FX.R] + Ab[R];
    G := Af[FX.G] + Ab[G];
    B := Af[FX.B] + Ab[B];
    A := $FF;
  end;
  Result := B;
end;


//------------------------------------------------------------------------------
// BlendReg_Pas_Sanyin
//
// - Rc = Round((Fc * Fa + Bc * (255 - Fa)) / 255)
//   Ra = 255
//
// - The division is exact and rounded, without a division instruction:
//   X = Fc * Fa + Bc * (255 - Fa) + 128
//   Round(X / 255) = (X + X shr 8) shr 8          (exact for 0 <= X - 128 <= 65025)
//
// - R and B are calculated together in one 32-bit register; each channel
//   fits in 16 bits (65025 + 128 + 254 < 65536). G is calculated in place
//   (bits 8..23).
//
// - The results are exact. BlendReg_Pas adds two rounded table values, so
//   its result can differ by 1.
//------------------------------------------------------------------------------
function BlendReg_Pas_Sanyin(F, B: TColor32): TColor32;
var
  Fa, InvFa, XRB, XG: Cardinal;
begin
  Fa := F shr 24;

  if (Fa = 0) then
  begin
    Result := B;
    Exit;
  end;

  if (Fa = $FF) then
  begin
    Result := F;
    Exit;
  end;

  InvFa := Fa xor $FF;

  XRB := (F and $00FF00FF) * Fa + (B and $00FF00FF) * InvFa + $00800080;
  XG := (F and $0000FF00) * Fa + (B and $0000FF00) * InvFa + $00008000;

  Result := $FF000000 or
    (((XRB + ((XRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF) or
    (((XG + ((XG shr 8) and $00FFFF00)) shr 8) and $0000FF00);
end;


//------------------------------------------------------------------------------
// BlendMem
//------------------------------------------------------------------------------
procedure BlendMem_Pas(F: TColor32; var B: TColor32);
var
  FX: TColor32Entry absolute F;
  BX: TColor32Entry absolute B;
  Af, Ab: PByteArray;
  FA : Byte;
begin
  FA := FX.A;

  if FA = 0 then Exit;

  if FA = $FF then
  begin
    B := F;
    Exit;
  end;

  Af := @MulDiv255Table[FA];
  Ab := @MulDiv255Table[not FA];
  with BX do
  begin
    R := Af[FX.R] + Ab[R];
    G := Af[FX.G] + Ab[G];
    B := Af[FX.B] + Ab[B];
    A := $FF;
  end;
end;


//------------------------------------------------------------------------------
// BlendMem_Pas_Sanyin
//
// - Same math as BlendReg_Pas_Sanyin.
//------------------------------------------------------------------------------
procedure BlendMem_Pas_Sanyin(F: TColor32; var B: TColor32);
var
  Fa, InvFa, C, XRB, XG: Cardinal;
begin
  Fa := F shr 24;

  if (Fa = 0) then
    Exit;

  if (Fa = $FF) then
  begin
    B := F;
    Exit;
  end;

  InvFa := Fa xor $FF;
  C := B;

  XRB := (F and $00FF00FF) * Fa + (C and $00FF00FF) * InvFa + $00800080;
  XG := (F and $0000FF00) * Fa + (C and $0000FF00) * InvFa + $00008000;

  B := $FF000000 or
    (((XRB + ((XRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF) or
    (((XG + ((XG shr 8) and $00FFFF00)) shr 8) and $0000FF00);
end;


//------------------------------------------------------------------------------
// BlendMems
//------------------------------------------------------------------------------
procedure BlendMems_Pas(F: TColor32; B: PColor32; Count: Integer);
begin
  while Count > 0 do
  begin
    BlendMem(F, B^);
    Inc(B);
    Dec(Count);
  end;
end;

procedure PremultiplyLine_Pas(Src, Dst: PColor32Entry; Count: Integer);
var
  Div255: PLUT8;
begin
  while Count > 0 do
  begin
    if (Src.A = 0) then
      Dst.ARGB := 0
    else
    if (Src.A < 255) then
    begin
      Div255 := @MulDiv255Table[Src.A];
      Dst.R := Div255[Src.R];
      Dst.G := Div255[Src.G];
      Dst.B := Div255[Src.B];
      Dst.A := Src.A;
    end
    else
      Dst.ARGB := Src.ARGB;
    Inc(Src);
    Inc(Dst);
    Dec(Count);
  end;
end;

procedure UnpremultiplyLine_Pas(Src, Dst: PColor32Entry; Count: Integer);
var
  Mul255: PLUT8;
begin
  while Count > 0 do
  begin
    if (Src.A = 0) then
      Dst.ARGB := 0
    else
    if (Src.A < 255) then
    begin
      Mul255 := @DivMul255Table[Src.A];
      Dst.R := Mul255[Src.R];
      Dst.G := Mul255[Src.G];
      Dst.B := Mul255[Src.B];
      Dst.A := Src.A;
    end
    else
      Dst.ARGB := Src.ARGB;
    Inc(Src);
    Inc(Dst);
    Dec(Count);
  end;
end;


//------------------------------------------------------------------------------
// BlendRegEx
//------------------------------------------------------------------------------
function BlendRegEx_Pas(F, B: TColor32; M: Cardinal): TColor32;
var
  FX: TColor32Entry absolute F;
  BX: TColor32Entry absolute B;
  Af, Ab: PByteArray;
begin
  Af := @MulDiv255Table[M];
  M := Af[FX.A];

  if (M = 0) then
  begin
    Result := B;
    Exit;
  end;

  if (M = $FF) then
  begin
    Result := F;
    Exit;
  end;

  Af := @MulDiv255Table[M];
  Ab := @MulDiv255Table[255 - M];

  TColor32Entry(Result).R := Af[FX.R] + Ab[BX.R];
  TColor32Entry(Result).G := Af[FX.G] + Ab[BX.G];
  TColor32Entry(Result).B := Af[FX.B] + Ab[BX.B];
  TColor32Entry(Result).A := $FF;
end;


//------------------------------------------------------------------------------
// BlendRegEx_Pas_Sanyin
//
// - W  = M * Fa                                   (0..65025, not rounded)
//   Rc = Round((Fc * W + Bc * (65025 - W)) / 65025)
//   Ra = 255
//
// - The weight is used unrounded and the color is rounded only once, so the
//   result is exact. BlendRegEx_Pas rounds M * Fa / 255 first and then each
//   product again (17.9% of the test pixels differ, max 1).
//
// - "div 65025" by a constant is compiled to a multiplication.
//------------------------------------------------------------------------------
function BlendRegEx_Pas_Sanyin(F, B: TColor32; M: Cardinal): TColor32;
var
  W, InvW: Cardinal;
begin
  W := (M and $FF) * (F shr 24);

  if (W = 0) then
  begin
    Result := B;
    Exit;
  end;

  if (W = 65025) then
  begin
    Result := F;
    Exit;
  end;

  InvW := 65025 - W;

  Result := $FF000000 or
    (((((F shr 16) and $FF) * W + ((B shr 16) and $FF) * InvW + 32512) div 65025) shl 16) or
    (((((F shr 8) and $FF) * W + ((B shr 8) and $FF) * InvW + 32512) div 65025) shl 8) or
    (((F and $FF) * W + (B and $FF) * InvW + 32512) div 65025);
end;


//------------------------------------------------------------------------------
// BlendMemEx
//------------------------------------------------------------------------------
procedure BlendMemEx_Pas(F: TColor32; var B: TColor32; M: Cardinal);
var
  FX: TColor32Entry absolute F;
  BX: TColor32Entry absolute B;
  Af, Ab: PByteArray;
begin
  Af := @MulDiv255Table[M];
  M := Af[FX.A]; // M = (M / 255) * (FX.A / 255)

  if (M = 0) then
    Exit;

  if (M = $FF) then
  begin
    B := F;
    Exit;
  end;

  Af := @MulDiv255Table[M];
  Ab := @MulDiv255Table[255 - M];

  BX.R := Af[FX.R] + Ab[BX.R];
  BX.G := Af[FX.G] + Ab[BX.G];
  BX.B := Af[FX.B] + Ab[BX.B];
  BX.A := $FF;
end;


//------------------------------------------------------------------------------
// BlendMemEx_Pas_Sanyin
//
// - Same math as BlendRegEx_Pas_Sanyin:
//   W  = M * Fa                                   (0..65025, not rounded)
//   Bc = Round((Fc * W + Bc * (65025 - W)) / 65025)
//   Ba = 255
//
// - Calculated with one multiplication per channel:
//
//     Round((Fc * W + Bc * (65025 - W)) / 65025) = Bc + Round((Fc - Bc) * W / 65025)
//
//   W / 65025 is calculated once as K = Round(W * 2^24 / 65025), using
//   2^24 / 65025 = 258 + 766 / 65025, and then for each channel:
//
//     Rc = Bc + ((Fc - Bc) * K + 2^23) shr 24
//
// - Why this is exact: the error of K is at most 1/2, so the error of
//   (Fc - Bc) * K / 2^24 is at most 255 / 2^25 < 1 / 130050. Because 65025 is
//   odd, (Fc - Bc) * W / 65025 is never exactly x.5 and is always at least
//   1 / 130050 away from it, so both round to the same value.
//
// - The products are calculated modulo 2^32. Only the low 8 bits of the
//   channel are needed, and the true result is always in [0, 255].
//------------------------------------------------------------------------------
{$IFOPT Q+}{$DEFINE BLENDMEMEX_PAS_SANYIN_Q}{$Q-}{$ENDIF}
{$IFOPT R+}{$DEFINE BLENDMEMEX_PAS_SANYIN_R}{$R-}{$ENDIF}
procedure BlendMemEx_Pas_Sanyin(F: TColor32; var B: TColor32; M: Cardinal);
var
  W, K, C, Bc, R, G: Cardinal;
begin
  W := (M and $FF) * (F shr 24);

  if (W = 0) then
    Exit;

  if (W = 65025) then
  begin
    B := F;
    Exit;
  end;

  K := 258 * W + (766 * W + 32512) div 65025; // K = Round(W * 2^24 / 65025)
  C := B;

  Bc := (C shr 16) and $FF;
  R := (Bc + (((F shr 16) and $FF - Bc) * K + $800000) shr 24) and $FF;

  Bc := (C shr 8) and $FF;
  G := (Bc + (((F shr 8) and $FF - Bc) * K + $800000) shr 24) and $FF;

  Bc := C and $FF;
  B := $FF000000 or (R shl 16) or (G shl 8) or
    ((Bc + ((F and $FF - Bc) * K + $800000) shr 24) and $FF);
end;
{$IFDEF BLENDMEMEX_PAS_SANYIN_Q}{$Q+}{$UNDEF BLENDMEMEX_PAS_SANYIN_Q}{$ENDIF}
{$IFDEF BLENDMEMEX_PAS_SANYIN_R}{$R+}{$UNDEF BLENDMEMEX_PAS_SANYIN_R}{$ENDIF}


//------------------------------------------------------------------------------
// BlendRegRGB
//------------------------------------------------------------------------------
function BlendRegRGB_Pas(F, B: TColor32; W: Cardinal): TColor32;
var
  FX: TColor32Entry absolute F;
  BX: TColor32Entry absolute B;
  WX: TColor32Entry absolute W;
  RX: TColor32Entry absolute Result;
begin
  W := W and $00FFFFFF;

  if (W = 0) then
    Result := B
  else
  if (W = $00FFFFFF) then
    Result := F or $FF000000 // An opaque background stays opaque
  else
  begin
    RX.A := BX.A;
    RX.R := (FX.R - BX.R) * WX.B div 255 + BX.R;
    RX.G := (FX.G - BX.G) * WX.G div 255 + BX.G;
    RX.B := (FX.B - BX.B) * WX.R div 255 + BX.B;
  end;
end;


//------------------------------------------------------------------------------
// BlendRegRGB_Pas_Sanyin
//
// - Same math as BlendMemRGB_Pas_Sanyin:
//   Rc = Round((Fc * Wc + Bc * (255 - Wc)) / 255)
//   Ra = Ba
//
// - The result is built in a register (no byte writes to Result).
//
// - Unlike BlendRegRGB_Pas, the alpha is defined (taken from B) and only a
//   full weight in all three channels ($FFFFFF) returns F (with alpha 255).
//------------------------------------------------------------------------------
function BlendRegRGB_Pas_Sanyin(F, B: TColor32; W: Cardinal): TColor32;
var
  Wr, Wg, Wb, XRB, XG: Cardinal;
begin
  W := W and $00FFFFFF;

  if (W = 0) then
  begin
    Result := B;
    Exit;
  end;

  if (W = $00FFFFFF) then
  begin
    Result := F or $FF000000; // An opaque background stays opaque
    Exit;
  end;

  // Weight byte 0 belongs to R, byte 1 to G and byte 2 to B
  Wr := W and $FF;
  Wg := (W shr 8) and $FF;
  Wb := W shr 16;

  XRB := ((((F shr 16) and $FF) * Wr + ((B shr 16) and $FF) * (255 - Wr)) shl 16) or
    ((F and $FF) * Wb + (B and $FF) * (255 - Wb));
  XG := ((F shr 8) and $FF) * Wg + ((B shr 8) and $FF) * (255 - Wg) + $80;

  XRB := XRB + $00800080;
  XRB := ((XRB + ((XRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF;
  XG := ((XG + (XG shr 8)) shr 8) shl 8;

  Result := (B and $FF000000) or XRB or XG;
end;


//------------------------------------------------------------------------------
// BlendMemRGB
//------------------------------------------------------------------------------
procedure BlendMemRGB_Pas(F: TColor32; var B: TColor32; W: Cardinal);
var
  FX: TColor32Entry absolute F;
  BX: TColor32Entry absolute B;
  WX: TColor32Entry absolute W;
begin
  W := W and $00FFFFFF;

  if (W = 0) then
    exit;

  if (W = $00FFFFFF) then
    B := F or $FF000000 // An opaque background stays opaque
  else
  begin
    BX.R := (FX.R - BX.R) * WX.B div 255 + BX.R;
    BX.G := (FX.G - BX.G) * WX.G div 255 + BX.G;
    BX.B := (FX.B - BX.B) * WX.R div 255 + BX.B;
  end;
end;


//------------------------------------------------------------------------------
// BlendMemRGB_Pas_Sanyin
//
// - Rc = Round((Fc * Wc + Bc * (255 - Wc)) / 255)
//
// - The division is exact and rounded, without a division instruction:
//   X = Fc * Wc + Bc * (255 - Wc) + 128
//   Round(X / 255) = (X + X shr 8) shr 8          (exact for 0 <= X - 128 <= 65025)
//
// - R and B are rounded together in one 32-bit register; each channel fits in
//   16 bits (65025 + 128 + 254 < 65536).
//
// - The results are exact (0 differences for all Fc, Bc and Wc).
//   BlendMemRGB_Pas truncates toward the background color (div 255), so its
//   result is 1 lower or higher than the rounded value in 48.7% of the cases.
//------------------------------------------------------------------------------
function BlendRGBChannel_Sanyin(Fc, Bc, Wc: Integer): Cardinal; {$IFDEF USEINLINING}inline;{$ENDIF}
var
  X: Cardinal;
begin
  // Bc * 255 + (Fc - Bc) * Wc = Fc * Wc + Bc * (255 - Wc)
  X := Cardinal(Bc * 255 + (Fc - Bc) * Wc + 128);
  Result := (X + X shr 8) shr 8;
end;

procedure BlendMemRGB_Pas_Sanyin(F: TColor32; var B: TColor32; W: Cardinal);
var
  C, Wr, Wg, Wb, XRB, XG: Cardinal;
begin
  W := W and $00FFFFFF;

  if (W = 0) then
    Exit;

  if (W = $00FFFFFF) then
  begin
    B := F or $FF000000; // An opaque background stays opaque
    Exit;
  end;

  // Weight byte 0 belongs to R, byte 1 to G and byte 2 to B
  C := B;
  Wr := W and $FF;
  Wg := (W shr 8) and $FF;
  Wb := W shr 16;

  XRB := ((((F shr 16) and $FF) * Wr + ((C shr 16) and $FF) * (255 - Wr)) shl 16) or
    ((F and $FF) * Wb + (C and $FF) * (255 - Wb));
  XG := ((F shr 8) and $FF) * Wg + ((C shr 8) and $FF) * (255 - Wg) + $80;

  XRB := XRB + $00800080;
  XRB := ((XRB + ((XRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF;
  XG := ((XG + (XG shr 8)) shr 8) shl 8;

  B := (C and $FF000000) or XRB or XG;
end;


//------------------------------------------------------------------------------
// BlendLine
//------------------------------------------------------------------------------
procedure BlendLine_Pas(Src, Dst: PColor32; Count: Integer);
begin
  while Count > 0 do
  begin
    BlendMem(Src^, Dst^);
    Inc(Src);
    Inc(Dst);
    Dec(Count);
  end;
end;


//------------------------------------------------------------------------------
// BlendLineEx
//------------------------------------------------------------------------------
procedure BlendLineEx_Pas(Src, Dst: PColor32; Count: Integer; M: Cardinal);
begin
  if (M = 0) then
    exit;

  while Count > 0 do
  begin
    BlendMemEx(Src^, Dst^, M);
    Inc(Src);
    Inc(Dst);
    Dec(Count);
  end;
end;


//------------------------------------------------------------------------------
// BlendLineRGB
//------------------------------------------------------------------------------
procedure BlendLineRGB_Pas(Weights: Pointer; Dst: PColor32; Color: TColor32; Count: Integer);
var
  W: PByte;
  Wx: Cardinal;
begin
  W := Weights;
  while Count > 0 do
  begin
    // Read exactly 3 weight bytes (R, G, B) so we never read past the end of Weights.
    Wx := PWord(W)^ or (Cardinal(PByteArray(W)[2]) shl 16);
    if Wx = $00FFFFFF then
      Dst^ := Color or $FF000000 // An opaque background stays opaque
    else
      BlendMemRGB(Color, Dst^, Wx);
    Inc(W, 3);
    Inc(Dst);
    Dec(Count);
  end;
end;


//------------------------------------------------------------------------------
// BlendLineRGB_Pas_Sanyin
//
// - Same math as BlendMemRGB_Pas_Sanyin, inlined into the loop (no call
//   through the BlendMemRGB function pointer per pixel).
//
// - The weights are read as 3 bytes, so nothing is read past the end of the
//   weights buffer.
//
// - 64-bit: R and B are rounded together, as in BlendMemRGB_Pas_Sanyin.
//   32-bit: each channel separately, because the packed version needs more
//   registers than x86 has and is slower there. Both give the same results.
//------------------------------------------------------------------------------
procedure BlendLineRGB_Pas_Sanyin(Weights: Pointer; Dst: PColor32; Color: TColor32; Count: Integer);
{$IFDEF CPU64BITS}
var
  W: PByte;
  Wx, C, Wr, Wg, Wb, XRB, XG: Cardinal;
  Fr, Fg, Fb: Cardinal;
begin
  Fr := (Color shr 16) and $FF;
  Fg := (Color shr 8) and $FF;
  Fb := Color and $FF;

  W := Weights;
  while Count > 0 do
  begin
    Wx := PWord(W)^ or (Cardinal(PByteArray(W)[2]) shl 16);

    if (Wx = $00FFFFFF) then
      Dst^ := Color or $FF000000 // An opaque background stays opaque
    else
    if (Wx <> 0) then
    begin
      C := Dst^;
      Wr := Wx and $FF;
      Wg := (Wx shr 8) and $FF;
      Wb := Wx shr 16;

      XRB := ((Fr * Wr + ((C shr 16) and $FF) * (255 - Wr)) shl 16) or
        (Fb * Wb + (C and $FF) * (255 - Wb));
      XG := Fg * Wg + ((C shr 8) and $FF) * (255 - Wg) + $80;

      XRB := XRB + $00800080;
      XRB := ((XRB + ((XRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF;
      XG := ((XG + (XG shr 8)) shr 8) shl 8;

      Dst^ := (C and $FF000000) or XRB or XG;
    end;

    Inc(W, 3);
    Inc(Dst);
    Dec(Count);
  end;
end;
{$ELSE}
var
  W: PByte;
  Wx, C: Cardinal;
  Fr, Fg, Fb: Integer;
begin
  Fr := (Color shr 16) and $FF;
  Fg := (Color shr 8) and $FF;
  Fb := Color and $FF;

  W := Weights;
  while Count > 0 do
  begin
    Wx := PWord(W)^ or (Cardinal(PByteArray(W)[2]) shl 16);

    if (Wx = $00FFFFFF) then
      Dst^ := Color or $FF000000 // An opaque background stays opaque
    else
    if (Wx <> 0) then
    begin
      C := Dst^;
      Dst^ := (C and $FF000000) or
        (BlendRGBChannel_Sanyin(Fr, (C shr 16) and $FF, Wx and $FF) shl 16) or
        (BlendRGBChannel_Sanyin(Fg, (C shr 8) and $FF, (Wx shr 8) and $FF) shl 8) or
        BlendRGBChannel_Sanyin(Fb, C and $FF, Wx shr 16);
    end;

    Inc(W, 3);
    Inc(Dst);
    Dec(Count);
  end;
end;
{$ENDIF}


//------------------------------------------------------------------------------
// CombineReg
//------------------------------------------------------------------------------
function CombineReg_Pas(X, Y: TColor32; W: Cardinal): TColor32;
var
  Xe: TColor32Entry absolute X;
  Ye: TColor32Entry absolute Y;
  Af, Ab: PByteArray;
begin
  if W = 0 then
  begin
    Result := Y;
    Exit;
  end;

  if W >= $FF then
  begin
    Result := X;
    Exit;
  end;

  Af := @MulDiv255Table[W];
  Ab := @MulDiv255Table[255 - W];
  with Xe do
  begin
    R := Ab[Ye.R] + Af[R];
    G := Ab[Ye.G] + Af[G];
    B := Ab[Ye.B] + Af[B];
    A := Ab[Ye.A] + Af[A];
  end;
  Result := X;
end;


//------------------------------------------------------------------------------
// CombineReg_Pas_Sanyin
//
// - Rc = Round((Xc * W + Yc * (255 - W)) / 255), for A, R, G and B
//
// - The division is exact and rounded, without a division instruction:
//   S = Xc * W + Yc * (255 - W) + 128
//   Round(S / 255) = (S + S shr 8) shr 8          (exact for 0 <= S - 128 <= 65025)
//
// - A+G and R+B are calculated together in one 32-bit register each; every
//   channel fits in 16 bits (65025 + 128 + 254 < 65536).
//
// - The results are exact. CombineReg_Pas adds two rounded table values, so
//   its result can differ by 1.
//------------------------------------------------------------------------------
function CombineReg_Pas_Sanyin(X, Y: TColor32; W: Cardinal): TColor32;
var
  InvW, SAG, SRB: Cardinal;
begin
  if (W = 0) then
  begin
    Result := Y;
    Exit;
  end;

  if (W >= $FF) then
  begin
    Result := X;
    Exit;
  end;

  InvW := 255 - W;

  SRB := (X and $00FF00FF) * W + (Y and $00FF00FF) * InvW + $00800080;
  SAG := ((X shr 8) and $00FF00FF) * W + ((Y shr 8) and $00FF00FF) * InvW + $00800080;

  Result :=
    ((SAG + ((SAG shr 8) and $00FF00FF)) and $FF00FF00) or
    (((SRB + ((SRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF);
end;


//------------------------------------------------------------------------------
//
//      Combine
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// CombineMem
//------------------------------------------------------------------------------
procedure CombineMem_Pas_Table(X: TColor32; var Y: TColor32; W: Cardinal);
(*
TestCombineMem:
Errors: 32.364 = 24,7 % (Limit: -1)
Differences: 129.456
Average difference: 0,00
Max difference: 1 (Limit: 1)
*)
var
  Xe: TColor32Entry absolute X;
  Ye: TColor32Entry absolute Y;
  Af, Ab: PByteArray;
begin
  if W = 0 then
    Exit;

  if W >= $FF then
  begin
    Y := X;
    Exit;
  end;

  Af := @MulDiv255Table[W];
  Ab := @MulDiv255Table[255 - W];
  with Xe do
  begin
    R := Ab[Ye.R] + Af[R];
    G := Ab[Ye.G] + Af[G];
    B := Ab[Ye.B] + Af[B];
    A := Ab[Ye.A] + Af[A];
  end;
  Y := X;
end;

//------------------------------------------------------------------------------

procedure CombineMem_Pas_Div255(X: TColor32; var Y: TColor32; W: Cardinal);
(*
Contributed by: Anders Melander

TestCombineMem:
Errors: 56.170 (42,8 %)
Differences: 95.152
Average difference: -1,00
Max error:1
*)
var
  Xe: TColor32Entry absolute X;
  Ye: TColor32Entry absolute Y;
begin
  if W = 0 then
    Exit;

  if W >= $FF then
  begin
    Y := X;
    Exit;
  end;

  //
  // Magic number division using:
  //
  //   a*b/255 = (a * b * $8081) shr 23
  //
  // Applied to:
  //
  //   Result := W * (X - Y) + Y
  //

  // The Div255 function already uses the above method so
  // we can just use that directly:
  Ye.A := Div255(SmallInt(W) * (Xe.A - Ye.A)) + Ye.A;
  Ye.B := Div255(SmallInt(W) * (Xe.B - Ye.B)) + Ye.B;
  Ye.G := Div255(SmallInt(W) * (Xe.G - Ye.G)) + Ye.G;
  Ye.R := Div255(SmallInt(W) * (Xe.R - Ye.R)) + Ye.R;
end;

//------------------------------------------------------------------------------

procedure CombineMem_Pas_Retro(X: TColor32; var Y: TColor32; W: Cardinal);
(*
Contributed by: Anders Melander

Uses the "Double-blend" technique.
Much faster than CombineMem_Pas_Table but not as precise.

TestCombineMem:
Errors: 55.769 (42,5 %)
Differences: 95.884
Average difference: -1,00
Max error:1
*)
const
  MaskAG = $FF00FF00;
  MaskRB = $00FF00FF;
  FixedOne = 1 shl 8; // 1.0 in 1:8 fixed point = base 256
var
  FixedWeight: Word;
  Xag, Yag: TColor32;
  Xrb, Yrb: TColor32;
  ag, rb: TColor32;
begin
  if W = 0 then
    Exit;

  if W >= $FF then
  begin
    Y := X;
    Exit;
  end;


  // [0..255] -> [0..256]
  // FixedWeight := Round(W * FixedOne / 255);
  FixedWeight := Div255Round(W * FixedOne);

  Xag := (X and MaskAG) shr 8;
  Yag := (Y and MaskAG) shr 8;
  Xrb := (X and MaskRB);
  Yrb := (Y and MaskRB);

  // Unsigned multiplication of signed value. Works out because of 2's complement. No worries.
  ag := Cardinal(Integer(Xag - Yag) * FixedWeight) shr 8;
  rb := Cardinal(Integer(Xrb - Yrb) * FixedWeight) shr 8;

  ag := ((ag + Yag) shl 8) and MaskAG;
  rb := ((rb + Yrb)      ) and MaskRB;

  Y := (ag or rb);
end;

//------------------------------------------------------------------------------

procedure CombineMem_Pas_Sanyin(X: TColor32; var Y: TColor32; W: Cardinal);
(*
Same math as CombineReg_Pas_Sanyin:

  Yc = Round((Xc * W + Yc * (255 - W)) / 255), for A, R, G and B

Exact (0 differences).
*)
var
  C, InvW, SAG, SRB: Cardinal;
begin
  if (W = 0) then
    Exit;

  if (W >= $FF) then
  begin
    Y := X;
    Exit;
  end;

  InvW := 255 - W;
  C := Y;

  SRB := (X and $00FF00FF) * W + (C and $00FF00FF) * InvW + $00800080;
  SAG := ((X shr 8) and $00FF00FF) * W + ((C shr 8) and $00FF00FF) * InvW + $00800080;

  Y :=
    ((SAG + ((SAG shr 8) and $00FF00FF)) and $FF00FF00) or
    (((SRB + ((SRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF);
end;


//------------------------------------------------------------------------------
// CombineLine
//------------------------------------------------------------------------------
procedure CombineLine_Pas(Src, Dst: PColor32; Count: Integer; W: Cardinal);
begin
  if W = 0 then
    Exit;

  if W >= $FF then
  begin
    MoveLongword(Src^, Dst^, Count);
    Exit;
  end;

  while Count > 0 do
  begin
    CombineMem(Src^, Dst^, W);
    Inc(Src);
    Inc(Dst);
    Dec(Count);
  end;
end;


//------------------------------------------------------------------------------
//
//      Merge
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// MergeReg
//------------------------------------------------------------------------------
function MergeReg_Pas(F, B: TColor32): TColor32;
var
  Fa, Ba, Wa: TColor32;
  Fw, Bw: PByteArray;
  Fx: TColor32Entry absolute F;
  Bx: TColor32Entry absolute B;
  Rx: TColor32Entry absolute Result;
begin
  Fa := F shr 24;
  Ba := B shr 24;
  if Fa = $FF then
    Result := F
  else if Fa = $0 then
    Result := B
  else if Ba = $0 then
    Result := F
  else
  begin
    Rx.A := not MulDiv255Table[Fa xor 255, Ba xor 255]; // "xor 255" is faster than "not" for the indices because the asm is shorter
    Wa := DivMul255Table[Rx.A, Fa];
    Fw := @MulDiv255Table[Wa];
    Bw := @MulDiv255Table[Wa xor $FF];
    Rx.R := Fw[Fx.R] + Bw[Bx.R];
    Rx.G := Fw[Fx.G] + Bw[Bx.G];
    Rx.B := Fw[Fx.B] + Bw[Bx.B];
  end;
end;

//------------------------------------------------------------------------------
// MergeReg_Pas_Table_Sanyin_6
//
// - Ra   = 255 - Round((255 - Fa) * (255 - Ba) / 255)
//   InvW = MergeInvWeightTable[Fa, Ba]
//   Rc   = (Fc * (256 - InvW) + Bc * InvW + 128) shr 8
//
// - The weight is calculated from the exact (unrounded) Ra and the color is
//   rounded only once, so the result differs from the exact value by at
//   most 1 (MergeReg_Pas: up to 4).
//
// - R and B are calculated together in one 32-bit register; each channel
//   fits in 16 bits (255 * 256 + 128 < 65536).
//
// - The results are identical to MergeReg_SSE2_Table_Sanyin_6.
//------------------------------------------------------------------------------
function MergeReg_Pas_Table_Sanyin_6(F, B: TColor32): TColor32;
var
  Fa, Ba, Ra, W, InvW: Cardinal;
begin
  Fa := F shr 24;
  if Fa = $FF then
    Result := F
  else
  if Fa = 0 then
    Result := B
  else
  begin
    Ba := B shr 24;
    if Ba = 0 then
      Result := F
    else
    begin
      Ra := (Fa xor $FF) * (Ba xor $FF);
      Ra := (((Ra + 128) * 257) shr 16) xor $FF;

      InvW := MergeInvWeightTable[Fa, Ba];
      W := 256 - InvW;

      Result := (Ra shl 24) or
        ((((F and $00FF00FF) * W + (B and $00FF00FF) * InvW + $00800080) shr 8) and $00FF00FF) or
        ((((F and $0000FF00) * W + (B and $0000FF00) * InvW + $00008000) shr 8) and $0000FF00);
    end;
  end;
end;


//------------------------------------------------------------------------------
// MergeRegEx
//------------------------------------------------------------------------------
function MergeRegEx_Pas(F, B: TColor32; M: Cardinal): TColor32;
begin
  Result := MergeReg(MulDiv255Table[M, F shr 24] shl 24 or F and $00FFFFFF, B);
end;


//------------------------------------------------------------------------------
// MergeMem
//------------------------------------------------------------------------------
procedure MergeMem_Pas(F: TColor32; var B: TColor32);
begin
  B := MergeReg(F, B);
end;


//------------------------------------------------------------------------------
// MergeMemEx
//------------------------------------------------------------------------------
procedure MergeMemEx_Pas(F: TColor32; var B: TColor32; M: Cardinal);
begin
  B := MergeReg(MulDiv255Table[M, F shr 24] shl 24 or F and $00FFFFFF, B);
end;


//------------------------------------------------------------------------------
// MergeMems
//------------------------------------------------------------------------------
procedure MergeMems_Pas(F: TColor32; B: PColor32; Count: Integer);
begin
  while Count > 0 do
  begin
    B^ := MergeReg(F, B^);
    Inc(B);
    Dec(Count);
  end;
end;


//------------------------------------------------------------------------------
// MergeLine
//------------------------------------------------------------------------------
procedure MergeLine_Pas(Src, Dst: PColor32; Count: Integer);
begin
  while Count > 0 do
  begin
    Dst^ := MergeReg(Src^, Dst^);
    Inc(Src);
    Inc(Dst);
    Dec(Count);
  end;
end;


//------------------------------------------------------------------------------
// MergeLineEx
//------------------------------------------------------------------------------
procedure MergeLineEx_Pas(Src, Dst: PColor32; Count: Integer; M: Cardinal);
var
  PM: PByteArray;
begin
  PM := @MulDiv255Table[M];
  while Count > 0 do
  begin
    Dst^ := MergeReg((PM[Src^ shr 24] shl 24) or (Src^ and $00FFFFFF), Dst^);
    Inc(Src);
    Inc(Dst);
    Dec(Count);
  end;
end;


//------------------------------------------------------------------------------
//
//      Color algebra
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// ColorAdd
//------------------------------------------------------------------------------
function ColorAdd_Pas(C1, C2: TColor32): TColor32;
var
  Xe: TColor32Entry absolute C1;
  Ye: TColor32Entry absolute C2;
  R: TColor32Entry absolute Result;
begin
  R.A := Clamp(Xe.A + Ye.A, 255);
  R.R := Clamp(Xe.R + Ye.R, 255);
  R.G := Clamp(Xe.G + Ye.G, 255);
  R.B := Clamp(Xe.B + Ye.B, 255);
end;


//------------------------------------------------------------------------------
// ColorAdd_Pas_Sanyin
//
// - Rc = Min(C1c + C2c, 255), for A, R, G and B
//
// - A+G and R+B are added together in one 32-bit register each, without
//   branches. Bit 8 of a channel is set when the sum is over 255; it is
//   turned into a $FF mask for that channel:
//   M = S and $01000100,  S = S or (M - M shr 8)
//
// - The results are identical to ColorAdd_Pas and ColorAdd_SSE2.
//------------------------------------------------------------------------------
function ColorAdd_Pas_Sanyin(C1, C2: TColor32): TColor32;
var
  SRB, SAG, M: Cardinal;
begin
  SRB := (C1 and $00FF00FF) + (C2 and $00FF00FF);
  SAG := ((C1 shr 8) and $00FF00FF) + ((C2 shr 8) and $00FF00FF);

  M := SRB and $01000100;
  SRB := (SRB or (M - (M shr 8))) and $00FF00FF;
  M := SAG and $01000100;
  SAG := (SAG or (M - (M shr 8))) and $00FF00FF;

  Result := (SAG shl 8) or SRB;
end;


//------------------------------------------------------------------------------
// ColorSub
//------------------------------------------------------------------------------
function ColorSub_Pas(C1, C2: TColor32): TColor32;
var
  Xe: TColor32Entry absolute C1;
  Ye: TColor32Entry absolute C2;
  R: TColor32Entry absolute Result;
  Temp: SmallInt;
begin
  Temp := Xe.A - Ye.A;
  if Temp < 0 then
    R.A := 0
  else
    R.A := Temp;
  Temp := Xe.R - Ye.R;
  if Temp < 0 then
    R.R := 0
  else
    R.R := Temp;
  Temp := Xe.G - Ye.G;
  if Temp < 0 then
    R.G := 0
  else
    R.G := Temp;
  Temp := Xe.B - Ye.B;
  if Temp < 0 then
    R.B := 0
  else
    R.B := Temp;
end;


//------------------------------------------------------------------------------
// ColorSub_Pas_Sanyin
//
// - Rc = Max(C1c - C2c, 0), for A, R, G and B
//
// - A+G and R+B are subtracted together in one 32-bit register each, without
//   branches. 256 is added to each channel first, so a channel never borrows
//   from the next one (256 + C1c - C2c is 1..511), and bit 8 stays set only
//   when C1c >= C2c; it is turned into a $FF mask that keeps the channel:
//   M = S and $01000100,  S = S and (M - M shr 8)
//
// - The results are identical to ColorSub_Pas and ColorSub_SSE2.
//------------------------------------------------------------------------------
function ColorSub_Pas_Sanyin(C1, C2: TColor32): TColor32;
var
  SRB, SAG, M: Cardinal;
begin
  SRB := ((C1 and $00FF00FF) or $01000100) - (C2 and $00FF00FF);
  SAG := (((C1 shr 8) and $00FF00FF) or $01000100) - ((C2 shr 8) and $00FF00FF);

  M := SRB and $01000100;
  SRB := SRB and (M - (M shr 8));
  M := SAG and $01000100;
  SAG := SAG and (M - (M shr 8));

  Result := (SAG shl 8) or SRB;
end;


//------------------------------------------------------------------------------
// ColorDiv
//------------------------------------------------------------------------------
function ColorDiv_Pas(C1, C2: TColor32): TColor32;
var
  C1e: TColor32Entry absolute C1;
  C2e: TColor32Entry absolute C2;
  Re: TColor32Entry absolute Result;
  Temp: Word;
begin
  if C1e.A = 0 then
    Re.A := $FF
  else
  begin
    Temp := (C2e.A shl 8) div C1e.A;
    if Temp > $FF then
      Re.A := $FF
    else
      Re.A := Temp;
  end;

  if C1e.R = 0 then
    Re.R := $FF
  else
  begin
    Temp := (C2e.R shl 8) div C1e.R;
    if Temp > $FF then
      Re.R := $FF
    else
      Re.R := Temp;
  end;

  if C1e.G = 0 then
    Re.G := $FF
  else
  begin
    Temp := (C2e.G shl 8) div C1e.G;
    if Temp > $FF then
      Re.G := $FF
    else
      Re.G := Temp;
  end;

  if C1e.B = 0 then
    Re.B := $FF
  else
  begin
    Temp := (C2e.B shl 8) div C1e.B;
    if Temp > $FF then
      Re.B := $FF
    else
      Re.B := Temp;
  end;
end;


//------------------------------------------------------------------------------
// ColorDiv_Pas_Sanyin
//
// - Rc = Min(Round(255 * C2c / C1c), 255), for A, R, G and B.
//   C1c = 0 gives 255 (as ColorDiv_Pas). Ties are rounded up.
//
// - C2c >= C1c: the result is always 255. This is done for all channels at
//   once with a mask, without branches (as in ColorMax_Pas_Sanyin).
//
// - C2c < C1c: no division. With R = Ceil(255 * 2^16 / C1c) (table below),
//   Round(255 * C2c / C1c) = (C2c * R + 32768) shr 16
//   which is exact for all C2c < C1c (checked for all byte pairs).
//   C2c * R < 2^24, so it fits in 32 bits.
//   For C2c >= C1c the value is not used (the mask sets the channel to $FF).
//
// - The results are exact. ColorDiv_Pas calculates 256 * C2c div C1c (4 real
//   divisions): 11.8% of the byte pairs differ from the exact value, max 1.
//------------------------------------------------------------------------------
const
  // ColorDivRecip_Sanyin[a] = Ceil(255 * 65536 / a), a > 0
  ColorDivRecip_Sanyin: array[Byte] of Cardinal = (
    $000000, $FF0000, $7F8000, $550000, $3FC000, $330000, $2A8000, $246DB7,
    $1FE000, $1C5556, $198000, $172E8C, $154000, $139D8A, $1236DC, $110000,
    $0FF000, $0F0000, $0E2AAB, $0D6BCB, $0CC000, $0C2493, $0B9746, $0B1643,
    $0AA000, $0A3334, $09CEC5, $0971C8, $091B6E, $08CB09, $088000, $0839CF,
    $07F800, $07BA2F, $078000, $074925, $071556, $06E454, $06B5E6, $0689D9,
    $066000, $063832, $06124A, $05EE24, $05CBA3, $05AAAB, $058B22, $056CF0,
    $055000, $05343F, $05199A, $050000, $04E763, $04CFB3, $04B8E4, $04A2E9,
    $048DB7, $047944, $046585, $045271, $044000, $042E2A, $041CE8, $040C31,
    $03FC00, $03EC4F, $03DD18, $03CE55, $03C000, $03B217, $03A493, $039770,
    $038AAB, $037E40, $03722A, $036667, $035AF3, $034FCB, $0344ED, $033A55,
    $033000, $0325EE, $031C19, $031282, $030925, $030000, $02F712, $02EE59,
    $02E5D2, $02DD7C, $02D556, $02CD5D, $02C591, $02BDF0, $02B678, $02AF29,
    $02A800, $02A0FE, $029A20, $029365, $028CCD, $028657, $028000, $0279CA,
    $0273B2, $026DB7, $0267DA, $026218, $025C72, $0256E7, $025175, $024C1C,
    $0246DC, $0241B3, $023CA2, $0237A7, $0232C3, $022DF3, $022939, $022493,
    $022000, $021B82, $021715, $0212BC, $020E74, $020A3E, $020619, $020205,
    $01FE00, $01FA0C, $01F628, $01F253, $01EE8C, $01EAD4, $01E72B, $01E38F,
    $01E000, $01DC80, $01D90C, $01D5A4, $01D24A, $01CEFB, $01CBB8, $01C881,
    $01C556, $01C235, $01BF20, $01BC15, $01B915, $01B61F, $01B334, $01B052,
    $01AD7A, $01AAAB, $01A7E6, $01A52A, $01A277, $019FCC, $019D2B, $019A91,
    $019800, $019578, $0192F7, $01907E, $018E0D, $018BA3, $018941, $0186E6,
    $018493, $018246, $018000, $017DC2, $017B89, $017958, $01772D, $017508,
    $0172E9, $0170D1, $016EBE, $016CB2, $016AAB, $0168AA, $0166AF, $0164B9,
    $0162C9, $0160DE, $015EF8, $015D18, $015B3C, $015966, $015795, $0155C8,
    $015400, $01523E, $01507F, $014EC5, $014D10, $014B5F, $0149B3, $01480B,
    $014667, $0144C7, $01432C, $014194, $014000, $013E71, $013CE5, $013B5D,
    $0139D9, $013859, $0136DC, $013563, $0133ED, $01327B, $01310C, $012FA1,
    $012E39, $012CD5, $012B74, $012A16, $0128BB, $012763, $01260E, $0124BD,
    $01236E, $012223, $0120DA, $011F94, $011E51, $011D11, $011BD4, $011A99,
    $011962, $01182C, $0116FA, $0115CA, $01149D, $011372, $01124A, $011124,
    $011000, $010EE0, $010DC1, $010CA5, $010B8B, $010A73, $01095E, $01084B,
    $01073A, $01062C, $01051F, $010415, $01030D, $010207, $010103, $010000);

function ColorDiv_Pas_Sanyin(C1, C2: TColor32): TColor32;
var
  M, Mask: Cardinal;
begin
  // Mask = $FF in each channel where C2c >= C1c
  M := (((C2 and $00FF00FF) or $01000100) - (C1 and $00FF00FF)) and $01000100;
  Mask := M - (M shr 8);
  M := ((((C2 shr 8) and $00FF00FF) or $01000100) - ((C1 shr 8) and $00FF00FF)) and $01000100;
  Mask := Mask or ((M - (M shr 8)) shl 8);

  Result :=
    (((((C2 shr 24) * ColorDivRecip_Sanyin[C1 shr 24] + 32768) shr 16) and $FF) shl 24) or
    ((((((C2 shr 16) and $FF) * ColorDivRecip_Sanyin[(C1 shr 16) and $FF] + 32768) shr 16) and $FF) shl 16) or
    ((((((C2 shr 8) and $FF) * ColorDivRecip_Sanyin[(C1 shr 8) and $FF] + 32768) shr 16) and $FF) shl 8) or
    ((((C2 and $FF) * ColorDivRecip_Sanyin[C1 and $FF] + 32768) shr 16) and $FF) or
    Mask;
end;


//------------------------------------------------------------------------------
// ColorDivCore_Sanyin (used by ColorDodge_Pas_Sanyin and ColorBurn_Pas_Sanyin)
//
// - For each channel: Bc = 0: 0; Bc >= Ac: 255; else Round(255 * Bc / Ac),
//   ties rounded up.
//
// - Same math as ColorDiv_Pas_Sanyin (table ColorDivRecip_Sanyin, no division);
//   the only difference is Bc = 0, which gives 0 also when Ac = 0.
//------------------------------------------------------------------------------
function ColorDivCore_Sanyin(A, B: TColor32): TColor32; {$IFDEF USEINLINING}inline;{$ENDIF}
var
  M, NZ: Cardinal;
begin
  // Bit 8 of each 16-bit lane: Bc >= Ac and Bc <> 0; then $FF in that channel
  M := (((B and $00FF00FF) or $01000100) - (A and $00FF00FF)) and $01000100;
  NZ := ((B and $00FF00FF) + $00FF00FF) and $01000100;
  M := M and NZ;
  Result := M - (M shr 8);
  M := ((((B shr 8) and $00FF00FF) or $01000100) - ((A shr 8) and $00FF00FF)) and $01000100;
  NZ := (((B shr 8) and $00FF00FF) + $00FF00FF) and $01000100;
  M := M and NZ;
  Result := Result or ((M - (M shr 8)) shl 8);

  // Round(255 * Bc / Ac) for Bc < Ac (0 for Bc = 0)
  Result := Result or
    (((((B shr 24) * ColorDivRecip_Sanyin[A shr 24] + 32768) shr 16) and $FF) shl 24) or
    ((((((B shr 16) and $FF) * ColorDivRecip_Sanyin[(A shr 16) and $FF] + 32768) shr 16) and $FF) shl 16) or
    ((((((B shr 8) and $FF) * ColorDivRecip_Sanyin[(A shr 8) and $FF] + 32768) shr 16) and $FF) shl 8) or
    ((((B and $FF) * ColorDivRecip_Sanyin[A and $FF] + 32768) shr 16) and $FF);
end;


//------------------------------------------------------------------------------
// ColorModulate
//------------------------------------------------------------------------------
function ColorModulate_Pas(C1, C2: TColor32): TColor32;
var
  C1e: TColor32Entry absolute C1;
  C2e: TColor32Entry absolute C2;
  Re: TColor32Entry absolute Result;
begin
  Re.A := (C2e.A * C1e.A + $80) shr 8;
  Re.R := (C2e.R * C1e.R + $80) shr 8;
  Re.G := (C2e.G * C1e.G + $80) shr 8;
  Re.B := (C2e.B * C1e.B + $80) shr 8;
end;


//------------------------------------------------------------------------------
// ColorModulate_Pas_Sanyin
//
// - Rc = Round(C1c * C2c / 255), for A, R, G and B
//
// - The division is exact and rounded, without a division instruction:
//   X = C1c * C2c + 128
//   Round(X / 255) = (X + X shr 8) shr 8          (exact for 0 <= X - 128 <= 65025)
//
// - A+G and R+B are rounded together in one 32-bit register each; every
//   channel fits in 16 bits (65025 + 128 + 254 < 65536).
//
// - The results are exact. ColorModulate_Pas divides by 256 instead of 255
//   (67.7% of the test pixels differ, max 1).
//------------------------------------------------------------------------------
function ColorModulate_Pas_Sanyin(C1, C2: TColor32): TColor32;
var
  XAG, XRB: Cardinal;
begin
  XAG := (((C1 shr 24) * (C2 shr 24)) shl 16) or
    (((C1 shr 8) and $FF) * ((C2 shr 8) and $FF));
  XRB := ((((C1 shr 16) and $FF) * ((C2 shr 16) and $FF)) shl 16) or
    ((C1 and $FF) * (C2 and $FF));

  XAG := XAG + $00800080;
  XRB := XRB + $00800080;
  XAG := ((XAG + ((XAG shr 8) and $00FF00FF)) shr 8) and $00FF00FF;
  XRB := ((XRB + ((XRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF;

  Result := (XAG shl 8) or XRB;
end;


//------------------------------------------------------------------------------
// ColorMax
//------------------------------------------------------------------------------
function ColorMax_Pas(C1, C2: TColor32): TColor32;
var
  REnt: TColor32Entry absolute Result;
  C2Ent: TColor32Entry absolute C2;
begin
  Result := C1;
  with C2Ent do
  begin
    if A > REnt.A then REnt.A := A;
    if R > REnt.R then REnt.R := R;
    if G > REnt.G then REnt.G := G;
    if B > REnt.B then REnt.B := B;
  end;
end;


//------------------------------------------------------------------------------
// ColorMax_Pas_Sanyin
//
// - Rc = Max(C1c, C2c), for A, R, G and B
//
// - No branches. For two channels at a time, 256 is added to each channel of
//   C1 before C2 is subtracted, so a channel never borrows from the next one
//   (256 + C1c - C2c is 1..511), and bit 8 stays set only when C1c >= C2c.
//   It is turned into a $FF mask (M - M shr 8) that selects C1c:
//   Result = C2 xor ((C1 xor C2) and Mask)
//
// - The results are identical to ColorMax_Pas and ColorMax_SSE2.
//------------------------------------------------------------------------------
function ColorMax_Pas_Sanyin(C1, C2: TColor32): TColor32;
var
  M, Mask: Cardinal;
begin
  M := (((C1 and $00FF00FF) or $01000100) - (C2 and $00FF00FF)) and $01000100;
  Mask := M - (M shr 8);
  M := ((((C1 shr 8) and $00FF00FF) or $01000100) - ((C2 shr 8) and $00FF00FF)) and $01000100;
  Mask := Mask or ((M - (M shr 8)) shl 8);

  // Mask is $FF in the channels where C1c >= C2c
  Result := C2 xor ((C1 xor C2) and Mask);
end;


//------------------------------------------------------------------------------
// ColorMin
//------------------------------------------------------------------------------
function ColorMin_Pas(C1, C2: TColor32): TColor32;
var
  REnt: TColor32Entry absolute Result;
  C2Ent: TColor32Entry absolute C2;
begin
  Result := C1;
  with C2Ent do
  begin
    if A < REnt.A then REnt.A := A;
    if R < REnt.R then REnt.R := R;
    if G < REnt.G then REnt.G := G;
    if B < REnt.B then REnt.B := B;
  end;
end;


//------------------------------------------------------------------------------
// ColorMin_Pas_Sanyin
//
// - Rc = Min(C1c, C2c), for A, R, G and B
//
// - Same mask as ColorMax_Pas_Sanyin ($FF where C1c >= C2c), but it selects
//   C2c: Result = C1 xor ((C1 xor C2) and Mask)
//
// - The results are identical to ColorMin_Pas and ColorMin_SSE2.
//------------------------------------------------------------------------------
function ColorMin_Pas_Sanyin(C1, C2: TColor32): TColor32;
var
  M, Mask: Cardinal;
begin
  M := (((C1 and $00FF00FF) or $01000100) - (C2 and $00FF00FF)) and $01000100;
  Mask := M - (M shr 8);
  M := ((((C1 shr 8) and $00FF00FF) or $01000100) - ((C2 shr 8) and $00FF00FF)) and $01000100;
  Mask := Mask or ((M - (M shr 8)) shl 8);

  // Mask is $FF in the channels where C1c >= C2c
  Result := C1 xor ((C1 xor C2) and Mask);
end;


//------------------------------------------------------------------------------
// ColorDifference
//------------------------------------------------------------------------------
function ColorDifference_Pas(C1, C2: TColor32): TColor32;
var
  Xe: TColor32Entry absolute C1;
  Ye: TColor32Entry absolute C2;
  R: TColor32Entry absolute Result;
begin
  R.A := Abs(Xe.A - Ye.A);
  R.R := Abs(Xe.R - Ye.R);
  R.G := Abs(Xe.G - Ye.G);
  R.B := Abs(Xe.B - Ye.B);
end;


//------------------------------------------------------------------------------
// ColorDifference_Pas_Sanyin
//
// - Rc = Abs(C1c - C2c) = Max(C1c, C2c) - Min(C1c, C2c), for A, R, G and B
//
// - No branches. The mask is the same as in ColorMax_Pas_Sanyin ($FF where
//   C1c >= C2c); it gives Max and Min of all four channels at once. Every byte
//   of Max is >= the byte of Min, so one 32-bit subtraction has no borrows.
//
// - The results are identical to ColorDifference_Pas and ColorDifference_SSE2.
//------------------------------------------------------------------------------
function ColorDifference_Pas_Sanyin(C1, C2: TColor32): TColor32;
var
  M, Mask, X: Cardinal;
begin
  M := (((C1 and $00FF00FF) or $01000100) - (C2 and $00FF00FF)) and $01000100;
  Mask := M - (M shr 8);
  M := ((((C1 shr 8) and $00FF00FF) or $01000100) - ((C2 shr 8) and $00FF00FF)) and $01000100;
  Mask := Mask or ((M - (M shr 8)) shl 8);

  // Mask is $FF in the channels where C1c >= C2c
  X := (C1 xor C2) and Mask;
  Result := (C2 xor X) - (C1 xor X); // Max - Min
end;


//------------------------------------------------------------------------------
// ColorDifference
//------------------------------------------------------------------------------
function ColorExclusion_Pas(C1, C2: TColor32): TColor32;
var
  Xe: TColor32Entry absolute C1;
  Ye: TColor32Entry absolute C2;
  R: TColor32Entry absolute Result;
begin
  R.A := Xe.A + Ye.A - ((Xe.A * Ye.A) shr 7);
  R.R := Xe.R + Ye.R - ((Xe.R * Ye.R) shr 7);
  R.G := Xe.G + Ye.G - ((Xe.G * Ye.G) shr 7);
  R.B := Xe.B + Ye.B - ((Xe.B * Ye.B) shr 7);
end;


//------------------------------------------------------------------------------
// ColorExclusion_Pas_Sanyin
//
// - Rc = Round(C1c + C2c - 2 * C1c * C2c / 255) = Round(N / 255)
//   N  = 255 * (C1c + C2c) - 2 * C1c * C2c        (always 0..65025)
//   for A, R, G and B
//
// - The division is exact and rounded, without a division instruction:
//   Round(N / 255) = (S + S shr 8) shr 8,  S = N + 128
//
// - A+G and R+B are calculated together in one 32-bit register each; every
//   channel of N fits in 16 bits. Intermediate values may overflow a channel,
//   but the final N of each channel is 0..65025, so the 32-bit result is exact.
//
// - The results are exact. ColorExclusion_Pas and ColorExclusion_SSE2 use
//   (C1c * C2c) shr 7, which differs from the exact value in 80.7% of the
//   byte pairs, max 3.
//------------------------------------------------------------------------------
function ColorExclusion_Pas_Sanyin(C1, C2: TColor32): TColor32;
var
  NRB, NAG: Cardinal;
begin
  NRB := ((C1 and $00FF00FF) + (C2 and $00FF00FF)) * 255 -
    2 * (((((C1 shr 16) and $FF) * ((C2 shr 16) and $FF)) shl 16) or
         ((C1 and $FF) * (C2 and $FF))) +
    $00800080;
  NAG := (((C1 shr 8) and $00FF00FF) + ((C2 shr 8) and $00FF00FF)) * 255 -
    2 * ((((C1 shr 24) * (C2 shr 24)) shl 16) or
         (((C1 shr 8) and $FF) * ((C2 shr 8) and $FF))) +
    $00800080;

  NRB := ((NRB + ((NRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF;
  NAG := (NAG + ((NAG shr 8) and $00FF00FF)) and $FF00FF00;

  Result := NAG or NRB;
end;


//------------------------------------------------------------------------------
// ColorAverage
//------------------------------------------------------------------------------
function ColorAverage_Pas(C1, C2: TColor32): TColor32;
//(A + B)/2 = (A and B) + (A xor B)/2
var
  C3 : TColor32;
begin
  C3 := C1;
  C1 := C1 xor C2;
  C1 := C1 shr 1;
  C1 := C1 and $7F7F7F7F;
  C3 := C3 and C2;
  Result := C3 + C1;
end;


//------------------------------------------------------------------------------
// ColorScale
//------------------------------------------------------------------------------
function ColorScale_Pas(C: TColor32; W: Cardinal): TColor32;
var
  Ce: TColor32Entry absolute C;
var
  r1, g1, b1, a1: Cardinal;
begin
  a1 := Ce.A * W shr 8;
  r1 := Ce.R * W shr 8;
  g1 := Ce.G * W shr 8;
  b1 := Ce.B * W shr 8;

  if a1 > 255 then a1 := 255;
  if r1 > 255 then r1 := 255;
  if g1 > 255 then g1 := 255;
  if b1 > 255 then b1 := 255;

  Result := a1 shl 24 + r1 shl 16 + g1 shl 8 + b1;
end;


//------------------------------------------------------------------------------
// ColorScale_Pas_Sanyin
//
// - Rc = Min(Round(Cc * W / 255), 255), for A, R, G and B.
//   W = 255 is no change, W > 255 makes the color brighter.
//
// - W <= 255: two channels in one 32-bit register (16-bit lanes):
//   X = Cc * W + 128, Round(X / 255) = (X + X shr 8) shr 8
//   (exact for 0 <= X - 128 <= 65025).
//
// - W > 255: ColorScale_Big_Sanyin, in a separate function so that the
//   W <= 255 path stays short.
//
// - The results are exact. ColorScale_Pas uses Cc * W shr 8 (W = 256 is no
//   change), so it differs from this by up to 2.
//------------------------------------------------------------------------------
function Min65025_Sanyin(X: Cardinal): Cardinal; inline;
var
  D: Cardinal;
begin
  // X < 2^31; bit 31 of D is set when X < 65025
  D := X - 65025;
  Result := 65025 + (D and Cardinal(-Integer(D shr 31)));
end;

function ColorScale_Big_Sanyin(C: TColor32; W: Cardinal): TColor32;
var
  a1, r1, g1, b1: Cardinal;
begin
  // Cc >= 1: Cc * W >= 65025 already for W >= 65025, so the result is the same
  if W > $FFFF then
    W := $FFFF;

  // Round(Min(Cc * W, 65025) / 255) = Min(Round(Cc * W / 255), 255), no branches
  a1 := Min65025_Sanyin((C shr 24) * W) + 128;
  r1 := Min65025_Sanyin(((C shr 16) and $FF) * W) + 128;
  g1 := Min65025_Sanyin(((C shr 8) and $FF) * W) + 128;
  b1 := Min65025_Sanyin((C and $FF) * W) + 128;

  Result :=
    ((a1 + a1 shr 8) shr 8) shl 24 or
    ((r1 + r1 shr 8) shr 8) shl 16 or
    ((g1 + g1 shr 8) shr 8) shl 8 or
    ((b1 + b1 shr 8) shr 8);
end;

function ColorScale_Pas_Sanyin(C: TColor32; W: Cardinal): TColor32;
var
  XRB, XAG: Cardinal;
begin
  if W > 255 then
    Exit(ColorScale_Big_Sanyin(C, W));

  XRB := (C and $00FF00FF) * W + $00800080;
  XAG := ((C shr 8) and $00FF00FF) * W + $00800080;

  Result :=
    ((XAG + ((XAG shr 8) and $00FF00FF)) and $FF00FF00) or
    (((XRB + ((XRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF);
end;


//------------------------------------------------------------------------------
// ColorScreen
//------------------------------------------------------------------------------
function ColorScreen_Pas(B, S: TColor32): TColor32;
var
  Be: TColor32Entry absolute B;
  Se: TColor32Entry absolute S;
  R: TColor32Entry absolute Result;
begin
  R.A := Be.A + Se.A - (Be.A * Se.A) div 255;
  R.R := Be.R + Se.R - (Be.R * Se.R) div 255;
  R.G := Be.G + Se.G - (Be.G * Se.G) div 255;
  R.B := Be.B + Se.B - (Be.B * Se.B) div 255;
end;


//------------------------------------------------------------------------------
// ColorScreen_Pas_Sanyin
//
// - Rc = Round(Bc + Sc - Bc * Sc / 255)
//      = 255 - Round((255 - Bc) * (255 - Sc) / 255), for A, R, G and B
//   (x / 255 is never exactly n + 0.5, so both roundings are the same)
//
// - So Screen = not Modulate(not B, not S), with the exact math of
//   ColorModulate_Pas_Sanyin:
//   X = (255 - Bc) * (255 - Sc) + 128
//   Round(X / 255) = (X + X shr 8) shr 8          (exact for 0 <= X - 128 <= 65025)
//
// - A+G and R+B are calculated together in one 32-bit register each.
//
// - The results are exact. ColorScreen_Pas truncates (div 255), so 48.5% of
//   the byte pairs differ from the exact value, max 1.
//------------------------------------------------------------------------------
function ColorScreen_Pas_Sanyin(B, S: TColor32): TColor32;
var
  XAG, XRB: Cardinal;
begin
  B := not B;
  S := not S;

  XAG := (((B shr 24) * (S shr 24)) shl 16) or
    (((B shr 8) and $FF) * ((S shr 8) and $FF));
  XRB := ((((B shr 16) and $FF) * ((S shr 16) and $FF)) shl 16) or
    ((B and $FF) * (S and $FF));

  XAG := XAG + $00800080;
  XRB := XRB + $00800080;
  XAG := ((XAG + ((XAG shr 8) and $00FF00FF)) shr 8) and $00FF00FF;
  XRB := ((XRB + ((XRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF;

  Result := not ((XAG shl 8) or XRB);
end;


//------------------------------------------------------------------------------
// ColorDodge
//------------------------------------------------------------------------------
function ColorDodge_Pas(B, S: TColor32): TColor32;

  function Dodge(B, S: Byte): Byte;
  begin
    if B = 0 then
      Result := 0
    else
    if S = 255 then
      Result := 255
    else
      Result := Clamp((255 * B) div (255 - S), 255);
  end;

var
  Be: TColor32Entry absolute B;
  Se: TColor32Entry absolute S;
  R: TColor32Entry absolute Result;
begin
  R.A := Dodge(Be.A, Se.A);
  R.R := Dodge(Be.R, Se.R);
  R.G := Dodge(Be.G, Se.G);
  R.B := Dodge(Be.B, Se.B);
end;


//------------------------------------------------------------------------------
// ColorDodge_Pas_Sanyin
//
// - Rc = 0 when Bc = 0, else Min(Round(255 * Bc / (255 - Sc)), 255), for A, R, G
//   and B (Sc = 255 gives 255). Ties are rounded up.
//
// - ColorDivCore_Sanyin(not S, B): no division, no branches.
//
// - The results are exact. ColorDodge_Pas truncates (255 * B div (255 - S)):
//   24.2% of the byte pairs differ from the exact value, max 1.
//------------------------------------------------------------------------------
function ColorDodge_Pas_Sanyin(B, S: TColor32): TColor32;
begin
  Result := ColorDivCore_Sanyin(not S, B);
end;


//------------------------------------------------------------------------------
// ColorBurn
//------------------------------------------------------------------------------
function ColorBurn_Pas(B, S: TColor32): TColor32;

  function Burn(B, S: Byte): Byte;
  begin
    if B = 255 then
      Result := 255
    else
    if S = 0 then
      Result := 0
    else
      Result := 255 - Clamp(255 * (255 - B) div S, 255);
  end;

var
  Be: TColor32Entry absolute B;
  Se: TColor32Entry absolute S;
  R: TColor32Entry absolute Result;
begin
  R.A := Burn(Be.A, Se.A);
  R.R := Burn(Be.R, Se.R);
  R.G := Burn(Be.G, Se.G);
  R.B := Burn(Be.B, Se.B);
end;


//------------------------------------------------------------------------------
// ColorBurn_Pas_Sanyin
//
// - Rc = 255 when Bc = 255, else 255 - Min(Round(255 * (255 - Bc) / Sc), 255),
//   for A, R, G and B (Sc = 0 gives 0). Ties of the inner value are rounded up.
//
// - not ColorDivCore_Sanyin(S, not B): no division, no branches.
//
// - The results are exact. ColorBurn_Pas truncates (255 * (255 - B) div S):
//   24.2% of the byte pairs differ from the exact value, max 1.
//------------------------------------------------------------------------------
function ColorBurn_Pas_Sanyin(B, S: TColor32): TColor32;
begin
  Result := not ColorDivCore_Sanyin(S, not B);
end;


//------------------------------------------------------------------------------
//
//      Blended color algebra
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// BlendColorAdd
//------------------------------------------------------------------------------
function BlendColorAdd_Pas(C1, C2: TColor32): TColor32;
var
  Xe: TColor32Entry absolute C1;
  Ye: TColor32Entry absolute C2;
  R: TColor32Entry absolute Result;
  Af, Ab: PByteArray;
begin
  Af := @MulDiv255Table[Xe.A];
  Ab := @MulDiv255Table[not Xe.A];
  R.A := Af[Clamp(Xe.A + Ye.A, 255)] + Ab[Ye.A];
  R.R := Af[Clamp(Xe.R + Ye.R, 255)] + Ab[Ye.R];
  R.G := Af[Clamp(Xe.G + Ye.G, 255)] + Ab[Ye.G];
  R.B := Af[Clamp(Xe.B + Ye.B, 255)] + Ab[Ye.B];
end;


//------------------------------------------------------------------------------
// BlendColorAdd_Pas_Sanyin
//
// - Tc = Min(C1c + C2c, 255)
//   Rc = Round((Tc * A1 + C2c * (255 - A1)) / 255), for A, R, G and B
//
// - Tc is calculated without branches, as in ColorAdd_Pas_Sanyin: R+B and A+G
//   are added in two 32-bit registers with 16-bit lanes; bit 8 of a lane is set
//   when the sum is > 255, and then the lane is set to $FF.
//
// - A1 is the same for all channels, so the blend is done for two channels at
//   once: X = Tc * A1 + C2c * (255 - A1) + 128 (fits in 16 bits per lane),
//   Round(X / 255) = (X + X shr 8) shr 8.
//
// - The results are exact (BlendColorAdd_Pas adds two rounded table values:
//   9.2% of the channels differ from the exact value, max 1).
//------------------------------------------------------------------------------
function BlendColorAdd_Pas_Sanyin(C1, C2: TColor32): TColor32;
var
  TRB, TAG, M, Wa, InvWa: Cardinal;
begin
  // Tc = Min(C1c + C2c, 255)
  TRB := (C1 and $00FF00FF) + (C2 and $00FF00FF);
  TAG := ((C1 shr 8) and $00FF00FF) + ((C2 shr 8) and $00FF00FF);
  M := TRB and $01000100;
  TRB := (TRB or (M - (M shr 8))) and $00FF00FF;
  M := TAG and $01000100;
  TAG := (TAG or (M - (M shr 8))) and $00FF00FF;

  // Rc = Round((Tc * A1 + C2c * (255 - A1)) / 255)
  Wa := C1 shr 24;
  InvWa := Wa xor $FF;
  TRB := TRB * Wa + (C2 and $00FF00FF) * InvWa + $00800080;
  TAG := TAG * Wa + ((C2 shr 8) and $00FF00FF) * InvWa + $00800080;

  Result :=
    ((TAG + ((TAG shr 8) and $00FF00FF)) and $FF00FF00) or
    (((TRB + ((TRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF);
end;


//------------------------------------------------------------------------------
// BlendColorModulate
//------------------------------------------------------------------------------
function BlendColorModulate_Pas(C1, C2: TColor32): TColor32;
var
  C1e: TColor32Entry absolute C1;
  C2e: TColor32Entry absolute C2;
  R: TColor32Entry absolute Result;
  Af, Ab: PByteArray;
begin
  Af := @MulDiv255Table[C1e.A];
  Ab := @MulDiv255Table[not C1e.A];
  R.A := Af[(C2e.A * C1e.A + $80) shr 8] + Ab[C2e.A];
  R.R := Af[(C2e.R * C1e.R + $80) shr 8] + Ab[C2e.R];
  R.G := Af[(C2e.G * C1e.G + $80) shr 8] + Ab[C2e.G];
  R.B := Af[(C2e.B * C1e.B + $80) shr 8] + Ab[C2e.B];
end;


//------------------------------------------------------------------------------
// BlendColorModulate_Pas_Sanyin
//
// - Tc = Round(C1c * C2c / 255)
//   Rc = Round((Tc * A1 + C2c * (255 - A1)) / 255), for A, R, G and B
//
// - Tc has the exact math of ColorModulate_Pas_Sanyin:
//   X = C1c * C2c + 128, Round(X / 255) = (X + X shr 8) shr 8
//   two channels in one 32-bit register.
//
// - A1 is the same for all channels, so the blend is done for two channels at
//   once, with the same rounding.
//
// - The results are exact (BlendColorModulate_Pas multiplies with shr 8,
//   that is / 256, and adds two rounded table values: 24.9% of the channels
//   differ from the exact value, max 2).
//------------------------------------------------------------------------------
function BlendColorModulate_Pas_Sanyin(C1, C2: TColor32): TColor32;
var
  TRB, TAG, Wa, InvWa: Cardinal;
begin
  // Tc = Round(C1c * C2c / 255)
  TAG := (((C1 shr 24) * (C2 shr 24)) shl 16) or
    (((C1 shr 8) and $FF) * ((C2 shr 8) and $FF));
  TRB := ((((C1 shr 16) and $FF) * ((C2 shr 16) and $FF)) shl 16) or
    ((C1 and $FF) * (C2 and $FF));
  TAG := TAG + $00800080;
  TRB := TRB + $00800080;
  TAG := ((TAG + ((TAG shr 8) and $00FF00FF)) shr 8) and $00FF00FF;
  TRB := ((TRB + ((TRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF;

  // Rc = Round((Tc * A1 + C2c * (255 - A1)) / 255)
  Wa := C1 shr 24;
  InvWa := Wa xor $FF;
  TRB := TRB * Wa + (C2 and $00FF00FF) * InvWa + $00800080;
  TAG := TAG * Wa + ((C2 shr 8) and $00FF00FF) * InvWa + $00800080;

  Result :=
    ((TAG + ((TAG shr 8) and $00FF00FF)) and $FF00FF00) or
    (((TRB + ((TRB shr 8) and $00FF00FF)) shr 8) and $00FF00FF);
end;


//------------------------------------------------------------------------------
//
//      Misc.
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// LightenReg
//------------------------------------------------------------------------------
function LightenReg_Pas(C: TColor32; Amount: Integer): TColor32;
var
  r, g, b: Integer;
  CX: TColor32Entry absolute C;
  RX: TColor32Entry absolute Result;
begin
  r := CX.R;
  g := CX.G;
  b := CX.B;

  Inc(r, Amount);
  Inc(g, Amount);
  Inc(b, Amount);

  if r > 255 then r := 255 else if r < 0 then r := 0;
  if g > 255 then g := 255 else if g < 0 then g := 0;
  if b > 255 then b := 255 else if b < 0 then b := 0;

  // preserve alpha
  RX.A := CX.A;
  RX.R := r;
  RX.G := g;
  RX.B := b;
end;


//------------------------------------------------------------------------------
// LightenReg_Pas_Sanyin
//
// - Rc = Clamp(Cc + Amount, 0, 255) for R, G and B. Alpha is not changed.
//
// - One path for Amount >= 0 and one for Amount < 0. Normally the same Amount
//   is used for many pixels, so the branch is predicted well.
//
// - R+B are calculated together in one 32-bit register with 16-bit lanes:
//   Amount >= 0: bit 8 of a lane is set when the sum is > 255, and then
//                the lane is set to $FF.
//   Amount < 0:  bit 8 is set in each lane before the subtraction; it is
//                cleared when the result is < 0, and then the lane is set to 0.
//
// - Correct for any Amount (LightenReg_Pas overflows for Amount near MaxInt).
//------------------------------------------------------------------------------
function LightenReg_Pas_Sanyin(C: TColor32; Amount: Integer): TColor32;
var
  RB, G, M, N: Cardinal;
begin
  if Amount >= 0 then
  begin
    if Amount > 255 then
      Amount := 255;
    RB := (C and $00FF00FF) + Cardinal(Amount) * $00010001;
    G := (C and $0000FF00) + Cardinal(Amount) shl 8;
    M := RB and $01000100;
    RB := (RB or (M - (M shr 8))) and $00FF00FF;
    M := G and $00010000;
    G := (G or (M - (M shr 8))) and $0000FF00;
  end
  else
  begin
    N := Cardinal(-Int64(Amount));
    if N > 255 then
      N := 255;
    RB := ((C and $00FF00FF) or $01000100) - N * $00010001;
    G := ((C and $0000FF00) or $00010000) - N shl 8;
    M := RB and $01000100;
    RB := RB and (M - (M shr 8));
    M := G and $00010000;
    G := G and (M - (M shr 8)) and $0000FF00;
  end;

  Result := (C and $FF000000) or RB or G;
end;


//------------------------------------------------------------------------------
// ScaleMems
//------------------------------------------------------------------------------
procedure ScaleMems_Pas(Dst: PColor32; Count: Integer; Weight: Cardinal);
begin
  if (Count <= 0) or (Weight >= 255) then
    Exit;

  // Scale RGB channels by Weight (0..255), leaving Alpha unchanged.
  while (Count > 0) do
  begin
    Dst^ := (ColorScale(Dst^, Weight) and $00FFFFFF) or (Dst^ and $FF000000);
    Inc(Dst);
    Dec(Count);
  end;
end;


//------------------------------------------------------------------------------
// Premultiply/Unpremultiply
//------------------------------------------------------------------------------
procedure PremultiplyMem_Pas(Pixels: PColor32Entry; Count: Integer);
var
  Div255: PLUT8;
begin
  while Count > 0 do
  begin
    if (Pixels.A = 0) then
      Pixels.ARGB := 0
    else
    if (Pixels.A < 255) then
    begin
      Div255 := @MulDiv255Table[Pixels.A];
      Pixels.R := Div255[Pixels.R];
      Pixels.G := Div255[Pixels.G];
      Pixels.B := Div255[Pixels.B];
(*
      Pixels.R := MulDiv255Table[Pixels.R, Pixels.A];
      Pixels.G := MulDiv255Table[Pixels.G, Pixels.A];
      Pixels.B := MulDiv255Table[Pixels.B, Pixels.A];
*)
    end;
    Inc(Pixels);
    Dec(Count);
  end;
end;

procedure UnpremultiplyMem_Pas(Pixels: PColor32Entry; Count: Integer);
var
  Mul255: PLUT8;
begin
  while Count > 0 do
  begin
    if (Pixels.A = 0) then
      Pixels.ARGB := 0
    else
    if (Pixels.A < 255) then
    begin
      Mul255 := @DivMul255Table[Pixels.A];
      Pixels.R := Mul255[Pixels.R];
      Pixels.G := Mul255[Pixels.G];
      Pixels.B := Mul255[Pixels.B];
(*
      Pixels.R := DivMul255Table[Pixels.A, Pixels.R];
      Pixels.G := DivMul255Table[Pixels.A, Pixels.G];
      Pixels.B := DivMul255Table[Pixels.A, Pixels.B];
*)
    end;
    Inc(Pixels);
    Dec(Count);
  end;
end;


//------------------------------------------------------------------------------
//
//      Bindings
//
//------------------------------------------------------------------------------
procedure RegisterBindingFunctions;
begin
  // pure pascal
  BlendRegistry[@@MergeReg].Add(      @MergeReg_Pas,          [isPascal], BindingPriorityWorse).Name := 'MergeReg_Pas';
  BlendRegistry[@@MergeReg].Add(      @MergeReg_Pas_Table_Sanyin_6,   [isPascal]).Name := 'MergeReg_Pas_Table_Sanyin_6';
  BlendRegistry[@@MergeMem].Add(      @MergeMem_Pas,          [isPascal]).Name := 'MergeMem_Pas';
  BlendRegistry[@@MergeMems].Add(     @MergeMems_Pas,         [isPascal]).Name := 'MergeMems_Pas';
  BlendRegistry[@@MergeMemEx].Add(    @MergeMemEx_Pas,        [isPascal]).Name := 'MergeMemEx_Pas';
  BlendRegistry[@@MergeRegEx].Add(    @MergeRegEx_Pas,        [isPascal]).Name := 'MergeRegEx_Pas';
  BlendRegistry[@@MergeLine].Add(     @MergeLine_Pas,         [isPascal]).Name := 'MergeLine_Pas';
  BlendRegistry[@@MergeLineEx].Add(   @MergeLineEx_Pas,       [isPascal]).Name := 'MergeLineEx_Pas';

  BlendRegistry[@@CombineReg].Add(    @CombineReg_Pas,        [isPascal]).Name := 'CombineReg_Pas';
  BlendRegistry[@@CombineReg].Add(    @CombineReg_Pas_Sanyin, [isPascal]).Name := 'CombineReg_Pas_Sanyin';
  BlendRegistry[@@CombineMem].Add(    @CombineMem_Pas_Retro,  [isPascal]).Name := 'CombineMem_Pas_Retro';
  BlendRegistry[@@CombineMem].Add(    @CombineMem_Pas_Sanyin, [isPascal]).Name := 'CombineMem_Pas_Sanyin';
{$ifdef BENCHMARK}
  BlendRegistry[@@CombineMem].Add(    @CombineMem_Pas_Table,  [isPascal], BindingPriorityWorse).Name := 'CombineMem_Pas_Table';
  BlendRegistry[@@CombineMem].Add(    @CombineMem_Pas_Div255,  [isPascal], BindingPriorityWorse).Name := 'CombineMem_Pas_Div255';
{$endif BENCHMARK}
  BlendRegistry[@@CombineLine].Add(   @CombineLine_Pas,       [isPascal]).Name := 'CombineLine_Pas';

  BlendRegistry[@@BlendReg].Add(      @BlendReg_Pas,          [isPascal]).Name := 'BlendReg_Pas';
  BlendRegistry[@@BlendReg].Add(      @BlendReg_Pas_Sanyin,   [isPascal]).Name := 'BlendReg_Pas_Sanyin';
  BlendRegistry[@@BlendMem].Add(      @BlendMem_Pas,          [isPascal]).Name := 'BlendMem_Pas';
  BlendRegistry[@@BlendMem].Add(      @BlendMem_Pas_Sanyin,   [isPascal]).Name := 'BlendMem_Pas_Sanyin';
  BlendRegistry[@@BlendMems].Add(     @BlendMems_Pas,         [isPascal]).Name := 'BlendMems_Pas';
  BlendRegistry[@@BlendLine].Add(     @BlendLine_Pas,         [isPascal]).Name := 'BlendLine_Pas';
  BlendRegistry[@@BlendRegEx].Add(    @BlendRegEx_Pas,        [isPascal]).Name := 'BlendRegEx_Pas';
  BlendRegistry[@@BlendRegEx].Add(    @BlendRegEx_Pas_Sanyin, [isPascal]).Name := 'BlendRegEx_Pas_Sanyin';
  BlendRegistry[@@BlendMemEx].Add(    @BlendMemEx_Pas,        [isPascal]).Name := 'BlendMemEx_Pas';
  BlendRegistry[@@BlendMemEx].Add(    @BlendMemEx_Pas_Sanyin, [isPascal]).Name := 'BlendMemEx_Pas_Sanyin';
  BlendRegistry[@@BlendLineEx].Add(   @BlendLineEx_Pas,       [isPascal]).Name := 'BlendLineEx_Pas';

  BlendRegistry[@@ColorDiv].Add(      @ColorDiv_Pas,          [isPascal]).Name := 'ColorDiv_Pas';
  BlendRegistry[@@ColorDiv].Add(      @ColorDiv_Pas_Sanyin,   [isPascal]).Name := 'ColorDiv_Pas_Sanyin';
  BlendRegistry[@@ColorAverage].Add(  @ColorAverage_Pas,      [isPascal]).Name := 'ColorAverage_Pas';
  BlendRegistry[@@ColorMax].Add(      @ColorMax_Pas,          [isPascal]).Name := 'ColorMax_Pas';
  BlendRegistry[@@ColorMax].Add(      @ColorMax_Pas_Sanyin,   [isPascal]).Name := 'ColorMax_Pas_Sanyin';
  BlendRegistry[@@ColorMin].Add(      @ColorMin_Pas,          [isPascal]).Name := 'ColorMin_Pas';
  BlendRegistry[@@ColorMin].Add(      @ColorMin_Pas_Sanyin,   [isPascal]).Name := 'ColorMin_Pas_Sanyin';
  BlendRegistry[@@ColorAdd].Add(      @ColorAdd_Pas,          [isPascal]).Name := 'ColorAdd_Pas';
  BlendRegistry[@@ColorAdd].Add(      @ColorAdd_Pas_Sanyin,   [isPascal]).Name := 'ColorAdd_Pas_Sanyin';
  BlendRegistry[@@ColorSub].Add(      @ColorSub_Pas,          [isPascal]).Name := 'ColorSub_Pas';
  BlendRegistry[@@ColorSub].Add(      @ColorSub_Pas_Sanyin,   [isPascal]).Name := 'ColorSub_Pas_Sanyin';
  BlendRegistry[@@ColorModulate].Add( @ColorModulate_Pas,     [isPascal]).Name := 'ColorModulate_Pas';
  BlendRegistry[@@ColorModulate].Add( @ColorModulate_Pas_Sanyin, [isPascal]).Name := 'ColorModulate_Pas_Sanyin';
  BlendRegistry[@@ColorDifference].Add(@ColorDifference_Pas,  [isPascal]).Name := 'ColorDifference_Pas';
  BlendRegistry[@@ColorDifference].Add(@ColorDifference_Pas_Sanyin, [isPascal]).Name := 'ColorDifference_Pas_Sanyin';
  BlendRegistry[@@ColorExclusion].Add(@ColorExclusion_Pas,    [isPascal]).Name := 'ColorExclusion_Pas';
  BlendRegistry[@@ColorExclusion].Add(@ColorExclusion_Pas_Sanyin, [isPascal]).Name := 'ColorExclusion_Pas_Sanyin';
  BlendRegistry[@@ColorScale].Add(    @ColorScale_Pas,        [isPascal]).Name := 'ColorScale_Pas';
  BlendRegistry[@@ColorScale].Add(    @ColorScale_Pas_Sanyin, [isPascal]).Name := 'ColorScale_Pas_Sanyin';
  BlendRegistry[@@ColorScreen].Add(   @ColorScreen_Pas,       [isPascal]).Name := 'ColorScreen_Pas';
  BlendRegistry[@@ColorScreen].Add(   @ColorScreen_Pas_Sanyin, [isPascal]).Name := 'ColorScreen_Pas_Sanyin';
  BlendRegistry[@@ColorDodge].Add(    @ColorDodge_Pas,        [isPascal]).Name := 'ColorDodge_Pas';
  BlendRegistry[@@ColorDodge].Add(    @ColorDodge_Pas_Sanyin, [isPascal]).Name := 'ColorDodge_Pas_Sanyin';
  BlendRegistry[@@ColorBurn].Add(     @ColorBurn_Pas,         [isPascal]).Name := 'ColorBurn_Pas';
  BlendRegistry[@@ColorBurn].Add(     @ColorBurn_Pas_Sanyin,  [isPascal]).Name := 'ColorBurn_Pas_Sanyin';

  BlendRegistry[@@BlendColorAdd].Add( @BlendColorAdd_Pas,     [isPascal]).Name := 'BlendColorAdd_Pas';
  BlendRegistry[@@BlendColorAdd].Add( @BlendColorAdd_Pas_Sanyin, [isPascal]).Name := 'BlendColorAdd_Pas_Sanyin';
  BlendRegistry[@@BlendColorModulate].Add(@BlendColorModulate_Pas, [isPascal]).Name := 'BlendColorModulate_Pas';
  BlendRegistry[@@BlendColorModulate].Add(@BlendColorModulate_Pas_Sanyin, [isPascal]).Name := 'BlendColorModulate_Pas_Sanyin';
  BlendRegistry[@@BlendRegRGB].Add(   @BlendRegRGB_Pas,       [isPascal]).Name := 'BlendRegRGB_Pas';
  BlendRegistry[@@BlendRegRGB].Add(   @BlendRegRGB_Pas_Sanyin, [isPascal]).Name := 'BlendRegRGB_Pas_Sanyin';
  BlendRegistry[@@BlendMemRGB].Add(   @BlendMemRGB_Pas,       [isPascal]).Name := 'BlendMemRGB_Pas';
  BlendRegistry[@@BlendMemRGB].Add(   @BlendMemRGB_Pas_Sanyin, [isPascal]).Name := 'BlendMemRGB_Pas_Sanyin';
  BlendRegistry[@@BlendLineRGB].Add(  @BlendLineRGB_Pas,      [isPascal]).Name := 'BlendLineRGB_Pas';
  BlendRegistry[@@BlendLineRGB].Add(  @BlendLineRGB_Pas_Sanyin, [isPascal]).Name := 'BlendLineRGB_Pas_Sanyin';

  BlendRegistry[@@LightenReg].Add(    @LightenReg_Pas,        [isPascal]).Name := 'LightenReg_Pas';
  BlendRegistry[@@LightenReg].Add(    @LightenReg_Pas_Sanyin, [isPascal]).Name := 'LightenReg_Pas_Sanyin';
  BlendRegistry[@@ScaleMems].Add(     @ScaleMems_Pas,         [isPascal]).Name := 'ScaleMems_Pas';

  BlendRegistry[@@PremultiplyMem].Add(@PremultiplyMem_Pas,    [isPascal]).Name := 'PremultiplyMem_Pas';
  BlendRegistry[@@UnpremultiplyMem].Add(@UnpremultiplyMem_Pas,[isPascal]).Name := 'UnpremultiplyMem_Pas';
  BlendRegistry[@@PremultiplyLine].Add(@PremultiplyLine_Pas,  [isPascal]).Name := 'PremultiplyLine_Pas';
  BlendRegistry[@@UnpremultiplyLine].Add(@UnpremultiplyLine_Pas,[isPascal]).Name := 'UnpremultiplyLine_Pas';
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

initialization
  BlendColorAdd := BlendColorAdd_Pas; // TODO : Why?
  RegisterBindingFunctions;
finalization
end.
