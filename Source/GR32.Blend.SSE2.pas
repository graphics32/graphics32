unit GR32.Blend.SSE2;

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

// Define GR32_SCALEMEMS_FAST to use the faster, but not very precise version of ScaleMems.
// The fast version uses a "shr 8" as a substitute for "div 255" which is also what
// ColorScale_Pas does.
{$define GR32_SCALEMEMS_FAST}

uses
  GR32;

{$if not defined(PUREPASCAL)}

//------------------------------------------------------------------------------
//
//      SSE SIMD blend implementations
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// Blend
//------------------------------------------------------------------------------
function BlendReg_SSE2(F, B: TColor32): TColor32; {$if defined(TARGET_x86) and defined(FPC)}assembler;{$ifend}
function BlendReg_SSE41(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
procedure BlendMem_SSE2(F: TColor32; var B: TColor32); {$IFDEF FPC} assembler; {$ENDIF}
procedure BlendMem_SSE2_Sanyin(F: TColor32; var B: TColor32); {$IFDEF FPC} assembler; {$ENDIF}
procedure BlendMem_SSE41_Sanyin(F: TColor32; var B: TColor32); {$IFDEF FPC} assembler; {$ENDIF}
procedure BlendMems_SSE2(F: TColor32; B: PColor32; Count: Integer); {$IFDEF FPC} assembler; {$ENDIF}

function BlendRegEx_SSE2(F, B: TColor32; M: Cardinal): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
procedure BlendMemEx_SSE2(F: TColor32; var B:TColor32; M: Cardinal); {$IFDEF FPC} assembler; {$ENDIF} deprecated 'Slower than Pascal version!';
function BlendRegEx_SSE2_Sanyin(F, B: TColor32; M: Cardinal): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
{$if not defined(FPC)}
function BlendRegEx_SSE2_Sanyin_2(F, B: TColor32; M: Cardinal): TColor32;
{$ifend}
procedure BlendMemEx_SSE2_Sanyin(F: TColor32; var B: TColor32; M: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}
{$if not defined(FPC)}
procedure BlendMemEx_SSE2_Sanyin_2(F: TColor32; var B: TColor32; M: Cardinal);
{$ifend}

function BlendRegRGB_SSE2(F, B: TColor32; W: Cardinal): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
procedure BlendMemRGB_SSE2(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}

procedure BlendLine_SSE2(Src, Dst: PColor32; Count: Integer); {$IFDEF FPC} assembler; {$ENDIF}
{$if not defined(FPC)}
procedure BlendLine_SSE41(Src, Dst: PColor32; Count: Integer); {$IFDEF FPC} assembler; {$ENDIF}
procedure BlendLine_SSE41_Sanyin(Src, Dst: PColor32; Count: Integer); {$IFDEF FPC} assembler; {$ENDIF}
procedure BlendLine_SSE2_Sanyin_2(Src, Dst: PColor32; Count: Integer);
procedure BlendLine_SSE41_Sanyin_2(Src, Dst: PColor32; Count: Integer);
{$ifend}
procedure BlendLineEx_SSE2(Src, Dst: PColor32; Count: Integer; M: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}


//------------------------------------------------------------------------------
// Merge
//------------------------------------------------------------------------------
function MergeReg_SSE2(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function MergeReg_SSE41_Table_Sanyin(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function MergeReg_SSE2_Table_Sanyin(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function MergeReg_SSE2_Float_Sanyin(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function MergeReg_SSE41_Float_Sanyin(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function MergeReg_SSE2_Table_Sanyin_5(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function MergeReg_SSE2_Table_Sanyin_6(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function MergeReg_SSE2_Sanyin_6(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}



procedure MergeMem_SSE2_Table_Sanyin(F: TColor32; var B: TColor32);
procedure MergeMem_SSE2_Float_Sanyin(F: TColor32; var B: TColor32);
{$if not defined(FPC)}
function  MergeReg_SSE41(F, B: TColor32): TColor32;
procedure MergeMem_SSE41(F: TColor32; var B: TColor32);
procedure MergeMem_SSE41_Table_Sanyin(F: TColor32; var B: TColor32);
procedure MergeMem_SSE41_Float_Sanyin(F: TColor32; var B: TColor32);
function MergeReg_SSE41_Table_Sanyin_5(F, B: TColor32): TColor32;
function MergeReg_SSE41_Table_Sanyin_6(F, B: TColor32): TColor32;
function MergeReg_SSE41_Sanyin_6(F, B: TColor32): TColor32;
function MergeReg_SSE41_Sanyin_4(F, B: TColor32): TColor32;
function MergeReg_SSE41_Table_Sanyin_4(F, B: TColor32): TColor32;
function MergeReg_SSE2_Sanyin_4(F, B: TColor32): TColor32;
function MergeReg_SSE41_Float_Sanyin_2(F, B: TColor32): TColor32;
function MergeReg_SSE2_Float_Sanyin_2(F, B: TColor32): TColor32;
procedure MergeMem_SSE2_Table_Sanyin_6(F: TColor32; var B: TColor32);
procedure MergeMem_SSE41_Table_Sanyin_6(F: TColor32; var B: TColor32);
procedure MergeMem_SSE2_Sanyin_6(F: TColor32; var B: TColor32);
procedure MergeMem_SSE41_Sanyin_6(F: TColor32; var B: TColor32);
procedure MergeMem_SSE41_Sanyin_4(F: TColor32; var B: TColor32);
procedure MergeMem_SSE2_Sanyin_4(F: TColor32; var B: TColor32);
procedure MergeMem_SSE41_Float_Sanyin_2(F: TColor32; var B: TColor32);
procedure MergeMem_SSE2_Float_Sanyin_2(F: TColor32; var B: TColor32);
function BlendRegEx_SSE41_Sanyin(F, B: TColor32; M: Cardinal): TColor32;
function BlendRegEx_SSE41_Sanyin_2(F, B: TColor32; M: Cardinal): TColor32;
function BlendRegEx_SSE41_Float_Sanyin(F, B: TColor32; M: Cardinal): TColor32;
procedure BlendMemEx_SSE41_Sanyin(F: TColor32; var B: TColor32; M: Cardinal);
procedure BlendMemEx_SSE41_Sanyin_2(F: TColor32; var B: TColor32; M: Cardinal);
procedure BlendMemEx_SSE41_Float_Sanyin(F: TColor32; var B: TColor32; M: Cardinal);
procedure BlendMems_SSE2_Sanyin(F: TColor32; B: PColor32; Count: Integer);
procedure BlendMems_SSE41_Sanyin(F: TColor32; B: PColor32; Count: Integer);
procedure BlendLineEx_SSE2_Sanyin(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineEx_SSE41_Sanyin(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineEx_SSE41_Sanyin_2(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineEx_SSE41_Sanyin_3(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineEx_SSE41_Float_Sanyin(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineEx_SSE2_Sanyin_2(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineEx_SSE2_Sanyin_3(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineEx_SSE2_Sanyin_SkipTransp(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineEx_SSE41_Sanyin_SkipTransp(Src, Dst: PColor32; Count: Integer; M: Cardinal);
function BlendRegRGB_SSE2_Sanyin(F, B: TColor32; W: Cardinal): TColor32;
procedure BlendMemRGB_SSE2_Sanyin(F: TColor32; var B: TColor32; W: Cardinal);
function BlendRegRGB_SSE41_Sanyin(F, B: TColor32; W: Cardinal): TColor32;
procedure BlendMemRGB_SSE41_Sanyin(F: TColor32; var B: TColor32; W: Cardinal);
procedure BlendLineRGB_SSE41(Weights: Pointer; Dst: PColor32; Color: TColor32; Count: Integer);
procedure BlendLineRGB_SSE2(Weights: Pointer; Dst: PColor32; Color: TColor32; Count: Integer);
procedure ScaleMems_SSE2_Sanyin(Dst: PColor32; Count: Integer; Weight: Cardinal);
function ColorModulate_SSE2_Sanyin(C1, C2: TColor32): TColor32;
function ColorExclusion_SSE2_Sanyin(C1, C2: TColor32): TColor32;
function ColorScreen_SSE2_Sanyin(B, S: TColor32): TColor32;
function ColorDiv_SSE2_Sanyin(C1, C2: TColor32): TColor32;
function ColorDodge_SSE2_Sanyin(B, S: TColor32): TColor32;
function ColorBurn_SSE2_Sanyin(B, S: TColor32): TColor32;
function BlendColorAdd_SSE2_Sanyin(C1, C2: TColor32): TColor32;
function BlendColorModulate_SSE2_Sanyin(C1, C2: TColor32): TColor32;
function ColorScale_SSE2_Sanyin(C: TColor32; W: Cardinal): TColor32;
function LightenReg_SSE2_Sanyin(C: TColor32; Amount: Integer): TColor32;

procedure MergeLine_SSE41(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE41_Table_Sanyin(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE2_Table_Sanyin(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE41_Table_Sanyin_2(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE2_Table_Sanyin_2(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE41_Float_Sanyin(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE41_Sanyin_4(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE41_Float_Sanyin_2(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE2_Float_Sanyin_2(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE2_Sanyin_4(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE41_Sanyin_5(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE2_Sanyin_5(Src, Dst: PColor32; Count: Integer);
procedure MergeMems_SSE41_Sanyin_4(F: TColor32; B: PColor32; Count: Integer);
procedure MergeMems_SSE2_Sanyin_4(F: TColor32; B: PColor32; Count: Integer);
procedure MergeMems_SSE41_Float_Sanyin_2(F: TColor32; B: PColor32; Count: Integer);
procedure MergeMems_SSE2_Float_Sanyin_2(F: TColor32; B: PColor32; Count: Integer);
{$ifend}
procedure MergeLine_SSE2_Float_Sanyin(Src, Dst: PColor32; Count: Integer);


//------------------------------------------------------------------------------
// Combine
//------------------------------------------------------------------------------
function CombineReg_SSE2(X, Y: TColor32; W: Cardinal): TColor32; {$IFDEF FPC} assembler; {$ENDIF}

procedure CombineMem_SSE2_Table(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}
procedure CombineMem_SSE2_128(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}
procedure CombineMem_SSE41_8081(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}
procedure CombineMem_SSE41_Kadaif(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}

procedure CombineLine_SSE2(Src, Dst: PColor32; Count: Integer; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}


//------------------------------------------------------------------------------
// Color algebra
//------------------------------------------------------------------------------
function ColorAdd_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function ColorSub_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function ColorModulate_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function ColorMax_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function ColorMin_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function ColorDifference_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function ColorExclusion_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function ColorScale_SSE2(C: TColor32; W: Cardinal): TColor32; {$IFDEF FPC} assembler; {$ENDIF}


//------------------------------------------------------------------------------
// Misc
//------------------------------------------------------------------------------
function LightenReg_SSE2(C: TColor32; Amount: Integer): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
procedure ScaleMems_SSE41(Dst: PColor32; Count: Integer; Weight: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}
procedure FastScaleMems_SSE41(Dst: PColor32; Count: Integer; Weight: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}


//------------------------------------------------------------------------------
// Premultiply/Unpremultiply
//------------------------------------------------------------------------------
procedure PremultiplyMem_SSE41(Pixels: PColor32Entry; Count: Integer);
procedure UnpremultiplyMem_SSE41(Pixels: PColor32Entry; Count: Integer);
procedure PremultiplyLine_SSE41(Src, Dst: PColor32Entry; Count: Integer);
procedure UnpremultiplyLine_SSE41(Src, Dst: PColor32Entry; Count: Integer);
{$if not defined(FPC)}
procedure PremultiplyMem_SSE2_Sanyin(Pixels: PColor32Entry; Count: Integer);
procedure UnpremultiplyMem_SSE2_Sanyin(Pixels: PColor32Entry; Count: Integer);
procedure PremultiplyLine_SSE2_Sanyin(Src, Dst: PColor32Entry; Count: Integer);
procedure UnpremultiplyLine_SSE2_Sanyin(Src, Dst: PColor32Entry; Count: Integer);
{$ifend}


{$ifend}

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

{$if not defined(PUREPASCAL)}

uses
  GR32_Blend,
  GR32_LowLevel,
  GR32_Bindings,
  GR32.Types.SIMD;

//------------------------------------------------------------------------------
//
//      Blend
//
//------------------------------------------------------------------------------
// Blend foreground color (F) with a background color (B), using alpha channel
// value of F.
//
// Result := F.a * (F.argb - B.argb) + B.argb
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// BlendReg
//------------------------------------------------------------------------------
function BlendReg_SSE41(F, B: TColor32): TColor32;
(*
        BlendReg_SSE41_Sanyin_257
        Contributed by: Sanyin

        Errors: 0

        Calculates "x div 255" as:

          x div 255 = ((x + 128) * 257) >> 16
*)
asm
{$if defined(TARGET_x86)}
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
{$elseif defined(TARGET_x64)}
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
{$ifend}

        PMOVZXBW  XMM0, XMM0
        PMOVZXBW  XMM1, XMM1
        PSHUFLW   XMM2, XMM0, $FF
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        OR        EAX, $FF000000
end;

//------------------------------------------------------------------------------

function BlendReg_SSE2(F, B: TColor32): TColor32; {$if defined(TARGET_x86) and defined(FPC)}assembler; nostackframe;{$ifend}
(*
        BlendReg_SSE2_Sanyin_257
        Contributed by: Sanyin

        Errors: 0

        Calculates "x div 255" as:

          x div 255 = ((x + 128) * 257) >> 16
*)
{$if defined(TARGET_x64) and defined(FPC)}begin{$ifend}
asm
{$if defined(TARGET_x64) and not defined(FPC)}
        .SAVENV XMM4
{$ifend}

{$if defined(TARGET_x86)}
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
{$elseif defined(TARGET_x64)}
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
{$ifend}

        PXOR      XMM4, XMM4
        PUNPCKLBW XMM0, XMM4          // Components of F (word)
        PUNPCKLBW XMM1, XMM4          // Components of B (word)
        PSHUFLW   XMM2, XMM0, $FF     // Broadcast Fa into words
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        OR        EAX, $FF000000

{$if defined(TARGET_x64) and defined(FPC)}
end['XMM4'];
{$ifend}
end;



//------------------------------------------------------------------------------
// BlendMem
//------------------------------------------------------------------------------
procedure BlendMem_SSE2(F: TColor32; var B: TColor32); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
  // EAX - Color X
  // [EDX] - Color Y
  // Result := W * (X - Y) + Y, with destination alpha forced to $FF
  // (matching BlendMem_Pas and BlendReg_SSE2).

        TEST      EAX,$FF000000
        JZ        @1
        CMP       EAX,$FF000000
        JNC       @2

        PXOR      XMM3,XMM3
        MOVD      XMM0,EAX
        MOVD      XMM2,[EDX]
        PUNPCKLBW XMM0,XMM3
        MOV       ECX,bias_ptr
        PUNPCKLBW XMM2,XMM3
        MOVQ      XMM1,XMM0
        PSHUFLW   XMM1,XMM1,$FF
        PSUBW     XMM0,XMM2
        PSLLW     XMM2,8
        PMULLW    XMM0,XMM1
        PADDW     XMM2,[ECX]
        PADDW     XMM2,XMM0
        PSRLW     XMM2,8
        PACKUSWB  XMM2,XMM3
        MOVD      EAX,XMM2
        // Force opaque destination alpha; blending the alpha channel above
        // would otherwise compute Fa*Fa + (1-Fa)*Ba and drop $FF to < $FF.
        OR        EAX,$FF000000
        MOV       [EDX],EAX

@1:     RET
@2:     MOV       [EDX], EAX
{$elseif defined(TARGET_x64)}
  // ECX - Color X
  // [RDX] - Color Y
  // Result := W * (X - Y) + Y, with destination alpha forced to $FF
  // (matching BlendMem_Pas and BlendReg_SSE2).

        TEST      ECX,$FF000000
        JZ        @1
        CMP       ECX,$FF000000
        JNC       @2

        PXOR      XMM3,XMM3
        MOVD      XMM0,ECX
        MOVD      XMM2,[RDX]
        PUNPCKLBW XMM0,XMM3
{$IFNDEF FPC}
        MOV       RAX,bias_ptr
{$ELSE}
        MOV       RAX,[RIP+bias_ptr] // XXX : Enabling PIC by relative offsetting for x64
{$ENDIF}
        PUNPCKLBW XMM2,XMM3
        MOVQ      XMM1,XMM0
        PSHUFLW   XMM1,XMM1,$FF
        PSUBW     XMM0,XMM2
        PSLLW     XMM2,8
        PMULLW    XMM0,XMM1
        PADDW     XMM2,[RAX]
        PADDW     XMM2,XMM0
        PSRLW     XMM2,8
        PACKUSWB  XMM2,XMM3
        MOVD      EAX,XMM2
        // Force opaque destination alpha; blending the alpha channel above
        // would otherwise compute Fa*Fa + (1-Fa)*Ba and drop $FF to < $FF.
        OR        EAX,$FF000000
        MOV       [RDX],EAX

@1:     RET
@2:     MOV       [RDX], ECX
{$ifend}
end;

//------------------------------------------------------------------------------
// BlendMem
//------------------------------------------------------------------------------

// Define early exit (slower)
//
{.$DEFINE EARLY_EXIT}

//------------------------------------------------------------------------------
// BlendMem_SSE41_Sanyin
//
// - Rx = Round((Fx * Fa + Bx * (255 - Fa)) / 255), for all 4 channels.
//
// - Calculates x div 255 as ((x + 128) * 257) shr 16, which is exact.
//
// - No early exit for Fa = 0 and Fa = 255 (see EARLY_EXIT).
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
procedure BlendMem_SSE41_Sanyin(F: TColor32; var B: TColor32); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
  // EAX - Color X (F)
  // [EDX] - Color Y (B)
{$IFDEF EARLY_EXIT}
        TEST      EAX, $FF000000
        JZ        @1
        CMP       EAX, $FF000000
        JNC       @2
{$ENDIF}
        MOVD      XMM0, EAX
        MOVD      XMM1, [EDX]
        PMOVZXBW  XMM0, XMM0
        PMOVZXBW  XMM1, XMM1
        PSHUFLW   XMM2, XMM0, $FF
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0
        RET
{$IFDEF EARLY_EXIT}
@1:     RET
@2:     MOV       [EDX], EAX
{$ENDIF}
{$elseif defined(TARGET_x64)}
  // ECX - Color X (F)
  // [EDX] - Color Y (B)
{$IFDEF EARLY_EXIT}
        TEST      ECX, $FF000000
        JZ        @1
        CMP       ECX, $FF000000
        JNC       @2
{$ENDIF}
        MOVD      XMM0, ECX
        MOVD      XMM1, [RDX]
        PMOVZXBW  XMM0, XMM0
        PMOVZXBW  XMM1, XMM1
        PSHUFLW   XMM2, XMM0, $FF
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
        RET
{$IFDEF EARLY_EXIT}
@1:     RET
@2:     MOV       [RDX], ECX
{$ENDIF}
{$ifend}
end;


//------------------------------------------------------------------------------
// BlendMem_SSE2_Sanyin
//
// - SSE2 version of BlendMem_SSE41_Sanyin.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
procedure BlendMem_SSE2_Sanyin(F: TColor32; var B: TColor32); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
{$if defined(TARGET_x64) and defined(FPC)}begin{$ifend}
asm
{$if defined(TARGET_x64) and not defined(FPC)}
        .SAVENV XMM4
{$ifend}
{$if defined(TARGET_x86)}
  // EAX - Color X (F)
  // [EDX] - Color Y (B)
{$IFDEF EARLY_EXIT}
        TEST      EAX, $FF000000
        JZ        @1
        CMP       EAX, $FF000000
        JNC       @2
{$ENDIF}
        MOVD      XMM0, EAX
        MOVD      XMM1, [EDX]
        PXOR      XMM4, XMM4
        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM1, XMM4
        PSHUFLW   XMM2, XMM0, $FF
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0
        RET
{$IFDEF EARLY_EXIT}
@1:     RET
@2:     MOV       [EDX], EAX
{$ENDIF}
{$elseif defined(TARGET_x64)}
  // ECX - Color X (F)
  // [EDX] - Color Y (B)
{$IFDEF EARLY_EXIT}
        TEST      ECX, $FF000000
        JZ        @1
        CMP       ECX, $FF000000
        JNC       @2
{$ENDIF}
        MOVD      XMM0, ECX
        MOVD      XMM1, [RDX]
        PXOR      XMM4, XMM4
        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM1, XMM4
        PSHUFLW   XMM2, XMM0, $FF
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
        RET
{$IFDEF EARLY_EXIT}
@1:     RET
@2:     MOV       [RDX], ECX
{$ENDIF}
{$ifend}
{$if defined(TARGET_x64) and defined(FPC)}end['XMM4'];{$ifend}
end;

//------------------------------------------------------------------------------
// BlendRegEx
//------------------------------------------------------------------------------
// Result := M * F.a * (F.argb - B.argb) + B.argb
//------------------------------------------------------------------------------
function BlendRegEx_SSE2(F, B: TColor32; M: Cardinal): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}

  // EAX <- F
  // EDX <- B
  // ECX <- M
        PUSH      EBX
        MOV       EBX,EAX
        SHR       EBX,24
        INC       ECX             // 255:256 range bias
        IMUL      ECX,EBX
        SHR       ECX,8
        JZ        @1

        PXOR      XMM0,XMM0
        // Force source alpha to $FF so an opaque background stays opaque
        OR        EAX,$FF000000
        MOVD      XMM1,EAX
        SHL       ECX,4
        MOVD      XMM2,EDX
        PUNPCKLBW XMM1,XMM0
        PUNPCKLBW XMM2,XMM0
        ADD       ECX,alpha_ptr
        PSUBW     XMM1,XMM2
        PMULLW    XMM1,[ECX]
        PSLLW     XMM2,8
        MOV       ECX,bias_ptr
        PADDW     XMM2,[ECX]
        PADDW     XMM1,XMM2
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM0
        MOVD      EAX,XMM1

        POP       EBX
        RET

@1:     MOV       EAX,EDX
        POP       EBX

{$elseif defined(TARGET_x64)}

  // ECX <- F
  // EDX <- B
  // R8D <- M

        MOV       EAX,ECX
        SHR       EAX,24
        INC       R8D             // 255:256 range bias
        IMUL      R8D,EAX
        SHR       R8D,8
        JZ        @1

        PXOR      XMM0,XMM0
        // Force source alpha to $FF so an opaque background stays opaque
        OR        ECX,$FF000000
        MOVD      XMM1,ECX
        SHL       R8D,4
        MOVD      XMM2,EDX
        PUNPCKLBW XMM1,XMM0
        PUNPCKLBW XMM2,XMM0
{$IFNDEF FPC}
        ADD       R8,alpha_ptr
{$ELSE}
        ADD       R8,[RIP+alpha_ptr]
{$ENDIF}
        PSUBW     XMM1,XMM2
        PMULLW    XMM1,[R8]
        PSLLW     XMM2,8
{$IFNDEF FPC}
        MOV       R8,bias_ptr
{$ELSE}
        MOV       R8,[RIP+bias_ptr]
{$ENDIF}
        PADDW     XMM2,[R8]
        PADDW     XMM1,XMM2
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM0
        MOVD      EAX,XMM1
        RET

@1:     MOV       EAX,EDX

{$ifend}
end;


//------------------------------------------------------------------------------
// BlendMemEx
// TODO : Slower than Pascal version!
//------------------------------------------------------------------------------
// B.argb := M * F.a * (F.argb - B.argb) + B.argb
//------------------------------------------------------------------------------
procedure BlendMemEx_SSE2(F: TColor32; var B:TColor32; M: Cardinal); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm

{$if defined(TARGET_x86)}
  // EAX <- F
  // [EDX] <- B
  // ECX <- M
  // Result := M * Fa * (Fargb - Bargb) + Bargb
        TEST      EAX,$FF000000
        JZ        @2

        PUSH      EBX
        MOV       EBX,EAX         // EBX  <-  Fa Fr Fg Fb
        SHR       EBX,24          // EBX  <-  00 00 00 Fa
        INC       ECX             // 255:256 range bias
        IMUL      ECX,EBX         // ECX  <-  00 00  W **
        SHR       ECX,8           // ECX  <-  00 00 00  W
        JZ        @1

        PXOR      XMM0,XMM0       // XMM0 <-  00 00 00 00 00 00 00 00
        MOVD      XMM1,EAX        // XMM1 <-  00 00 00 00 Fa Fr Fg Fb
        SHL       ECX,4
        MOVD      XMM2,[EDX]      // XMM2 <-  00 00 00 00 Ba Br Bg Bb
        PUNPCKLBW XMM1,XMM0
        PUNPCKLBW XMM2,XMM0
        ADD       ECX,alpha_ptr
        PSUBW     XMM1,XMM2
        PMULLW    XMM1,[ECX]
        PSLLW     XMM2,8
        MOV       ECX,bias_ptr
        PADDW     XMM2,[ECX]
        PADDW     XMM1,XMM2
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM0
        MOVD      [EDX],XMM1

@1:
        POP       EBX

@2:

{$elseif defined(TARGET_x64)}

  // blend foreground color (F) to a background color (B),
  // using alpha channel value of F
  // RCX <- F
  // [RDX] <- B
  // R8 <- M
  // Result := M * Fa * (Fargb - Bargb) + Bargb

        TEST      ECX,$FF000000
        JZ        @1

        MOV       R9D,ECX
        SHR       R9D,24
        INC       R8D            // 255:256 range bias
        IMUL      R8D,R9D
        SHR       R8D,8
        JZ        @1

        PXOR      XMM0,XMM0
        // Force source alpha to $FF so an opaque background stays opaque
        OR        ECX,$FF000000
        MOVD      XMM1,ECX
        SHL       R8D,4
        MOVD      XMM2,[RDX]
        PUNPCKLBW XMM1,XMM0
        PUNPCKLBW XMM2,XMM0
{$IFNDEF FPC}
        ADD       R8,alpha_ptr
{$ELSE}
        ADD       R8,[RIP+alpha_ptr]
{$ENDIF}
        PSUBW     XMM1,XMM2
        PMULLW    XMM1,[R8]
        PSLLW     XMM2,8
{$IFNDEF FPC}
        MOV       R8,bias_ptr
{$ELSE}
        MOV       R8,[RIP+bias_ptr]
{$ENDIF}
        PADDW     XMM2,[R8]
        PADDW     XMM1,XMM2
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM0
        MOVD      DWORD PTR [RDX],XMM1
@1:

{$ifend}
end;


//------------------------------------------------------------------------------
// BlendRegEx_SSE2_Sanyin
//
// - W  = Round(M * Fa / 255)
//   Rx = Round((Fx * W + Bx * (255 - W)) / 255), for all 4 channels.
//
// - Calculates x div 255 as ((x + 128) * 257) shr 16, which is exact.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
function BlendRegEx_SSE2_Sanyin(F, B: TColor32; M: Cardinal): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // ECX = M
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        MOVD      XMM2, ECX
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa / 255) = ((M * Fa + 128) * 257) shr 16
        PSHUFLW   XMM3, XMM0, $FF  // XMM3 <- [Fa Fa Fa Fa]
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [M M M M]
        PMULLW    XMM2, XMM3
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- [W W W W]

        // Rc = ((Bc * 255 + 128 + (Fc - Bc) * W) * 257) shr 16
        // the final sum can fit in 16 bits
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bc * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1       // XMM0 <- Fc - Bc
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // R8D = M
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        MOVD      XMM2, R8D
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa / 255) = ((M * Fa + 128) * 257) shr 16
        PSHUFLW   XMM3, XMM0, $FF  // XMM3 <- [Fa Fa Fa Fa]
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [M M M M]
        PMULLW    XMM2, XMM3
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- [W W W W]

        // Rc = ((Bc * 255 + 128 + (Fc - Bc) * W) * 257) shr 16
        // the final sum can fit in 16 bits
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bc * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fc - Bc
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
{$ifend}
end;

//------------------------------------------------------------------------------
// BlendRegEx_SSE2_Sanyin_2
//
// - SSE2 version of BlendRegEx_SSE41_Sanyin_2, with the same results.
//
// - PMULHRSW is replaced by PMULHW.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
function BlendRegEx_SSE2_Sanyin_2(F, B: TColor32; M: Cardinal): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // ECX = M
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa * 16384 / 65025) = (M * Fa * 16384 + 32512) div 65025
        SHR       EAX, 24          // EAX <- Fa
        IMUL      EAX, ECX         // EAX <- M * Fa
        SHL       EAX, 14
        ADD       EAX, 32512
        MOV       EDX, $10203041
        MUL       EDX
        SHR       EDX, 12          // EDX <- W (0..16384)
        MOVD      XMM2, EDX
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Rx = Bx + (((Fx - Bx) * 8 * W) shr 16 + 1) sar 1
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM2
        PCMPEQW   XMM3, XMM3       // XMM3 <- -1
        PSUBW     XMM0, XMM3
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // R8D = M
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa * 16384 / 65025) = (M * Fa * 16384 + 32512) div 65025
        SHR       ECX, 24          // ECX <- Fa
        IMUL      ECX, R8D         // ECX <- M * Fa
        SHL       ECX, 14
        ADD       ECX, 32512
        MOV       EAX, $10203041
        IMUL      RAX, RCX
        SHR       RAX, 44          // EAX <- W (0..16384)
        MOVD      XMM2, EAX
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Rx = Bx + (((Fx - Bx) * 8 * W) shr 16 + 1) sar 1
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM2
        PCMPEQW   XMM3, XMM3       // XMM3 <- -1
        PSUBW     XMM0, XMM3
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// BlendMemEx_SSE2_Sanyin
//
// - Same as BlendRegEx_SSE2_Sanyin, but the result is stored in B.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
procedure BlendMemEx_SSE2_Sanyin(F: TColor32; var B: TColor32; M: Cardinal); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B
        // ECX = M
        MOVD      XMM0, EAX
        MOVD      XMM1, [EDX]
        MOVD      XMM2, ECX
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa / 255) = ((M * Fa + 128) * 257) shr 16
        PSHUFLW   XMM3, XMM0, $FF  // XMM3 <- [Fa Fa Fa Fa]
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [M M M M]
        PMULLW    XMM2, XMM3
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- [W W W W]

        // Rc = ((Bc * 255 + 128 + (Fc - Bc) * W) * 257) shr 16
        // the final sum can fit in 16 bits
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bc * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1       // XMM0 <- Fc - Bc
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B
        // R8D = M
        MOVD      XMM0, ECX
        MOVD      XMM1, [RDX]
        MOVD      XMM2, R8D
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa / 255) = ((M * Fa + 128) * 257) shr 16
        PSHUFLW   XMM3, XMM0, $FF  // XMM3 <- [Fa Fa Fa Fa]
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [M M M M]
        PMULLW    XMM2, XMM3
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- [W W W W]

        // Rc = ((Bc * 255 + 128 + (Fc - Bc) * W) * 257) shr 16
        // the final sum can fit in 16 bits
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bc * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fc - Bc
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
{$ifend}
end;

//------------------------------------------------------------------------------
// BlendMemEx_SSE2_Sanyin_2
//
// - Same as BlendRegEx_SSE2_Sanyin_2, but the result is stored in B.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure BlendMemEx_SSE2_Sanyin_2(F: TColor32; var B: TColor32; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B
        // ECX = M
        MOVD      XMM0, EAX
        MOVD      XMM1, [EDX]
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa * 16384 / 65025) = (M * Fa * 16384 + 32512) div 65025
        SHR       EAX, 24          // EAX <- Fa
        IMUL      EAX, ECX         // EAX <- M * Fa
        SHL       EAX, 14
        ADD       EAX, 32512
        MOV       ECX, EDX         // ECX <- @B
        MOV       EDX, $10203041
        MUL       EDX
        SHR       EDX, 12          // EDX <- W (0..16384)
        MOVD      XMM2, EDX
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Rx = Bx + (((Fx - Bx) * 8 * W) shr 16 + 1) sar 1
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM2
        PCMPEQW   XMM3, XMM3       // XMM3 <- -1
        PSUBW     XMM0, XMM3
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      [ECX], XMM0

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B
        // R8D = M
        MOVD      XMM0, ECX
        MOVD      XMM1, [RDX]
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa * 16384 / 65025) = (M * Fa * 16384 + 32512) div 65025
        SHR       ECX, 24          // ECX <- Fa
        IMUL      ECX, R8D         // ECX <- M * Fa
        SHL       ECX, 14
        ADD       ECX, 32512
        MOV       EAX, $10203041
        IMUL      RAX, RCX
        SHR       RAX, 44          // EAX <- W (0..16384)
        MOVD      XMM2, EAX
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Rx = Bx + (((Fx - Bx) * 8 * W) shr 16 + 1) sar 1
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM2
        PCMPEQW   XMM3, XMM3       // XMM3 <- -1
        PSUBW     XMM0, XMM3
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// BlendRegEx_SSE41_Sanyin
//
// - SSE4.1 version of BlendRegEx_SSE2_Sanyin.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
function BlendRegEx_SSE41_Sanyin(F, B: TColor32; M: Cardinal): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // ECX = M
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        MOVD      XMM2, ECX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa / 255) = ((M * Fa + 128) * 257) shr 16
        PSHUFLW   XMM3, XMM0, $FF  // XMM3 <- [Fa Fa Fa Fa]
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [M M M M]
        PMULLW    XMM2, XMM3
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- [W W W W]

        // Rc = ((Bc * 255 + 128 + (Fc - Bc) * W) * 257) shr 16
        // the final sum can fit in 16 bits
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bc * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1       // XMM0 <- Fc - Bc
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // R8D = M
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        MOVD      XMM2, R8D
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa / 255) = ((M * Fa + 128) * 257) shr 16
        PSHUFLW   XMM3, XMM0, $FF  // XMM3 <- [Fa Fa Fa Fa]
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [M M M M]
        PMULLW    XMM2, XMM3
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- [W W W W]

        // Rc = ((Bc * 255 + 128 + (Fc - Bc) * W) * 257) shr 16
        // the final sum can fit in 16 bits
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bc * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fc - Bc
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
{$ifend}
end;

//------------------------------------------------------------------------------
// BlendRegEx_SSE41_Sanyin_2
//
// - Same as BlendRegEx_SSE41_Sanyin, but the weight is not rounded to 0..255.
//   It is calculated as a 0..16384 (Q14) value:
//   W  = Round(M * Fa * 16384 / 65025)
//   Rx = Bx + Round((Fx - Bx) * W / 16384), for all 4 channels.
//
// - Calculates x div 65025 as (x * $10203041) shr 44, which is exact for
//   x < 2^31.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
function BlendRegEx_SSE41_Sanyin_2(F, B: TColor32; M: Cardinal): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // ECX = M
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa * 16384 / 65025) = (M * Fa * 16384 + 32512) div 65025
        SHR       EAX, 24          // EAX <- Fa
        IMUL      EAX, ECX         // EAX <- M * Fa
        SHL       EAX, 14
        ADD       EAX, 32512
        MOV       EDX, $10203041
        MUL       EDX
        SHR       EDX, 12          // EDX <- W (0..16384)
        MOVD      XMM2, EDX
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Rx = Bx + Round((Fx - Bx) * W / 16384)
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // R8D = M
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa * 16384 / 65025) = (M * Fa * 16384 + 32512) div 65025
        SHR       ECX, 24          // ECX <- Fa
        IMUL      ECX, R8D         // ECX <- M * Fa
        SHL       ECX, 14
        ADD       ECX, 32512
        MOV       EAX, $10203041
        IMUL      RAX, RCX
        SHR       RAX, 44          // EAX <- W (0..16384)
        MOVD      XMM2, EAX
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Rx = Bx + Round((Fx - Bx) * W / 16384)
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
{$ifend}
end;

//------------------------------------------------------------------------------
// BlendRegEx_SSE41_Float_Sanyin
//
// - Same as BlendRegEx_SSE41_Sanyin, but the weight M * Fa / 65025 is not
//   rounded, so the result is exact:
//   Rx = Bx + Round((Fx - Bx) * M * Fa / 65025), for all 4 channels.
//
// - (Fx - Bx) * M * Fa fits in 24 bits, so it is exact in single precision.
//   The result of DIVPS is at most 7.63e-6 from the exact quotient, and the
//   exact quotient is at least 7.69e-6 from a .5 fraction, so the rounding
//   is always correct.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
function BlendRegEx_SSE41_Float_Sanyin(F, B: TColor32; M: Cardinal): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // ECX = M
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PMOVZXBD  XMM0, XMM0       // XMM0 <- [Fa Fr Fg Fb]
        PMOVZXBD  XMM1, XMM1       // XMM1 <- [Ba Br Bg Bb]

        // T = M * Fa
        SHR       EAX, 24          // EAX <- Fa
        IMUL      EAX, ECX         // EAX <- T = M * Fa
        MOVD      XMM2, EAX
        PSHUFD    XMM2, XMM2, $00
        CVTDQ2PS  XMM2, XMM2       // XMM2 <- [T T T T]

        // Rx = Bx + Round((Fx - Bx) * T / 65025)
        POR       XMM0, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED] // Source alpha channel = 255
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, XMM2       // (Fx - Bx) * T, exact
        DIVPS     XMM0, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1
        PACKUSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // R8D = M
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PMOVZXBD  XMM0, XMM0       // XMM0 <- [Fa Fr Fg Fb]
        PMOVZXBD  XMM1, XMM1       // XMM1 <- [Ba Br Bg Bb]

        // T = M * Fa
        SHR       ECX, 24          // ECX <- Fa
        IMUL      ECX, R8D         // ECX <- T = M * Fa
        MOVD      XMM2, ECX
        PSHUFD    XMM2, XMM2, $00
        CVTDQ2PS  XMM2, XMM2       // XMM2 <- [T T T T]

        // Rx = Bx + Round((Fx - Bx) * T / 65025)
        POR       XMM0, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED]
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, XMM2       // (Fx - Bx) * T, exact
        DIVPS     XMM0, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1
        PACKUSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
{$ifend}
end;


//------------------------------------------------------------------------------
// BlendMemEx_SSE41_Sanyin
//
// - Same as BlendRegEx_SSE41_Sanyin, but the result is stored in B.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
procedure BlendMemEx_SSE41_Sanyin(F: TColor32; var B: TColor32; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B
        // ECX = M
        MOVD      XMM0, EAX
        MOVD      XMM1, [EDX]
        MOVD      XMM2, ECX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa / 255) = ((M * Fa + 128) * 257) shr 16
        PSHUFLW   XMM3, XMM0, $FF  // XMM3 <- [Fa Fa Fa Fa]
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [M M M M]
        PMULLW    XMM2, XMM3
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- [W W W W]

        // Rc = ((Bc * 255 + 128 + (Fc - Bc) * W) * 257) shr 16
        // the final sum can fit in 16 bits
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bc * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1       // XMM0 <- Fc - Bc
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B
        // R8D = M
        MOVD      XMM0, ECX
        MOVD      XMM1, [RDX]
        MOVD      XMM2, R8D
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa / 255) = ((M * Fa + 128) * 257) shr 16
        PSHUFLW   XMM3, XMM0, $FF  // XMM3 <- [Fa Fa Fa Fa]
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [M M M M]
        PMULLW    XMM2, XMM3
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- [W W W W]

        // Rc = ((Bc * 255 + 128 + (Fc - Bc) * W) * 257) shr 16
        // the final sum can fit in 16 bits
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bc * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fc - Bc
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
{$ifend}
end;

//------------------------------------------------------------------------------
// BlendMemEx_SSE41_Sanyin_2
//
// - Same as BlendRegEx_SSE41_Sanyin_2, but the result is stored in B.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
procedure BlendMemEx_SSE41_Sanyin_2(F: TColor32; var B: TColor32; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B
        // ECX = M
        MOVD      XMM0, EAX
        MOVD      XMM1, [EDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa * 16384 / 65025) = (M * Fa * 16384 + 32512) div 65025
        SHR       EAX, 24          // EAX <- Fa
        IMUL      EAX, ECX         // EAX <- M * Fa
        SHL       EAX, 14
        ADD       EAX, 32512
        MOV       ECX, EDX         // ECX <- @B
        MOV       EDX, $10203041
        MUL       EDX
        SHR       EDX, 12          // EDX <- W (0..16384)
        MOVD      XMM2, EDX
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Rx = Bx + Round((Fx - Bx) * W / 16384)
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      [ECX], XMM0

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B
        // R8D = M
        MOVD      XMM0, ECX
        MOVD      XMM1, [RDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // W = Round(M * Fa * 16384 / 65025) = (M * Fa * 16384 + 32512) div 65025
        SHR       ECX, 24          // ECX <- Fa
        IMUL      ECX, R8D         // ECX <- M * Fa
        SHL       ECX, 14
        ADD       ECX, 32512
        MOV       EAX, $10203041
        IMUL      RAX, RCX
        SHR       RAX, 44          // EAX <- W (0..16384)
        MOVD      XMM2, EAX
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Rx = Bx + Round((Fx - Bx) * W / 16384)
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
{$ifend}
end;

//------------------------------------------------------------------------------
// BlendMemEx_SSE41_Float_Sanyin
//
// - Same as BlendRegEx_SSE41_Float_Sanyin, but the result is stored in B.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
procedure BlendMemEx_SSE41_Float_Sanyin(F: TColor32; var B: TColor32; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B
        // ECX = M
        MOVD      XMM0, EAX
        MOVD      XMM1, [EDX]
        PMOVZXBD  XMM0, XMM0       // XMM0 <- [Fa Fr Fg Fb]
        PMOVZXBD  XMM1, XMM1       // XMM1 <- [Ba Br Bg Bb]

        // T = M * Fa
        SHR       EAX, 24          // EAX <- Fa
        IMUL      EAX, ECX         // EAX <- T = M * Fa
        MOVD      XMM2, EAX
        PSHUFD    XMM2, XMM2, $00
        CVTDQ2PS  XMM2, XMM2       // XMM2 <- [T T T T]

        // Rx = Bx + Round((Fx - Bx) * T / 65025)
        POR       XMM0, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED] // Source alpha channel = 255
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, XMM2       // (Fx - Bx) * T, exact
        DIVPS     XMM0, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1
        PACKUSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B
        // R8D = M
        MOVD      XMM0, ECX
        MOVD      XMM1, [RDX]
        PMOVZXBD  XMM0, XMM0       // XMM0 <- [Fa Fr Fg Fb]
        PMOVZXBD  XMM1, XMM1       // XMM1 <- [Ba Br Bg Bb]

        // T = M * Fa
        SHR       ECX, 24          // ECX <- Fa
        IMUL      ECX, R8D         // ECX <- T = M * Fa
        MOVD      XMM2, ECX
        PSHUFD    XMM2, XMM2, $00
        CVTDQ2PS  XMM2, XMM2       // XMM2 <- [T T T T]

        // Rx = Bx + Round((Fx - Bx) * T / 65025)
        POR       XMM0, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED]
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, XMM2       // (Fx - Bx) * T, exact
        DIVPS     XMM0, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1
        PACKUSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
{$ifend}
end;
{$ifend}

//------------------------------------------------------------------------------
// BlendRegRGB
//------------------------------------------------------------------------------
function BlendRegRGB_SSE2(F, B: TColor32; W: Cardinal): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        // Bytes 0, 1, 2 of W (ECX) are the weights of R, G, B; byte 3 is ignored.
        AND       ECX,$00FFFFFF
        CMP       ECX,$00FFFFFF
        JE        @FullWeight

        PXOR      XMM2,XMM2
        MOVD      XMM0,EAX
        PUNPCKLBW XMM0,XMM2
        MOVD      XMM1,EDX
        PUNPCKLBW XMM1,XMM2
        MOVD      XMM3,ECX
        PUNPCKLBW XMM3,XMM2
        // Reorder (0:Wr, 1:Wg, 2:Wb, 3:0) -> (0:Wb, 1:Wg, 2:Wr, 3:0) to match BGRA
        PSHUFLW   XMM3,XMM3,$C6
        PSUBW     XMM0,XMM1
        PMULLW    XMM0,XMM3
        MOV       EAX,bias_ptr
        PSLLW     XMM1,8
        PADDW     XMM1,[EAX]
        PADDW     XMM1,XMM0
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM2
        MOVD      EAX,XMM1
        RET
@FullWeight:
        // An opaque background stays opaque
        OR        EAX,$FF000000

{$elseif defined(TARGET_x64)}
        // Bytes 0, 1, 2 of W (R8D) are the weights of R, G, B; byte 3 is ignored.
        AND       R8D,$00FFFFFF
        CMP       R8D,$00FFFFFF
        JE        @FullWeight

        PXOR      XMM2,XMM2
        MOVD      XMM0,ECX
        PUNPCKLBW XMM0,XMM2
        MOVD      XMM1,EDX
        PUNPCKLBW XMM1,XMM2
        MOVD      XMM3,R8D
        PUNPCKLBW XMM3,XMM2
        // Reorder (0:Wr, 1:Wg, 2:Wb, 3:0) -> (0:Wb, 1:Wg, 2:Wr, 3:0) to match BGRA
        PSHUFLW   XMM3,XMM3,$C6
        PSUBW     XMM0,XMM1
        PMULLW    XMM0,XMM3
{$IFNDEF FPC}
        MOV       RAX,bias_ptr
{$ELSE}
        MOV       RAX,[RIP+bias_ptr] // XXX : Enabling PIC by relative offsetting for x64
{$ENDIF}
        PSLLW     XMM1,8
        PADDW     XMM1,[RAX]
        PADDW     XMM1,XMM0
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM2
        MOVD      EAX,XMM1
        RET
@FullWeight:
        // An opaque background stays opaque
        MOV       EAX,ECX
        OR        EAX,$FF000000

{$ifend}
end;


//------------------------------------------------------------------------------
// BlendMemRGB
//------------------------------------------------------------------------------
procedure BlendMemRGB_SSE2(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        // Bytes 0, 1, 2 of W (ECX) are the weights of R, G, B; byte 3 is ignored.
        AND       ECX,$00FFFFFF
        CMP       ECX,$00FFFFFF
        JE        @FullWeight

        PXOR      XMM2,XMM2
        MOVD      XMM0,EAX
        PUNPCKLBW XMM0,XMM2
        MOVD      XMM1,[EDX]
        PUNPCKLBW XMM1,XMM2
        MOVD      XMM3,ECX
        PUNPCKLBW XMM3,XMM2
        // Reorder (0:Wr, 1:Wg, 2:Wb, 3:0) -> (0:Wb, 1:Wg, 2:Wr, 3:0) to match BGRA
        PSHUFLW   XMM3,XMM3,$C6
        PSUBW     XMM0,XMM1
        PMULLW    XMM0,XMM3
        MOV       EAX,bias_ptr
        PSLLW     XMM1,8
        PADDW     XMM1,[EAX]
        PADDW     XMM1,XMM0
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM2
        MOVD      [EDX],XMM1
        RET
@FullWeight:
        // An opaque background stays opaque
        OR        EAX,$FF000000
        MOV       [EDX],EAX

{$elseif defined(TARGET_x64)}
        // Bytes 0, 1, 2 of W (R8D) are the weights of R, G, B; byte 3 is ignored.
        AND       R8D,$00FFFFFF
        CMP       R8D,$00FFFFFF
        JE        @FullWeight

        PXOR      XMM2,XMM2
        MOVD      XMM0,ECX
        PUNPCKLBW XMM0,XMM2
        MOVD      XMM1,[RDX]
        PUNPCKLBW XMM1,XMM2
        MOVD      XMM3,R8D
        PUNPCKLBW XMM3,XMM2
        // Reorder (0:Wr, 1:Wg, 2:Wb, 3:0) -> (0:Wb, 1:Wg, 2:Wr, 3:0) to match BGRA
        PSHUFLW   XMM3,XMM3,$C6
        PSUBW     XMM0,XMM1
        PMULLW    XMM0,XMM3
{$IFNDEF FPC}
        MOV       RAX,bias_ptr
{$ELSE}
        MOV       RAX,[RIP+bias_ptr] // XXX : Enabling PIC by relative offsetting for x64
{$ENDIF}
        PSLLW     XMM1,8
        PADDW     XMM1,[RAX]
        PADDW     XMM1,XMM0
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM2
        MOVD      [RDX],XMM1
        RET
@FullWeight:
        // An opaque background stays opaque
        OR        ECX,$FF000000
        MOV       [RDX],ECX

{$ifend}
end;


//------------------------------------------------------------------------------
// BlendRegRGB_SSE2_Sanyin
//
// - Per channel weights for LCD (subpixel) rendering. Bytes 0, 1 and 2 of W
//   are the weights of R, G and B; byte 3 is ignored:
//   Rx = Round((Fx * Wx + Bx * (255 - Wx)) / 255), x = r, g, b
//   Ra = Ba
//
// - W = $FFFFFF returns F with alpha 255, so an opaque background stays opaque.
//
// - Unlike BlendRegRGB_SSE2, uses the same channel order as the Pascal
//   version, divides by 255 and does not change the alpha channel.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
function BlendRegRGB_SSE2_Sanyin(F, B: TColor32; W: Cardinal): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // ECX = W (byte 0 = R, byte 1 = G, byte 2 = B weight; byte 3 ignored)

        OR        EAX, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        AND       ECX, $00FFFFFF  // Ignore byte 3 (it belongs to the next pixel)
        MOVD      XMM2, ECX
        CMP       ECX, $00FFFFFF  // ZF <- W = $FFFFFF (SSE instructions keep the flags)
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]
        PUNPCKLBW XMM2, XMM3       // XMM2 <- [0 W2 W1 W0]
        PSHUFLW   XMM2, XMM2, $C6  // XMM2 <- [0 W0 W1 W2] = weights for [A R G B]

        // Rx = ((Bx * 255 + 128 + (Fx - Bx) * Wx) * 257) shr 16
        //    = Round((Fx * Wx + Bx * (255 - Wx)) / 255)   (alpha: Wa = 0 -> Ba)
        // W = 0 gives exactly B, no special case needed.
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bx * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fx - Bx
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EDX, XMM0
        CMOVE     EDX, EAX         // W = $FFFFFF: result = F with alpha 255
        MOV       EAX, EDX

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // R8D = W (byte 0 = R, byte 1 = G, byte 2 = B weight; byte 3 ignored)

        OR        ECX, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        AND       R8D, $00FFFFFF  // Ignore byte 3 (it belongs to the next pixel)
        MOVD      XMM2, R8D
        CMP       R8D, $00FFFFFF  // ZF <- W = $FFFFFF (SSE instructions keep the flags)
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]
        PUNPCKLBW XMM2, XMM3       // XMM2 <- [0 W2 W1 W0]
        PSHUFLW   XMM2, XMM2, $C6  // XMM2 <- [0 W0 W1 W2] = weights for [A R G B]

        // Rx = ((Bx * 255 + 128 + (Fx - Bx) * Wx) * 257) shr 16
        //    = Round((Fx * Wx + Bx * (255 - Wx)) / 255)   (alpha: Wa = 0 -> Ba)
        // W = 0 gives exactly B, no special case needed.
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bx * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fx - Bx
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      R9D, XMM0
        CMOVE     R9D, ECX         // W = $FFFFFF: result = F with alpha 255
        MOV       EAX, R9D
{$ifend}
end;


//------------------------------------------------------------------------------
// BlendMemRGB_SSE2_Sanyin
//
// - Same as BlendRegRGB_SSE2_Sanyin, but the result is stored in B.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure BlendMemRGB_SSE2_Sanyin(F: TColor32; var B: TColor32; W: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B
        // ECX = W (byte 0 = R, byte 1 = G, byte 2 = B weight; byte 3 ignored)

        OR        EAX, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM0, EAX
        MOVD      XMM1, [EDX]
        AND       ECX, $00FFFFFF  // Ignore byte 3 (it belongs to the next pixel)
        MOVD      XMM2, ECX
        CMP       ECX, $00FFFFFF  // ZF <- W = $FFFFFF (SSE instructions keep the flags)
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]
        PUNPCKLBW XMM2, XMM3       // XMM2 <- [0 W2 W1 W0]
        PSHUFLW   XMM2, XMM2, $C6  // XMM2 <- [0 W0 W1 W2] = weights for [A R G B]

        // Rx = ((Bx * 255 + 128 + (Fx - Bx) * Wx) * 257) shr 16
        //    = Round((Fx * Wx + Bx * (255 - Wx)) / 255)   (alpha: Wa = 0 -> Ba)
        // W = 0 gives exactly B, no special case needed.
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bx * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fx - Bx
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      ECX, XMM0
        CMOVE     ECX, EAX         // W = $FFFFFF: result = F with alpha 255
        MOV       [EDX], ECX

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B
        // R8D = W (byte 0 = R, byte 1 = G, byte 2 = B weight; byte 3 ignored)

        OR        ECX, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM0, ECX
        MOVD      XMM1, [RDX]
        AND       R8D, $00FFFFFF  // Ignore byte 3 (it belongs to the next pixel)
        MOVD      XMM2, R8D
        CMP       R8D, $00FFFFFF  // ZF <- W = $FFFFFF (SSE instructions keep the flags)
        PXOR      XMM3, XMM3
        PUNPCKLBW XMM0, XMM3       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM3       // XMM1 <- [00Ba 00Br 00Bg 00Bb]
        PUNPCKLBW XMM2, XMM3       // XMM2 <- [0 W2 W1 W0]
        PSHUFLW   XMM2, XMM2, $C6  // XMM2 <- [0 W0 W1 W2] = weights for [A R G B]

        // Rx = ((Bx * 255 + 128 + (Fx - Bx) * Wx) * 257) shr 16
        //    = Round((Fx * Wx + Bx * (255 - Wx)) / 255)   (alpha: Wa = 0 -> Ba)
        // W = 0 gives exactly B, no special case needed.
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bx * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fx - Bx
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      R9D, XMM0
        CMOVE     R9D, ECX         // W = $FFFFFF: result = F with alpha 255
        MOV       [RDX], R9D
{$ifend}
end;


//------------------------------------------------------------------------------
// BlendRegRGB_SSE41_Sanyin
//
// - SSE4.1 version of BlendRegRGB_SSE2_Sanyin.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
function BlendRegRGB_SSE41_Sanyin(F, B: TColor32; W: Cardinal): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // ECX = W (byte 0 = R, byte 1 = G, byte 2 = B weight; byte 3 ignored)

        OR        EAX, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        AND       ECX, $00FFFFFF  // Ignore byte 3 (it belongs to the next pixel)
        MOVD      XMM2, ECX
        CMP       ECX, $00FFFFFF  // ZF <- W = $FFFFFF (SSE instructions keep the flags)
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]
        PMOVZXBW  XMM2, XMM2       // XMM2 <- [0 W2 W1 W0]
        PSHUFLW   XMM2, XMM2, $C6  // XMM2 <- [0 W0 W1 W2] = weights for [A R G B]

        // Rx = ((Bx * 255 + 128 + (Fx - Bx) * Wx) * 257) shr 16
        //    = Round((Fx * Wx + Bx * (255 - Wx)) / 255)   (alpha: Wa = 0 -> Ba)
        // W = 0 gives exactly B, no special case needed.
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bx * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fx - Bx
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EDX, XMM0
        CMOVE     EDX, EAX         // W = $FFFFFF: result = F with alpha 255
        MOV       EAX, EDX

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // R8D = W (byte 0 = R, byte 1 = G, byte 2 = B weight; byte 3 ignored)

        OR        ECX, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        AND       R8D, $00FFFFFF  // Ignore byte 3 (it belongs to the next pixel)
        MOVD      XMM2, R8D
        CMP       R8D, $00FFFFFF  // ZF <- W = $FFFFFF (SSE instructions keep the flags)
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]
        PMOVZXBW  XMM2, XMM2       // XMM2 <- [0 W2 W1 W0]
        PSHUFLW   XMM2, XMM2, $C6  // XMM2 <- [0 W0 W1 W2] = weights for [A R G B]

        // Rx = ((Bx * 255 + 128 + (Fx - Bx) * Wx) * 257) shr 16
        //    = Round((Fx * Wx + Bx * (255 - Wx)) / 255)   (alpha: Wa = 0 -> Ba)
        // W = 0 gives exactly B, no special case needed.
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bx * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fx - Bx
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      R9D, XMM0
        CMOVE     R9D, ECX         // W = $FFFFFF: result = F with alpha 255
        MOV       EAX, R9D
{$ifend}
end;


//------------------------------------------------------------------------------
// BlendMemRGB_SSE41_Sanyin
//
// - Same as BlendRegRGB_SSE41_Sanyin, but the result is stored in B.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure BlendMemRGB_SSE41_Sanyin(F: TColor32; var B: TColor32; W: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B
        // ECX = W (byte 0 = R, byte 1 = G, byte 2 = B weight; byte 3 ignored)

        OR        EAX, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM0, EAX
        MOVD      XMM1, [EDX]
        AND       ECX, $00FFFFFF  // Ignore byte 3 (it belongs to the next pixel)
        MOVD      XMM2, ECX
        CMP       ECX, $00FFFFFF  // ZF <- W = $FFFFFF (SSE instructions keep the flags)
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]
        PMOVZXBW  XMM2, XMM2       // XMM2 <- [0 W2 W1 W0]
        PSHUFLW   XMM2, XMM2, $C6  // XMM2 <- [0 W0 W1 W2] = weights for [A R G B]

        // Rx = ((Bx * 255 + 128 + (Fx - Bx) * Wx) * 257) shr 16
        //    = Round((Fx * Wx + Bx * (255 - Wx)) / 255)   (alpha: Wa = 0 -> Ba)
        // W = 0 gives exactly B, no special case needed.
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bx * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fx - Bx
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      ECX, XMM0
        CMOVE     ECX, EAX         // W = $FFFFFF: result = F with alpha 255
        MOV       [EDX], ECX

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B
        // R8D = W (byte 0 = R, byte 1 = G, byte 2 = B weight; byte 3 ignored)

        OR        ECX, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM0, ECX
        MOVD      XMM1, [RDX]
        AND       R8D, $00FFFFFF  // Ignore byte 3 (it belongs to the next pixel)
        MOVD      XMM2, R8D
        CMP       R8D, $00FFFFFF  // ZF <- W = $FFFFFF (SSE instructions keep the flags)
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]
        PMOVZXBW  XMM2, XMM2       // XMM2 <- [0 W2 W1 W0]
        PSHUFLW   XMM2, XMM2, $C6  // XMM2 <- [0 W0 W1 W2] = weights for [A R G B]

        // Rx = ((Bx * 255 + 128 + (Fx - Bx) * Wx) * 257) shr 16
        //    = Round((Fx * Wx + Bx * (255 - Wx)) / 255)   (alpha: Wa = 0 -> Ba)
        // W = 0 gives exactly B, no special case needed.
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1       // XMM3 <- Bx * 255
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM0, XMM1       // XMM0 <- Fx - Bx
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      R9D, XMM0
        CMOVE     R9D, ECX         // W = $FFFFFF: result = F with alpha 255
        MOV       [RDX], R9D
{$ifend}
end;
{$ifend}

{$if not defined(FPC)}
//------------------------------------------------------------------------------
// BlendLineRGB_SSE41
//
// - Blends Color into Count pixels of Dst with the per channel weights of
//   BlendRegRGB_SSE2_Sanyin. Weights holds 3 bytes (R, G, B) per pixel.
//
// - Uses PTEST for 4-pixel early exit (skipping blocks with all weights = 0 or
//   filling blocks with all weights $FF with Color, alpha = 255).
//
// - Processes 4 pixels per iteration.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure BlendLineRGB_SSE41(Weights: Pointer; Dst: PColor32; Color: TColor32; Count: Integer);
asm
{$if defined(TARGET_X64)}
        .SAVENV   XMM6
        // RCX = Weights, RDX = Dst, R8D = Color, R9D = Count

        TEST      R9D, R9D
        JLE       @Exit

        OR        R8D, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM4, R8D
        PMOVZXBW  XMM4, XMM4
        PUNPCKLQDQ XMM4, XMM4                  // XMM4 <- F words, 2 pixels
        MOVD      XMM6, R8D
        PSHUFD    XMM6, XMM6, 0                // XMM6 <- Color x 4

        SUB       R9D, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4:
        MOVQ      XMM2, QWORD PTR [RCX]
        MOVQ      XMM0, QWORD PTR [RCX + 4]
        PUNPCKLQDQ XMM2, XMM0                  // XMM2 <- W0..W7, W4..W11
        PCMPEQD   XMM3, XMM3                   // XMM3 <- all ones
        PTEST     XMM2, XMM3
        JZ        @Next4                        // all weights 0: nothing to do
        JC        @Opaque4                        // all weights $FF: fill with Color

        MOVDQA    XMM0, XMM2
        PSHUFB    XMM0, DQWORD PTR [LCD_RGB_FULL_MASK_ALIGNED]
        PCMPEQD   XMM0, XMM3                   // XMM0 <- mask of fully covered pixels
        MOVDQA    XMM3, XMM2
        PSHUFB    XMM2, DQWORD PTR [LCD_RGB_WEIGHTS_01_ALIGNED] // XMM2 <- weights pixels 0, 1
        PSHUFB    XMM3, DQWORD PTR [LCD_RGB_WEIGHTS_23_ALIGNED] // XMM3 <- weights pixels 2, 3

        // R = ((B * 255 + 128) - (B - F) * W) * 257 shr 16
        PMOVZXBW  XMM1, QWORD PTR [RDX]
        MOVDQA    XMM5, XMM1
        PSLLW     XMM5, 8
        PSUBW     XMM5, XMM1
        PADDW     XMM5, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM2
        PSUBW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]

        PMOVZXBW  XMM1, QWORD PTR [RDX + 8]
        MOVDQA    XMM2, XMM1
        PSLLW     XMM2, 8
        PSUBW     XMM2, XMM1
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM3
        PSUBW     XMM2, XMM1
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]

        PACKUSWB  XMM5, XMM2
        // Fully covered pixels: Color with alpha 255
        MOVDQA    XMM1, XMM5
        PXOR      XMM1, XMM6
        PAND      XMM1, XMM0
        PXOR      XMM5, XMM1
        MOVDQU    [RDX], XMM5
        JMP       @Next4

@Opaque4:
        MOVDQU    [RDX], XMM6

@Next4:
        ADD       RCX, 12
        ADD       RDX, 16
        SUB       R9D, 4
        JGE       @Loop4

@Tail:
        ADD       R9D, 4
        JZ        @Exit

@TailLoop:
        MOVD      XMM2, [RCX]
        PSHUFB    XMM2, DQWORD PTR [LCD_RGB_WEIGHTS_01_ALIGNED]
        MOVD      XMM1, [RDX]
        PMOVZXBW  XMM1, XMM1
        MOVDQA    XMM5, XMM1
        PSLLW     XMM5, 8
        PSUBW     XMM5, XMM1
        PADDW     XMM5, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM2
        PSUBW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM5, XMM5
        MOV       R11D, [RCX]
        AND       R11D, $00FFFFFF
        CMP       R11D, $00FFFFFF
        MOVD      R10D, XMM5
        CMOVE     R10D, R8D
        MOV       [RDX], R10D
        ADD       RCX, 3
        ADD       RDX, 4
        SUB       R9D, 1
        JNZ       @TailLoop
@Exit:
{$else}
        // EAX = Weights, EDX = Dst, ECX = Color, [Count]
        PUSH      EBX
        PUSH      ESI
        MOV       EBX, Count
        TEST      EBX, EBX
        JLE       @Done

        OR        ECX, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM4, ECX
        PMOVZXBW  XMM4, XMM4
        PUNPCKLQDQ XMM4, XMM4
        MOVD      XMM6, ECX
        PSHUFD    XMM6, XMM6, 0

        SUB       EBX, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4:
        MOVQ      XMM2, QWORD PTR [EAX]
        MOVQ      XMM0, QWORD PTR [EAX + 4]
        PUNPCKLQDQ XMM2, XMM0
        PCMPEQD   XMM3, XMM3
        PTEST     XMM2, XMM3
        JZ        @Next4
        JC        @Opaque4

        MOVDQA    XMM0, XMM2
        PSHUFB    XMM0, DQWORD PTR [LCD_RGB_FULL_MASK_ALIGNED]
        PCMPEQD   XMM0, XMM3
        MOVDQA    XMM3, XMM2
        PSHUFB    XMM2, DQWORD PTR [LCD_RGB_WEIGHTS_01_ALIGNED]
        PSHUFB    XMM3, DQWORD PTR [LCD_RGB_WEIGHTS_23_ALIGNED]

        PMOVZXBW  XMM1, QWORD PTR [EDX]
        MOVDQA    XMM5, XMM1
        PSLLW     XMM5, 8
        PSUBW     XMM5, XMM1
        PADDW     XMM5, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM2
        PSUBW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]

        PMOVZXBW  XMM1, QWORD PTR [EDX + 8]
        MOVDQA    XMM2, XMM1
        PSLLW     XMM2, 8
        PSUBW     XMM2, XMM1
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM3
        PSUBW     XMM2, XMM1
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]

        PACKUSWB  XMM5, XMM2
        MOVDQA    XMM1, XMM5
        PXOR      XMM1, XMM6
        PAND      XMM1, XMM0
        PXOR      XMM5, XMM1
        MOVDQU    [EDX], XMM5
        JMP       @Next4

@Opaque4:
        MOVDQU    [EDX], XMM6

@Next4:
        ADD       EAX, 12
        ADD       EDX, 16
        SUB       EBX, 4
        JGE       @Loop4

@Tail:
        ADD       EBX, 4
        JZ        @Done

@TailLoop:
        MOVD      XMM2, [EAX]
        PSHUFB    XMM2, DQWORD PTR [LCD_RGB_WEIGHTS_01_ALIGNED]
        MOVD      XMM1, [EDX]
        PMOVZXBW  XMM1, XMM1
        MOVDQA    XMM5, XMM1
        PSLLW     XMM5, 8
        PSUBW     XMM5, XMM1
        PADDW     XMM5, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM2
        PSUBW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM5, XMM5
        MOV       ESI, [EAX]
        AND       ESI, $00FFFFFF
        CMP       ESI, $00FFFFFF
        MOVD      ESI, XMM5
        CMOVE     ESI, ECX
        MOV       [EDX], ESI
        ADD       EAX, 3
        ADD       EDX, 4
        SUB       EBX, 1
        JNZ       @TailLoop
@Done:
        POP       ESI
        POP       EBX
{$ifend}
end;

//------------------------------------------------------------------------------
// BlendLineRGB_SSE2
//
// - SSE2 version of BlendLineRGB_SSE41 with the same results.
//
// - The weights are loaded per pixel and reordered with PSHUFLW/PSHUFHW
//   (no PSHUFB); the 4-pixel early exit uses PCMPEQD/PMOVMSKB (no PTEST).
//
// - Processes 4 pixels per iteration.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure BlendLineRGB_SSE2(Weights: Pointer; Dst: PColor32; Color: TColor32; Count: Integer);
asm
{$if defined(TARGET_X64)}
        .SAVENV   XMM6
        .SAVENV   XMM7
        // RCX = Weights, RDX = Dst, R8D = Color, R9D = Count

        TEST      R9D, R9D
        JLE       @Exit

        PXOR      XMM7, XMM7                   // XMM7 <- 0
        OR        R8D, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM4, R8D
        PUNPCKLBW XMM4, XMM7
        PUNPCKLQDQ XMM4, XMM4                  // XMM4 <- F words, 2 pixels
        MOVD      XMM6, R8D
        PSHUFD    XMM6, XMM6, 0                // XMM6 <- Color x 4

        SUB       R9D, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4:
        MOVD      XMM2, [RCX]
        MOVD      XMM0, [RCX + 3]
        PUNPCKLDQ XMM2, XMM0
        MOVD      XMM3, [RCX + 6]
        MOVD      XMM0, [RCX + 8]
        PSRLD     XMM0, 8
        PUNPCKLDQ XMM3, XMM0
        PUNPCKLQDQ XMM2, XMM3
        PAND      XMM2, DQWORD PTR [SSE_AlphaClearMask_ALIGNED] // XMM2 <- dwords [0 B G R] of 4 pixels

        MOVDQA    XMM0, XMM2
        PCMPEQD   XMM0, XMM7
        PMOVMSKB  R10D, XMM0
        CMP       R10D, $FFFF
        JE        @Next4                        // all weights 0: nothing to do
        MOVDQA    XMM0, XMM2
        PCMPEQD   XMM0, DQWORD PTR [SSE_AlphaClearMask_ALIGNED] // XMM0 <- mask of fully covered pixels
        PMOVMSKB  R10D, XMM0
        CMP       R10D, $FFFF
        JE        @Opaque4                        // all weights $FF: fill with Color

        MOVDQA    XMM3, XMM2
        PUNPCKLBW XMM2, XMM7
        PUNPCKHBW XMM3, XMM7
        PSHUFLW   XMM2, XMM2, $C6
        PSHUFHW   XMM2, XMM2, $C6              // XMM2 <- weights pixels 0, 1
        PSHUFLW   XMM3, XMM3, $C6
        PSHUFHW   XMM3, XMM3, $C6              // XMM3 <- weights pixels 2, 3

        // R = ((B * 255 + 128) - (B - F) * W) * 257 shr 16
        MOVQ      XMM1, QWORD PTR [RDX]
        PUNPCKLBW XMM1, XMM7
        MOVDQA    XMM5, XMM1
        PSLLW     XMM5, 8
        PSUBW     XMM5, XMM1
        PADDW     XMM5, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM2
        PSUBW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]

        MOVQ      XMM1, QWORD PTR [RDX + 8]
        PUNPCKLBW XMM1, XMM7
        MOVDQA    XMM2, XMM1
        PSLLW     XMM2, 8
        PSUBW     XMM2, XMM1
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM3
        PSUBW     XMM2, XMM1
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]

        PACKUSWB  XMM5, XMM2
        // Fully covered pixels: Color with alpha 255
        MOVDQA    XMM1, XMM5
        PXOR      XMM1, XMM6
        PAND      XMM1, XMM0
        PXOR      XMM5, XMM1
        MOVDQU    [RDX], XMM5
        JMP       @Next4

@Opaque4:
        MOVDQU    [RDX], XMM6

@Next4:
        ADD       RCX, 12
        ADD       RDX, 16
        SUB       R9D, 4
        JGE       @Loop4

@Tail:
        ADD       R9D, 4
        JZ        @Exit

@TailLoop:
        MOVD      XMM2, [RCX]
        PAND      XMM2, DQWORD PTR [SSE_AlphaClearMask_ALIGNED]
        PUNPCKLBW XMM2, XMM7
        PSHUFLW   XMM2, XMM2, $C6
        MOVD      XMM1, [RDX]
        PUNPCKLBW XMM1, XMM7
        MOVDQA    XMM5, XMM1
        PSLLW     XMM5, 8
        PSUBW     XMM5, XMM1
        PADDW     XMM5, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM2
        PSUBW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM5, XMM5
        MOV       R11D, [RCX]
        AND       R11D, $00FFFFFF
        CMP       R11D, $00FFFFFF
        MOVD      R10D, XMM5
        CMOVE     R10D, R8D
        MOV       [RDX], R10D
        ADD       RCX, 3
        ADD       RDX, 4
        SUB       R9D, 1
        JNZ       @TailLoop
@Exit:
{$else}
        // EAX = Weights, EDX = Dst, ECX = Color, [Count]
        PUSH      EBX
        PUSH      ESI
        MOV       EBX, Count
        TEST      EBX, EBX
        JLE       @Done

        PXOR      XMM7, XMM7
        OR        ECX, $FF000000  // Full weight: the result alpha is 255
        MOVD      XMM4, ECX
        PUNPCKLBW XMM4, XMM7
        PUNPCKLQDQ XMM4, XMM4
        MOVD      XMM6, ECX
        PSHUFD    XMM6, XMM6, 0

        SUB       EBX, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4:
        MOVD      XMM2, [EAX]
        MOVD      XMM0, [EAX + 3]
        PUNPCKLDQ XMM2, XMM0
        MOVD      XMM3, [EAX + 6]
        MOVD      XMM0, [EAX + 8]
        PSRLD     XMM0, 8
        PUNPCKLDQ XMM3, XMM0
        PUNPCKLQDQ XMM2, XMM3
        PAND      XMM2, DQWORD PTR [SSE_AlphaClearMask_ALIGNED]

        MOVDQA    XMM0, XMM2
        PCMPEQD   XMM0, XMM7
        PMOVMSKB  ESI, XMM0
        CMP       ESI, $FFFF
        JE        @Next4
        MOVDQA    XMM0, XMM2
        PCMPEQD   XMM0, DQWORD PTR [SSE_AlphaClearMask_ALIGNED]
        PMOVMSKB  ESI, XMM0
        CMP       ESI, $FFFF
        JE        @Opaque4

        MOVDQA    XMM3, XMM2
        PUNPCKLBW XMM2, XMM7
        PUNPCKHBW XMM3, XMM7
        PSHUFLW   XMM2, XMM2, $C6
        PSHUFHW   XMM2, XMM2, $C6
        PSHUFLW   XMM3, XMM3, $C6
        PSHUFHW   XMM3, XMM3, $C6

        MOVQ      XMM1, QWORD PTR [EDX]
        PUNPCKLBW XMM1, XMM7
        MOVDQA    XMM5, XMM1
        PSLLW     XMM5, 8
        PSUBW     XMM5, XMM1
        PADDW     XMM5, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM2
        PSUBW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]

        MOVQ      XMM1, QWORD PTR [EDX + 8]
        PUNPCKLBW XMM1, XMM7
        MOVDQA    XMM2, XMM1
        PSLLW     XMM2, 8
        PSUBW     XMM2, XMM1
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM3
        PSUBW     XMM2, XMM1
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]

        PACKUSWB  XMM5, XMM2
        MOVDQA    XMM1, XMM5
        PXOR      XMM1, XMM6
        PAND      XMM1, XMM0
        PXOR      XMM5, XMM1
        MOVDQU    [EDX], XMM5
        JMP       @Next4

@Opaque4:
        MOVDQU    [EDX], XMM6

@Next4:
        ADD       EAX, 12
        ADD       EDX, 16
        SUB       EBX, 4
        JGE       @Loop4

@Tail:
        ADD       EBX, 4
        JZ        @Done

@TailLoop:
        MOVD      XMM2, [EAX]
        PAND      XMM2, DQWORD PTR [SSE_AlphaClearMask_ALIGNED]
        PUNPCKLBW XMM2, XMM7
        PSHUFLW   XMM2, XMM2, $C6
        MOVD      XMM1, [EDX]
        PUNPCKLBW XMM1, XMM7
        MOVDQA    XMM5, XMM1
        PSLLW     XMM5, 8
        PSUBW     XMM5, XMM1
        PADDW     XMM5, DQWORD PTR [SSE_00800080_ALIGNED]
        PSUBW     XMM1, XMM4
        PMULLW    XMM1, XMM2
        PSUBW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM5, XMM5
        MOV       ESI, [EAX]
        AND       ESI, $00FFFFFF
        CMP       ESI, $00FFFFFF
        MOVD      ESI, XMM5
        CMOVE     ESI, ECX
        MOV       [EDX], ESI
        ADD       EAX, 3
        ADD       EDX, 4
        SUB       EBX, 1
        JNZ       @TailLoop
@Done:
        POP       ESI
        POP       EBX
{$ifend}
end;

{$ifend}

//------------------------------------------------------------------------------
// BlendMemRGB128
//------------------------------------------------------------------------------
{$IFDEF TEST_BLENDMEMRGB128SSE4}
procedure BlendMemRGB128_SSE4(F: TColor32; var B: TColor32; W: UInt64); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}

        MOVQ      XMM1,W

        PXOR      XMM4,XMM4
        MOV       ECX,[bias_ptr]
        MOVDQA    XMM5,[ECX]

        MOVD      XMM0,EAX
        PINSRD    XMM0,EAX,1
        MOVQ      XMM2,[EDX].QWORD

        PUNPCKLBW XMM0,XMM4
        PUNPCKLBW XMM1,XMM4
        PUNPCKLBW XMM2,XMM4

        PSHUFLW   XMM1,XMM1,$1B
        PSHUFHW   XMM1,XMM1,$1B

  // C = wA  B - wB
        PMULLW    XMM0,XMM1
        PADDW     XMM0,XMM5
        PSRLW     XMM0,8

        PADDW     XMM0,XMM2

        PMULLW    XMM2,XMM1
        PADDW     XMM2,XMM5
        PSRLW     XMM2,8

        PSUBW     XMM0,XMM2

        PACKUSWB  XMM0,XMM4

        MOVQ      [EDX].QWORD,XMM0

{$elseif defined(TARGET_x64)}

        MOVQ      XMM1,R8

        PXOR      XMM4,XMM4
        MOV       RAX,[RIP+bias_ptr]
        MOVDQA    XMM5,[RAX]

        MOVD      XMM0,ECX
        PINSRD    XMM0,ECX,1
        MOVQ      XMM2,[RDX].QWORD

        PUNPCKLBW XMM0,XMM4
        PUNPCKLBW XMM1,XMM4
        PUNPCKLBW XMM2,XMM4

        PSHUFLW   XMM1,XMM1,$1B
        PSHUFHW   XMM1,XMM1,$1B

  // C = wA  B - wB
        PMULLW    XMM0,XMM1
        PADDW     XMM0,XMM5
        PSRLW     XMM0,8

        PADDW     XMM0,XMM2

        PMULLW    XMM2,XMM1
        PADDW     XMM2,XMM5
        PSRLW     XMM2,8

        PSUBW     XMM0,XMM2

        PACKUSWB  XMM0,XMM4

        MOVQ      [RDX].QWORD,XMM0

{$ifend}
end;
{$ENDIF}


//------------------------------------------------------------------------------
// BlendLine
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// BlendLine_SSE41
//
// - Estimates x * alpha / 255 as ((x * alpha * 0x8081) + bias) >> 23.
//
// - Uses PTEST for 4-pixel early exit (skipping entirely transparent blocks or
//   copying entirely opaque blocks).
//
// - Uses PMOVZXBW for efficient unpacking of byte components to words.
//
// - Unrolls the main loop to process 4 pixels per iteration.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure BlendLine_SSE41(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- Src
  //   EDX <- Dst
  //   ECX <- Count
  //
  // SSE register usage:
  //   XMM0: 4 pixels
  //   XMM1: Misc.
  //   XMM2: Misc.
  //   XMM3: Misc.
  //   XMM4: Zero
  //   XMM5: Bias
  //   XMM6: Alpha Mask
  //   XMM7: Misc.
  //

        TEST      ECX,ECX
        JLE       @Done

        PUSH      EBX
        PUSH      ESI

        MOV       ESI, [bias_ptr]
        MOVDQA    XMM5, [ESI]      // XMM5 = Bias constant ($0080 per word) for (x + 128) div 256

        PXOR      XMM4, XMM4       // XMM4 = Zero
        PCMPEQD   XMM6, XMM6
        PSLLD     XMM6, 24         // XMM6 = Alpha Mask ($FF000000 per dword)

        SUB       ECX, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [EAX]      // Load 4 source pixels: [s4 s3 s2 s1]
        // Early exit: If all pixels in the block are fully transparent (Alpha=0), skip them.
        PTEST     XMM0, XMM6
        JZ        @Next4           // ZF=1: All alphas are 0

        MOVDQU    XMM1, [EDX]      // Load 4 destination pixels: [d4 d3 d2 d1]
        // Early exit: If all pixels in the block are fully opaque (Alpha=255), direct copy.
        // PTEST sets CF if (NOT XMM0 AND XMM6) = 0. With XMM6 as alpha mask,
        // this means all alpha bits in XMM0 are set.
        JC        @Opaque4         // CF=1: All alphas are 255

        // --- Pixels 1 & 2 ---
        // Unpack pixels 1 and 2 to 16-bit words using SSE4.1 zero-extension
        PMOVZXBW  XMM2, XMM0       // XMM2 = [00sa 00sr 00sg 00sb | 00sa 00sr 00sg 00sb] (pixels 1 & 2)
        PMOVZXBW  XMM3, XMM1       // XMM3 = [00da 00dr 00dg 00db | 00da 00dr 00dg 00db] (pixels 1 & 2)

        // Broadcast alpha for pixels 1 and 2
        PSHUFLW   XMM7, XMM2, $FF
        PSHUFHW   XMM7, XMM7, $FF  // XMM7 = [sa sa sa sa | sa sa sa sa] (broadcasted)

        // Src pre-multiplication: Src_pre = (Src * Alpha + 128) >> 8
        MOVDQA    XMM4, XMM7
        PSRLQ     XMM4, 16         // Shift multipliers to clear Alpha channel: [00 sa sa sa]
        PMULLW    XMM2, XMM4       // Multiply RGB components by alpha
        PADDW     XMM2, XMM5       // Add rounding bias ($0080 per word)
        PSRLW     XMM2, 8          // Divide by 256
        PSLLQ     XMM4, 48         // Restore alpha component: [sa 00 00 00]
        POR       XMM2, XMM4       // XMM2 = [sa sr' sg' sb'] (Source pre-multiplied)

        // Blend: Result = Src_pre + Dst - (Dst * Alpha + 128) >> 8
        // This is equivalent to Porter-Duff 'Over': Src + Dst * (1 - Alpha)
        MOVDQA    XMM4, XMM3       // Keep copy of unpacked Destination
        PMULLW    XMM3, XMM7       // Dst * Alpha (including Alpha channel)
        PADDW     XMM3, XMM5       // Add bias
        PSRLW     XMM3, 8          // Divide by 256
        PADDW     XMM2, XMM4       // Add Src_pre and Dst
        PSUBW     XMM2, XMM3       // Subtract (Dst * Alpha) part

        // --- Pixels 3 & 4 ---
        // Access high 64-bits of previously loaded pixels using shuffles
        PSHUFD    XMM3, XMM0, $EE  // Src pixels 3 & 4
        PSHUFD    XMM4, XMM1, $EE  // Dst pixels 3 & 4
        PMOVZXBW  XMM3, XMM3       // Unpack to words
        PMOVZXBW  XMM4, XMM4

        PSHUFLW   XMM7, XMM3, $FF
        PSHUFHW   XMM7, XMM7, $FF  // Alpha multipliers 3 & 4

        // Src pre-multiplication 3 & 4
        MOVDQA    XMM1, XMM7
        PSRLQ     XMM1, 16
        PMULLW    XMM3, XMM1
        PADDW     XMM3, XMM5
        PSRLW     XMM3, 8
        PSLLQ     XMM1, 48
        POR       XMM3, XMM1       // XMM3 = Src_pre 3 & 4

        // Result 3 & 4
        MOVDQA    XMM1, XMM4       // Copy Dst
        PMULLW    XMM4, XMM7       // Dst * Alpha
        PADDW     XMM4, XMM5
        PSRLW     XMM4, 8
        PADDW     XMM3, XMM1
        PSUBW     XMM3, XMM4       // XMM3 = Result 3 & 4

        // Pack 4 pixels (from words back to bytes) and store
        PACKUSWB  XMM2, XMM3       // Pack XMM2 (1 & 2) and XMM3 (3 & 4) into XMM2
        MOVDQU    [EDX], XMM2
        PXOR      XMM4,XMM4        // Re-zero XMM4 for tail or next iteration

@Next4:
        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4
        JZ        @Exit

@TailLoop:
        // Scalar fallback for remaining 1-3 pixels
        MOV       EBX, [EAX]       // EBX = Current Source pixel
        TEST      EBX, $FF000000   // Check alpha
        JZ        @TailNext        // Skip if fully transparent
        CMP       EBX, $FF000000
        JNC       @TailOpaque      // Direct copy if fully opaque

        // Blend individual pixel
        MOVD      XMM0, EBX        // XMM0 = Src
        MOVD      XMM1, [EDX]      // XMM1 = Dst
        PUNPCKLBW XMM0, XMM4       // Unpack Src to words
        PUNPCKLBW XMM1, XMM4       // Unpack Dst to words
        PSHUFLW   XMM2, XMM0, $FF  // Broadcast Alpha multiplier

        // Pre-multiply Source: Src_pre = (Src * Alpha + 128) >> 8
        MOVDQA    XMM3, XMM2
        PSRLQ     XMM3, 16         // RGB multiplier
        PMULLW    XMM0, XMM3
        PADDW     XMM0, XMM5
        PSRLW     XMM0, 8
        PSLLQ     XMM3, 48         // Alpha for restore
        POR       XMM0, XMM3       // XMM0 = Src_pre

        // Blend: Result = Src_pre + Dst - (Dst * Alpha + 128) >> 8
        PMULLW    XMM2, XMM1
        PADDW     XMM2, XMM5
        PSRLW     XMM2, 8
        PADDW     XMM0, XMM1
        PSUBW     XMM0, XMM2
        PACKUSWB  XMM0, XMM4       // Pack result word -> byte
        MOVD      [EDX], XMM0
        JMP       @TailNext

@Opaque4:
        MOVDQU    [EDX], XMM0      // All opaque, direct copy source to destination
        JMP       @Next4

@TailOpaque:
        MOV       [EDX], EBX       // All opaque, direct copy

@TailNext:
        ADD       EAX, 4
        ADD       EDX, 4
        DEC       ECX
        JNZ       @TailLoop
        // Fall through to @Exit

@Exit:
        POP       ESI
        POP       EBX

@Done:

{$elseif defined(TARGET_X64)}

  //
  // Parameters (x64):
  //   RCX <- Src
  //   RDX <- Dst
  //   R8D <- Count
  //
  // SSE register usage:
  //   XMM0: 4 pixels
  //   XMM1: Misc.
  //   XMM2: Misc.
  //   XMM3: Misc.
  //   XMM4: Zero
  //   XMM5: Bias
  //   XMM6: Alpha Mask
  //   XMM7: Misc.
  //   XMM8: Misc.
  //   XMM9: Misc.
  //   XMM10: Misc.
  //

        TEST      R8D,R8D
        JLE       @Done

        .SAVENV XMM4
        .SAVENV XMM5
        .SAVENV XMM6
        .SAVENV XMM7
        .SAVENV XMM8
        .SAVENV XMM9
        .SAVENV XMM10

        PXOR      XMM4, XMM4       // XMM4 = Zero
        MOV       RAX, bias_ptr
        MOVDQA    XMM5, [RAX]      // XMM5 = Bias constant ($0080 per word)

        PCMPEQD   XMM6, XMM6
        PSLLD     XMM6, 24         // XMM6 = Alpha Mask ($FF000000 per dword)

        SUB       R8D, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [RCX]      // Load 4 source pixels
        // Early exit: If all pixels in the block are fully transparent (Alpha=0), skip them.
        PTEST     XMM0, XMM6
        JZ        @Next4           // All transparent

        MOVDQU    XMM1, [RDX]      // Load 4 destination pixels
        // Early exit: If all pixels in the block are fully opaque (Alpha=255), direct copy.
        JC        @Opaque4         // All opaque

        // --- Pixels 1 & 2 ---
        // Unpack pixels to words using SSE4.1 zero-extension
        PMOVZXBW  XMM2, XMM0       // XMM2 = Src 1 & 2 unpacked
        PMOVZXBW  XMM3, XMM1       // XMM3 = Dst 1 & 2 unpacked
        PSHUFLW   XMM7, XMM2, $FF
        PSHUFHW   XMM7, XMM7, $FF  // Alpha multipliers 1 & 2

        // Src pre-multiplication 1 & 2
        MOVDQA    XMM8, XMM7
        PSRLQ     XMM8, 16
        PMULLW    XMM2, XMM8
        PADDW     XMM2, XMM5
        PSRLW     XMM2, 8
        PSLLQ     XMM8, 48
        POR       XMM2, XMM8       // XMM2 = Src_pre 1 & 2

        // Blend: Result = Src_pre + Dst - (Dst * Alpha + 128) >> 8
        MOVDQA    XMM8, XMM3       // Dst 1 & 2 copy
        PMULLW    XMM3, XMM7       // Dst * Alpha
        PADDW     XMM3, XMM5
        PSRLW     XMM3, 8
        PADDW     XMM2, XMM8
        PSUBW     XMM2, XMM3       // XMM2 = Result 1 & 2

        // --- Pixels 3 & 4 ---
        // Access high 64-bits of previously loaded pixels
        PSHUFD    XMM8, XMM0, $EE  // Src 3 & 4
        PSHUFD    XMM9, XMM1, $EE  // Dst 3 & 4
        PMOVZXBW  XMM8, XMM8
        PMOVZXBW  XMM9, XMM9
        PSHUFLW   XMM7, XMM8, $FF
        PSHUFHW   XMM7, XMM7, $FF  // Alpha multipliers 3 & 4

        // Src pre-multiplication 3 & 4
        MOVDQA    XMM10, XMM7
        PSRLQ     XMM10, 16
        PMULLW    XMM8, XMM10
        PADDW     XMM8, XMM5
        PSRLW     XMM8, 8
        PSLLQ     XMM10, 48
        POR       XMM8, XMM10      // XMM8 = Src_pre 3 & 4

        // Result 3 & 4
        MOVDQA    XMM10, XMM9      // Dst 3 & 4 copy
        PMULLW    XMM9, XMM7       // Dst * Alpha
        PADDW     XMM9, XMM5
        PSRLW     XMM9, 8
        PADDW     XMM8, XMM10
        PSUBW     XMM8, XMM9       // XMM8 = Result 3 & 4

        // Pack 4 pixels (from words back to bytes) and store
        PACKUSWB  XMM2, XMM8       // Pack XMM2 (1 & 2) and XMM8 (3 & 4) into XMM2
        MOVDQU    [RDX], XMM2

@Next4:
        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4
        JZ        @Done

        PXOR      XMM4,XMM4        // Re-zero XMM4 for tail fallback

@TailLoop:
        // Scalar fallback for remaining pixels
        MOV       EAX, [RCX]       // EAX = Current Source pixel
        TEST      EAX, $FF000000   // Check alpha
        JZ        @TailNext        // Skip if fully transparent
        CMP       EAX, $FF000000
        JNC       @TailOpaque      // Direct copy if fully opaque

        // Blend individual pixel
        MOVD      XMM0, EAX        // XMM0 = Src
        MOVD      XMM1, [RDX]      // XMM1 = Dst
        PUNPCKLBW XMM0, XMM4       // Unpack Src to words
        PUNPCKLBW XMM1, XMM4       // Unpack Dst to words
        PSHUFLW   XMM2, XMM0, $FF  // Broadcast Alpha multiplier

        // Pre-multiply Source: Src_pre = (Src * Alpha + 128) >> 8
        MOVDQA    XMM3, XMM2
        PSRLQ     XMM3, 16         // RGB multiplier
        PMULLW    XMM0, XMM3
        PADDW     XMM0, XMM5
        PSRLW     XMM0, 8
        PSLLQ     XMM3, 48         // Alpha for restore
        POR       XMM0, XMM3       // XMM0 = Src_pre

        // Blend: Result = Src_pre + Dst - (Dst * Alpha + 128) >> 8
        PMULLW    XMM2, XMM1
        PADDW     XMM2, XMM5
        PSRLW     XMM2, 8
        PADDW     XMM0, XMM1
        PSUBW     XMM0, XMM2
        PACKUSWB  XMM0, XMM4       // Pack result word -> byte
        MOVD      [RDX], XMM0
        JMP       @TailNext

@Opaque4:
        MOVDQU    [RDX], XMM0      // All opaque, direct copy source to destination
        JMP       @Next4

@TailOpaque:
        MOV       [RDX], EAX       // All opaque, direct copy

@TailNext:
        ADD       RCX, 4
        ADD       RDX, 4
        DEC       R8D
        JNZ       @TailLoop
        // Fall through to @Done
        // JMP       @Done

@Done:

{$else}
{$message fatal 'Unsupported target'}
{$ifend}

end;
{$ifend}

//------------------------------------------------------------------------------
// BlendLine_SSE2
//------------------------------------------------------------------------------
procedure BlendLine_SSE2(Src, Dst: PColor32; Count: Integer); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
{$IFDEF FPC}
const
  COpaque: QWORD = QWORD($FF000000FF000000);
{$ENDIF}
asm
{$if defined(TARGET_x86)}

  // EAX <- Src
  // EDX <- Dst
  // ECX <- Count

        TEST      ECX,ECX
        JLE       @3

        PUSH      EBX
        PXOR      XMM4,XMM4
        MOV       EBX,[bias_ptr]
        MOVDQA    XMM5,[EBX]
        POP       EBX

        TEST      ECX, 1
        JZ        @2
        MOVD      XMM0,[EAX]
        MOVD      XMM2,[EDX]

        PUNPCKLBW XMM0,XMM4
        PUNPCKLBW XMM2,XMM4

        PSHUFLW   XMM1,XMM0,$FF

  // premultiply source pixel by its alpha
        MOVQ      XMM3,XMM1
        PSRLQ     XMM3,16
        PMULLW    XMM0,XMM3
        PADDW     XMM0,XMM5
        PSRLW     XMM0,8
        PSLLQ     XMM3,48
        POR       XMM0,XMM3

  // C' = A'  B' - aB'
        PMULLW    XMM1,XMM2
        PADDW     XMM1,XMM5
        PSRLW     XMM1,8
        PADDW     XMM0,XMM2
        PSUBW     XMM0,XMM1

        PACKUSWB  XMM0,XMM4
        MOVD      [EDX], XMM0

@2:
        LEA       EAX, [EAX + ECX * 4]
        LEA       EDX, [EDX + ECX * 4]

        SHR       ECX,1
        JZ        @3
        NEG       ECX

@1:
        MOVQ      XMM0,[EAX + ECX * 8].QWORD
        MOVQ      XMM2,[EDX + ECX * 8].QWORD

        PUNPCKLBW XMM0,XMM4
        PUNPCKLBW XMM2,XMM4

        PSHUFLW   XMM1,XMM0,$FF
        PSHUFHW   XMM1,XMM1,$FF

  // premultiply source pixel by its alpha
        MOVDQA    XMM3,XMM1
        PSRLQ     XMM3,16
        PMULLW    XMM0,XMM3
        PADDW     XMM0,XMM5
        PSRLW     XMM0,8
        PSLLQ     XMM3,48
        POR       XMM0,XMM3

  // C' = A' + B' - aB'
        PMULLW    XMM1,XMM2
        PADDW     XMM1,XMM5
        PSRLW     XMM1,8
        PADDW     XMM0,XMM2
        PSUBW     XMM0,XMM1

        PACKUSWB  XMM0,XMM4
        MOVQ      [EDX + ECX * 8].QWORD,XMM0

        ADD       ECX,1
        JS        @1
@3:

{$elseif defined(TARGET_x64)}

        TEST      R8D,R8D
        JLE       @3

        PXOR      XMM4,XMM4
{$IFNDEF FPC}
        MOV       RAX,bias_ptr
{$ELSE}
        MOV       RAX,[RIP+bias_ptr] // XXX : Enabling PIC by relative offsetting for x64
{$ENDIF}
        MOVDQA    XMM5,[RAX]

        MOV       R9D, R8D
        SHR       R9D, 1
        TEST      R9D, R9D
        JZ        @2

@1:
        MOVQ      XMM0,[RCX].QWORD
        MOVQ      RAX,XMM0
{$IFDEF FPC}
        AND       RAX,[RIP+COpaque]
        JZ        @1b
        CMP       RAX,[RIP+COpaque]
        JZ        @1a
{$ENDIF}

        MOVQ      XMM2,[RDX].QWORD

        PUNPCKLBW XMM0,XMM4
        PUNPCKLBW XMM2,XMM4

        PSHUFLW   XMM1,XMM0,$FF
        PSHUFHW   XMM1,XMM1,$FF

  // premultiply source pixel by its alpha
        MOVDQA    XMM3,XMM1
        PSRLQ     XMM3,16
        PMULLW    XMM0,XMM3
        PADDW     XMM0,XMM5
        PSRLW     XMM0,8
        PSLLQ     XMM3,48
        POR       XMM0,XMM3

  // C' = A' + B' - aB'
        PMULLW    XMM1,XMM2
        PADDW     XMM1,XMM5
        PSRLW     XMM1,8
        PADDW     XMM0,XMM2
        PSUBW     XMM0,XMM1

        PACKUSWB  XMM0,XMM4
@1a:    MOVQ      [RDX].QWORD,XMM0

@1b:    ADD       RCX,8
        ADD       RDX,8

        SUB       R9D,1
        JNZ       @1

@2:
        AND       R8D, 1
        JZ        @3

        MOVD      XMM0,[RCX]
        MOVD      XMM2,[RDX]

        PUNPCKLBW XMM0,XMM4
        PUNPCKLBW XMM2,XMM4

        PSHUFLW   XMM1,XMM0,$FF

  // premultiply source pixel by its alpha
        MOVQ      XMM3,XMM1
        PSRLQ     XMM3,16
        PMULLW    XMM0,XMM3
        PADDW     XMM0,XMM5
        PSRLW     XMM0,8
        PSLLQ     XMM3,48
        POR       XMM0,XMM3

  // C' = A'  B' - aB'
        PMULLW    XMM1,XMM2
        PADDW     XMM1,XMM5
        PSRLW     XMM1,8
        PADDW     XMM0,XMM2
        PSUBW     XMM0,XMM1

        PACKUSWB  XMM0,XMM4
        MOVD      [RDX], XMM0
@3:

{$ifend}
end;


//------------------------------------------------------------------------------
// BlendLine_SSE2_Sanyin
//
// - Rx = Round((Fx * Fa + Bx * (255 - Fa)) / 255), for all 4 channels.
//
// - Calculates x div 255 as ((x + 128) * 257) shr 16, which is exact.
//
// - Processes 4 pixels per iteration.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
procedure BlendLine_SSE2_Sanyin(Src, Dst: PColor32; Count: Integer); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}

// EAX <- Src, EDX <- Dst, ECX <- Count

        TEST      ECX, ECX
        JLE       @Done

        PUSH      ECX
        SHR       ECX, 2
        JZ        @TailPop

        PXOR      XMM4, XMM4

@Loop4:
        MOVDQU    XMM0, [EAX]
        MOVDQU    XMM2, [EDX]

        MOVDQA    XMM1, XMM0
        PUNPCKLBW XMM0, XMM4
        PUNPCKHBW XMM1, XMM4
        MOVDQA    XMM3, XMM2
        PUNPCKLBW XMM2, XMM4
        PUNPCKHBW XMM3, XMM4
        MOVDQA    XMM4, XMM0
        PSHUFLW   XMM4, XMM4, $FF
        PSHUFHW   XMM4, XMM4, $FF
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PMULLW    XMM0, XMM4
        MOVDQA    XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM5, XMM4
        PMULLW    XMM2, XMM5
        PADDW     XMM0, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        MOVDQA    XMM4, XMM1
        PSHUFLW   XMM4, XMM4, $FF
        PSHUFHW   XMM4, XMM4, $FF
        POR       XMM1, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PMULLW    XMM1, XMM4
        MOVDQA    XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM5, XMM4
        PMULLW    XMM3, XMM5
        PADDW     XMM1, XMM3
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM1
        MOVDQU    [EDX], XMM0
        ADD       EAX, 16
        ADD       EDX, 16
        PXOR      XMM4, XMM4
        DEC       ECX
        JNZ       @Loop4

@TailPop:
        POP       ECX
        AND       ECX, 3
        JZ        @Done
        PXOR      XMM4, XMM4

@Loop1:
        MOVD      XMM0, [EAX]
        MOVD      XMM2, [EDX]
        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM2, XMM4
        MOVDQA    XMM1, XMM0
        PSHUFLW   XMM1, XMM1, $FF
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PMULLW    XMM0, XMM1
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM1
        PMULLW    XMM2, XMM3
        PADDW     XMM0, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM4
        MOVD      [EDX], XMM0
        ADD       EAX, 4
        ADD       EDX, 4
        DEC       ECX
        JNZ       @Loop1

@Done:

{$elseif defined(TARGET_x64)}

        // RCX <- Src, RDX <- Dst, R8D <- Count

        TEST      R8D, R8D
        JLE       @Done

        MOV       R9D, R8D
        SHR       R9D, 2                // Count div 4
        JZ        @TailCheck            // Count < 4: skip main loop entirely

        PXOR      XMM4, XMM4

@Loop4:
        MOVDQU    XMM0, [RCX]
        MOVDQU    XMM2, [RDX]

        MOVDQA    XMM1, XMM0
        PUNPCKLBW XMM0, XMM4
        PUNPCKHBW XMM1, XMM4

        MOVDQA    XMM3, XMM2
        PUNPCKLBW XMM2, XMM4
        PUNPCKHBW XMM3, XMM4

        MOVDQA    XMM4, XMM0
        PSHUFLW   XMM4, XMM4, $FF
        PSHUFHW   XMM4, XMM4, $FF
{$IFNDEF FPC}
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ELSE}
        POR       XMM0, DQWORD PTR [RIP + SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ENDIF}
        PMULLW    XMM0, XMM4

{$IFNDEF FPC}
        MOVDQA    XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
{$ELSE}
        MOVDQA    XMM5, DQWORD PTR [RIP+SSE_00FF00FF_ALIGNED]
{$ENDIF}
        PSUBW     XMM5, XMM4
        PMULLW    XMM2, XMM5

        PADDW     XMM0, XMM2
{$IFNDEF FPC}
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
{$ELSE}
        PADDW     XMM0, DQWORD PTR [RIP+SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [RIP+SSE_01010101_ALIGNED]
{$ENDIF}

        MOVDQA    XMM4, XMM1
        PSHUFLW   XMM4, XMM4, $FF
        PSHUFHW   XMM4, XMM4, $FF
{$IFNDEF FPC}
        POR       XMM1, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ELSE}
        POR       XMM1, DQWORD PTR [RIP + SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ENDIF}
        PMULLW    XMM1, XMM4

{$IFNDEF FPC}
        MOVDQA    XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
{$ELSE}
        MOVDQA    XMM5, DQWORD PTR [RIP+SSE_00FF00FF_ALIGNED]
{$ENDIF}
        PSUBW     XMM5, XMM4
        PMULLW    XMM3, XMM5

        PADDW     XMM1, XMM3
{$IFNDEF FPC}
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [SSE_01010101_ALIGNED]
{$ELSE}
        PADDW     XMM1, DQWORD PTR [RIP+SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [RIP+SSE_01010101_ALIGNED]
{$ENDIF}

        PACKUSWB  XMM0, XMM1
        MOVDQU    [RDX], XMM0

        ADD       RCX, 16
        ADD       RDX, 16

        PXOR      XMM4, XMM4
        DEC       R9D
        JNZ       @Loop4

@TailCheck:
        AND       R8D, 3                // Count mod 4, remainder 0-3
        JZ        @Done

        PXOR      XMM4, XMM4

// ---- shared tail: 1 pixel per iteration ----
// entered either directly (Count < 4) or as remainder after the main loop
@Loop1:
        MOVD      XMM0, DWORD PTR [RCX]
        MOVD      XMM2, DWORD PTR [RDX]

        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM2, XMM4

        MOVDQA    XMM1, XMM0
        PSHUFLW   XMM1, XMM1, $FF
{$IFNDEF FPC}
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ELSE}
        POR       XMM0, DQWORD PTR [RIP + SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ENDIF}
        PMULLW    XMM0, XMM1

{$IFNDEF FPC}
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
{$ELSE}
        MOVDQA    XMM3, DQWORD PTR [RIP+SSE_00FF00FF_ALIGNED]
{$ENDIF}
        PSUBW     XMM3, XMM1
        PMULLW    XMM2, XMM3

        PADDW     XMM0, XMM2
{$IFNDEF FPC}
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
{$ELSE}
        PADDW     XMM0, DQWORD PTR [RIP+SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [RIP+SSE_01010101_ALIGNED]
{$ENDIF}

        PACKUSWB  XMM0, XMM4
        MOVD      DWORD PTR [RDX], XMM0

        ADD       RCX, 4
        ADD       RDX, 4
        DEC       R8D
        JNZ       @Loop1

@Done:

{$ifend}
end;


//------------------------------------------------------------------------------
// BlendLine_SSE2_Sanyin_2
//
// - SSE2 version of BlendLine_SSE41_Sanyin_2, with identical results.
//
// - Rx = Round((Fx * Fa + Bx * (255 - Fa)) / 255), exact for R, G and B.
//
// - Alpha channel: Ra = Round((255 * Fa + Ba * (255 - Fa)) / 255), so an opaque
//   background stays opaque. Same rule as in BlendLine_SSE2.
//
// - Calculates x div 255 as ((x + 128) * 257) shr 16, which is exact.
//
// - Blocks of 4 transparent pixels are skipped, blocks of 4 opaque pixels are
//   copied. SSE2 has no PTEST, so only the alpha of the first pixel is checked
//   in the main loop; all 4 are checked only if it is 0 or 255.
//
// - Processes 4 pixels per iteration.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure BlendLine_SSE2_Sanyin_2(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        TEST      ECX, ECX
        JLE       @Exit
        SUB       EAX, EDX // Src is read at [Src - Dst + Dst]
        SUB       ECX, 4
        JL        @Tail
        MOVDQA    XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PUSH      EBX
        // Keeps the jumps in @Loop4 off the 32-byte boundaries (slow on Intel Skylake
        // to Comet Lake)
        DB        $0F, $1F, $84, $00, $00, $00, $00, $00 // 8-byte NOP

@Loop4: // 4 pixels per iteration
        MOV       EBX, [EAX + EDX]
        MOVDQU    XMM0, [EAX + EDX]
        ADD       EBX, $01000000 // Alpha 255 -> 0, alpha 0 -> 1
        CMP       EBX, $02000000 // Below: alpha of the first pixel is 0 or 255
        JB        @Special

@Blend:
        MOVDQU    XMM1, [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24 // a
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Source alpha channel = 255 (see above)
        MOVDQA    XMM3, XMM2
        PSLLD     XMM3, 16
        POR       XMM2, XMM3 // [a a] words of each pixel
        MOVDQA    XMM3, XMM0
        PAND      XMM3, XMM5 // F: blue and red
        PSRLW     XMM0, 8 // F: green and alpha
        MOVDQA    XMM4, XMM1
        PAND      XMM4, XMM5 // B: blue and red
        PSRLW     XMM1, 8 // B: green and alpha
        PMULLW    XMM3, XMM2
        PMULLW    XMM0, XMM2
        PXOR      XMM2, XMM5 // 255 - a
        PMULLW    XMM4, XMM2
        PMULLW    XMM1, XMM2
        PADDW     XMM3, XMM4 // F * a + B * (255 - a)
        PADDW     XMM0, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM3, DQWORD PTR [SSE_01010101_ALIGNED] // div 255
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PSLLW     XMM0, 8
        POR       XMM0, XMM3
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4
        POP       EBX

@Tail: // Count and 3 pixels left
        TEST      ECX, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [EAX + EDX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PXOR      XMM4, XMM4
        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM1, XMM4
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0
        ADD       EDX, 8

@Tail1:
        TEST      ECX, 1
        JZ        @Exit
        MOVD      XMM0, [EAX + EDX]
        MOVD      XMM1, [EDX]
        PXOR      XMM4, XMM4
        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM1, XMM4
        PSHUFLW   XMM2, XMM0, $FF
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0
        JMP       @Exit

@Special: // First pixel is transparent or opaque: check all 4
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24 // 0: transparent, -1: opaque
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EBX, XMM2 // One byte per pixel
        TEST      EBX, EBX
        JZ        @Transp
        CMP       EBX, -1
        JNE       @Blend

@Opaque: // Copy Src
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JL        @Done4
        MOVDQU    XMM0, [EAX + EDX]
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EBX, XMM2
        CMP       EBX, -1
        JE        @Opaque
        TEST      EBX, EBX
        JNZ       @Blend

@Transp: // Keep Dst
        ADD       EDX, 16
        SUB       ECX, 4
        JL        @Done4
        MOVDQU    XMM0, [EAX + EDX]
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EBX, XMM2
        TEST      EBX, EBX
        JZ        @Transp
        CMP       EBX, -1
        JE        @Opaque
        JMP       @Blend

@Done4:
        POP       EBX
        JMP       @Tail

@Exit:
{$elseif defined(TARGET_x64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        TEST      R8D, R8D
        JLE       @Exit
        SUB       RCX, RDX // Src is read at [Src - Dst + Dst]
        SUB       R8D, 4
        JL        @Tail
        MOVDQA    XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        // Keeps the jumps in @Loop4 off the 32-byte boundaries (slow on Intel Skylake
        // to Comet Lake)
        DB        $0F, $1F, $44, $00, $00 // 5-byte NOP

@Loop4: // 4 pixels per iteration
        MOV       EAX, [RCX + RDX]
        MOVDQU    XMM0, [RCX + RDX]
        ADD       EAX, $01000000 // Alpha 255 -> 0, alpha 0 -> 1
        CMP       EAX, $02000000 // Below: alpha of the first pixel is 0 or 255
        JB        @Special

@Blend:
        MOVDQU    XMM1, [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24 // a
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Source alpha channel = 255 (see above)
        MOVDQA    XMM3, XMM2
        PSLLD     XMM3, 16
        POR       XMM2, XMM3 // [a a] words of each pixel
        MOVDQA    XMM3, XMM0
        PAND      XMM3, XMM5 // F: blue and red
        PSRLW     XMM0, 8 // F: green and alpha
        MOVDQA    XMM4, XMM1
        PAND      XMM4, XMM5 // B: blue and red
        PSRLW     XMM1, 8 // B: green and alpha
        PMULLW    XMM3, XMM2
        PMULLW    XMM0, XMM2
        PXOR      XMM2, XMM5 // 255 - a
        PMULLW    XMM4, XMM2
        PMULLW    XMM1, XMM2
        PADDW     XMM3, XMM4 // F * a + B * (255 - a)
        PADDW     XMM0, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM3, DQWORD PTR [SSE_01010101_ALIGNED] // div 255
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PSLLW     XMM0, 8
        POR       XMM0, XMM3
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail: // Count and 3 pixels left
        TEST      R8D, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [RCX + RDX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PXOR      XMM4, XMM4
        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM1, XMM4
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0
        ADD       RDX, 8

@Tail1:
        TEST      R8D, 1
        JZ        @Exit
        MOVD      XMM0, [RCX + RDX]
        MOVD      XMM1, [RDX]
        PXOR      XMM4, XMM4
        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM1, XMM4
        PSHUFLW   XMM2, XMM0, $FF
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
        JMP       @Exit

@Special: // First pixel is transparent or opaque: check all 4
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24 // 0: transparent, -1: opaque
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EAX, XMM2 // One byte per pixel
        TEST      EAX, EAX
        JZ        @Transp
        CMP       EAX, -1
        JNE       @Blend

@Opaque: // Copy Src
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JL        @Done4
        MOVDQU    XMM0, [RCX + RDX]
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EAX, XMM2
        CMP       EAX, -1
        JE        @Opaque
        TEST      EAX, EAX
        JNZ       @Blend

@Transp: // Keep Dst
        ADD       RDX, 16
        SUB       R8D, 4
        JL        @Done4
        MOVDQU    XMM0, [RCX + RDX]
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EAX, XMM2
        TEST      EAX, EAX
        JZ        @Transp
        CMP       EAX, -1
        JE        @Opaque
        JMP       @Blend

@Done4:
        JMP       @Tail

@Exit:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// BlendLine_SSE41_Sanyin
//
// - SSE4.1 version of BlendLine_SSE2_Sanyin.
//
// - Uses PMOVZXBW for unpacking and PSHUFB for the alpha broadcast.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
procedure BlendLine_SSE41_Sanyin(Src, Dst: PColor32; Count: Integer); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        // EAX <- Src, EDX <- Dst, ECX <- Count
        TEST      ECX, ECX
        JLE       @End

        CMP       ECX, 4
        JL        @TailLoop             // Count < 4: skip main loop entirely

        PUSH      ECX                   // Save Count value
        SHR       ECX, 2                // Count div 4

@Loop4:
// Pixels 0 and 1
        PMOVZXBW  XMM0, QWORD PTR [EAX]
        MOVDQA    XMM2, XMM0
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_WORD_MASK_ALIGNED] // Src alphas: 00 a1 00 a1 00 a1 00 a1 00 a0 00 a0 00 a0 00 a0
        PMOVZXBW  XMM1, QWORD PTR [EDX]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PMULLW    XMM0, XMM2
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
// Pixels 2 and 3
        PMOVZXBW  XMM1, QWORD PTR [EAX + 8]
        MOVDQA    XMM2, XMM1
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_WORD_MASK_ALIGNED]
        POR       XMM1, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PMULLW    XMM1, XMM2
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        PMOVZXBW  XMM2, QWORD PTR [EDX + 8]
        PMULLW    XMM2, XMM3
        PADDW     XMM1, XMM2
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM1
        MOVDQU    [EDX], XMM0
        ADD       EAX, 16
        ADD       EDX, 16
        DEC       ECX
        JNZ       @Loop4

// Remainder
        POP       ECX
        AND       ECX, 3
        JZ        @End

// Count < 4 or remainder after the main loop
@TailLoop:
        MOVD      XMM0, DWORD PTR [EAX]
        PMOVZXBW  XMM0, XMM0
        MOVDQA    XMM2, XMM0
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_WORD_MASK_ALIGNED]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PMULLW    XMM0, XMM2
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        MOVD      XMM1, DWORD PTR [EDX]
        PMOVZXBW  XMM1, XMM1
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      DWORD PTR [EDX], XMM0
        ADD       EAX, 4
        ADD       EDX, 4
        DEC       ECX
        JNZ       @TailLoop

@End:
{$elseif defined(TARGET_x64)}

// RCX <- Src, RDX <- Dst, R8D <- Count

        TEST      R8D, R8D
        JLE       @Done

        CMP       R8D, 4
        JL        @TailLoop1            // Count < 4: skip main loop

        MOV       R9D, R8D
        SHR       R9D, 2                // Count div 4

@Loop4:
// Pixels 0 and 1
        PMOVZXBW  XMM0, QWORD PTR [RCX]
        MOVDQA    XMM2, XMM0
{$IFNDEF FPC}
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_WORD_MASK_ALIGNED] // Alphas (p0, p1): 00 a1 00 a1 00 a1 00 a1 00 a0 00 a0 00 a0 00 a0
{$ELSE}
        PSHUFB    XMM2, DQWORD PTR [RIP + SSE_PSHUFB_ALPHA_WORD_MASK]
{$ENDIF}
        PMOVZXBW  XMM1, QWORD PTR [RDX]
{$IFNDEF FPC}
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ELSE}
        POR       XMM0, DQWORD PTR [RIP + SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ENDIF}
        PMULLW    XMM0, XMM2                   // Src * Alpha
{$IFNDEF FPC}
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
{$ELSE}
        MOVDQA    XMM3, DQWORD PTR [RIP + SSE_00FF00FF_ALIGNED]
{$ENDIF}
        PSUBW     XMM3, XMM2                   // InvAlpha = 255 - Alpha
        PMULLW    XMM1, XMM3                   // Dst * InvAlpha
        PADDW     XMM0, XMM1
{$IFNDEF FPC}
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
{$ELSE}
        PADDW     XMM0, DQWORD PTR [RIP + SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [RIP + SSE_01010101_ALIGNED]
{$ENDIF}
// Pixels 2 and 3
        PMOVZXBW  XMM1, QWORD PTR [RCX + 8]
        MOVDQA    XMM2, XMM1
{$IFNDEF FPC}
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_WORD_MASK_ALIGNED]
{$ELSE}
        PSHUFB    XMM2, DQWORD PTR [RIP + SSE_PSHUFB_ALPHA_WORD_MASK]
{$ENDIF}
{$IFNDEF FPC}
        POR       XMM1, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ELSE}
        POR       XMM1, DQWORD PTR [RIP + SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ENDIF}
        PMULLW    XMM1, XMM2
{$IFNDEF FPC}
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
{$ELSE}
        MOVDQA    XMM3, DQWORD PTR [RIP + SSE_00FF00FF_ALIGNED]
{$ENDIF}
        PSUBW     XMM3, XMM2
        PMOVZXBW  XMM2, QWORD PTR [RDX + 8]
        PMULLW    XMM2, XMM3
        PADDW     XMM1, XMM2
{$IFNDEF FPC}
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [SSE_01010101_ALIGNED]
{$ELSE}
        PADDW     XMM1, DQWORD PTR [RIP + SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [RIP + SSE_01010101_ALIGNED]
{$ENDIF}
        PACKUSWB  XMM0, XMM1
        MOVDQU    [RDX], XMM0

        ADD       RCX, 16
        ADD       RDX, 16
        DEC       R9D
        JNZ       @Loop4

        AND       R8D, 3                // Count mod 4, remainder 0-3
        JZ        @Done

// 1 pixel per iteration
@TailLoop1:
        MOVD      XMM0, DWORD PTR [RCX]
        PMOVZXBW  XMM0, XMM0
        MOVDQA    XMM2, XMM0
{$IFNDEF FPC}
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_WORD_MASK_ALIGNED]
{$ELSE}
        PSHUFB    XMM2, DQWORD PTR [RIP + SSE_PSHUFB_ALPHA_WORD_MASK]
{$ENDIF}
        MOVD      XMM1, DWORD PTR [RDX]
        PMOVZXBW  XMM1, XMM1
{$IFNDEF FPC}
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ELSE}
        POR       XMM0, DQWORD PTR [RIP + SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
{$ENDIF}
        PMULLW    XMM0, XMM2
{$IFNDEF FPC}
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
{$ELSE}
        MOVDQA    XMM3, DQWORD PTR [RIP + SSE_00FF00FF_ALIGNED]
{$ENDIF}
        PSUBW     XMM3, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
{$IFNDEF FPC}
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
{$ELSE}
        PADDW     XMM0, DQWORD PTR [RIP + SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [RIP + SSE_01010101_ALIGNED]
{$ENDIF}
        PACKUSWB  XMM0, XMM0
        MOVD      DWORD PTR [RDX], XMM0
        ADD       RCX, 4
        ADD       RDX, 4
        DEC       R8D
        JNZ       @TailLoop1

@Done:
{$ifend}
end;



//------------------------------------------------------------------------------
// BlendLine_SSE41_Sanyin_2
//
// - Rx = Round((Fx * Fa + Bx * (255 - Fa)) / 255), exact for R, G and B.
//
// - Alpha channel: Ra = Round((255 * Fa + Ba * (255 - Fa)) / 255), so an opaque
//   background stays opaque. Same rule as in BlendLine_SSE41.
//
// - PMADDUBSW does both multiplications and the addition at once. The colors are
//   signed there (x - 128), so the sum fits in 16 bits; the 128 * 255 is added
//   back together with the rounding.
//
// - Blocks of 4 transparent pixels are skipped, blocks of 4 opaque pixels are
//   copied.
//
// - Processes 4 pixels per iteration.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure BlendLine_SSE41_Sanyin_2(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        TEST      ECX, ECX
        JLE       @Exit
        SUB       EAX, EDX // Src is read at [Src - Dst + Dst]
        SUB       ECX, 4
        JL        @Tail
        PCMPEQB   XMM5, XMM5
        // Keeps the jumps in @Loop4 off the 32-byte boundaries (slow on Intel Skylake
        // to Comet Lake)
        DB        $0F, $1F, $84, $00, $00, $00, $00, $00 // 8-byte NOP
        DB        $0F, $1F, $40, $00 // 4-byte NOP

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [EAX + EDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // ZF: all alphas are 0, CF: all alphas are 255
        JBE       @Special

@Blend:
        MOVDQU    XMM1, [EDX]
        MOVDQA    XMM2, XMM0
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_BYTE_MASK_ALIGNED] // [a a a a] bytes of each pixel
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Source alpha channel = 255 (see above)
        MOVDQA    XMM3, XMM2
        PXOR      XMM3, XMM5 // 255 - a
        MOVDQA    XMM4, XMM2
        PUNPCKLBW XMM2, XMM3 // [a, 255 - a] pairs, pixels 0 and 1
        PUNPCKHBW XMM4, XMM3 // pixels 2 and 3
        MOVDQA    XMM3, XMM0
        PUNPCKLBW XMM0, XMM1 // [F, B] pairs
        PUNPCKHBW XMM3, XMM1
        PXOR      XMM0, DQWORD PTR [SSE_80808080_ALIGNED] // [F - 128, B - 128]
        PXOR      XMM3, DQWORD PTR [SSE_80808080_ALIGNED]
        PMADDUBSW XMM2, XMM0 // F * a + B * (255 - a) - 128 * 255
        PMADDUBSW XMM4, XMM3
        PADDW     XMM2, DQWORD PTR [SSE_80008000_ALIGNED] // + 128 * 255 + 128
        PADDW     XMM4, DQWORD PTR [SSE_80008000_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // div 255
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM2, XMM4
        MOVDQU    [EDX], XMM2
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail: // Count and 3 pixels left
        TEST      ECX, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [EAX + EDX]
        MOVQ      XMM1, QWORD PTR [EDX]
        MOVDQA    XMM2, XMM0
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_BYTE8_MASK_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM2, DQWORD PTR [SSE_FF00FF00_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PXOR      XMM0, DQWORD PTR [SSE_80808080_ALIGNED]
        PMADDUBSW XMM2, XMM0
        PADDW     XMM2, DQWORD PTR [SSE_80008000_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM2, XMM2
        MOVQ      QWORD PTR [EDX], XMM2
        ADD       EDX, 8

@Tail1:
        TEST      ECX, 1
        JZ        @Exit
        MOVD      XMM0, [EAX + EDX]
        MOVD      XMM1, [EDX]
        MOVDQA    XMM2, XMM0
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_BYTE8_MASK_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM2, DQWORD PTR [SSE_FF00FF00_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PXOR      XMM0, DQWORD PTR [SSE_80808080_ALIGNED]
        PMADDUBSW XMM2, XMM0
        PADDW     XMM2, DQWORD PTR [SSE_80008000_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM2, XMM2
        MOVD      [EDX], XMM2
        JMP       @Exit

@Special: // All 4 pixels are transparent (ZF) or opaque (CF)
        JC        @Opaque

@Transp: // Keep Dst
        ADD       EDX, 16
        SUB       ECX, 4
        JL        @Tail
        MOVDQU    XMM0, [EAX + EDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Transp
        JNC       @Blend

@Opaque: // Copy Src
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JL        @Tail
        MOVDQU    XMM0, [EAX + EDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JC        @Opaque
        JNZ       @Blend
        JMP       @Transp

@Exit:
{$elseif defined(TARGET_x64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        TEST      R8D, R8D
        JLE       @Exit
        SUB       RCX, RDX // Src is read at [Src - Dst + Dst]
        SUB       R8D, 4
        JL        @Tail
        PCMPEQB   XMM5, XMM5
        // Keeps the jumps in @Loop4 off the 32-byte boundaries (slow on Intel Skylake
        // to Comet Lake)
        DB        $0F, $1F, $84, $00, $00, $00, $00, $00 // 8-byte NOP

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [RCX + RDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // ZF: all alphas are 0, CF: all alphas are 255
        JBE       @Special

@Blend:
        MOVDQU    XMM1, [RDX]
        MOVDQA    XMM2, XMM0
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_BYTE_MASK_ALIGNED] // [a a a a] bytes of each pixel
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Source alpha channel = 255 (see above)
        MOVDQA    XMM3, XMM2
        PXOR      XMM3, XMM5 // 255 - a
        MOVDQA    XMM4, XMM2
        PUNPCKLBW XMM2, XMM3 // [a, 255 - a] pairs, pixels 0 and 1
        PUNPCKHBW XMM4, XMM3 // pixels 2 and 3
        MOVDQA    XMM3, XMM0
        PUNPCKLBW XMM0, XMM1 // [F, B] pairs
        PUNPCKHBW XMM3, XMM1
        PXOR      XMM0, DQWORD PTR [SSE_80808080_ALIGNED] // [F - 128, B - 128]
        PXOR      XMM3, DQWORD PTR [SSE_80808080_ALIGNED]
        PMADDUBSW XMM2, XMM0 // F * a + B * (255 - a) - 128 * 255
        PMADDUBSW XMM4, XMM3
        PADDW     XMM2, DQWORD PTR [SSE_80008000_ALIGNED] // + 128 * 255 + 128
        PADDW     XMM4, DQWORD PTR [SSE_80008000_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // div 255
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM2, XMM4
        MOVDQU    [RDX], XMM2
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail: // Count and 3 pixels left
        TEST      R8D, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [RCX + RDX]
        MOVQ      XMM1, QWORD PTR [RDX]
        MOVDQA    XMM2, XMM0
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_BYTE8_MASK_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM2, DQWORD PTR [SSE_FF00FF00_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PXOR      XMM0, DQWORD PTR [SSE_80808080_ALIGNED]
        PMADDUBSW XMM2, XMM0
        PADDW     XMM2, DQWORD PTR [SSE_80008000_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM2, XMM2
        MOVQ      QWORD PTR [RDX], XMM2
        ADD       RDX, 8

@Tail1:
        TEST      R8D, 1
        JZ        @Exit
        MOVD      XMM0, [RCX + RDX]
        MOVD      XMM1, [RDX]
        MOVDQA    XMM2, XMM0
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_ALPHA_BYTE8_MASK_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM2, DQWORD PTR [SSE_FF00FF00_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PXOR      XMM0, DQWORD PTR [SSE_80808080_ALIGNED]
        PMADDUBSW XMM2, XMM0
        PADDW     XMM2, DQWORD PTR [SSE_80008000_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM2, XMM2
        MOVD      [RDX], XMM2
        JMP       @Exit

@Special: // All 4 pixels are transparent (ZF) or opaque (CF)
        JC        @Opaque

@Transp: // Keep Dst
        ADD       RDX, 16
        SUB       R8D, 4
        JL        @Tail
        MOVDQU    XMM0, [RCX + RDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Transp
        JNC       @Blend

@Opaque: // Copy Src
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JL        @Tail
        MOVDQU    XMM0, [RCX + RDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JC        @Opaque
        JNZ       @Blend
        JMP       @Transp

@Exit:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// BlendMems
// Like BlendLine except the Src parameter is static.
//------------------------------------------------------------------------------
procedure BlendMems_SSE2(F: TColor32; B: PColor32; Count: Integer); {$IFDEF FPC} assembler; {$ENDIF}
asm
  //
  // Result Z = Fa * (Fargb - Bargb) + Bargb
  //          = Fa * Fargb - Fa * Bargb + Bargb
  //
  // For Fa * Fargb, ((a*x) div 255) is approximated as ((((a * $101) shr 16) * x + 128) div 256)
  // For Fa * Bargb, (x div 255) is approximated as ((x + 128) div 256)
  //
{$if defined(TARGET_x86)}

  // EAX <- Src: TColor32
  // EDX <- Dst: PColor32
  // ECX <- Count

  // Test the counter for zero or negativity
        // JCXZ      @Done
        TEST      ECX, ECX
        JLE       @Done

  // Test if source if fully transparent
        TEST      EAX, $FF000000
        JZ        @Done

  // Setup division by 255 bias
        PUSH      EBX
        PXOR      XMM4, XMM4
        MOV       EBX, [bias_ptr]
        MOVDQA    XMM5, [EBX]
        POP       EBX

  // Load source
        MOVD      XMM0, EAX                     // XMM0 <- 00 00 00 00 Fa Fr Fg Fb

  // Get source alpha and test if fully opaque
        SHR       EAX, 24
        CMP       EAX, $FF
        JZ        @FillWithSource

        PSHUFD    XMM0, XMM0, 0                 // XMM0[0..3] <- XMM0[0][0..3]
        PUNPCKLBW XMM0, XMM4                    // XMM0 <- 00 Fa 00 Fr 00 Fg 00 Fb
        PSHUFLW   XMM1, XMM0, $FF               // XMM1 <- 00 Fa 00 Fa 00 Fa 00 Fa
        PSHUFHW   XMM1, XMM1, $FF

  // Premultiply source pixel by its alpha: Fa * Fargb
        MOVDQA    XMM3, XMM1                    // XMM3 <- 2*QWord(XMM1)
        PSRLQ     XMM3, 16                      // XMM3 <- 00 00 00 Fa 00 Fa 00 Fa
        PMULLW    XMM0, XMM3                    // XMM0 <- Frgb * Fa
        PADDW     XMM0, XMM5                    // XMM0 <- Frgb * Fa + Bias
        PSRLW     XMM0, 8                       // XMM0 <- (Frgb * Fa + Bias) div 256
        PSLLQ     XMM3, 48                      // XMM3 <- 00 Fa 00 00 00 00 00 00
        POR       XMM0, XMM3                    // XMM0 <- 00 Fa 00 FR 00 FG 00 FB

  // Save alpha multiplier
        MOVDQA    XMM3, XMM1

  // Test for odd/even count
        TEST      ECX, 1
        JZ        @Even

  // We have an odd number of pixels.
  // Blend a single pixel so the remaining count is even.

  // Load dest
        MOVD      XMM2, DWORD PTR [EDX]         // XMM2 <- 00 00 00 00 Ba Br Bg Bb
        PUNPCKLBW XMM2, XMM4                    // XMM2 <- 00 Ba 00 Br 00 Bg 00 Bb

  // Blend: C' = A'  B' - aB'
        PMULLW    XMM1, XMM2                    // Z1 = Fa * Brgba
        PADDW     XMM1, XMM5                    // Z1 = Fa * Brgba + Bias
        PSRLW     XMM1, 8                       // Z1 = (Fa * Bargb + Bias) div 256
        PADDW     XMM2, XMM0                    // Z2 = Brgba + FaRGB
        PSUBW     XMM2, XMM1                    // Z2 = Z2 - Z1

        PACKUSWB  XMM2, XMM4
        MOVD      [EDX], XMM2

@Even:
        LEA       EDX, [EDX + ECX * 4]          // Get address of last pixel

        SHR       ECX,1                         // Number of QWORDs
        JZ        @Done
        NEG       ECX                           // Negate count so we can use it as an offset to move forward

@Loop:
  // Blend two pixels at a time

  // Restore alpha multiplier
        MOVDQA    XMM1, XMM3

  // Load dest
        MOVQ      XMM2, [EDX + ECX * 8].QWORD   // XMM2 <- Ba Br Bg Bb Ba Br Bg Bb
        PUNPCKLBW XMM2, XMM4                    // XMM2 <- 00 Ba 00 Br 00 Bg 00 Bb

  // Blend: C' = A' + B' - aB'
        PMULLW    XMM1, XMM2
        PADDW     XMM1, XMM5
        PSRLW     XMM1, 8
        PADDW     XMM2, XMM0
        PSUBW     XMM2, XMM1

        PACKUSWB  XMM2, XMM4
        MOVQ      [EDX + ECX * 8].QWORD, XMM2

        ADD       ECX, 1
        JS        @Loop

@Done:
        RET

@FillWithSource:
  // Shuffle registers for FillLongword
        MOV       EAX, EDX
        MOV       EDX, ECX
        MOVD      ECX, XMM0

        CALL      FillLongword // EAX:Dest, EDX:Count, ECX:Value

{$elseif defined(TARGET_x64)}

  // ECX <- Src: TColor32
  // RDX <- Dst: PColor32
  // R8D <- Count

  // Test the counter for zero or negativity
        TEST      R8D, R8D
        JLE       @Done

  // Test if source if fully transparent
        TEST      ECX, $FF000000
        JZ        @Done

  // Get source alpha
        MOV       EAX, ECX
        SHR       EAX, 24

  // Test if source is fully opaque
        CMP       EAX, $FF
        JZ        @FillWithSource

  // Setup division by 255 bias
        PXOR      XMM4, XMM4
{$IFNDEF FPC}
        MOV       RAX, bias_ptr
{$ELSE}
        MOV       RAX, [RIP+bias_ptr]
{$ENDIF}
        MOVDQA    XMM5, [RAX]

  // Load source
        MOVQ      XMM0, RCX                     // XMM0 <- 00 00 00 00 Fa Fr Fg Fb
        PSHUFD    XMM0, XMM0, 0                 // XMM0[0..3] <- XMM0[0][0..3]
        PUNPCKLBW XMM0, XMM4                    // XMM0 <- 00 Fa 00 Fr 00 Fg 00 Fb
        PSHUFLW   XMM1, XMM0, $FF               // XMM1 <- 00 Fa 00 Fa 00 Fa 00 Fa
        PSHUFHW   XMM1, XMM1, $FF

  // Premultiply source pixel by its alpha
        MOVDQA    XMM3, XMM1                    // XMM3 <- 2*QWord(XMM1)
        PSRLQ     XMM3, 16                      // XMM3 <- 00 00 00 Fa 00 Fa 00 Fa
        PMULLW    XMM0, XMM3                    // XMM0 <- Frgb * Fa
        PADDW     XMM0, XMM5                    // XMM0 <- Frgb * Fa + Bias
        PSRLW     XMM0, 8                       // XMM0 <- (Frgb * Fa + Bias) shr 8
        PSLLQ     XMM3, 48                      // XMM3 <- 00 Fa 00 00 00 00 00 00
        POR       XMM0, XMM3                    // XMM0 <- 00 Fa 00 FR 00 FG 00 FB

  // Save alpha multiplier
        MOVDQA    XMM3, XMM1

  // Test for odd/even count
        MOV       R9D, R8D
        SHR       R9D, 1                        // Get number of double pixels
        TEST      R9D, R9D
        JZ        @SinglePixel                  // None; We only have a single pixel

@Loop:
  // Blend two pixels at a time

  // Load dest
        MOVQ      XMM2, [RDX].QWORD
        PUNPCKLBW XMM2, XMM4

  // Blend: C' = A' + B' - aB'
        PMULLW    XMM1, XMM2
        PADDW     XMM1, XMM5
        PSRLW     XMM1, 8
        PADDW     XMM2, XMM0
        PSUBW     XMM2, XMM1

  // Restore alpha multiplier
        MOVDQA    XMM1, XMM3

  // Store dest
        PACKUSWB  XMM2, XMM4
        MOVQ      [RDX].QWORD, XMM2

        ADD       RDX, 8
        SUB       R9D, 1
        JNZ       @Loop

@SinglePixel:
        AND       R8D, 1
        JZ        @Done

  // Blend a single pixel

  // Load dest
        MOVD      XMM2, [RDX]
        PUNPCKLBW XMM2, XMM4

  // Blend: C' = A'  B' - aB'
        PMULLW    XMM1, XMM2
        PADDW     XMM1, XMM5
        PSRLW     XMM1, 8
        PADDW     XMM0, XMM2
        PSUBW     XMM0, XMM1

  // Store dest
        PACKUSWB  XMM0, XMM4
        MOVD      [RDX], XMM0

@Done:
        RET

@FillWithSource:
  // Shuffle registers for FillLongword
        MOV       EAX, ECX
        MOV       RCX, RDX
        MOV       EDX, R8D
        MOV       R8D, EAX

{$IFNDEF FPC}
        CALL      FillLongword // RCX:Dest, EDX:Count, R8D:Value
{$ELSE}
        CALL      [rip+FillLongword] // RCX:Dest, EDX:Count, R8D:Value
{$ENDIF}

{$ifend}
end;


//------------------------------------------------------------------------------
// BlendMems_SSE2_Sanyin
//
// - Blends the same color F into Count pixels:
//   Rx = Round((Fx * Fa + Bx * (255 - Fa)) / 255)
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque:
//   Ra = Round((255 * Fa + Ba * (255 - Fa)) / 255)
//
// - Fx * Fa + 128 and 255 - Fa are calculated once.
//
// - Fa = 0 does nothing, Fa = 255 calls FillLongword.
//
// - Processes 4 pixels per iteration.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure BlendMems_SSE2_Sanyin(F: TColor32; B: PColor32; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B (pointer)
        // ECX = Count
        TEST      ECX, ECX
        JLE       @Done

  // Test if source if fully transparent
        TEST      EAX, $FF000000
        JZ        @Done

  // Foreground completely opaque?
        MOVD      XMM0, EAX
        CMP       EAX, $FF000000
        JNC       @FillWithSource

        // Constants (calculated once):
        //   XMM0 <- K  = Fx * Fa + 128   (x = a, r, g, b; 2 pixels)
        //   XMM1 <- 257
        //   XMM2 <- A' = 255 - Fa
        //   XMM5 <- 0
        PXOR      XMM5, XMM5
        PUNPCKLBW XMM0, XMM5       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PSHUFLW   XMM1, XMM0, $FF  // XMM1 <- [Fa Fa Fa Fa]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PMULLW    XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PUNPCKLQDQ XMM0, XMM0      // XMM0 <- K K
        MOVDQA    XMM2, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM2, XMM1
        PUNPCKLQDQ XMM2, XMM2      // XMM2 <- A' A'
        MOVDQA    XMM1, DQWORD PTR [SSE_01010101_ALIGNED]

        // Rx = ((Bx * (255 - Fa) + Fx * Fa + 128) * 257) shr 16
        //   = Round((Fx * Fa + Bx * (255 - Fa)) / 255)
        SUB       ECX, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM3, [EDX]
        MOVDQA    XMM4, XMM3
        PUNPCKLBW XMM3, XMM5       // XMM3 <- pixels 0, 1
        PUNPCKHBW XMM4, XMM5       // XMM4 <- pixels 2, 3
        PMULLW    XMM3, XMM2
        PMULLW    XMM4, XMM2
        PADDW     XMM3, XMM0
        PADDW     XMM4, XMM0
        PMULHUW   XMM3, XMM1
        PMULHUW   XMM4, XMM1
        PACKUSWB  XMM3, XMM4
        MOVDQU    [EDX], XMM3
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      ECX, 2
        JZ        @SinglePixel

        MOVQ      XMM3, QWORD PTR [EDX]
        PUNPCKLBW XMM3, XMM5
        PMULLW    XMM3, XMM2
        PADDW     XMM3, XMM0
        PMULHUW   XMM3, XMM1
        PACKUSWB  XMM3, XMM3
        MOVQ      QWORD PTR [EDX], XMM3
        ADD       EDX, 8

@SinglePixel:
        TEST      ECX, 1
        JZ        @Done

        MOVD      XMM3, [EDX]
        PUNPCKLBW XMM3, XMM5
        PMULLW    XMM3, XMM2
        PADDW     XMM3, XMM0
        PMULHUW   XMM3, XMM1
        PACKUSWB  XMM3, XMM3
        MOVD      [EDX], XMM3

@Done:
        RET

@FillWithSource:
  // Shuffle registers for FillLongword
        MOV       EAX, EDX
        MOV       EDX, ECX
        MOVD      ECX, XMM0

        CALL      FillLongword // EAX:Dest, EDX:Count, ECX:Value

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = B (pointer)
        // R8D = Count
        TEST      R8D, R8D
        JLE       @Done            // Count <= 0: nothing to do

  // Test if source if fully transparent
        TEST      ECX, $FF000000
        JZ        @Done

  // Foreground completely opaque?
        CMP       ECX, $FF000000
        JNC       @FillWithSource

        // Constants (calculated once):
        //   XMM0 <- K  = Fx * Fa + 128   (x = a, r, g, b; 2 pixels)
        //   XMM1 <- 257
        //   XMM2 <- A' = 255 - Fa
        //   XMM5 <- 0
        MOVD      XMM0, ECX
        PXOR      XMM5, XMM5
        PUNPCKLBW XMM0, XMM5       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PSHUFLW   XMM1, XMM0, $FF  // XMM1 <- [Fa Fa Fa Fa]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PMULLW    XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PUNPCKLQDQ XMM0, XMM0      // XMM0 <- K K
        MOVDQA    XMM2, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM2, XMM1
        PUNPCKLQDQ XMM2, XMM2      // XMM2 <- A' A'
        MOVDQA    XMM1, DQWORD PTR [SSE_01010101_ALIGNED]

        // Rx = ((Bx * (255 - Fa) + Fx * Fa + 128) * 257) shr 16
        //  = Round((Fx * Fa + Bx * (255 - Fa)) / 255)
        SUB       R8D, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM3, [RDX]
        MOVDQA    XMM4, XMM3
        PUNPCKLBW XMM3, XMM5       // XMM3 <- pixels 0, 1
        PUNPCKHBW XMM4, XMM5       // XMM4 <- pixels 2, 3
        PMULLW    XMM3, XMM2
        PMULLW    XMM4, XMM2
        PADDW     XMM3, XMM0
        PADDW     XMM4, XMM0
        PMULHUW   XMM3, XMM1
        PMULHUW   XMM4, XMM1
        PACKUSWB  XMM3, XMM4
        MOVDQU    [RDX], XMM3
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      R8D, 2
        JZ        @SinglePixel

        MOVQ      XMM3, QWORD PTR [RDX]
        PUNPCKLBW XMM3, XMM5
        PMULLW    XMM3, XMM2
        PADDW     XMM3, XMM0
        PMULHUW   XMM3, XMM1
        PACKUSWB  XMM3, XMM3
        MOVQ      QWORD PTR [RDX], XMM3
        ADD       RDX, 8

@SinglePixel:
        TEST      R8D, 1
        JZ        @Done

        MOVD      XMM3, [RDX]
        PUNPCKLBW XMM3, XMM5
        PMULLW    XMM3, XMM2
        PADDW     XMM3, XMM0
        PMULHUW   XMM3, XMM1
        PACKUSWB  XMM3, XMM3
        MOVD      [RDX], XMM3

@Done:
        RET

@FillWithSource:
  // Shuffle registers for FillLongword
        MOV       EAX, ECX
        MOV       RCX, RDX
        MOV       EDX, R8D
        MOV       R8D, EAX

        CALL      FillLongword // RCX:Dest, EDX:Count, R8D:Value
{$ifend}
end;


//------------------------------------------------------------------------------
// BlendMems_SSE41_Sanyin
//
// - SSE4.1 version of BlendMems_SSE2_Sanyin.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure BlendMems_SSE41_Sanyin(F: TColor32; B: PColor32; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B (pointer)
        // ECX = Count
        TEST      ECX, ECX
        JLE       @Done

  // Test if source if fully transparent
        TEST      EAX, $FF000000
        JZ        @Done
        MOVD      XMM0, EAX

  // Foreground completely opaque?
        CMP       EAX, $FF000000
        JNC       @FillWithSource

        // Constants (calculated once):
        //   XMM0 <- K  = Fx * Fa + 128   (x = a, r, g, b; 2 pixels)
        //   XMM1 <- 257
        //   XMM2 <- A' = 255 - Fa
        //   XMM5 <- 0
        PXOR      XMM5, XMM5
        PUNPCKLBW XMM0, XMM5       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PSHUFLW   XMM1, XMM0, $FF  // XMM1 <- [Fa Fa Fa Fa]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PMULLW    XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PUNPCKLQDQ XMM0, XMM0      // XMM0 <- K K
        MOVDQA    XMM2, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM2, XMM1
        PUNPCKLQDQ XMM2, XMM2      // XMM2 <- A' A'
        MOVDQA    XMM1, DQWORD PTR [SSE_01010101_ALIGNED]

        // Rx = ((Bx * (255 - Fa) + Fx * Fa + 128) * 257) shr 16
        //    = Round((Fx * Fa + Bx * (255 - Fa)) / 255)
        SUB       ECX, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM4, [EDX]
        PMOVZXBW  XMM3, XMM4       // XMM3 <- pixels 0, 1
        PUNPCKHBW XMM4, XMM5       // XMM4 <- pixels 2, 3
        PMULLW    XMM3, XMM2
        PMULLW    XMM4, XMM2
        PADDW     XMM3, XMM0
        PADDW     XMM4, XMM0
        PMULHUW   XMM3, XMM1
        PMULHUW   XMM4, XMM1
        PACKUSWB  XMM3, XMM4
        MOVDQU    [EDX], XMM3
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      ECX, 2
        JZ        @SinglePixel

        MOVQ      XMM3, QWORD PTR [EDX]
        PMOVZXBW  XMM3, XMM3
        PMULLW    XMM3, XMM2
        PADDW     XMM3, XMM0
        PMULHUW   XMM3, XMM1
        PACKUSWB  XMM3, XMM3
        MOVQ      QWORD PTR [EDX], XMM3
        ADD       EDX, 8

@SinglePixel:
        TEST      ECX, 1
        JZ        @Done

        MOVD      XMM3, [EDX]
        PMOVZXBW  XMM3, XMM3
        PMULLW    XMM3, XMM2
        PADDW     XMM3, XMM0
        PMULHUW   XMM3, XMM1
        PACKUSWB  XMM3, XMM3
        MOVD      [EDX], XMM3

@Done:
        RET

@FillWithSource:
  // Shuffle registers for FillLongword
        MOV       EAX, EDX
        MOV       EDX, ECX
        MOVD      ECX, XMM0

        CALL      FillLongword // EAX:Dest, EDX:Count, ECX:Value

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = B (pointer)
        // R8D = Count
        TEST      R8D, R8D
        JLE       @Done

  // Test if source if fully transparent
        TEST      ECX, $FF000000
        JZ        @Done

 // Foreground completely opaque?
        CMP       ECX, $FF000000
        JNC       @FillWithSource

        // Constants (calculated once):
        //   XMM0 <- K  = Fx * Fa + 128   (x = a, r, g, b; 2 pixels)
        //   XMM1 <- 257
        //   XMM2 <- A' = 255 - Fa
        //   XMM5 <- 0
        MOVD      XMM0, ECX
        PXOR      XMM5, XMM5
        PUNPCKLBW XMM0, XMM5       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PSHUFLW   XMM1, XMM0, $FF  // XMM1 <- [Fa Fa Fa Fa]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PMULLW    XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PUNPCKLQDQ XMM0, XMM0      // XMM0 <- K K
        MOVDQA    XMM2, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM2, XMM1
        PUNPCKLQDQ XMM2, XMM2      // XMM2 <- A' A'
        MOVDQA    XMM1, DQWORD PTR [SSE_01010101_ALIGNED]

        // Rx = ((Bx * (255 - Fa) + Fx * Fa + 128) * 257) shr 16
        //    = Round((Fx * Fa + Bx * (255 - Fa)) / 255)
        SUB       R8D, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM4, [RDX]
        PMOVZXBW  XMM3, XMM4       // XMM3 <- pixels 0, 1
        PUNPCKHBW XMM4, XMM5       // XMM4 <- pixels 2, 3
        PMULLW    XMM3, XMM2
        PMULLW    XMM4, XMM2
        PADDW     XMM3, XMM0
        PADDW     XMM4, XMM0
        PMULHUW   XMM3, XMM1
        PMULHUW   XMM4, XMM1
        PACKUSWB  XMM3, XMM4
        MOVDQU    [RDX], XMM3
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      R8D, 2
        JZ        @SinglePixel

        MOVQ      XMM3, QWORD PTR [RDX]
        PMOVZXBW  XMM3, XMM3
        PMULLW    XMM3, XMM2
        PADDW     XMM3, XMM0
        PMULHUW   XMM3, XMM1
        PACKUSWB  XMM3, XMM3
        MOVQ      QWORD PTR [RDX], XMM3
        ADD       RDX, 8

@SinglePixel:
        TEST      R8D, 1
        JZ        @Done

        MOVD      XMM3, [RDX]
        PMOVZXBW  XMM3, XMM3
        PMULLW    XMM3, XMM2
        PADDW     XMM3, XMM0
        PMULHUW   XMM3, XMM1
        PACKUSWB  XMM3, XMM3
        MOVD      [RDX], XMM3

@Done:
        RET

@FillWithSource:
  // Shuffle registers for FillLongword
        MOV       EAX, ECX
        MOV       RCX, RDX
        MOV       EDX, R8D
        MOV       R8D, EAX

        CALL      FillLongword // RCX:Dest, EDX:Count, R8D:Value
{$ifend}
end;
{$ifend}

//------------------------------------------------------------------------------
// BlendLineEx
//------------------------------------------------------------------------------
procedure BlendLineEx_SSE2(Src, Dst: PColor32; Count: Integer; M: Cardinal); {$IFDEF FPC} assembler; {$IFDEF TARGET_X64}nostackframe;{$ENDIF} {$ENDIF}
asm
{$if defined(TARGET_x86)}

  // EAX <- Src
  // EDX <- Dst
  // ECX <- Count

  // test the counter for zero or negativity
        TEST      ECX,ECX
        JLE       @4

        PUSH      ESI
        PUSH      EDI
        PUSH      EBX

        MOV       ESI,EAX         // ESI <- Src
        MOV       EDI,EDX         // EDI <- Dst
        MOV       EDX,M           // EDX <- Master Alpha

  // loop start
@1:     MOV       EAX,[ESI]
        TEST      EAX,$FF000000
        JZ        @3             // complete transparency, proceed to next point
        MOV       EBX,EAX
        SHR       EBX,24
        INC       EBX            // 255:256 range bias
        IMUL      EBX,EDX
        SHR       EBX,8
        JZ        @3             // complete transparency, proceed to next point

  // blend
        PXOR      XMM0,XMM0
        // Force source alpha to $FF so an opaque background stays opaque
        OR        EAX,$FF000000
        MOVD      XMM1,EAX
        SHL       EBX,4
        MOVD      XMM2,[EDI]
        PUNPCKLBW XMM1,XMM0
        PUNPCKLBW XMM2,XMM0
        ADD       EBX,alpha_ptr
        PSUBW     XMM1,XMM2
        PMULLW    XMM1,[EBX]
        PSLLW     XMM2,8
        MOV       EBX,bias_ptr
        PADDW     XMM2,[EBX]
        PADDW     XMM1,XMM2
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM0
        MOVD      EAX,XMM1

@2:     MOV       [EDI],EAX

@3:     ADD       ESI,4
        ADD       EDI,4

  // loop end
        DEC       ECX
        JNZ       @1

        POP       EBX
        POP       EDI
        POP       ESI
@4:

{$elseif defined(TARGET_x64)}

  // ECX <- Src
  // EDX <- Dst
  // R8D <- Count
  // R9D <- M

  // test the counter for zero or negativity
        TEST      R8D,R8D
        JLE        @4
        TEST      R9D,R9D
        JZ        @4

        MOV       R10,RCX         // ESI <- Src

  // loop start
@1:     MOV       ECX,[R10]
        TEST      ECX,$FF000000
        JZ        @3              // complete transparency, proceed to next point
        MOV       EAX,ECX
        SHR       EAX,24
        INC       EAX             // 255:256 range bias
        IMUL      EAX,R9D
        SHR       EAX,8
        JZ        @3              // complete transparency, proceed to next point

  // blend
        PXOR      XMM0,XMM0
        // Force source alpha to $FF so an opaque background stays opaque
        OR        ECX,$FF000000
        MOVD      XMM1,ECX
        SHL       EAX,4
        MOVD      XMM2,[RDX]
        PUNPCKLBW XMM1,XMM0
        PUNPCKLBW XMM2,XMM0
{$IFNDEF FPC}
        ADD       RAX,alpha_ptr
{$ELSE}
        ADD       RAX,[RIP+alpha_ptr]
{$ENDIF}
        PSUBW     XMM1,XMM2
        PMULLW    XMM1,[RAX]
        PSLLW     XMM2,8
{$IFNDEF FPC}
        MOV       RAX,bias_ptr
{$ELSE}
        MOV       RAX,[RIP+bias_ptr] // XXX : Enabling PIC by relative offsetting for x64
{$ENDIF}
        PADDW     XMM2,[RAX]
        PADDW     XMM1,XMM2
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM0
        MOVD      ECX,XMM1

@2:     MOV       [RDX],ECX

@3:     ADD       R10,4
        ADD       RDX,4

  // loop end
        DEC       R8D
        JNZ       @1
@4:

{$ifend}
end;


//------------------------------------------------------------------------------
// BlendLineEx_SSE2_Sanyin
//
// - W  = Round(M * Fa / 255), per pixel
//   Rx = Round((Fx * W + Bx * (255 - W)) / 255), for all 4 channels.
//
// - Processes 4 pixels per iteration.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure BlendLineEx_SSE2_Sanyin(Src, Dst: PColor32; Count: Integer; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        // [M] = M (stack)
        TEST      ECX, ECX
        JLE       @Exit
        CMP       M, 0
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, M
        PSHUFLW   XMM5, XMM5, $00
        PUNPCKLQDQ XMM5, XMM5      // XMM5 <- [M M M M M M M M]
        PXOR      XMM4, XMM4       // XMM4 <- 0

        SUB       ECX, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0

        MOVQ      XMM0, QWORD PTR [EAX + 8]
        MOVQ      XMM1, QWORD PTR [EDX + 8]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX + 8], XMM0

        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      ECX, 2
        JZ        @SinglePixel
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0
        ADD       EAX, 8
        ADD       EDX, 8

@SinglePixel:
        TEST      ECX, 1
        JZ        @Done
        MOVD      XMM0, [EAX]
        MOVD      XMM1, [EDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0

@Done:
@Exit:

{$elseif defined(TARGET_X64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        // R9D = M
        TEST      R8D, R8D
        JLE       @Exit
        TEST      R9D, R9D
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, R9D
        PSHUFLW   XMM5, XMM5, $00
        PUNPCKLQDQ XMM5, XMM5      // XMM5 <- [M M M M M M M M]
        PXOR      XMM4, XMM4       // XMM4 <- 0

        SUB       R8D, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0

        MOVQ      XMM0, QWORD PTR [RCX + 8]
        MOVQ      XMM1, QWORD PTR [RDX + 8]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX + 8], XMM0

        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      R8D, 2
        JZ        @SinglePixel
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0
        ADD       RCX, 8
        ADD       RDX, 8

@SinglePixel:
        TEST      R8D, 1
        JZ        @Done
        MOVD      XMM0, [RCX]
        MOVD      XMM1, [RDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0

@Done:
@Exit:
{$ifend}
end;


//------------------------------------------------------------------------------
// BlendLineEx_SSE41_Sanyin
//
// - SSE4.1 version of BlendLineEx_SSE2_Sanyin.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
procedure BlendLineEx_SSE41_Sanyin(Src, Dst: PColor32; Count: Integer; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        // [M] = M (stack)
        TEST      ECX, ECX
        JLE       @Exit
        CMP       M, 0
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, M
        PSHUFLW   XMM5, XMM5, $00
        PUNPCKLQDQ XMM5, XMM5      // XMM5 <- [M M M M M M M M]

        SUB       ECX, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0

        MOVQ      XMM0, QWORD PTR [EAX + 8]
        MOVQ      XMM1, QWORD PTR [EDX + 8]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX + 8], XMM0

        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      ECX, 2
        JZ        @SinglePixel
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0
        ADD       EAX, 8
        ADD       EDX, 8

@SinglePixel:
        TEST      ECX, 1
        JZ        @Done
        MOVD      XMM0, [EAX]
        MOVD      XMM1, [EDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0

@Done:
@Exit:

{$elseif defined(TARGET_X64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        // R9D = M
        TEST      R8D, R8D
        JLE       @Exit
        TEST      R9D, R9D
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, R9D
        PSHUFLW   XMM5, XMM5, $00
        PUNPCKLQDQ XMM5, XMM5      // XMM5 <- [M M M M M M M M]

        SUB       R8D, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0

        MOVQ      XMM0, QWORD PTR [RCX + 8]
        MOVQ      XMM1, QWORD PTR [RDX + 8]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX + 8], XMM0

        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      R8D, 2
        JZ        @SinglePixel
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0
        ADD       RCX, 8
        ADD       RDX, 8

@SinglePixel:
        TEST      R8D, 1
        JZ        @Done
        MOVD      XMM0, [RCX]
        MOVD      XMM1, [RDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0

@Done:
@Exit:
{$ifend}
end;

//------------------------------------------------------------------------------
// BlendLineEx_SSE41_Sanyin_2
//
// - Same as BlendLineEx_SSE41_Sanyin, but the weight is not rounded to 0..255.
//   It is calculated as a 0..16384 (Q14) value, as in BlendRegEx_SSE41_Sanyin_2:
//   W  = Round(M * Fa * 16384 / 65025), per pixel
//   Rx = Bx + Round((Fx - Bx) * W / 16384), for all 4 channels.
//
// - W is calculated for 4 pixels at once with DIVPS. The result is exact for
//   all values of M * Fa.
//
// - Processes 4 pixels per iteration.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure BlendLineEx_SSE41_Sanyin_2(Src, Dst: PColor32; Count: Integer; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        // [M] = M (stack)
        TEST      ECX, ECX
        JLE       @Exit
        CMP       M, 0
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, M
        PSHUFD    XMM5, XMM5, $00  // XMM5 <- [M M M M] (dwords)

        SUB       ECX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM2, [EAX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        MOVDQA    XMM3, XMM2
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        PUNPCKHDQ XMM3, XMM3       // XMM3 <- W of pixels 2, 3
        PMOVZXBW  XMM0, QWORD PTR [EAX]
        PMOVZXBW  XMM1, QWORD PTR [EDX]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PMOVZXBW  XMM4, QWORD PTR [EAX + 8]
        PMOVZXBW  XMM1, QWORD PTR [EDX + 8]
        POR       XMM4, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM4, XMM1
        PADDW     XMM4, XMM4
        PMULHRSW  XMM4, XMM3
        PADDW     XMM4, XMM1
        PACKUSWB  XMM0, XMM4
        MOVDQU    [EDX], XMM0

        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      ECX, 2
        JZ        @SinglePixel
        MOVQ      XMM2, QWORD PTR [EAX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        PMOVZXBW  XMM0, QWORD PTR [EAX]
        PMOVZXBW  XMM1, QWORD PTR [EDX]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0
        ADD       EAX, 8
        ADD       EDX, 8

@SinglePixel:
        TEST      ECX, 1
        JZ        @Exit
        MOVD      XMM2, [EAX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        MOVD      XMM0, [EAX]
        MOVD      XMM1, [EDX]
        PMOVZXBW  XMM0, XMM0
        PMOVZXBW  XMM1, XMM1
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0

@Exit:

{$elseif defined(TARGET_X64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        // R9D = M
        TEST      R8D, R8D
        JLE       @Exit
        TEST      R9D, R9D
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, R9D
        PSHUFD    XMM5, XMM5, $00  // XMM5 <- [M M M M] (dwords)

        SUB       R8D, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM2, [RCX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        MOVDQA    XMM3, XMM2
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        PUNPCKHDQ XMM3, XMM3       // XMM3 <- W of pixels 2, 3
        PMOVZXBW  XMM0, QWORD PTR [RCX]
        PMOVZXBW  XMM1, QWORD PTR [RDX]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PMOVZXBW  XMM4, QWORD PTR [RCX + 8]
        PMOVZXBW  XMM1, QWORD PTR [RDX + 8]
        POR       XMM4, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM4, XMM1
        PADDW     XMM4, XMM4
        PMULHRSW  XMM4, XMM3
        PADDW     XMM4, XMM1
        PACKUSWB  XMM0, XMM4
        MOVDQU    [RDX], XMM0

        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      R8D, 2
        JZ        @SinglePixel
        MOVQ      XMM2, QWORD PTR [RCX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        PMOVZXBW  XMM0, QWORD PTR [RCX]
        PMOVZXBW  XMM1, QWORD PTR [RDX]
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0
        ADD       RCX, 8
        ADD       RDX, 8

@SinglePixel:
        TEST      R8D, 1
        JZ        @Exit
        MOVD      XMM2, [RCX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        MOVD      XMM0, [RCX]
        MOVD      XMM1, [RDX]
        PMOVZXBW  XMM0, XMM0
        PMOVZXBW  XMM1, XMM1
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0

@Exit:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// BlendLineEx_SSE41_Sanyin_3
//
// - W  = Round(M * Fa * 16384 / 65025), per pixel, without DIVPS
//   Rx = Bx + Round((Fx - Bx) * W / 16384)
//
// - Alpha channel: the source alpha is replaced by 255, so an opaque background
//   stays opaque. BlendLineEx_SSE41_Sanyin_2 and BlendLineEx_SSE2 blend the
//   alpha like a color.
//
// - PMADDUBSW calculates F - B for all channels of 2 pixels at once.
//
// - Blocks of 4 transparent pixels are skipped.
//
// - Processes 4 pixels per iteration.
//
// - 0.4 % of the pixels differ from the exact result (0.6 % with alpha), by at
//   most 1.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure BlendLineEx_SSE41_Sanyin_3(Src, Dst: PColor32; Count: Integer; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        // [M] = M (stack)
        TEST      ECX, ECX
        JLE       @Exit
        CMP       M, 0
        JZ        @Exit
        MOVD      XMM5, M
        PSHUFD    XMM5, XMM5, 0
        SUB       EAX, EDX // Src is read at [Src - Dst + Dst]
        SUB       ECX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [EAX + EDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // ZF: all alphas are 0
        JZ        @Transp

@Blend:
        MOVDQU    XMM1, [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24 // Fa
        PMULLW    XMM2, XMM5 // M * Fa
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED] // W = Round(M * Fa * 16384 / 65025)
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Source alpha channel = 255 (see above)
        MOVDQA    XMM3, XMM2
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED] // W of pixels 0 and 1
        PSHUFB    XMM3, DQWORD PTR [SSE_PSHUFB_WEIGHT_HI_ALIGNED] // W of pixels 2 and 3
        MOVDQA    XMM4, XMM0
        PUNPCKLBW XMM0, XMM1 // [F, B] pairs, pixels 0 and 1
        PUNPCKHBW XMM4, XMM1 // pixels 2 and 3
        PMADDUBSW XMM0, DQWORD PTR [SSE_FE02FE02_ALIGNED] // 2 * (F - B)
        PMADDUBSW XMM4, DQWORD PTR [SSE_FE02FE02_ALIGNED]
        PMULHRSW  XMM0, XMM2 // Round((F - B) * W / 16384)
        PMULHRSW  XMM4, XMM3
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PAND      XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM4
        PADDB     XMM0, XMM1 // + B
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail: // Count and 3 pixels left
        TEST      ECX, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [EAX + EDX]
        MOVQ      XMM1, QWORD PTR [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PMULLW    XMM2, XMM5
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PMADDUBSW XMM0, DQWORD PTR [SSE_FE02FE02_ALIGNED]
        PMULHRSW  XMM0, XMM2
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM0
        PADDB     XMM0, XMM1
        MOVQ      QWORD PTR [EDX], XMM0
        ADD       EDX, 8

@Tail1:
        TEST      ECX, 1
        JZ        @Exit
        MOVD      XMM0, [EAX + EDX]
        MOVD      XMM1, [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PMULLW    XMM2, XMM5
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PMADDUBSW XMM0, DQWORD PTR [SSE_FE02FE02_ALIGNED]
        PMULHRSW  XMM0, XMM2
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM0
        PADDB     XMM0, XMM1
        MOVD      [EDX], XMM0
        JMP       @Exit

@Transp: // All 4 pixels are transparent: keep Dst
        ADD       EDX, 16
        SUB       ECX, 4
        JL        @Tail
        MOVDQU    XMM0, [EAX + EDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Transp
        JMP       @Blend

@Exit:
{$elseif defined(TARGET_x64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        // R9D = M
        TEST      R8D, R8D
        JLE       @Exit
        TEST      R9D, R9D
        JZ        @Exit
        MOVD      XMM5, R9D
        PSHUFD    XMM5, XMM5, 0
        SUB       RCX, RDX // Src is read at [Src - Dst + Dst]
        SUB       R8D, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [RCX + RDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // ZF: all alphas are 0
        JZ        @Transp

@Blend:
        MOVDQU    XMM1, [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24 // Fa
        PMULLW    XMM2, XMM5 // M * Fa
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED] // W = Round(M * Fa * 16384 / 65025)
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Source alpha channel = 255 (see above)
        MOVDQA    XMM3, XMM2
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED] // W of pixels 0 and 1
        PSHUFB    XMM3, DQWORD PTR [SSE_PSHUFB_WEIGHT_HI_ALIGNED] // W of pixels 2 and 3
        MOVDQA    XMM4, XMM0
        PUNPCKLBW XMM0, XMM1 // [F, B] pairs, pixels 0 and 1
        PUNPCKHBW XMM4, XMM1 // pixels 2 and 3
        PMADDUBSW XMM0, DQWORD PTR [SSE_FE02FE02_ALIGNED] // 2 * (F - B)
        PMADDUBSW XMM4, DQWORD PTR [SSE_FE02FE02_ALIGNED]
        PMULHRSW  XMM0, XMM2 // Round((F - B) * W / 16384)
        PMULHRSW  XMM4, XMM3
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PAND      XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM4
        PADDB     XMM0, XMM1 // + B
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail: // Count and 3 pixels left
        TEST      R8D, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [RCX + RDX]
        MOVQ      XMM1, QWORD PTR [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PMULLW    XMM2, XMM5
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PMADDUBSW XMM0, DQWORD PTR [SSE_FE02FE02_ALIGNED]
        PMULHRSW  XMM0, XMM2
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM0
        PADDB     XMM0, XMM1
        MOVQ      QWORD PTR [RDX], XMM0
        ADD       RDX, 8

@Tail1:
        TEST      R8D, 1
        JZ        @Exit
        MOVD      XMM0, [RCX + RDX]
        MOVD      XMM1, [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PMULLW    XMM2, XMM5
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PMADDUBSW XMM0, DQWORD PTR [SSE_FE02FE02_ALIGNED]
        PMULHRSW  XMM0, XMM2
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM0
        PADDB     XMM0, XMM1
        MOVD      [RDX], XMM0
        JMP       @Exit

@Transp: // All 4 pixels are transparent: keep Dst
        ADD       RDX, 16
        SUB       R8D, 4
        JL        @Tail
        MOVDQU    XMM0, [RCX + RDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Transp
        JMP       @Blend

@Exit:
{$ifend}
end;
{$ifend}

//------------------------------------------------------------------------------
// BlendLineEx_SSE41_Float_Sanyin
//
// - Same as BlendLineEx_SSE41_Sanyin, but the weight M * Fa / 65025 is not
//   rounded, so the result is exact, as in BlendRegEx_SSE41_Float_Sanyin:
//   Rx = Bx + Round((Fx - Bx) * M * Fa / 65025), for all 4 channels.
//
// - Processes 4 pixels per iteration.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure BlendLineEx_SSE41_Float_Sanyin(Src, Dst: PColor32; Count: Integer; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        // [M] = M (stack)
        TEST      ECX, ECX
        JLE       @Exit
        CMP       M, 0
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, M
        PSHUFD    XMM5, XMM5, $00  // XMM5 <- [M M M M] (dwords)

        SUB       ECX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM4, [EAX]
        PSRLD     XMM4, 24         // XMM4 <- Fa of each pixel (dwords)
        PMADDWD   XMM4, XMM5       // XMM4 <- T = M * Fa
        CVTDQ2PS  XMM4, XMM4
        PMOVZXBD  XMM0, DWORD PTR [EAX]
        PMOVZXBD  XMM2, DWORD PTR [EDX]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED] // Source alpha channel = 255
        PSUBD     XMM0, XMM2
        CVTDQ2PS  XMM0, XMM0
        PSHUFD    XMM3, XMM4, $00
        MULPS     XMM0, XMM3
        DIVPS     XMM0, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM2
        PMOVZXBD  XMM1, DWORD PTR [EAX + 4]
        PMOVZXBD  XMM2, DWORD PTR [EDX + 4]
        POR       XMM1, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED]
        PSUBD     XMM1, XMM2
        CVTDQ2PS  XMM1, XMM1
        PSHUFD    XMM3, XMM4, $55
        MULPS     XMM1, XMM3
        DIVPS     XMM1, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM1, XMM1
        PADDD     XMM1, XMM2
        PACKUSDW  XMM0, XMM1
        PMOVZXBD  XMM1, DWORD PTR [EAX + 8]
        PMOVZXBD  XMM2, DWORD PTR [EDX + 8]
        POR       XMM1, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED]
        PSUBD     XMM1, XMM2
        CVTDQ2PS  XMM1, XMM1
        PSHUFD    XMM3, XMM4, $AA
        MULPS     XMM1, XMM3
        DIVPS     XMM1, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM1, XMM1
        PADDD     XMM1, XMM2
        PMOVZXBD  XMM2, DWORD PTR [EAX + 12]
        PMOVZXBD  XMM3, DWORD PTR [EDX + 12]
        POR       XMM2, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED]
        PSUBD     XMM2, XMM3
        CVTDQ2PS  XMM2, XMM2
        PSHUFD    XMM4, XMM4, $FF
        MULPS     XMM2, XMM4
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2
        PADDD     XMM2, XMM3
        PACKUSDW  XMM1, XMM2
        PACKUSWB  XMM0, XMM1
        MOVDQU    [EDX], XMM0

        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        ADD       ECX, 4
        JZ        @Exit

@Loop1:
        MOVD      XMM4, [EAX]
        PSRLD     XMM4, 24         // XMM4 <- Fa of each pixel (dwords)
        PMADDWD   XMM4, XMM5       // XMM4 <- T = M * Fa
        CVTDQ2PS  XMM4, XMM4
        PMOVZXBD  XMM0, DWORD PTR [EAX]
        PMOVZXBD  XMM2, DWORD PTR [EDX]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED]
        PSUBD     XMM0, XMM2
        CVTDQ2PS  XMM0, XMM0
        PSHUFD    XMM4, XMM4, $00
        MULPS     XMM0, XMM4
        DIVPS     XMM0, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM2
        PACKUSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0

        ADD       EAX, 4
        ADD       EDX, 4
        DEC       ECX
        JNZ       @Loop1

@Exit:

{$elseif defined(TARGET_X64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        // R9D = M
        TEST      R8D, R8D
        JLE       @Exit
        TEST      R9D, R9D
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, R9D
        PSHUFD    XMM5, XMM5, $00  // XMM5 <- [M M M M] (dwords)

        SUB       R8D, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM4, [RCX]
        PSRLD     XMM4, 24         // XMM4 <- Fa of each pixel (dwords)
        PMADDWD   XMM4, XMM5       // XMM4 <- T = M * Fa
        CVTDQ2PS  XMM4, XMM4
        PMOVZXBD  XMM0, DWORD PTR [RCX]
        PMOVZXBD  XMM2, DWORD PTR [RDX]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED]
        PSUBD     XMM0, XMM2
        CVTDQ2PS  XMM0, XMM0
        PSHUFD    XMM3, XMM4, $00
        MULPS     XMM0, XMM3
        DIVPS     XMM0, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM2
        PMOVZXBD  XMM1, DWORD PTR [RCX + 4]
        PMOVZXBD  XMM2, DWORD PTR [RDX + 4]
        POR       XMM1, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED]
        PSUBD     XMM1, XMM2
        CVTDQ2PS  XMM1, XMM1
        PSHUFD    XMM3, XMM4, $55
        MULPS     XMM1, XMM3
        DIVPS     XMM1, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM1, XMM1
        PADDD     XMM1, XMM2
        PACKUSDW  XMM0, XMM1
        PMOVZXBD  XMM1, DWORD PTR [RCX + 8]
        PMOVZXBD  XMM2, DWORD PTR [RDX + 8]
        POR       XMM1, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED]
        PSUBD     XMM1, XMM2
        CVTDQ2PS  XMM1, XMM1
        PSHUFD    XMM3, XMM4, $AA
        MULPS     XMM1, XMM3
        DIVPS     XMM1, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM1, XMM1
        PADDD     XMM1, XMM2
        PMOVZXBD  XMM2, DWORD PTR [RCX + 12]
        PMOVZXBD  XMM3, DWORD PTR [RDX + 12]
        POR       XMM2, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED]
        PSUBD     XMM2, XMM3
        CVTDQ2PS  XMM2, XMM2
        PSHUFD    XMM4, XMM4, $FF
        MULPS     XMM2, XMM4
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2
        PADDD     XMM2, XMM3
        PACKUSDW  XMM1, XMM2
        PACKUSWB  XMM0, XMM1
        MOVDQU    [RDX], XMM0

        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        ADD       R8D, 4
        JZ        @Exit

@Loop1:
        MOVD      XMM4, [RCX]
        PSRLD     XMM4, 24         // XMM4 <- Fa of each pixel (dwords)
        PMADDWD   XMM4, XMM5       // XMM4 <- T = M * Fa
        CVTDQ2PS  XMM4, XMM4
        PMOVZXBD  XMM0, DWORD PTR [RCX]
        PMOVZXBD  XMM2, DWORD PTR [RDX]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_255_DWORD_ALIGNED]
        PSUBD     XMM0, XMM2
        CVTDQ2PS  XMM0, XMM0
        PSHUFD    XMM4, XMM4, $00
        MULPS     XMM0, XMM4
        DIVPS     XMM0, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM2
        PACKUSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0

        ADD       RCX, 4
        ADD       RDX, 4
        DEC       R8D
        JNZ       @Loop1

@Exit:
{$ifend}
end;
{$ifend}

//------------------------------------------------------------------------------
// BlendLineEx_SSE2_Sanyin_2
//
// - SSE2 version of BlendLineEx_SSE41_Sanyin_2, with the same results.
//
// - PMULHRSW is replaced by PMULHW, as in BlendRegEx_SSE2_Sanyin_2.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure BlendLineEx_SSE2_Sanyin_2(Src, Dst: PColor32; Count: Integer; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        // [M] = M (stack)
        TEST      ECX, ECX
        JLE       @Exit
        CMP       M, 0
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, M
        PSHUFD    XMM5, XMM5, $00  // XMM5 <- [M M M M] (dwords)
        PCMPEQW   XMM4, XMM4       // XMM4 <- -1

        SUB       ECX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM2, [EAX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        MOVDQA    XMM3, XMM2
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        PUNPCKHDQ XMM3, XMM3       // XMM3 <- W of pixels 2, 3
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PUNPCKLBW XMM0, XMM0
        PSRLW     XMM0, 8
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM2
        PSUBW     XMM0, XMM4
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        MOVQ      XMM2, QWORD PTR [EAX + 8]
        MOVQ      XMM1, QWORD PTR [EDX + 8]
        PUNPCKLBW XMM2, XMM2
        PSRLW     XMM2, 8
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8
        POR       XMM2, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM2, XMM1
        PSLLW     XMM2, 3
        PMULHW    XMM2, XMM3
        PSUBW     XMM2, XMM4
        PSRAW     XMM2, 1
        PADDW     XMM2, XMM1
        PACKUSWB  XMM0, XMM2
        MOVDQU    [EDX], XMM0

        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      ECX, 2
        JZ        @SinglePixel
        MOVQ      XMM2, QWORD PTR [EAX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PUNPCKLBW XMM0, XMM0
        PSRLW     XMM0, 8
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM2
        PSUBW     XMM0, XMM4
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0
        ADD       EAX, 8
        ADD       EDX, 8

@SinglePixel:
        TEST      ECX, 1
        JZ        @Exit
        MOVD      XMM2, [EAX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        MOVD      XMM0, [EAX]
        MOVD      XMM1, [EDX]
        PUNPCKLBW XMM0, XMM0
        PSRLW     XMM0, 8
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM2
        PSUBW     XMM0, XMM4
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0

@Exit:

{$elseif defined(TARGET_X64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        // R9D = M
        TEST      R8D, R8D
        JLE       @Exit
        TEST      R9D, R9D
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, R9D
        PSHUFD    XMM5, XMM5, $00  // XMM5 <- [M M M M] (dwords)
        PCMPEQW   XMM4, XMM4       // XMM4 <- -1

        SUB       R8D, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM2, [RCX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        MOVDQA    XMM3, XMM2
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        PUNPCKHDQ XMM3, XMM3       // XMM3 <- W of pixels 2, 3
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PUNPCKLBW XMM0, XMM0
        PSRLW     XMM0, 8
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM2
        PSUBW     XMM0, XMM4
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        MOVQ      XMM2, QWORD PTR [RCX + 8]
        MOVQ      XMM1, QWORD PTR [RDX + 8]
        PUNPCKLBW XMM2, XMM2
        PSRLW     XMM2, 8
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8
        POR       XMM2, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM2, XMM1
        PSLLW     XMM2, 3
        PMULHW    XMM2, XMM3
        PSUBW     XMM2, XMM4
        PSRAW     XMM2, 1
        PADDW     XMM2, XMM1
        PACKUSWB  XMM0, XMM2
        MOVDQU    [RDX], XMM0

        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      R8D, 2
        JZ        @SinglePixel
        MOVQ      XMM2, QWORD PTR [RCX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PUNPCKLBW XMM0, XMM0
        PSRLW     XMM0, 8
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM2
        PSUBW     XMM0, XMM4
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0
        ADD       RCX, 8
        ADD       RDX, 8

@SinglePixel:
        TEST      R8D, 1
        JZ        @Exit
        MOVD      XMM2, [RCX]
        PSRLD     XMM2, 24         // XMM2 <- Fa of each pixel (dwords)
        PMADDWD   XMM2, XMM5       // XMM2 <- M * Fa
        PSLLD     XMM2, 14
        CVTDQ2PS  XMM2, XMM2
        DIVPS     XMM2, DQWORD PTR [SSE_65025f_ALIGNED]
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W = Round(M * Fa * 16384 / 65025)
        PACKSSDW  XMM2, XMM2
        PUNPCKLWD XMM2, XMM2       // XMM2 <- [W0 W0 W1 W1 W2 W2 W3 W3]
        PUNPCKLDQ XMM2, XMM2       // XMM2 <- W of pixels 0, 1
        MOVD      XMM0, [RCX]
        MOVD      XMM1, [RDX]
        PUNPCKLBW XMM0, XMM0
        PSRLW     XMM0, 8
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM2
        PSUBW     XMM0, XMM4
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0

@Exit:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// BlendLineEx_SSE2_Sanyin_3
//
// - SSE2 version of BlendLineEx_SSE41_Sanyin_3, with identical results.
//
// - W  = Round(M * Fa * 16384 / 65025), per pixel, without DIVPS
//   Rx = Bx + Round((Fx - Bx) * W / 16384)
//
// - Alpha channel: the source alpha is replaced by 255, so an opaque background
//   stays opaque. BlendLineEx_SSE2_Sanyin_2 and BlendLineEx_SSE2 blend the
//   alpha like a color.
//
// - Blocks of 4 transparent pixels are skipped. The other 3 alphas are checked
//   only if the first one is 0.
//
// - Processes 4 pixels per iteration.
//
// - 0.4 % of the pixels differ from the exact result (0.6 % with alpha), by at
//   most 1.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure BlendLineEx_SSE2_Sanyin_3(Src, Dst: PColor32; Count: Integer; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        // [M] = M (stack)
        TEST      ECX, ECX
        JLE       @Exit
        CMP       M, 0
        JZ        @Exit
        MOVD      XMM5, M
        PSHUFD    XMM5, XMM5, 0
        SUB       EAX, EDX // Src is read at [Src - Dst + Dst]
        SUB       ECX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [EAX + EDX]
        TEST      DWORD PTR [EAX + EDX + 0], $FF000000 // Alpha of the first pixel
        JZ        @Special

@Blend:
        MOVDQU    XMM1, [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24 // Fa
        PMULLW    XMM2, XMM5 // M * Fa
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED] // W = Round(M * Fa * 16384 / 65025)
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Source alpha channel = 255 (see above)
        MOVDQA    XMM3, XMM2
        PSLLD     XMM3, 16
        POR       XMM2, XMM3 // W in both words of each pixel
        MOVDQA    XMM3, XMM0
        PSRLW     XMM0, 8
        MOVDQA    XMM4, XMM1
        PSRLW     XMM4, 8
        PSUBW     XMM0, XMM4 // F - B: green and alpha
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM4, XMM1
        PAND      XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM4 // F - B: blue and red
        PSLLW     XMM0, 3
        PSLLW     XMM3, 3
        PMULHW    XMM0, XMM2 // (F - B) * W / 8192
        PMULHW    XMM3, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00010001_ALIGNED]
        PADDW     XMM3, DQWORD PTR [SSE_00010001_ALIGNED]
        PSRAW     XMM0, 1 // Round((F - B) * W / 16384)
        PSRAW     XMM3, 1
        PSLLW     XMM0, 8
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        POR       XMM0, XMM3
        PADDB     XMM0, XMM1 // + B
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail: // Count and 3 pixels left
        TEST      ECX, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [EAX + EDX]
        MOVQ      XMM1, QWORD PTR [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PMULLW    XMM2, XMM5
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        MOVDQA    XMM3, XMM2
        PSLLD     XMM3, 16
        POR       XMM2, XMM3
        MOVDQA    XMM3, XMM0
        PSRLW     XMM0, 8
        MOVDQA    XMM4, XMM1
        PSRLW     XMM4, 8
        PSUBW     XMM0, XMM4
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM4, XMM1
        PAND      XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM4
        PSLLW     XMM0, 3
        PSLLW     XMM3, 3
        PMULHW    XMM0, XMM2
        PMULHW    XMM3, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00010001_ALIGNED]
        PADDW     XMM3, DQWORD PTR [SSE_00010001_ALIGNED]
        PSRAW     XMM0, 1
        PSRAW     XMM3, 1
        PSLLW     XMM0, 8
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        POR       XMM0, XMM3
        PADDB     XMM0, XMM1
        MOVQ      QWORD PTR [EDX], XMM0
        ADD       EDX, 8

@Tail1:
        TEST      ECX, 1
        JZ        @Exit
        MOVD      XMM0, [EAX + EDX]
        MOVD      XMM1, [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PMULLW    XMM2, XMM5
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        MOVDQA    XMM3, XMM2
        PSLLD     XMM3, 16
        POR       XMM2, XMM3
        MOVDQA    XMM3, XMM0
        PSRLW     XMM0, 8
        MOVDQA    XMM4, XMM1
        PSRLW     XMM4, 8
        PSUBW     XMM0, XMM4
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM4, XMM1
        PAND      XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM4
        PSLLW     XMM0, 3
        PSLLW     XMM3, 3
        PMULHW    XMM0, XMM2
        PMULHW    XMM3, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00010001_ALIGNED]
        PADDW     XMM3, DQWORD PTR [SSE_00010001_ALIGNED]
        PSRAW     XMM0, 1
        PSRAW     XMM3, 1
        PSLLW     XMM0, 8
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        POR       XMM0, XMM3
        PADDB     XMM0, XMM1
        MOVD      [EDX], XMM0
        JMP       @Exit

@Special: // First pixel is transparent: check the other 3
        TEST      DWORD PTR [EAX + EDX + 4], $FF000000
        JNZ       @Blend
        TEST      DWORD PTR [EAX + EDX + 8], $FF000000
        JNZ       @Blend
        TEST      DWORD PTR [EAX + EDX + 12], $FF000000
        JNZ       @Blend
        ADD       EDX, 16
        SUB       ECX, 4
        JL        @Tail
        MOVDQU    XMM0, [EAX + EDX]
        TEST      DWORD PTR [EAX + EDX + 0], $FF000000
        JZ        @Special
        JMP       @Blend

@Exit:
{$elseif defined(TARGET_x64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        // R9D = M
        TEST      R8D, R8D
        JLE       @Exit
        TEST      R9D, R9D
        JZ        @Exit
        MOVD      XMM5, R9D
        PSHUFD    XMM5, XMM5, 0
        SUB       RCX, RDX // Src is read at [Src - Dst + Dst]
        SUB       R8D, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [RCX + RDX]
        TEST      DWORD PTR [RCX + RDX + 0], $FF000000 // Alpha of the first pixel
        JZ        @Special

@Blend:
        MOVDQU    XMM1, [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24 // Fa
        PMULLW    XMM2, XMM5 // M * Fa
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED] // W = Round(M * Fa * 16384 / 65025)
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Source alpha channel = 255 (see above)
        MOVDQA    XMM3, XMM2
        PSLLD     XMM3, 16
        POR       XMM2, XMM3 // W in both words of each pixel
        MOVDQA    XMM3, XMM0
        PSRLW     XMM0, 8
        MOVDQA    XMM4, XMM1
        PSRLW     XMM4, 8
        PSUBW     XMM0, XMM4 // F - B: green and alpha
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM4, XMM1
        PAND      XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM4 // F - B: blue and red
        PSLLW     XMM0, 3
        PSLLW     XMM3, 3
        PMULHW    XMM0, XMM2 // (F - B) * W / 8192
        PMULHW    XMM3, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00010001_ALIGNED]
        PADDW     XMM3, DQWORD PTR [SSE_00010001_ALIGNED]
        PSRAW     XMM0, 1 // Round((F - B) * W / 16384)
        PSRAW     XMM3, 1
        PSLLW     XMM0, 8
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        POR       XMM0, XMM3
        PADDB     XMM0, XMM1 // + B
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail: // Count and 3 pixels left
        TEST      R8D, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [RCX + RDX]
        MOVQ      XMM1, QWORD PTR [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PMULLW    XMM2, XMM5
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        MOVDQA    XMM3, XMM2
        PSLLD     XMM3, 16
        POR       XMM2, XMM3
        MOVDQA    XMM3, XMM0
        PSRLW     XMM0, 8
        MOVDQA    XMM4, XMM1
        PSRLW     XMM4, 8
        PSUBW     XMM0, XMM4
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM4, XMM1
        PAND      XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM4
        PSLLW     XMM0, 3
        PSLLW     XMM3, 3
        PMULHW    XMM0, XMM2
        PMULHW    XMM3, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00010001_ALIGNED]
        PADDW     XMM3, DQWORD PTR [SSE_00010001_ALIGNED]
        PSRAW     XMM0, 1
        PSRAW     XMM3, 1
        PSLLW     XMM0, 8
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        POR       XMM0, XMM3
        PADDB     XMM0, XMM1
        MOVQ      QWORD PTR [RDX], XMM0
        ADD       RDX, 8

@Tail1:
        TEST      R8D, 1
        JZ        @Exit
        MOVD      XMM0, [RCX + RDX]
        MOVD      XMM1, [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PMULLW    XMM2, XMM5
        PMULHUW   XMM2, DQWORD PTR [SSE_81018101_ALIGNED]
        PAVGW     XMM2, DQWORD PTR [SSE_00000000_ALIGNED]
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        MOVDQA    XMM3, XMM2
        PSLLD     XMM3, 16
        POR       XMM2, XMM3
        MOVDQA    XMM3, XMM0
        PSRLW     XMM0, 8
        MOVDQA    XMM4, XMM1
        PSRLW     XMM4, 8
        PSUBW     XMM0, XMM4
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM4, XMM1
        PAND      XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM4
        PSLLW     XMM0, 3
        PSLLW     XMM3, 3
        PMULHW    XMM0, XMM2
        PMULHW    XMM3, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00010001_ALIGNED]
        PADDW     XMM3, DQWORD PTR [SSE_00010001_ALIGNED]
        PSRAW     XMM0, 1
        PSRAW     XMM3, 1
        PSLLW     XMM0, 8
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        POR       XMM0, XMM3
        PADDB     XMM0, XMM1
        MOVD      [RDX], XMM0
        JMP       @Exit

@Special: // First pixel is transparent: check the other 3
        TEST      DWORD PTR [RCX + RDX + 4], $FF000000
        JNZ       @Blend
        TEST      DWORD PTR [RCX + RDX + 8], $FF000000
        JNZ       @Blend
        TEST      DWORD PTR [RCX + RDX + 12], $FF000000
        JNZ       @Blend
        ADD       RDX, 16
        SUB       R8D, 4
        JL        @Tail
        MOVDQU    XMM0, [RCX + RDX]
        TEST      DWORD PTR [RCX + RDX + 0], $FF000000
        JZ        @Special
        JMP       @Blend

@Exit:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// BlendLineEx_SSE2_Sanyin_SkipTransp
//
// - Same as BlendLineEx_SSE2_Sanyin, but skips each block of 4 pixels whose
//   source pixels are all fully transparent (alpha = 0). Dst stays unchanged
//   there. Uses PAND/PCMPEQD/PMOVMSKB for the test.
//
// - Faster on lines with transparent pixels, slightly slower on lines
//   without them.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
procedure BlendLineEx_SSE2_Sanyin_SkipTransp(Src, Dst: PColor32; Count: Integer; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        // [M] = M (stack)
        TEST      ECX, ECX
        JLE       @Exit
        CMP       M, 0
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, M
        PSHUFLW   XMM5, XMM5, $00
        PUNPCKLQDQ XMM5, XMM5      // XMM5 <- [M M M M M M M M]
        PXOR      XMM4, XMM4       // XMM4 <- 0
        PUSH      EBX

        SUB       ECX, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [EAX]
        PAND      XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PCMPEQD   XMM0, XMM4
        PMOVMSKB  EBX, XMM0
        CMP       EBX, $FFFF
        JE        @Next4           // All 4 source pixels transparent - skip
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0

        MOVQ      XMM0, QWORD PTR [EAX + 8]
        MOVQ      XMM1, QWORD PTR [EDX + 8]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX + 8], XMM0

@Next4:
        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      ECX, 2
        JZ        @SinglePixel
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0
        ADD       EAX, 8
        ADD       EDX, 8

@SinglePixel:
        TEST      ECX, 1
        JZ        @Done
        MOVD      XMM0, [EAX]
        MOVD      XMM1, [EDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0

@Done:
        POP       EBX
@Exit:

{$elseif defined(TARGET_X64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        // R9D = M
        TEST      R8D, R8D
        JLE       @Exit
        TEST      R9D, R9D
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, R9D
        PSHUFLW   XMM5, XMM5, $00
        PUNPCKLQDQ XMM5, XMM5      // XMM5 <- [M M M M M M M M]
        PXOR      XMM4, XMM4       // XMM4 <- 0

        SUB       R8D, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [RCX]
        PAND      XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PCMPEQD   XMM0, XMM4
        PMOVMSKB  R10D, XMM0
        CMP       R10D, $FFFF
        JE        @Next4           // All 4 source pixels transparent - skip
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0

        MOVQ      XMM0, QWORD PTR [RCX + 8]
        MOVQ      XMM1, QWORD PTR [RDX + 8]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX + 8], XMM0

@Next4:
        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      R8D, 2
        JZ        @SinglePixel
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0
        ADD       RCX, 8
        ADD       RDX, 8

@SinglePixel:
        TEST      R8D, 1
        JZ        @Done
        MOVD      XMM0, [RCX]
        MOVD      XMM1, [RDX]
        PUNPCKLBW XMM0, XMM4       // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM4       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0

@Done:
@Exit:
{$ifend}
end;


//------------------------------------------------------------------------------
// BlendLineEx_SSE41_Sanyin_SkipTransp
//
// - Same as BlendLineEx_SSE41_Sanyin, but skips each block of 4 pixels whose
//   source pixels are all fully transparent (alpha = 0). Dst stays unchanged
//   there. Uses PTEST for the test.
//
// - Faster on lines with transparent pixels, slightly slower on lines
//   without them.
//
// - FPC is not supported.
//
// - The source alpha channel is treated as 255, so an opaque background stays opaque.
//------------------------------------------------------------------------------
procedure BlendLineEx_SSE41_Sanyin_SkipTransp(Src, Dst: PColor32; Count: Integer; M: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        // [M] = M (stack)

        TEST      ECX, ECX
        JLE       @Exit            // Count <= 0: nothing to do
        CMP       M, 0
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, M
        PSHUFLW   XMM5, XMM5, $00
        PUNPCKLQDQ XMM5, XMM5      // XMM5 <- [M M M M M M M M]

        SUB       ECX, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [EAX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Next4           // All 4 source pixels transparent: skip
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // Source alpha channel = 255
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0

        MOVQ      XMM0, QWORD PTR [EAX + 8]
        MOVQ      XMM1, QWORD PTR [EDX + 8]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX + 8], XMM0

@Next4:
        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      ECX, 2
        JZ        @SinglePixel
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0
        ADD       EAX, 8
        ADD       EDX, 8

@SinglePixel:
        TEST      ECX, 1
        JZ        @Done
        MOVD      XMM0, [EAX]
        MOVD      XMM1, [EDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0

@Done:
@Exit:

{$elseif defined(TARGET_X64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        // R9D = M

        TEST      R8D, R8D
        JLE       @Exit            // Count <= 0: nothing to do
        TEST      R9D, R9D
        JZ        @Exit            // M = 0: nothing to do
        MOVD      XMM5, R9D
        PSHUFLW   XMM5, XMM5, $00
        PUNPCKLQDQ XMM5, XMM5      // XMM5 <- [M M M M M M M M]

        SUB       R8D, 4
        JGE       @Loop4
        JMP       @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [RCX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Next4           // All 4 source pixels transparent: skip
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0

        MOVQ      XMM0, QWORD PTR [RCX + 8]
        MOVQ      XMM1, QWORD PTR [RDX + 8]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX + 8], XMM0

@Next4:
        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:  // 0..3 remaining pixels
        TEST      R8D, 2
        JZ        @SinglePixel
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa of each pixel
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0
        ADD       RCX, 8
        ADD       RDX, 8

@SinglePixel:
        TEST      R8D, 1
        JZ        @Done
        MOVD      XMM0, [RCX]
        MOVD      XMM1, [RDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PMULLW    XMM2, XMM5
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED] // XMM2 <- W = Round(M * Fa / 255)
        MOVDQA    XMM3, XMM1
        PSLLW     XMM3, 8
        PSUBW     XMM3, XMM1
        PADDW     XMM3, DQWORD PTR [SSE_00800080_ALIGNED] // XMM3 <- B * 255 + 128
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PADDW     XMM0, XMM3
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0

@Done:
@Exit:
{$ifend}
end;
{$ifend}

//------------------------------------------------------------------------------
//
//      Combine
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// CombineReg
//------------------------------------------------------------------------------
function CombineReg_SSE2(X, Y: TColor32; W: Cardinal): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}

  // EAX - Color X
  // EDX - Color Y
  // ECX - Weight of X [0..255]
  // Result := W * (X - Y) + Y

        MOVD      XMM1,EAX
        PXOR      XMM0,XMM0
        SHL       ECX,4

        MOVD      XMM2,EDX
        PUNPCKLBW XMM1,XMM0
        PUNPCKLBW XMM2,XMM0

        ADD       ECX,alpha_ptr

        PSUBW     XMM1,XMM2
        PMULLW    XMM1,[ECX]
        PSLLW     XMM2,8

        MOV       ECX,bias_ptr

        PADDW     XMM2,[ECX]
        PADDW     XMM1,XMM2
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM0
        MOVD      EAX,XMM1

{$elseif defined(TARGET_x64)}

  // ECX - Color X
  // EDX - Color Y
  // R8D - Weight of X [0..255]
  // Result := W * (X - Y) + Y

        MOVD      XMM1,ECX
        PXOR      XMM0,XMM0
        SHL       R8D,4

        MOVD      XMM2,EDX
        PUNPCKLBW XMM1,XMM0
        PUNPCKLBW XMM2,XMM0

{$IFNDEF FPC}
        ADD       R8,alpha_ptr
{$ELSE}
        ADD       R8,[RIP+alpha_ptr]
{$ENDIF}

        PSUBW     XMM1,XMM2
        PMULLW    XMM1,[R8]
        PSLLW     XMM2,8

{$IFNDEF FPC}
        MOV       R8,bias_ptr
{$ELSE}
        MOV       R8,[RIP+bias_ptr]
{$ENDIF}

        PADDW     XMM2,[R8]
        PADDW     XMM1,XMM2
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM0
        MOVD      EAX,XMM1

{$ifend}
end;


//------------------------------------------------------------------------------
// CombineMem
//------------------------------------------------------------------------------

procedure CombineMem_SSE2_Table(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
(*
Contributed by: Christian-W. Budde

TestCombineMem:
Errors: 39.082 = 29,8 % (Limit: -1)
Differences: 92.042
Average difference: -0,29
Max difference: 1 (Limit: 1)
*)
asm
  //
  // Result := W * (X - Y) + Y
  //
  // Approximates (x div 255) as ((x + 128) div 256)
  //

{$if defined(TARGET_x86)}

  // EAX        Color X
  // [EDX]      Color Y
  // ECX        Weight of X [0..255]

        // Return ColorY if weight=0
        JCXZ      @exit

        // Return ColorX if weight=255
        CMP       ECX, $FF
        JZ        @return_x

        // Load ColorX and ColorY
        MOVD      XMM1, EAX                     // XMM1 <- ColorX       (Fa Fr Fg Fb)
        MOVD      XMM2, [EDX]                   // XMM2 <- ColorY       (Ba Br Bg Bb)

        // Create a Zero for use in unpack
        PXOR      XMM0, XMM0                    // XMM0 <- 0

        SHL       ECX, 4                        // ECX <- Offset into AlphaTable

        // Unpack the ColorX and ColorY WORDs into DWORDs
        PUNPCKLBW XMM1, XMM0                    // XMM1.high <- 0       (00 Fa 00 Fr 00 Fg 00 Fb)
        PUNPCKLBW XMM2, XMM0                    // XMM2.high <- 0       (00 Ba 00 Br 00 Bg 00 Bb)

        ADD       ECX, alpha_ptr                // ECX <- &AlphaTable[Weight]

        // Lerp: Result = (Weight * (ColorX - ColorY) + 256 * ColorY) / 256
        PSUBW     XMM1, XMM2                    // XMM1 <- ColorX - ColorY
        PMULLW    XMM1, [ECX]                   // XMM1 <- (ColorX - ColorY) * AlphaTable[Weight]

        PSLLW     XMM2, 8                       // XMM2 <- ColorY * 256
        MOV       ECX, bias_ptr                 // ECX <- AlphaTable[128] (= $00800080 = 0.5)
        PADDW     XMM2, [ECX]                   // XMM2 <- (ColorY * 256) + 128

        PADDW     XMM1, XMM2                    // XMM1 <- (ColorX - ColorY) * Weight + ColorY
        PSRLW     XMM1, 8                       // XMM1 <- XMM1 div 256

        // Pack result back from word to byte components
        PACKUSWB  XMM1, XMM0                    // XMM1 <- XMM1.low     (Ra Rr Rg Rb)
        MOVD      [EDX], XMM1                   // ColorY <- XMM1

@exit:
        RET

@return_x:
        MOV       [EDX], EAX                    // ColorY <- ColorX

{$elseif defined(TARGET_x64)}

  // ECX - Color X
  // [RDX] - Color Y
  // R8D - Weight of X [0..255]

        TEST      R8D,R8D            // Set flags for R8
        JZ        @1                 // W = 0 ?  => Result := EDX
        CMP       R8D,$FF
        JZ        @2

        MOVD      XMM1,ECX
        PXOR      XMM0,XMM0

        SHL       R8D,4

        MOVD      XMM2,[RDX]
        PUNPCKLBW XMM1,XMM0
        PUNPCKLBW XMM2,XMM0

{$IFNDEF FPC}
        ADD       R8,alpha_ptr
{$ELSE}
        ADD       R8,[RIP+alpha_ptr]
{$ENDIF}

        PSUBW     XMM1,XMM2
        PMULLW    XMM1,[R8]
        PSLLW     XMM2,8

{$IFNDEF FPC}
        MOV       RAX,bias_ptr
{$ELSE}
        MOV       RAX,[RIP+bias_ptr] // XXX : Enabling PIC by relative offsetting for x64
{$ENDIF}

        PADDW     XMM2,[RAX]
        PADDW     XMM1,XMM2
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM0
        MOVD      [RDX],XMM1

@1:     RET

@2:     MOV       [RDX],ECX

{$ifend}
end;

//------------------------------------------------------------------------------

procedure CombineMem_SSE2_128(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
(*
Contributed by: Anders Melander

Basically the same as CombineMem_SSE2_Table but uses immediate loads instead of tables.

TestCombineMem:
Errors: 39.082 = 29,8 % (Limit: -1)
Differences: 92.042
Average difference: -0,29
Max difference: 1 (Limit: 1)
*)
asm
  //
  // Result := W * (X - Y) + Y
  //
  // Approximates (x div 255) as ((x + 128) div 256)
  //

{$if defined(TARGET_x86)}

  // EAX        Color X (Foreground)
  // [EDX]      Color Y (Background)
  // ECX        Weight of X [0..255]

        // Return ColorY if weight=0
        JCXZ      @exit

        // Return ColorX if weight=255
        CMP       ECX, $FF
        JZ        @return_x
{$elseif defined(TARGET_x64)}
  // ECX        Color X (Foreground)
  // [RDX]      Color Y (Background)
  // R8D        Weight of X [0..255]

        // Return ColorY if weight=0
        TEST      R8D, R8D
        JZ        @exit

        // Return ColorX if weight=255
        CMP       ECX, $FF
        JZ        @return_x
{$ifend}

        // Load ColorX and ColorY
{$if defined(TARGET_x86)}
        MOVD      XMM1, EAX                     // XMM1 <- ColorX       (Fa Fr Fg Fb)
        MOVD      XMM2, [EDX]                   // XMM2 <- ColorY       (Ba Br Bg Bb)
{$elseif defined(TARGET_x64)}
        MOVD      XMM1, ECX                     // XMM1 <- ColorX       (Fa Fr Fg Fb)
        MOVD      XMM2, [RDX]                   // XMM2 <- ColorY       (Ba Br Bg Bb)
{$ifend}

        // Duplicate weight into 4 words
{$if defined(TARGET_x86)}
        MOVD      XMM3, ECX                     // XMM3 <- Weight       (00 00 00 00 00 00 00 WW)
{$elseif defined(TARGET_x64)}
        MOVD      XMM3, R8D                     // XMM3 <- Weight       (00 00 00 00 00 00 00 WW)
{$ifend}
        PSHUFLW   XMM3, XMM3, 0                 //                      (00 WW 00 WW 00 WW 00 WW)

        // Duplicate 128 into 4 words for saturated biasing
        MOV       ECX, 128
        MOVD      XMM4, ECX                     // XMM4 <- 0            (00 00 00 00 00 00 00 80)
        PSHUFLW   XMM4, XMM4, 0                 //                      (00 80 00 80 00 80 00 80)

        // Create a Zero for use in unpack
        PXOR      XMM0, XMM0                    // XMM0 <- 0

        // Unpack the ColorX and ColorY byte components into words
        PUNPCKLBW XMM1, XMM0                    // XMM1.high <- 0       (00 Fa 00 Fr 00 Fg 00 Fb)
        PUNPCKLBW XMM2, XMM0                    // XMM2.high <- 0       (00 Ba 00 Br 00 Bg 00 Bb)

        // Save a copy of ColorY*256
        MOVQ      XMM0, XMM2
        PSLLW     XMM0, 8                       // XMM0 <-              (Ba 00 Br 00 Bg 00 Bb 00)

        // Lerp: Result = (weight * (ColorX - ColorY) + 256 * ColorY) / 256
        PSUBW     XMM1, XMM2                    // XMM1 <- ColorX - ColorY
        PMULLW    XMM1, XMM3                    // XMM1 <- Weight * (ColorX - ColorY)
        PADDW     XMM1, XMM0                    // XMM1 <- Weight * (ColorX - ColorY) + 256 * ColorY
        // Add 255:256 correction bias
        PADDW     XMM1, XMM4                    // XMM1 <- Weight * (ColorX - ColorY) + 256 * ColorY + 128
        PSRLW     XMM1, 8                       // XMM1 <- (Weight * (ColorX - ColorY) + 256 * ColorY) div 256

        // Pack result back from word to byte components
        PACKUSWB  XMM1, XMM1                    // XMM1 <- XMM1.low     (Ra Rr Rg Rb)
{$if defined(TARGET_x86)}
        MOVD      [EDX], XMM1                   // ColorY <- XMM1
{$elseif defined(TARGET_x64)}
        MOVD      [RDX], XMM1                   // ColorY <- XMM1
{$ifend}

@exit:
        RET

@return_x:
{$if defined(TARGET_x86)}
        MOV       [EDX], EAX                    // ColorY <- ColorX
{$elseif defined(TARGET_x64)}
        MOV       [RDX], ECX                    // ColorY <- ColorX
{$ifend}
end;

//------------------------------------------------------------------------------

procedure CombineMem_SSE41_8081(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
(*
Contributed by: Anders Melander

Based on CombineMem_SSE41_Kadaif but uses immediate loads instead of tables.
Also uses a slight different bias value.
Also slower :-(

TestCombineMem:
Errors: 20 = 0,0 % (Limit: -1)
Differences: 38
Average difference: -0,05
Max difference: 1 (Limit: 1)
*)
asm
  //
  // Result := W * (X - Y) + Y
  //
  // Approximates Round(x / 255) as (((x + $7F) * $8081) shr 23) = ((x * $8081 + Bias) shr 23)
  //

{$if defined(TARGET_x86)}

  // EAX        Color X (Foreground)
  // [EDX]      Color Y (Background)
  // ECX        Weight of X [0..255]

        // Return ColorY if weight=0
        JCXZ      @exit

        // Return ColorX if weight=255
        CMP       ECX, $FF
        JZ        @return_x
{$elseif defined(TARGET_x64)}
  // ECX        Color X (Foreground)
  // [RDX]      Color Y (Background)
  // R8D        Weight of X [0..255]

        // Return ColorY if weight=0
        TEST      R8D, R8D
        JZ        @exit

        // Return ColorX if weight=255
        CMP       R8D, $FF
        JZ        @return_x
{$ifend}

        // Load ColorX and ColorY
{$if defined(TARGET_x86)}
        MOVD      XMM1, EAX                     // XMM1 <- ColorX       (Fa Fr Fg Fb)
        MOVD      XMM2, [EDX]                   // XMM2 <- ColorY       (Ba Br Bg Bb)
{$elseif defined(TARGET_x64)}
        MOVD      XMM1, ECX                     // XMM1 <- ColorX       (Fa Fr Fg Fb)
        MOVD      XMM2, [RDX]                   // XMM2 <- ColorY       (Ba Br Bg Bb)
{$ifend}

        // Duplicate weight*$8081 into 4 dwords
{$if defined(TARGET_x86)}
        IMUL      ECX, ECX, $8081
{$elseif defined(TARGET_x64)}
        IMUL      ECX, R8D, $8081
{$ifend}
        MOVD      XMM3, ECX                     // XMM3 <- Weight * $8081
        PSHUFD    XMM3, XMM3, 0                 // XMM3[0..3] <- XMM3[0][0..3]

        // Unpack the ColorX and ColorY byte components into dwords
        // PMOVZXBD is SSE4.1
        PMOVZXBD  XMM1, XMM1                    // XMM1[0..3] <- ColorX[0][0..3]
        PMOVZXBD  XMM0, XMM2                    // XMM0[0..3] <- ColorY[0][0..3]


        //
        // Lerp: Result = (weight * (ColorX - ColorY) + ColorY)
        //              = (($8081 * weight * (ColorX - ColorY)) shr 23 + ColorY)
        //
        PSUBD     XMM1, XMM0                    // XMM1 <- ColorX - ColorY
        PMULLD    XMM1, XMM3                    // XMM1 <- (ColorX - ColorY) * Weight * $8081

        // Duplicate bias (~$7F*$8081) into 4 dwords
        MOV       ECX, $003FFF0F
        MOVD      XMM3, ECX                     // XMM3 <- Bias
        PSHUFD    XMM3, XMM3, 0                 // XMM3[0..3] <- XMM3[0][0..3]
        // Add bias
        PADDD     XMM1, XMM3                    // XMM2 <- (ColorX - ColorY) * Weight * $8081 + Bias
        // Reduce 32-bits to 9-bits
        PSRLD     XMM1, 23                      // XMM2 <- ((ColorX - ColorY) * Weight * $8081 + Bias) shr 23

        // PACKUSDW is SSE4.1
        // Convert from dwords to words
        PACKUSDW  XMM1, XMM0                    // XMM1[0..1][0..1] <- XMM1[0..3]
        // Convert from words.lo to bytes
        PSLLW     XMM1, 8                       // Get rid of the high byte
        PSRLW     XMM1, 8
        PACKUSWB  XMM1, XMM0                    // XMM1[0][0..3] <- XMM1[0..1][0..1]

        // Result := Value + ColorY
        PADDB     XMM1, XMM2                    // XMM0 <- XMM2 + ColorY
{$if defined(TARGET_x86)}
        MOVD      [EDX], XMM1                   // ColorY <- XMM1
{$elseif defined(TARGET_x64)}
        MOVD      [RDX], XMM1                   // ColorY <- XMM1
{$ifend}

@exit:
        RET

@return_x:
{$if defined(TARGET_x86)}
        MOV       [EDX], EAX                    // ColorY <- ColorX
{$elseif defined(TARGET_x64)}
        MOV       [RDX], ECX                    // ColorY <- ColorX
{$ifend}
end;

//------------------------------------------------------------------------------

procedure CombineMem_SSE41_Kadaif(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
(*
Contributed by: Kadaif

TestCombineMem:
Errors: 16 = 0,0 % (Limit: -1)
Differences: 30
Average difference: 0,20
Max difference: 1 (Limit: 1)
*)
asm
  //
  // Result := W * (X - Y) + Y
  //
  // Approximates Round(x / 255) as ((x * $8081 + Bias) shr 23)
  //

{$if defined(TARGET_x86)}
  // EAX        Color X (Foreground)
  // [EDX]      Color Y (Background)
  // ECX        Weight of X [0..255]

        // Return ColorY if weight=0
        JCXZ      @exit

        // Return ColorX if weight=255
        CMP       ECX, $FF
        JZ        @return_x
{$elseif defined(TARGET_x64)}
  // ECX        Color X (Foreground)
  // [RDX]      Color Y (Background)
  // R8D        Weight of X [0..255]

        // Return ColorY if weight=0
        TEST      R8D, R8D
        JZ        @exit

        // Return ColorX if weight=255
        CMP       R8D, $FF
        JZ        @return_x
{$ifend}

        // Load ColorX and ColorY
{$if defined(TARGET_x86)}
        MOVD      XMM0, EAX                     // XMM0 <- ColorX       (Fa Fr Fg Fb)
        MOVD      XMM1, [EDX]                   // XMM1 <- ColorY       (Ba Br Bg Bb)
{$elseif defined(TARGET_x64)}
        MOVD      XMM0, ECX                     // XMM0 <- ColorX       (Fa Fr Fg Fb)
        MOVD      XMM1, [RDX]                   // XMM1 <- ColorY       (Ba Br Bg Bb)
{$ifend}

        // Weight = Weight * $8081
{$if defined(TARGET_x86)}
        IMUL      ECX, ECX, $8081
{$elseif defined(TARGET_x64)}
        IMUL      ECX, R8D, $8081
{$ifend}

        // Convert from bytes to integers
        // PMOVZXBD is SSE4.1
        PMOVZXBD  XMM2, XMM1                    // XMM2[0..3] <- ColorY[0][0..3]
        PMOVZXBD  XMM0, XMM0                    // XMM0[0..3] <- ColorX[0][0..3]

        //
        // Lerp: Result = (weight * (ColorX - ColorY) + ColorY)
        //              = (($8081 * weight * (ColorX - ColorY)) shr 23 + ColorY)
        //
        PSUBD     XMM0, XMM2                    // XMM0 <- ColorX - ColorY

        MOVD      XMM2, ECX                     // XMM2 <- Weight * $8081
        PSHUFD    XMM2, XMM2, 0                 // XMM2[0..3] <- XMM2[0][0..3]

        PMULLD    XMM2, XMM0                    // XMM2 <- (ColorX - ColorY) * Weight * $8081

        // Add bias (~$7F*$8081)
{$if (not defined(FPC)) or (not defined(TARGET_X64))}
        PADDD     XMM2, DQWORD PTR [SSE_003FFF7F_ALIGNED] // XMM2 <- ((ColorX - ColorY) * Weight * $8081) + Bias
{$else}
        PADDD     XMM2, DQWORD PTR [rip+SSE_003FFF7F_ALIGNED]
{$ifend}

        // Reduce 32-bits to 9-bits
        PSRLD     XMM2, 23                      // XMM2 <- (((ColorX - ColorY) * Weight * $8081) + Bias) shr 23

        // Convert from dwords to bytes with truncation (losing the sign in the 9th bit)
{$if (not defined(FPC)) or (not defined(TARGET_X64))}
        PSHUFB    XMM2, DQWORD PTR [SSE_0C080400_ALIGNED] // XMM2[0] <- XMM4[0..3][0]
{$else}
        PSHUFB    XMM2, DQWORD PTR [rip+SSE_0C080400_ALIGNED]
{$ifend}

        // Result := Value + ColorY
        PADDB     XMM2, XMM1                    // XMM2 <- XMM2 + ColorY
{$if defined(TARGET_x86)}
        MOVD      [EDX], XMM2                   // ColorY <- XMM2
{$elseif defined(TARGET_x64)}
        MOVD      [RDX], XMM2                   // ColorY <- XMM2
{$ifend}

@exit:
        RET

@return_x:
{$if defined(TARGET_x86)}
        MOV       [EDX], EAX                    // ColorY <- ColorX
{$elseif defined(TARGET_x64)}
        MOV       [RDX], ECX                    // ColorY <- ColorX
{$ifend}
end;


//------------------------------------------------------------------------------
// CombineLine
//------------------------------------------------------------------------------
procedure CombineLine_SSE2(Src, Dst: PColor32; Count: Integer; W: Cardinal); {$IFDEF FPC} assembler; {$IFDEF TARGET_X64}nostackframe;{$ENDIF} {$ENDIF}
asm
{$if defined(TARGET_x86)}

  // EAX <- Src
  // EDX <- Dst
  // ECX <- Count

  // Result := W * (X - Y) + Y

        TEST      ECX,ECX
        JZ        @3

        PUSH      EBX
        MOV       EBX,W

        TEST      EBX,EBX
        JZ        @2

        CMP       EBX,$FF
        JZ        @4

        SHL       EBX,4
        ADD       EBX,alpha_ptr
        MOVQ      XMM3,[EBX]
        MOV       EBX,bias_ptr
        MOVQ      XMM4,[EBX]
        PXOR      XMM0,XMM0

@1:     MOVD      XMM1,[EAX]
        MOVD      XMM2,[EDX]
        PUNPCKLBW XMM1,XMM0
        PUNPCKLBW XMM2,XMM0

        PSUBW     XMM1,XMM2
        PMULLW    XMM1,XMM3
        PSLLW     XMM2,8

        PADDW     XMM2,XMM4
        PADDW     XMM1,XMM2
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM0
        MOVD      [EDX],XMM1

        ADD       EAX,4
        ADD       EDX,4

        DEC       ECX
        JNZ       @1

@2:     POP       EBX
        POP       EBP

@3:     RET       $0004

@4:     SHL       ECX,2
        CALL      Move
        POP       EBX

{$elseif defined(TARGET_x64)}

  // ECX <- Src
  // EDX <- Dst
  // R8D <- Count

  // Result := W * (X - Y) + Y

        TEST      R8D,R8D
        JZ        @2

        TEST      R9D,R9D
        JZ        @2

        CMP       R9D,$FF
        JZ        @3

        SHL       R9D,4
{$IFNDEF FPC}
        ADD       R9,alpha_ptr
{$ELSE}
        ADD       R9,[RIP+alpha_ptr]
{$ENDIF}
        MOVQ      XMM3,[R9]
{$IFNDEF FPC}
        MOV       R9,bias_ptr
{$ELSE}
        MOV       R9,[RIP+bias_ptr] // XXX : Enabling PIC by relative offsetting for x64
{$ENDIF}
        MOVQ      XMM4,[R9]
        PXOR      XMM0,XMM0

@1:     MOVD      XMM1,[RCX]
        MOVD      XMM2,[RDX]
        PUNPCKLBW XMM1,XMM0
        PUNPCKLBW XMM2,XMM0

        PSUBW     XMM1,XMM2
        PMULLW    XMM1,XMM3
        PSLLW     XMM2,8

        PADDW     XMM2,XMM4
        PADDW     XMM1,XMM2
        PSRLW     XMM1,8
        PACKUSWB  XMM1,XMM0
        MOVD      [RDX],XMM1

        ADD       RCX,4
        ADD       RDX,4

        DEC       R8D
        JNZ       @1

@2:     RET

@3:     SHL       R8D,2
        CALL      Move

{$ifend}
end;


//------------------------------------------------------------------------------
//
//      Merge
//
//------------------------------------------------------------------------------
(*
  This is an implementation of the merge formula, as described
    in a paper by Bruce Wallace in 1981. Merging is associative,
    that is, A over (B over C) = (A over B) over C. The formula is,

      Ra = Fa + Ba * (1 - Fa)
      Rc = (Fa * (Fc - Bc * Ba) + Bc * Ba) / Ra

    where

      Rc is the resultant color,
      Ra is the resultant alpha,
      Fc is the foreground color,
      Fa is the foreground alpha,
      Bc is the background color,
      Ba is the background alpha.

    Implementation:

      Ra := 1 - (1 - Fa) * (1 - Ba);
      Wa := Fa / Ra;
      Rc := Bc + Wa * (Fc - Bc);

      (1 - Fa) * (1 - Ba) = 1 - Fa - Ba + Fa * Ba = (1 - Ra)
*)
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// MergeReg
//------------------------------------------------------------------------------
function MergeReg_SSE2(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}

        TEST      EAX,$FF000000  // foreground completely transparent =>
        JZ        @1             // result = background
        CMP       EAX,$FF000000  // foreground completely opaque =>
        JNC       @2             // result = foreground
        TEST      EDX,$FF000000  // background completely transparent =>
        JZ        @2             // result = foreground

        PXOR      XMM2,XMM2       // XMM2  <-  00
        MOVD      XMM0,EAX        // XMM0  <-  Fa Fr Fg Fb
        SHR       EAX,24          //  EAX  <-  Fa
        ROR       EDX,24
        MOVZX     ECX,DL          //  ECX  <-  Ba
        PUNPCKLBW XMM0,XMM2       // XMM0  <-  00 Fa 00 Fr 00 Fg 00 Fb
        SUB       EAX,$FF         //  EAX  <-  (Fa - 1)
        XOR       ECX,$FF         //  ECX  <-  (1 - Ba)
        IMUL      ECX,EAX         //  ECX  <-  (Fa - 1) * (1 - Ba)  =  Ra - 1
        IMUL      ECX,$8081       //  ECX  <-  Xa 00 00 00
        ADD       ECX,$8081*$FF*$FF
        SHR       ECX,15          //  ECX  <-  Ra
        MOV       DL,CH           //  EDX  <-  Br Bg Bb Ra
        ROR       EDX,8           //  EDX  <-  Ra Br Bg Bb
        MOVD      XMM1,EDX        // XMM1  <-  Ra Br Bg Bb
        PUNPCKLBW XMM1,XMM2       // XMM1  <-  00 Ra 00 Br 00 Bg 00 Bb
        SHL       EAX,20          //  EAX  <-  Fa 00 00
        PSUBW     XMM0,XMM1       // XMM0  <-  ** Da ** Dr ** Dg ** Db
        ADD       EAX,$0FF01000
        PSLLW     XMM0,4
        XOR       EDX,EDX         //  EDX  <-  00
        DIV       ECX             //  EAX  <-  Fa / Ra  =  Wa
        MOVD      XMM4,EAX        // XMM4  <-  Wa
        PSHUFLW   XMM4,XMM4,$C0   // XMM4  <-  00 00 ** Wa ** Wa ** Wa
        PMULHW    XMM0,XMM4       // XMM0  <-  00 00 ** Pr ** Pg ** Pb
        PADDW     XMM0,XMM1       // XMM0  <-  00 Ra 00 Rr 00 Rg 00 Rb
        PACKUSWB  XMM0,XMM2       // XMM0  <-  Ra Rr Rg Rb
        MOVD      EAX,XMM0

        RET
@1:     MOV       EAX,EDX
@2:

{$elseif defined(TARGET_x64)}

        TEST      ECX,$FF000000   // foreground completely transparent =>
        JZ        @1              // result = background
        MOV       EAX,ECX         //  EAX  <-  Fa
        CMP       EAX,$FF000000   // foreground completely opaque =>
        JNC       @2              // result = foreground
        TEST      EDX,$FF000000   // background completely transparent =>
        JZ        @2              // result = foreground

        PXOR      XMM2,XMM2       // XMM2  <-  00
        MOVD      XMM0,EAX        // XMM0  <-  Fa Fr Fg Fb
        SHR       EAX,24          //  EAX  <-  Fa
        ROR       EDX,24
        MOVZX     ECX,DL          //  ECX  <-  Ba
        PUNPCKLBW XMM0,XMM2       // XMM0  <-  00 Fa 00 Fr 00 Fg 00 Fb
        SUB       EAX,$FF         //  EAX  <-  (Fa - 1)
        XOR       ECX,$FF         //  ECX  <-  (1 - Ba)
        IMUL      ECX,EAX         //  ECX  <-  (Fa - 1) * (1 - Ba)  =  Ra - 1
        IMUL      ECX,$8081       //  ECX  <-  Xa 00 00 00
        ADD       ECX,$8081*$FF*$FF
        SHR       ECX,15          //  ECX  <-  Ra
        MOV       DL,CH           //  EDX  <-  Br Bg Bb Ra
        ROR       EDX,8           //  EDX  <-  Ra Br Bg Bb
        MOVD      XMM1,EDX        // XMM1  <-  Ra Br Bg Bb
        PUNPCKLBW XMM1,XMM2       // XMM1  <-  00 Ra 00 Br 00 Bg 00 Bb
        SHL       EAX,20          //  EAX  <-  Fa 00 00
        PSUBW     XMM0,XMM1       // XMM0  <-  ** Da ** Dr ** Dg ** Db
        ADD       EAX,$0FF01000
        PSLLW     XMM0,4
        XOR       EDX,EDX         //  EDX  <-  00
        DIV       ECX             //  EAX  <-  Fa / Ra  =  Wa
        MOVD      XMM4,EAX        // XMM4  <-  Wa
        PSHUFLW   XMM4,XMM4,$C0   // XMM4  <-  00 00 ** Wa ** Wa ** Wa
        PMULHW    XMM0,XMM4       // XMM0  <-  00 00 ** Pr ** Pg ** Pb
        PADDW     XMM0,XMM1       // XMM0  <-  00 Ra 00 Rr 00 Rg 00 Rb
        PACKUSWB  XMM0,XMM2       // XMM0  <-  Ra Rr Rg Rb
        MOVD      EAX,XMM0

        RET
@1:     MOV       EAX,EDX
@2:

{$ifend}
end;


//------------------------------------------------------------------------------
// MergeReg_SSE41_Table_Sanyin
//
// - Uses Bruce Wallace's merge formula:
//   Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
//   Wa = Fa * 255 / Ra
//   Rc = Bc + Wa * (Fc - Bc) / 255
//
// - Wa is read from DivMul255Table.
//
// - Early exit for Fa = 0, Fa = 255 and Ba = 0.
//
// - 28.9 % of the colors differ from the reference, 0.6 % by more than 1.
//------------------------------------------------------------------------------
function MergeReg_SSE41_Table_Sanyin(F, B: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
  // EAX = F
  // EDX = B
  // Result -> EAX

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, EAX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, EDX        // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        MOV       ECX, EAX
        SHR       ECX, 24          // ECX <- Fa
        SHR       EAX, 24          // EAX <- Fa
        SHR       EDX, 24          // EDX <- Ba

        // Calculate Result Alpha: Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       EAX, 255         // EAX <- (255 - Fa)
        XOR       EDX, 255         // EDX <- (255 - Ba)
        IMUL      EAX, EDX         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, 255         // EAX <- Ra (Result Alpha)
        MOVD      XMM4, EAX        // XMM4 <- stash Ra

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       EAX, 8
        ADD       EAX, ECX         // EAX = Ra * 256 + Fa
        LEA       EDX, [DivMul255Table]
        MOVZX     EAX, BYTE PTR [EDX + EAX]   // EAX <- Wa

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc)
        // Exact division by 255 (Wa is a 0..255 weight):
        // Rc = ((Bc * 255 + 128 + Wa * (Fc - Bc)) * 257) shr 16
        MOVDQA    XMM5, XMM1
        PSLLW     XMM1, 8
        PSUBW     XMM1, XMM5       // XMM1 <- B * 255
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]  // XMM1 <- B * 255 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 255 + 128
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM0 <- (XMM0 * 257) shr 16 = Round(x / 255)

        PEXTRW    EAX, XMM4, 0     // EAX <- Ra
        PINSRW    XMM0, EAX, 3
        PXOR      XMM2, XMM2
        PACKUSWB  XMM0, XMM2
        MOVD      EAX, XMM0
        RET


@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F
@Exit:
{$elseif defined(TARGET_X64)}
  // ECX = F
  // EDX = B
  // Result -> EAX

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOV       R9D, ECX
        SHR       R9D, 24          // R9D <- Fa
        MOV       R8D, EDX
        SHR       R8D, 24          // R8D <- Ba

        MOVD      XMM0, ECX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, EDX        // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // Calculate Result Alpha: Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        MOV       EAX, R9D         // EAX <- Fa
        XOR       EAX, 255         // EAX <- (255 - Fa)
        XOR       R8D, 255         // R8D <- (255 - Ba)
        IMUL      EAX, R8D         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       R8D, EAX
        SHR       R8D, 8
        ADD       EAX, R8D
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, 255         // EAX <- Ra (Result Alpha)
        MOV       R11D, EAX        // R11D <- Ra (save)

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       RAX, 8
        ADD       RAX, R9          // RAX = Ra * 256 + Fa
        LEA       R10, [DivMul255Table]
        MOVZX     R10D, BYTE PTR [R10 + RAX] // R10D <- Wa

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        MOVD      XMM3, R10D
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc)
        // Exact division by 255 (Wa is a 0..255 weight):
        // Rc = ((Bc * 255 + 128 + Wa * (Fc - Bc)) * 257) shr 16
        MOVDQA    XMM5, XMM1
        PSLLW     XMM1, 8
        PSUBW     XMM1, XMM5       // XMM1 <- B * 255
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]  // XMM1 <- B * 255 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 255 + 128
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM0 <- (XMM0 * 257) shr 16 = Round(x / 255)

        PINSRW    XMM0, R11D, 3    // XMM0.word[3] <- Ra
        PXOR      XMM2, XMM2
        PACKUSWB  XMM0, XMM2
        MOVD      EAX, XMM0        // Result color in EAX
        RET
@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
@Exit:
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeReg_SSE2_Table_Sanyin
//
// - SSE2 version of MergeReg_SSE41_Table_Sanyin.
//
// - 28.9 % of the colors differ from the reference, 0.6 % by more than 1.
//------------------------------------------------------------------------------
function MergeReg_SSE2_Table_Sanyin(F, B: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
  // EAX = F
  // EDX = B
  // Result -> EAX

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, EAX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, EDX        // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]
        PXOR      XMM2, XMM2       // XMM2 <- zero (used for both unpacks and final pack)
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]


        MOV       ECX, EAX
        SHR       ECX, 24          // ECX <- Fa
        SHR       EAX, 24          // EAX <- Fa
        SHR       EDX, 24          // EDX <- Ba

        // Calculate Result Alpha: Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       EAX, 255         // EAX <- (255 - Fa)
        XOR       EDX, 255         // EDX <- (255 - Ba)
        IMUL      EAX, EDX         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, 255         // EAX <- Ra (Result Alpha)
        MOVD      XMM4, EAX        // XMM4 <- stash Ra

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       EAX, 8
        ADD       EAX, ECX         // EAX = Ra * 256 + Fa
        LEA       EDX, [DivMul255Table]
        MOVZX     EAX, BYTE PTR [EDX + EAX]   // EAX <- Wa

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc)
        // Exact division by 255 (Wa is a 0..255 weight):
        // Rc = ((Bc * 255 + 128 + Wa * (Fc - Bc)) * 257) shr 16
        MOVDQA    XMM5, XMM1
        PSLLW     XMM1, 8
        PSUBW     XMM1, XMM5       // XMM1 <- B * 255
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]  // XMM1 <- B * 255 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 255 + 128
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM0 <- (XMM0 * 257) shr 16 = Round(x / 255)

        PEXTRW    EAX, XMM4, 0     // EAX <- Ra
        PINSRW    XMM0, EAX, 3
        PACKUSWB  XMM0, XMM2       // XMM2 still zero from unpack step above
        MOVD      EAX, XMM0
        RET
@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F
@Exit:
{$elseif defined(TARGET_X64)}
  // ECX = F
  // EDX = B
  // Result -> EAX

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOV       R9D, ECX
        SHR       R9D, 24          // R9D <- Fa
        MOV       R8D, EDX
        SHR       R8D, 24          // R8D <- Ba

        MOVD      XMM0, ECX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, EDX        // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]
        PXOR      XMM2, XMM2       // XMM2 <- zero (used for both unpacks and final pack)
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // Calculate Result Alpha: Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        MOV       EAX, R9D         // EAX <- Fa
        XOR       EAX, 255         // EAX <- (255 - Fa)
        XOR       R8D, 255         // R8D <- (255 - Ba)
        IMUL      EAX, R8D         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       R8D, EAX
        SHR       R8D, 8
        ADD       EAX, R8D
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, 255         // EAX <- Ra (Result Alpha)
        MOV       R11D, EAX        // R11D <- Ra (save)

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       RAX, 8
        ADD       RAX, R9          // RAX = Ra * 256 + Fa
        LEA       R10, [DivMul255Table]
        MOVZX     R10D, BYTE PTR [R10 + RAX] // R10D <- Wa

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        MOVD      XMM3, R10D
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc)
        // Exact division by 255 (Wa is a 0..255 weight):
        // Rc = ((Bc * 255 + 128 + Wa * (Fc - Bc)) * 257) shr 16
        MOVDQA    XMM5, XMM1
        PSLLW     XMM1, 8
        PSUBW     XMM1, XMM5       // XMM1 <- B * 255
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]  // XMM1 <- B * 255 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 255 + 128
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM0 <- (XMM0 * 257) shr 16 = Round(x / 255)

        PINSRW    XMM0, R11D, 3    // XMM0.word[3] <- Ra
        PACKUSWB  XMM0, XMM2       // XMM2 still zero from unpack step above
        MOVD      EAX, XMM0        // Result color in EAX
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
@Exit:
{$ifend}
end;

var
  DivMul255Table2: array[0..65535] of Byte; // index = Fa*256 + Ba

//------------------------------------------------------------------------------
// MergeReg_SSE2_Table_Sanyin_5
//
// - Same as MergeReg_SSE2_Table_Sanyin, but Wa is calculated from the exact
//   (unrounded) Ra:
//   Wa = DivMul255Table2[Fa * 256 + Ba] = Round(Fa * 255 / RaExact)
//------------------------------------------------------------------------------
function MergeReg_SSE2_Table_Sanyin_5(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}

        // EAX = F
        // EDX = B
        // Result -> EAX

        TEST      EAX, $FF000000
        JZ        @ReturnB
        CMP       EAX, $FF000000
        JNC       @ReturnF
        TEST      EDX, $FF000000
        JZ        @ReturnF

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2
        PUNPCKLBW XMM1, XMM2

        MOV       ECX, EAX
        SHR       ECX, 16
        AND       ECX, $FF00        // ECX = Fa*256 (no separate SHL needed later)
        SHR       EAX, 24           // EAX = Fa (raw, stays untouched for Ra)
        SHR       EDX, 24           // EDX = Ba (raw, stays untouched for Ra)

        ADD       ECX, EDX          // ECX = Fa*256 + Ba  (Ba stays untouched in EDX!)
        MOVZX     ECX, BYTE PTR [ECX + DivMul255Table2]   // ECX <- Wa
        MOVD      XMM3, ECX
        PSHUFLW   XMM3, XMM3, $00   // Wa stashed, ECX free

        // --- Ra, EAX=Fa and EDX=Ba still untouched from above ---
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255          // EAX <- Ra
        MOVD      XMM4, EAX

        // --- Rc ---
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM3
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PEXTRW    EAX, XMM4, 0
        PINSRW    XMM0, EAX, 3
        PACKUSWB  XMM0, XMM2
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F
@Exit:


{$elseif defined(TARGET_X64)}

        // ECX = F
        // EDX = B
        // Result -> EAX

        TEST      ECX, $FF000000
        JZ        @ReturnB
        CMP       ECX, $FF000000
        JNC       @ReturnF
        TEST      EDX, $FF000000
        JZ        @ReturnF

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2
        PUNPCKLBW XMM1, XMM2

        // --- Wa (exact), F/B are consumed only once, no duplicate in EAX ---
        MOV       EAX, ECX
        SHR       EAX, 16
        AND       EAX, $FF00        // EAX = Fa*256
        SHR       ECX, 24           // ECX = Fa (raw, F fully consumed - already in XMM0)
        SHR       EDX, 24           // EDX = Ba (raw, B fully consumed - already in XMM1)
        ADD       EAX, EDX          // EAX = Fa*256 + Ba
        LEA       R10, [DivMul255Table2]
        MOVZX     EAX, BYTE PTR [R10 + RAX]   // EAX <- Wa
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, $00

        // --- Ra, ECX=Fa and EDX=Ba still untouched from above, each is read only once ---
        MOV       EAX, ECX
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255          // EAX <- Ra
        MOV       R11D, EAX

        // --- Rc = Bc + Wa*(Fc-Bc)/255 ---
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM3
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PINSRW    XMM0, R11D, 3
        PACKUSWB  XMM0, XMM2
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX

{$ifend}
end;


//------------------------------------------------------------------------------
// MergeReg_SSE41_Table_Sanyin_5
//
// - SSE4.1 version of MergeReg_SSE2_Table_Sanyin_5.
//------------------------------------------------------------------------------
function MergeReg_SSE41_Table_Sanyin_5(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        TEST      EAX, $FF000000
        JZ        @ReturnB
        CMP       EAX, $FF000000
        JNC       @ReturnF
        TEST      EDX, $FF000000
        JZ        @ReturnF

        PUSH      EBX               // scratch, only on the slow path

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0
        PMOVZXBW  XMM1, XMM1

        MOV       ECX, EAX
        SHR       ECX, 24           // ECX <- Fa
        MOV       EAX, EDX
        SHR       EAX, 24           // EAX <- Ba
        SHR       EDX, 24           // EDX <- Ba (second copy, for the Ra step)

        // --- Wa (exact, without going through the rounded Ra) ---
        MOV       EBX, ECX
        SHL       EBX, 8
        ADD       EBX, EAX          // EBX = Fa*256 + Ba
        LEA       EAX, [DivMul255Table2]
        MOVZX     EBX, BYTE PTR [EAX + EBX]   // EBX <- Wa (exact)

        // --- Ra = 255 - Round((255-Fa)*(255-Ba)/255) ---
        MOV       EAX, ECX
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255          // EAX <- Ra
        MOVD      XMM4, EAX

        // --- Rc = Bc + Wa*(Fc-Bc)/255 ---
        MOVD      XMM3, EBX
        PSHUFLW   XMM3, XMM3, $00
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM3
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PEXTRW    EAX, XMM4, 0
        PINSRW    XMM0, EAX, 3
        PXOR      XMM2, XMM2
        PACKUSWB  XMM0, XMM2
        MOVD      EAX, XMM0
        POP       EBX
        RET

@ReturnB:
        MOV       EAX, EDX
@ReturnF:
@Exit:
{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // Result -> EAX

        TEST      ECX, $FF000000
        JZ        @ReturnB
        CMP       ECX, $FF000000
        JNC       @ReturnF
        TEST      EDX, $FF000000
        JZ        @ReturnF

        MOV       R9D, ECX
        SHR       R9D, 24          // R9D <- Fa
        MOV       R8D, EDX
        SHR       R8D, 24          // R8D <- Ba

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0       // <- SSE4.1: one instruction instead of PXOR+PUNPCKLBW
        PMOVZXBW  XMM1, XMM1

        // --- Wa (exact) ---
        MOV       EAX, R9D
        SHL       EAX, 8
        ADD       EAX, R8D
        LEA       R10, [DivMul255Table2]
        MOVZX     R10D, BYTE PTR [R10 + RAX]

        // --- Ra ---
        MOV       EAX, R9D
        XOR       EAX, 255
        XOR       R8D, 255
        IMUL      EAX, R8D
        ADD       EAX, 128
        MOV       R8D, EAX
        SHR       R8D, 8
        ADD       EAX, R8D
        SHR       EAX, 8
        XOR       EAX, 255
        MOV       R11D, EAX

        // --- Rc ---
        MOVD      XMM3, R10D
        PSHUFLW   XMM3, XMM3, $00
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM3
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PINSRW    XMM0, R11D, 3
        PXOR      XMM2, XMM2       // needed only here, not earlier
        PACKUSWB  XMM0, XMM2
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeReg_SSE2_Table_Sanyin_6
//
// - Same as MergeReg_SSE2_Table_Sanyin_5, but the weight is scaled to 256, so the
//   final division (shr 8) is exact:
//   Ra   = 255 - Round((255 - Fa) * (255 - Ba) / 255)
//   InvW = MergeInvWeightTable[Fa * 256 + Ba] = 256 - Round(Fa * 256 / RaExact)
//   Rc   = (Fc * 256 + 128 + (Bc - Fc) * InvW) shr 8
//------------------------------------------------------------------------------
function MergeReg_SSE2_Table_Sanyin_6(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // Result -> EAX

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // InvW = MergeInvWeightTable[Fa * 256 + Ba]
        MOV       ECX, EAX
        SHR       ECX, 16
        AND       ECX, $FF00       // ECX <- Fa * 256
        SHR       EAX, 24          // EAX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        ADD       ECX, EDX
        MOVZX     ECX, BYTE PTR [ECX + MergeInvWeightTable]
        MOVD      XMM3, ECX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [InvW InvW InvW InvW]

        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255         // EAX <- Ra

        // Rc = (Fc * 256 + 128 + (Bc - Fc) * InvW) shr 8
        PSUBW     XMM1, XMM0
        PMULLW    XMM1, XMM3
        PSLLW     XMM0, 8
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PINSRW    XMM0, EAX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // Result -> EAX

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // InvW = MergeInvWeightTable[Fa * 256 + Ba]
        MOV       EAX, ECX
        SHR       EAX, 16
        AND       EAX, $FF00       // EAX <- Fa * 256
        SHR       ECX, 24          // ECX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        ADD       EAX, EDX
        LEA       R10, [MergeInvWeightTable]
        MOVZX     EAX, BYTE PTR [R10 + RAX]
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [InvW InvW InvW InvW]

        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       ECX, 255
        XOR       EDX, 255
        IMUL      ECX, EDX
        ADD       ECX, 128
        MOV       EDX, ECX
        SHR       EDX, 8
        ADD       ECX, EDX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Fc * 256 + 128 + (Bc - Fc) * InvW) shr 8
        PSUBW     XMM1, XMM0
        PMULLW    XMM1, XMM3
        PSLLW     XMM0, 8
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PINSRW    XMM0, ECX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeReg_SSE41_Table_Sanyin_6
//
// - SSE4.1 version of MergeReg_SSE2_Table_Sanyin_6.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
function MergeReg_SSE41_Table_Sanyin_6(F, B: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // Result -> EAX

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // InvW = MergeInvWeightTable[Fa * 256 + Ba]
        MOV       ECX, EAX
        SHR       ECX, 16
        AND       ECX, $FF00       // ECX <- Fa * 256
        SHR       EAX, 24          // EAX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        ADD       ECX, EDX
        MOVZX     ECX, BYTE PTR [ECX + MergeInvWeightTable]
        MOVD      XMM3, ECX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [InvW InvW InvW InvW]

        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255         // EAX <- Ra

        // Rc = (Fc * 256 + 128 + (Bc - Fc) * InvW) shr 8
        PSUBW     XMM1, XMM0
        PMULLW    XMM1, XMM3
        PSLLW     XMM0, 8
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, EAX, 3     // Alpha <- Ra
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // Result -> EAX

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // InvW = MergeInvWeightTable[Fa * 256 + Ba]
        MOV       EAX, ECX
        SHR       EAX, 16
        AND       EAX, $FF00       // EAX <- Fa * 256
        SHR       ECX, 24          // ECX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        ADD       EAX, EDX
        LEA       R10, [MergeInvWeightTable]
        MOVZX     EAX, BYTE PTR [R10 + RAX]
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [InvW InvW InvW InvW]

        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       ECX, 255
        XOR       EDX, 255
        IMUL      ECX, EDX
        ADD       ECX, 128
        MOV       EDX, ECX
        SHR       EDX, 8
        ADD       ECX, EDX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Fc * 256 + 128 + (Bc - Fc) * InvW) shr 8
        PSUBW     XMM1, XMM0
        PMULLW    XMM1, XMM3
        PSLLW     XMM0, 8
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeReg_SSE2_Sanyin_6
//
// - Same as MergeReg_SSE2_Table_Sanyin_6, but without the lookup table. The weight
//   is calculated with one DIVSS:
//   P = (255 - Fa) * (255 - Ba)
//   W = Round(Fa * 256 * 255 / (65025 - P))
//
// - The results are identical to MergeReg_SSE2_Table_Sanyin_6.
//------------------------------------------------------------------------------
function MergeReg_SSE2_Sanyin_6(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // Result -> EAX

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       EAX, 24          // EAX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      ECX, EAX, 65280  // ECX <- Fa * 256 * 255
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX         // EAX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, EAX         // EDX <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 256 * 255 / (65025 - P)) = Round(Fa * 256 / RaExact)
        MOVD      XMM2, ECX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (1..256)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255         // EAX <- Ra

        // Rc = (Bc * 256 + 128 + (Fc - Bc) * W) shr 8
        // (intermediate products wrap modulo 2^16, the final sum fits in 16 bits)
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PINSRW    XMM0, EAX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // Result -> EAX

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       ECX, 24          // ECX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      EAX, ECX, 65280  // EAX <- Fa * 256 * 255
        XOR       ECX, 255
        XOR       EDX, 255
        IMUL      ECX, EDX         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, ECX         // EDX <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 256 * 255 / (65025 - P)) = Round(Fa * 256 / RaExact)
        MOVD      XMM2, EAX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (1..256)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EDX, ECX
        SHR       EDX, 8
        ADD       ECX, EDX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Bc * 256 + 128 + (Fc - Bc) * W) shr 8
        // (intermediate products wrap modulo 2^16, the final sum fits in 16 bits)
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PINSRW    XMM0, ECX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeReg_SSE41_Sanyin_6
//
// - SSE4.1 version of MergeReg_SSE2_Sanyin_6.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
function MergeReg_SSE41_Sanyin_6(F, B: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // Result -> EAX

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       EAX, 24          // EAX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      ECX, EAX, 65280  // ECX <- Fa * 256 * 255
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX         // EAX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, EAX         // EDX <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 256 * 255 / (65025 - P)) = Round(Fa * 256 / RaExact)
        MOVD      XMM2, ECX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (1..256)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255         // EAX <- Ra

        // Rc = (Bc * 256 + 128 + (Fc - Bc) * W) shr 8
        // (intermediate products wrap modulo 2^16, the final sum fits in 16 bits)
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, EAX, 3     // Alpha <- Ra
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // Result -> EAX

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       ECX, 24          // ECX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      EAX, ECX, 65280  // EAX <- Fa * 256 * 255
        XOR       ECX, 255
        XOR       EDX, 255
        IMUL      ECX, EDX         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, ECX         // EDX <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 256 * 255 / (65025 - P)) = Round(Fa * 256 / RaExact)
        MOVD      XMM2, EAX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (1..256)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EDX, ECX
        SHR       EDX, 8
        ADD       ECX, EDX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Bc * 256 + 128 + (Fc - Bc) * W) shr 8
        // (intermediate products wrap modulo 2^16, the final sum fits in 16 bits)
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
{$ifend}
end;
{$ifend}

//------------------------------------------------------------------------------
// MergeReg_SSE41_Sanyin_4
//
// - Same math as MergeLine_SSE41_Sanyin_4, for one pixel. The weight is
//   calculated with one DIVSS, as a 0..16384 (Q14) value:
//   P  = (255 - Fa) * (255 - Ba)
//   Ra = 255 - Round(P / 255)
//   W  = Round(Fa * 255 * 16384 / (65025 - P))
//   Rc = Bc + Round((Fc - Bc) * W / 16384)
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
function MergeReg_SSE41_Sanyin_4(F, B: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // Result -> EAX

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       EAX, 24          // EAX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      ECX, EAX, 4177920 // ECX <- Fa * 255 * 16384
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX         // EAX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, EAX         // EDX <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 255 * 16384 / (65025 - P))
        MOVD      XMM2, ECX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255         // EAX <- Ra

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, EAX, 3     // Alpha <- Ra
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // Result -> EAX

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       ECX, 24          // ECX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      EAX, ECX, 4177920 // EAX <- Fa * 255 * 16384
        XOR       ECX, 255
        XOR       EDX, 255
        IMUL      ECX, EDX         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, ECX         // EDX <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 255 * 16384 / (65025 - P))
        MOVD      XMM2, EAX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EDX, ECX
        SHR       EDX, 8
        ADD       ECX, EDX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
{$ifend}
end;
{$ifend}

var
  MergeWeightTable14: array[0..65535] of Word; // index = Fa*256 + Ba

//------------------------------------------------------------------------------
// MergeReg_SSE41_Table_Sanyin_4
//
// - Same as MergeReg_SSE41_Sanyin_4, but W is read from a 128 KB table
//   instead of being calculated with DIVSS:
//   W = MergeWeightTable14[Fa * 256 + Ba] = Round(Fa * 255 * 16384 / (65025 - P))
//
// - The table holds the correctly rounded W. DIVSS rounds 29 of the 65536
//   weights the other way, so the results differ from MergeReg_SSE41_Sanyin_4
//   in a few pixels.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
function MergeReg_SSE41_Table_Sanyin_4(F, B: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // Result -> EAX

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       EAX, 24          // EAX <- Fa
        SHR       EDX, 24          // EDX <- Ba

        // W = MergeWeightTable14[Fa * 256 + Ba]
        MOV       ECX, EAX
        SHL       ECX, 8
        OR        ECX, EDX
        MOVZX     ECX, WORD PTR [ECX * 2 + MergeWeightTable14]
        MOVD      XMM2, ECX
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255         // EAX <- Ra

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, EAX, 3     // Alpha <- Ra
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // Result -> EAX

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       ECX, 24          // ECX <- Fa
        SHR       EDX, 24          // EDX <- Ba

        // W = MergeWeightTable14[Fa * 256 + Ba]
        MOV       EAX, ECX
        SHL       EAX, 8
        OR        EAX, EDX
        LEA       R10, [MergeWeightTable14]
        MOVZX     EAX, WORD PTR [R10 + RAX * 2]
        MOVD      XMM2, EAX
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       ECX, 255
        XOR       EDX, 255
        IMUL      ECX, EDX
        ADD       ECX, 128
        MOV       EDX, ECX
        SHR       EDX, 8
        ADD       ECX, EDX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
{$ifend}
end;
{$ifend}

//------------------------------------------------------------------------------
// MergeReg_SSE2_Sanyin_4
//
// - SSE2 version of MergeReg_SSE41_Sanyin_4, with the same results.
//
// - PMULHRSW is replaced by PMULHW, as in MergeLine_SSE2_Sanyin_4.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
function MergeReg_SSE2_Sanyin_4(F, B: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // Result -> EAX

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       EAX, 24          // EAX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      ECX, EAX, 4177920 // ECX <- Fa * 255 * 16384
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX         // EAX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, EAX         // EDX <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 255 * 16384 / (65025 - P))
        MOVD      XMM2, ECX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255         // EAX <- Ra

        // Rc = (Bc * 32 + 16 + ((Fc - Bc) * 128 * W) shr 16) shr 5
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM0, 5

        PINSRW    XMM0, EAX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // Result -> EAX

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       ECX, 24          // ECX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      EAX, ECX, 4177920 // EAX <- Fa * 255 * 16384
        XOR       ECX, 255
        XOR       EDX, 255
        IMUL      ECX, EDX         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, ECX         // EDX <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 255 * 16384 / (65025 - P))
        MOVD      XMM2, EAX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EDX, ECX
        SHR       EDX, 8
        ADD       ECX, EDX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Bc * 32 + 16 + ((Fc - Bc) * 128 * W) shr 16) shr 5
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM0, 5

        PINSRW    XMM0, ECX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeReg_SSE41_Float_Sanyin
//
// - Uses Bruce Wallace's merge formula in single precision:
//   Ra = Fa + Ba * (255 - Fa) / 255
//   Rc = Bc + Fa * (Fc - Bc) / Ra
//
// - Early exit for Fa = 0, Fa = 255 and Ba = 0.
//
// - 0.02 % of the colors differ from the reference, none by more than 1.
//------------------------------------------------------------------------------
function MergeReg_SSE41_Float_Sanyin(F, B: TColor32): TColor32;
const
  C255  : Single = 255.0;
  C1_255: Single = 1.0 / 255.0;
asm
{$if defined(TARGET_x86)}
  // EAX = F
  // EDX = B
  // Result -> EAX

        TEST      EAX, $FF000000
        JZ        @ReturnB
        CMP       EAX, $FF000000
        JNC       @ReturnF
        TEST      EDX, $FF000000
        JZ        @ReturnF

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PMOVZXBD  XMM0, XMM0
        PMOVZXBD  XMM1, XMM1
        CVTDQ2PS  XMM0, XMM0
        CVTDQ2PS  XMM1, XMM1

        SHR       EAX, 24           // EAX <- Fa (int)
        SHR       EDX, 24           // EDX <- Ba (int)

        PXOR      XMM2, XMM2
        PXOR      XMM3, XMM3
        CVTSI2SS  XMM2, EAX
        CVTSI2SS  XMM3, EDX

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVSS     XMM4, DWORD PTR [C255]
        SUBSS     XMM4, XMM2
        MULSS     XMM4, XMM3
        MULSS     XMM4, DWORD PTR [C1_255]   // faster than DIVSS
        ADDSS     XMM4, XMM2

        // Wa = Fa / Ra
        MOVSS     XMM5, XMM2
        DIVSS     XMM5, XMM4

        SHUFPS    XMM5, XMM5, 0
        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM5
        ADDPS     XMM0, XMM1

        INSERTPS  XMM0, XMM4, $30   // alpha <- Ra

        CVTPS2DQ  XMM0, XMM0
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0

        JMP       @Exit

@ReturnB:
        MOV       EAX, EDX
        JMP       @Exit
@ReturnF:
        // EAX already = F
@Exit:

{$elseif defined(TARGET_X64)}
  // ECX = F
  // EDX = B
  // Result -> EAX

        TEST      ECX, $FF000000
        JZ        @ReturnB
        CMP       ECX, $FF000000
        JNC       @ReturnF
        TEST      EDX, $FF000000
        JZ        @ReturnF

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PMOVZXBD  XMM0, XMM0
        PMOVZXBD  XMM1, XMM1
        CVTDQ2PS  XMM0, XMM0
        CVTDQ2PS  XMM1, XMM1

        SHR       ECX, 24           // ECX <- Fa (int)
        SHR       EDX, 24           // EDX <- Ba (int)

        PXOR      XMM2, XMM2
        PXOR      XMM3, XMM3
        CVTSI2SS  XMM2, ECX
        CVTSI2SS  XMM3, EDX

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVSS     XMM4, DWORD PTR [C255]
        SUBSS     XMM4, XMM2
        MULSS     XMM4, XMM3
        MULSS     XMM4, DWORD PTR [C1_255]
        ADDSS     XMM4, XMM2

        // Wa = Fa / Ra
        MOVSS     XMM5, XMM2
        DIVSS     XMM5, XMM4

        SHUFPS    XMM5, XMM5, 0
        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM5
        ADDPS     XMM0, XMM1

        INSERTPS  XMM0, XMM4, $30

        CVTPS2DQ  XMM0, XMM0
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        JMP       @Exit

@ReturnB:
        MOV       EAX, EDX
        JMP       @Exit
@ReturnF:
        MOV       EAX, ECX
@Exit:
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeReg_SSE2_Float_Sanyin
//
// - SSE2 version of MergeReg_SSE41_Float_Sanyin.
//
// - 0.02 % of the colors differ from the reference, none by more than 1.
//------------------------------------------------------------------------------
function MergeReg_SSE2_Float_Sanyin(F, B: TColor32): TColor32;
const
  C255  : Single = 255.0;
  C1_255: Single = 1.0 / 255.0;
asm
{$if defined(TARGET_x86)}
  // EAX = F
  // EDX = B
  // Result -> EAX
        TEST      EAX, $FF000000
        JZ        @ReturnB
        CMP       EAX, $FF000000
        JNC       @ReturnF
        TEST      EDX, $FF000000
        JZ        @ReturnF

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PXOR      XMM5, XMM5
        PUNPCKLBW XMM0, XMM5
        PUNPCKLBW XMM1, XMM5
        PUNPCKLWD XMM0, XMM5
        PUNPCKLWD XMM1, XMM5
        CVTDQ2PS  XMM0, XMM0
        CVTDQ2PS  XMM1, XMM1

        SHR       EAX, 24
        SHR       EDX, 24
        PXOR      XMM2, XMM2
        PXOR      XMM3, XMM3
        CVTSI2SS  XMM2, EAX
        CVTSI2SS  XMM3, EDX

        MOVSS     XMM4, DWORD PTR [C255]
        SUBSS     XMM4, XMM2
        MULSS     XMM4, XMM3
        MULSS     XMM4, DWORD PTR [C1_255]
        ADDSS     XMM4, XMM2

        MOVSS     XMM5, XMM2
        DIVSS     XMM5, XMM4

        SHUFPS    XMM5, XMM5, 0
        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM5
        ADDPS     XMM0, XMM1

        SHUFPS    XMM4, XMM4, 0
        MOVAPS    XMM2, DQWORD PTR [SSE_AlphaLaneMask_ALIGNED]
        ANDPS     XMM4, XMM2
        ANDNPS    XMM2, XMM0
        ORPS      XMM2, XMM4
        CVTPS2DQ  XMM0, XMM2
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        JMP       @Exit

@ReturnB:
        MOV       EAX, EDX
        JMP       @Exit
@ReturnF:
@Exit:

{$elseif defined(TARGET_X64)}
  // ECX = F
  // EDX = B
  // Result -> EAX
        TEST      ECX, $FF000000
        JZ        @ReturnB
        CMP       ECX, $FF000000
        JNC       @ReturnF
        TEST      EDX, $FF000000
        JZ        @ReturnF

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PXOR      XMM5, XMM5
        PUNPCKLBW XMM0, XMM5
        PUNPCKLBW XMM1, XMM5
        PUNPCKLWD XMM0, XMM5
        PUNPCKLWD XMM1, XMM5
        CVTDQ2PS  XMM0, XMM0
        CVTDQ2PS  XMM1, XMM1

        SHR       ECX, 24
        SHR       EDX, 24
        PXOR      XMM2, XMM2
        PXOR      XMM3, XMM3
        CVTSI2SS  XMM2, ECX
        CVTSI2SS  XMM3, EDX

        MOVSS     XMM4, DWORD PTR [C255]
        SUBSS     XMM4, XMM2
        MULSS     XMM4, XMM3
        MULSS     XMM4, DWORD PTR [C1_255]
        ADDSS     XMM4, XMM2

        MOVSS     XMM5, XMM2
        DIVSS     XMM5, XMM4

        SHUFPS    XMM5, XMM5, 0
        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM5
        ADDPS     XMM0, XMM1

        SHUFPS    XMM4, XMM4, 0
        MOVAPS    XMM2, DQWORD PTR [SSE_AlphaLaneMask_ALIGNED]
        ANDPS     XMM4, XMM2
        ANDNPS    XMM2, XMM0
        ORPS      XMM2, XMM4
        CVTPS2DQ  XMM0, XMM2
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        JMP       @Exit

@ReturnB:
        MOV       EAX, EDX
        JMP       @Exit
@ReturnF:
        MOV       EAX, ECX
@Exit:
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeReg_SSE41_Float_Sanyin_2
//
// - MergeReg version of MergeLine_SSE41_Float_Sanyin_2, without intermediate
//   rounding:
//   P  = (255 - Fa) * (255 - Ba)
//   Ra = 255 - Round(P / 255)
//   Rc = Bc + Round((Fc - Bc) * Fa * 255 / (65025 - P))
//
// - One DIVPS for the three color channels.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
function MergeReg_SSE41_Float_Sanyin_2(F, B: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // Result -> EAX

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PMOVZXBD  XMM0, XMM0       // XMM0 <- [Fa Fr Fg Fb]
        PMOVZXBD  XMM1, XMM1       // XMM1 <- [Ba Br Bg Bb]
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0       // XMM0 <- Fc - Bc

        SHR       EAX, 24          // EAX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      ECX, EAX, 255    // ECX <- wF = Fa * 255
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX         // EAX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, EAX         // EDX <- D = 255 * RaExact = 65025 - P

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        MOVD      XMM2, ECX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        SHUFPS    XMM2, XMM2, 0    // XMM2 <- [wF wF wF wF]
        SHUFPS    XMM3, XMM3, 0    // XMM3 <- [D D D D]
        MULPS     XMM0, XMM2
        DIVPS     XMM0, XMM3
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1

        // Ra = 255 - Round(P / 255)
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255         // EAX <- Ra

        PACKUSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, EAX, 3     // Alpha <- Ra
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // Result -> EAX

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PMOVZXBD  XMM0, XMM0       // XMM0 <- [Fa Fr Fg Fb]
        PMOVZXBD  XMM1, XMM1       // XMM1 <- [Ba Br Bg Bb]
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0       // XMM0 <- Fc - Bc

        SHR       ECX, 24          // ECX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      EAX, ECX, 255    // EAX <- wF = Fa * 255
        XOR       ECX, 255
        XOR       EDX, 255
        IMUL      ECX, EDX         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, ECX         // EDX <- D = 255 * RaExact = 65025 - P

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        MOVD      XMM2, EAX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        SHUFPS    XMM2, XMM2, 0    // XMM2 <- [wF wF wF wF]
        SHUFPS    XMM3, XMM3, 0    // XMM3 <- [D D D D]
        MULPS     XMM0, XMM2
        DIVPS     XMM0, XMM3
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EDX, ECX
        SHR       EDX, 8
        ADD       ECX, EDX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        PACKUSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeReg_SSE2_Float_Sanyin_2
//
// - SSE2 version of MergeReg_SSE41_Float_Sanyin_2, with the same results.
//
// - PMOVZXBD is replaced by PUNPCKLBW/PUNPCKLWD, PACKUSDW by PACKSSDW and
//   PINSRB by PINSRW.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
function MergeReg_SSE2_Float_Sanyin_2(F, B: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = B
        // Result -> EAX

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        PXOR      XMM4, XMM4
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM1, XMM4
        PUNPCKLWD XMM0, XMM4       // XMM0 <- [Fa Fr Fg Fb]
        PUNPCKLWD XMM1, XMM4       // XMM1 <- [Ba Br Bg Bb]
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0       // XMM0 <- Fc - Bc

        SHR       EAX, 24          // EAX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      ECX, EAX, 255    // ECX <- wF = Fa * 255
        XOR       EAX, 255
        XOR       EDX, 255
        IMUL      EAX, EDX         // EAX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, EAX         // EDX <- D = 255 * RaExact = 65025 - P

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        MOVD      XMM2, ECX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        SHUFPS    XMM2, XMM2, 0    // XMM2 <- [wF wF wF wF]
        SHUFPS    XMM3, XMM3, 0    // XMM3 <- [D D D D]
        MULPS     XMM0, XMM2
        DIVPS     XMM0, XMM3
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1

        // Ra = 255 - Round(P / 255)
        ADD       EAX, 128
        MOV       EDX, EAX
        SHR       EDX, 8
        ADD       EAX, EDX
        SHR       EAX, 8
        XOR       EAX, 255         // EAX <- Ra

        PACKSSDW  XMM0, XMM0
        PINSRW    XMM0, EAX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
@ReturnF:
        // EAX already = F

{$elseif defined(TARGET_X64)}
        // ECX = F
        // EDX = B
        // Result -> EAX

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        PXOR      XMM4, XMM4
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM1, XMM4
        PUNPCKLWD XMM0, XMM4       // XMM0 <- [Fa Fr Fg Fb]
        PUNPCKLWD XMM1, XMM4       // XMM1 <- [Ba Br Bg Bb]
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0       // XMM0 <- Fc - Bc

        SHR       ECX, 24          // ECX <- Fa
        SHR       EDX, 24          // EDX <- Ba
        IMUL      EAX, ECX, 255    // EAX <- wF = Fa * 255
        XOR       ECX, 255
        XOR       EDX, 255
        IMUL      ECX, EDX         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       EDX, 65025
        SUB       EDX, ECX         // EDX <- D = 255 * RaExact = 65025 - P

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        MOVD      XMM2, EAX
        MOVD      XMM3, EDX
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        SHUFPS    XMM2, XMM2, 0    // XMM2 <- [wF wF wF wF]
        SHUFPS    XMM3, XMM3, 0    // XMM3 <- [D D D D]
        MULPS     XMM0, XMM2
        DIVPS     XMM0, XMM3
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EDX, ECX
        SHR       EDX, 8
        ADD       ECX, EDX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        PACKSSDW  XMM0, XMM0
        PINSRW    XMM0, ECX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        RET

@ReturnB:
        MOV       EAX, EDX
        RET
@ReturnF:
        MOV       EAX, ECX
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeReg
//------------------------------------------------------------------------------
{$if not defined(FPC)}
function MergeReg_SSE41(F, B: TColor32): TColor32;
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- F (Foreground)
  //   EDX <- B (Background)
  //
  // SSE register usage:
  //   XMM0:
  //   XMM1:
  //   XMM2:
  //   XMM3:
  //   XMM4:
  //   XMM5:
  //   XMM6:
  //   XMM7:
  //

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @Exit            // Yes, result = foreground (EAX)
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @Exit            // Yes, result = foreground (EAX)

        PUSH      EBX
        PUSH      ESI

        // Load Bias ($0080 per word)
        MOV       ESI, bias_ptr
        MOVDQA    XMM5, [ESI]

        PXOR      XMM4, XMM4       // Zero
        MOVD      XMM0, EAX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, EDX        // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]

        // Unpack pixels to 16-bit words using SSE4.1 zero-extension
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // Calculate Result Alpha: Ra = Fa + Ba * (255 - Fa) / 255
        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        PEXTRW    EAX, XMM0, 3     // EAX <- Fa
        PEXTRW    ECX, XMM1, 3     // ECX <- Ba
        MOV       EBX, EAX         // EBX <- Fa (save)
        XOR       EAX, $FF         // EAX <- (255 - Fa)
        XOR       ECX, $FF         // ECX <- (255 - Ba)
        IMUL      EAX, ECX         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       ECX, EAX
        SHR       ECX, 8
        ADD       EAX, ECX
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, $FF         // EAX <- Ra (Result Alpha)

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       EAX, 8
        LEA       ESI, [EAX + DivMul255Table]
        MOVZX     ESI, BYTE PTR [ESI + EBX] // ESI <- Wa
        SHR       EAX, 8           // Restore Ra

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        // We use the approximation: ( (F - B) * Wa + B * 256 + 128 ) >> 8
        MOVD      XMM3, ESI
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc)
        PSLLW     XMM1, 8          // XMM1 <- B * 256
        PADDW     XMM1, XMM5       // XMM1 <- B * 256 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 256 + 128
        PSRLW     XMM0, 8

        // Correct the Alpha channel: Insert the pre-calculated Ra
        PINSRW    XMM0, EAX, 3     // XMM0.word[3] <- Ra

        PACKUSWB  XMM0, XMM4
        MOVD      EAX, XMM0        // Result color in EAX

        POP       ESI
        POP       EBX
        JMP       @Exit

@ReturnB:
        MOV       EAX, EDX
@Exit:

{$elseif defined(TARGET_X64)}
  //
  // Parameters (x64):
  //   RCX <- F (Foreground)
  //   RDX <- B (Background)
  //
  // SSE register usage:
  //   XMM0:
  //   XMM1:
  //   XMM2:
  //   XMM3:
  //   XMM4:
  //   XMM5:
  //

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, result = background
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, result = foreground
        TEST      EDX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, result = foreground

        MOVD      XMM0, ECX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, EDX        // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]

        // Unpack pixels to 16-bit words using SSE4.1 zero-extension
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // Calculate Result Alpha: Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        PEXTRW    EAX, XMM0, 3     // EAX <- Fa
        PEXTRW    R8D, XMM1, 3     // R8D <- Ba
        MOV       R9D, EAX         // R9D <- Fa (save)
        XOR       EAX, 255         // EAX <- (255 - Fa)
        XOR       R8D, 255         // R8D <- (255 - Ba)
        IMUL      EAX, R8D         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       R8D, EAX
        SHR       R8D, 8
        ADD       EAX, R8D
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, 255         // EAX <- Ra (Result Alpha)

        MOV       R11D, EAX        // R11D <- Ra (save)

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       RAX, 8
        ADD       RAX, R9          // RAX = Ra * 256 + Fa
        LEA       R10, [DivMul255Table]
        MOVZX     R10D, BYTE PTR [R10 + RAX] // R10D <- Wa

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        MOVD      XMM3, R10D
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc)
        PSLLW     XMM1, 8          // XMM1 <- B * 256

        // Create 0x0080 in XMM2 for rounding (using XMM2 to avoid preservation)
        PCMPEQW   XMM2, XMM2
        PSRLW     XMM2, 15
        PSLLW     XMM2, 7

        PADDW     XMM1, XMM2       // XMM1 <- B * 256 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 256 + 128
        PSRLW     XMM0, 8

        // Correct the Alpha channel: Insert the pre-calculated Ra
        PINSRW    XMM0, R11D, 3    // XMM0.word[3] <- Ra

        PXOR      XMM2, XMM2       // Zero
        PACKUSWB  XMM0, XMM2
        MOVD      EAX, XMM0        // Result color in EAX
        JMP       @Exit

@ReturnB:
        MOV       EAX, EDX
        JMP       @Exit

@ReturnF:
        MOV       EAX, ECX
@Exit:
{$ifend}

end;
{$ifend}


//------------------------------------------------------------------------------
// MergeMem_SSE2_Table_Sanyin_6
//
// - MergeMem version of MergeReg_SSE2_Table_Sanyin_6.
//
// - Nothing is stored when the foreground is completely transparent.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeMem_SSE2_Table_Sanyin_6(F: TColor32; var B: TColor32);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       ECX, [EDX]       // ECX <- B
        TEST      ECX, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, ECX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // InvW = MergeInvWeightTable[Fa * 256 + Ba]
        SHR       EAX, 16
        AND       EAX, $FF00       // EAX <- Fa * 256
        SHR       ECX, 24          // ECX <- Ba
        ADD       EAX, ECX
        XOR       ECX, 255         // ECX <- 255 - Ba
        MOVZX     EAX, BYTE PTR [EAX + MergeInvWeightTable]
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [InvW InvW InvW InvW]

        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        PEXTRW    EAX, XMM0, 3     // EAX <- Fa
        XOR       EAX, 255
        IMUL      EAX, ECX
        ADD       EAX, 128
        MOV       ECX, EAX
        SHR       ECX, 8
        ADD       EAX, ECX
        SHR       EAX, 8
        XOR       EAX, 255         // EAX <- Ra

        // Rc = (Fc * 256 + 128 + (Bc - Fc) * InvW) shr 8
        PSUBW     XMM1, XMM0
        PMULLW    XMM1, XMM3
        PSLLW     XMM0, 8
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PINSRW    XMM0, EAX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0
        RET

@StoreF:
        MOV       [EDX], EAX
@Exit:

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       R8D, [RDX]       // R8D <- B
        TEST      R8D, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, R8D
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // InvW = MergeInvWeightTable[Fa * 256 + Ba]
        MOV       EAX, ECX
        SHR       EAX, 16
        AND       EAX, $FF00       // EAX <- Fa * 256
        SHR       ECX, 24          // ECX <- Fa
        SHR       R8D, 24          // R8D <- Ba
        ADD       EAX, R8D
        LEA       R10, [MergeInvWeightTable]
        MOVZX     EAX, BYTE PTR [R10 + RAX]
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [InvW InvW InvW InvW]

        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       ECX, 255
        XOR       R8D, 255
        IMUL      ECX, R8D
        ADD       ECX, 128
        MOV       R8D, ECX
        SHR       R8D, 8
        ADD       ECX, R8D
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Fc * 256 + 128 + (Bc - Fc) * InvW) shr 8
        PSUBW     XMM1, XMM0
        PMULLW    XMM1, XMM3
        PSLLW     XMM0, 8
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PINSRW    XMM0, ECX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
        RET

@StoreF:
        MOV       [RDX], ECX
@Exit:
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeMem_SSE41_Table_Sanyin_6
//
// - MergeMem version of MergeReg_SSE41_Table_Sanyin_6.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure MergeMem_SSE41_Table_Sanyin_6(F: TColor32; var B: TColor32);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       ECX, [EDX]       // ECX <- B
        TEST      ECX, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, ECX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // InvW = MergeInvWeightTable[Fa * 256 + Ba]
        SHR       EAX, 16
        AND       EAX, $FF00       // EAX <- Fa * 256
        SHR       ECX, 24          // ECX <- Ba
        ADD       EAX, ECX
        XOR       ECX, 255         // ECX <- 255 - Ba
        MOVZX     EAX, BYTE PTR [EAX + MergeInvWeightTable]
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [InvW InvW InvW InvW]

        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        PEXTRW    EAX, XMM0, 3     // EAX <- Fa
        XOR       EAX, 255
        IMUL      EAX, ECX
        ADD       EAX, 128
        MOV       ECX, EAX
        SHR       ECX, 8
        ADD       EAX, ECX
        SHR       EAX, 8
        XOR       EAX, 255         // EAX <- Ra

        // Rc = (Fc * 256 + 128 + (Bc - Fc) * InvW) shr 8
        PSUBW     XMM1, XMM0
        PMULLW    XMM1, XMM3
        PSLLW     XMM0, 8
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, EAX, 3     // Alpha <- Ra
        MOVD      [EDX], XMM0
        RET

@StoreF:
        MOV       [EDX], EAX
@Exit:

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       R8D, [RDX]       // R8D <- B
        TEST      R8D, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, R8D
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // InvW = MergeInvWeightTable[Fa * 256 + Ba]
        MOV       EAX, ECX
        SHR       EAX, 16
        AND       EAX, $FF00       // EAX <- Fa * 256
        SHR       ECX, 24          // ECX <- Fa
        SHR       R8D, 24          // R8D <- Ba
        ADD       EAX, R8D
        LEA       R10, [MergeInvWeightTable]
        MOVZX     EAX, BYTE PTR [R10 + RAX]
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [InvW InvW InvW InvW]

        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       ECX, 255
        XOR       R8D, 255
        IMUL      ECX, R8D
        ADD       ECX, 128
        MOV       R8D, ECX
        SHR       R8D, 8
        ADD       ECX, R8D
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Fc * 256 + 128 + (Bc - Fc) * InvW) shr 8
        PSUBW     XMM1, XMM0
        PMULLW    XMM1, XMM3
        PSLLW     XMM0, 8
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      [RDX], XMM0
        RET

@StoreF:
        MOV       [RDX], ECX
@Exit:
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeMem_SSE2_Sanyin_6
//
// - MergeMem version of MergeReg_SSE2_Sanyin_6.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure MergeMem_SSE2_Sanyin_6(F: TColor32; var B: TColor32);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       ECX, [EDX]       // ECX <- B
        TEST      ECX, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, ECX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       EAX, 24          // EAX <- Fa
        SHR       ECX, 24          // ECX <- Ba
        XOR       EAX, 255
        XOR       ECX, 255
        IMUL      ECX, EAX         // ECX <- P = (255 - Fa) * (255 - Ba)
        XOR       EAX, 255         // EAX <- Fa
        IMUL      EAX, EAX, 65280  // EAX <- Fa * 256 * 255
        MOVD      XMM2, EAX
        MOV       EAX, 65025
        SUB       EAX, ECX         // EAX <- 255 * RaExact = 65025 - P
        MOVD      XMM3, EAX

        // W = Round(Fa * 256 * 255 / (65025 - P))
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (1..256)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EAX, ECX
        SHR       EAX, 8
        ADD       ECX, EAX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Bc * 256 + 128 + (Fc - Bc) * W) shr 8
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PINSRW    XMM0, ECX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0
        RET

@StoreF:
        MOV       [EDX], EAX
@Exit:

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       R8D, [RDX]       // R8D <- B
        TEST      R8D, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, R8D
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       ECX, 24          // ECX <- Fa
        SHR       R8D, 24          // R8D <- Ba
        IMUL      EAX, ECX, 65280  // EAX <- Fa * 256 * 255
        XOR       ECX, 255
        XOR       R8D, 255
        IMUL      ECX, R8D         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       R9D, 65025
        SUB       R9D, ECX         // R9D <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 256 * 255 / (65025 - P))
        MOVD      XMM2, EAX
        MOVD      XMM3, R9D
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (1..256)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       R8D, ECX
        SHR       R8D, 8
        ADD       ECX, R8D
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Bc * 256 + 128 + (Fc - Bc) * W) shr 8
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PINSRW    XMM0, ECX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
        RET

@StoreF:
        MOV       [RDX], ECX
@Exit:
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeMem_SSE41_Sanyin_6
//
// - MergeMem version of MergeReg_SSE41_Sanyin_6.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure MergeMem_SSE41_Sanyin_6(F: TColor32; var B: TColor32);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       ECX, [EDX]       // ECX <- B
        TEST      ECX, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, ECX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       EAX, 24          // EAX <- Fa
        SHR       ECX, 24          // ECX <- Ba
        XOR       EAX, 255
        XOR       ECX, 255
        IMUL      ECX, EAX         // ECX <- P = (255 - Fa) * (255 - Ba)
        XOR       EAX, 255         // EAX <- Fa
        IMUL      EAX, EAX, 65280  // EAX <- Fa * 256 * 255
        MOVD      XMM2, EAX
        MOV       EAX, 65025
        SUB       EAX, ECX         // EAX <- 255 * RaExact = 65025 - P
        MOVD      XMM3, EAX

        // W = Round(Fa * 256 * 255 / (65025 - P))
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (1..256)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EAX, ECX
        SHR       EAX, 8
        ADD       ECX, EAX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Bc * 256 + 128 + (Fc - Bc) * W) shr 8
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      [EDX], XMM0
        RET

@StoreF:
        MOV       [EDX], EAX
@Exit:

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       R8D, [RDX]       // R8D <- B
        TEST      R8D, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, R8D
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       ECX, 24          // ECX <- Fa
        SHR       R8D, 24          // R8D <- Ba
        IMUL      EAX, ECX, 65280  // EAX <- Fa * 256 * 255
        XOR       ECX, 255
        XOR       R8D, 255
        IMUL      ECX, R8D         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       R9D, 65025
        SUB       R9D, ECX         // R9D <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 256 * 255 / (65025 - P))
        MOVD      XMM2, EAX
        MOVD      XMM3, R9D
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (1..256)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       R8D, ECX
        SHR       R8D, 8
        ADD       ECX, R8D
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Bc * 256 + 128 + (Fc - Bc) * W) shr 8
        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PSLLW     XMM1, 8
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      [RDX], XMM0
        RET

@StoreF:
        MOV       [RDX], ECX
@Exit:
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeMem_SSE41_Sanyin_4
//
// - MergeMem version of MergeReg_SSE41_Sanyin_4.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure MergeMem_SSE41_Sanyin_4(F: TColor32; var B: TColor32);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       ECX, [EDX]       // ECX <- B
        TEST      ECX, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, ECX
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       EAX, 24          // EAX <- Fa
        SHR       ECX, 24          // ECX <- Ba
        XOR       EAX, 255
        XOR       ECX, 255
        IMUL      ECX, EAX         // ECX <- P = (255 - Fa) * (255 - Ba)
        XOR       EAX, 255         // EAX <- Fa
        IMUL      EAX, EAX, 4177920 // EAX <- Fa * 255 * 16384
        MOVD      XMM2, EAX
        MOV       EAX, 65025
        SUB       EAX, ECX         // EAX <- 255 * RaExact = 65025 - P
        MOVD      XMM3, EAX

        // W = Round(Fa * 255 * 16384 / (65025 - P))
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EAX, ECX
        SHR       EAX, 8
        ADD       ECX, EAX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      [EDX], XMM0
        RET

@StoreF:
        MOV       [EDX], EAX
@Exit:

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       R8D, [RDX]       // R8D <- B
        TEST      R8D, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, R8D
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       ECX, 24          // ECX <- Fa
        SHR       R8D, 24          // R8D <- Ba
        IMUL      EAX, ECX, 4177920 // EAX <- Fa * 255 * 16384
        XOR       ECX, 255
        XOR       R8D, 255
        IMUL      ECX, R8D         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       R9D, 65025
        SUB       R9D, ECX         // R9D <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 255 * 16384 / (65025 - P))
        MOVD      XMM2, EAX
        MOVD      XMM3, R9D
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       R8D, ECX
        SHR       R8D, 8
        ADD       ECX, R8D
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1

        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      [RDX], XMM0
        RET

@StoreF:
        MOV       [RDX], ECX
@Exit:
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeMem_SSE2_Sanyin_4
//
// - MergeMem version of MergeReg_SSE2_Sanyin_4.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure MergeMem_SSE2_Sanyin_4(F: TColor32; var B: TColor32);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       ECX, [EDX]       // ECX <- B
        TEST      ECX, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, ECX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       EAX, 24          // EAX <- Fa
        SHR       ECX, 24          // ECX <- Ba
        XOR       EAX, 255
        XOR       ECX, 255
        IMUL      ECX, EAX         // ECX <- P = (255 - Fa) * (255 - Ba)
        XOR       EAX, 255         // EAX <- Fa
        IMUL      EAX, EAX, 4177920 // EAX <- Fa * 255 * 16384
        MOVD      XMM2, EAX
        MOV       EAX, 65025
        SUB       EAX, ECX         // EAX <- 255 * RaExact = 65025 - P
        MOVD      XMM3, EAX

        // W = Round(Fa * 255 * 16384 / (65025 - P))
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EAX, ECX
        SHR       EAX, 8
        ADD       ECX, EAX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Bc * 32 + 16 + ((Fc - Bc) * 128 * W) shr 16) shr 5
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM0, 5

        PINSRW    XMM0, ECX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0
        RET

@StoreF:
        MOV       [EDX], EAX
@Exit:

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       R8D, [RDX]       // R8D <- B
        TEST      R8D, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, R8D
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       ECX, 24          // ECX <- Fa
        SHR       R8D, 24          // R8D <- Ba
        IMUL      EAX, ECX, 4177920 // EAX <- Fa * 255 * 16384
        XOR       ECX, 255
        XOR       R8D, 255
        IMUL      ECX, R8D         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       R9D, 65025
        SUB       R9D, ECX         // R9D <- 255 * RaExact = 65025 - P

        // W = Round(Fa * 255 * 16384 / (65025 - P))
        MOVD      XMM2, EAX
        MOVD      XMM3, R9D
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        DIVSS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $00  // XMM2 <- [W W W W]

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       R8D, ECX
        SHR       R8D, 8
        ADD       ECX, R8D
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        // Rc = (Bc * 32 + 16 + ((Fc - Bc) * 128 * W) shr 16) shr 5
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM0, 5

        PINSRW    XMM0, ECX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
        RET

@StoreF:
        MOV       [RDX], ECX
@Exit:
{$ifend}
end;
{$ifend}

//------------------------------------------------------------------------------
// MergeMem
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeMem_SSE41(F: TColor32; var B: TColor32);
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- F (Foreground)
  //   EDX <- B (Background pointer)
  //
  // SSE register usage:
  //   XMM0:
  //   XMM1:
  //   XMM2:
  //   XMM3:
  //   XMM4:
  //   XMM5:
  //   XMM6:
  //   XMM7:
  //

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, result = background (no-op)
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @Opaque          // Yes, result = foreground
        MOV       ECX, [EDX]       // ECX <- Background pixel
        TEST      ECX, $FF000000   // Background completely transparent?
        JZ        @Opaque          // Yes, result = foreground

        PUSH      EBX
        PUSH      ESI

        // Load Bias ($0080 per word)
        MOV       ESI, bias_ptr
        MOVDQA    XMM5, [ESI]

        PXOR      XMM4, XMM4       // Zero
        MOVD      XMM0, EAX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, ECX        // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]

        // Unpack pixels to 16-bit words using SSE4.1 zero-extension
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // Calculate Result Alpha: Ra = Fa + Ba * (255 - Fa) / 255
        // Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        PEXTRW    EAX, XMM0, 3     // EAX <- Fa
        PEXTRW    ECX, XMM1, 3     // ECX <- Ba
        MOV       EBX, EAX         // EBX <- Fa (save)
        XOR       EAX, $FF         // EAX <- (255 - Fa)
        XOR       ECX, $FF         // ECX <- (255 - Ba)
        IMUL      EAX, ECX         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       ECX, EAX
        SHR       ECX, 8
        ADD       EAX, ECX
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, $FF         // EAX <- Ra (Result Alpha)

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       EAX, 8
        LEA       ESI, [EAX + DivMul255Table]
        MOVZX     ESI, BYTE PTR [ESI + EBX] // ESI <- DivMul255Table[Ra, Fa] = Wa
        SHR       EAX, 8           // Restore Ra

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        // We use the approximation: ( (F - B) * Wa + B * 256 + 128 ) >> 8
        MOVD      XMM3, ESI
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc) (low 16 bits)
        // PMULLW also multiplies the alpha channel: Wa * (Fa - Ba)
        // This is not needed because we overwrite alpha later, but it doesn't hurt.
        PSLLW     XMM1, 8          // XMM1 <- B * 256
        PADDW     XMM1, XMM5       // XMM1 <- B * 256 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 256 + 128
        PSRLW     XMM0, 8

        // Correct the Alpha channel: Insert the pre-calculated Ra
        PINSRW    XMM0, EAX, 3     // XMM0.word[3] <- Ra

        PACKUSWB  XMM0, XMM4
        MOVD      [EDX], XMM0      // Store result

        POP       ESI
        POP       EBX
        JMP       @Exit

@Opaque:
        MOV       [EDX], EAX
@Exit:

{$elseif defined(TARGET_X64)}
  //
  // Parameters (x64):
  //   RCX <- F (Foreground)
  //   RDX <- B (Background pointer)
  //
  // SSE register usage:
  //   XMM0:
  //   XMM1:
  //   XMM2:
  //   XMM3:
  //   XMM4:
  //   XMM5:
  //

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, result = background (no-op)
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @Opaque          // Yes, result = foreground
        MOV       EAX, [RDX]       // EAX <- Background pixel
        TEST      EAX, $FF000000   // Background completely transparent?
        JZ        @Opaque          // Yes, result = foreground

        MOVD      XMM0, ECX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, [RDX]      // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]

        // Unpack pixels to 16-bit words using SSE4.1 zero-extension
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        // Calculate Result Alpha: Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        PEXTRW    EAX, XMM0, 3     // EAX <- Fa
        PEXTRW    R8D, XMM1, 3     // R8D <- Ba
        MOV       R9D, EAX         // R9D <- Fa (save)
        XOR       EAX, 255         // EAX <- (255 - Fa)
        XOR       R8D, 255         // R8D <- (255 - Ba)
        IMUL      EAX, R8D         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       R8D, EAX
        SHR       R8D, 8
        ADD       EAX, R8D
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, 255         // EAX <- Ra (Result Alpha)

        MOV       R11D, EAX        // R11D <- Ra (save)

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       RAX, 8
        ADD       RAX, R9          // RAX = Ra * 256 + Fa
        LEA       R10, [DivMul255Table]
        MOVZX     R10D, BYTE PTR [R10 + RAX] // R10D <- Wa

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        // We use the approximation: ( (F - B) * Wa + B * 256 + 128 ) >> 8
        MOVD      XMM3, R10D
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc) (low 16 bits)
        // PMULLW also multiplies the alpha channel: Wa * (Fa - Ba)
        // This is not needed because we overwrite alpha later, but it doesn't hurt.
        PSLLW     XMM1, 8          // XMM1 <- B * 256

        // Create 0x0080 in XMM2 for rounding (using XMM2 to avoid preservation)
        PCMPEQW   XMM2, XMM2
        PSRLW     XMM2, 15
        PSLLW     XMM2, 7

        PADDW     XMM1, XMM2       // XMM1 <- B * 256 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 256 + 128
        PSRLW     XMM0, 8

        // Correct the Alpha channel: Insert the pre-calculated Ra
        PINSRW    XMM0, R11D, 3    // XMM0.word[3] <- Ra

        PXOR      XMM2, XMM2       // Zero
        PACKUSWB  XMM0, XMM2
        MOVD      [RDX], XMM0      // Store result
        JMP       @Exit

@Opaque:
        MOV       [RDX], ECX
@Exit:
{$ifend}

end;
{$ifend}

//------------------------------------------------------------------------------
// MergeMem
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// MergeMem_SSE41_Table_Sanyin
//
// - MergeMem version of MergeReg_SSE41_Table_Sanyin.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeMem_SSE41_Table_Sanyin(F: TColor32; var B: TColor32);
asm
{$if defined(TARGET_x86)}
  // EAX = F
  // EDX = @B (pointer)

        PUSH      EBX
        MOV       EBX, [EDX]       // EBX <- B (value)

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, B stays unchanged
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, B := F
        TEST      EBX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, B := F

        MOVD      XMM0, EAX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, EBX        // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        MOV       ECX, EAX
        SHR       ECX, 24          // ECX <- Fa
        SHR       EAX, 24          // EAX <- Fa
        SHR       EBX, 24          // EBX <- Ba

        // Calculate Result Alpha: Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       EAX, 255         // EAX <- (255 - Fa)
        XOR       EBX, 255         // EBX <- (255 - Ba)
        IMUL      EAX, EBX         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       EBX, EAX
        SHR       EBX, 8
        ADD       EAX, EBX
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, 255         // EAX <- Ra (Result Alpha)
        MOVD      XMM4, EAX        // XMM4 <- stash Ra

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       EAX, 8
        ADD       EAX, ECX         // EAX = Ra * 256 + Fa
        LEA       EBX, [DivMul255Table]
        MOVZX     EAX, BYTE PTR [EBX + EAX]   // EAX <- Wa

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc)
        // Exact division by 255 (Wa is a 0..255 weight):
        // Rc = ((Bc * 255 + 128 + Wa * (Fc - Bc)) * 257) shr 16
        MOVDQA    XMM5, XMM1
        PSLLW     XMM1, 8
        PSUBW     XMM1, XMM5       // XMM1 <- B * 255
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]  // XMM1 <- B * 255 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 255 + 128
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM0 <- (XMM0 * 257) shr 16 = Round(x / 255)

        PEXTRW    EAX, XMM4, 0     // EAX <- Ra
        PINSRW    XMM0, EAX, 3
        PXOR      XMM2, XMM2
        PACKUSWB  XMM0, XMM2
        MOVD      DWORD PTR [EDX], XMM0

        POP       EBX
        RET

@ReturnB:
        POP       EBX
        RET
@ReturnF:
        MOV       DWORD PTR [EDX], EAX    // B := F
        POP       EBX
        RET

{$elseif defined(TARGET_X64)}
  // ECX = F
  // RDX = @B (pointer)

        MOV       R8D, DWORD PTR [RDX]    // R8D <- B (value)

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, B stays unchanged
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, B := F
        TEST      R8D, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, B := F

        MOV       R9D, ECX
        SHR       R9D, 24          // R9D <- Fa

        MOVD      XMM0, ECX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, R8D        // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PMOVZXBW  XMM1, XMM1       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       R8D, 24          // R8D <- Ba

        // Calculate Result Alpha: Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        MOV       EAX, R9D         // EAX <- Fa
        XOR       EAX, 255         // EAX <- (255 - Fa)
        XOR       R8D, 255         // R8D <- (255 - Ba)
        IMUL      EAX, R8D         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       R8D, EAX
        SHR       R8D, 8
        ADD       EAX, R8D
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, 255         // EAX <- Ra (Result Alpha)
        MOV       R11D, EAX        // R11D <- Ra (save)

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       RAX, 8
        ADD       RAX, R9          // RAX = Ra * 256 + Fa
        LEA       R10, [DivMul255Table]
        MOVZX     R10D, BYTE PTR [R10 + RAX] // R10D <- Wa

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        MOVD      XMM3, R10D
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc)
        // Exact division by 255 (Wa is a 0..255 weight):
        // Rc = ((Bc * 255 + 128 + Wa * (Fc - Bc)) * 257) shr 16
        MOVDQA    XMM5, XMM1
        PSLLW     XMM1, 8
        PSUBW     XMM1, XMM5       // XMM1 <- B * 255
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]  // XMM1 <- B * 255 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 255 + 128
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM0 <- (XMM0 * 257) shr 16 = Round(x / 255)

        PINSRW    XMM0, R11D, 3    // XMM0.word[3] <- Ra
        PXOR      XMM2, XMM2
        PACKUSWB  XMM0, XMM2
        MOVD      DWORD PTR [RDX], XMM0
        RET

@ReturnB:
        RET
@ReturnF:
        MOV       DWORD PTR [RDX], ECX    // B := F
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeMem_SSE41_Float_Sanyin
//
// - MergeMem version of MergeReg_SSE41_Float_Sanyin.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure MergeMem_SSE41_Float_Sanyin(F: TColor32; var B: TColor32);
const
  C255  : Single = 255.0;
  C1_255: Single = 1.0 / 255.0;
asm
{$if defined(TARGET_x86)}
  // EAX = F
  // EDX = @B (pointer)

        PUSH      EBX
        MOV       EBX, [EDX]       // EBX <- B (value)

        TEST      EAX, $FF000000
        JZ        @ReturnB
        CMP       EAX, $FF000000
        JNC       @ReturnF
        TEST      EBX, $FF000000
        JZ        @ReturnF

        MOVD      XMM0, EAX
        MOVD      XMM1, EBX
        PMOVZXBD  XMM0, XMM0
        PMOVZXBD  XMM1, XMM1
        CVTDQ2PS  XMM0, XMM0
        CVTDQ2PS  XMM1, XMM1

        MOV       ECX, EAX
        SHR       ECX, 24           // ECX <- Fa (int)
        SHR       EBX, 24           // EBX <- Ba (int)

        PXOR      XMM2, XMM2
        PXOR      XMM3, XMM3
        CVTSI2SS  XMM2, ECX
        CVTSI2SS  XMM3, EBX

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVSS     XMM4, DWORD PTR [C255]
        SUBSS     XMM4, XMM2
        MULSS     XMM4, XMM3
        MULSS     XMM4, DWORD PTR [C1_255]
        ADDSS     XMM4, XMM2

        // Wa = Fa / Ra
        MOVSS     XMM5, XMM2
        DIVSS     XMM5, XMM4

        SHUFPS    XMM5, XMM5, 0
        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM5
        ADDPS     XMM0, XMM1

        INSERTPS  XMM0, XMM4, $30   // alpha <- Ra

        CVTPS2DQ  XMM0, XMM0
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      DWORD PTR [EDX], XMM0

        POP       EBX
        RET

@ReturnB:
        POP       EBX
        RET
@ReturnF:
        MOV       DWORD PTR [EDX], EAX    // B := F
        POP       EBX
        RET

{$elseif defined(TARGET_X64)}
  // ECX = F
  // RDX = @B (pointer)

        MOV       R8D, DWORD PTR [RDX]    // R8D <- B (value)

        TEST      ECX, $FF000000
        JZ        @ReturnB
        CMP       ECX, $FF000000
        JNC       @ReturnF
        TEST      R8D, $FF000000
        JZ        @ReturnF

        MOVD      XMM0, ECX
        MOVD      XMM1, R8D
        PMOVZXBD  XMM0, XMM0
        PMOVZXBD  XMM1, XMM1
        CVTDQ2PS  XMM0, XMM0
        CVTDQ2PS  XMM1, XMM1

        MOV       R9D, ECX
        SHR       R9D, 24           // R9D <- Fa (int)
        SHR       R8D, 24           // R8D <- Ba (int)

        PXOR      XMM2, XMM2
        PXOR      XMM3, XMM3
        CVTSI2SS  XMM2, R9D
        CVTSI2SS  XMM3, R8D

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVSS     XMM4, DWORD PTR [C255]
        SUBSS     XMM4, XMM2
        MULSS     XMM4, XMM3
        MULSS     XMM4, DWORD PTR [C1_255]
        ADDSS     XMM4, XMM2

        // Wa = Fa / Ra
        MOVSS     XMM5, XMM2
        DIVSS     XMM5, XMM4

        SHUFPS    XMM5, XMM5, 0
        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM5
        ADDPS     XMM0, XMM1

        INSERTPS  XMM0, XMM4, $30

        CVTPS2DQ  XMM0, XMM0
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      DWORD PTR [RDX], XMM0
        RET

@ReturnB:
        RET
@ReturnF:
        MOV       DWORD PTR [RDX], ECX    // B := F
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeMem_SSE2_Table_Sanyin
//
// - MergeMem version of MergeReg_SSE2_Table_Sanyin.
//------------------------------------------------------------------------------
procedure MergeMem_SSE2_Table_Sanyin(F: TColor32; var B: TColor32);
asm
{$if defined(TARGET_x86)}
  // EAX = F
  // EDX = @B (pointer)

        PUSH      EBX
        MOV       EBX, [EDX]       // EBX <- B (value)

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, B stays unchanged
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, B := F
        TEST      EBX, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, B := F

        PXOR      XMM2, XMM2       // XMM2 <- zero (used for unpack + final pack)
        MOVD      XMM0, EAX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, EBX        // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        MOV       ECX, EAX
        SHR       ECX, 24          // ECX <- Fa
        SHR       EAX, 24          // EAX <- Fa
        SHR       EBX, 24          // EBX <- Ba

        // Calculate Result Alpha: Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        XOR       EAX, 255         // EAX <- (255 - Fa)
        XOR       EBX, 255         // EBX <- (255 - Ba)
        IMUL      EAX, EBX         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       EBX, EAX
        SHR       EBX, 8
        ADD       EAX, EBX
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, 255         // EAX <- Ra (Result Alpha)
        MOVD      XMM4, EAX        // XMM4 <- stash Ra

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       EAX, 8
        ADD       EAX, ECX         // EAX = Ra * 256 + Fa
        LEA       EBX, [DivMul255Table]
        MOVZX     EAX, BYTE PTR [EBX + EAX]   // EAX <- Wa

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc)
        // Exact division by 255 (Wa is a 0..255 weight):
        // Rc = ((Bc * 255 + 128 + Wa * (Fc - Bc)) * 257) shr 16
        MOVDQA    XMM5, XMM1
        PSLLW     XMM1, 8
        PSUBW     XMM1, XMM5       // XMM1 <- B * 255
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]  // XMM1 <- B * 255 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 255 + 128
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM0 <- (XMM0 * 257) shr 16 = Round(x / 255)

        PEXTRW    EAX, XMM4, 0     // EAX <- Ra
        PINSRW    XMM0, EAX, 3
        PACKUSWB  XMM0, XMM2       // XMM2 is still 0
        MOVD      DWORD PTR [EDX], XMM0

        POP       EBX
        RET

@ReturnB:
        POP       EBX
        RET
@ReturnF:
        MOV       DWORD PTR [EDX], EAX    // B := F
        POP       EBX
        RET

{$elseif defined(TARGET_X64)}
  // ECX = F
  // RDX = @B (pointer)

        MOV       R8D, DWORD PTR [RDX]    // R8D <- B (value)

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @ReturnB         // Yes, B stays unchanged
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @ReturnF         // Yes, B := F
        TEST      R8D, $FF000000   // Background completely transparent?
        JZ        @ReturnF         // Yes, B := F

        MOV       R9D, ECX
        SHR       R9D, 24          // R9D <- Fa

        PXOR      XMM2, XMM2       // XMM2 <- zero (used for unpack + final pack)
        MOVD      XMM0, ECX        // XMM0 <- [0 0 0 0 | Fa Fr Fg Fb]
        MOVD      XMM1, R8D        // XMM1 <- [0 0 0 0 | Ba Br Bg Bb]
        PUNPCKLBW XMM0, XMM2       // XMM0 <- [00Fa 00Fr 00Fg 00Fb]
        PUNPCKLBW XMM1, XMM2       // XMM1 <- [00Ba 00Br 00Bg 00Bb]

        SHR       R8D, 24          // R8D <- Ba

        // Calculate Result Alpha: Ra = 255 - Round((255 - Fa) * (255 - Ba) / 255)
        MOV       EAX, R9D         // EAX <- Fa
        XOR       EAX, 255         // EAX <- (255 - Fa)
        XOR       R8D, 255         // R8D <- (255 - Ba)
        IMUL      EAX, R8D         // EAX <- (255 - Fa) * (255 - Ba) = y

        // div 255 trick: Ra = 255 - Round( y / 255 )
        ADD       EAX, 128
        MOV       R8D, EAX
        SHR       R8D, 8
        ADD       EAX, R8D
        SHR       EAX, 8           // EAX <- Round(y / 255)
        XOR       EAX, 255         // EAX <- Ra (Result Alpha)
        MOV       R11D, EAX        // R11D <- Ra (save)

        // Calculate Weight: Wa = Round(Fa * 255 / Ra)
        SHL       RAX, 8
        ADD       RAX, R9          // RAX = Ra * 256 + Fa
        LEA       R10, [DivMul255Table]
        MOVZX     R10D, BYTE PTR [R10 + RAX] // R10D <- Wa

        // Result Color: Rc = Bc + Wa * (Fc - Bc) / 255
        MOVD      XMM3, R10D
        PSHUFLW   XMM3, XMM3, $00  // XMM3 <- [Wa Wa Wa Wa]
        PSUBW     XMM0, XMM1       // XMM0 <- [Fa-Ba Fr-Br Fg-Bg Fb-Bb]
        PMULLW    XMM0, XMM3       // XMM0 <- Wa * (Fc - Bc)
        // Exact division by 255 (Wa is a 0..255 weight):
        // Rc = ((Bc * 255 + 128 + Wa * (Fc - Bc)) * 257) shr 16
        MOVDQA    XMM5, XMM1
        PSLLW     XMM1, 8
        PSUBW     XMM1, XMM5       // XMM1 <- B * 255
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]  // XMM1 <- B * 255 + 128
        PADDW     XMM0, XMM1       // XMM0 <- Wa * (Fc - Bc) + B * 255 + 128
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM0 <- (XMM0 * 257) shr 16 = Round(x / 255)

        PINSRW    XMM0, R11D, 3    // XMM0.word[3] <- Ra
        PACKUSWB  XMM0, XMM2       // XMM2 is still 0
        MOVD      DWORD PTR [RDX], XMM0
        RET

@ReturnB:
        RET
@ReturnF:
        MOV       DWORD PTR [RDX], ECX    // B := F
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeMem_SSE2_Float_Sanyin
//
// - MergeMem version of MergeReg_SSE2_Float_Sanyin.
//------------------------------------------------------------------------------
procedure MergeMem_SSE2_Float_Sanyin(F: TColor32; var B: TColor32);
const
  C255  : Single = 255.0;
  C1_255: Single = 1.0 / 255.0;
asm
{$if defined(TARGET_x86)}
  // EAX = F
  // EDX = @B (pointer)

        PUSH      EBX
        MOV       EBX, [EDX]       // EBX <- B (value)

        TEST      EAX, $FF000000
        JZ        @ReturnB
        CMP       EAX, $FF000000
        JNC       @ReturnF
        TEST      EBX, $FF000000
        JZ        @ReturnF

        PXOR      XMM6, XMM6       // XMM6 <- zero
        MOVD      XMM0, EAX
        MOVD      XMM1, EBX
        PUNPCKLBW XMM0, XMM6       // bytes -> words
        PUNPCKLWD XMM0, XMM6       // words -> dwords
        PUNPCKLBW XMM1, XMM6
        PUNPCKLWD XMM1, XMM6
        CVTDQ2PS  XMM0, XMM0
        CVTDQ2PS  XMM1, XMM1

        MOV       ECX, EAX
        SHR       ECX, 24           // ECX <- Fa (int)
        SHR       EBX, 24           // EBX <- Ba (int)

        PXOR      XMM2, XMM2
        PXOR      XMM3, XMM3
        CVTSI2SS  XMM2, ECX
        CVTSI2SS  XMM3, EBX

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVSS     XMM4, DWORD PTR [C255]
        SUBSS     XMM4, XMM2
        MULSS     XMM4, XMM3
        MULSS     XMM4, DWORD PTR [C1_255]
        ADDSS     XMM4, XMM2       // XMM4 <- Ra (float)

        // Wa = Fa / Ra
        MOVSS     XMM5, XMM2
        DIVSS     XMM5, XMM4

        SHUFPS    XMM5, XMM5, 0
        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM5
        ADDPS     XMM0, XMM1       // XMM0 <- final float color

        CVTSS2SI  EAX, XMM4        // EAX <- Ra

        CVTPS2DQ  XMM0, XMM0
        PACKSSDW  XMM0, XMM0
        PINSRW    XMM0, EAX, 3
        PACKUSWB  XMM0, XMM0
        MOVD      DWORD PTR [EDX], XMM0

        POP       EBX
        RET

@ReturnB:
        POP       EBX
        RET
@ReturnF:
        MOV       DWORD PTR [EDX], EAX    // B := F
        POP       EBX
        RET

{$elseif defined(TARGET_X64)}
  // ECX = F
  // RDX = @B (pointer)

        MOV       R8D, DWORD PTR [RDX]    // R8D <- B

        TEST      ECX, $FF000000
        JZ        @ReturnB
        CMP       ECX, $FF000000
        JNC       @ReturnF
        TEST      R8D, $FF000000
        JZ        @ReturnF

        PXOR      XMM2, XMM2       // XMM2 <- zero (XMM6 is non-volatile on x64)
        MOVD      XMM0, ECX
        MOVD      XMM1, R8D
        PUNPCKLBW XMM0, XMM2
        PUNPCKLWD XMM0, XMM2
        PUNPCKLBW XMM1, XMM2
        PUNPCKLWD XMM1, XMM2
        CVTDQ2PS  XMM0, XMM0
        CVTDQ2PS  XMM1, XMM1

        MOV       R9D, ECX
        SHR       R9D, 24           // R9D <- Fa
        SHR       R8D, 24           // R8D <- Ba

        PXOR      XMM2, XMM2
        PXOR      XMM3, XMM3
        CVTSI2SS  XMM2, R9D
        CVTSI2SS  XMM3, R8D

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVSS     XMM4, DWORD PTR [C255]
        SUBSS     XMM4, XMM2
        MULSS     XMM4, XMM3
        MULSS     XMM4, DWORD PTR [C1_255]
        ADDSS     XMM4, XMM2       // XMM4 <- Ra (float)

        // Wa = Fa / Ra
        MOVSS     XMM5, XMM2
        DIVSS     XMM5, XMM4

        SHUFPS    XMM5, XMM5, 0
        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM5
        ADDPS     XMM0, XMM1

        CVTSS2SI  EAX, XMM4        // EAX <- Ra

        CVTPS2DQ  XMM0, XMM0
        PACKSSDW  XMM0, XMM0
        PINSRW    XMM0, EAX, 3
        PACKUSWB  XMM0, XMM0
        MOVD      DWORD PTR [RDX], XMM0
        RET

@ReturnB:
        RET
@ReturnF:
        MOV       DWORD PTR [RDX], ECX    // B := F
{$ifend}
end;


//------------------------------------------------------------------------------
// MergeMem_SSE41_Float_Sanyin_2
//
// - MergeMem version of MergeReg_SSE41_Float_Sanyin_2.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeMem_SSE41_Float_Sanyin_2(F: TColor32; var B: TColor32);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       ECX, [EDX]       // ECX <- B
        TEST      ECX, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, EAX
        MOVD      XMM1, ECX
        PMOVZXBD  XMM0, XMM0       // XMM0 <- [Fa Fr Fg Fb]
        PMOVZXBD  XMM1, XMM1       // XMM1 <- [Ba Br Bg Bb]
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0       // XMM0 <- Fc - Bc

        SHR       EAX, 24          // EAX <- Fa
        SHR       ECX, 24          // ECX <- Ba
        XOR       EAX, 255
        XOR       ECX, 255
        IMUL      ECX, EAX         // ECX <- P = (255 - Fa) * (255 - Ba)
        XOR       EAX, 255         // EAX <- Fa
        IMUL      EAX, EAX, 255    // EAX <- wF = Fa * 255
        MOVD      XMM2, EAX
        MOV       EAX, 65025
        SUB       EAX, ECX         // EAX <- D = 255 * RaExact = 65025 - P
        MOVD      XMM3, EAX

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        SHUFPS    XMM2, XMM2, 0    // XMM2 <- [wF wF wF wF]
        SHUFPS    XMM3, XMM3, 0    // XMM3 <- [D D D D]
        MULPS     XMM0, XMM2
        DIVPS     XMM0, XMM3
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EAX, ECX
        SHR       EAX, 8
        ADD       ECX, EAX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        PACKUSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      [EDX], XMM0
        RET

@StoreF:
        MOV       [EDX], EAX
@Exit:

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       R8D, [RDX]       // R8D <- B
        TEST      R8D, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        MOVD      XMM0, ECX
        MOVD      XMM1, R8D
        PMOVZXBD  XMM0, XMM0       // XMM0 <- [Fa Fr Fg Fb]
        PMOVZXBD  XMM1, XMM1       // XMM1 <- [Ba Br Bg Bb]
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0       // XMM0 <- Fc - Bc

        SHR       ECX, 24          // ECX <- Fa
        SHR       R8D, 24          // R8D <- Ba
        IMUL      EAX, ECX, 255    // EAX <- wF = Fa * 255
        XOR       ECX, 255
        XOR       R8D, 255
        IMUL      ECX, R8D         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       R9D, 65025
        SUB       R9D, ECX         // R9D <- D = 255 * RaExact = 65025 - P

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        MOVD      XMM2, EAX
        MOVD      XMM3, R9D
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        SHUFPS    XMM2, XMM2, 0    // XMM2 <- [wF wF wF wF]
        SHUFPS    XMM3, XMM3, 0    // XMM3 <- [D D D D]
        MULPS     XMM0, XMM2
        DIVPS     XMM0, XMM3
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       R8D, ECX
        SHR       R8D, 8
        ADD       ECX, R8D
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        PACKUSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        PINSRB    XMM0, ECX, 3     // Alpha <- Ra
        MOVD      [RDX], XMM0
        RET

@StoreF:
        MOV       [RDX], ECX
@Exit:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeMem_SSE2_Float_Sanyin_2
//
// - MergeMem version of MergeReg_SSE2_Float_Sanyin_2.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeMem_SSE2_Float_Sanyin_2(F: TColor32; var B: TColor32);
asm
{$if defined(TARGET_x86)}
        // EAX = F
        // EDX = @B

        TEST      EAX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       EAX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       ECX, [EDX]       // ECX <- B
        TEST      ECX, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        PXOR      XMM4, XMM4
        MOVD      XMM0, EAX
        MOVD      XMM1, ECX
        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM1, XMM4
        PUNPCKLWD XMM0, XMM4       // XMM0 <- [Fa Fr Fg Fb]
        PUNPCKLWD XMM1, XMM4       // XMM1 <- [Ba Br Bg Bb]
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0       // XMM0 <- Fc - Bc

        SHR       EAX, 24          // EAX <- Fa
        SHR       ECX, 24          // ECX <- Ba
        XOR       EAX, 255
        XOR       ECX, 255
        IMUL      ECX, EAX         // ECX <- P = (255 - Fa) * (255 - Ba)
        XOR       EAX, 255         // EAX <- Fa
        IMUL      EAX, EAX, 255    // EAX <- wF = Fa * 255
        MOVD      XMM2, EAX
        MOV       EAX, 65025
        SUB       EAX, ECX         // EAX <- D = 255 * RaExact = 65025 - P
        MOVD      XMM3, EAX

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        SHUFPS    XMM2, XMM2, 0    // XMM2 <- [wF wF wF wF]
        SHUFPS    XMM3, XMM3, 0    // XMM3 <- [D D D D]
        MULPS     XMM0, XMM2
        DIVPS     XMM0, XMM3
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       EAX, ECX
        SHR       EAX, 8
        ADD       ECX, EAX
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        PACKSSDW  XMM0, XMM0
        PINSRW    XMM0, ECX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0
        RET

@StoreF:
        MOV       [EDX], EAX
@Exit:

{$elseif defined(TARGET_X64)}
        // ECX = F
        // RDX = @B

        TEST      ECX, $FF000000   // Foreground completely transparent?
        JZ        @Exit            // Yes, B stays unchanged
        CMP       ECX, $FF000000   // Foreground completely opaque?
        JNC       @StoreF          // Yes, result = foreground
        MOV       R8D, [RDX]       // R8D <- B
        TEST      R8D, $FF000000   // Background completely transparent?
        JZ        @StoreF          // Yes, result = foreground

        PXOR      XMM4, XMM4
        MOVD      XMM0, ECX
        MOVD      XMM1, R8D
        PUNPCKLBW XMM0, XMM4
        PUNPCKLBW XMM1, XMM4
        PUNPCKLWD XMM0, XMM4       // XMM0 <- [Fa Fr Fg Fb]
        PUNPCKLWD XMM1, XMM4       // XMM1 <- [Ba Br Bg Bb]
        PSUBD     XMM0, XMM1
        CVTDQ2PS  XMM0, XMM0       // XMM0 <- Fc - Bc

        SHR       ECX, 24          // ECX <- Fa
        SHR       R8D, 24          // R8D <- Ba
        IMUL      EAX, ECX, 255    // EAX <- wF = Fa * 255
        XOR       ECX, 255
        XOR       R8D, 255
        IMUL      ECX, R8D         // ECX <- P = (255 - Fa) * (255 - Ba)
        MOV       R9D, 65025
        SUB       R9D, ECX         // R9D <- D = 255 * RaExact = 65025 - P

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        MOVD      XMM2, EAX
        MOVD      XMM3, R9D
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        SHUFPS    XMM2, XMM2, 0    // XMM2 <- [wF wF wF wF]
        SHUFPS    XMM3, XMM3, 0    // XMM3 <- [D D D D]
        MULPS     XMM0, XMM2
        DIVPS     XMM0, XMM3
        CVTPS2DQ  XMM0, XMM0
        PADDD     XMM0, XMM1

        // Ra = 255 - Round(P / 255)
        ADD       ECX, 128
        MOV       R8D, ECX
        SHR       R8D, 8
        ADD       ECX, R8D
        SHR       ECX, 8
        XOR       ECX, 255         // ECX <- Ra

        PACKSSDW  XMM0, XMM0
        PINSRW    XMM0, ECX, 3     // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0
        RET

@StoreF:
        MOV       [RDX], ECX
@Exit:
{$ifend}
end;
{$ifend}



//------------------------------------------------------------------------------
// MergeLine
//------------------------------------------------------------------------------
{$if not defined(FPC)}
//------------------------------------------------------------------------------
// MergeLine_SSE41
//
// - Uses Bruce Wallace's merge formula:
//   Ra = Fa + Ba * (255 - Fa) / 255
//   Wa = Fa * 255 / Ra
//   Rc = Bc + Wa * (Fc - Bc) / 255
//
// - Uses PTEST for 4-pixel early exit (skipping transparent blocks or
//   copying opaque blocks).
//
// - Uses PMOVZXBW for unpacking of byte components to words.
//
// - Vectorizes Ra (16-bit exact div-255) and Wa (packed float DIVPS with
//   MAXPS(Ra, 1.0) to avoid 0/0 NaNs) for all 4 pixels branchlessly, avoiding
//   scalar GPR round-trips and 64 KB DivMul255Table cache thrashing.
//
// - Unrolls the main loop to process 4 pixels per iteration.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure MergeLine_SSE41(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- Src
  //   EDX <- Dst
  //   ECX <- Count
  //
  // SSE register usage:
  //   XMM0: Loaded Src 4 pixels / Temp
  //   XMM1: Loaded Dst 4 pixels / Temp
  //   XMM2: Fa / Wa (4 dwords) / Temp
  //   XMM3: Ba / Unpacked Dst / Wa broadcast
  //   XMM4: Ra (4 dwords)
  //   XMM5: Bias ($0080 per word)
  //   XMM6: Alpha Mask ($FF000000 per dword)
  //   XMM7: Unpacked Src 1&2 / Result 1&2 / Temp
  //

        TEST      ECX, ECX
        JLE       @Done

        PUSH      EBX
        PUSH      ESI
        PUSH      EDI
        PUSH      EBP

        MOVDQA    XMM5, DQWORD PTR [SSE_00800080_ALIGNED] // Bias = 128 per word
        PCMPEQD   XMM6, XMM6
        PSLLD     XMM6, 24                                // Alpha mask = $FF000000 per dword

        SUB       ECX, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [EAX]                             // Load 4 source pixels
        PTEST     XMM0, XMM6
        JZ        @Next4                                  // All 4 source pixels transparent -> skip

        MOVDQU    XMM1, [EDX]                             // Load 4 destination pixels
        JC        @Opaque4                                // All 4 source pixels opaque -> direct copy

        // --- 1. Vectorized Ra for all 4 pixels ---
        // Ra = 255 - (((255 - Fa) * (255 - Ba) + 128) * 257) >> 16
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24                                // XMM2 = [Fa4, Fa3, Fa2, Fa1] (dwords 0..255)
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24                                // XMM3 = [Ba4, Ba3, Ba2, Ba1] (dwords 0..255)

        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED] // 255 - Fa
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED] // 255 - Ba
        PMULLW    XMM4, XMM3                              // (255 - Fa) * (255 - Ba) in low 16 bits of each dword
        PADDW     XMM4, XMM5                              // + 128
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED] // * 257 >> 16 = exact Round(x / 255)
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED] // XMM4 = [Ra4, Ra3, Ra2, Ra1] (dwords 0..255)

        // --- 2. Vectorized Wa = Round(Fa * 256 / max(Ra, 1)) in [0..256] ---
        // Clamping Ra to >= 1.0 prevents 0/0 NaN when Fa = Ba = 0 (producing Wa = 0).
        CVTDQ2PS  XMM2, XMM2                              // float(Fa)
        CVTDQ2PS  XMM7, XMM4                              // float(Ra)
        MULPS     XMM2, DQWORD PTR [SSE_Float256_ALIGNED] // Fa * 256.0
        MAXPS     XMM7, DQWORD PTR [SSE_FloatOne_ALIGNED] // max(Ra, 1.0)
        DIVPS     XMM2, XMM7                              // Fa * 256.0 / Ra
        CVTPS2DQ  XMM2, XMM2                              // XMM2 = [Wa4, Wa3, Wa2, Wa1] (dwords 0..256)

        // --- 3. Blend Pixels 1 & 2: ((F - B) * Wa + B * 256 + 128) >> 8 ---
        // Modular 16-bit arithmetic stays exact because the sum is always in [128..65408].
        PMOVZXBW  XMM7, XMM0                              // Unpack Src 1&2 to 16-bit words
        PMOVZXBW  XMM3, XMM1                              // Unpack Dst 1&2 to 16-bit words
        PSUBW     XMM7, XMM3                              // F - B
        MOVDQA    XMM3, XMM2
        PSHUFB    XMM3, DQWORD PTR [SSE_BroadcastWord01_ALIGNED] // Broadcast [Wa2 | Wa1] to 4 words each
        PMULLW    XMM7, XMM3                              // (F - B) * Wa
        PMOVZXBW  XMM3, XMM1                              // Reload Dst 1&2 words from XMM1 (register-only)
        PSLLW     XMM3, 8                                 // B * 256
        PADDW     XMM3, XMM5                              // B * 256 + 128
        PADDW     XMM7, XMM3                              // (F - B) * Wa + B * 256 + 128
        PSRLW     XMM7, 8                                 // Result 1&2 RGB (words)

        // --- 4. Blend Pixels 3 & 4 ---
        PSHUFD    XMM0, XMM0, $EE                         // Move Src 3&4 to low 64 bits
        PSHUFD    XMM1, XMM1, $EE                         // Move Dst 3&4 to low 64 bits
        PMOVZXBW  XMM0, XMM0                              // Unpack Src 3&4 to 16-bit words
        PMOVZXBW  XMM3, XMM1                              // Unpack Dst 3&4 to 16-bit words
        PSHUFB    XMM2, DQWORD PTR [SSE_BroadcastWord23_ALIGNED] // Broadcast [Wa4 | Wa3] to 4 words each
        PSUBW     XMM0, XMM3                              // F - B
        PMULLW    XMM0, XMM2                              // (F - B) * Wa
        PSLLW     XMM3, 8                                 // B * 256
        PADDW     XMM3, XMM5                              // B * 256 + 128
        PADDW     XMM0, XMM3                              // (F - B) * Wa + B * 256 + 128
        PSRLW     XMM0, 8                                 // Result 3&4 RGB (words)

        // --- 5. Pack 4 pixels and splice in the 4 computed Ra values ---
        PACKUSWB  XMM7, XMM0                              // Pack 4 pixels RGB (alpha bytes discarded below)
        PSLLD     XMM4, 24                                // Shift [Ra4, Ra3, Ra2, Ra1] into alpha bytes
        MOVDQA    XMM0, XMM6                              // Copy $FF000000 mask (preserve XMM6)
        PANDN     XMM0, XMM7                              // Clear alpha bytes of packed RGB
        POR       XMM0, XMM4                              // Combine RGB with Ra
        MOVDQU    [EDX], XMM0                             // Store 4 merged pixels

@Next4:
        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4
        JZ        @Exit

@TailLoop:
        MOV       EBX, [EAX]
        TEST      EBX, $FF000000
        JZ        @TailNext
        CMP       EBX, $FF000000
        JNC       @TailOpaque

        MOVD      XMM0, EBX
        MOVD      XMM1, [EDX]
        PMOVZXBW  XMM0, XMM0
        PMOVZXBW  XMM1, XMM1
        PEXTRW    ESI, XMM0, 3     // Fa
        PEXTRW    EDI, XMM1, 3     // Ba
        MOV       EBX, ESI         // Save Fa
        XOR       ESI, $FF
        XOR       EDI, $FF
        IMUL      ESI, EDI
        ADD       ESI, 128
        MOV       EDI, ESI
        SHR       EDI, 8
        ADD       ESI, EDI
        SHR       ESI, 8
        XOR       ESI, $FF         // Ra
        MOV       EBP, ESI         // Save Ra
        SHL       ESI, 8
        ADD       ESI, EBX         // Ra*256 + Fa
        LEA       EDI, [DivMul255Table]
        MOVZX     ESI, BYTE PTR [EDI + ESI] // Wa
        MOVD      XMM2, ESI
        PSHUFLW   XMM2, XMM2, $00
        (* PMOVZXBW reads 8 bytes but there's only 4 bytes left -> Access Violation
           Seen with:
             - "W3C SVG 1.1 TestSuite\svg\animate-elem-91-t.svg"
             - "W3C SVG 1.1 TestSuite\svg\filters-displace-01-f.svg"
             - "W3C SVG 1.1 TestSuite\svg\filters-image-02-b"

        PMOVZXBW  XMM1, [EDX]      // Reload Dst unpacked
        *)
        MOVD      XMM1, [EDX]
        PMOVZXBW  XMM1, XMM1

        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PSLLW     XMM1, 8
        PADDW     XMM1, XMM5
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8
        PINSRW    XMM0, EBP, 3     // Insert Ra
        PXOR      XMM2, XMM2
        PACKUSWB  XMM0, XMM2
        MOVD      [EDX], XMM0
        JMP       @TailNext

@Opaque4:
        MOVDQU    [EDX], XMM0
        JMP       @Next4

@TailOpaque:
        MOV       [EDX], EBX

@TailNext:
        ADD       EAX, 4
        ADD       EDX, 4
        DEC       ECX
        JNZ       @TailLoop

@Exit:
        POP       EBP
        POP       EDI
        POP       ESI
        POP       EBX
@Done:

{$elseif defined(TARGET_X64)}
  //
  // Parameters (x64):
  //   RCX <- Src
  //   RDX <- Dst
  //   R8D <- Count
  //
  // SSE register usage:
  //   XMM0:  Loaded Src 4 pixels / Temp
  //   XMM1:  Loaded Dst 4 pixels / Temp
  //   XMM2:  Fa / Wa (4 dwords)
  //   XMM3:  Ba / Wa broadcast
  //   XMM4:  Ra (4 dwords)
  //   XMM5:  Bias ($0080 per word)
  //   XMM6:  Alpha Mask ($FF000000 per dword)
  //   XMM7:  Unpacked Src 1&2 / Result 1&2 / float(Ra)
  //   XMM8:  Unpacked Dst 1&2 and 3&4
  //   XMM9:  255 per dword (SSE_000000FF_ALIGNED)
  //   XMM10: 257 per word (SSE_01010101_ALIGNED)
  //   XMM11: 256.0f per lane (SSE_Float256_ALIGNED)
  //   XMM12: 1.0f per lane (SSE_FloatOne_ALIGNED)
  //   XMM13: PSHUFB mask for Wa 1&2 (SSE_BroadcastWord01_ALIGNED)
  //   XMM14: PSHUFB mask for Wa 3&4 (SSE_BroadcastWord23_ALIGNED)
  //
  // Volatile GPRs: RAX, RCX, RDX, R8, R9, R10, R11
  //
{$IFNDEF FPC}
  .SAVENV XMM6
  .SAVENV XMM7
  .SAVENV XMM8
  .SAVENV XMM9
  .SAVENV XMM10
  .SAVENV XMM11
  .SAVENV XMM12
  .SAVENV XMM13
  .SAVENV XMM14
{$ENDIF}

        TEST      R8D, R8D
        JLE       @Done

        // Preload loop-invariant SIMD constants into registers
        MOVDQA    XMM5, DQWORD PTR [RIP + SSE_00800080_ALIGNED] // Bias = 128 per word
        PCMPEQD   XMM6, XMM6
        PSLLD     XMM6, 24                                      // Alpha mask = $FF000000 per dword
        MOVDQA    XMM9, DQWORD PTR [RIP + SSE_000000FF_ALIGNED] // 255 per dword
        MOVDQA    XMM10, DQWORD PTR [RIP + SSE_01010101_ALIGNED]// 257 per word
        MOVDQA    XMM11, DQWORD PTR [RIP + SSE_Float256_ALIGNED]// 256.0f per lane
        MOVDQA    XMM12, DQWORD PTR [RIP + SSE_FloatOne_ALIGNED]// 1.0f per lane
        MOVDQA    XMM13, DQWORD PTR [RIP + SSE_BroadcastWord01_ALIGNED]// Broadcast mask for Wa 1&2
        MOVDQA    XMM14, DQWORD PTR [RIP + SSE_BroadcastWord23_ALIGNED]// Broadcast mask for Wa 3&4

        SUB       R8D, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [RCX]      // Load 4 source pixels
        PTEST     XMM0, XMM6
        JZ        @Next4           // All 4 source pixels transparent -> skip

        MOVDQU    XMM1, [RDX]      // Load 4 destination pixels
        JC        @Opaque4         // All 4 source pixels opaque -> direct copy

        // --- 1. Vectorized Ra for all 4 pixels ---
        // Ra = 255 - (((255 - Fa) * (255 - Ba) + 128) * 257) >> 16
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24         // XMM2 = [Fa4, Fa3, Fa2, Fa1] (dwords 0..255)
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24         // XMM3 = [Ba4, Ba3, Ba2, Ba1] (dwords 0..255)

        MOVDQA    XMM4, XMM2
        PXOR      XMM4, XMM9       // 255 - Fa
        PXOR      XMM3, XMM9       // 255 - Ba
        PMULLW    XMM4, XMM3       // (255 - Fa) * (255 - Ba) in low 16 bits of each dword
        PADDW     XMM4, XMM5       // + 128
        PMULHUW   XMM4, XMM10      // * 257 >> 16 = exact Round(x / 255)
        PXOR      XMM4, XMM9       // XMM4 = [Ra4, Ra3, Ra2, Ra1] (dwords 0..255)

        // --- 2. Vectorized Wa = Round(Fa * 256 / max(Ra, 1)) in [0..256] ---
        // Clamping Ra to >= 1.0 prevents 0/0 NaN when Fa = Ba = 0 (producing Wa = 0).
        CVTDQ2PS  XMM2, XMM2       // float(Fa)
        CVTDQ2PS  XMM7, XMM4       // float(Ra)
        MULPS     XMM2, XMM11      // Fa * 256.0
        MAXPS     XMM7, XMM12      // max(Ra, 1.0)
        DIVPS     XMM2, XMM7       // Fa * 256.0 / Ra
        CVTPS2DQ  XMM2, XMM2       // XMM2 = [Wa4, Wa3, Wa2, Wa1] (dwords 0..256)

        // --- 3. Blend Pixels 1 & 2: ((F - B) * Wa + B * 256 + 128) >> 8 ---
        // Modular 16-bit arithmetic stays exact because the sum is always in [128..65408].
        PMOVZXBW  XMM7, XMM0       // Unpack Src 1&2 to 16-bit words
        PMOVZXBW  XMM8, XMM1       // Unpack Dst 1&2 to 16-bit words
        MOVDQA    XMM3, XMM2
        PSHUFB    XMM3, XMM13      // Broadcast [Wa2 | Wa1] to 4 words each
        PSUBW     XMM7, XMM8       // F - B
        PMULLW    XMM7, XMM3       // (F - B) * Wa
        PSLLW     XMM8, 8          // B * 256
        PADDW     XMM8, XMM5       // B * 256 + 128
        PADDW     XMM7, XMM8       // (F - B) * Wa + B * 256 + 128
        PSRLW     XMM7, 8          // Result 1&2 RGB (words)

        // --- 4. Blend Pixels 3 & 4 ---
        PSHUFD    XMM0, XMM0, $EE  // Move Src 3&4 to low 64 bits
        PSHUFD    XMM1, XMM1, $EE  // Move Dst 3&4 to low 64 bits
        PMOVZXBW  XMM0, XMM0       // Unpack Src 3&4 to 16-bit words
        PMOVZXBW  XMM8, XMM1       // Unpack Dst 3&4 to 16-bit words
        PSHUFB    XMM2, XMM14      // Broadcast [Wa4 | Wa3] to 4 words each
        PSUBW     XMM0, XMM8       // F - B
        PMULLW    XMM0, XMM2       // (F - B) * Wa
        PSLLW     XMM8, 8          // B * 256
        PADDW     XMM8, XMM5       // B * 256 + 128
        PADDW     XMM0, XMM8       // (F - B) * Wa + B * 256 + 128
        PSRLW     XMM0, 8          // Result 3&4 RGB (words)

        // --- 5. Pack 4 pixels and splice in the 4 computed Ra values ---
        PACKUSWB  XMM7, XMM0       // Pack 4 pixels RGB (alpha bytes discarded below)
        PSLLD     XMM4, 24         // Shift [Ra4, Ra3, Ra2, Ra1] into alpha bytes
        MOVDQA    XMM0, XMM6       // Copy $FF000000 mask (preserve XMM6)
        PANDN     XMM0, XMM7       // Clear alpha bytes of packed RGB
        POR       XMM0, XMM4       // Combine RGB with Ra
        MOVDQU    [RDX], XMM0      // Store 4 merged pixels

@Next4:
        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4
        JZ        @Done

@TailLoop:
        // Scalar fallback
        MOV       EAX, [RCX]
        TEST      EAX, $FF000000
        JZ        @TailNext
        CMP       EAX, $FF000000
        JNC       @TailOpaque

        MOVD      XMM0, EAX
        MOVD      XMM1, [RDX]
        PMOVZXBW  XMM0, XMM0
        PMOVZXBW  XMM1, XMM1
        PEXTRW    R10D, XMM0, 3    // Fa
        PEXTRW    R9D, XMM1, 3     // Ba
        MOV       R11D, R10D       // Fa
        XOR       R10D, 255
        XOR       R9D, 255
        IMUL      R10D, R9D
        ADD       R10D, 128
        MOV       R9D, R10D
        SHR       R9D, 8
        ADD       R10D, R9D
        SHR       R10D, 8
        XOR       R10D, 255        // Ra in R10D
        MOV       R9D, R10D        // Save Ra
        SHL       R10D, 8
        ADD       R10D, R11D       // Ra*256 + Fa
        LEA       RAX, [DivMul255Table]
        MOVZX     EAX, BYTE PTR [RAX + R10] // Wa
        MOVD      XMM2, EAX
        PSHUFLW   XMM2, XMM2, $00
        (* PMOVZXBW reads 8 bytes but there's only 4 bytes left -> Access Violation
           See same code in x86 section.
        PMOVZXBW  XMM1, [RDX]      // Reload Dst unpacked
        *)
        MOVD      XMM1, [RDX]
        PMOVZXBW  XMM1, XMM1

        PSUBW     XMM0, XMM1
        PMULLW    XMM0, XMM2
        PSLLW     XMM1, 8
        PADDW     XMM1, XMM5
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8
        PINSRW    XMM0, R9D, 3
        PXOR      XMM2, XMM2
        PACKUSWB  XMM0, XMM2
        MOVD      [RDX], XMM0
        JMP       @TailNext

@Opaque4:
        MOVDQU    [RDX], XMM0
        JMP       @Next4

@TailOpaque:
        MOV       [RDX], EAX

@TailNext:
        ADD       RCX, 4
        ADD       RDX, 4
        DEC       R8D
        JNZ       @TailLoop

@Done:
{$else}
        RET
{$ifend}

end;
{$ifend}


//------------------------------------------------------------------------------
// MergeLine_SSE41_Float_Sanyin
//
// - Uses Bruce Wallace's merge formula in single precision:
//   Ra = Fa + Ba * (255 - Fa) / 255
//   Rc = Bc + Fa * (Fc - Bc) / Ra
//
// - Uses PTEST for 4-pixel early exit (skipping transparent blocks or
//   copying opaque blocks).
//
// - Processes 4 pixels per iteration.
//
// - 0.02 % of the pixels differ from the reference, none by more than 1.
//------------------------------------------------------------------------------
procedure MergeLine_SSE41_Float_Sanyin(Src, Dst: PColor32; Count: Integer);{$IFDEF FPC} assembler; {$IFDEF TARGET_X64}nostackframe;{$ENDIF} {$ENDIF}
asm
{$if defined(TARGET_x86)}
  // EAX = Src
  // EDX = Dst
  // ECX = Count
  // XMM6 = Fa
  // XMM7 = Ra
  // XMM0/XMM1 = Src/Dst R
  // XMM2/XMM3 = Src/Dst G
  // XMM4/XMM5 = Src/Dst B
        TEST      ECX, ECX
        JLE       @Exit

        PUSH      ESI
        PUSH      EDI
        PUSH      EBX
        MOV       ESI, EAX
        MOV       EDI, EDX
        MOV       EBX, ECX

        // EBX <- Count div 4
        // EDX <- Count mod 4
        MOV       EDX, EBX
        AND       EDX, 3
        SHR       EBX, 2

        TEST      EBX, EBX
        JZ        @CheckRemainder

@Loop4:
        MOVDQU    XMM0, [ESI]           // Load Src
        // XMM6 = $FF000000 each DWORD
        MOVDQA    XMM6, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]

        // Source alpha = 0?
        PTEST     XMM0, XMM6
        JZ        @Next4
        JC        @Opaque4

        MOVDQU    XMM1, [EDI]

        // Fa
        // XMM6 = Fa0 Fa1 Fa2 Fa3
        MOVDQA    XMM6, XMM0            // Extract alphas
        PSRLD     XMM6, 24
        CVTDQ2PS  XMM6, XMM6

        // Ba
        // XMM7 = Ba0 Ba1 Ba2 Ba3
        MOVDQA    XMM7, XMM1            // Extract alphas
        PSRLD     XMM7, 24
        CVTDQ2PS  XMM7, XMM7


        // Ra = Fa + Ba * (255 - Fa) / 255
        // XMM2 = Ba * (255 - Fa) / 255
        // XMM7 = Ra
        MOVDQA    XMM2, DQWORD PTR [SSE_255f_ALIGNED]
        SUBPS     XMM2, XMM6
        MULPS     XMM2, XMM7
        MULPS     XMM2, DQWORD PTR [SSE_INV255_FLOAT_ALIGNED]
        MOVAPS    XMM7, XMM6
        ADDPS     XMM7, XMM2            // Ra = Fa + T


        // Save Ra, before clamp
        MOVAPS    XMM2, XMM7
        //ADDPS     XMM2, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM2, XMM2
        CVTPS2DQ XMM2, XMM2
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_B4_BYTE_MASK]  // To low XMM dword
        MOVD      EAX, XMM2             // save Ra to EAX
        // Clamp Max(Ra, 1) to prevent div by zero
        MAXPS     XMM7, DQWORD PTR [SSE_FloatOne_ALIGNED]

//        // calc reciprocal (slower!)
//        MOVAPS    XMM2, DQWORD PTR [SSE_ONE_PS_ALIGNED]
//        DIVPS     XMM2, XMM7                              // XMM1 <- 1 / Ra
//        MOVAPS    XMM7, XMM2

        // Red
        // Rc = Bc + Fa * (Fc - Bc) / Ra
        //MOVDQU    XMM0, [ESI]         // Already loaded!
        PSLLD     XMM0, 8
        PSRLD     XMM0, 24
        CVTDQ2PS  XMM0, XMM0            // Convert to float

        //MOVDQU    XMM1, [EDI]         // Already loaded!
        PSLLD     XMM1, 8
        PSRLD     XMM1, 24
        CVTDQ2PS  XMM1, XMM1            // Convert to float

        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM6
        DIVPS     XMM0, XMM7 // MULPS     XMM0, XMM7  // reciprocal (slower)
        ADDPS     XMM0, XMM1

        //ADDPS     XMM0, DQWORD PTR [SSE_HALF_PS_ALIGNED]    // for trunc, slower
        //CVTTPS2DQ XMM0, XMM0                                // trunc
        CVTPS2DQ XMM0, XMM0             // Round, faster, but depends on MXCSR

        // 000000AA 000000BB 000000CC 000000DD -> 00000000 00000000 00000000 AABBCCDD
        // (Reuse SSE_PSHUFB_B4_BYTE_MASK, nothing to do with blue channel)
        PSHUFB    XMM0, DQWORD PTR [SSE_PSHUFB_B4_BYTE_MASK]

        // Green
        MOVDQU    XMM2, [ESI]
        PSLLD     XMM2, 16
        PSRLD     XMM2, 24
        CVTDQ2PS  XMM2, XMM2
        MOVDQU    XMM3, [EDI]
        PSLLD     XMM3, 16
        PSRLD     XMM3, 24
        CVTDQ2PS  XMM3, XMM3
        SUBPS     XMM2, XMM3
        MULPS     XMM2, XMM6
        DIVPS     XMM2, XMM7 //MULPS     XMM2, XMM7
        ADDPS     XMM2, XMM3
        //ADDPS     XMM2, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM2, XMM2
        CVTPS2DQ XMM2, XMM2
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_B4_BYTE_MASK]

        // Blue
        MOVDQU    XMM4, [ESI]
        PSLLD     XMM4, 24
        PSRLD     XMM4, 24
        CVTDQ2PS  XMM4, XMM4
        MOVDQU    XMM5, [EDI]
        PSLLD     XMM5, 24
        PSRLD     XMM5, 24
        CVTDQ2PS  XMM5, XMM5
        SUBPS     XMM4, XMM5
        MULPS     XMM4, XMM6
        DIVPS     XMM4, XMM7 //MULPS     XMM4, XMM7
        ADDPS     XMM4, XMM5
        //ADDPS     XMM4, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM4, XMM4
        CVTPS2DQ XMM4, XMM4
        PSHUFB    XMM4, DQWORD PTR [SSE_PSHUFB_B4_BYTE_MASK]

        // Reload Alpha (saved earlier)
        MOVD      XMM7, EAX
        // XMM0 = R0 R1 R2 R3
        // XMM2 = G0 G1 G2 G3
        // XMM4 = B0 B1 B2 B3
        // XMM7 = A0 A1 A2 A3
        PUNPCKLBW XMM4, XMM2
        PUNPCKLBW XMM0, XMM7
        PUNPCKLWD XMM4, XMM0

        MOVDQU    [EDI], XMM4
        JMP       @Next4

@Opaque4:
        // Src alpha is 255 for all 4 pixels
        MOVDQU    [EDI], XMM0

@Next4:
        ADD       ESI, 16
        ADD       EDI, 16
        DEC       EBX
        JNZ       @Loop4

        // Remainder: 1..3 pixels
@CheckRemainder:
        TEST      EDX, EDX
        JZ        @Done

@Loop1:
        MOV       EAX, [ESI]
        MOV       ECX, [EDI]

        // Src alpha
        MOV       EBX, EAX
        SHR       EBX, 24

        // alpha = 0 -> preserve destination
        TEST      EBX, EBX
        JZ        @Next1

        // alpha = 255 -> copy source
        CMP       EBX, 255
        JE        @Opaque1

        // Fa
        CVTSI2SS  XMM6, EBX

        // Ba
        MOV       EBX, ECX
        SHR       EBX, 24
        CVTSI2SS  XMM7, EBX

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVSS     XMM2, DWORD PTR [SSE_255f_ALIGNED]
        SUBSS     XMM2, XMM6
        MULSS     XMM2, XMM7
        MULSS     XMM2, DWORD PTR [SSE_INV255_FLOAT_ALIGNED]

        // Ra = Fa + T
        MOVSS     XMM7, XMM6
        ADDSS     XMM7, XMM2
        MOVSS     XMM2, XMM7
        MAXSS     XMM2, DWORD PTR [SSE_FloatOne_ALIGNED]
        MOVSS     XMM3, DWORD PTR [SSE_FloatOne_ALIGNED]
        DIVSS     XMM3, XMM2
        MOVSS     XMM2, XMM3          // XMM2 <- 1.0 / Ra

        // Blue
        MOVZX     EBX, BYTE PTR [ESI]
        MOVZX     EAX, BYTE PTR [EDI]
        CVTSI2SS  XMM0, EBX
        CVTSI2SS  XMM1, EAX
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // DIVSS     XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EBX, XMM0
        CVTSS2SI EBX, XMM0

        // Green
        MOVZX     EAX, BYTE PTR [ESI + 1]
        MOVZX     ECX, BYTE PTR [EDI + 1]
        CVTSI2SS  XMM0, EAX
        CVTSI2SS  XMM1, ECX
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // DIVSS     XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM0
        CVTSS2SI EAX, XMM0
        SHL       EAX, 8
        OR        EBX, EAX

        // Red
        MOVZX     EAX, BYTE PTR [ESI + 2]
        MOVZX     ECX, BYTE PTR [EDI + 2]
        CVTSI2SS  XMM0, EAX
        CVTSI2SS  XMM1, ECX
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // DIVSS     XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM0
        CVTSS2SI EAX, XMM0
        SHL       EAX, 16
        OR        EBX, EAX

        // Alpha
        //ADDSS     XMM7, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM7
        CVTSS2SI EAX, XMM7
        SHL       EAX, 24
        OR        EBX, EAX
        MOV       [EDI], EBX
        JMP       @Next1

@Opaque1:
        MOV       [EDI], EAX

@Next1:
        ADD       ESI, 4
        ADD       EDI, 4
        DEC       EDX
        JNZ       @Loop1

@Done:
        POP       EBX
        POP       EDI
        POP       ESI

@Exit:
{$elseif defined(TARGET_x64)}
  // RCX  = Src
  // RDX  = Dst
  // R8D  = Count

        TEST      R8D, R8D
        JLE       @Exit

        SUB       RSP, 96
        MOVDQU    [RSP], XMM6
        MOVDQU    [RSP + 16], XMM7
        MOVDQU    [RSP + 32], XMM8
        MOVDQU    [RSP + 48], XMM9
        MOVDQU    [RSP + 64], XMM10
        MOVDQU    [RSP + 80], XMM11
          //.SAVENV XMM6
          //.SAVENV XMM7
          //.SAVENV XMM8
          //.SAVENV XMM9
          //.SAVENV XMM10
          //.SAVENV XMM11

        // R8D <- Count div 4, R9D <- Count mod 4
        MOV       R9D, R8D
        AND       R9D, 3
        SHR       R8D, 2

        TEST      R8D, R8D
        JZ        @CheckRemainder

        // XMM9 = $FF000000 each dword
        MOVDQA XMM9, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]

@Loop4:
        // Load Src
        MOVDQU    XMM0, [RCX]
        MOVDQA    XMM10, XMM0

        // Source alpha = 0?
        PTEST     XMM0, XMM9
        JZ        @Next4
        JC        @Opaque4

        MOVDQU    XMM1, [RDX]
        MOVDQA    XMM11, XMM1

        // Fa
        // XMM6 = Fa0 Fa1 Fa2 Fa3
        MOVDQA    XMM6, XMM0            // Extract alphas
        PSRLD     XMM6, 24
        CVTDQ2PS  XMM6, XMM6

        // Ba
        // XMM7 = Ba0 Ba1 Ba2 Ba3
        MOVDQA    XMM7, XMM1            // Extract alphas
        PSRLD     XMM7, 24
        CVTDQ2PS  XMM7, XMM7

        // Ra = Fa + Ba * (255 - Fa) / 255
        // XMM2 =  Ba * (255 - Fa) / 255
        // XMM7 = Ra
        MOVDQA    XMM2, DQWORD PTR [SSE_255f_ALIGNED]
        SUBPS     XMM2, XMM6
        MULPS     XMM2, XMM7
        MULPS     XMM2, DQWORD PTR [SSE_INV255_FLOAT_ALIGNED]
        MOVAPS    XMM7, XMM6
        ADDPS     XMM7, XMM2            // Ra = Fa + T

        // Save Ra, before clamp
        MOVAPS    XMM1, XMM7
        //ADDPS     XMM1, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM1, XMM1
        CVTPS2DQ XMM1, XMM1
        PSHUFB    XMM1, DQWORD PTR [SSE_PSHUFB_B4_BYTE_MASK]
        MOVAPS    XMM8, XMM1            // XMM8 <- Ra
        // Clamp Max(Ra, 1) to prevent div by zero
        MAXPS     XMM7, DQWORD PTR [SSE_FloatOne_ALIGNED]

        // calc reciprocal
//        MOVAPS    XMM1, DQWORD PTR [SSE_ONE_PS_ALIGNED]
//        DIVPS     XMM1, XMM7                              // XMM1 <- 1 / Ra
//        MOVAPS    XMM7, XMM1

        // Red
        // Rc = Bc + Fa * (Fc - Bc) / Ra
        //MOVDQU    XMM0, [RCX]         // Already loaded!
        PSLLD     XMM0, 8
        PSRLD     XMM0, 24
        CVTDQ2PS  XMM0, XMM0            // Convert to float
        //MOVDQU    XMM1, [RDX]         // Already loaded!
        MOVDQA    XMM1, XMM11
        PSLLD     XMM1, 8
        PSRLD     XMM1, 24
        CVTDQ2PS  XMM1, XMM1            // Convert to float
        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM6
        DIVPS     XMM0, XMM7 // MULPS     XMM0, XMM7                  // multiply by reciprocal, instead of DIVPS     XMM0, XMM7
        ADDPS     XMM0, XMM1
        //ADDPS     XMM0, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM0, XMM0
        CVTPS2DQ XMM0, XMM0
        // 000000AA 000000BB 000000CC 000000DD -> 00000000 00000000 00000000 AABBCCDD
        // (Reuse SSE_PSHUFB_B4_BYTE_MASK, nothing to do with blue channel)
        PSHUFB    XMM0, DQWORD PTR [SSE_PSHUFB_B4_BYTE_MASK]


        // Green
        //MOVDQU    XMM2, [RCX]
        MOVDQA    XMM2, XMM10           // Already in XMM10
        PSLLD     XMM2, 16
        PSRLD     XMM2, 24
        CVTDQ2PS  XMM2, XMM2
        //MOVDQU    XMM3, [RDX]
        MOVDQA    XMM3, XMM11
        PSLLD     XMM3, 16
        PSRLD     XMM3, 24
        CVTDQ2PS  XMM3, XMM3
        SUBPS     XMM2, XMM3
        MULPS     XMM2, XMM6
        DIVPS     XMM2, XMM7 // MULPS     XMM2, XMM7                  // multiply by reciprocal, instead of DIVPS
        ADDPS     XMM2, XMM3
        //ADDPS     XMM2, DQWORD PTR [SSE_HALF_PS_ALIGNED]              // Add 0.5 before truncating
        //CVTTPS2DQ XMM2, XMM2                                          // Truncate
        CVTPS2DQ  XMM2, XMM2 // faster?
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_B4_BYTE_MASK]


        // BLUE
        //MOVDQU    XMM4, [RCX]
        MOVDQA    XMM4, XMM10           // Already in XMM10
        PSLLD     XMM4, 24
        PSRLD     XMM4, 24
        CVTDQ2PS  XMM4, XMM4
        //MOVDQU    XMM5, [RDX]
        MOVDQA    XMM5, XMM11           // Already in XMM11
        PSLLD     XMM5, 24
        PSRLD     XMM5, 24
        CVTDQ2PS  XMM5, XMM5
        SUBPS     XMM4, XMM5
        MULPS     XMM4, XMM6
        DIVPS     XMM4, XMM7 // MULPS     XMM4, XMM7                  // multiply by reciprocal, instead of DIVPS     XMM4, XMM7
        ADDPS     XMM4, XMM5
        //ADDPS     XMM4, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM4, XMM4
        CVTPS2DQ XMM4, XMM4
        PSHUFB    XMM4, DQWORD PTR [SSE_PSHUFB_B4_BYTE_MASK]
        // Reload Alpha (saved earlier)
        MOVAPS    XMM7, XMM8

        // XMM0 = R0 R1 R2 R3
        // XMM2 = G0 G1 G2 G3
        // XMM4 = B0 B1 B2 B3
        // XMM7 = A0 A1 A2 A3
        PUNPCKLBW XMM4, XMM2
        PUNPCKLBW XMM0, XMM7
        PUNPCKLWD XMM4, XMM0

        MOVDQU    [RDX], XMM4
        JMP       @Next4

@Opaque4:
        // Src alpha = 255 for all 4 pixels.
        MOVDQU    [RDX], XMM0

@Next4:
        ADD       RCX, 16
        ADD       RDX, 16
        DEC       R8D
        JNZ       @Loop4

  // Remainder: 1..3 pixels
@CheckRemainder:
        TEST      R9D, R9D
        JZ        @Done

@Loop1:
        MOV       EAX, [RCX]
        MOV       R8D, [RDX]

        // Src alpha
        MOV       R11D, EAX
        SHR       R11D, 24

        // Alpha = 0 -> preserve destination
        TEST      R11D, R11D
        JZ        @Next1

        // Alpha = 255 -> copy source
        CMP       R11D, 255
        JE        @Opaque1

        // Fa
        CVTSI2SS  XMM6, R11D

        // Ba
        MOV       R11D, R8D
        SHR       R11D, 24
        CVTSI2SS  XMM7, R11D

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVSS     XMM2, DWORD PTR [SSE_255f_ALIGNED]
        SUBSS     XMM2, XMM6
        MULSS     XMM2, XMM7
        MULSS     XMM2, DWORD PTR [SSE_INV255_FLOAT_ALIGNED]

        // Ra = Fa + T
        MOVSS     XMM7, XMM6
        ADDSS     XMM7, XMM2
        MOVSS     XMM2, XMM7
        MAXSS     XMM2, DWORD PTR [SSE_FloatOne_ALIGNED]
        MOVSS     XMM3, DWORD PTR [SSE_FloatOne_ALIGNED]
        DIVSS     XMM3, XMM2
        MOVSS     XMM2, XMM3                  // XMM2 <- 1.0 / Ra

        // Blue
        MOVZX     R11D, BYTE PTR [RCX]
        MOVZX     EAX, BYTE PTR [RDX]
        CVTSI2SS  XMM0, R11D
        CVTSI2SS  XMM1, EAX
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // instead of DIVSS XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI R11D, XMM0
        CVTSS2SI R11D, XMM0

        // Green
        MOVZX     EAX, BYTE PTR [RCX + 1]
        MOVZX     R8D, BYTE PTR [RDX + 1]
        CVTSI2SS  XMM0, EAX
        CVTSI2SS  XMM1, R8D
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // instead of DIVSS XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM0
        CVTSS2SI EAX, XMM0
        SHL       EAX, 8
        OR        R11D, EAX

        // Red
        MOVZX     EAX, BYTE PTR [RCX + 2]
        MOVZX     R8D, BYTE PTR [RDX + 2]
        CVTSI2SS  XMM0, EAX
        CVTSI2SS  XMM1, R8D
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // instead of DIVSS XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM0
        CVTSS2SI EAX, XMM0
        SHL       EAX, 16
        OR        R11D, EAX

        // Alpha
        //ADDSS     XMM7, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM7
        CVTSS2SI EAX, XMM7
        SHL       EAX, 24
        OR        R11D, EAX
        MOV       [RDX], R11D
        JMP       @Next1

@Opaque1:
        MOV       [RDX], EAX

@Next1:
        ADD       RCX, 4
        ADD       RDX, 4
        DEC       R9D
        JNZ       @Loop1

@Done:
        MOVDQU    XMM6, [RSP]
        MOVDQU    XMM7, [RSP + 16]
        MOVDQU    XMM8, [RSP + 32]
        MOVDQU    XMM9, [RSP + 48]
        MOVDQU    XMM10, [RSP + 64]
        MOVDQU    XMM11, [RSP + 80]
        ADD       RSP, 96

@Exit:
{$ifend}
end;


{$if not defined(FPC)}
//------------------------------------------------------------------------------
// MergeLine_SSE41_Table_Sanyin
//
// - Uses Bruce Wallace's merge formula:
//   Ra = Fa + Ba * (255 - Fa) / 255
//   Wa = Fa * 255 / Ra
//   Rc = Bc + Wa * (Fc - Bc) / 255
//
// - Wa is read from DivMul255Table.
//
// - Processes 2 pixels per iteration.
//
// - 16.8 % of the pixels differ from the reference, 0.1 % by more than 1.
//------------------------------------------------------------------------------
procedure MergeLine_SSE41_Table_Sanyin(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_X86)}
  // EAX = Src
  // EDX = Dst
  // ECX = Count
  // Ra = Result Alpha
  // Wa = Weight
        CMP       ECX, 0
        JLE       @Exit
        PUSH      EDI
        PUSH      EBX
        PUSH      ESI
        MOV       EDI, ECX

        MOVDQA    XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PXOR      XMM7, XMM7

        CMP       EDI, 2
        JL        @Tail
@Loop2:
        MOVQ      XMM2, QWORD PTR [EAX]      // F (2 pixels)
        MOVQ      XMM3, QWORD PTR [EDX]      // B (2 pixels)
        PUNPCKLBW XMM2, XMM7
        PUNPCKLBW XMM3, XMM7

        PSHUFLW   XMM4, XMM2, $FF            // Fa, pixel 1
        PSHUFHW   XMM4, XMM4, $FF            // Fa, pixel 2
        PSHUFLW   XMM6, XMM3, $FF            // Ba, pixel 1
        PSHUFHW   XMM6, XMM6, $FF            // Ba, pixel 2

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVDQA    XMM5, XMM0
        PSUBW     XMM5, XMM4                 // 255 - Fa
        PMULLW    XMM5, XMM6                 // (255 - Fa) * Ba
        PADDW     XMM5, XMM1                 // + 128 (round)
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]  // div 255
        MOVDQA    XMM6, XMM5
        PADDW     XMM6, XMM4                 // XMM6 = Ra (Result Alpha)

        // Wa1 = DivMul255Table[Ra1, Fa1]
        PEXTRW    ECX, XMM6, 0
        PEXTRW    ESI, XMM4, 0
        SHL       ECX, 8
        ADD       ECX, ESI
        MOVZX     ECX, BYTE PTR [DivMul255Table + ECX]

        // Wa2 = DivMul255Table[Ra2, Fa2]
        PEXTRW    EBX, XMM6, 4
        PEXTRW    ESI, XMM4, 4
        SHL       EBX, 8
        ADD       EBX, ESI
        MOVZX     EBX, BYTE PTR [DivMul255Table + EBX]

        MOVD      XMM5, ECX
        PINSRW    XMM5, EBX, 4
        PSHUFLW   XMM5, XMM5, 0
        PSHUFHW   XMM5, XMM5, 0              // XMM5 = Wa (both pixels)

        // Result color: Round((F * Wa + B * (255 - Wa)) / 255 )
        MOVDQA    XMM4, XMM0
        PSUBW     XMM4, XMM5                 // XMM4 = InvWa = 255 - Wa

        PMULLW    XMM2, XMM5                 // XMM2 = F * Wa
        PMULLW    XMM3, XMM4                 // XMM3 = B * InvWa
        PADDW     XMM2, XMM3                 // XMM2 = Sum = F * Wa + B * InvWa
        PADDW     XMM2, XMM1                 // + 128 (round)
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM2 = Round(Sum / 255)

        MOVDQA    XMM4, XMM2                 // Result color
        PBLENDW   XMM4, XMM6, $88            // insert exact Ra
        PACKUSWB  XMM4, XMM7                 // words to bytes

        MOVQ      QWORD PTR [EDX], XMM4      // store 2 merged pixels
        ADD       EAX, 8
        ADD       EDX, 8
        SUB       EDI, 2
        CMP       EDI, 2
        JGE     @Loop2

@Tail:
        CMP       EDI, 1
        JL        @ExitPop
        MOVD      XMM2, DWORD PTR [EAX]      // F (1 pixel)
        MOVD      XMM3, DWORD PTR [EDX]      // B (1 pixel)
        PUNPCKLBW XMM2, XMM7
        PUNPCKLBW XMM3, XMM7

        PSHUFLW   XMM4, XMM2, $FF            // Fa
        PSHUFLW   XMM6, XMM3, $FF            // Ba

        MOVDQA    XMM5, XMM0
        PSUBW     XMM5, XMM4
        PMULLW    XMM5, XMM6
        PADDW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        MOVDQA    XMM6, XMM5
        PADDW     XMM6, XMM4                 // Ra

        PEXTRW    ECX, XMM6, 0
        PEXTRW    ESI, XMM4, 0
        SHL       ECX, 8
        ADD       ECX, ESI
        MOVZX     ECX, BYTE PTR [DivMul255Table + ECX]   // Wa

        MOVD      XMM5, ECX
        PSHUFLW   XMM5, XMM5, 0

        // Rc: Round((F * Wa + B * (255 - Wa)) / 255 )
        MOVDQA    XMM4, XMM0
        PSUBW     XMM4, XMM5                 // InvWa = 255 - Wa

        PMULLW    XMM2, XMM5                 // F * Wa
        PMULLW    XMM3, XMM4                 // B * InvWa
        PADDW     XMM2, XMM3                 // Sum
        PADDW     XMM2, XMM1                 // + 128
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]  // Round(Sum / 255)

        MOVDQA    XMM4, XMM2
        PBLENDW   XMM4, XMM6, $88
        PACKUSWB  XMM4, XMM7
        MOVD    DWORD PTR [EDX], XMM4        // store 1 merged pixel
@ExitPop:
        POP       ESI
        POP       EBX
        POP       EDI
@Exit:

{$elseif defined(TARGET_X64)}
        .SAVENV   XMM6
        .SAVENV   XMM7
  // RCX = Src (Foreground)
  // RDX = Dst (Background)
  // R8D = Count
  // Ra = Result Alpha
  // Wa = Weight
        CMP       R8D, 0
        JLE       @Exit

        LEA       R9, DivMul255Table
        MOVDQA    XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PXOR      XMM7, XMM7

        CMP       R8D, 2
        JL        @Tail
@Loop2:
        MOVQ      XMM2, QWORD PTR [RCX]      // F (2 pixels)
        MOVQ      XMM3, QWORD PTR [RDX]      // B (2 pixels)
        PUNPCKLBW XMM2, XMM7
        PUNPCKLBW XMM3, XMM7

        PSHUFLW   XMM4, XMM2, $FF            // Fa, pixel 1
        PSHUFHW   XMM4, XMM4, $FF            // Fa, pixel 2
        PSHUFLW   XMM6, XMM3, $FF            // Ba, pixel 1
        PSHUFHW   XMM6, XMM6, $FF            // Ba, pixel 2

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVDQA    XMM5, XMM0
        PSUBW     XMM5, XMM4                 // 255 - Fa
        PMULLW    XMM5, XMM6                 // (255 - Fa) * Ba
        PADDW     XMM5, XMM1                 // + 128 (round)
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]  // div 255
        MOVDQA    XMM6, XMM5
        PADDW     XMM6, XMM4                 // XMM6 = Ra (Result Alpha)

        // Wa1 = DivMul255Table[Ra1, Fa1]
        PEXTRW    EAX, XMM6, 0
        PEXTRW    R10D, XMM4, 0
        SHL       EAX, 8
        ADD       EAX, R10D
        MOVZX     EAX, BYTE PTR [R9 + RAX]

        // Wa2 = DivMul255Table[Ra2, Fa2]
        PEXTRW    R11D, XMM6, 4
        PEXTRW    R10D, XMM4, 4
        SHL       R11D, 8
        ADD       R11D, R10D
        MOVZX     R11D, BYTE PTR [R9 + R11]

        MOVD      XMM5, EAX
        PINSRW    XMM5, R11D, 4
        PSHUFLW   XMM5, XMM5, 0
        PSHUFHW   XMM5, XMM5, 0              // XMM5 = Wa (both pixels)

        // Result color: Round( (F * Wa + B * (255 - Wa)) / 255 )
        MOVDQA    XMM4, XMM0                 // 255 per word
        PSUBW     XMM4, XMM5                 // XMM4 = InvWa = 255 - Wa

        PMULLW    XMM2, XMM5                 // XMM2 = F * Wa
        PMULLW    XMM3, XMM4                 // XMM3 = B * InvWa
        PADDW     XMM2, XMM3                 // XMM2 = Sum = F * Wa + B * InvWa
        PADDW     XMM2, XMM1                 // + 128 (round)
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM2 = Round(Sum / 255)

        MOVDQA    XMM4, XMM2                 // Result color
        PBLENDW   XMM4, XMM6, $88            // insert exact Ra
        PACKUSWB  XMM4, XMM7                 // words to bytes

        MOVQ      QWORD PTR [RDX], XMM4      // store 2 merged pixels
        ADD       RCX, 8
        ADD       RDX, 8
        SUB       R8D, 2
        CMP       R8D, 2
        JGE       @Loop2

@Tail:
        CMP       R8D, 1
        JL        @Exit
        MOVD      XMM2, DWORD PTR [RCX]      // F (1 pixel)
        MOVD      XMM3, DWORD PTR [RDX]      // B (1 pixel)
        PUNPCKLBW XMM2, XMM7
        PUNPCKLBW XMM3, XMM7

        PSHUFLW   XMM4, XMM2, $FF            // Fa
        PSHUFLW   XMM6, XMM3, $FF            // Ba

        MOVDQA    XMM5, XMM0
        PSUBW     XMM5, XMM4
        PMULLW    XMM5, XMM6
        PADDW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        MOVDQA    XMM6, XMM5
        PADDW     XMM6, XMM4                 // Ra

        PEXTRW    EAX, XMM6, 0
        PEXTRW    R10D, XMM4, 0
        SHL       EAX, 8
        ADD       EAX, R10D
        MOVZX     EAX, BYTE PTR [R9 + RAX]     // Wa

        MOVD      XMM5, EAX
        PSHUFLW   XMM5, XMM5, 0

        // Rc: Round( (F * Wa + B * (255 - Wa)) / 255 )
        MOVDQA    XMM4, XMM0
        PSUBW     XMM4, XMM5                 // InvWa = 255 - Wa

        PMULLW    XMM2, XMM5                 // F * Wa
        PMULLW    XMM3, XMM4                 // B * InvWa
        PADDW     XMM2, XMM3                 // Sum
        PADDW     XMM2, XMM1                 // + 128
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]  // Round(Sum / 255)

        MOVDQA    XMM4, XMM2
        PBLENDW   XMM4, XMM6, $88
        PACKUSWB  XMM4, XMM7
        MOVD    DWORD PTR [RDX], XMM4        // store 1 merged pixel
@Exit:

{$ifend}
end;


//------------------------------------------------------------------------------
// MergeLine_SSE2_Table_Sanyin
//
// - SSE2 version of MergeLine_SSE41_Table_Sanyin.
//
// - 16.8 % of the pixels differ from the reference, 0.1 % by more than 1.
//------------------------------------------------------------------------------
procedure MergeLine_SSE2_Table_Sanyin(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_x86)}
  // EAX = Src (Foreground)
  // EDX = Dst (Background)
  // ECX = Count
  // Ra = Result Alpha
  // Wa = Weight

        CMP       ECX, 0
        JLE       @Exit
        PUSH      EDI
        PUSH      EBX
        PUSH      ESI
        MOV       EDI, ECX

        MOVDQA    XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PXOR      XMM7, XMM7
        CMP       EDI, 2
        JL        @Tail
@Loop2:
        MOVQ      XMM2, QWORD PTR [EAX]      // F (2 pixels)
        MOVQ      XMM3, QWORD PTR [EDX]      // B (2 pixels)
        PUNPCKLBW XMM2, XMM7
        PUNPCKLBW XMM3, XMM7

        PSHUFLW   XMM4, XMM2, $FF            // Fa broadcast across pixel 1
        PSHUFHW   XMM4, XMM4, $FF            // Fa broadcast for pixel 2
        PSHUFLW   XMM6, XMM3, $FF            // Ba broadcast, pixel 1
        PSHUFHW   XMM6, XMM6, $FF            // Ba broadcast, pixel 2

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVDQA    XMM5, XMM0
        PSUBW     XMM5, XMM4                 // 255 - Fa
        PMULLW    XMM5, XMM6                 // (255 - Fa) * Ba
        PADDW     XMM5, XMM1                 // + 128 (round)
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]  // div 255
        MOVDQA    XMM6, XMM5
        PADDW     XMM6, XMM4                 // XMM6 = Ra (Result Alpha)

        // Wa1 = DivMul255Table[Ra1, Fa1]
        PEXTRW    ECX, XMM6, 0
        PEXTRW    ESI, XMM4, 0
        SHL       ECX, 8
        ADD       ECX, ESI
        MOVZX     ECX, BYTE PTR [DivMul255Table + ECX]

        // Wa2 = DivMul255Table[Ra2, Fa2]
        PEXTRW    EBX, XMM6, 4
        PEXTRW    ESI, XMM4, 4
        SHL       EBX, 8
        ADD       EBX, ESI
        MOVZX     EBX, BYTE PTR [DivMul255Table + EBX]

        MOVD      XMM5, ECX
        PINSRW    XMM5, EBX, 4
        PSHUFLW   XMM5, XMM5, 0
        PSHUFHW   XMM5, XMM5, 0              // XMM5 = Wa (both pixels)

        // Result color: Round( (F * Wa + B * (255 - Wa)) / 255 )
        MOVDQA    XMM4, XMM0                 // 255 per word
        PSUBW     XMM4, XMM5                 // XMM4 = InvWa = 255 - Wa

        PMULLW    XMM2, XMM5                 // XMM2 = F * Wa
        PMULLW    XMM3, XMM4                 // XMM3 = B * InvWa
        PADDW     XMM2, XMM3                 // XMM2 = Sum = F * Wa + B * InvWa
        PADDW     XMM2, XMM1                 // + 128 (round)
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM2 = Round(Sum / 255)

        MOVDQA    XMM4, XMM2                 // Result color

        // SSE2 version of PBLENDW XMM4, XMM6, $88
        MOVDQA    XMM2, XMM6
        PAND      XMM2, DQWORD PTR [SSE_AlphaMask_ALIGNED]   // keep Ra alpha
        MOVDQA    XMM3, DQWORD ptr [SSE_AlphaMask_ALIGNED]
        PANDN     XMM3, XMM4                                 // keep everything except alpha
        POR       XMM2, XMM3                                 // color from sum, alpha from Ra
        MOVDQA    XMM4, XMM2

        PACKUSWB  XMM4, XMM7                 // words to bytes

        MOVQ      QWORD PTR [EDX], XMM4      // store 2 merged pixels
        ADD       EAX, 8
        ADD       EDX, 8
        SUB       EDI, 2
        CMP       EDI, 2
        JGE       @Loop2

@Tail:
        CMP       EDI, 1
        JL        @ExitPop
        MOVD      XMM2, DWORD PTR [EAX]      // F (1 pixel)
        MOVD      XMM3, DWORD PTR [EDX]      // B (1 pixel)
        PUNPCKLBW XMM2, XMM7
        PUNPCKLBW XMM3, XMM7

        PSHUFLW   XMM4, XMM2, $FF            // Fa
        PSHUFLW   XMM6, XMM3, $FF            // Ba

        MOVDQA    XMM5, XMM0
        PSUBW     XMM5, XMM4
        PMULLW    XMM5, XMM6
        PADDW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        MOVDQA    XMM6, XMM5
        PADDW     XMM6, XMM4                                // Ra

        PEXTRW    ECX, XMM6, 0
        PEXTRW    ESI, XMM4, 0
        SHL       ECX, 8
        ADD       ECX, ESI
        MOVZX     ECX, BYTE PTR [DivMul255Table + ECX]        // Wa

        MOVD      XMM5, ECX
        PSHUFLW   XMM5, XMM5, 0

        // Result color: Round( (F * Wa + B * (255 - Wa)) / 255 )
        MOVDQA    XMM4, XMM0
        PSUBW     XMM4, XMM5                 // InvWa = 255 - Wa

        PMULLW    XMM2, XMM5                 // F * Wa
        PMULLW    XMM3, XMM4                 // B * InvWa
        PADDW     XMM2, XMM3                 // Sum
        PADDW     XMM2, XMM1                 // + 128
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]  // Round(Sum / 255)

        MOVDQA    XMM4, XMM2

        MOVDQA    XMM2, XMM6
        PAND      XMM2, DQWORD PTR [SSE_AlphaMask_ALIGNED]
        MOVDQA    XMM3, DQWORD PTR [SSE_AlphaMask_ALIGNED]
        PANDN     XMM3, XMM4
        POR       XMM2, XMM3
        MOVDQA    XMM4, XMM2

        PACKUSWB  XMM4, XMM7
        MOVD      DWORD PTR [EDX], XMM4      // store 1 merged pixel
@ExitPop:
        POP       ESI
        POP       EBX
        POP       EDI
@Exit:
{$elseif defined(TARGET_x64)}
        .SAVENV   XMM6
        .SAVENV   XMM7
  // RCX = Src (Foreground)
  // RDX = Dst (Background)
  // R8D = Count
  // Ra = Result Alpha
  // Wa = Weight

        CMP       R8D, 0
        JLE       @Exit

        LEA       R9, DivMul255Table
        MOVDQA    XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PXOR      XMM7, XMM7

        CMP       R8D, 2
        JL        @Tail
@Loop2:
        MOVQ      XMM2, QWORD PTR [RCX]      // F (2 pixels)
        MOVQ      XMM3, QWORD PTR [RDX]      // B (2 pixels)
        PUNPCKLBW XMM2, XMM7
        PUNPCKLBW XMM3, XMM7

        PSHUFLW   XMM4, XMM2, $FF            // Fa broadcast
        PSHUFHW   XMM4, XMM4, $FF
        PSHUFLW   XMM6, XMM3, $FF            // Ba broadcast
        PSHUFHW   XMM6, XMM6, $FF

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVDQA    XMM5, XMM0
        PSUBW     XMM5, XMM4
        PMULLW    XMM5, XMM6
        PADDW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        MOVDQA    XMM6, XMM5
        PADDW     XMM6, XMM4                 // Ra

        // Wa1 = DivMul255Table[Ra1, Fa1]
        PEXTRW    EAX, XMM6, 0
        PEXTRW    R10D, XMM4, 0
        SHL       EAX, 8
        ADD       EAX, R10D
        MOVZX     EAX, BYTE PTR [R9 + RAX]

        // Wa2 = DivMul255Table[Ra2, Fa2]
        PEXTRW    R11D, XMM6, 4
        PEXTRW    R10D, XMM4, 4
        SHL       R11D, 8
        ADD       R11D, R10D
        MOVZX     R11D, BYTE PTR [R9 + R11]

        MOVD      XMM5, EAX
        PINSRW    XMM5, R11D, 4
        PSHUFLW   XMM5, XMM5, 0
        PSHUFHW   XMM5, XMM5, 0              // Wa, both pixels

        // Result color: Round( (F * Wa + B * (255 - Wa)) / 255 )
        MOVDQA    XMM4, XMM0                 // 255 per word
        PSUBW     XMM4, XMM5                 // XMM4 = InvWa = 255 - Wa

        PMULLW    XMM2, XMM5                 // XMM2 = F * Wa
        PMULLW    XMM3, XMM4                 // XMM3 = B * InvWa
        PADDW     XMM2, XMM3                 // XMM2 = Sum = F * Wa + B * InvWa
        PADDW     XMM2, XMM1                 // + 128 (round)
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]  // XMM2 = Round(Sum / 255)

        MOVDQA    XMM4, XMM2                 // Result color

        // SSE2 version of PBLENDW XMM4, XMM6, $88
        MOVDQA    XMM2, XMM6
        PAND      XMM2, DQWORD PTR [SSE_AlphaMask_ALIGNED]
        MOVDQA    XMM3, DQWORD PTR [SSE_AlphaMask_ALIGNED]
        PANDN     XMM3, XMM4
        POR       XMM2, XMM3                 // color from sum, alpha from Ra
        MOVDQA    XMM4, XMM2

        PACKUSWB  XMM4, XMM7

        MOVQ      QWORD PTR [RDX], XMM4      // store 2 merged pixels
        ADD       RCX, 8
        ADD       RDX, 8
        SUB       R8D, 2
        CMP       R8D, 2
        JGE       @Loop2

@Tail:
        CMP       R8D, 1
        JL        @Exit
        MOVD      XMM2, DWORD PTR [RCX]      // F (1 pixel)
        MOVD      XMM3, DWORD PTR [RDX]      // B (1 pixel)
        PUNPCKLBW XMM2, XMM7
        PUNPCKLBW XMM3, XMM7

        PSHUFLW   XMM4, XMM2, $FF            // Fa
        PSHUFLW   XMM6, XMM3, $FF            // Ba

        MOVDQA    XMM5, XMM0
        PSUBW     XMM5, XMM4
        PMULLW    XMM5, XMM6
        PADDW     XMM5, XMM1
        PMULHUW   XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        MOVDQA    XMM6, XMM5
        PADDW     XMM6, XMM4                 // Ra

        PEXTRW    EAX, XMM6, 0
        PEXTRW    R10D, XMM4, 0
        SHL       EAX, 8
        ADD       EAX, R10D
        MOVZX     EAX, BYTE PTR [R9 + RAX]   // Wa

        MOVD      XMM5, EAX
        PSHUFLW   XMM5, XMM5, 0

        // Result color: Round( (F * Wa + B * (255 - Wa)) / 255 )
        MOVDQA    XMM4, XMM0
        PSUBW     XMM4, XMM5                 // InvWa = 255 - Wa

        PMULLW    XMM2, XMM5                 // F * Wa
        PMULLW    XMM3, XMM4                 // B * InvWa
        PADDW     XMM2, XMM3                 // Sum
        PADDW     XMM2, XMM1                 // + 128
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]  // Round(Sum / 255)

        MOVDQA    XMM4, XMM2

        MOVDQA    XMM2, XMM6
        PAND      XMM2, DQWORD PTR [SSE_AlphaMask_ALIGNED]
        MOVDQA    XMM3, DQWORD PTR [SSE_AlphaMask_ALIGNED]
        PANDN     XMM3, XMM4
        POR       XMM2, XMM3
        MOVDQA    XMM4, XMM2

        PACKUSWB  XMM4, XMM7
        MOVD      DWORD PTR [RDX], XMM4      // store 1 merged pixel
@Exit:
{$ifend}
end;
{$ifend}

//------------------------------------------------------------------------------
// MergeLine_SSE41_Table_Sanyin_2
//
// - Same as MergeLine_SSE41_Table_Sanyin, but W is read from
//   MergeWeightTable14, as in MergeReg_SSE41_Table_Sanyin_4:
//   W  = MergeWeightTable14[Fa * 256 + Ba] = Round(Fa * 255 * 16384 / (65025 - P))
//   Rc = Bc + Round((Fc - Bc) * W / 16384)
//
// - Processes 2 pixels per iteration.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeLine_SSE41_Table_Sanyin_2(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        TEST      ECX, ECX
        JLE       @Exit
        PUSH      EBX
        PUSH      ESI
        PUSH      EDI

        SUB       ECX, 2
        JL        @Tail

@Loop2: // 2 pixels per iteration
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa
        PSHUFLW   XMM3, XMM1, $FF
        PSHUFHW   XMM3, XMM3, $FF  // XMM3 <- Ba

        // Ra = Fa + Round(Ba * (255 - Fa) / 255)
        MOVDQA    XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM4, XMM2
        PMULLW    XMM4, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PADDW     XMM4, XMM2       // XMM4 <- Ra

        // W = MergeWeightTable14[Fa * 256 + Ba]
        PEXTRW    ESI, XMM2, 0
        PEXTRW    EBX, XMM3, 0
        SHL       ESI, 8
        OR        ESI, EBX
        MOVZX     ESI, WORD PTR [ESI * 2 + MergeWeightTable14]
        MOVD      XMM5, ESI
        PEXTRW    EDI, XMM2, 4
        PEXTRW    EBX, XMM3, 4
        SHL       EDI, 8
        OR        EDI, EBX
        MOVZX     EDI, WORD PTR [EDI * 2 + MergeWeightTable14]
        PINSRW    XMM5, EDI, 4
        PSHUFLW   XMM5, XMM5, $00
        PSHUFHW   XMM5, XMM5, $00  // XMM5 <- W

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM5
        PADDW     XMM0, XMM1
        PBLENDW   XMM0, XMM4, $88  // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [EDX], XMM0

        ADD       EAX, 8
        ADD       EDX, 8
        SUB       ECX, 2
        JGE       @Loop2

@Tail:
        TEST      ECX, 1
        JZ        @Done
        MOVD      XMM0, [EAX]
        MOVD      XMM1, [EDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa
        PSHUFLW   XMM3, XMM1, $FF
        PSHUFHW   XMM3, XMM3, $FF  // XMM3 <- Ba

        // Ra = Fa + Round(Ba * (255 - Fa) / 255)
        MOVDQA    XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM4, XMM2
        PMULLW    XMM4, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PADDW     XMM4, XMM2       // XMM4 <- Ra

        // W = MergeWeightTable14[Fa * 256 + Ba]
        PEXTRW    ESI, XMM2, 0
        PEXTRW    EBX, XMM3, 0
        SHL       ESI, 8
        OR        ESI, EBX
        MOVZX     ESI, WORD PTR [ESI * 2 + MergeWeightTable14]
        MOVD      XMM5, ESI
        PSHUFLW   XMM5, XMM5, $00
        PSHUFHW   XMM5, XMM5, $00  // XMM5 <- W

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM5
        PADDW     XMM0, XMM1
        PBLENDW   XMM0, XMM4, $88  // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      [EDX], XMM0

@Done:
        POP       EDI
        POP       ESI
        POP       EBX
@Exit:

{$elseif defined(TARGET_X64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        TEST      R8D, R8D
        JLE       @Exit
        LEA       R9, [MergeWeightTable14]

        SUB       R8D, 2
        JL        @Tail

@Loop2: // 2 pixels per iteration
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa
        PSHUFLW   XMM3, XMM1, $FF
        PSHUFHW   XMM3, XMM3, $FF  // XMM3 <- Ba

        // Ra = Fa + Round(Ba * (255 - Fa) / 255)
        MOVDQA    XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM4, XMM2
        PMULLW    XMM4, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PADDW     XMM4, XMM2       // XMM4 <- Ra

        // W = MergeWeightTable14[Fa * 256 + Ba]
        PEXTRW    EAX, XMM2, 0
        PEXTRW    R11D, XMM3, 0
        SHL       EAX, 8
        OR        EAX, R11D
        MOVZX     EAX, WORD PTR [R9 + RAX * 2]
        MOVD      XMM5, EAX
        PEXTRW    R10D, XMM2, 4
        PEXTRW    R11D, XMM3, 4
        SHL       R10D, 8
        OR        R10D, R11D
        MOVZX     R10D, WORD PTR [R9 + R10 * 2]
        PINSRW    XMM5, R10D, 4
        PSHUFLW   XMM5, XMM5, $00
        PSHUFHW   XMM5, XMM5, $00  // XMM5 <- W

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM5
        PADDW     XMM0, XMM1
        PBLENDW   XMM0, XMM4, $88  // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVQ      QWORD PTR [RDX], XMM0

        ADD       RCX, 8
        ADD       RDX, 8
        SUB       R8D, 2
        JGE       @Loop2

@Tail:
        TEST      R8D, 1
        JZ        @Done
        MOVD      XMM0, [RCX]
        MOVD      XMM1, [RDX]
        PMOVZXBW  XMM0, XMM0       // XMM0 <- F (words)
        PMOVZXBW  XMM1, XMM1       // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa
        PSHUFLW   XMM3, XMM1, $FF
        PSHUFHW   XMM3, XMM3, $FF  // XMM3 <- Ba

        // Ra = Fa + Round(Ba * (255 - Fa) / 255)
        MOVDQA    XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM4, XMM2
        PMULLW    XMM4, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PADDW     XMM4, XMM2       // XMM4 <- Ra

        // W = MergeWeightTable14[Fa * 256 + Ba]
        PEXTRW    EAX, XMM2, 0
        PEXTRW    R11D, XMM3, 0
        SHL       EAX, 8
        OR        EAX, R11D
        MOVZX     EAX, WORD PTR [R9 + RAX * 2]
        MOVD      XMM5, EAX
        PSHUFLW   XMM5, XMM5, $00
        PSHUFHW   XMM5, XMM5, $00  // XMM5 <- W

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM5
        PADDW     XMM0, XMM1
        PBLENDW   XMM0, XMM4, $88  // Alpha <- Ra
        PACKUSWB  XMM0, XMM0
        MOVD      [RDX], XMM0

@Done:
@Exit:
{$ifend}
end;
{$ifend}

//------------------------------------------------------------------------------
// MergeLine_SSE2_Table_Sanyin_2
//
// - SSE2 version of MergeLine_SSE41_Table_Sanyin_2, with the same results.
//
// - PMULHRSW is replaced by PMULHW, as in BlendRegEx_SSE2_Sanyin_2.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeLine_SSE2_Table_Sanyin_2(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        TEST      ECX, ECX
        JLE       @Exit
        PUSH      EBX
        PUSH      ESI
        PUSH      EDI

        SUB       ECX, 2
        JL        @Tail

@Loop2: // 2 pixels per iteration
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        PUNPCKLBW XMM0, XMM0
        PSRLW     XMM0, 8          // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8          // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa
        PSHUFLW   XMM3, XMM1, $FF
        PSHUFHW   XMM3, XMM3, $FF  // XMM3 <- Ba

        // Ra = Fa + Round(Ba * (255 - Fa) / 255)
        MOVDQA    XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM4, XMM2
        PMULLW    XMM4, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PADDW     XMM4, XMM2       // XMM4 <- Ra

        // W = MergeWeightTable14[Fa * 256 + Ba]
        PEXTRW    ESI, XMM2, 0
        PEXTRW    EBX, XMM3, 0
        SHL       ESI, 8
        OR        ESI, EBX
        MOVZX     ESI, WORD PTR [ESI * 2 + MergeWeightTable14]
        MOVD      XMM5, ESI
        PEXTRW    EDI, XMM2, 4
        PEXTRW    EBX, XMM3, 4
        SHL       EDI, 8
        OR        EDI, EBX
        MOVZX     EDI, WORD PTR [EDI * 2 + MergeWeightTable14]
        PINSRW    XMM5, EDI, 4
        PSHUFLW   XMM5, XMM5, $00
        PSHUFHW   XMM5, XMM5, $00  // XMM5 <- W

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM5
        PCMPEQW   XMM2, XMM2       // XMM2 <- -1
        PSUBW     XMM0, XMM2
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        PACKUSWB  XMM4, XMM4
        MOVDQA    XMM2, DQWORD PTR [SSE_AlphaClearMask_ALIGNED]
        PAND      XMM0, XMM2
        PANDN     XMM2, XMM4
        POR       XMM0, XMM2       // Alpha <- Ra
        MOVQ      QWORD PTR [EDX], XMM0

        ADD       EAX, 8
        ADD       EDX, 8
        SUB       ECX, 2
        JGE       @Loop2

@Tail:
        TEST      ECX, 1
        JZ        @Done
        MOVD      XMM0, [EAX]
        MOVD      XMM1, [EDX]
        PUNPCKLBW XMM0, XMM0
        PSRLW     XMM0, 8          // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8          // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa
        PSHUFLW   XMM3, XMM1, $FF
        PSHUFHW   XMM3, XMM3, $FF  // XMM3 <- Ba

        // Ra = Fa + Round(Ba * (255 - Fa) / 255)
        MOVDQA    XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM4, XMM2
        PMULLW    XMM4, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PADDW     XMM4, XMM2       // XMM4 <- Ra

        // W = MergeWeightTable14[Fa * 256 + Ba]
        PEXTRW    ESI, XMM2, 0
        PEXTRW    EBX, XMM3, 0
        SHL       ESI, 8
        OR        ESI, EBX
        MOVZX     ESI, WORD PTR [ESI * 2 + MergeWeightTable14]
        MOVD      XMM5, ESI
        PSHUFLW   XMM5, XMM5, $00
        PSHUFHW   XMM5, XMM5, $00  // XMM5 <- W

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM5
        PCMPEQW   XMM2, XMM2       // XMM2 <- -1
        PSUBW     XMM0, XMM2
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        PACKUSWB  XMM4, XMM4
        MOVDQA    XMM2, DQWORD PTR [SSE_AlphaClearMask_ALIGNED]
        PAND      XMM0, XMM2
        PANDN     XMM2, XMM4
        POR       XMM0, XMM2       // Alpha <- Ra
        MOVD      [EDX], XMM0

@Done:
        POP       EDI
        POP       ESI
        POP       EBX
@Exit:

{$elseif defined(TARGET_X64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        TEST      R8D, R8D
        JLE       @Exit
        LEA       R9, [MergeWeightTable14]

        SUB       R8D, 2
        JL        @Tail

@Loop2: // 2 pixels per iteration
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        PUNPCKLBW XMM0, XMM0
        PSRLW     XMM0, 8          // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8          // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa
        PSHUFLW   XMM3, XMM1, $FF
        PSHUFHW   XMM3, XMM3, $FF  // XMM3 <- Ba

        // Ra = Fa + Round(Ba * (255 - Fa) / 255)
        MOVDQA    XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM4, XMM2
        PMULLW    XMM4, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PADDW     XMM4, XMM2       // XMM4 <- Ra

        // W = MergeWeightTable14[Fa * 256 + Ba]
        PEXTRW    EAX, XMM2, 0
        PEXTRW    R11D, XMM3, 0
        SHL       EAX, 8
        OR        EAX, R11D
        MOVZX     EAX, WORD PTR [R9 + RAX * 2]
        MOVD      XMM5, EAX
        PEXTRW    R10D, XMM2, 4
        PEXTRW    R11D, XMM3, 4
        SHL       R10D, 8
        OR        R10D, R11D
        MOVZX     R10D, WORD PTR [R9 + R10 * 2]
        PINSRW    XMM5, R10D, 4
        PSHUFLW   XMM5, XMM5, $00
        PSHUFHW   XMM5, XMM5, $00  // XMM5 <- W

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM5
        PCMPEQW   XMM2, XMM2       // XMM2 <- -1
        PSUBW     XMM0, XMM2
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        PACKUSWB  XMM4, XMM4
        MOVDQA    XMM2, DQWORD PTR [SSE_AlphaClearMask_ALIGNED]
        PAND      XMM0, XMM2
        PANDN     XMM2, XMM4
        POR       XMM0, XMM2       // Alpha <- Ra
        MOVQ      QWORD PTR [RDX], XMM0

        ADD       RCX, 8
        ADD       RDX, 8
        SUB       R8D, 2
        JGE       @Loop2

@Tail:
        TEST      R8D, 1
        JZ        @Done
        MOVD      XMM0, [RCX]
        MOVD      XMM1, [RDX]
        PUNPCKLBW XMM0, XMM0
        PSRLW     XMM0, 8          // XMM0 <- F (words)
        PUNPCKLBW XMM1, XMM1
        PSRLW     XMM1, 8          // XMM1 <- B (words)
        PSHUFLW   XMM2, XMM0, $FF
        PSHUFHW   XMM2, XMM2, $FF  // XMM2 <- Fa
        PSHUFLW   XMM3, XMM1, $FF
        PSHUFHW   XMM3, XMM3, $FF  // XMM3 <- Ba

        // Ra = Fa + Round(Ba * (255 - Fa) / 255)
        MOVDQA    XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM4, XMM2
        PMULLW    XMM4, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PADDW     XMM4, XMM2       // XMM4 <- Ra

        // W = MergeWeightTable14[Fa * 256 + Ba]
        PEXTRW    EAX, XMM2, 0
        PEXTRW    R11D, XMM3, 0
        SHL       EAX, 8
        OR        EAX, R11D
        MOVZX     EAX, WORD PTR [R9 + RAX * 2]
        MOVD      XMM5, EAX
        PSHUFLW   XMM5, XMM5, $00
        PSHUFHW   XMM5, XMM5, $00  // XMM5 <- W

        // Rc = Bc + Round((Fc - Bc) * W / 16384)
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 3
        PMULHW    XMM0, XMM5
        PCMPEQW   XMM2, XMM2       // XMM2 <- -1
        PSUBW     XMM0, XMM2
        PSRAW     XMM0, 1
        PADDW     XMM0, XMM1
        PACKUSWB  XMM0, XMM0
        PACKUSWB  XMM4, XMM4
        MOVDQA    XMM2, DQWORD PTR [SSE_AlphaClearMask_ALIGNED]
        PAND      XMM0, XMM2
        PANDN     XMM2, XMM4
        POR       XMM0, XMM2       // Alpha <- Ra
        MOVD      [RDX], XMM0

@Done:
@Exit:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeLine_SSE41_Sanyin_4
//
// - Uses Bruce Wallace's merge formula, with W calculated from the exact
//   (unrounded) Ra:
//   P  = (255 - Fa) * (255 - Ba)
//   Ra = 255 - Round(P / 255)
//   W  = Fa * 255 / (65025 - P)
//   Rc = Bc + W * (Fc - Bc)
//
// - W is calculated with one DIVPS per 4 pixels, as a 0..16384 (Q14) value.
//
// - Blends the even (B, R) and odd (G) bytes as words with PMULHRSW,
//   without unpacking.
//
// - Uses PTEST for 4-pixel early exit (skipping transparent blocks or
//   copying opaque blocks).
//
// - Processes 4 pixels per iteration. The 1..3 pixel tail uses the same code.
//
// - 0.3 % of the pixels differ from the reference, by at most 1.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeLine_SSE41_Sanyin_4(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- Src
  //   EDX <- Dst
  //   ECX <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //

        TEST      ECX, ECX
        JLE       @Done

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]

        SUB       ECX, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [EAX]      // Load 4 source pixels
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Next4           // All source transparent
        JC        @Store4          // All source opaque

        MOVDQU    XMM1, [EDX]      // Load 4 destination pixels

@Merge4:
        // Fa, Ba
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24         // XMM2 <- Fa
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24         // XMM3 <- Ba

        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, XMM7       // XMM4 <- 255 - Fa (high word: 255)
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PXOR      XMM4, XMM7       // XMM4 <- Ra

        // W = Fa * 255 * 16384 / (255 * Ra)
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        CVTDQ2PS  XMM3, XMM3
        MAXPS     XMM3, DQWORD PTR [SSE_FloatOne_ALIGNED] // Ra=0 only if Fa=0
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0  // W in both words of each dword
        PSLLD     XMM4, 24         // Ra to alpha position

        // Blue, Red: Rc = Bc + Round((Fc - Bc) * W / 16384)
        MOVDQA    XMM5, XMM0
        PAND      XMM5, XMM7
        MOVDQA    XMM6, XMM1
        PAND      XMM6, XMM7
        PSUBW     XMM5, XMM6
        PADDW     XMM5, XMM5
        PMULHRSW  XMM5, XMM2
        PADDW     XMM5, XMM6

        // Green (alpha is discarded)
        PSRLW     XMM0, 8
        PSRLW     XMM1, 8
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PSLLD     XMM0, 24
        PSRLD     XMM0, 16

        POR       XMM0, XMM5
        POR       XMM0, XMM4

        TEST      ECX, ECX
        JS        @TailStore

@Store4:
        MOVDQU    [EDX], XMM0

@Next4:
        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4
        JZ        @Done

        // Load 1..3 pixels. The unused pixels are zero (transparent).
        CMP       ECX, 2
        JB        @TailLoad1
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        JE        @TailLoaded
        PINSRD    XMM0, DWORD PTR [EAX + 8], 2
        PINSRD    XMM1, DWORD PTR [EDX + 8], 2
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM0, DWORD PTR [EAX]
        MOVD      XMM1, DWORD PTR [EDX]

@TailLoaded:
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Done            // All source transparent

        NEG       ECX              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       ECX
        CMP       ECX, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [EDX], XMM0
        JE        @Done
        PEXTRD    DWORD PTR [EDX + 8], XMM0, 2
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [EDX], XMM0

@Done:

{$elseif defined(TARGET_X64)}
  //
  // Parameters (x64):
  //   RCX <- Src
  //   RDX <- Dst
  //   R8D <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //   XMM8, XMM9, XMM10, XMM11, XMM12, XMM13
  //

        TEST      R8D, R8D
        JLE       @Done

        .SAVENV XMM6
        .SAVENV XMM7
        .SAVENV XMM8
        .SAVENV XMM9
        .SAVENV XMM10
        .SAVENV XMM11
        .SAVENV XMM12
        .SAVENV XMM13

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM8, DQWORD PTR [SSE_00800080_ALIGNED]
        MOVDQA    XMM9, DQWORD PTR [SSE_01010101_ALIGNED]
        MOVDQA    XMM10, DQWORD PTR [SSE_FloatOne_ALIGNED]
        MOVDQA    XMM11, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        MOVDQA    XMM12, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        MOVDQA    XMM13, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]

        SUB       R8D, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [RCX]      // Load 4 source pixels
        PTEST     XMM0, XMM11
        JZ        @Next4           // All source transparent
        JC        @Store4          // All source opaque

        MOVDQU    XMM1, [RDX]      // Load 4 destination pixels

@Merge4:
        // Fa, Ba
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24         // XMM2 <- Fa
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24         // XMM3 <- Ba

        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, XMM7       // XMM4 <- 255 - Fa (high word: 255)
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, XMM12
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, XMM8
        PMULHUW   XMM4, XMM9
        PXOR      XMM4, XMM7       // XMM4 <- Ra

        // W = Fa * 255 * 16384 / (255 * Ra)
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, XMM13
        CVTDQ2PS  XMM3, XMM3
        MAXPS     XMM3, XMM10      // Ra=0 only if Fa=0
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0  // W in both words of each dword
        PSLLD     XMM4, 24         // Ra to alpha position

        // Blue, Red: Rc = Bc + Round((Fc - Bc) * W / 16384)
        MOVDQA    XMM5, XMM0
        PAND      XMM5, XMM7
        MOVDQA    XMM6, XMM1
        PAND      XMM6, XMM7
        PSUBW     XMM5, XMM6
        PADDW     XMM5, XMM5
        PMULHRSW  XMM5, XMM2
        PADDW     XMM5, XMM6

        // Green (alpha is discarded)
        PSRLW     XMM0, 8
        PSRLW     XMM1, 8
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PSLLD     XMM0, 24
        PSRLD     XMM0, 16

        POR       XMM0, XMM5
        POR       XMM0, XMM4

        TEST      R8D, R8D
        JS        @TailStore

@Store4:
        MOVDQU    [RDX], XMM0

@Next4:
        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4
        JZ        @Done

        // Load 1..3 pixels. The unused pixels are zero (transparent).
        CMP       R8D, 2
        JB        @TailLoad1
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        JE        @TailLoaded
        PINSRD    XMM0, DWORD PTR [RCX + 8], 2
        PINSRD    XMM1, DWORD PTR [RDX + 8], 2
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM0, DWORD PTR [RCX]
        MOVD      XMM1, DWORD PTR [RDX]

@TailLoaded:
        PTEST     XMM0, XMM11
        JZ        @Done            // All source transparent

        NEG       R8D              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       R8D
        CMP       R8D, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [RDX], XMM0
        JE        @Done
        PEXTRD    DWORD PTR [RDX + 8], XMM0, 2
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [RDX], XMM0

@Done:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeLine_SSE41_Float_Sanyin_2
//
// - Same as MergeLine_SSE41_Sanyin_4, but without intermediate rounding:
//   P  = (255 - Fa) * (255 - Ba)
//   Rc = Bc + Round((Fc - Bc) * Fa * 255 / (65025 - P))
//
// - Uses one DIVPS per color channel (3 per 4 pixels)
//
// - 0 % of the pixels differ from the reference (exact result).
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeLine_SSE41_Float_Sanyin_2(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- Src
  //   EDX <- Dst
  //   ECX <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //

        TEST      ECX, ECX
        JLE       @Done

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]

        SUB       ECX, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [EAX]      // Load 4 source pixels
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Next4           // All source transparent
        JC        @Store4          // All source opaque

        MOVDQU    XMM1, [EDX]      // Load 4 destination pixels

@Merge4:
        // Fa, Ba
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24         // XMM2 <- Fa
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24         // XMM3 <- Ba

        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, XMM7       // XMM4 <- 255 - Fa (high word: 255)
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PXOR      XMM4, XMM7       // XMM4 <- Ra

        // wF = Fa * 255, D = 255 * RaExact (both exact in single precision)
        PMULLW    XMM2, XMM7       // XMM2 <- wF (high word: 0)
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        MAXPS     XMM3, DQWORD PTR [SSE_FloatOne_ALIGNED] // D=0 only if Fa=Ba=0, then wF=0
        PSLLD     XMM4, 24         // Ra to alpha position

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        // Blue
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 24
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 24
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        POR       XMM4, XMM5

        // Green
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 16
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 16
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 8
        POR       XMM4, XMM5

        // Red
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 8
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 8
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 16
        POR       XMM4, XMM5

        MOVDQA    XMM0, XMM4

        TEST      ECX, ECX
        JS        @TailStore

@Store4:
        MOVDQU    [EDX], XMM0

@Next4:
        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4
        JZ        @Done

        // Load 1..3 pixels. The unused pixels are zero (transparent)
        CMP       ECX, 2
        JB        @TailLoad1
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        JE        @TailLoaded
        PINSRD    XMM0, DWORD PTR [EAX + 8], 2
        PINSRD    XMM1, DWORD PTR [EDX + 8], 2
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM0, DWORD PTR [EAX]
        MOVD      XMM1, DWORD PTR [EDX]

@TailLoaded:
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Done            // All source transparent

        NEG       ECX              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       ECX
        CMP       ECX, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [EDX], XMM0
        JE        @Done
        PEXTRD    DWORD PTR [EDX + 8], XMM0, 2
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [EDX], XMM0

@Done:

{$elseif defined(TARGET_X64)}
  //
  // Parameters (x64):
  //   RCX <- Src
  //   RDX <- Dst
  //   R8D <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //   XMM8, XMM9, XMM10, XMM11, XMM12
  //

        TEST      R8D, R8D
        JLE       @Done

        .SAVENV XMM6
        .SAVENV XMM7
        .SAVENV XMM8
        .SAVENV XMM9
        .SAVENV XMM10
        .SAVENV XMM11
        .SAVENV XMM12

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM8, DQWORD PTR [SSE_00800080_ALIGNED]
        MOVDQA    XMM9, DQWORD PTR [SSE_01010101_ALIGNED]
        MOVDQA    XMM10, DQWORD PTR [SSE_FloatOne_ALIGNED]
        MOVDQA    XMM11, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        MOVDQA    XMM12, DQWORD PTR [SSE_FE01FE01_ALIGNED]

        SUB       R8D, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [RCX]      // Load 4 source pixels
        PTEST     XMM0, XMM11
        JZ        @Next4           // All source transparent
        JC        @Store4          // All source opaque

        MOVDQU    XMM1, [RDX]      // Load 4 destination pixels

@Merge4:
        // Fa, Ba
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24         // XMM2 <- Fa
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24         // XMM3 <- Ba

        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, XMM7       // XMM4 <- 255 - Fa (high word: 255)
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, XMM12
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, XMM8
        PMULHUW   XMM4, XMM9
        PXOR      XMM4, XMM7       // XMM4 <- Ra

        // wF = Fa * 255, D = 255 * RaExact (both exact in single precision)
        PMULLW    XMM2, XMM7       // XMM2 <- wF (high word: 0)
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        MAXPS     XMM3, XMM10            // D=0 only if Fa=Ba=0, then wF=0
        PSLLD     XMM4, 24         // Ra to alpha position

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        // Blue
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 24
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 24
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        POR       XMM4, XMM5

        // Green
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 16
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 16
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 8
        POR       XMM4, XMM5

        // Red
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 8
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 8
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 16
        POR       XMM4, XMM5

        MOVDQA    XMM0, XMM4

        TEST      R8D, R8D
        JS        @TailStore

@Store4:
        MOVDQU    [RDX], XMM0

@Next4:
        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4
        JZ        @Done

        // Load 1..3 pixels. The unused pixels are zero (transparent).
        CMP       R8D, 2
        JB        @TailLoad1
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        JE        @TailLoaded
        PINSRD    XMM0, DWORD PTR [RCX + 8], 2
        PINSRD    XMM1, DWORD PTR [RDX + 8], 2
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM0, DWORD PTR [RCX]
        MOVD      XMM1, DWORD PTR [RDX]

@TailLoaded:
        PTEST     XMM0, XMM11
        JZ        @Done            // All source transparent

        NEG       R8D              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       R8D
        CMP       R8D, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [RDX], XMM0
        JE        @Done
        PEXTRD    DWORD PTR [RDX + 8], XMM0, 2
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [RDX], XMM0

@Done:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeLine_SSE2_Float_Sanyin_2
//
// - SSE2 version of MergeLine_SSE41_Float_Sanyin_2, with the same results.
//
// - PTEST is replaced by a test of the packed alpha values in a general
//   purpose register, and PINSRD/PEXTRD by MOVD and shuffles.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeLine_SSE2_Float_Sanyin_2(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- Src
  //   EDX <- Dst
  //   ECX <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //

        TEST      ECX, ECX
        JLE       @Exit

        PUSH      EBX
        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]

        SUB       ECX, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [EAX]      // Load 4 source pixels
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKUSWB  XMM2, XMM2
        MOVD      EBX, XMM2        // EBX <- 4 x Fa as bytes
        TEST      EBX, EBX
        JZ        @Next4           // All source transparent
        CMP       EBX, -1
        JE        @Store4          // All source opaque

        MOVDQU    XMM1, [EDX]      // Load 4 destination pixels

@Merge4:
        // Fa, Ba
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24         // XMM2 <- Fa
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24         // XMM3 <- Ba

        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, XMM7       // XMM4 <- 255 - Fa (high word: 255)
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PXOR      XMM4, XMM7       // XMM4 <- Ra

        // wF = Fa * 255, D = 255 * RaExact (both exact in single precision)
        PMULLW    XMM2, XMM7       // XMM2 <- wF (high word: 0)
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        MAXPS     XMM3, DQWORD PTR [SSE_FloatOne_ALIGNED] // D=0 only if Fa=Ba=0, then wF=0
        PSLLD     XMM4, 24         // Ra to alpha position

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        // Blue
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 24
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 24
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        POR       XMM4, XMM5

        // Green
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 16
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 16
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 8
        POR       XMM4, XMM5

        // Red
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 8
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 8
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 16
        POR       XMM4, XMM5

        MOVDQA    XMM0, XMM4

        TEST      ECX, ECX
        JS        @TailStore

@Store4:
        MOVDQU    [EDX], XMM0

@Next4:
        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4
        JZ        @Done

        // Load 1..3 pixels. The unused pixels are zero (transparent)
        CMP       ECX, 2
        JB        @TailLoad1
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        JE        @TailLoaded
        MOVD      XMM5, DWORD PTR [EAX + 8]
        PUNPCKLQDQ XMM0, XMM5
        MOVD      XMM5, DWORD PTR [EDX + 8]
        PUNPCKLQDQ XMM1, XMM5
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM0, DWORD PTR [EAX]
        MOVD      XMM1, DWORD PTR [EDX]

@TailLoaded:
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKUSWB  XMM2, XMM2
        MOVD      EBX, XMM2        // EBX <- 4 x Fa as bytes
        TEST      EBX, EBX
        JZ        @Done            // All source transparent

        NEG       ECX              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       ECX
        CMP       ECX, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [EDX], XMM0
        JE        @Done
        PSHUFD    XMM0, XMM0, $02
        MOVD      DWORD PTR [EDX + 8], XMM0
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [EDX], XMM0

@Done:
        POP       EBX
@Exit:

{$elseif defined(TARGET_X64)}
  //
  // Parameters (x64):
  //   RCX <- Src
  //   RDX <- Dst
  //   R8D <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //   XMM8, XMM9, XMM10, XMM12
  //

        TEST      R8D, R8D
        JLE       @Done

        .SAVENV XMM6
        .SAVENV XMM7
        .SAVENV XMM8
        .SAVENV XMM9
        .SAVENV XMM10
        .SAVENV XMM12

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM8, DQWORD PTR [SSE_00800080_ALIGNED]
        MOVDQA    XMM9, DQWORD PTR [SSE_01010101_ALIGNED]
        MOVDQA    XMM10, DQWORD PTR [SSE_FloatOne_ALIGNED]
        MOVDQA    XMM12, DQWORD PTR [SSE_FE01FE01_ALIGNED]

        SUB       R8D, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [RCX]      // Load 4 source pixels
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKUSWB  XMM2, XMM2
        MOVD      EAX, XMM2        // EAX <- 4 x Fa as bytes
        TEST      EAX, EAX
        JZ        @Next4           // All source transparent
        CMP       EAX, -1
        JE        @Store4          // All source opaque

        MOVDQU    XMM1, [RDX]      // Load 4 destination pixels

@Merge4:
        // Fa, Ba
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24         // XMM2 <- Fa
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24         // XMM3 <- Ba

        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, XMM7       // XMM4 <- 255 - Fa (high word: 255)
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, XMM12
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, XMM8
        PMULHUW   XMM4, XMM9
        PXOR      XMM4, XMM7       // XMM4 <- Ra

        // wF = Fa * 255, D = 255 * RaExact (both exact in single precision)
        PMULLW    XMM2, XMM7       // XMM2 <- wF (high word: 0)
        CVTDQ2PS  XMM2, XMM2
        CVTDQ2PS  XMM3, XMM3
        MAXPS     XMM3, XMM10            // D=0 only if Fa=Ba=0, then wF=0
        PSLLD     XMM4, 24         // Ra to alpha position

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        // Blue
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 24
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 24
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        POR       XMM4, XMM5

        // Green
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 16
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 16
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 8
        POR       XMM4, XMM5

        // Red
        MOVDQA    XMM5, XMM0
        PSLLD     XMM5, 8
        PSRLD     XMM5, 24         // XMM5 <- Fc
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 8
        PSRLD     XMM6, 24         // XMM6 <- Bc
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 16
        POR       XMM4, XMM5

        MOVDQA    XMM0, XMM4

        TEST      R8D, R8D
        JS        @TailStore

@Store4:
        MOVDQU    [RDX], XMM0

@Next4:
        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4
        JZ        @Done

        // Load 1..3 pixels. The unused pixels are zero (transparent).
        CMP       R8D, 2
        JB        @TailLoad1
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        JE        @TailLoaded
        MOVD      XMM5, DWORD PTR [RCX + 8]
        PUNPCKLQDQ XMM0, XMM5
        MOVD      XMM5, DWORD PTR [RDX + 8]
        PUNPCKLQDQ XMM1, XMM5
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM0, DWORD PTR [RCX]
        MOVD      XMM1, DWORD PTR [RDX]

@TailLoaded:
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKUSWB  XMM2, XMM2
        MOVD      EAX, XMM2        // EAX <- 4 x Fa as bytes
        TEST      EAX, EAX
        JZ        @Done            // All source transparent

        NEG       R8D              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       R8D
        CMP       R8D, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [RDX], XMM0
        JE        @Done
        PSHUFD    XMM0, XMM0, $02
        MOVD      DWORD PTR [RDX + 8], XMM0
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [RDX], XMM0

@Done:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeLine_SSE2_Sanyin_4
//
// - SSE2 version of MergeLine_SSE41_Sanyin_4, with the same results.
//
// - PMULHRSW is replaced by PMULHW, PTEST by a test of the packed alpha
//   values in a general purpose register, and PINSRD/PEXTRD by MOVD and
//   shuffles.
//
// - 0.3 % of the pixels differ from the reference, by at most 1.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeLine_SSE2_Sanyin_4(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- Src
  //   EDX <- Dst
  //   ECX <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //

        TEST      ECX, ECX
        JLE       @Exit

        PUSH      EBX

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]

        SUB       ECX, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [EAX]      // Load 4 source pixels
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24         // XMM2 <- Fa
        MOVDQA    XMM3, XMM2
        PACKSSDW  XMM3, XMM3
        PACKUSWB  XMM3, XMM3
        MOVD      EBX, XMM3        // EBX <- 4 x Fa as bytes
        TEST      EBX, EBX
        JZ        @Next4           // All source transparent
        CMP       EBX, -1
        JE        @Store4          // All source opaque

        MOVDQU    XMM1, [EDX]      // Load 4 destination pixels

@Merge4:
        // Ba
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24         // XMM3 <- Ba

        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, XMM7       // XMM4 <- 255 - Fa (high word: 255)
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PXOR      XMM4, XMM7       // XMM4 <- Ra

        // W = Fa * 255 * 16384 / (255 * Ra)
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        CVTDQ2PS  XMM3, XMM3
        MAXPS     XMM3, DQWORD PTR [SSE_FloatOne_ALIGNED] // Ra=0 only if Fa=0
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0  // W in both words of each dword
        PSLLD     XMM4, 24         // Ra to alpha position

        // Blue, Red: Rc = (Bc * 32 + 16 + ((Fc - Bc) * 128 * W) shr 16) shr 5
        MOVDQA    XMM5, XMM0
        PAND      XMM5, XMM7
        MOVDQA    XMM6, XMM1
        PAND      XMM6, XMM7
        PSUBW     XMM5, XMM6
        PSLLW     XMM5, 7
        PMULHW    XMM5, XMM2
        PSLLW     XMM6, 5
        PADDW     XMM5, XMM6
        PADDW     XMM5, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM5, 5

        // Green (alpha is discarded)
        PSRLW     XMM0, 8
        PSRLW     XMM1, 8
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM0, 5
        PSLLD     XMM0, 24
        PSRLD     XMM0, 16

        POR       XMM0, XMM5
        POR       XMM0, XMM4

        TEST      ECX, ECX
        JS        @TailStore

@Store4:
        MOVDQU    [EDX], XMM0

@Next4:
        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4
        JZ        @Done

        // Load 1..3 pixels. The unused pixels are zero (transparent).
        CMP       ECX, 2
        JB        @TailLoad1
        MOVQ      XMM0, QWORD PTR [EAX]
        MOVQ      XMM1, QWORD PTR [EDX]
        JE        @TailLoaded
        MOVD      XMM5, DWORD PTR [EAX + 8]
        PUNPCKLQDQ XMM0, XMM5
        MOVD      XMM5, DWORD PTR [EDX + 8]
        PUNPCKLQDQ XMM1, XMM5
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM0, DWORD PTR [EAX]
        MOVD      XMM1, DWORD PTR [EDX]

@TailLoaded:
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24         // XMM2 <- Fa
        MOVDQA    XMM3, XMM2
        PACKSSDW  XMM3, XMM3
        PACKUSWB  XMM3, XMM3
        MOVD      EBX, XMM3
        TEST      EBX, EBX
        JZ        @Done            // All source transparent

        NEG       ECX              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       ECX
        CMP       ECX, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [EDX], XMM0
        JE        @Done
        PSHUFD    XMM0, XMM0, $02
        MOVD      DWORD PTR [EDX + 8], XMM0
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [EDX], XMM0

@Done:
        POP       EBX

@Exit:

{$elseif defined(TARGET_X64)}
  //
  // Parameters (x64):
  //   RCX <- Src
  //   RDX <- Dst
  //   R8D <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //   XMM8, XMM9, XMM10, XMM11, XMM12, XMM13
  //

        TEST      R8D, R8D
        JLE       @Done

        .SAVENV XMM6
        .SAVENV XMM7
        .SAVENV XMM8
        .SAVENV XMM9
        .SAVENV XMM10
        .SAVENV XMM11
        .SAVENV XMM12
        .SAVENV XMM13

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM8, DQWORD PTR [SSE_00800080_ALIGNED]
        MOVDQA    XMM9, DQWORD PTR [SSE_01010101_ALIGNED]
        MOVDQA    XMM10, DQWORD PTR [SSE_FloatOne_ALIGNED]
        MOVDQA    XMM11, DQWORD PTR [SSE_00100010_ALIGNED]
        MOVDQA    XMM12, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        MOVDQA    XMM13, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]

        SUB       R8D, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM0, [RCX]      // Load 4 source pixels
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24         // XMM2 <- Fa
        MOVDQA    XMM3, XMM2
        PACKSSDW  XMM3, XMM3
        PACKUSWB  XMM3, XMM3
        MOVD      EAX, XMM3        // EAX <- 4 x Fa as bytes
        TEST      EAX, EAX
        JZ        @Next4           // All source transparent
        CMP       EAX, -1
        JE        @Store4          // All source opaque

        MOVDQU    XMM1, [RDX]      // Load 4 destination pixels

@Merge4:
        // Ba
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24         // XMM3 <- Ba

        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, XMM7       // XMM4 <- 255 - Fa (high word: 255)
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, XMM12
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, XMM8
        PMULHUW   XMM4, XMM9
        PXOR      XMM4, XMM7       // XMM4 <- Ra

        // W = Fa * 255 * 16384 / (255 * Ra)
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, XMM13
        CVTDQ2PS  XMM3, XMM3
        MAXPS     XMM3, XMM10      // Ra=0 only if Fa=0
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0  // W in both words of each dword
        PSLLD     XMM4, 24         // Ra to alpha position

        // Blue, Red: Rc = (Bc * 32 + 16 + ((Fc - Bc) * 128 * W) shr 16) shr 5
        MOVDQA    XMM5, XMM0
        PAND      XMM5, XMM7
        MOVDQA    XMM6, XMM1
        PAND      XMM6, XMM7
        PSUBW     XMM5, XMM6
        PSLLW     XMM5, 7
        PMULHW    XMM5, XMM2
        PSLLW     XMM6, 5
        PADDW     XMM5, XMM6
        PADDW     XMM5, XMM11
        PSRLW     XMM5, 5

        // Green (alpha is discarded)
        PSRLW     XMM0, 8
        PSRLW     XMM1, 8
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, XMM11
        PSRLW     XMM0, 5
        PSLLD     XMM0, 24
        PSRLD     XMM0, 16

        POR       XMM0, XMM5
        POR       XMM0, XMM4

        TEST      R8D, R8D
        JS        @TailStore

@Store4:
        MOVDQU    [RDX], XMM0

@Next4:
        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4
        JZ        @Done

        // Load 1..3 pixels. The unused pixels are zero (transparent).
        CMP       R8D, 2
        JB        @TailLoad1
        MOVQ      XMM0, QWORD PTR [RCX]
        MOVQ      XMM1, QWORD PTR [RDX]
        JE        @TailLoaded
        MOVD      XMM5, DWORD PTR [RCX + 8]
        PUNPCKLQDQ XMM0, XMM5
        MOVD      XMM5, DWORD PTR [RDX + 8]
        PUNPCKLQDQ XMM1, XMM5
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM0, DWORD PTR [RCX]
        MOVD      XMM1, DWORD PTR [RDX]

@TailLoaded:
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24         // XMM2 <- Fa
        MOVDQA    XMM3, XMM2
        PACKSSDW  XMM3, XMM3
        PACKUSWB  XMM3, XMM3
        MOVD      EAX, XMM3
        TEST      EAX, EAX
        JZ        @Done            // All source transparent

        NEG       R8D              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       R8D
        CMP       R8D, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [RDX], XMM0
        JE        @Done
        PSHUFD    XMM0, XMM0, $02
        MOVD      DWORD PTR [RDX + 8], XMM0
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [RDX], XMM0

@Done:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeLine_SSE41_Sanyin_5
//
// - Same formula and weight as MergeLine_SSE41_Sanyin_4:
//   P  = (255 - Fa) * (255 - Ba)
//   Ra = 255 - Round(P / 255)
//   W  = Fa * 255 / (65025 - P), as a 0..16384 (Q14) value
//   Rc = Bc + Round((Fc - Bc) * W)
//
// - PMADDUBSW calculates Fc - Bc for all channels of 2 pixels at once. The signs
//   of Fc - Bc and W are both reversed, so the product is the same; this saves
//   an instruction.
//
// - Blocks of 4 transparent pixels are skipped, blocks of 4 opaque pixels are
//   copied.
//
// - Processes 4 pixels per iteration.
//
// - 0.4 % of the pixels differ from the exact result, by at most 1. Alpha is
//   exact.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeLine_SSE41_Sanyin_5(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        TEST      ECX, ECX
        JLE       @Exit
        SUB       EAX, EDX // Src is read at [Src - Dst + Dst]
        SUB       ECX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [EAX + EDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // ZF: all alphas are 0, CF: all alphas are 255
        JBE       @Special

@Merge:
        MOVDQU    XMM1, [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24 // Fa
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24 // Ba
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED] // 255 - Fa
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED] // 255 - Ba
        PMULLW    XMM4, XMM3 // P
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED] // Fa * 255 * 16384
        CVTDQ2PS  XMM3, XMM4
        SUBPS     XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED] // P - 65025 (never 0, so no division by 0)
        DIVPS     XMM2, XMM3 // -W
        MOVDQA    XMM5, XMM0
        PUNPCKLBW XMM0, XMM1 // [F, B] pairs, pixels 0 and 1
        PUNPCKHBW XMM5, XMM1 // pixels 2 and 3
        PMADDUBSW XMM0, DQWORD PTR [SSE_02FE02FE_ALIGNED] // -2 * (F - B)
        PMADDUBSW XMM5, DQWORD PTR [SSE_02FE02FE_ALIGNED]
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED] // Round(P / 255)
        PSLLD     XMM4, 24 // to alpha position
        CVTPS2DQ  XMM2, XMM2
        MOVDQA    XMM3, XMM2
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED] // -W of pixels 0 and 1
        PSHUFB    XMM3, DQWORD PTR [SSE_PSHUFB_WEIGHT_HI_ALIGNED] // -W of pixels 2 and 3
        PMULHRSW  XMM0, XMM2 // Round((F - B) * W / 16384)
        PMULHRSW  XMM5, XMM3
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PAND      XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM5
        PADDB     XMM0, XMM1 // + B
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Alpha = 255 ..
        PXOR      XMM0, XMM4 // .. - Round(P / 255) = Ra
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail: // Count and 3 pixels left
        TEST      ECX, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [EAX + EDX]
        MOVQ      XMM1, QWORD PTR [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED]
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED]
        PMULLW    XMM4, XMM3
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        CVTDQ2PS  XMM3, XMM4
        SUBPS     XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED]
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PSLLD     XMM4, 24
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PMADDUBSW XMM0, DQWORD PTR [SSE_02FE02FE_ALIGNED]
        PMULHRSW  XMM0, XMM2
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM0
        PADDB     XMM0, XMM1
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM0, XMM4
        MOVQ      QWORD PTR [EDX], XMM0
        ADD       EDX, 8

@Tail1:
        TEST      ECX, 1
        JZ        @Exit
        MOVD      XMM0, [EAX + EDX]
        MOVD      XMM1, [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED]
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED]
        PMULLW    XMM4, XMM3
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        CVTDQ2PS  XMM3, XMM4
        SUBPS     XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED]
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PSLLD     XMM4, 24
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PMADDUBSW XMM0, DQWORD PTR [SSE_02FE02FE_ALIGNED]
        PMULHRSW  XMM0, XMM2
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM0
        PADDB     XMM0, XMM1
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM0, XMM4
        MOVD      [EDX], XMM0
        JMP       @Exit

@Special: // All 4 pixels are transparent (ZF) or opaque (CF)
        JC        @Opaque

@Transp: // Keep Dst
        ADD       EDX, 16
        SUB       ECX, 4
        JL        @Tail
        MOVDQU    XMM0, [EAX + EDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Transp
        JNC       @Merge

@Opaque: // Copy Src
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JL        @Tail
        MOVDQU    XMM0, [EAX + EDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JC        @Opaque
        JNZ       @Merge
        JMP       @Transp

@Exit:
{$elseif defined(TARGET_x64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        TEST      R8D, R8D
        JLE       @Exit
        SUB       RCX, RDX // Src is read at [Src - Dst + Dst]
        SUB       R8D, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [RCX + RDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // ZF: all alphas are 0, CF: all alphas are 255
        JBE       @Special

@Merge:
        MOVDQU    XMM1, [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24 // Fa
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24 // Ba
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED] // 255 - Fa
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED] // 255 - Ba
        PMULLW    XMM4, XMM3 // P
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED] // Fa * 255 * 16384
        CVTDQ2PS  XMM3, XMM4
        SUBPS     XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED] // P - 65025 (never 0, so no division by 0)
        DIVPS     XMM2, XMM3 // -W
        MOVDQA    XMM5, XMM0
        PUNPCKLBW XMM0, XMM1 // [F, B] pairs, pixels 0 and 1
        PUNPCKHBW XMM5, XMM1 // pixels 2 and 3
        PMADDUBSW XMM0, DQWORD PTR [SSE_02FE02FE_ALIGNED] // -2 * (F - B)
        PMADDUBSW XMM5, DQWORD PTR [SSE_02FE02FE_ALIGNED]
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED] // Round(P / 255)
        PSLLD     XMM4, 24 // to alpha position
        CVTPS2DQ  XMM2, XMM2
        MOVDQA    XMM3, XMM2
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED] // -W of pixels 0 and 1
        PSHUFB    XMM3, DQWORD PTR [SSE_PSHUFB_WEIGHT_HI_ALIGNED] // -W of pixels 2 and 3
        PMULHRSW  XMM0, XMM2 // Round((F - B) * W / 16384)
        PMULHRSW  XMM5, XMM3
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PAND      XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM5
        PADDB     XMM0, XMM1 // + B
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Alpha = 255 ..
        PXOR      XMM0, XMM4 // .. - Round(P / 255) = Ra
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail: // Count and 3 pixels left
        TEST      R8D, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [RCX + RDX]
        MOVQ      XMM1, QWORD PTR [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED]
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED]
        PMULLW    XMM4, XMM3
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        CVTDQ2PS  XMM3, XMM4
        SUBPS     XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED]
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PSLLD     XMM4, 24
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PMADDUBSW XMM0, DQWORD PTR [SSE_02FE02FE_ALIGNED]
        PMULHRSW  XMM0, XMM2
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM0
        PADDB     XMM0, XMM1
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM0, XMM4
        MOVQ      QWORD PTR [RDX], XMM0
        ADD       RDX, 8

@Tail1:
        TEST      R8D, 1
        JZ        @Exit
        MOVD      XMM0, [RCX + RDX]
        MOVD      XMM1, [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED]
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED]
        PMULLW    XMM4, XMM3
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        CVTDQ2PS  XMM3, XMM4
        SUBPS     XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED]
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PSLLD     XMM4, 24
        PSHUFB    XMM2, DQWORD PTR [SSE_PSHUFB_WEIGHT_LO_ALIGNED]
        PUNPCKLBW XMM0, XMM1
        PMADDUBSW XMM0, DQWORD PTR [SSE_02FE02FE_ALIGNED]
        PMULHRSW  XMM0, XMM2
        PAND      XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PACKUSWB  XMM0, XMM0
        PADDB     XMM0, XMM1
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM0, XMM4
        MOVD      [RDX], XMM0
        JMP       @Exit

@Special: // All 4 pixels are transparent (ZF) or opaque (CF)
        JC        @Opaque

@Transp: // Keep Dst
        ADD       RDX, 16
        SUB       R8D, 4
        JL        @Tail
        MOVDQU    XMM0, [RCX + RDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JZ        @Transp
        JNC       @Merge

@Opaque: // Copy Src
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JL        @Tail
        MOVDQU    XMM0, [RCX + RDX]
        PTEST     XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        JC        @Opaque
        JNZ       @Merge
        JMP       @Transp

@Exit:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeLine_SSE2_Sanyin_5
//
// - SSE2 version of MergeLine_SSE41_Sanyin_5, with identical results.
//
// - Rc = (Bc * 32 + 16 + ((Fc - Bc) * 128 * W) shr 16) shr 5, because SSE2 has no
//   PMULHRSW.
//
// - Blocks of 4 transparent pixels are skipped, blocks of 4 opaque pixels are
//   copied. SSE2 has no PTEST, so only the alpha of the first pixel is checked
//   in the main loop; all 4 are checked only if it is 0 or 255.
//
// - Processes 4 pixels per iteration.
//
// - 0.4 % of the pixels differ from the exact result, by at most 1. Alpha is
//   exact.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeLine_SSE2_Sanyin_5(Src, Dst: PColor32; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = Src
        // EDX = Dst
        // ECX = Count
        TEST      ECX, ECX
        JLE       @Exit
        SUB       EAX, EDX // Src is read at [Src - Dst + Dst]
        SUB       ECX, 4
        JL        @Tail
        PUSH      EBX

@Loop4: // 4 pixels per iteration
        MOV       EBX, [EAX + EDX]
        MOVDQU    XMM0, [EAX + EDX]
        ADD       EBX, $01000000 // Alpha 255 -> 0, alpha 0 -> 1
        CMP       EBX, $02000000 // Below: alpha of the first pixel is 0 or 255
        JB        @Special

@Merge:
        MOVDQU    XMM1, [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24 // Fa
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24 // Ba
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED] // 255 - Fa
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED] // 255 - Ba
        PMULLW    XMM4, XMM3 // P
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED] // Fa * 255 * 16384
        CVTDQ2PS  XMM5, XMM4
        MOVAPS    XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED]
        SUBPS     XMM3, XMM5 // 65025 - P (never 0, so no division by 0)
        DIVPS     XMM2, XMM3 // W
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED] // Round(P / 255)
        PSLLD     XMM4, 24 // to alpha position
        CVTPS2DQ  XMM2, XMM2
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0 // W in both words of each pixel
        MOVDQA    XMM5, XMM0
        PAND      XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED] // F: blue and red
        MOVDQA    XMM3, XMM1
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED] // B: blue and red
        PSUBW     XMM5, XMM3
        PSLLW     XMM5, 7
        PMULHW    XMM5, XMM2
        PSLLW     XMM3, 5
        PADDW     XMM5, XMM3
        PADDW     XMM5, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM5, 5 // Blue and red done
        PSRLW     XMM0, 8 // F: green
        PSRLW     XMM1, 8 // B: green
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSLLW     XMM0, 3
        PAND      XMM0, DQWORD PTR [SSE_0000FF00_ALIGNED] // Green done, alpha is discarded
        POR       XMM0, XMM5
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Alpha = 255 ..
        PXOR      XMM0, XMM4 // .. - Round(P / 255) = Ra
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4
        POP       EBX

@Tail: // Count and 3 pixels left
        TEST      ECX, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [EAX + EDX]
        MOVQ      XMM1, QWORD PTR [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED]
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED]
        PMULLW    XMM4, XMM3
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        CVTDQ2PS  XMM5, XMM4
        MOVAPS    XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED]
        SUBPS     XMM3, XMM5
        DIVPS     XMM2, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PSLLD     XMM4, 24
        CVTPS2DQ  XMM2, XMM2
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0
        MOVDQA    XMM5, XMM0
        PAND      XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM3, XMM1
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM5, XMM3
        PSLLW     XMM5, 7
        PMULHW    XMM5, XMM2
        PSLLW     XMM3, 5
        PADDW     XMM5, XMM3
        PADDW     XMM5, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM5, 5
        PSRLW     XMM0, 8
        PSRLW     XMM1, 8
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSLLW     XMM0, 3
        PAND      XMM0, DQWORD PTR [SSE_0000FF00_ALIGNED]
        POR       XMM0, XMM5
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM0, XMM4
        MOVQ      QWORD PTR [EDX], XMM0
        ADD       EDX, 8

@Tail1:
        TEST      ECX, 1
        JZ        @Exit
        MOVD      XMM0, [EAX + EDX]
        MOVD      XMM1, [EDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED]
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED]
        PMULLW    XMM4, XMM3
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        CVTDQ2PS  XMM5, XMM4
        MOVAPS    XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED]
        SUBPS     XMM3, XMM5
        DIVPS     XMM2, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PSLLD     XMM4, 24
        CVTPS2DQ  XMM2, XMM2
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0
        MOVDQA    XMM5, XMM0
        PAND      XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM3, XMM1
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM5, XMM3
        PSLLW     XMM5, 7
        PMULHW    XMM5, XMM2
        PSLLW     XMM3, 5
        PADDW     XMM5, XMM3
        PADDW     XMM5, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM5, 5
        PSRLW     XMM0, 8
        PSRLW     XMM1, 8
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSLLW     XMM0, 3
        PAND      XMM0, DQWORD PTR [SSE_0000FF00_ALIGNED]
        POR       XMM0, XMM5
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM0, XMM4
        MOVD      [EDX], XMM0
        JMP       @Exit

@Special: // First pixel is transparent or opaque: check all 4
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24 // 0: transparent, -1: opaque
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EBX, XMM2 // One byte per pixel
        TEST      EBX, EBX
        JZ        @Transp
        CMP       EBX, -1
        JNE       @Merge

@Opaque: // Copy Src
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JL        @Done4
        MOVDQU    XMM0, [EAX + EDX]
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EBX, XMM2
        CMP       EBX, -1
        JE        @Opaque
        TEST      EBX, EBX
        JNZ       @Merge

@Transp: // Keep Dst
        ADD       EDX, 16
        SUB       ECX, 4
        JL        @Done4
        MOVDQU    XMM0, [EAX + EDX]
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EBX, XMM2
        TEST      EBX, EBX
        JZ        @Transp
        CMP       EBX, -1
        JE        @Opaque
        JMP       @Merge

@Done4:
        POP       EBX
        JMP       @Tail

@Exit:
{$elseif defined(TARGET_x64)}
        // RCX = Src
        // RDX = Dst
        // R8D = Count
        TEST      R8D, R8D
        JLE       @Exit
        SUB       RCX, RDX // Src is read at [Src - Dst + Dst]
        SUB       R8D, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOV       EAX, [RCX + RDX]
        MOVDQU    XMM0, [RCX + RDX]
        ADD       EAX, $01000000 // Alpha 255 -> 0, alpha 0 -> 1
        CMP       EAX, $02000000 // Below: alpha of the first pixel is 0 or 255
        JB        @Special

@Merge:
        MOVDQU    XMM1, [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24 // Fa
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24 // Ba
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED] // 255 - Fa
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED] // 255 - Ba
        PMULLW    XMM4, XMM3 // P
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED] // Fa * 255 * 16384
        CVTDQ2PS  XMM5, XMM4
        MOVAPS    XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED]
        SUBPS     XMM3, XMM5 // 65025 - P (never 0, so no division by 0)
        DIVPS     XMM2, XMM3 // W
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED] // Round(P / 255)
        PSLLD     XMM4, 24 // to alpha position
        CVTPS2DQ  XMM2, XMM2
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0 // W in both words of each pixel
        MOVDQA    XMM5, XMM0
        PAND      XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED] // F: blue and red
        MOVDQA    XMM3, XMM1
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED] // B: blue and red
        PSUBW     XMM5, XMM3
        PSLLW     XMM5, 7
        PMULHW    XMM5, XMM2
        PSLLW     XMM3, 5
        PADDW     XMM5, XMM3
        PADDW     XMM5, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM5, 5 // Blue and red done
        PSRLW     XMM0, 8 // F: green
        PSRLW     XMM1, 8 // B: green
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSLLW     XMM0, 3
        PAND      XMM0, DQWORD PTR [SSE_0000FF00_ALIGNED] // Green done, alpha is discarded
        POR       XMM0, XMM5
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED] // Alpha = 255 ..
        PXOR      XMM0, XMM4 // .. - Round(P / 255) = Ra
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail: // Count and 3 pixels left
        TEST      R8D, 2
        JZ        @Tail1
        MOVQ      XMM0, QWORD PTR [RCX + RDX]
        MOVQ      XMM1, QWORD PTR [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED]
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED]
        PMULLW    XMM4, XMM3
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        CVTDQ2PS  XMM5, XMM4
        MOVAPS    XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED]
        SUBPS     XMM3, XMM5
        DIVPS     XMM2, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PSLLD     XMM4, 24
        CVTPS2DQ  XMM2, XMM2
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0
        MOVDQA    XMM5, XMM0
        PAND      XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM3, XMM1
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM5, XMM3
        PSLLW     XMM5, 7
        PMULHW    XMM5, XMM2
        PSLLW     XMM3, 5
        PADDW     XMM5, XMM3
        PADDW     XMM5, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM5, 5
        PSRLW     XMM0, 8
        PSRLW     XMM1, 8
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSLLW     XMM0, 3
        PAND      XMM0, DQWORD PTR [SSE_0000FF00_ALIGNED]
        POR       XMM0, XMM5
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM0, XMM4
        MOVQ      QWORD PTR [RDX], XMM0
        ADD       RDX, 8

@Tail1:
        TEST      R8D, 1
        JZ        @Exit
        MOVD      XMM0, [RCX + RDX]
        MOVD      XMM1, [RDX]
        MOVDQA    XMM2, XMM0
        PSRLD     XMM2, 24
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        MOVDQA    XMM4, XMM2
        PXOR      XMM4, DQWORD PTR [SSE_000000FF_ALIGNED]
        PXOR      XMM3, DQWORD PTR [SSE_000000FF_ALIGNED]
        PMULLW    XMM4, XMM3
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        CVTDQ2PS  XMM5, XMM4
        MOVAPS    XMM3, DQWORD PTR [SSE_65025f_EPS_ALIGNED]
        SUBPS     XMM3, XMM5
        DIVPS     XMM2, XMM3
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PSLLD     XMM4, 24
        CVTPS2DQ  XMM2, XMM2
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0
        MOVDQA    XMM5, XMM0
        PAND      XMM5, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM3, XMM1
        PAND      XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM5, XMM3
        PSLLW     XMM5, 7
        PMULHW    XMM5, XMM2
        PSLLW     XMM3, 5
        PADDW     XMM5, XMM3
        PADDW     XMM5, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM5, 5
        PSRLW     XMM0, 8
        PSRLW     XMM1, 8
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSLLW     XMM0, 3
        PAND      XMM0, DQWORD PTR [SSE_0000FF00_ALIGNED]
        POR       XMM0, XMM5
        POR       XMM0, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]
        PXOR      XMM0, XMM4
        MOVD      [RDX], XMM0
        JMP       @Exit

@Special: // First pixel is transparent or opaque: check all 4
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24 // 0: transparent, -1: opaque
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EAX, XMM2 // One byte per pixel
        TEST      EAX, EAX
        JZ        @Transp
        CMP       EAX, -1
        JNE       @Merge

@Opaque: // Copy Src
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JL        @Done4
        MOVDQU    XMM0, [RCX + RDX]
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EAX, XMM2
        CMP       EAX, -1
        JE        @Opaque
        TEST      EAX, EAX
        JNZ       @Merge

@Transp: // Keep Dst
        ADD       RDX, 16
        SUB       R8D, 4
        JL        @Done4
        MOVDQU    XMM0, [RCX + RDX]
        MOVDQA    XMM2, XMM0
        PSRAD     XMM2, 24
        PACKSSDW  XMM2, XMM2
        PACKSSWB  XMM2, XMM2
        MOVD      EAX, XMM2
        TEST      EAX, EAX
        JZ        @Transp
        CMP       EAX, -1
        JE        @Opaque
        JMP       @Merge

@Done4:
        JMP       @Tail

@Exit:
{$ifend}
end;
{$ifend}

//------------------------------------------------------------------------------
// MergeMems
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// MergeMems_SSE41_Sanyin_4
//
// - Merges the same color F into Count pixels, with the math of
//   MergeLine_SSE41_Sanyin_4:
//   P  = (255 - Fa) * (255 - Ba)
//   Ra = 255 - Round(P / 255)
//   W  = Fa * 255 / (65025 - P)
//   Rc = Bc + Round((Fc - Bc) * W)
//
// - Fa * 255 * 16384, 255 - Fa and the channels of F are calculated once.
//
// - Fa = 0 does nothing, Fa = 255 fills the pixels with F.
//
// - Processes 4 pixels per iteration. The 1..3 pixel tail uses the same code.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeMems_SSE41_Sanyin_4(F: TColor32; B: PColor32; Count: Integer);
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- F
  //   EDX <- B
  //   ECX <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //
  // Constants (aligned stack area, calculated once):
  //   [ESP]:      Even channels of F (B, R) as words
  //   [ESP + 16]: Odd channels of F (G, A) as words
  //   [ESP + 32]: 255 - Fa (high word: 255)
  //   [ESP + 48]: Fa * 255 * 16384 (single)
  //

        TEST      ECX, ECX
        JLE       @Exit
        TEST      EAX, $FF000000
        JZ        @Exit            // F completely transparent

        MOVD      XMM0, EAX
        PSHUFD    XMM0, XMM0, 0    // XMM0 <- F F F F

        CMP       EAX, $FF000000
        JNC       @FillWithSource            // F completely opaque

        PUSH      EBP
        MOV       EBP, ESP
        SUB       ESP, 64
        AND       ESP, -16

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM1, XMM0
        PAND      XMM1, XMM7
        MOVDQA    [ESP], XMM1      // Even channels of F
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8
        MOVDQA    [ESP + 16], XMM1 // Odd channels of F
        PSRLD     XMM0, 24         // XMM0 <- Fa
        MOVDQA    XMM1, XMM0
        PXOR      XMM1, XMM7
        MOVDQA    [ESP + 32], XMM1 // 255 - Fa (high word: 255)
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        MOVAPS    [ESP + 48], XMM0 // Fa * 255 * 16384

        SUB       ECX, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM1, [EDX]      // Load 4 pixels

@Merge4:
        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        MOVDQA    XMM4, [ESP + 32]
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PXOR      XMM4, XMM7       // XMM4 <- Ra
        PSLLD     XMM4, 24         // Ra to alpha position

        // W = Fa * 255 * 16384 / (255 * Ra); 255 * Ra >= 255 * Fa > 0
        CVTDQ2PS  XMM3, XMM3
        MOVAPS    XMM2, [ESP + 48]
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0  // W in both words of each dword

        // Blue, Red: Rc = Bc + Round((Fc - Bc) * W / 16384)
        MOVDQA    XMM6, XMM1
        PAND      XMM6, XMM7
        MOVDQA    XMM5, [ESP]
        PSUBW     XMM5, XMM6
        PADDW     XMM5, XMM5
        PMULHRSW  XMM5, XMM2
        PADDW     XMM5, XMM6

        // Green (alpha is discarded)
        PSRLW     XMM1, 8
        MOVDQA    XMM0, [ESP + 16]
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PSLLD     XMM0, 24
        PSRLD     XMM0, 16

        POR       XMM0, XMM5
        POR       XMM0, XMM4

        TEST      ECX, ECX
        JS        @TailStore

        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4
        JZ        @Done

        // Load 1..3 pixels
        CMP       ECX, 2
        JB        @TailLoad1
        MOVQ      XMM1, QWORD PTR [EDX]
        JE        @TailLoaded
        PINSRD    XMM1, DWORD PTR [EDX + 8], 2
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM1, DWORD PTR [EDX]

@TailLoaded:
        NEG       ECX              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       ECX
        CMP       ECX, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [EDX], XMM0
        JE        @Done
        PEXTRD    DWORD PTR [EDX + 8], XMM0, 2
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [EDX], XMM0

@Done:
        MOV       ESP, EBP
        POP       EBP
        JMP       @Exit

@FillWithSource:
        // F completely opaque: fill the pixels with F
        SUB       ECX, 4
        JL        @FillTail

@FillLoop4:
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @FillLoop4

@FillTail:
        ADD       ECX, 4
        JZ        @Exit

@FillTailLoop:
        MOVD      DWORD PTR [EDX], XMM0
        ADD       EDX, 4
        DEC       ECX
        JNZ       @FillTailLoop

@Exit:
{$elseif defined(TARGET_X64)}
  //
  // Parameters (x64):
  //   ECX <- F
  //   RDX <- B
  //   R8D <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //   XMM8, XMM9, XMM10, XMM11, XMM12, XMM13, XMM14
  //

        TEST      R8D, R8D
        JLE       @Done
        TEST      ECX, $FF000000
        JZ        @Done            // F completely transparent

        .SAVENV XMM6
        .SAVENV XMM7
        .SAVENV XMM8
        .SAVENV XMM9
        .SAVENV XMM10
        .SAVENV XMM11
        .SAVENV XMM12
        .SAVENV XMM13
        .SAVENV XMM14

        MOVD      XMM0, ECX
        PSHUFD    XMM0, XMM0, 0    // XMM0 <- F F F F

        CMP       ECX, $FF000000
        JNC       @FillWithSource            // F completely opaque

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM12, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        MOVDQA    XMM13, DQWORD PTR [SSE_00800080_ALIGNED]
        MOVDQA    XMM14, DQWORD PTR [SSE_01010101_ALIGNED]

        MOVDQA    XMM8, XMM0
        PAND      XMM8, XMM7       // XMM8 <- Even channels of F
        MOVDQA    XMM9, XMM0
        PSRLW     XMM9, 8          // XMM9 <- Odd channels of F
        PSRLD     XMM0, 24         // XMM0 <- Fa
        MOVDQA    XMM10, XMM0
        PXOR      XMM10, XMM7      // XMM10 <- 255 - Fa (high word: 255)
        CVTDQ2PS  XMM11, XMM0
        MULPS     XMM11, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED] // XMM11 <- Fa * 255 * 16384

        SUB       R8D, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM1, [RDX]      // Load 4 pixels

@Merge4:
        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        MOVDQA    XMM4, XMM10
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, XMM12
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, XMM13
        PMULHUW   XMM4, XMM14
        PXOR      XMM4, XMM7       // XMM4 <- Ra
        PSLLD     XMM4, 24         // Ra to alpha position

        // W = Fa * 255 * 16384 / (255 * Ra); 255 * Ra >= 255 * Fa > 0
        CVTDQ2PS  XMM3, XMM3
        MOVAPS    XMM2, XMM11
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0  // W in both words of each dword

        // Blue, Red: Rc = Bc + Round((Fc - Bc) * W / 16384)
        MOVDQA    XMM6, XMM1
        PAND      XMM6, XMM7
        MOVDQA    XMM5, XMM8
        PSUBW     XMM5, XMM6
        PADDW     XMM5, XMM5
        PMULHRSW  XMM5, XMM2
        PADDW     XMM5, XMM6

        // Green (alpha is discarded)
        PSRLW     XMM1, 8
        MOVDQA    XMM0, XMM9
        PSUBW     XMM0, XMM1
        PADDW     XMM0, XMM0
        PMULHRSW  XMM0, XMM2
        PADDW     XMM0, XMM1
        PSLLD     XMM0, 24
        PSRLD     XMM0, 16

        POR       XMM0, XMM5
        POR       XMM0, XMM4

        TEST      R8D, R8D
        JS        @TailStore

        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4
        JZ        @Done

        // Load 1..3 pixels
        CMP       R8D, 2
        JB        @TailLoad1
        MOVQ      XMM1, QWORD PTR [RDX]
        JE        @TailLoaded
        PINSRD    XMM1, DWORD PTR [RDX + 8], 2
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM1, DWORD PTR [RDX]

@TailLoaded:
        NEG       R8D              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       R8D
        CMP       R8D, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [RDX], XMM0
        JE        @Done
        PEXTRD    DWORD PTR [RDX + 8], XMM0, 2
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [RDX], XMM0
        JMP       @Done

@FillWithSource:
        // F completely opaque: fill the pixels with F
        SUB       R8D, 4
        JL        @FillTail

@FillLoop4:
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @FillLoop4

@FillTail:
        ADD       R8D, 4
        JZ        @Done

@FillTailLoop:
        MOVD      DWORD PTR [RDX], XMM0
        ADD       RDX, 4
        DEC       R8D
        JNZ       @FillTailLoop

@Done:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeMems_SSE2_Sanyin_4
//
// - SSE2 version of MergeMems_SSE41_Sanyin_4, with the same results.
//
// - PMULHRSW (SSSE3) is replaced by PMULHW (see MergeLine_SSE2_Sanyin_4),
//   PINSRD/PEXTRD (SSE4.1) in the tail by MOVD/PUNPCKLQDQ and PSHUFD/MOVD.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeMems_SSE2_Sanyin_4(F: TColor32; B: PColor32; Count: Integer);
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- F
  //   EDX <- B
  //   ECX <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //
  // Constants (aligned stack area, calculated once):
  //   [ESP]:      Even channels of F (B, R) as words
  //   [ESP + 16]: Odd channels of F (G, A) as words
  //   [ESP + 32]: 255 - Fa (high word: 255)
  //   [ESP + 48]: Fa * 255 * 16384 (single)
  //

        TEST      ECX, ECX
        JLE       @Exit
        TEST      EAX, $FF000000
        JZ        @Exit            // F completely transparent

        MOVD      XMM0, EAX
        PSHUFD    XMM0, XMM0, 0    // XMM0 <- F F F F

        CMP       EAX, $FF000000
        JNC       @FillWithSource            // F completely opaque

        PUSH      EBP
        MOV       EBP, ESP
        SUB       ESP, 64
        AND       ESP, -16

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM1, XMM0
        PAND      XMM1, XMM7
        MOVDQA    [ESP], XMM1      // Even channels of F
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8
        MOVDQA    [ESP + 16], XMM1 // Odd channels of F
        PSRLD     XMM0, 24         // XMM0 <- Fa
        MOVDQA    XMM1, XMM0
        PXOR      XMM1, XMM7
        MOVDQA    [ESP + 32], XMM1 // 255 - Fa (high word: 255)
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED]
        MOVAPS    [ESP + 48], XMM0 // Fa * 255 * 16384

        SUB       ECX, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM1, [EDX]      // Load 4 pixels

@Merge4:
        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        MOVDQA    XMM4, [ESP + 32]
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PXOR      XMM4, XMM7       // XMM4 <- Ra
        PSLLD     XMM4, 24         // Ra to alpha position

        // W = Fa * 255 * 16384 / (255 * Ra); 255 * Ra >= 255 * Fa > 0
        CVTDQ2PS  XMM3, XMM3
        MOVAPS    XMM2, [ESP + 48]
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0  // W in both words of each dword

        // Blue, Red: Rc = (Bc * 32 + 16 + ((Fc - Bc) * 128 * W) shr 16) shr 5
        MOVDQA    XMM6, XMM1
        PAND      XMM6, XMM7
        MOVDQA    XMM5, [ESP]
        PSUBW     XMM5, XMM6
        PSLLW     XMM5, 7
        PMULHW    XMM5, XMM2
        PSLLW     XMM6, 5
        PADDW     XMM5, XMM6
        PADDW     XMM5, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM5, 5

        // Green (alpha is discarded)
        PSRLW     XMM1, 8
        MOVDQA    XMM0, [ESP + 16]
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00100010_ALIGNED]
        PSRLW     XMM0, 5
        PSLLD     XMM0, 24
        PSRLD     XMM0, 16

        POR       XMM0, XMM5
        POR       XMM0, XMM4

        TEST      ECX, ECX
        JS        @TailStore

        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4
        JZ        @Done

        // Load 1..3 pixels
        CMP       ECX, 2
        JB        @TailLoad1
        MOVQ      XMM1, QWORD PTR [EDX]
        JE        @TailLoaded
        MOVD      XMM5, DWORD PTR [EDX + 8]
        PUNPCKLQDQ XMM1, XMM5
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM1, DWORD PTR [EDX]

@TailLoaded:
        NEG       ECX              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       ECX
        CMP       ECX, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [EDX], XMM0
        JE        @Done
        PSHUFD    XMM0, XMM0, $02
        MOVD      DWORD PTR [EDX + 8], XMM0
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [EDX], XMM0

@Done:
        MOV       ESP, EBP
        POP       EBP
        JMP       @Exit

@FillWithSource:
        // F completely opaque: fill the pixels with F
        SUB       ECX, 4
        JL        @FillTail

@FillLoop4:
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @FillLoop4

@FillTail:
        ADD       ECX, 4
        JZ        @Exit

@FillTailLoop:
        MOVD      DWORD PTR [EDX], XMM0
        ADD       EDX, 4
        DEC       ECX
        JNZ       @FillTailLoop

@Exit:
{$elseif defined(TARGET_X64)}
  //
  // Parameters (x64):
  //   ECX <- F
  //   RDX <- B
  //   R8D <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //   XMM8, XMM9, XMM10, XMM11, XMM12, XMM13, XMM14, XMM15
  //

        TEST      R8D, R8D
        JLE       @Done
        TEST      ECX, $FF000000
        JZ        @Done            // F completely transparent

        .SAVENV XMM6
        .SAVENV XMM7
        .SAVENV XMM8
        .SAVENV XMM9
        .SAVENV XMM10
        .SAVENV XMM11
        .SAVENV XMM12
        .SAVENV XMM13
        .SAVENV XMM14
        .SAVENV XMM15

        MOVD      XMM0, ECX
        PSHUFD    XMM0, XMM0, 0    // XMM0 <- F F F F

        CMP       ECX, $FF000000
        JNC       @FillWithSource            // F completely opaque

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM12, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        MOVDQA    XMM13, DQWORD PTR [SSE_00800080_ALIGNED]
        MOVDQA    XMM14, DQWORD PTR [SSE_01010101_ALIGNED]
        MOVDQA    XMM15, DQWORD PTR [SSE_00100010_ALIGNED]

        MOVDQA    XMM8, XMM0
        PAND      XMM8, XMM7       // XMM8 <- Even channels of F
        MOVDQA    XMM9, XMM0
        PSRLW     XMM9, 8          // XMM9 <- Odd channels of F
        PSRLD     XMM0, 24         // XMM0 <- Fa
        MOVDQA    XMM10, XMM0
        PXOR      XMM10, XMM7      // XMM10 <- 255 - Fa (high word: 255)
        CVTDQ2PS  XMM11, XMM0
        MULPS     XMM11, DQWORD PTR [SSE_W14_SCALE_FLOAT_ALIGNED] // XMM11 <- Fa * 255 * 16384

        SUB       R8D, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM1, [RDX]      // Load 4 pixels

@Merge4:
        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        MOVDQA    XMM4, XMM10
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // 255 * Ra = 65025 - P (high word: 0)
        MOVDQA    XMM3, XMM12
        PSUBW     XMM3, XMM4

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, XMM13
        PMULHUW   XMM4, XMM14
        PXOR      XMM4, XMM7       // XMM4 <- Ra
        PSLLD     XMM4, 24         // Ra to alpha position

        // W = Fa * 255 * 16384 / (255 * Ra); 255 * Ra >= 255 * Fa > 0
        CVTDQ2PS  XMM3, XMM3
        MOVAPS    XMM2, XMM11
        DIVPS     XMM2, XMM3
        CVTPS2DQ  XMM2, XMM2       // XMM2 <- W (0..16384)
        PSHUFLW   XMM2, XMM2, $A0
        PSHUFHW   XMM2, XMM2, $A0  // W in both words of each dword

        // Blue, Red: Rc = (Bc * 32 + 16 + ((Fc - Bc) * 128 * W) shr 16) shr 5
        MOVDQA    XMM6, XMM1
        PAND      XMM6, XMM7
        MOVDQA    XMM5, XMM8
        PSUBW     XMM5, XMM6
        PSLLW     XMM5, 7
        PMULHW    XMM5, XMM2
        PSLLW     XMM6, 5
        PADDW     XMM5, XMM6
        PADDW     XMM5, XMM15
        PSRLW     XMM5, 5

        // Green (alpha is discarded)
        PSRLW     XMM1, 8
        MOVDQA    XMM0, XMM9
        PSUBW     XMM0, XMM1
        PSLLW     XMM0, 7
        PMULHW    XMM0, XMM2
        PSLLW     XMM1, 5
        PADDW     XMM0, XMM1
        PADDW     XMM0, XMM15
        PSRLW     XMM0, 5
        PSLLD     XMM0, 24
        PSRLD     XMM0, 16

        POR       XMM0, XMM5
        POR       XMM0, XMM4

        TEST      R8D, R8D
        JS        @TailStore

        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4
        JZ        @Done

        // Load 1..3 pixels
        CMP       R8D, 2
        JB        @TailLoad1
        MOVQ      XMM1, QWORD PTR [RDX]
        JE        @TailLoaded
        MOVD      XMM5, DWORD PTR [RDX + 8]
        PUNPCKLQDQ XMM1, XMM5
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM1, DWORD PTR [RDX]

@TailLoaded:
        NEG       R8D              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       R8D
        CMP       R8D, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [RDX], XMM0
        JE        @Done
        PSHUFD    XMM0, XMM0, $02
        MOVD      DWORD PTR [RDX + 8], XMM0
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [RDX], XMM0
        JMP       @Done

@FillWithSource:
        // F completely opaque: fill the pixels with F
        SUB       R8D, 4
        JL        @FillTail

@FillLoop4:
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @FillLoop4

@FillTail:
        ADD       R8D, 4
        JZ        @Done

@FillTailLoop:
        MOVD      DWORD PTR [RDX], XMM0
        ADD       RDX, 4
        DEC       R8D
        JNZ       @FillTailLoop

@Done:
{$ifend}
end;
{$ifend}



//------------------------------------------------------------------------------
// MergeMems_SSE41_Float_Sanyin_2
//
// - Merges the same color F into Count pixels, with the math of
//   MergeLine_SSE41_Float_Sanyin_2:
//   P  = (255 - Fa) * (255 - Ba)
//   Ra = 255 - Round(P / 255)
//   Rc = Bc + Round((Fc - Bc) * Fa * 255 / (65025 - P))
//
// - Fa * 255, 255 - Fa and the channels of F are calculated once.
//
// - Fa = 0 does nothing, Fa = 255 fills the pixels with F.
//
// - Processes 4 pixels per iteration. The 1..3 pixel tail uses the same code.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeMems_SSE41_Float_Sanyin_2(F: TColor32; B: PColor32; Count: Integer);
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- F
  //   EDX <- B
  //   ECX <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //
  // Constants (aligned stack area, calculated once):
  //   [ESP]:      Fb
  //   [ESP + 16]: Fg
  //   [ESP + 32]: Fr
  //   [ESP + 48]: 255 - Fa (high word: 255)
  //   [ESP + 64]: wF = Fa * 255 (single)
  //

        TEST      ECX, ECX
        JLE       @Exit
        TEST      EAX, $FF000000
        JZ        @Exit            // F completely transparent

        MOVD      XMM0, EAX
        PSHUFD    XMM0, XMM0, 0    // XMM0 <- F F F F

        CMP       EAX, $FF000000
        JNC       @FillWithSource  // F completely opaque

        PUSH      EBP
        MOV       EBP, ESP
        SUB       ESP, 80
        AND       ESP, -16

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM1, XMM0
        PSLLD     XMM1, 24
        PSRLD     XMM1, 24
        MOVDQA    [ESP], XMM1      // Fb
        MOVDQA    XMM1, XMM0
        PSLLD     XMM1, 16
        PSRLD     XMM1, 24
        MOVDQA    [ESP + 16], XMM1 // Fg
        MOVDQA    XMM1, XMM0
        PSLLD     XMM1, 8
        PSRLD     XMM1, 24
        MOVDQA    [ESP + 32], XMM1 // Fr
        PSRLD     XMM0, 24         // XMM0 <- Fa
        MOVDQA    XMM1, XMM0
        PXOR      XMM1, XMM7
        MOVDQA    [ESP + 48], XMM1 // 255 - Fa (high word: 255)
        PMULLW    XMM0, XMM7
        CVTDQ2PS  XMM0, XMM0
        MOVAPS    [ESP + 64], XMM0 // wF = Fa * 255

        SUB       ECX, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM1, [EDX]      // Load 4 pixels

@Merge4:
        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        MOVDQA    XMM4, [ESP + 48]
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // D = 255 * RaExact = 65025 - P (high word: 0); D >= 255 * Fa > 0
        MOVDQA    XMM3, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        PSUBW     XMM3, XMM4
        CVTDQ2PS  XMM3, XMM3

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PXOR      XMM4, XMM7       // XMM4 <- Ra
        PSLLD     XMM4, 24         // Ra to alpha position

        MOVAPS    XMM2, [ESP + 64] // XMM2 <- wF

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        // Blue
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 24
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, [ESP]
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        POR       XMM4, XMM5

        // Green
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 16
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, [ESP + 16]
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 8
        POR       XMM4, XMM5

        // Red
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 8
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, [ESP + 32]
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 16
        POR       XMM4, XMM5

        MOVDQA    XMM0, XMM4

        TEST      ECX, ECX
        JS        @TailStore

        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4
        JZ        @Done

        // Load 1..3 pixels
        CMP       ECX, 2
        JB        @TailLoad1
        MOVQ      XMM1, QWORD PTR [EDX]
        JE        @TailLoaded
        PINSRD    XMM1, DWORD PTR [EDX + 8], 2
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM1, DWORD PTR [EDX]

@TailLoaded:
        NEG       ECX              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       ECX
        CMP       ECX, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [EDX], XMM0
        JE        @Done
        PEXTRD    DWORD PTR [EDX + 8], XMM0, 2
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [EDX], XMM0

@Done:
        MOV       ESP, EBP
        POP       EBP
        JMP       @Exit

@FillWithSource:
        // F completely opaque: fill the pixels with F
        SUB       ECX, 4
        JL        @FillTail

@FillLoop4:
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @FillLoop4

@FillTail:
        ADD       ECX, 4
        JZ        @Exit

@FillTailLoop:
        MOVD      DWORD PTR [EDX], XMM0
        ADD       EDX, 4
        DEC       ECX
        JNZ       @FillTailLoop

@Exit:
{$elseif defined(TARGET_X64)}
  //
  // Parameters (x64):
  //   ECX <- F
  //   RDX <- B
  //   R8D <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //   XMM8, XMM9, XMM10, XMM11, XMM12, XMM13, XMM14, XMM15
  //

        TEST      R8D, R8D
        JLE       @Done
        TEST      ECX, $FF000000
        JZ        @Done            // F completely transparent

        .SAVENV XMM6
        .SAVENV XMM7
        .SAVENV XMM8
        .SAVENV XMM9
        .SAVENV XMM10
        .SAVENV XMM11
        .SAVENV XMM12
        .SAVENV XMM13
        .SAVENV XMM14
        .SAVENV XMM15

        MOVD      XMM0, ECX
        PSHUFD    XMM0, XMM0, 0    // XMM0 <- F F F F

        CMP       ECX, $FF000000
        JNC       @FillWithSource  // F completely opaque

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM13, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        MOVDQA    XMM14, DQWORD PTR [SSE_00800080_ALIGNED]
        MOVDQA    XMM15, DQWORD PTR [SSE_01010101_ALIGNED]

        MOVDQA    XMM8, XMM0
        PSLLD     XMM8, 24
        PSRLD     XMM8, 24         // XMM8 <- Fb
        MOVDQA    XMM9, XMM0
        PSLLD     XMM9, 16
        PSRLD     XMM9, 24         // XMM9 <- Fg
        MOVDQA    XMM10, XMM0
        PSLLD     XMM10, 8
        PSRLD     XMM10, 24        // XMM10 <- Fr
        PSRLD     XMM0, 24         // XMM0 <- Fa
        MOVDQA    XMM11, XMM0
        PXOR      XMM11, XMM7      // XMM11 <- 255 - Fa (high word: 255)
        PMULLW    XMM0, XMM7
        CVTDQ2PS  XMM12, XMM0      // XMM12 <- wF = Fa * 255

        SUB       R8D, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM1, [RDX]      // Load 4 pixels

@Merge4:
        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        MOVDQA    XMM4, XMM11
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // D = 255 * RaExact = 65025 - P (high word: 0); D >= 255 * Fa > 0
        MOVDQA    XMM3, XMM13
        PSUBW     XMM3, XMM4
        CVTDQ2PS  XMM3, XMM3

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, XMM14
        PMULHUW   XMM4, XMM15
        PXOR      XMM4, XMM7       // XMM4 <- Ra
        PSLLD     XMM4, 24         // Ra to alpha position

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        // Blue
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 24
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, XMM8
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM12
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        POR       XMM4, XMM5

        // Green
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 16
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, XMM9
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM12
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 8
        POR       XMM4, XMM5

        // Red
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 8
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, XMM10
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM12
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 16
        POR       XMM4, XMM5

        MOVDQA    XMM0, XMM4

        TEST      R8D, R8D
        JS        @TailStore

        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4
        JZ        @Done

        // Load 1..3 pixels
        CMP       R8D, 2
        JB        @TailLoad1
        MOVQ      XMM1, QWORD PTR [RDX]
        JE        @TailLoaded
        PINSRD    XMM1, DWORD PTR [RDX + 8], 2
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM1, DWORD PTR [RDX]

@TailLoaded:
        NEG       R8D              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       R8D
        CMP       R8D, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [RDX], XMM0
        JE        @Done
        PEXTRD    DWORD PTR [RDX + 8], XMM0, 2
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [RDX], XMM0
        JMP       @Done

@FillWithSource:
        // F completely opaque: fill the pixels with F
        SUB       R8D, 4
        JL        @FillTail

@FillLoop4:
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @FillLoop4

@FillTail:
        ADD       R8D, 4
        JZ        @Done

@FillTailLoop:
        MOVD      DWORD PTR [RDX], XMM0
        ADD       RDX, 4
        DEC       R8D
        JNZ       @FillTailLoop

@Done:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeMems_SSE2_Float_Sanyin_2
//
// - SSE2 version of MergeMems_SSE41_Float_Sanyin_2, with the same results.
//
// - PINSRD/PEXTRD in the tail are replaced by MOVD and shuffles.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
{$if not defined(FPC)}
procedure MergeMems_SSE2_Float_Sanyin_2(F: TColor32; B: PColor32; Count: Integer);
asm
{$if defined(TARGET_X86)}
  //
  // Parameters (x86):
  //   EAX <- F
  //   EDX <- B
  //   ECX <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //
  // Constants (aligned stack area, calculated once):
  //   [ESP]:      Fb
  //   [ESP + 16]: Fg
  //   [ESP + 32]: Fr
  //   [ESP + 48]: 255 - Fa (high word: 255)
  //   [ESP + 64]: wF = Fa * 255 (single)
  //

        TEST      ECX, ECX
        JLE       @Exit
        TEST      EAX, $FF000000
        JZ        @Exit            // F completely transparent

        MOVD      XMM0, EAX
        PSHUFD    XMM0, XMM0, 0    // XMM0 <- F F F F

        CMP       EAX, $FF000000
        JNC       @FillWithSource  // F completely opaque

        PUSH      EBP
        MOV       EBP, ESP
        SUB       ESP, 80
        AND       ESP, -16

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM1, XMM0
        PSLLD     XMM1, 24
        PSRLD     XMM1, 24
        MOVDQA    [ESP], XMM1      // Fb
        MOVDQA    XMM1, XMM0
        PSLLD     XMM1, 16
        PSRLD     XMM1, 24
        MOVDQA    [ESP + 16], XMM1 // Fg
        MOVDQA    XMM1, XMM0
        PSLLD     XMM1, 8
        PSRLD     XMM1, 24
        MOVDQA    [ESP + 32], XMM1 // Fr
        PSRLD     XMM0, 24         // XMM0 <- Fa
        MOVDQA    XMM1, XMM0
        PXOR      XMM1, XMM7
        MOVDQA    [ESP + 48], XMM1 // 255 - Fa (high word: 255)
        PMULLW    XMM0, XMM7
        CVTDQ2PS  XMM0, XMM0
        MOVAPS    [ESP + 64], XMM0 // wF = Fa * 255

        SUB       ECX, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM1, [EDX]      // Load 4 pixels

@Merge4:
        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        MOVDQA    XMM4, [ESP + 48]
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // D = 255 * RaExact = 65025 - P (high word: 0); D >= 255 * Fa > 0
        MOVDQA    XMM3, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        PSUBW     XMM3, XMM4
        CVTDQ2PS  XMM3, XMM3

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM4, DQWORD PTR [SSE_01010101_ALIGNED]
        PXOR      XMM4, XMM7       // XMM4 <- Ra
        PSLLD     XMM4, 24         // Ra to alpha position

        MOVAPS    XMM2, [ESP + 64] // XMM2 <- wF

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        // Blue
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 24
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, [ESP]
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        POR       XMM4, XMM5

        // Green
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 16
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, [ESP + 16]
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 8
        POR       XMM4, XMM5

        // Red
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 8
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, [ESP + 32]
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM2
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 16
        POR       XMM4, XMM5

        MOVDQA    XMM0, XMM4

        TEST      ECX, ECX
        JS        @TailStore

        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4
        JZ        @Done

        // Load 1..3 pixels
        CMP       ECX, 2
        JB        @TailLoad1
        MOVQ      XMM1, QWORD PTR [EDX]
        JE        @TailLoaded
        MOVD      XMM5, DWORD PTR [EDX + 8]
        PUNPCKLQDQ XMM1, XMM5
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM1, DWORD PTR [EDX]

@TailLoaded:
        NEG       ECX              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       ECX
        CMP       ECX, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [EDX], XMM0
        JE        @Done
        PSHUFD    XMM0, XMM0, $02
        MOVD      DWORD PTR [EDX + 8], XMM0
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [EDX], XMM0

@Done:
        MOV       ESP, EBP
        POP       EBP
        JMP       @Exit

@FillWithSource:
        // F completely opaque: fill the pixels with F
        SUB       ECX, 4
        JL        @FillTail

@FillLoop4:
        MOVDQU    [EDX], XMM0
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @FillLoop4

@FillTail:
        ADD       ECX, 4
        JZ        @Exit

@FillTailLoop:
        MOVD      DWORD PTR [EDX], XMM0
        ADD       EDX, 4
        DEC       ECX
        JNZ       @FillTailLoop

@Exit:
{$elseif defined(TARGET_X64)}
  //
  // Parameters (x64):
  //   ECX <- F
  //   RDX <- B
  //   R8D <- Count
  //
  // SSE register usage:
  //   XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7
  //   XMM8, XMM9, XMM10, XMM11, XMM12, XMM13, XMM14, XMM15
  //

        TEST      R8D, R8D
        JLE       @Done
        TEST      ECX, $FF000000
        JZ        @Done            // F completely transparent

        .SAVENV XMM6
        .SAVENV XMM7
        .SAVENV XMM8
        .SAVENV XMM9
        .SAVENV XMM10
        .SAVENV XMM11
        .SAVENV XMM12
        .SAVENV XMM13
        .SAVENV XMM14
        .SAVENV XMM15

        MOVD      XMM0, ECX
        PSHUFD    XMM0, XMM0, 0    // XMM0 <- F F F F

        CMP       ECX, $FF000000
        JNC       @FillWithSource  // F completely opaque

        MOVDQA    XMM7, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM13, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        MOVDQA    XMM14, DQWORD PTR [SSE_00800080_ALIGNED]
        MOVDQA    XMM15, DQWORD PTR [SSE_01010101_ALIGNED]

        MOVDQA    XMM8, XMM0
        PSLLD     XMM8, 24
        PSRLD     XMM8, 24         // XMM8 <- Fb
        MOVDQA    XMM9, XMM0
        PSLLD     XMM9, 16
        PSRLD     XMM9, 24         // XMM9 <- Fg
        MOVDQA    XMM10, XMM0
        PSLLD     XMM10, 8
        PSRLD     XMM10, 24        // XMM10 <- Fr
        PSRLD     XMM0, 24         // XMM0 <- Fa
        MOVDQA    XMM11, XMM0
        PXOR      XMM11, XMM7      // XMM11 <- 255 - Fa (high word: 255)
        PMULLW    XMM0, XMM7
        CVTDQ2PS  XMM12, XMM0      // XMM12 <- wF = Fa * 255

        SUB       R8D, 4
        JL        @Tail

@Loop4:
        MOVDQU    XMM1, [RDX]      // Load 4 pixels

@Merge4:
        // P = (255 - Fa) * (255 - Ba)
        MOVDQA    XMM3, XMM1
        PSRLD     XMM3, 24
        PXOR      XMM3, XMM7       // XMM3 <- 255 - Ba (high word: 255)
        MOVDQA    XMM4, XMM11
        PMULLW    XMM4, XMM3       // XMM4 <- P (high word: 65025)

        // D = 255 * RaExact = 65025 - P (high word: 0); D >= 255 * Fa > 0
        MOVDQA    XMM3, XMM13
        PSUBW     XMM3, XMM4
        CVTDQ2PS  XMM3, XMM3

        // Ra = 255 - Round(P / 255)
        PADDW     XMM4, XMM14
        PMULHUW   XMM4, XMM15
        PXOR      XMM4, XMM7       // XMM4 <- Ra
        PSLLD     XMM4, 24         // Ra to alpha position

        // Rc = Bc + Round((Fc - Bc) * wF / D)
        // Blue
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 24
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, XMM8
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM12
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        POR       XMM4, XMM5

        // Green
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 16
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, XMM9
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM12
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 8
        POR       XMM4, XMM5

        // Red
        MOVDQA    XMM6, XMM1
        PSLLD     XMM6, 8
        PSRLD     XMM6, 24         // XMM6 <- Bc
        MOVDQA    XMM5, XMM10
        PSUBD     XMM5, XMM6
        CVTDQ2PS  XMM5, XMM5
        MULPS     XMM5, XMM12
        DIVPS     XMM5, XMM3
        CVTPS2DQ  XMM5, XMM5
        PADDD     XMM5, XMM6
        PSLLD     XMM5, 16
        POR       XMM4, XMM5

        MOVDQA    XMM0, XMM4

        TEST      R8D, R8D
        JS        @TailStore

        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4
        JZ        @Done

        // Load 1..3 pixels
        CMP       R8D, 2
        JB        @TailLoad1
        MOVQ      XMM1, QWORD PTR [RDX]
        JE        @TailLoaded
        MOVD      XMM5, DWORD PTR [RDX + 8]
        PUNPCKLQDQ XMM1, XMM5
        JMP       @TailLoaded

@TailLoad1:
        MOVD      XMM1, DWORD PTR [RDX]

@TailLoaded:
        NEG       R8D              // Negative count marks the tail
        JMP       @Merge4

@TailStore:
        NEG       R8D
        CMP       R8D, 2
        JB        @TailStore1
        MOVQ      QWORD PTR [RDX], XMM0
        JE        @Done
        PSHUFD    XMM0, XMM0, $02
        MOVD      DWORD PTR [RDX + 8], XMM0
        JMP       @Done

@TailStore1:
        MOVD      DWORD PTR [RDX], XMM0
        JMP       @Done

@FillWithSource:
        // F completely opaque: fill the pixels with F
        SUB       R8D, 4
        JL        @FillTail

@FillLoop4:
        MOVDQU    [RDX], XMM0
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @FillLoop4

@FillTail:
        ADD       R8D, 4
        JZ        @Done

@FillTailLoop:
        MOVD      DWORD PTR [RDX], XMM0
        ADD       RDX, 4
        DEC       R8D
        JNZ       @FillTailLoop

@Done:
{$ifend}
end;
{$ifend}


//------------------------------------------------------------------------------
// MergeLine_SSE2_Float_Sanyin
//
// - SSE2 version of MergeLine_SSE41_Float_Sanyin.
//
// - PTEST is replaced by PAND/PCMPEQD/PMOVMSKB.
//
// - 0.02 % of the pixels differ from the reference, none by more than 1.
//------------------------------------------------------------------------------
procedure MergeLine_SSE2_Float_Sanyin(Src, Dst: PColor32; Count: Integer);{$IFDEF FPC} assembler; {$IFDEF TARGET_X64}nostackframe;{$ENDIF} {$ENDIF}
asm
{$if defined(TARGET_x86)}
  // EAX = Src
  // EDX = Dst
  // ECX = Count
  // XMM6 = Fa
  // XMM7 = Ra
  // XMM0/XMM1 = Src/Dst R
  // XMM2/XMM3 = Src/Dst G
  // XMM4/XMM5 = Src/Dst B

        TEST      ECX, ECX
        JLE       @Exit

        PUSH      ESI
        PUSH      EDI
        PUSH      EBX
        MOV       ESI, EAX
        MOV       EDI, EDX
        MOV       EBX, ECX

        // EBX <- Count div 4
        // EDX <- Count mod 4
        MOV       EDX, EBX
        AND       EDX, 3
        SHR       EBX, 2

        TEST      EBX, EBX
        JZ        @CheckRemainder

@Loop4:
        MOVDQU    XMM0, [ESI]           // Load Src
        // XMM6 = $FF000000 each DWORD
        MOVDQA    XMM6, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]

        // Source alpha = 0?  (SSE2: PTEST emulated via PAND/PCMPEQD/PMOVMSKB)
        MOVDQA    XMM1, XMM0
        PAND      XMM1, XMM6            // XMM1 = masked alpha bits (per pixel)
        PXOR      XMM2, XMM2
        PCMPEQD   XMM2, XMM1            // FFFFFFFF per DWORD where alpha = 0
        PMOVMSKB  EAX, XMM2
        CMP       EAX, 0FFFFh
        JE        @Next4                // all 4 alphas are zero -> keep Dst

        PCMPEQD   XMM1, XMM6            // FFFFFFFF per DWORD where alpha = 255
        PMOVMSKB  EAX, XMM1
        CMP       EAX, 0FFFFh
        JE        @Opaque4              // all 4 alphas are 255 -> copy Src

        MOVDQU    XMM1, [EDI]

        // Fa
        // XMM6 = Fa0 Fa1 Fa2 Fa3
        MOVDQA    XMM6, XMM0            // Extract alphas
        PSRLD     XMM6, 24
        CVTDQ2PS  XMM6, XMM6

        // Ba
        // XMM7 = Ba0 Ba1 Ba2 Ba3
        MOVDQA    XMM7, XMM1            // Extract alphas
        PSRLD     XMM7, 24
        CVTDQ2PS  XMM7, XMM7


        // Ra = Fa + Ba * (255 - Fa) / 255
        // XMM2 = Ba * (255 - Fa) / 255
        // XMM7 = Ra
        MOVDQA    XMM2, DQWORD PTR [SSE_255f_ALIGNED]
        SUBPS     XMM2, XMM6
        MULPS     XMM2, XMM7
        MULPS     XMM2, DQWORD PTR [SSE_INV255_FLOAT_ALIGNED]
        MOVAPS    XMM7, XMM6
        ADDPS     XMM7, XMM2            // Ra = Fa + T


        // Save Ra, before clamp
        MOVAPS    XMM2, XMM7
        //ADDPS     XMM2, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM2, XMM2
        CVTPS2DQ XMM2, XMM2
        // 000000AA 000000BB 000000CC 000000DD -> 00000000 00000000 00000000 AABBCCDD
        // (SSE2: PACKSSDW/PACKUSWB instead of PSHUFB)
        PACKSSDW  XMM2, XMM2            // pack dwords -> words
        PACKUSWB  XMM2, XMM2            // pack words -> bytes, low dword = packed result
        MOVD      EAX, XMM2             // save Ra to EAX
        // Clamp Max(Ra, 1) to prevent div by zero
        MAXPS     XMM7, DQWORD PTR [SSE_FloatOne_ALIGNED]

//        // calc reciprocal
//        MOVAPS    XMM2, DQWORD PTR [SSE_ONE_PS_ALIGNED]
//        DIVPS     XMM2, XMM7                              // XMM1 <- 1 / Ra
//        MOVAPS    XMM7, XMM2

        // Red
        // Rc = Bc + Fa * (Fc - Bc) / Ra
        //MOVDQU    XMM0, [ESI]         // Already loaded!
        PSLLD     XMM0, 8
        PSRLD     XMM0, 24
        CVTDQ2PS  XMM0, XMM0            // Convert to float

        //MOVDQU    XMM1, [EDI]         // Already loaded!
        PSLLD     XMM1, 8
        PSRLD     XMM1, 24
        CVTDQ2PS  XMM1, XMM1            // Convert to float

        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM6
        DIVPS     XMM0, XMM7 // MULPS     XMM0, XMM7
        ADDPS     XMM0, XMM1
        //ADDPS     XMM0, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM0, XMM0
        CVTPS2DQ XMM0, XMM0             // Round - instead of add 0.5, then trunc (CVTTPS2DQ)
        // 000000AA 000000BB 000000CC 000000DD -> 00000000 00000000 00000000 AABBCCDD
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0

        // Green
        MOVDQU    XMM2, [ESI]
        PSLLD     XMM2, 16
        PSRLD     XMM2, 24
        CVTDQ2PS  XMM2, XMM2
        MOVDQU    XMM3, [EDI]
        PSLLD     XMM3, 16
        PSRLD     XMM3, 24
        CVTDQ2PS  XMM3, XMM3
        SUBPS     XMM2, XMM3
        MULPS     XMM2, XMM6
        DIVPS     XMM2, XMM7 //MULPS     XMM2, XMM7
        ADDPS     XMM2, XMM3
        //ADDPS     XMM2, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM2, XMM2
        CVTPS2DQ XMM2, XMM2             // Round - instead of add 0.5, then trunc (CVTTPS2DQ)
        PACKSSDW  XMM2, XMM2
        PACKUSWB  XMM2, XMM2

        // Blue
        MOVDQU    XMM4, [ESI]
        PSLLD     XMM4, 24
        PSRLD     XMM4, 24
        CVTDQ2PS  XMM4, XMM4
        MOVDQU    XMM5, [EDI]
        PSLLD     XMM5, 24
        PSRLD     XMM5, 24
        CVTDQ2PS  XMM5, XMM5
        SUBPS     XMM4, XMM5
        MULPS     XMM4, XMM6
        DIVPS     XMM4, XMM7 //MULPS     XMM4, XMM7
        ADDPS     XMM4, XMM5
        //ADDPS     XMM4, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM4, XMM4
        CVTPS2DQ XMM4, XMM4             // Round - instead of add 0.5, then trunc (CVTTPS2DQ)
        PACKSSDW  XMM4, XMM4
        PACKUSWB  XMM4, XMM4

        // Reload Alpha (saved earlier)
        MOVD      XMM7, EAX
        // XMM0 = R0 R1 R2 R3
        // XMM2 = G0 G1 G2 G3
        // XMM4 = B0 B1 B2 B3
        // XMM7 = A0 A1 A2 A3
        PUNPCKLBW XMM4, XMM2
        PUNPCKLBW XMM0, XMM7
        PUNPCKLWD XMM4, XMM0

        MOVDQU    [EDI], XMM4
        JMP       @Next4

@Opaque4:
        // Src alpha is 255 for all 4 pixels
        MOVDQU    [EDI], XMM0

@Next4:
        ADD       ESI, 16
        ADD       EDI, 16
        DEC       EBX
        JNZ       @Loop4

        // Remainder: 1..3 pixels
@CheckRemainder:
        TEST      EDX, EDX
        JZ        @Done

@Loop1:
        MOV       EAX, [ESI]
        MOV       ECX, [EDI]

        // Src alpha
        MOV       EBX, EAX
        SHR       EBX, 24

        // alpha = 0 -> preserve destination
        TEST      EBX, EBX
        JZ        @Next1

        // alpha = 255 -> copy source
        CMP       EBX, 255
        JE        @Opaque1

        // Fa
        CVTSI2SS  XMM6, EBX

        // Ba
        MOV       EBX, ECX
        SHR       EBX, 24
        CVTSI2SS  XMM7, EBX

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVSS     XMM2, DWORD PTR [SSE_255f_ALIGNED]
        SUBSS     XMM2, XMM6
        MULSS     XMM2, XMM7
        MULSS     XMM2, DWORD PTR [SSE_INV255_FLOAT_ALIGNED]

        // Ra = Fa + T
        MOVSS     XMM7, XMM6
        ADDSS     XMM7, XMM2
        MOVSS     XMM2, XMM7
        MAXSS     XMM2, DWORD PTR [SSE_FloatOne_ALIGNED]
        MOVSS     XMM3, DWORD PTR [SSE_FloatOne_ALIGNED]
        DIVSS     XMM3, XMM2
        MOVSS     XMM2, XMM3          // XMM2 <- 1.0 / Ra

        // Blue
        MOVZX     EBX, BYTE PTR [ESI]
        MOVZX     EAX, BYTE PTR [EDI]
        CVTSI2SS  XMM0, EBX
        CVTSI2SS  XMM1, EAX
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // DIVSS     XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EBX, XMM0
        CVTSS2SI EBX, XMM0

        // Green
        MOVZX     EAX, BYTE PTR [ESI + 1]
        MOVZX     ECX, BYTE PTR [EDI + 1]
        CVTSI2SS  XMM0, EAX
        CVTSI2SS  XMM1, ECX
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // DIVSS     XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM0
        CVTSS2SI EAX, XMM0
        SHL       EAX, 8
        OR        EBX, EAX

        // Red
        MOVZX     EAX, BYTE PTR [ESI + 2]
        MOVZX     ECX, BYTE PTR [EDI + 2]
        CVTSI2SS  XMM0, EAX
        CVTSI2SS  XMM1, ECX
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // DIVSS     XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM0
        CVTSS2SI EAX, XMM0
        SHL       EAX, 16
        OR        EBX, EAX

        // Alpha
        //ADDSS     XMM7, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM7
        CVTSS2SI EAX, XMM7
        SHL       EAX, 24
        OR        EBX, EAX
        MOV       [EDI], EBX
        JMP       @Next1

@Opaque1:
        MOV       [EDI], EAX

@Next1:
        ADD       ESI, 4
        ADD       EDI, 4
        DEC       EDX
        JNZ       @Loop1

@Done:
        POP       EBX
        POP       EDI
        POP       ESI

@Exit:
{$elseif defined(TARGET_x64)}
  // RCX  = Src
  // RDX  = Dst
  // R8D  = Count

        TEST      R8D, R8D
        JLE       @Exit

        SUB       RSP, 96
        MOVDQU    [RSP], XMM6
        MOVDQU    [RSP + 16], XMM7
        MOVDQU    [RSP + 32], XMM8
        MOVDQU    [RSP + 48], XMM9
        MOVDQU    [RSP + 64], XMM10
        MOVDQU    [RSP + 80], XMM11

        // R8D <- Count div 4, R9D <- Count mod 4
        MOV       R9D, R8D
        AND       R9D, 3
        SHR       R8D, 2

        TEST      R8D, R8D
        JZ        @CheckRemainder

        // XMM9 = $FF000000 each dword
        MOVDQA XMM9, DQWORD PTR [SSE_ALPHA_MASK_ALIGNED]

@Loop4:
        // Load Src
        MOVDQU    XMM0, [RCX]
        MOVDQA    XMM10, XMM0

        // Source alpha = 0?  (SSE2: PTEST emulated via PAND/PCMPEQD/PMOVMSKB)
        MOVDQA    XMM1, XMM0
        PAND      XMM1, XMM9            // XMM1 = masked alpha bits (per pixel)
        PXOR      XMM2, XMM2
        PCMPEQD   XMM2, XMM1            // FFFFFFFF per DWORD where alpha = 0
        PMOVMSKB  EAX, XMM2
        CMP       EAX, 0FFFFh
        JE        @Next4                // all 4 alphas are zero -> keep Dst

        PCMPEQD   XMM1, XMM9            // FFFFFFFF per DWORD where alpha = 255
        PMOVMSKB  EAX, XMM1
        CMP       EAX, 0FFFFh
        JE        @Opaque4              // all 4 alphas are 255 -> copy Src

        MOVDQU    XMM1, [RDX]
        MOVDQA    XMM11, XMM1

        // Fa
        // XMM6 = Fa0 Fa1 Fa2 Fa3
        MOVDQA    XMM6, XMM0            // Extract alphas
        PSRLD     XMM6, 24
        CVTDQ2PS  XMM6, XMM6

        // Ba
        // XMM7 = Ba0 Ba1 Ba2 Ba3
        MOVDQA    XMM7, XMM1            // Extract alphas
        PSRLD     XMM7, 24
        CVTDQ2PS  XMM7, XMM7

        // Ra = Fa + Ba * (255 - Fa) / 255
        // XMM2 =  Ba * (255 - Fa) / 255
        // XMM7 = Ra
        MOVDQA    XMM2, DQWORD PTR [SSE_255f_ALIGNED]
        SUBPS     XMM2, XMM6
        MULPS     XMM2, XMM7
        MULPS     XMM2, DQWORD PTR [SSE_INV255_FLOAT_ALIGNED]
        MOVAPS    XMM7, XMM6
        ADDPS     XMM7, XMM2            // Ra = Fa + T

        // Save Ra, before clamp
        MOVAPS    XMM1, XMM7
        //ADDPS     XMM1, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM1, XMM1
        CVTPS2DQ XMM1, XMM1
        // 000000AA 000000BB 000000CC 000000DD -> 00000000 00000000 00000000 AABBCCDD
        // (SSE2: PACKSSDW/PACKUSWB instead of PSHUFB)
        PACKSSDW  XMM1, XMM1
        PACKUSWB  XMM1, XMM1
        MOVAPS    XMM8, XMM1            // XMM8 <- Ra
        // Clamp Max(Ra, 1) to prevent div by zero
        MAXPS     XMM7, DQWORD PTR [SSE_FloatOne_ALIGNED]

        // calc reciprocal
//        MOVAPS    XMM1, DQWORD PTR [SSE_ONE_PS_ALIGNED]
//        DIVPS     XMM1, XMM7                              // XMM1 <- 1 / Ra
//        MOVAPS    XMM7, XMM1

        // Red
        // Rc = Bc + Fa * (Fc - Bc) / Ra
        //MOVDQU    XMM0, [RCX]         // Already loaded!
        PSLLD     XMM0, 8
        PSRLD     XMM0, 24
        CVTDQ2PS  XMM0, XMM0            // Convert to float
        //MOVDQU    XMM1, [RDX]         // Already loaded!
        MOVDQA    XMM1, XMM11
        PSLLD     XMM1, 8
        PSRLD     XMM1, 24
        CVTDQ2PS  XMM1, XMM1            // Convert to float
        SUBPS     XMM0, XMM1
        MULPS     XMM0, XMM6
        DIVPS     XMM0, XMM7 // MULPS     XMM0, XMM7                  // multiply by reciprocal, instead of DIVPS     XMM0, XMM7
        ADDPS     XMM0, XMM1
        //ADDPS     XMM0, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM0, XMM0
        CVTPS2DQ XMM0, XMM0
        // 000000AA 000000BB 000000CC 000000DD -> 00000000 00000000 00000000 AABBCCDD
        // (SSE2: PACKSSDW/PACKUSWB instead of PSHUFB)
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0


        // Green
        //MOVDQU    XMM2, [RCX]
        MOVDQA    XMM2, XMM10           // Already in XMM10
        PSLLD     XMM2, 16
        PSRLD     XMM2, 24
        CVTDQ2PS  XMM2, XMM2
        //MOVDQU    XMM3, [RDX]
        MOVDQA    XMM3, XMM11
        PSLLD     XMM3, 16
        PSRLD     XMM3, 24
        CVTDQ2PS  XMM3, XMM3
        SUBPS     XMM2, XMM3
        MULPS     XMM2, XMM6
        DIVPS     XMM2, XMM7 // MULPS     XMM2, XMM7                  // multiply by reciprocal, instead of DIVPS
        ADDPS     XMM2, XMM3
        //ADDPS     XMM2, DQWORD PTR [SSE_HALF_PS_ALIGNED]              // Add 0.5 before truncating
        //CVTTPS2DQ XMM2, XMM2                                          // Truncate
        CVTPS2DQ  XMM2, XMM2 // faster?
        // (SSE2: PACKSSDW/PACKUSWB instead of PSHUFB)
        PACKSSDW  XMM2, XMM2
        PACKUSWB  XMM2, XMM2


        // BLUE
        //MOVDQU    XMM4, [RCX]
        MOVDQA    XMM4, XMM10           // Already in XMM10
        PSLLD     XMM4, 24
        PSRLD     XMM4, 24
        CVTDQ2PS  XMM4, XMM4
        //MOVDQU    XMM5, [RDX]
        MOVDQA    XMM5, XMM11           // Already in XMM11
        PSLLD     XMM5, 24
        PSRLD     XMM5, 24
        CVTDQ2PS  XMM5, XMM5
        SUBPS     XMM4, XMM5
        MULPS     XMM4, XMM6
        DIVPS     XMM4, XMM7 // MULPS     XMM4, XMM7                  // multiply by reciprocal, instead of DIVPS     XMM4, XMM7
        ADDPS     XMM4, XMM5
        //ADDPS     XMM4, DQWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTPS2DQ XMM4, XMM4
        CVTPS2DQ XMM4, XMM4
        // (SSE2: PACKSSDW/PACKUSWB instead of PSHUFB)
        PACKSSDW  XMM4, XMM4
        PACKUSWB  XMM4, XMM4
        // Reload Alpha (saved earlier)
        MOVAPS    XMM7, XMM8

        // XMM0 = R0 R1 R2 R3
        // XMM2 = G0 G1 G2 G3
        // XMM4 = B0 B1 B2 B3
        // XMM7 = A0 A1 A2 A3
        PUNPCKLBW XMM4, XMM2
        PUNPCKLBW XMM0, XMM7
        PUNPCKLWD XMM4, XMM0

        MOVDQU    [RDX], XMM4
        JMP       @Next4

@Opaque4:
        // Src alpha = 255 for all 4 pixels.
        MOVDQU    [RDX], XMM0

@Next4:
        ADD       RCX, 16
        ADD       RDX, 16
        DEC       R8D
        JNZ       @Loop4

  // Remainder: 1..3 pixels
@CheckRemainder:
        TEST      R9D, R9D
        JZ        @Done

@Loop1:
        MOV       EAX, [RCX]
        MOV       R8D, [RDX]

        // Src alpha
        MOV       R11D, EAX
        SHR       R11D, 24

        // Alpha = 0 -> preserve destination
        TEST      R11D, R11D
        JZ        @Next1

        // Alpha = 255 -> copy source
        CMP       R11D, 255
        JE        @Opaque1

        // Fa
        CVTSI2SS  XMM6, R11D

        // Ba
        MOV       R11D, R8D
        SHR       R11D, 24
        CVTSI2SS  XMM7, R11D

        // Ra = Fa + Ba * (255 - Fa) / 255
        MOVSS     XMM2, DWORD PTR [SSE_255f_ALIGNED]
        SUBSS     XMM2, XMM6
        MULSS     XMM2, XMM7
        MULSS     XMM2, DWORD PTR [SSE_INV255_FLOAT_ALIGNED]

        // Ra = Fa + T
        MOVSS     XMM7, XMM6
        ADDSS     XMM7, XMM2
        MOVSS     XMM2, XMM7
        MAXSS     XMM2, DWORD PTR [SSE_FloatOne_ALIGNED]
        MOVSS     XMM3, DWORD PTR [SSE_FloatOne_ALIGNED]
        DIVSS     XMM3, XMM2
        MOVSS     XMM2, XMM3                  // XMM2 <- 1.0 / Ra

        // Blue
        MOVZX     R11D, BYTE PTR [RCX]
        MOVZX     EAX, BYTE PTR [RDX]
        CVTSI2SS  XMM0, R11D
        CVTSI2SS  XMM1, EAX
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // instead of DIVSS XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI R11D, XMM0
        CVTSS2SI R11D, XMM0

        // Green
        MOVZX     EAX, BYTE PTR [RCX + 1]
        MOVZX     R8D, BYTE PTR [RDX + 1]
        CVTSI2SS  XMM0, EAX
        CVTSI2SS  XMM1, R8D
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // instead of DIVSS XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM0
        CVTSS2SI EAX, XMM0
        SHL       EAX, 8
        OR        R11D, EAX

        // Red
        MOVZX     EAX, BYTE PTR [RCX + 2]
        MOVZX     R8D, BYTE PTR [RDX + 2]
        CVTSI2SS  XMM0, EAX
        CVTSI2SS  XMM1, R8D
        SUBSS     XMM0, XMM1
        MULSS     XMM0, XMM6
        MULSS     XMM0, XMM2                  // instead of DIVSS XMM0, XMM2
        ADDSS     XMM0, XMM1
        //ADDSS     XMM0, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM0
        CVTSS2SI EAX, XMM0
        SHL       EAX, 16
        OR        R11D, EAX

        // Alpha
        //ADDSS     XMM7, DWORD PTR [SSE_HALF_PS_ALIGNED]
        //CVTTSS2SI EAX, XMM7
        CVTSS2SI EAX, XMM7
        SHL       EAX, 24
        OR        R11D, EAX
        MOV       [RDX], R11D
        JMP       @Next1

@Opaque1:
        MOV       [RDX], EAX

@Next1:
        ADD       RCX, 4
        ADD       RDX, 4
        DEC       R9D
        JNZ       @Loop1

@Done:
        MOVDQU    XMM6, [RSP]
        MOVDQU    XMM7, [RSP + 16]
        MOVDQU    XMM8, [RSP + 32]
        MOVDQU    XMM9, [RSP + 48]
        MOVDQU    XMM10, [RSP + 64]
        MOVDQU    XMM11, [RSP + 80]
        ADD       RSP, 96

@Exit:
{$ifend}
end;


//------------------------------------------------------------------------------
//
//      Color algebra
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// ColorAdd
//------------------------------------------------------------------------------
function ColorAdd_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVD      XMM0,EAX
        MOVD      XMM1,EDX
        PADDUSB   XMM0,XMM1
        MOVD      EAX,XMM0
{$elseif defined(TARGET_x64)}
        MOVD      XMM0,ECX
        MOVD      XMM1,EDX
        PADDUSB   XMM0,XMM1
        MOVD      EAX,XMM0
{$ifend}
end;


//------------------------------------------------------------------------------
// ColorSub
//------------------------------------------------------------------------------
function ColorSub_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVD      XMM0,EAX
        MOVD      XMM1,EDX
        PSUBUSB   XMM0,XMM1
        MOVD      EAX,XMM0
{$elseif defined(TARGET_x64)}
        MOVD      XMM0,ECX
        MOVD      XMM1,EDX
        PSUBUSB   XMM0,XMM1
        MOVD      EAX,XMM0
{$ifend}
end;


//------------------------------------------------------------------------------
// ColorModulate
//------------------------------------------------------------------------------
function ColorModulate_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        PXOR      XMM2,XMM2
        MOVD      XMM0,EAX
        PUNPCKLBW XMM0,XMM2
        MOVD      XMM1,EDX
        PUNPCKLBW XMM1,XMM2
        PMULLW    XMM0,XMM1
        PSRLW     XMM0,8
        PACKUSWB  XMM0,XMM2
        MOVD      EAX,XMM0
{$elseif defined(TARGET_x64)}
        PXOR      XMM2,XMM2
        MOVD      XMM0,ECX
        PUNPCKLBW XMM0,XMM2
        MOVD      XMM1,EDX
        PUNPCKLBW XMM1,XMM2
        PMULLW    XMM0,XMM1
        PSRLW     XMM0,8
        PACKUSWB  XMM0,XMM2
        MOVD      EAX,XMM0
{$ifend}
end;


//------------------------------------------------------------------------------
// ColorMax
//------------------------------------------------------------------------------
function ColorMax_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVD      XMM0,EAX
        MOVD      XMM1,EDX
        PMAXUB    XMM0,XMM1
        MOVD      EAX,XMM0
{$elseif defined(TARGET_x64)}
        MOVD      XMM0,ECX
        MOVD      XMM1,EDX
        PMAXUB    XMM0,XMM1
        MOVD      EAX,XMM0
{$ifend}
end;


//------------------------------------------------------------------------------
// ColorMin
//------------------------------------------------------------------------------
function ColorMin_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVD      XMM0,EAX
        MOVD      XMM1,EDX
        PMINUB    XMM0,XMM1
        MOVD      EAX,XMM0
{$elseif defined(TARGET_x64)}
        MOVD      XMM0,ECX
        MOVD      XMM1,EDX
        PMINUB    XMM0,XMM1
        MOVD      EAX,XMM0
{$ifend}
end;


//------------------------------------------------------------------------------
// ColorDifference
//------------------------------------------------------------------------------
function ColorDifference_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVD      XMM0,EAX
        MOVD      XMM1,EDX
        MOVQ      XMM2,XMM0
        PSUBUSB   XMM0,XMM1
        PSUBUSB   XMM1,XMM2
        POR       XMM0,XMM1
        MOVD      EAX,XMM0
{$elseif defined(TARGET_x64)}
        MOVD      XMM0,ECX
        MOVD      XMM1,EDX
        MOVQ      XMM2,XMM0
        PSUBUSB   XMM0,XMM1
        PSUBUSB   XMM1,XMM2
        POR       XMM0,XMM1
        MOVD      EAX,XMM0
{$ifend}
end;


//------------------------------------------------------------------------------
// ColorExclusion
//------------------------------------------------------------------------------
function ColorExclusion_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        PXOR      XMM2,XMM2
        MOVD      XMM0,EAX
        PUNPCKLBW XMM0,XMM2
        MOVD      XMM1,EDX
        PUNPCKLBW XMM1,XMM2
        MOVQ      XMM3,XMM0
        PADDW     XMM0,XMM1
        PMULLW    XMM1,XMM3
        PSRLW     XMM1,7
        PSUBUSW   XMM0,XMM1
        PACKUSWB  XMM0,XMM2
        MOVD      EAX,XMM0
{$elseif defined(TARGET_x64)}
        PXOR      XMM2,XMM2
        MOVD      XMM0,ECX
        PUNPCKLBW XMM0,XMM2
        MOVD      XMM1,EDX
        PUNPCKLBW XMM1,XMM2
        MOVQ      XMM3,XMM0
        PADDW     XMM0,XMM1
        PMULLW    XMM1,XMM3
        PSRLW     XMM1,7
        PSUBUSW   XMM0,XMM1
        PACKUSWB  XMM0,XMM2
        MOVD      EAX,XMM0
{$ifend}
end;


//------------------------------------------------------------------------------
// ColorScale
//------------------------------------------------------------------------------
function ColorScale_SSE2(C: TColor32; W: Cardinal): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}
        PXOR      XMM2,XMM2
        SHL       EDX,4
        MOVD      XMM0,EAX
        PUNPCKLBW XMM0,XMM2
        ADD       EDX,alpha_ptr
        PMULLW    XMM0,[EDX]
        PSRLW     XMM0,8
        PACKUSWB  XMM0,XMM2
        MOVD      EAX,XMM0
{$elseif defined(TARGET_x64)}
        PXOR      XMM2,XMM2
        SHL       RDX,4
        MOVD      XMM0,ECX
        PUNPCKLBW XMM0,XMM2
{$IFNDEF FPC}
        ADD       RDX,alpha_ptr
{$ELSE}
        ADD       RDX,[RIP+alpha_ptr]
{$ENDIF}
        PMULLW    XMM0,[RDX]
        PSRLW     XMM0,8
        PACKUSWB  XMM0,XMM2
        MOVD      EAX,XMM0
{$ifend}
end;


//------------------------------------------------------------------------------
//
//      Misc
//
//------------------------------------------------------------------------------


//------------------------------------------------------------------------------
// LightenReg
//------------------------------------------------------------------------------
function LightenReg_SSE2(C: TColor32; Amount: Integer): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$if defined(TARGET_x86)}

  // EAX <- C: TColor32
  // EDX <- Amount: integer
  // EAX -> Result
        MOVD    XMM0, EAX
        TEST    EDX, EDX
        JL      @1

  // Positive: Lighten
        IMUL    EDX, $010101
        MOVD    XMM1, EDX
        PADDUSB XMM0, XMM1
        MOVD    EAX, XMM0
        RET

  // Negative: Darken
@1:     NEG     EDX
        IMUL    EDX, $010101
        MOVD    XMM1, EDX
        PSUBUSB XMM0, XMM1
        MOVD    EAX, XMM0

{$elseif defined(TARGET_x64)}

  // ECX <- C: TColor32
  // EDX <- Amount: integer
  // EAX -> Result
        MOVD    XMM0, ECX
        TEST    EDX, EDX
        JL      @1

  // Positive: Lighten
        IMUL    EDX, $010101
        MOVD    XMM1, EDX
        PADDUSB XMM0, XMM1
        MOVD    EAX, XMM0
        RET

  // Negative: Darken
@1:     NEG     EDX
        IMUL    EDX, $010101
        MOVD    XMM1, EDX
        PSUBUSB XMM0, XMM1
        MOVD    EAX, XMM0

{$ifend}
end;

{$if not defined(FPC)}
//------------------------------------------------------------------------------
// ColorModulate_SSE2_Sanyin
//
// - Rc = Round(C1c * C2c / 255), for all 4 channels.
//
// - Calculates x div 255 as ((x + 128) * 257) shr 16, which is exact.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
function ColorModulate_SSE2_Sanyin(C1, C2: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = C1, EDX = C2
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
{$elseif defined(TARGET_X64)}
        // ECX = C1, EDX = C2
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
{$ifend}
        // Rc = Round(C1c * C2c / 255) = ((C1c * C2c + 128) * 257) shr 16, all 4 channels
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2
        PUNPCKLBW XMM1, XMM2
        PMULLW    XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
end;


//------------------------------------------------------------------------------
// ColorExclusion_SSE2_Sanyin
//
// - Rc = Round(C1c + C2c - 2 * C1c * C2c / 255) = Round(N / 255)
//   N  = 255 * (C1c + C2c) - 2 * C1c * C2c        (always 0..65025)
//   for all 4 channels.
//
// - N is calculated in 16-bit words. 255 * (C1c + C2c) may overflow a word,
//   but the arithmetic is modulo 2^16 and the final N fits in a word, so N is
//   exact.
//
// - Calculates Round(N / 255) as ((N + 128) * 257) shr 16, which is exact.
//
// - The results are exact. ColorExclusion_SSE2 uses (C1c * C2c) shr 7, which
//   differs from the exact value in 80.7% of the byte pairs, max 3.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
function ColorExclusion_SSE2_Sanyin(C1, C2: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = C1, EDX = C2
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
{$elseif defined(TARGET_X64)}
        // ECX = C1, EDX = C2
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
{$ifend}
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2
        PUNPCKLBW XMM1, XMM2
        MOVDQA    XMM3, XMM0

        // N = 255 * (C1c + C2c) - 2 * C1c * C2c
        PADDW     XMM0, XMM1                 // C1c + C2c
        PMULLW    XMM1, XMM3                 // C1c * C2c
        PMULLW    XMM0, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PADDW     XMM1, XMM1
        PSUBW     XMM0, XMM1

        // Rc = ((N + 128) * 257) shr 16
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
end;


//------------------------------------------------------------------------------
// ColorScreen_SSE2_Sanyin
//
// - Rc = Round(Bc + Sc - Bc * Sc / 255)
//      = 255 - Round((255 - Bc) * (255 - Sc) / 255), for all 4 channels
//   (x / 255 is never exactly n + 0.5, so both roundings are the same)
//
// - So Screen = not Modulate(not B, not S), with the math of
//   ColorModulate_SSE2_Sanyin. Calculates x div 255 as ((x + 128) * 257) shr 16,
//   which is exact.
//
// - The results are exact (ColorScreen_Pas truncates: 48.5% of the byte pairs
//   differ from the exact value, max 1).
//
// - FPC is not supported.
//------------------------------------------------------------------------------
function ColorScreen_SSE2_Sanyin(B, S: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = B, EDX = S
        NOT       EAX
        NOT       EDX
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
{$elseif defined(TARGET_X64)}
        // ECX = B, EDX = S
        NOT       ECX
        NOT       EDX
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
{$ifend}
        // 255 - Rc = Round((255 - Bc) * (255 - Sc) / 255), all 4 channels
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2
        PUNPCKLBW XMM1, XMM2
        PMULLW    XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        NOT       EAX
end;


//------------------------------------------------------------------------------
// ColorDiv_SSE2_Sanyin
//
// - Rc = Min(Round(255 * C2c / C1c), 255), for all 4 channels.
//   C1c = 0 gives 255 (as ColorDiv_Pas). Ties are rounded up.
//
// - The division is done in single precision floats (DIVPS), 4 channels at
//   once: Trunc(255 * C2c / C1c + 0.5). This is exact: a tie (n + 0.5) is
//   calculated exactly, and other values are at least 1/510 away from n + 0.5.
//
// - C2c >= C1c: the result is always 255, set with a mask (PCMPGTW). The
//   divisor is Max(C1c, 1), so there is no division by 0.
//
// - The results are exact (ColorDiv_Pas: 11.8% of the byte pairs differ from
//   the exact value, max 1).
//
// - FPC is not supported.
//------------------------------------------------------------------------------
function ColorDiv_SSE2_Sanyin(C1, C2: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = C1, EDX = C2
        MOVD      XMM0, EAX
{$elseif defined(TARGET_X64)}
        // ECX = C1, EDX = C2
        MOVD      XMM0, ECX
{$ifend}
        MOVD      XMM1, EDX
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2
        PUNPCKLBW XMM1, XMM2

        // XMM3 <- $FFFF where C1c > C2c
        MOVDQA    XMM3, XMM0
        PCMPGTW   XMM3, XMM1

        // XMM1 <- Trunc(255 * C2c / Max(C1c, 1) + 0.5), as dwords
        PUNPCKLWD XMM0, XMM2
        PUNPCKLWD XMM1, XMM2
        CVTDQ2PS  XMM0, XMM0
        CVTDQ2PS  XMM1, XMM1
        MAXPS     XMM0, DQWORD PTR [SSE_FloatOne_ALIGNED]
        MULPS     XMM1, DQWORD PTR [SSE_255f_ALIGNED]
        DIVPS     XMM1, XMM0
        ADDPS     XMM1, DQWORD PTR [SSE_FloatHalf_ALIGNED]
        CVTTPS2DQ XMM1, XMM1
        PACKSSDW  XMM1, XMM1
        PACKUSWB  XMM1, XMM1

        // Rc <- $FF where C2c >= C1c
        PCMPEQW   XMM2, XMM2
        PXOR      XMM3, XMM2
        PACKSSWB  XMM3, XMM3
        POR       XMM1, XMM3
        MOVD      EAX, XMM1
end;


//------------------------------------------------------------------------------
// ColorDodge_SSE2_Sanyin
//
// - Rc = 0 when Bc = 0, else Min(Round(255 * Bc / (255 - Sc)), 255), for all 4
//   channels (Sc = 255 gives 255). Ties are rounded up.
//
// - With Ac = 255 - Sc: the same float division as ColorDiv_SSE2_Sanyin
//   (exact), and Rc = $FF where Bc >= Ac and Bc <> 0.
//
// - The results are exact (ColorDodge_Pas truncates: 24.2% of the byte pairs
//   differ from the exact value, max 1).
//
// - FPC is not supported.
//------------------------------------------------------------------------------
function ColorDodge_SSE2_Sanyin(B, S: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = B, EDX = S
        NOT       EDX
        MOVD      XMM0, EDX        // Ac = 255 - Sc
        MOVD      XMM1, EAX        // Bc
{$elseif defined(TARGET_X64)}
        // ECX = B, EDX = S
        NOT       EDX
        MOVD      XMM0, EDX        // Ac = 255 - Sc
        MOVD      XMM1, ECX        // Bc
{$ifend}
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2
        PUNPCKLBW XMM1, XMM2

        // XMM3 <- $FFFF where Ac > Bc or Bc = 0
        MOVDQA    XMM3, XMM0
        PCMPGTW   XMM3, XMM1
        MOVDQA    XMM4, XMM1
        PCMPEQW   XMM4, XMM2
        POR       XMM3, XMM4

        // XMM1 <- Trunc(255 * Bc / Max(Ac, 1) + 0.5), as dwords
        PUNPCKLWD XMM0, XMM2
        PUNPCKLWD XMM1, XMM2
        CVTDQ2PS  XMM0, XMM0
        CVTDQ2PS  XMM1, XMM1
        MAXPS     XMM0, DQWORD PTR [SSE_FloatOne_ALIGNED]
        MULPS     XMM1, DQWORD PTR [SSE_255f_ALIGNED]
        DIVPS     XMM1, XMM0
        ADDPS     XMM1, DQWORD PTR [SSE_FloatHalf_ALIGNED]
        CVTTPS2DQ XMM1, XMM1
        PACKSSDW  XMM1, XMM1
        PACKUSWB  XMM1, XMM1

        // Rc <- $FF where Bc >= Ac and Bc <> 0
        PCMPEQW   XMM2, XMM2
        PXOR      XMM3, XMM2
        PACKSSWB  XMM3, XMM3
        POR       XMM1, XMM3
        MOVD      EAX, XMM1
end;


//------------------------------------------------------------------------------
// ColorBurn_SSE2_Sanyin
//
// - Rc = 255 when Bc = 255, else 255 - Min(Round(255 * (255 - Bc) / Sc), 255),
//   for all 4 channels (Sc = 0 gives 0). Ties of the inner value are rounded up.
//
// - not (ColorDodge core with Ac = Sc and 255 - Bc): the same float division
//   as ColorDiv_SSE2_Sanyin (exact).
//
// - The results are exact (ColorBurn_Pas truncates: 24.2% of the byte pairs
//   differ from the exact value, max 1).
//
// - FPC is not supported.
//------------------------------------------------------------------------------
function ColorBurn_SSE2_Sanyin(B, S: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = B, EDX = S
        NOT       EAX
        MOVD      XMM0, EDX        // Ac = Sc
        MOVD      XMM1, EAX        // 255 - Bc
{$elseif defined(TARGET_X64)}
        // ECX = B, EDX = S
        NOT       ECX
        MOVD      XMM0, EDX        // Ac = Sc
        MOVD      XMM1, ECX        // 255 - Bc
{$ifend}
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2
        PUNPCKLBW XMM1, XMM2

        // XMM3 <- $FFFF where Ac > Bc or Bc = 0
        MOVDQA    XMM3, XMM0
        PCMPGTW   XMM3, XMM1
        MOVDQA    XMM4, XMM1
        PCMPEQW   XMM4, XMM2
        POR       XMM3, XMM4

        // XMM1 <- Trunc(255 * Bc / Max(Ac, 1) + 0.5), as dwords
        PUNPCKLWD XMM0, XMM2
        PUNPCKLWD XMM1, XMM2
        CVTDQ2PS  XMM0, XMM0
        CVTDQ2PS  XMM1, XMM1
        MAXPS     XMM0, DQWORD PTR [SSE_FloatOne_ALIGNED]
        MULPS     XMM1, DQWORD PTR [SSE_255f_ALIGNED]
        DIVPS     XMM1, XMM0
        ADDPS     XMM1, DQWORD PTR [SSE_FloatHalf_ALIGNED]
        CVTTPS2DQ XMM1, XMM1
        PACKSSDW  XMM1, XMM1
        PACKUSWB  XMM1, XMM1

        // Rc <- $FF where Bc >= Ac and Bc <> 0
        PCMPEQW   XMM2, XMM2
        PXOR      XMM3, XMM2
        PACKSSWB  XMM3, XMM3
        POR       XMM1, XMM3
        MOVD      EAX, XMM1
        NOT       EAX
end;


//------------------------------------------------------------------------------
// BlendColorAdd_SSE2_Sanyin
//
// - Tc = Min(C1c + C2c, 255)                                 (PADDUSB)
//   Rc = Round((Tc * A1 + C2c * (255 - A1)) / 255), for all 4 channels
//
// - Calculates x div 255 as ((x + 128) * 257) shr 16, which is exact.
//
// - The results are exact (BlendColorAdd_Pas: 9.2% of the channels differ
//   from the exact value, max 1).
//
// - FPC is not supported.
//------------------------------------------------------------------------------
function BlendColorAdd_SSE2_Sanyin(C1, C2: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = C1, EDX = C2
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        SHR       EAX, 24
        MOVD      XMM3, EAX
{$elseif defined(TARGET_X64)}
        // ECX = C1, EDX = C2
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        SHR       ECX, 24
        MOVD      XMM3, ECX
{$ifend}
        // Tc = Min(C1c + C2c, 255)
        PADDUSB   XMM0, XMM1

        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2
        PUNPCKLBW XMM1, XMM2

        // A1 and 255 - A1 in all 4 words
        PSHUFLW   XMM3, XMM3, 0
        MOVDQA    XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PXOR      XMM4, XMM3

        // Rc = Round((Tc * A1 + C2c * (255 - A1)) / 255)
        PMULLW    XMM0, XMM3
        PMULLW    XMM1, XMM4
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
end;


//------------------------------------------------------------------------------
// BlendColorModulate_SSE2_Sanyin
//
// - Tc = Round(C1c * C2c / 255)
//   Rc = Round((Tc * A1 + C2c * (255 - A1)) / 255), for all 4 channels
//
// - Calculates x div 255 as ((x + 128) * 257) shr 16, which is exact.
//
// - The results are exact (BlendColorModulate_Pas: 24.9% of the channels
//   differ from the exact value, max 2).
//
// - FPC is not supported.
//------------------------------------------------------------------------------
function BlendColorModulate_SSE2_Sanyin(C1, C2: TColor32): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = C1, EDX = C2
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        SHR       EAX, 24
        MOVD      XMM3, EAX
{$elseif defined(TARGET_X64)}
        // ECX = C1, EDX = C2
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        SHR       ECX, 24
        MOVD      XMM3, ECX
{$ifend}
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2
        PUNPCKLBW XMM1, XMM2

        // Tc = Round(C1c * C2c / 255)
        PMULLW    XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]

        // A1 and 255 - A1 in all 4 words
        PSHUFLW   XMM3, XMM3, 0
        MOVDQA    XMM4, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PXOR      XMM4, XMM3

        // Rc = Round((Tc * A1 + C2c * (255 - A1)) / 255)
        PMULLW    XMM0, XMM3
        PMULLW    XMM1, XMM4
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
end;


//------------------------------------------------------------------------------
// ColorScale_SSE2_Sanyin
//
// - Rc = Min(Round(Cc * W / 255), 255), for all 4 channels.
//   W = 255 is no change, W > 255 makes the color brighter.
//
// - Calculates x div 255 as ((x + 128) * 257) shr 16, which is exact for
//   x <= 65025.
//
// - W > 255: Cc * W is calculated with 32 bits (PMULLW + PMULHUW), saturated to
//   16 bits and limited to 65025; Round(Min(Cc * W, 65025) / 255) is the same as
//   Min(Round(Cc * W / 255), 255). W > $FFFF is the same as W = $FFFF.
//
// - No lookup table (ColorScale_SSE2 reads past its table for W > 255).
//
// - FPC is not supported.
//------------------------------------------------------------------------------
function ColorScale_SSE2_Sanyin(C: TColor32; W: Cardinal): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = C, EDX = W
        MOVD      XMM0, EAX
{$elseif defined(TARGET_X64)}
        // ECX = C, EDX = W
        MOVD      XMM0, ECX
{$ifend}
        PXOR      XMM2, XMM2
        PUNPCKLBW XMM0, XMM2
        CMP       EDX, 255
        JA        @Big

        // Rc = Round(Cc * W / 255) = ((Cc * W + 128) * 257) shr 16, all 4 channels
        MOVD      XMM1, EDX
        PSHUFLW   XMM1, XMM1, $00  // XMM1 <- [W W W W]
        PMULLW    XMM0, XMM1

@Round:
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0
        MOVD      EAX, XMM0
        RET

@Big:
        // W > 255: XMM0 <- Min(Cc * W, 65025)
        MOV       EAX, $FFFF
        CMP       EDX, EAX
        CMOVA     EDX, EAX         // W <- Min(W, $FFFF)
        MOVD      XMM1, EDX
        PSHUFLW   XMM1, XMM1, $00  // XMM1 <- [W W W W]
        MOVDQA    XMM3, XMM0
        PMULLW    XMM0, XMM1       // low 16 bits of Cc * W
        PMULHUW   XMM3, XMM1       // high 16 bits of Cc * W
        PCMPEQW   XMM3, XMM2       // $FFFF where high = 0
        PCMPEQW   XMM2, XMM2
        PXOR      XMM3, XMM2       // $FFFF where high <> 0
        POR       XMM0, XMM3       // Cc * W saturated to 65535
        MOVDQA    XMM3, XMM0
        PSUBUSW   XMM3, DQWORD PTR [SSE_FE01FE01_ALIGNED]
        PSUBW     XMM0, XMM3       // Min(Cc * W, 65025)
        JMP       @Round
end;


//------------------------------------------------------------------------------
// LightenReg_SSE2_Sanyin
//
// - Rc = Clamp(Cc + Amount, 0, 255) for R, G and B. Alpha is not changed.
//
// - No branches, correct for any Amount.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
function LightenReg_SSE2_Sanyin(C: TColor32; Amount: Integer): TColor32;
asm
{$if defined(TARGET_x86)}
        // EAX = C, EDX = Amount
        MOVD      XMM0, EAX
{$elseif defined(TARGET_X64)}
        // ECX = C, EDX = Amount
        MOVD      XMM0, ECX
{$ifend}
        // Rc = Clamp(Cc + Amount, 0, 255) for R, G, B; alpha unchanged. Any Amount.
        MOVD      XMM1, EDX
        PACKSSDW  XMM1, XMM1       // word 0 <- Amount saturated to -32768..32767, word 1 <- 0
        PSHUFLW   XMM1, XMM1, $40  // XMM1 <- [0 A A A] (alpha word 0)
        PXOR      XMM2, XMM2
        PSUBSW    XMM2, XMM1       // XMM2 <- [0 -A -A -A] (saturated)
        PACKUSWB  XMM1, XMM1       // XMM1 <- Max(Amount, 0) saturated to 0..255, per RGB byte
        PACKUSWB  XMM2, XMM2       // XMM2 <- Max(-Amount, 0) saturated to 0..255, per RGB byte
        PADDUSB   XMM0, XMM1
        PSUBUSB   XMM0, XMM2
        MOVD      EAX, XMM0
end;
{$ifend}



//------------------------------------------------------------------------------
// ScaleMems
//------------------------------------------------------------------------------
procedure ScaleMems_SSE41(Dst: PColor32; Count: Integer; Weight: Cardinal); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
  //
  // Result Z = W * Bargb
  //
  // Approximates (x div 255) as ((x * $8081 + Bias) shr 23)
  //
{$if defined(TARGET_x86)}

  // EAX <- Dst: PColor32
  // EDX <- Count
  // ECX <- Weight: Byte

        // Test the counter for zero or negativity
        TEST      EDX, EDX
        JLE       @Done

        // Test if:
        // - Weight is 0 (i.e. clear RGB to zero)
        // - Weight >= 255 (i.e. no scale)
        TEST      ECX, ECX
        JZ        @Clear
        CMP       ECX, 255
        JAE       @Done

        // Weight = Weight * $8081
        IMUL      ECX, ECX, $8081
        MOVD      XMM0, ECX
        // 1*Byte -> 4*DWord
        PSHUFD    XMM0, XMM0, 0                 // XMM0[0..3] <- XMM0[0][0]
        // Preserve Alpha: set alpha lane weight to 255 * $8081 ($007F80FF)
        MOV       ECX, 255 * $8081
        PINSRD    XMM0, ECX, 3                  // XMM0[3] <- 255 * $8081

@Loop:
        // Load dest
        MOVD      XMM1, DWORD PTR [EAX]         // XMM1 <- 00 00 00 00 Ba Br Bg Bb
        // 4*Byte -> 4*DWord
        PMOVZXBD  XMM1, XMM1                    // XMM1[0..3] <- Color[0][0..3]

        //
        // Scale: Result = (Weight * Color)
        //               = (($8081 * Weight * Color) shr 23)
        //
        PMULLD    XMM1, XMM0                    // XMM1 <- Color * Weight * $8081

        // Add bias (~$7F*$8081)
        PADDD     XMM1, DQWORD PTR [SSE_003FFF7F_ALIGNED] // XMM1 <- (Color * Weight * $8081) + Bias

        // Reduce 32-bits to 9-bits
        PSRLD     XMM1, 23                      // XMM1 <- ((Color * Weight * $8081) + Bias) shr 23

        // Convert from dwords to bytes with truncation (losing the sign in the 9th bit)
        PSHUFB    XMM1, DQWORD PTR [SSE_0C080400_ALIGNED] // XMM1[0] <- XMM1[0..3][0]

        // Store dest
        MOVD      [EAX], XMM1

        ADD       EAX, 4
        DEC       EDX
        JNZ       @Loop

@Done:
        RET

@Clear:
  // Clear RGB, leave A as-is
        MOV       ECX, DWORD PTR [EAX]
        AND       ECX, $FF000000
        MOV       DWORD PTR [EAX], ECX
        ADD       EAX, 4
        DEC       EDX
        JNZ       @Clear

{$elseif defined(TARGET_x64)}

  // RCX <- Dst: PColor32
  // RDX <- Count
  // R8D <- Weight: Byte

        // Test the counter for zero or negativity
        TEST      EDX, EDX
        JLE       @Done

        // Test if:
        // - Weight is 0 (i.e. clear RGB to zero)
        // - Weight >= 255 (i.e. no scale)
        TEST      R8D, R8D
        JZ        @Clear
        CMP       R8D, 255
        JAE       @Done

        // Weight = Weight * $8081
        IMUL      R8D, R8D, $8081
        MOVD      XMM0, R8D                     // XMM0 <- Weight * $8081
        // 1*Byte -> 4*DWord
        PSHUFD    XMM0, XMM0, 0                 // XMM0[0..3] <- XMM0[0][0]
        // Preserve Alpha: set alpha lane weight to 255 * $8081 ($007F80FF)
        MOV       R8D, 255 * $8081
        PINSRD    XMM0, R8D, 3                  // XMM0[3] <- 255 * $8081

@Loop:
        // Load dest
        MOVD      XMM1, DWORD PTR [RCX]         // XMM1 <- 00 00 00 00 Ba Br Bg Bb
        // 4*Byte -> 4*DWord
        PMOVZXBD  XMM1, XMM1                    // XMM1[0..3] <- Color[0][0..3]

        //
        // Scale: Result = (Weight * Color)
        //               = (($8081 * Weight * Color) shr 23)
        //
        PMULLD    XMM1, XMM0                    // XMM1 <- Color * Weight * $8081

        // Add bias (~$7F*$8081)
        PADDD     XMM1, DQWORD PTR [RIP+SSE_003FFF7F_ALIGNED] // XMM1 <- (Color * Weight * $8081) + Bias

        // Reduce 32-bits to 9-bits
        PSRLD     XMM1, 23                      // XMM1 <- ((Color * Weight * $8081) + Bias) shr 23

        // Convert from dwords to bytes with truncation (losing the sign in the 9th bit)
        PSHUFB    XMM1, DQWORD PTR [RIP+SSE_0C080400_ALIGNED] // XMM1[0] <- XMM1[0..3][0]

        // Store dest
        MOVD      [RCX], XMM1

        ADD       RCX,4
        DEC       EDX
        JNZ       @Loop

@Done:
        RET

@Clear:
  // Clear RGB, leave A as-is
        MOV       EAX, DWORD PTR [RCX]
        AND       EAX, $FF000000
        MOV       DWORD PTR [RCX], EAX
        ADD       RCX, 4
        DEC       EDX
        JNZ       @Clear

{$ifend}
end;

procedure FastScaleMems_SSE41(Dst: PColor32; Count: Integer; Weight: Cardinal); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
  //
  // Result Z = W * Bargb
  //
  // Approximates (x div 255) as (x shr 8); Same as ColorScale_Pas
  //
{$if defined(TARGET_x86)}

  // EAX <- Dst: PColor32
  // EDX <- Count
  // ECX <- Weight: Byte

        // Test the counter for zero or negativity
        TEST      EDX, EDX
        JLE       @Done

        // Test if:
        // - Weight is 0 (i.e. clear RGB to zero)
        // - Weight >= 255 (i.e. no scale)
        TEST      ECX, ECX
        JZ        @Clear
        CMP       ECX, 255
        JAE       @Done

        PXOR      XMM2, XMM2

        // Duplicate Weight into 8 words so we can process two pixels at a time,
        // with Alpha lanes set to 256 ($0100) so (A * 256) shr 8 leaves Alpha unchanged.
        MOVD      XMM0, ECX                     // XMM0 <- (00 00 00 00 00 00 00 WW)
        PSHUFLW   XMM0, XMM0, 0                 //         (00 WW 00 WW 00 WW 00 WW)
        MOV       ECX, $0100
        PINSRW    XMM0, ECX, 3                  //         (01 00 00 WW 00 WW 00 WW)
        PSHUFD    XMM0, XMM0, $44               //         (01 00 00 WW 00 WW 00 WW)*2

  // Test for odd/even count
        TEST      EDX, 1
        JZ        @Even

  // We have an odd number of pixels.
  // Process a single pixel so the remaining count is even.

  // Load dest
        MOVD      XMM1, DWORD PTR [EAX]         // XMM1 <- 00 00 00 00 Ba Br Bg Bb
        PUNPCKLBW XMM1, XMM2                    // XMM1 <- 00 Ba 00 Br 00 Bg 00 Bb

        //
        // Scale: Result = (Weight * Color)
        //               = ((Weight * Color) shr 8)
        //
        PMULLW    XMM1, XMM0
        PSRLW     XMM1, 8

  // Store dest
        // Pack result back from word to byte components
        PACKUSWB  XMM1, XMM1
        MOVD      [EAX], XMM1

@Even:
        LEA       EAX, [EAX + EDX * 4]          // Get address of last pixel
        SHR       EDX, 1                        // Number of QWORDs
        JZ        @Done
        NEG       EDX                           // Negate count so we can use it as an offset to move forward

@Loop:
  // Load dest
        MOVQ      XMM1, [EAX + EDX * 8].QWORD   // XMM2 <- Ba Br Bg Bb Ba Br Bg Bb
{-$define FASTSCALEMEMS_SKIPWRITE}
{$ifdef FASTSCALEMEMS_SKIPWRITE}
        // Skip scale (and thus the relatively costly write) if the color is pure black
        PTEST     XMM1, XMM1
        JZ        @SkipWrite
{$endif FASTSCALEMEMS_SKIPWRITE}
        // 8*Byte -> 8*Word
        PUNPCKLBW XMM1, XMM2                    // XMM2 <- 00 Ba 00 Br 00 Bg 00 Bb

        //
        // Scale: Result = (Weight * Color)
        //               = ((Weight * Color) shr 8)
        //
        PMULLW    XMM1, XMM0
        PSRLW     XMM1, 8

  // Store dest
        PACKUSWB  XMM1, XMM2
        MOVQ      [EAX + EDX * 8].QWORD, XMM1

{$ifdef FASTSCALEMEMS_SKIPWRITE}
@SkipWrite:
{$endif FASTSCALEMEMS_SKIPWRITE}
        ADD       EDX, 1
        JS        @Loop

@Done:
        RET

@Clear:
  // Clear RGB, leave A as-is
        MOV       ECX, DWORD PTR [EAX]
        AND       ECX, $FF000000
        MOV       DWORD PTR [EAX], ECX
        ADD       EAX, 4
        DEC       EDX
        JNZ       @Clear

{$elseif defined(TARGET_x64)}

  // RCX <- Dst: PColor32
  // RDX <- Count
  // R8D <- Weight: Byte


        // Test the counter for zero or negativity
        TEST      EDX, EDX
        JLE       @Done
        MOVSXD    RDX, EDX

        // Test if:
        // - Weight is 0 (i.e. clear RGB to zero)
        // - Weight >= 255 (i.e. no scale)
        TEST      R8D, R8D
        JZ        @Clear
        CMP       R8D, 255
        JAE       @Done

        PXOR      XMM2, XMM2

        // Duplicate Weight into 8 words so we can process two pixels at a time,
        // with Alpha lanes set to 256 ($0100) so (A * 256) shr 8 leaves Alpha unchanged.
        MOVD      XMM0, R8D                     // XMM0 <- (00 00 00 00 00 00 00 WW)
        PSHUFLW   XMM0, XMM0, 0                 //         (00 WW 00 WW 00 WW 00 WW)
        MOV       R8D, $0100
        PINSRW    XMM0, R8D, 3                  //         (01 00 00 WW 00 WW 00 WW)
        PSHUFD    XMM0, XMM0, $44               //         (01 00 00 WW 00 WW 00 WW)*2

  // Test for odd/even count
        TEST      EDX, 1
        JZ        @Even

  // We have an odd number of pixels.
  // Process a single pixel so the remaining count is even.

  // Load dest
        MOVD      XMM1, DWORD PTR [RCX]         // XMM1 <- 00 00 00 00 Ba Br Bg Bb
        PUNPCKLBW XMM1, XMM2                    // XMM1 <- 00 Ba 00 Br 00 Bg 00 Bb

        //
        // Scale: Result = (Weight * Color)
        //               = ((Weight * Color) shr 8)
        //
        PMULLW    XMM1, XMM0
        PSRLW     XMM1, 8

  // Store dest
        // Pack result back from word to byte components
        PACKUSWB  XMM1, XMM1
        MOVD      [RCX], XMM1

@Even:
        LEA       RCX, [RCX + RDX * 4]          // Get address of last pixel
        SHR       RDX, 1                        // Number of QWORDs
        JZ        @Done
        NEG       RDX                           // Negate count so we can use it as an offset to move forward

@Loop:
  // Load dest
        MOVQ      XMM1, [RCX + RDX * 8].QWORD   // XMM1 <- Ba Br Bg Bb Ba Br Bg Bb
// FASTSCALEMEMS_SKIPWRITE has been disabled as it doesn't give us enough and in some
// cases makes the loop slower. Probably due to branch misprediction.
{-$define FASTSCALEMEMS_SKIPWRITE}
{$ifdef FASTSCALEMEMS_SKIPWRITE}
        // Skip scale (and thus the relatively costly write) if the color is pure black
        PTEST     XMM1, XMM1
        JZ        @SkipWrite
{$endif FASTSCALEMEMS_SKIPWRITE}
        // 8*Byte -> 8*Word
        PUNPCKLBW XMM1, XMM2                    // XMM1 <- 00 Ba 00 Br 00 Bg 00 Bb

        //
        // Scale: Result = (Weight * Color)
        //               = ((Weight * Color) shr 8)
        //
        PMULLW    XMM1, XMM0
        PSRLW     XMM1, 8

  // Store dest
        PACKUSWB  XMM1, XMM2
        MOVQ      [RCX + RDX * 8].QWORD, XMM1

{$ifdef FASTSCALEMEMS_SKIPWRITE}
@SkipWrite:
{$endif FASTSCALEMEMS_SKIPWRITE}
        ADD       RDX, 1
        JS        @Loop

@Done:
        RET

@Clear:
  // Clear RGB, leave A as-is (use EAX so we don't clobber Dst pointer in RCX)
        MOV       EAX, DWORD PTR [RCX]
        AND       EAX, $FF000000
        MOV       DWORD PTR [RCX], EAX
        ADD       RCX, 4
        DEC       RDX
        JNZ       @Clear

{$ifend}
end;

{$if not defined(FPC)}
//------------------------------------------------------------------------------
// ScaleMems_SSE2_Sanyin
//
// - Scales the RGB channels of Count pixels by Weight (0..255):
//   Rc = Round(Bc * Weight / 255)
//   Ra = Ba
//
// - Calculates x div 255 as ((x + 128) * 257) shr 16, which is exact.
//
// - Weight >= 255 leaves the pixels unchanged.
//
// - The alpha weight is set to 255, so alpha passes through the same formula
//   unchanged.
//
// - Processes 4 pixels per iteration, the tail 2 + 1 pixels.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure ScaleMems_SSE2_Sanyin(Dst: PColor32; Count: Integer; Weight: Cardinal);
asm
{$if defined(TARGET_x86)}
        // EAX = Dst, EDX = Count, ECX = Weight
        TEST      EDX, EDX
        JLE       @Done
        CMP       ECX, 255
        JAE       @Done            // Weight >= 255: nothing changes

        IMUL      ECX, ECX, $00010001
        MOVD      XMM0, ECX
        PSHUFD    XMM0, XMM0, $00  // XMM0 <- W in all words
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // alpha weight <- W or 255 = 255
        PXOR      XMM5, XMM5

        LEA       EAX, [EAX + EDX * 4]    // EAX <- end of the buffer
        NEG       EDX             // negative pixel counter
        ADD       EDX, 4
        JG        @Tail            // less than 4 pixels
        JMP       @Loop4

@Loop4:
        // 4 pixels: Rc = Round(Bc * W / 255) = ((Bc * W + 128) * 257) shr 16
        MOVDQU    XMM1, [EAX + EDX * 4 - 16]
        MOVDQA    XMM2, XMM1
        PUNPCKLBW XMM1, XMM5
        PUNPCKHBW XMM2, XMM5
        PMULLW    XMM1, XMM0
        PMULLW    XMM2, XMM0
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [SSE_01010101_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM1, XMM2
        MOVDQU    [EAX + EDX * 4 - 16], XMM1
        ADD       EDX, 4
        JLE       @Loop4

@Tail:
        SUB       EDX, 4           // EDX <- -(remaining pixels): 0..-3
        JZ        @Done
        LEA       EAX, [EAX + EDX * 4]    // EAX <- first remaining pixel
        NEG       EDX
        TEST      EDX, 2
        JZ        @SinglePixel

        // 2 pixels
        MOVQ      XMM1, QWORD PTR [EAX]
        PUNPCKLBW XMM1, XMM5
        PMULLW    XMM1, XMM0
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM1, XMM1
        MOVQ      QWORD PTR [EAX], XMM1
        ADD       EAX, 8

@SinglePixel:
        TEST      EDX, 1
        JZ        @Done
        MOVD      XMM1, DWORD PTR [EAX]
        PUNPCKLBW XMM1, XMM5
        PMULLW    XMM1, XMM0
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM1, XMM1
        MOVD      DWORD PTR [EAX], XMM1
@Done:

{$elseif defined(TARGET_X64)}
        // RCX = Dst, EDX = Count, R8D = Weight
        TEST      EDX, EDX
        JLE       @Done
        CMP       R8D, 255
        JAE       @Done            // Weight >= 255: nothing changes
        MOVSXD    RDX, EDX

        IMUL      R8D, R8D, $00010001
        MOVD      XMM0, R8D
        PSHUFD    XMM0, XMM0, $00  // XMM0 <- W in all words
        POR       XMM0, DQWORD PTR [SCALEMEMS_ALPHA_WEIGHT_ALIGNED] // alpha weight <- W or 255 = 255
        PXOR      XMM5, XMM5

        LEA       RCX, [RCX + RDX * 4]    // RCX <- end of the buffer
        NEG       RDX             // negative pixel counter
        ADD       RDX, 4
        JG        @Tail            // less than 4 pixels
        JMP       @Loop4

@Loop4:
        // 4 pixels: Rc = Round(Bc * W / 255) = ((Bc * W + 128) * 257) shr 16
        MOVDQU    XMM1, [RCX + RDX * 4 - 16]
        MOVDQA    XMM2, XMM1
        PUNPCKLBW XMM1, XMM5
        PUNPCKHBW XMM2, XMM5
        PMULLW    XMM1, XMM0
        PMULLW    XMM2, XMM0
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM2, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [SSE_01010101_ALIGNED]
        PMULHUW   XMM2, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM1, XMM2
        MOVDQU    [RCX + RDX * 4 - 16], XMM1
        ADD       RDX, 4
        JLE       @Loop4

@Tail:
        SUB       RDX, 4           // RDX <- -(remaining pixels): 0..-3
        JZ        @Done
        LEA       RCX, [RCX + RDX * 4]    // RCX <- first remaining pixel
        NEG       RDX
        TEST      EDX, 2
        JZ        @SinglePixel

        // 2 pixels
        MOVQ      XMM1, QWORD PTR [RCX]
        PUNPCKLBW XMM1, XMM5
        PMULLW    XMM1, XMM0
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM1, XMM1
        MOVQ      QWORD PTR [RCX], XMM1
        ADD       RCX, 8

@SinglePixel:
        TEST      EDX, 1
        JZ        @Done
        MOVD      XMM1, DWORD PTR [RCX]
        PUNPCKLBW XMM1, XMM5
        PMULLW    XMM1, XMM0
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM1, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM1, XMM1
        MOVD      DWORD PTR [RCX], XMM1
@Done:
{$ifend}
end;
{$ifend}



//------------------------------------------------------------------------------
// Premultiply/Unpremultiply
//------------------------------------------------------------------------------
procedure PremultiplyMem_SSE41(Pixels: PColor32Entry; Count: Integer);
//
// Uses PMULLD for 32-bit integer multiplication and the $8081 formula for
// accurate division:
//
//   Round(x/255) approx (x * $8081 + $400000) >> 23.
//
// This variant processes a single pixel at a time but is extremely accurate.
//
asm
{$IFDEF TARGET_x86}
  // Parameters (x86):
  //   EAX <- Pixels
  //   EDX <- Count
  //
  // Register usage:
  //   ECX: Misc., @SSE_0C080400_ALIGNED
  //
  // SSE register usage:
  //   XMM0: Pixel
  //   XMM1: Misc.
  //   XMM2: SSE_003FFF7F_ALIGNED
  //   XMM3: $8081
  //   XMM4: Zero
  //   XMM5:
  //   XMM6:
  //   XMM7:
  //

        TEST      EDX, EDX              // Count=0 -> Exit
        JZ        @Exit

        PXOR      XMM4, XMM4
        MOV       ECX, $8081
        MOVD      XMM3, ECX
        PSHUFD    XMM3, XMM3, 0         // Multiplier constant for division

        MOV       ECX, offset SSE_003FFF7F_ALIGNED
        MOVDQA    XMM2, [ECX]
        MOV       ECX, offset SSE_0C080400_ALIGNED // Table for PSHUFB byte extraction

@Loop:
        MOVD      XMM0, [EAX]           // Load pixel

        PMOVZXBD  XMM0, XMM0            // Zero-extend bytes to dwords: B G R A
        PSHUFD    XMM1, XMM0, $FF       // Broadcast Alpha to all slots
        PMULLD    XMM0, XMM1            // C * A
        PMULLD    XMM0, XMM3            // (C * A) * $8081
        PADDD     XMM0, XMM2            // Add bias ($400000) for rounding
        PSRLD     XMM0, 23              // Component result

        PINSRB    XMM0, [EAX+3], 12     // Restore original Alpha to byte 12 (component 3 low byte)

        PSHUFB    XMM0, DQWORD PTR [ECX]// Extract low bytes of each dword to pack
        MOVD      [EAX], XMM0

        ADD       EAX, 4                // Next pixel
        DEC       EDX
        JNZ       @Loop

@Exit:
{$ELSE}
  // Parameters (x64):
  //   RCX <- Pixels
  //   RDX <- Count
  //
  // Register usage:
  //   RAX: Misc., SSE_0C080400_ALIGNED
  //
  // SSE register usage:
  //   XMM0: Pixel
  //   XMM1: Misc.
  //   XMM2: SSE_003FFF7F_ALIGNED
  //   XMM3: $8081
  //   XMM4: Zero
  //   XMM5:
  //   XMM6:
  //   XMM7:
  //

        TEST      EDX, EDX              // Count=0 -> Exit
        JZ        @Exit

        PXOR      XMM4, XMM4
        MOV       EAX, $8081
        MOVD      XMM3, EAX
        PSHUFD    XMM3, XMM3, 0
        LEA       RAX, [RIP+SSE_003FFF7F_ALIGNED]
        MOVDQA    XMM2, [RAX]
        LEA       RAX, [RIP+SSE_0C080400_ALIGNED]

@Loop:
        MOVD      XMM0, [RCX]           // Load pixel

        PMOVZXBD  XMM0, XMM0            // Zero-extend bytes to dwords: B G R A
        PSHUFD    XMM1, XMM0, $FF       // Broadcast Alpha to all slots
        PMULLD    XMM0, XMM1            // C * A
        PMULLD    XMM0, XMM3            // (C * A) * $8081
        PADDD     XMM0, XMM2            // Add bias ($400000) for rounding
        PSRLD     XMM0, 23              // Component result

        PINSRB    XMM0, [RCX+3], 12     // Restore original Alpha to byte 12 (component 3 low byte)

        PSHUFB    XMM0, [RAX]           // Extract low bytes of each dword to pack
        MOVD      [RCX], XMM0

        ADD       RCX, 4                // Next pixel
        DEC       EDX
        JNZ       @Loop

@Exit:
{$ENDIF}
end;

procedure PremultiplyLine_SSE41(Src, Dst: PColor32Entry; Count: Integer);
//
// Uses PMULLD for 32-bit integer multiplication and the $8081 formula for
// accurate division operating on separate source and destination buffers.
//
asm
{$IFDEF TARGET_x86}
  // Parameters (x86):
  //   EAX <- Src
  //   EDX <- Dst
  //   ECX <- Count

        TEST      ECX, ECX              // Count=0 -> Exit
        JZ        @Exit

        PUSH      EBX
        PXOR      XMM4, XMM4
        MOV       EBX, $8081
        MOVD      XMM3, EBX
        PSHUFD    XMM3, XMM3, 0         // Multiplier constant for division

        MOV       EBX, offset SSE_003FFF7F_ALIGNED
        MOVDQA    XMM2, [EBX]
        MOV       EBX, offset SSE_0C080400_ALIGNED
        MOVDQA    XMM5, [EBX]

@Loop:
        MOVD      XMM0, [EAX]           // Load pixel from Src

        PMOVZXBD  XMM0, XMM0            // Zero-extend bytes to dwords: B G R A
        PSHUFD    XMM1, XMM0, $FF       // Broadcast Alpha to all slots
        PMULLD    XMM0, XMM1            // C * A
        PMULLD    XMM0, XMM3            // (C * A) * $8081
        PADDD     XMM0, XMM2            // Add bias ($400000) for rounding
        PSRLD     XMM0, 23              // Component result

        PINSRB    XMM0, [EAX+3], 12     // Restore original Alpha to byte 12

        PSHUFB    XMM0, XMM5            // Extract low bytes of each dword to pack
        MOVD      [EDX], XMM0           // Store pixel to Dst

        ADD       EAX, 4                // Next Src pixel
        ADD       EDX, 4                // Next Dst pixel
        DEC       ECX
        JNZ       @Loop

        POP       EBX

@Exit:
{$ELSE}
  // Parameters (x64):
  //   RCX <- Src
  //   RDX <- Dst
  //   R8D <- Count

        TEST      R8D, R8D              // Count=0 -> Exit
        JZ        @Exit

        PXOR      XMM4, XMM4
        MOV       EAX, $8081
        MOVD      XMM3, EAX
        PSHUFD    XMM3, XMM3, 0
        LEA       RAX, [RIP+SSE_003FFF7F_ALIGNED]
        MOVDQA    XMM2, [RAX]
        LEA       RAX, [RIP+SSE_0C080400_ALIGNED]
        MOVDQA    XMM5, [RAX]

@Loop:
        MOVD      XMM0, [RCX]           // Load pixel from Src

        PMOVZXBD  XMM0, XMM0            // Zero-extend bytes to dwords: B G R A
        PSHUFD    XMM1, XMM0, $FF       // Broadcast Alpha to all slots
        PMULLD    XMM0, XMM1            // C * A
        PMULLD    XMM0, XMM3            // (C * A) * $8081
        PADDD     XMM0, XMM2            // Add bias ($400000) for rounding
        PSRLD     XMM0, 23              // Component result

        PINSRB    XMM0, [RCX+3], 12     // Restore original Alpha to byte 12

        PSHUFB    XMM0, XMM5            // Extract low bytes of each dword to pack
        MOVD      [RDX], XMM0           // Store pixel to Dst

        ADD       RCX, 4                // Next Src pixel
        ADD       RDX, 4                // Next Dst pixel
        DEC       R8D
        JNZ       @Loop

@Exit:
{$ENDIF}
end;

// Precomputed multipliers used to avoid costly integer division inside the
// unpremultiply loop.
// The table maps an alpha value (1..255) to a 16.16 fixed point multiplier:
//
//   UnpremultiplyTable[A] = Round((255 << 16) / A)
//
// and allows us to replace division by A with a 16.16 fixed-point
// multiplication.
var
  UnpremultiplyTable: array[0..255] of Cardinal;

procedure InitUnpremultiplyTable;
var
  i: integer;
begin
  UnpremultiplyTable[0] := 0;
  for i := 1 to 255 do
    UnpremultiplyTable[i] := (Cardinal(255) shl 16 + i div 2) div i;
end;

procedure UnpremultiplyMem_SSE41(Pixels: PColor32Entry; Count: Integer);
//
// Uses PMULLD and PSHUFB to improve the multiplier-based fixed-point logic.
//
asm
{$IFDEF TARGET_x86}
  // Parameters (x86):
  //   EAX <- Pixels
  //   EDX <- Count
  //
  // Register usage:
  //   EBX: Misc.
  //   ECX: Misc.
  //   ESI: @UnpremultiplyTable
  //
  // SSE register usage:
  //   XMM0: Pixel
  //   XMM1: Misc.
  //   XMM2: 32768 x 4
  //   XMM3: SSE_0C080400_ALIGNED
  //   XMM4:
  //   XMM5:
  //   XMM6:
  //   XMM7:
  //

        TEST      EDX, EDX
        JLE       @Exit

        PUSH      ESI
        PUSH      EBX

        MOV       ESI, offset SSE_0C080400_ALIGNED
        MOVDQA    XMM3, [ESI]
        LEA       ESI, [UnpremultiplyTable]
        // Generate 32768 bias for rounding: (x + 32768) >> 16
        PCMPEQD   XMM2, XMM2
        PSLLD     XMM2, 31              // dwords = $80000000
        PSRLD     XMM2, 16              // dwords = $00008000 (32768)

        // Generate 255 clamp mask: [255, 255, 255, 255]
        PCMPEQD   XMM4, XMM4
        PSRLD     XMM4, 24

@Loop:
        MOV       ECX, [EAX]            // Load pixel
        TEST      ECX, $FF000000        // Skip if Alpha=0
        JZ        @ZeroAlpha

// [1] --> To here --+
//                   |
//                   v
        MOVD      XMM0, ECX             // Save pixel in XMM0

        SHR       ECX, 24               // Extract Alpha
        CMP       CL, 255               // Skip if Alpha=255
        JZ        @Next

        MOV       EBX, [ESI + ECX * 4]  // Multiplier from precomputed table
        MOVD      XMM1, EBX
        PSHUFD    XMM1, XMM1, 0         // Broadcast multiplier to all slots

// [1] Moved from here --+
//                       |
//                       v
//        MOVD      XMM0, [EAX]
        PMOVZXBD  XMM0, XMM0            // Extend bytes to 4 DWords

        PMULLD    XMM0, XMM1            // component * multiplier

        PADDD     XMM0, XMM2            // Round: (x + 32768) >> 16
        PSRLD     XMM0, 16

        // Restore Alpha
        MOVZX     EBX, BYTE PTR [EAX+3]
        PINSRD    XMM0, EBX, 3          // Put original Alpha in dword 3

        PMINSD    XMM0, XMM4            // Clamp dwords to 255 max
        PSHUFB    XMM0, XMM3            // Fast byte extraction
        MOVD      [EAX], XMM0

@Next:
        ADD       EAX, 4                // Next pixel
        DEC       EDX
        JNZ       @Loop

        POP       EBX
        POP       ESI
        RET

@ZeroAlpha:
        MOV       DWORD PTR [EAX], 0    // Clear pixel
        JMP       @Next

{$ELSE}
  // Parameters (x64):
  //   RCX <- Pixels
  //   RDX <- Count
  //
  // Register usage:
  //   RAX: Misc.
  //   R8:  Misc.
  //   R9:  @UnpremultiplyTable
  //
  // SSE register usage:
  //   XMM0: Pixel
  //   XMM1: Misc.
  //   XMM2: 32768 x 4
  //   XMM3: SSE_0C080400_ALIGNED
  //   XMM4:
  //   XMM5:
  //   XMM6:
  //   XMM7:
  //
        LEA       R9, [RIP+UnpremultiplyTable]
        LEA       RAX, [RIP+SSE_0C080400_ALIGNED]
        MOVDQA    XMM3, [RAX]
        // Generate 32768 bias for rounding: (x + 32768) >> 16
        PCMPEQD   XMM2, XMM2
        PSLLD     XMM2, 31              // dwords = $80000000
        PSRLD     XMM2, 16              // dwords = $00008000 (32768)

        // Generate 255 clamp mask: [255, 255, 255, 255]
        PCMPEQD   XMM4, XMM4
        PSRLD     XMM4, 24

@Loop:
        MOV       R8D, [RCX]            // Load pixel
        TEST      R8D, $FF000000        // Skip if Alpha=0
        JZ        @ZeroAlpha

// [1] --> To here --+
//                   |
//                   v
        MOVD      XMM0, R8D

        SHR       R8D, 24               // Extract Alpha
        CMP       R8B, 255              // Skip if Alpha=255
        JZ        @Next

        MOV       EAX, [R9 + R8 * 4]    // Multiplier from precomputed table
        MOVD      XMM1, EAX
        PSHUFD    XMM1, XMM1, 0         // Broadcast multiplier to all slots

// [1] Moved from here --+
//                       |
//                       v
//        MOVD      XMM0, [RCX]
        PMOVZXBD  XMM0, XMM0            // Extend bytes to 4 DWords

        PMULLD    XMM0, XMM1            // component * multiplier

        PADDD     XMM0, XMM2            // Round: (x + 32768) >> 16
        PSRLD     XMM0, 16

        MOVZX     EAX, BYTE PTR [RCX+3] // Put original Alpha in dword 3
        PINSRD    XMM0, EAX, 3

        PMINSD    XMM0, XMM4            // Clamp dwords to 255 max
        PSHUFB    XMM0, XMM3            // Fast byte extraction
        MOVD      [RCX], XMM0

        JMP       @Next

@ZeroAlpha:
        MOV       DWORD PTR [RCX], 0    // Clear pixel

@Next:
        ADD       RCX, 4                // Next pixel
        DEC       EDX
        JNZ       @Loop
{$ENDIF}
@Exit:
end;

procedure UnpremultiplyLine_SSE41(Src, Dst: PColor32Entry; Count: Integer);
//
// Uses PMULLD and PSHUFB to improve the multiplier-based fixed-point logic
// operating on separate source and destination buffers.
//
asm
{$IFDEF TARGET_x86}
  // Parameters (x86):
  //   EAX <- Src
  //   EDX <- Dst
  //   ECX <- Count

        TEST      ECX, ECX
        JZ        @Exit

        PUSH      ESI
        PUSH      EDI
        PUSH      EBX

        MOV       ESI, offset SSE_0C080400_ALIGNED
        MOVDQA    XMM3, [ESI]
        LEA       ESI, [UnpremultiplyTable]
        // Generate 32768 bias for rounding: (x + 32768) >> 16
        PCMPEQD   XMM2, XMM2
        PSLLD     XMM2, 31              // dwords = $80000000
        PSRLD     XMM2, 16              // dwords = $00008000 (32768)

        // Generate 255 clamp mask: [255, 255, 255, 255]
        PCMPEQD   XMM4, XMM4
        PSRLD     XMM4, 24

@Loop:
        MOV       EBX, [EAX]            // Load pixel from Src
        TEST      EBX, $FF000000        // Check Alpha=0
        JZ        @ZeroAlpha

        MOVD      XMM0, EBX             // Save pixel in XMM0

        SHR       EBX, 24               // Extract Alpha
        CMP       BL, 255               // Check Alpha=255
        JZ        @Opaque

        MOV       EDI, [ESI + EBX * 4]  // Multiplier from precomputed table
        MOVD      XMM1, EDI
        PSHUFD    XMM1, XMM1, 0         // Broadcast multiplier to all slots

        PMOVZXBD  XMM0, XMM0            // Extend bytes to 4 DWords

        PMULLD    XMM0, XMM1            // component * multiplier

        PADDD     XMM0, XMM2            // Round: (x + 32768) >> 16
        PSRLD     XMM0, 16

        // Restore Alpha
        MOVZX     EDI, BYTE PTR [EAX+3]
        PINSRD    XMM0, EDI, 3          // Put original Alpha in dword 3

        PMINSD    XMM0, XMM4            // Clamp dwords to 255 max
        PSHUFB    XMM0, XMM3            // Fast byte extraction
        MOVD      [EDX], XMM0           // Store to Dst

@Next:
        ADD       EAX, 4                // Next Src pixel
        ADD       EDX, 4                // Next Dst pixel
        DEC       ECX
        JNZ       @Loop

        POP       EBX
        POP       EDI
        POP       ESI

@Exit:
        RET

@Opaque:
        MOV       EBX, [EAX]
        MOV       [EDX], EBX
        JMP       @Next

@ZeroAlpha:
        MOV       DWORD PTR [EDX], 0    // Clear Dst pixel
        JMP       @Next

{$ELSE}
  // Parameters (x64):
  //   RCX <- Src
  //   RDX <- Dst
  //   R8D <- Count

        TEST      R8D, R8D
        JZ        @Exit

        LEA       R9, [RIP+UnpremultiplyTable]
        LEA       RAX, [RIP+SSE_0C080400_ALIGNED]
        MOVDQA    XMM3, [RAX]
        // Generate 32768 bias for rounding: (x + 32768) >> 16
        PCMPEQD   XMM2, XMM2
        PSLLD     XMM2, 31              // dwords = $80000000
        PSRLD     XMM2, 16              // dwords = $00008000 (32768)

        // Generate 255 clamp mask: [255, 255, 255, 255]
        PCMPEQD   XMM4, XMM4
        PSRLD     XMM4, 24

@Loop:
        MOV       R10D, [RCX]           // Load pixel from Src
        TEST      R10D, $FF000000       // Skip if Alpha=0
        JZ        @ZeroAlpha

        MOVD      XMM0, R10D

        SHR       R10D, 24              // Extract Alpha
        CMP       R10B, 255             // Skip if Alpha=255
        JZ        @Opaque

        MOV       EAX, [R9 + R10 * 4]   // Multiplier from precomputed table
        MOVD      XMM1, EAX
        PSHUFD    XMM1, XMM1, 0         // Broadcast multiplier to all slots

        PMOVZXBD  XMM0, XMM0            // Extend bytes to 4 DWords

        PMULLD    XMM0, XMM1            // component * multiplier

        PADDD     XMM0, XMM2            // Round: (x + 32768) >> 16
        PSRLD     XMM0, 16

        MOVZX     EAX, BYTE PTR [RCX+3] // Put original Alpha in dword 3
        PINSRD    XMM0, EAX, 3

        PMINSD    XMM0, XMM4            // Clamp dwords to 255 max
        PSHUFB    XMM0, XMM3            // Fast byte extraction
        MOVD      [RDX], XMM0           // Write to Dst

        JMP       @Next

@Opaque:
        MOV       EAX, [RCX]
        MOV       [RDX], EAX
        JMP       @Next

@ZeroAlpha:
        MOV       DWORD PTR [RDX], 0    // Clear Dst pixel

@Next:
        ADD       RCX, 4                // Next Src pixel
        ADD       RDX, 4                // Next Dst pixel
        DEC       R8D
        JNZ       @Loop

@Exit:
{$ENDIF}
end;

{$if not defined(FPC)}
//------------------------------------------------------------------------------
// PremultiplyMem_SSE2_Sanyin
//
// - Rc = Round(Cc * Ca / 255), exact for R, G and B. Ra = Ca.
//
// - Calculates x div 255 as ((x + 128) * 257) shr 16, which is exact.
//
// - Transparent and opaque pixels are not checked, the formula handles them and
//   the check costs as much as the calculation.
//
// - Processes 4 pixels per iteration.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure PremultiplyMem_SSE2_Sanyin(Pixels: PColor32Entry; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = Pixels, EDX = Count
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM4, XMM3
        PSLLD     XMM4, 16              // XMM4 <- 4 x $00FF0000
        MOVDQA    XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        SUB       EDX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [EAX]
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8               // XMM1 <- [00Ca 00Cg] per pixel
        PSHUFLW   XMM2, XMM1, $F5
        PSHUFHW   XMM2, XMM2, $F5       // XMM2 <- [00Ca 00Ca]
        PAND      XMM0, XMM3            // XMM0 <- [00Cr 00Cb]
        POR       XMM1, XMM4            // XMM1 <- [00FF 00Cg], alpha * 255 / 255 = alpha
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, XMM5            // ((x + 128) * 257) shr 16
        PMULHUW   XMM1, XMM5
        PSLLW     XMM1, 8
        POR       XMM0, XMM1
        MOVDQU    [EAX], XMM0
        ADD       EAX, 16
        SUB       EDX, 4
        JGE       @Loop4

@Tail:
        ADD       EDX, 4                // Remaining pixels: 0..3
        JLE       @Exit

@Loop1:
        MOVD      XMM0, DWORD PTR [EAX]
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8               // XMM1 <- [00Ca 00Cg] per pixel
        PSHUFLW   XMM2, XMM1, $F5
        PSHUFHW   XMM2, XMM2, $F5       // XMM2 <- [00Ca 00Ca]
        PAND      XMM0, XMM3            // XMM0 <- [00Cr 00Cb]
        POR       XMM1, XMM4            // XMM1 <- [00FF 00Cg], alpha * 255 / 255 = alpha
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, XMM5            // ((x + 128) * 257) shr 16
        PMULHUW   XMM1, XMM5
        PSLLW     XMM1, 8
        POR       XMM0, XMM1
        MOVD      DWORD PTR [EAX], XMM0
        ADD       EAX, 4
        DEC       EDX
        JNZ       @Loop1

@Exit:

{$elseif defined(TARGET_x64)}
        // RCX = Pixels, EDX = Count
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM4, XMM3
        PSLLD     XMM4, 16              // XMM4 <- 4 x $00FF0000
        MOVDQA    XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        SUB       EDX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [RCX]
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8               // XMM1 <- [00Ca 00Cg] per pixel
        PSHUFLW   XMM2, XMM1, $F5
        PSHUFHW   XMM2, XMM2, $F5       // XMM2 <- [00Ca 00Ca]
        PAND      XMM0, XMM3            // XMM0 <- [00Cr 00Cb]
        POR       XMM1, XMM4            // XMM1 <- [00FF 00Cg], alpha * 255 / 255 = alpha
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, XMM5            // ((x + 128) * 257) shr 16
        PMULHUW   XMM1, XMM5
        PSLLW     XMM1, 8
        POR       XMM0, XMM1
        MOVDQU    [RCX], XMM0
        ADD       RCX, 16
        SUB       EDX, 4
        JGE       @Loop4

@Tail:
        ADD       EDX, 4                // Remaining pixels: 0..3
        JLE       @Exit

@Loop1:
        MOVD      XMM0, DWORD PTR [RCX]
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8               // XMM1 <- [00Ca 00Cg] per pixel
        PSHUFLW   XMM2, XMM1, $F5
        PSHUFHW   XMM2, XMM2, $F5       // XMM2 <- [00Ca 00Ca]
        PAND      XMM0, XMM3            // XMM0 <- [00Cr 00Cb]
        POR       XMM1, XMM4            // XMM1 <- [00FF 00Cg], alpha * 255 / 255 = alpha
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, XMM5            // ((x + 128) * 257) shr 16
        PMULHUW   XMM1, XMM5
        PSLLW     XMM1, 8
        POR       XMM0, XMM1
        MOVD      DWORD PTR [RCX], XMM0
        ADD       RCX, 4
        DEC       EDX
        JNZ       @Loop1

@Exit:

{$ifend}
end;

type
  TUnpremultiplyScale = array[0..255, 0..3] of Single;
  PUnpremultiplyScale = ^TUnpremultiplyScale;

var
  UnpremultiplyScaleData: array[0..SizeOf(TUnpremultiplyScale) + 15] of Byte;
  UnpremultiplyScale: PUnpremultiplyScale; // 16-byte aligned, points into the array above

// Scale of B, G, R and A for each alpha value: 255 / Alpha for the colors and 1 for
// the alpha. All 0 for alpha = 0.
procedure BuildUnpremultiplyScale;
var
  Alpha, i: Integer;
begin
  UnpremultiplyScale := PUnpremultiplyScale((NativeUInt(@UnpremultiplyScaleData) + 15) and not NativeUInt(15));

  for i := 0 to 3 do
    UnpremultiplyScale[0, i] := 0;

  for Alpha := 1 to 255 do
  begin
    for i := 0 to 2 do
      UnpremultiplyScale[Alpha, i] := 255 / Alpha;
    UnpremultiplyScale[Alpha, 3] := 1;
  end;
end;

//------------------------------------------------------------------------------
// UnpremultiplyMem_SSE2_Sanyin
//
// - Rc = Round(Cc * 255 / Ca), exact for R, G and B. Ra = Ca.
//
// - Colors larger than alpha (not valid, but possible e.g. after a blur) give 255.
//
// - Rounds with Trunc(x + 0.5 + 1/2048), so it doesn't depend on the rounding mode.
//   1/2048 is larger than the error of the single precision multiplication, and
//   smaller than the distance of any other result to the next x.5 (1/510).
//
// - Blocks of 4 pixels which are all 0, or all opaque, are skipped. Only the alpha
//   of the first pixel is checked in the main loop; all 4 are checked only if it is
//   0 or 255.
//
// - Processes 4 pixels per iteration.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure UnpremultiplyMem_SSE2_Sanyin(Pixels: PColor32Entry; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = Pixels, EDX = Count
        PUSH      EBX
        MOV       EBX, UnpremultiplyScale
        MOV       ECX, $3F002000        // 0.5 + 1/2048
        MOVD      XMM3, ECX
        PSHUFD    XMM3, XMM3, 0
        PXOR      XMM5, XMM5
        SUB       EDX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOV       ECX, [EAX]
        ADD       ECX, $01000000        // Alpha 255 -> 0, alpha 0 -> 1
        CMP       ECX, $02000000        // Below: alpha of the first pixel is 0 or 255
        JB        @Special

@Convert:
        MOVDQU    XMM0, [EAX]
        MOVDQA    XMM2, XMM0
        PUNPCKLBW XMM0, XMM5
        PUNPCKHBW XMM2, XMM5

        // Pixels 0 and 1
        MOVDQA    XMM4, XMM0
        PUNPCKLWD XMM0, XMM5
        PUNPCKHWD XMM4, XMM5
        MOVZX     ECX, BYTE PTR [EAX + 3]
        SHL       ECX, 4
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, [EBX + ECX]
        ADDPS     XMM0, XMM3
        CVTTPS2DQ XMM0, XMM0
        MOVZX     ECX, BYTE PTR [EAX + 7]
        SHL       ECX, 4
        CVTDQ2PS  XMM4, XMM4
        MULPS     XMM4, [EBX + ECX]
        ADDPS     XMM4, XMM3
        CVTTPS2DQ XMM4, XMM4
        PACKSSDW  XMM0, XMM4

        // Pixels 2 and 3
        MOVDQA    XMM4, XMM2
        PUNPCKLWD XMM2, XMM5
        PUNPCKHWD XMM4, XMM5
        MOVZX     ECX, BYTE PTR [EAX + 11]
        SHL       ECX, 4
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, [EBX + ECX]
        ADDPS     XMM2, XMM3
        CVTTPS2DQ XMM2, XMM2
        MOVZX     ECX, BYTE PTR [EAX + 15]
        SHL       ECX, 4
        CVTDQ2PS  XMM4, XMM4
        MULPS     XMM4, [EBX + ECX]
        ADDPS     XMM4, XMM3
        CVTTPS2DQ XMM4, XMM4
        PACKSSDW  XMM2, XMM4

        PACKUSWB  XMM0, XMM2
        MOVDQU    [EAX], XMM0

@Next4:
        ADD       EAX, 16
        SUB       EDX, 4
        JGE       @Loop4

@Tail:
        ADD       EDX, 4                // Remaining pixels: 0..3
        JLE       @Exit

@Loop1:
        MOVD      XMM0, DWORD PTR [EAX]
        PUNPCKLBW XMM0, XMM5
        PUNPCKLWD XMM0, XMM5
        MOVZX     ECX, BYTE PTR [EAX + 3]
        SHL       ECX, 4
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, [EBX + ECX]
        ADDPS     XMM0, XMM3
        CVTTPS2DQ XMM0, XMM0
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      DWORD PTR [EAX], XMM0
        ADD       EAX, 4
        DEC       EDX
        JNZ       @Loop1

@Exit:
        POP       EBX
        RET

@Special: // First pixel is transparent or opaque: check all 4
        MOVDQU    XMM0, [EAX]
        PXOR      XMM2, XMM2
        PCMPEQD   XMM2, XMM0
        PMOVMSKB  ECX, XMM2
        CMP       ECX, $FFFF
        JE        @Next4                // All 4 pixels are 0
        PCMPEQD   XMM1, XMM1
        PSRLD     XMM1, 8               // XMM1 <- 4 x $00FFFFFF
        PCMPEQD   XMM2, XMM2
        POR       XMM0, XMM1
        PCMPEQD   XMM0, XMM2
        PMOVMSKB  ECX, XMM0
        CMP       ECX, $FFFF
        JE        @Next4                // All 4 pixels are opaque
        JMP       @Convert

{$elseif defined(TARGET_x64)}
        // RCX = Pixels, EDX = Count
        MOV       R8, UnpremultiplyScale
        MOV       EAX, $3F002000        // 0.5 + 1/2048
        MOVD      XMM3, EAX
        PSHUFD    XMM3, XMM3, 0
        PXOR      XMM5, XMM5
        SUB       EDX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOV       EAX, [RCX]
        ADD       EAX, $01000000        // Alpha 255 -> 0, alpha 0 -> 1
        CMP       EAX, $02000000        // Below: alpha of the first pixel is 0 or 255
        JB        @Special

@Convert:
        MOVDQU    XMM0, [RCX]
        MOVDQA    XMM2, XMM0
        PUNPCKLBW XMM0, XMM5
        PUNPCKHBW XMM2, XMM5

        // Pixels 0 and 1
        MOVDQA    XMM4, XMM0
        PUNPCKLWD XMM0, XMM5
        PUNPCKHWD XMM4, XMM5
        MOVZX     EAX, BYTE PTR [RCX + 3]
        SHL       EAX, 4
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, [R8 + RAX]
        ADDPS     XMM0, XMM3
        CVTTPS2DQ XMM0, XMM0
        MOVZX     EAX, BYTE PTR [RCX + 7]
        SHL       EAX, 4
        CVTDQ2PS  XMM4, XMM4
        MULPS     XMM4, [R8 + RAX]
        ADDPS     XMM4, XMM3
        CVTTPS2DQ XMM4, XMM4
        PACKSSDW  XMM0, XMM4

        // Pixels 2 and 3
        MOVDQA    XMM4, XMM2
        PUNPCKLWD XMM2, XMM5
        PUNPCKHWD XMM4, XMM5
        MOVZX     EAX, BYTE PTR [RCX + 11]
        SHL       EAX, 4
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, [R8 + RAX]
        ADDPS     XMM2, XMM3
        CVTTPS2DQ XMM2, XMM2
        MOVZX     EAX, BYTE PTR [RCX + 15]
        SHL       EAX, 4
        CVTDQ2PS  XMM4, XMM4
        MULPS     XMM4, [R8 + RAX]
        ADDPS     XMM4, XMM3
        CVTTPS2DQ XMM4, XMM4
        PACKSSDW  XMM2, XMM4

        PACKUSWB  XMM0, XMM2
        MOVDQU    [RCX], XMM0

@Next4:
        ADD       RCX, 16
        SUB       EDX, 4
        JGE       @Loop4

@Tail:
        ADD       EDX, 4                // Remaining pixels: 0..3
        JLE       @Exit

@Loop1:
        MOVD      XMM0, DWORD PTR [RCX]
        PUNPCKLBW XMM0, XMM5
        PUNPCKLWD XMM0, XMM5
        MOVZX     EAX, BYTE PTR [RCX + 3]
        SHL       EAX, 4
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, [R8 + RAX]
        ADDPS     XMM0, XMM3
        CVTTPS2DQ XMM0, XMM0
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      DWORD PTR [RCX], XMM0
        ADD       RCX, 4
        DEC       EDX
        JNZ       @Loop1

@Exit:
        RET

@Special: // First pixel is transparent or opaque: check all 4
        MOVDQU    XMM0, [RCX]
        PXOR      XMM2, XMM2
        PCMPEQD   XMM2, XMM0
        PMOVMSKB  EAX, XMM2
        CMP       EAX, $FFFF
        JE        @Next4                // All 4 pixels are 0
        PCMPEQD   XMM1, XMM1
        PSRLD     XMM1, 8               // XMM1 <- 4 x $00FFFFFF
        PCMPEQD   XMM2, XMM2
        POR       XMM0, XMM1
        PCMPEQD   XMM0, XMM2
        PMOVMSKB  EAX, XMM0
        CMP       EAX, $FFFF
        JE        @Next4                // All 4 pixels are opaque
        JMP       @Convert

{$ifend}
end;

//------------------------------------------------------------------------------
// PremultiplyLine_SSE2_Sanyin
//
// - Same as PremultiplyMem_SSE2_Sanyin, with separate Src and Dst. Src and Dst can be
//   the same line.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure PremultiplyLine_SSE2_Sanyin(Src, Dst: PColor32Entry; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = Src, EDX = Dst, ECX = Count
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM4, XMM3
        PSLLD     XMM4, 16              // XMM4 <- 4 x $00FF0000
        MOVDQA    XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        SUB       ECX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [EAX]
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8               // XMM1 <- [00Ca 00Cg] per pixel
        PSHUFLW   XMM2, XMM1, $F5
        PSHUFHW   XMM2, XMM2, $F5       // XMM2 <- [00Ca 00Ca]
        PAND      XMM0, XMM3            // XMM0 <- [00Cr 00Cb]
        POR       XMM1, XMM4            // XMM1 <- [00FF 00Cg], alpha * 255 / 255 = alpha
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, XMM5            // ((x + 128) * 257) shr 16
        PMULHUW   XMM1, XMM5
        PSLLW     XMM1, 8
        POR       XMM0, XMM1
        MOVDQU    [EDX], XMM0
        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4                // Remaining pixels: 0..3
        JLE       @Exit

@Loop1:
        MOVD      XMM0, DWORD PTR [EAX]
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8               // XMM1 <- [00Ca 00Cg] per pixel
        PSHUFLW   XMM2, XMM1, $F5
        PSHUFHW   XMM2, XMM2, $F5       // XMM2 <- [00Ca 00Ca]
        PAND      XMM0, XMM3            // XMM0 <- [00Cr 00Cb]
        POR       XMM1, XMM4            // XMM1 <- [00FF 00Cg], alpha * 255 / 255 = alpha
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, XMM5            // ((x + 128) * 257) shr 16
        PMULHUW   XMM1, XMM5
        PSLLW     XMM1, 8
        POR       XMM0, XMM1
        MOVD      DWORD PTR [EDX], XMM0
        ADD       EAX, 4
        ADD       EDX, 4
        DEC       ECX
        JNZ       @Loop1

@Exit:

{$elseif defined(TARGET_x64)}
        // RCX = Src, RDX = Dst, R8D = Count
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        MOVDQA    XMM4, XMM3
        PSLLD     XMM4, 16              // XMM4 <- 4 x $00FF0000
        MOVDQA    XMM5, DQWORD PTR [SSE_01010101_ALIGNED]
        SUB       R8D, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOVDQU    XMM0, [RCX]
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8               // XMM1 <- [00Ca 00Cg] per pixel
        PSHUFLW   XMM2, XMM1, $F5
        PSHUFHW   XMM2, XMM2, $F5       // XMM2 <- [00Ca 00Ca]
        PAND      XMM0, XMM3            // XMM0 <- [00Cr 00Cb]
        POR       XMM1, XMM4            // XMM1 <- [00FF 00Cg], alpha * 255 / 255 = alpha
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, XMM5            // ((x + 128) * 257) shr 16
        PMULHUW   XMM1, XMM5
        PSLLW     XMM1, 8
        POR       XMM0, XMM1
        MOVDQU    [RDX], XMM0
        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4                // Remaining pixels: 0..3
        JLE       @Exit

@Loop1:
        MOVD      XMM0, DWORD PTR [RCX]
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8               // XMM1 <- [00Ca 00Cg] per pixel
        PSHUFLW   XMM2, XMM1, $F5
        PSHUFHW   XMM2, XMM2, $F5       // XMM2 <- [00Ca 00Ca]
        PAND      XMM0, XMM3            // XMM0 <- [00Cr 00Cb]
        POR       XMM1, XMM4            // XMM1 <- [00FF 00Cg], alpha * 255 / 255 = alpha
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM2
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PADDW     XMM1, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, XMM5            // ((x + 128) * 257) shr 16
        PMULHUW   XMM1, XMM5
        PSLLW     XMM1, 8
        POR       XMM0, XMM1
        MOVD      DWORD PTR [RDX], XMM0
        ADD       RCX, 4
        ADD       RDX, 4
        DEC       R8D
        JNZ       @Loop1

@Exit:

{$ifend}
end;

//------------------------------------------------------------------------------
// UnpremultiplyLine_SSE2_Sanyin
//
// - Same as UnpremultiplyMem_SSE2_Sanyin, with separate Src and Dst. Src and Dst can
//   be the same line.
//
// - Blocks of 4 pixels which are all 0, or all opaque, are copied.
//
// - FPC is not supported.
//------------------------------------------------------------------------------
procedure UnpremultiplyLine_SSE2_Sanyin(Src, Dst: PColor32Entry; Count: Integer);
asm
{$if defined(TARGET_x86)}
        // EAX = Src, EDX = Dst, ECX = Count
        PUSH      EBX
        PUSH      ESI
        MOV       EBX, UnpremultiplyScale
        MOV       ESI, $3F002000        // 0.5 + 1/2048
        MOVD      XMM3, ESI
        PSHUFD    XMM3, XMM3, 0
        PXOR      XMM5, XMM5
        SUB       ECX, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOV       ESI, [EAX]
        MOVDQU    XMM0, [EAX]
        ADD       ESI, $01000000        // Alpha 255 -> 0, alpha 0 -> 1
        CMP       ESI, $02000000        // Below: alpha of the first pixel is 0 or 255
        JB        @Special

@Convert:
        MOVDQA    XMM2, XMM0
        PUNPCKLBW XMM0, XMM5
        PUNPCKHBW XMM2, XMM5

        // Pixels 0 and 1
        MOVDQA    XMM4, XMM0
        PUNPCKLWD XMM0, XMM5
        PUNPCKHWD XMM4, XMM5
        MOVZX     ESI, BYTE PTR [EAX + 3]
        SHL       ESI, 4
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, [EBX + ESI]
        ADDPS     XMM0, XMM3
        CVTTPS2DQ XMM0, XMM0
        MOVZX     ESI, BYTE PTR [EAX + 7]
        SHL       ESI, 4
        CVTDQ2PS  XMM4, XMM4
        MULPS     XMM4, [EBX + ESI]
        ADDPS     XMM4, XMM3
        CVTTPS2DQ XMM4, XMM4
        PACKSSDW  XMM0, XMM4

        // Pixels 2 and 3
        MOVDQA    XMM4, XMM2
        PUNPCKLWD XMM2, XMM5
        PUNPCKHWD XMM4, XMM5
        MOVZX     ESI, BYTE PTR [EAX + 11]
        SHL       ESI, 4
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, [EBX + ESI]
        ADDPS     XMM2, XMM3
        CVTTPS2DQ XMM2, XMM2
        MOVZX     ESI, BYTE PTR [EAX + 15]
        SHL       ESI, 4
        CVTDQ2PS  XMM4, XMM4
        MULPS     XMM4, [EBX + ESI]
        ADDPS     XMM4, XMM3
        CVTTPS2DQ XMM4, XMM4
        PACKSSDW  XMM2, XMM4

        PACKUSWB  XMM0, XMM2

@Store4:
        MOVDQU    [EDX], XMM0
        ADD       EAX, 16
        ADD       EDX, 16
        SUB       ECX, 4
        JGE       @Loop4

@Tail:
        ADD       ECX, 4                // Remaining pixels: 0..3
        JLE       @Exit

@Loop1:
        MOVD      XMM0, DWORD PTR [EAX]
        PUNPCKLBW XMM0, XMM5
        PUNPCKLWD XMM0, XMM5
        MOVZX     ESI, BYTE PTR [EAX + 3]
        SHL       ESI, 4
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, [EBX + ESI]
        ADDPS     XMM0, XMM3
        CVTTPS2DQ XMM0, XMM0
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      DWORD PTR [EDX], XMM0
        ADD       EAX, 4
        ADD       EDX, 4
        DEC       ECX
        JNZ       @Loop1

@Exit:
        POP       ESI
        POP       EBX
        RET

@Special: // First pixel is transparent or opaque: check all 4
        PXOR      XMM2, XMM2
        PCMPEQD   XMM2, XMM0
        PMOVMSKB  ESI, XMM2
        CMP       ESI, $FFFF
        JE        @Store4               // All 4 pixels are 0: copy
        PCMPEQD   XMM1, XMM1
        PCMPEQD   XMM2, XMM2
        PSRLD     XMM1, 8               // XMM1 <- 4 x $00FFFFFF
        POR       XMM1, XMM0
        PCMPEQD   XMM1, XMM2
        PMOVMSKB  ESI, XMM1
        CMP       ESI, $FFFF
        JE        @Store4               // All 4 pixels are opaque: copy
        JMP       @Convert

{$elseif defined(TARGET_x64)}
        // RCX = Src, RDX = Dst, R8D = Count
        MOV       R9, UnpremultiplyScale
        MOV       EAX, $3F002000        // 0.5 + 1/2048
        MOVD      XMM3, EAX
        PSHUFD    XMM3, XMM3, 0
        PXOR      XMM5, XMM5
        SUB       R8D, 4
        JL        @Tail

@Loop4: // 4 pixels per iteration
        MOV       EAX, [RCX]
        MOVDQU    XMM0, [RCX]
        ADD       EAX, $01000000        // Alpha 255 -> 0, alpha 0 -> 1
        CMP       EAX, $02000000        // Below: alpha of the first pixel is 0 or 255
        JB        @Special

@Convert:
        MOVDQA    XMM2, XMM0
        PUNPCKLBW XMM0, XMM5
        PUNPCKHBW XMM2, XMM5

        // Pixels 0 and 1
        MOVDQA    XMM4, XMM0
        PUNPCKLWD XMM0, XMM5
        PUNPCKHWD XMM4, XMM5
        MOVZX     EAX, BYTE PTR [RCX + 3]
        SHL       EAX, 4
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, [R9 + RAX]
        ADDPS     XMM0, XMM3
        CVTTPS2DQ XMM0, XMM0
        MOVZX     EAX, BYTE PTR [RCX + 7]
        SHL       EAX, 4
        CVTDQ2PS  XMM4, XMM4
        MULPS     XMM4, [R9 + RAX]
        ADDPS     XMM4, XMM3
        CVTTPS2DQ XMM4, XMM4
        PACKSSDW  XMM0, XMM4

        // Pixels 2 and 3
        MOVDQA    XMM4, XMM2
        PUNPCKLWD XMM2, XMM5
        PUNPCKHWD XMM4, XMM5
        MOVZX     EAX, BYTE PTR [RCX + 11]
        SHL       EAX, 4
        CVTDQ2PS  XMM2, XMM2
        MULPS     XMM2, [R9 + RAX]
        ADDPS     XMM2, XMM3
        CVTTPS2DQ XMM2, XMM2
        MOVZX     EAX, BYTE PTR [RCX + 15]
        SHL       EAX, 4
        CVTDQ2PS  XMM4, XMM4
        MULPS     XMM4, [R9 + RAX]
        ADDPS     XMM4, XMM3
        CVTTPS2DQ XMM4, XMM4
        PACKSSDW  XMM2, XMM4

        PACKUSWB  XMM0, XMM2

@Store4:
        MOVDQU    [RDX], XMM0
        ADD       RCX, 16
        ADD       RDX, 16
        SUB       R8D, 4
        JGE       @Loop4

@Tail:
        ADD       R8D, 4                // Remaining pixels: 0..3
        JLE       @Exit

@Loop1:
        MOVD      XMM0, DWORD PTR [RCX]
        PUNPCKLBW XMM0, XMM5
        PUNPCKLWD XMM0, XMM5
        MOVZX     EAX, BYTE PTR [RCX + 3]
        SHL       EAX, 4
        CVTDQ2PS  XMM0, XMM0
        MULPS     XMM0, [R9 + RAX]
        ADDPS     XMM0, XMM3
        CVTTPS2DQ XMM0, XMM0
        PACKSSDW  XMM0, XMM0
        PACKUSWB  XMM0, XMM0
        MOVD      DWORD PTR [RDX], XMM0
        ADD       RCX, 4
        ADD       RDX, 4
        DEC       R8D
        JNZ       @Loop1

@Exit:
        RET

@Special: // First pixel is transparent or opaque: check all 4
        PXOR      XMM2, XMM2
        PCMPEQD   XMM2, XMM0
        PMOVMSKB  EAX, XMM2
        CMP       EAX, $FFFF
        JE        @Store4               // All 4 pixels are 0: copy
        PCMPEQD   XMM1, XMM1
        PCMPEQD   XMM2, XMM2
        PSRLD     XMM1, 8               // XMM1 <- 4 x $00FFFFFF
        POR       XMM1, XMM0
        PCMPEQD   XMM1, XMM2
        PMOVMSKB  EAX, XMM1
        CMP       EAX, $FFFF
        JE        @Store4               // All 4 pixels are opaque: copy
        JMP       @Convert

{$ifend}
end;
{$ifend}



{$ifend}


//------------------------------------------------------------------------------
//
//      Bindings
//
//------------------------------------------------------------------------------
procedure RegisterBindingFunctions;
begin
{$if (not defined(PUREPASCAL)) and (not defined(OMIT_SSE2))}

  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE2,          [isSSE2]).Name := 'MergeReg_SSE2';
{$if not defined(FPC)}
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41,         [isSSE41]).Name := 'MergeReg_SSE41';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Table_Sanyin,         [isSSE41]).Name := 'MergeReg_SSE41_Table_Sanyin';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Float_Sanyin,   [isSSE41]).Name := 'MergeReg_SSE41_Float_Sanyin';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE2_Table_Sanyin,         [isSSE2]).Name := 'MergeReg_SSE2_Table_Sanyin';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE2_Float_Sanyin,         [isSSE2]).Name := 'MergeReg_SSE2_Float_Sanyin';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE2_Table_Sanyin_5,         [isSSE2]).Name := 'MergeReg_SSE2_Table_Sanyin_5';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Table_Sanyin_5,         [isSSE41]).Name := 'MergeReg_SSE41_Table_Sanyin_5';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE2_Table_Sanyin_6,         [isSSE2]).Name := 'MergeReg_SSE2_Table_Sanyin_6';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Table_Sanyin_6,         [isSSE41]).Name := 'MergeReg_SSE41_Table_Sanyin_6';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Table_Sanyin_4,         [isSSE41]).Name := 'MergeReg_SSE41_Table_Sanyin_4';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE2_Sanyin_6,         [isSSE2]).Name := 'MergeReg_SSE2_Sanyin_6';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Sanyin_6,         [isSSE41]).Name := 'MergeReg_SSE41_Sanyin_6';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Sanyin_4,         [isSSE41]).Name := 'MergeReg_SSE41_Sanyin_4';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE2_Sanyin_4,          [isSSE2]).Name := 'MergeReg_SSE2_Sanyin_4';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Float_Sanyin_2,         [isSSE41]).Name := 'MergeReg_SSE41_Float_Sanyin_2';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE2_Float_Sanyin_2,         [isSSE2]).Name := 'MergeReg_SSE2_Float_Sanyin_2';

  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE41,         [isSSE41]).Name := 'MergeMem_SSE41';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE41_Table_Sanyin,  [isSSE41]).Name := 'MergeMem_SSE41_Table_Sanyin';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE41_Float_Sanyin,         [isSSE41]).Name := 'MergeMem_SSE41_Float_Sanyin';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE2_Table_Sanyin,  [isSSE2]).Name := 'MergeMem_SSE2_Table_Sanyin';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE2_Float_Sanyin,         [isSSE2]).Name := 'MergeMem_SSE2_Float_Sanyin';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE2_Table_Sanyin_6,         [isSSE2]).Name := 'MergeMem_SSE2_Table_Sanyin_6';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE41_Table_Sanyin_6,         [isSSE41]).Name := 'MergeMem_SSE41_Table_Sanyin_6';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE2_Sanyin_6,         [isSSE2]).Name := 'MergeMem_SSE2_Sanyin_6';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE41_Sanyin_6,         [isSSE41]).Name := 'MergeMem_SSE41_Sanyin_6';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE41_Sanyin_4,         [isSSE41]).Name := 'MergeMem_SSE41_Sanyin_4';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE2_Sanyin_4,          [isSSE2]).Name := 'MergeMem_SSE2_Sanyin_4';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE41_Float_Sanyin_2,         [isSSE41]).Name := 'MergeMem_SSE41_Float_Sanyin_2';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE2_Float_Sanyin_2,         [isSSE2]).Name := 'MergeMem_SSE2_Float_Sanyin_2';

  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE41,        [isSSE41]).Name := 'MergeLine_SSE41';

  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE41_Float_Sanyin,        [isSSE41]).Name := 'MergeLine_SSE41_Float_Sanyin';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE41_Sanyin_4,        [isSSE41]).Name := 'MergeLine_SSE41_Sanyin_4';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE41_Float_Sanyin_2,        [isSSE41]).Name := 'MergeLine_SSE41_Float_Sanyin_2';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE2_Float_Sanyin_2,        [isSSE2]).Name := 'MergeLine_SSE2_Float_Sanyin_2';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE2_Sanyin_4,        [isSSE2]).Name := 'MergeLine_SSE2_Sanyin_4';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE41_Sanyin_5,        [isSSE41]).Name := 'MergeLine_SSE41_Sanyin_5';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE2_Sanyin_5,        [isSSE2]).Name := 'MergeLine_SSE2_Sanyin_5';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE41_Table_Sanyin,        [isSSE41]).Name := 'MergeLine_SSE41_Table_Sanyin';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE2_Table_Sanyin,        [isSSE2]).Name := 'MergeLine_SSE2_Table_Sanyin';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE41_Table_Sanyin_2,        [isSSE41]).Name := 'MergeLine_SSE41_Table_Sanyin_2';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE2_Table_Sanyin_2,        [isSSE2]).Name := 'MergeLine_SSE2_Table_Sanyin_2';

  BlendRegistry[@@MergeMems].Add(      @MergeMems_SSE41_Sanyin_4,         [isSSE41]).Name := 'MergeMems_SSE41_Sanyin_4';
  BlendRegistry[@@MergeMems].Add(      @MergeMems_SSE2_Sanyin_4,          [isSSE2]).Name := 'MergeMems_SSE2_Sanyin_4';
  BlendRegistry[@@MergeMems].Add(      @MergeMems_SSE41_Float_Sanyin_2, [isSSE41]).Name := 'MergeMems_SSE41_Float_Sanyin_2';
  BlendRegistry[@@MergeMems].Add(      @MergeMems_SSE2_Float_Sanyin_2,  [isSSE2]).Name := 'MergeMems_SSE2_Float_Sanyin_2';
{$ifend}
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE2_Float_Sanyin,        [isSSE2]).Name := 'MergeLine_SSE2_Float_Sanyin';

  BlendRegistry[@@CombineReg].Add(     @CombineReg_SSE2,        [isSSE2]).Name := 'CombineReg_SSE2';
  BlendRegistry[@@CombineMem].Add(     @CombineMem_SSE2_128,    [isSSE2]).Name := 'CombineMem_SSE2_128';
  BlendRegistry[@@CombineMem].Add(     @CombineMem_SSE41_Kadaif,[isSSE41]).Name := 'CombineMem_SSE41_Kadaif';
{$if defined(BENCHMARK)} // TODO : Move these to the benchmark unit
  BlendRegistry[@@CombineMem].Add(     @CombineMem_SSE2_Table,  [isSSE2], BindingPriorityWorse).Name := 'CombineMem_SSE2_Table';
  BlendRegistry[@@CombineMem].Add(     @CombineMem_SSE41_8081,  [isSSE41], BindingPriorityWorse).Name := 'CombineMem_SSE41_8081';
{$ifend}
  BlendRegistry[@@CombineLine].Add(    @CombineLine_SSE2,       [isSSE2]).Name := 'CombineLine_SSE2';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE2,          [isSSE2]).Name := 'BlendReg_SSE2';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE41,         [isSSE41]).Name := 'BlendReg_SSE41';
  BlendRegistry[@@BlendMem].Add(       @BlendMem_SSE2,          [isSSE2]).Name := 'BlendMem_SSE2';
  BlendRegistry[@@BlendMem].Add(       @BlendMem_SSE2_Sanyin,          [isSSE2]).Name := 'BlendMem_SSE2_Sanyin';
  BlendRegistry[@@BlendMem].Add(       @BlendMem_SSE41_Sanyin,          [isSSE41]).Name := 'BlendMem_SSE41_Sanyin';
  BlendRegistry[@@BlendMems].Add(      @BlendMems_SSE2,         [isSSE2]).Name := 'BlendMems_SSE2';
{$if not defined(FPC)}
  BlendRegistry[@@BlendMems].Add(      @BlendMems_SSE2_Sanyin,  [isSSE2]).Name := 'BlendMems_SSE2_Sanyin';
  BlendRegistry[@@BlendMems].Add(      @BlendMems_SSE41_Sanyin, [isSSE41]).Name := 'BlendMems_SSE41_Sanyin';
{$ifend}
  // TODO : BlendMemEx_SSE2 slower than Pascal version!
  // BlendRegistry[@@BlendMemEx].Add(     @BlendMemEx_SSE2,        [isSSE2]).Name := 'BlendMemEx_SSE2';
  BlendRegistry[@@BlendLine].Add(      @BlendLine_SSE2,         [isSSE2]).Name := 'BlendLine_SSE2';
  BlendRegistry[@@BlendLine].Add(      @BlendLine_SSE2_Sanyin,  [isSSE2]).Name := 'BlendLine_SSE2_Sanyin';
{$if not defined(FPC)}
  BlendRegistry[@@BlendLine].Add(      @BlendLine_SSE2_Sanyin_2, [isSSE2]).Name := 'BlendLine_SSE2_Sanyin_2';
  BlendRegistry[@@BlendLine].Add(      @BlendLine_SSE41,        [isSSE41]).Name := 'BlendLine_SSE41';
  BlendRegistry[@@BlendLine].Add(      @BlendLine_SSE41_Sanyin, [isSSE41]).Name := 'BlendLine_SSE41_Sanyin';
  BlendRegistry[@@BlendLine].Add(      @BlendLine_SSE41_Sanyin_2, [isSSE41]).Name := 'BlendLine_SSE41_Sanyin_2';
{$ifend}
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE2,       [isSSE2]).Name := 'BlendLineEx_SSE2';
{$if not defined(FPC)}
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE2_Sanyin, [isSSE2]).Name := 'BlendLineEx_SSE2_Sanyin';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE41_Sanyin, [isSSE41]).Name := 'BlendLineEx_SSE41_Sanyin';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE41_Sanyin_2, [isSSE41]).Name := 'BlendLineEx_SSE41_Sanyin_2';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE41_Sanyin_3, [isSSE41]).Name := 'BlendLineEx_SSE41_Sanyin_3';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE41_Float_Sanyin, [isSSE41]).Name := 'BlendLineEx_SSE41_Float_Sanyin';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE2_Sanyin_2, [isSSE2]).Name := 'BlendLineEx_SSE2_Sanyin_2';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE2_Sanyin_3, [isSSE2]).Name := 'BlendLineEx_SSE2_Sanyin_3';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE2_Sanyin_SkipTransp, [isSSE2], BindingPriorityBetter).Name := 'BlendLineEx_SSE2_Sanyin_SkipTransp';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE41_Sanyin_SkipTransp, [isSSE41], BindingPriorityBetter).Name := 'BlendLineEx_SSE41_Sanyin_SkipTransp';
{$ifend}

  BlendRegistry[@@BlendRegEx].Add(     @BlendRegEx_SSE2,        [isSSE2]).Name := 'BlendRegEx_SSE2';
  BlendRegistry[@@BlendRegEx].Add(     @BlendRegEx_SSE2_Sanyin,        [isSSE2]).Name := 'BlendRegEx_SSE2_Sanyin';
{$if not defined(FPC)}
  BlendRegistry[@@BlendRegEx].Add(     @BlendRegEx_SSE2_Sanyin_2,      [isSSE2]).Name := 'BlendRegEx_SSE2_Sanyin_2';
{$ifend}
  BlendRegistry[@@BlendMemEx].Add(     @BlendMemEx_SSE2_Sanyin,        [isSSE2]).Name := 'BlendMemEx_SSE2_Sanyin';
{$if not defined(FPC)}
  BlendRegistry[@@BlendMemEx].Add(     @BlendMemEx_SSE2_Sanyin_2,      [isSSE2]).Name := 'BlendMemEx_SSE2_Sanyin_2';
{$ifend}
{$if not defined(FPC)}
  BlendRegistry[@@BlendRegEx].Add(     @BlendRegEx_SSE41_Sanyin,       [isSSE41]).Name := 'BlendRegEx_SSE41_Sanyin';
  BlendRegistry[@@BlendRegEx].Add(     @BlendRegEx_SSE41_Sanyin_2,     [isSSE41]).Name := 'BlendRegEx_SSE41_Sanyin_2';
  BlendRegistry[@@BlendRegEx].Add(     @BlendRegEx_SSE41_Float_Sanyin, [isSSE41]).Name := 'BlendRegEx_SSE41_Float_Sanyin';
  BlendRegistry[@@BlendMemEx].Add(     @BlendMemEx_SSE41_Sanyin,       [isSSE41]).Name := 'BlendMemEx_SSE41_Sanyin';
  BlendRegistry[@@BlendMemEx].Add(     @BlendMemEx_SSE41_Sanyin_2,     [isSSE41]).Name := 'BlendMemEx_SSE41_Sanyin_2';
  BlendRegistry[@@BlendMemEx].Add(     @BlendMemEx_SSE41_Float_Sanyin, [isSSE41]).Name := 'BlendMemEx_SSE41_Float_Sanyin';
{$ifend}
  BlendRegistry[@@ColorMax].Add(       @ColorMax_SSE2,          [isSSE2]).Name := 'ColorMax_SSE2';
  BlendRegistry[@@ColorMin].Add(       @ColorMin_SSE2,          [isSSE2]).Name := 'ColorMin_SSE2';
  BlendRegistry[@@ColorAdd].Add(       @ColorAdd_SSE2,          [isSSE2]).Name := 'ColorAdd_SSE2';
  BlendRegistry[@@ColorSub].Add(       @ColorSub_SSE2,          [isSSE2]).Name := 'ColorSub_SSE2';
  BlendRegistry[@@ColorModulate].Add(  @ColorModulate_SSE2,     [isSSE2]).Name := 'ColorModulate_SSE2';
  BlendRegistry[@@ColorDifference].Add(@ColorDifference_SSE2,   [isSSE2]).Name := 'ColorDifference_SSE2';
  BlendRegistry[@@ColorExclusion].Add( @ColorExclusion_SSE2,    [isSSE2]).Name := 'ColorExclusion_SSE2';
  BlendRegistry[@@ColorScale].Add(     @ColorScale_SSE2,        [isSSE2]).Name := 'ColorScale_SSE2';
  BlendRegistry[@@LightenReg].Add(     @LightenReg_SSE2,        [isSSE]).Name := 'LightenReg_SSE2';
{$if not defined(FPC)}
  // Better priority: exact /255 (ColorModulate, ColorExclusion, ColorScale), any Amount (LightenReg)
  BlendRegistry[@@ColorModulate].Add(  @ColorModulate_SSE2_Sanyin, [isSSE2], BindingPriorityBetter).Name := 'ColorModulate_SSE2_Sanyin';
  BlendRegistry[@@ColorExclusion].Add( @ColorExclusion_SSE2_Sanyin, [isSSE2], BindingPriorityBetter).Name := 'ColorExclusion_SSE2_Sanyin';
  // Only SSE2 implementation of ColorScreen: no priority needed to win over Pascal
  BlendRegistry[@@ColorScreen].Add(    @ColorScreen_SSE2_Sanyin,  [isSSE2]).Name := 'ColorScreen_SSE2_Sanyin';
  // Only SSE2 implementation of ColorDiv
  BlendRegistry[@@ColorDiv].Add(       @ColorDiv_SSE2_Sanyin,     [isSSE2]).Name := 'ColorDiv_SSE2_Sanyin';
  // Only SSE2 implementations of ColorDodge and ColorBurn
  BlendRegistry[@@ColorDodge].Add(     @ColorDodge_SSE2_Sanyin,   [isSSE2]).Name := 'ColorDodge_SSE2_Sanyin';
  BlendRegistry[@@ColorBurn].Add(      @ColorBurn_SSE2_Sanyin,    [isSSE2]).Name := 'ColorBurn_SSE2_Sanyin';
  // Only SSE2 implementations of BlendColorAdd and BlendColorModulate
  BlendRegistry[@@BlendColorAdd].Add(  @BlendColorAdd_SSE2_Sanyin, [isSSE2]).Name := 'BlendColorAdd_SSE2_Sanyin';
  BlendRegistry[@@BlendColorModulate].Add(@BlendColorModulate_SSE2_Sanyin, [isSSE2]).Name := 'BlendColorModulate_SSE2_Sanyin';
  BlendRegistry[@@ColorScale].Add(     @ColorScale_SSE2_Sanyin,    [isSSE2], BindingPriorityBetter).Name := 'ColorScale_SSE2_Sanyin';
  BlendRegistry[@@LightenReg].Add(     @LightenReg_SSE2_Sanyin,    [isSSE2], BindingPriorityBetter).Name := 'LightenReg_SSE2_Sanyin';
{$ifend}
  BlendRegistry[@@BlendRegRGB].Add(    @BlendRegRGB_SSE2,       [isSSE2]).Name := 'BlendRegRGB_SSE2';
  BlendRegistry[@@BlendMemRGB].Add(    @BlendMemRGB_SSE2,       [isSSE2]).Name := 'BlendMemRGB_SSE2';
{$if not defined(FPC)}
  // Better priority: BlendRegRGB_SSE2 / BlendMemRGB_SSE2 have a wrong channel mapping
  BlendRegistry[@@BlendRegRGB].Add(    @BlendRegRGB_SSE2_Sanyin,  [isSSE2],  BindingPriorityBetter).Name := 'BlendRegRGB_SSE2_Sanyin';
  BlendRegistry[@@BlendMemRGB].Add(    @BlendMemRGB_SSE2_Sanyin,  [isSSE2],  BindingPriorityBetter).Name := 'BlendMemRGB_SSE2_Sanyin';
  BlendRegistry[@@BlendRegRGB].Add(    @BlendRegRGB_SSE41_Sanyin, [isSSE41], BindingPriorityBetter).Name := 'BlendRegRGB_SSE41_Sanyin';
  BlendRegistry[@@BlendMemRGB].Add(    @BlendMemRGB_SSE41_Sanyin, [isSSE41], BindingPriorityBetter).Name := 'BlendMemRGB_SSE41_Sanyin';
  BlendRegistry[@@BlendLineRGB].Add(   @BlendLineRGB_SSE2,        [isSSE2]).Name := 'BlendLineRGB_SSE2';
  BlendRegistry[@@BlendLineRGB].Add(   @BlendLineRGB_SSE41,       [isSSE41]).Name := 'BlendLineRGB_SSE41';
{$ifend}

{$if defined(GR32_SCALEMEMS_FAST) or defined(BENCHMARK)}
  BlendRegistry[@@ScaleMems].Add(      @FastScaleMems_SSE41,    [isSSE41]).Name := 'FastScaleMems_SSE41';
{$ifend}
{$if (not defined(GR32_SCALEMEMS_FAST)) or defined(BENCHMARK)}
  BlendRegistry[@@ScaleMems].Add(      @ScaleMems_SSE41,        [isSSE41]).Name := 'ScaleMems_SSE41';
{$ifend}
{$if not defined(FPC)}
  // Better priority: exact Round(c * W / 255) on RGB, alpha unchanged
  BlendRegistry[@@ScaleMems].Add(      @ScaleMems_SSE2_Sanyin,  [isSSE2], BindingPriorityBetter).Name := 'ScaleMems_SSE2_Sanyin';
{$ifend}

{$if defined(TEST_BLENDMEMRGB128SSE4)}
  BlendRegistry[@@BlendMemRGB128].Add( @BlendMemRGB128_SSE4,    [isSSE2]).Name := 'BlendMemRGB128_SSE4';
{$ifend}

  BlendRegistry[@@PremultiplyMem].Add(@PremultiplyMem_SSE41,    [isSSE41]).Name := 'PremultiplyMem_SSE41';
  BlendRegistry[@@UnpremultiplyMem].Add(@UnpremultiplyMem_SSE41,[isSSE41]).Name := 'UnpremultiplyMem_SSE41';
  BlendRegistry[@@PremultiplyLine].Add(@PremultiplyLine_SSE41,  [isSSE41]).Name := 'PremultiplyLine_SSE41';
  BlendRegistry[@@UnpremultiplyLine].Add(@UnpremultiplyLine_SSE41,[isSSE41]).Name := 'UnpremultiplyLine_SSE41';
{$if declared(PremultiplyMem_SSE2)}
  BlendRegistry[@@PremultiplyMem].Add(@PremultiplyMem_SSE2,     [isSSE2]).Name := 'PremultiplyMem_SSE2';
{$ifend}
{$if declared(UnpremultiplyMem_SSE2)}
  BlendRegistry[@@UnpremultiplyMem].Add(@UnpremultiplyMem_SSE2, [isSSE2]).Name := 'UnpremultiplyMem_SSE2';
{$ifend}
{$if not defined(FPC)}
  // Better priority: exact, and faster than the SSE4.1 versions
  BlendRegistry[@@PremultiplyMem].Add(@PremultiplyMem_SSE2_Sanyin, [isSSE2], BindingPriorityBetter).Name := 'PremultiplyMem_SSE2_Sanyin';
  BlendRegistry[@@UnpremultiplyMem].Add(@UnpremultiplyMem_SSE2_Sanyin, [isSSE2], BindingPriorityBetter).Name := 'UnpremultiplyMem_SSE2_Sanyin';
  BlendRegistry[@@PremultiplyLine].Add(@PremultiplyLine_SSE2_Sanyin, [isSSE2], BindingPriorityBetter).Name := 'PremultiplyLine_SSE2_Sanyin';
  BlendRegistry[@@UnpremultiplyLine].Add(@UnpremultiplyLine_SSE2_Sanyin, [isSSE2], BindingPriorityBetter).Name := 'UnpremultiplyLine_SSE2_Sanyin';
{$ifend}

{$ifend}
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

// Builds DivMul255Table2 for MergeReg_SSE2/SSE41_Table_Sanyin_5:
// Wa = Round(Fa * 255 / RaExact), RaExact = 255 - (255 - Fa) * (255 - Ba) / 255
procedure BuildDivMul255Table2;
var
  Fa, Ba, Wa: Integer;
  RaExact: Double;
begin
  for Fa := 0 to 255 do
    for Ba := 0 to 255 do
    begin
      RaExact := 255 - (255 - Fa) * (255 - Ba) / 255.0;
      if RaExact <= 0 then
        Wa := 0
      else
      begin
        Wa := Round(Fa * 255 / RaExact);
        if Wa > 255 then Wa := 255;   // this should never happen
      end;
      DivMul255Table2[Fa * 256 + Ba] := Wa;
    end;
end;

// Builds MergeWeightTable14 for MergeReg_SSE41_Table_Sanyin_4:
// W = Round(Fa * 255 * 16384 / (65025 - (255 - Fa) * (255 - Ba)))
procedure BuildMergeWeightTable14;
var
  Fa, Ba, D: Integer;
begin
  for Fa := 0 to 255 do
    for Ba := 0 to 255 do
    begin
      D := 65025 - (255 - Fa) * (255 - Ba);
      if D = 0 then
        MergeWeightTable14[Fa * 256 + Ba] := 0
      else
        MergeWeightTable14[Fa * 256 + Ba] := Round(Fa * 4177920 / D);
    end;
end;

initialization
  RegisterBindingFunctions;
  BuildDivMul255Table2;
  BuildMergeWeightTable14;
{$if not defined(PUREPASCAL)}
  InitUnpremultiplyTable;
{$if not defined(FPC)}
  BuildUnpremultiplyScale;
{$ifend}
{$ifend}
end.
