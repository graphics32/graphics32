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
procedure BlendMem_SSE2_Sanyin(F: TColor32; var B: TColor32); {$IFDEF FPC} assembler; {$ENDIF}
procedure BlendMem_SSE41_Sanyin(F: TColor32; var B: TColor32); {$IFDEF FPC} assembler; {$ENDIF}

{$if not defined(FPC)}
function BlendRegEx_SSE2_Sanyin_2(F, B: TColor32; M: Cardinal): TColor32;
{$ifend}
{$if not defined(FPC)}
procedure BlendMemEx_SSE2_Sanyin_2(F: TColor32; var B: TColor32; M: Cardinal);
{$ifend}


{$if not defined(FPC)}
procedure BlendLine_SSE2_Sanyin_2(Src, Dst: PColor32; Count: Integer);
procedure BlendLine_SSE41_Sanyin_2(Src, Dst: PColor32; Count: Integer);
{$ifend}


//------------------------------------------------------------------------------
// Merge
//------------------------------------------------------------------------------


{$if not defined(FPC)}
function MergeReg_SSE41_Sanyin_4(F, B: TColor32): TColor32;
function MergeReg_SSE2_Sanyin_4(F, B: TColor32): TColor32;
function MergeReg_SSE41_Float_Sanyin_2(F, B: TColor32): TColor32;
function MergeReg_SSE2_Float_Sanyin_2(F, B: TColor32): TColor32;
procedure MergeMem_SSE41_Sanyin_4(F: TColor32; var B: TColor32);
procedure MergeMem_SSE2_Sanyin_4(F: TColor32; var B: TColor32);
procedure MergeMem_SSE41_Float_Sanyin_2(F: TColor32; var B: TColor32);
procedure MergeMem_SSE2_Float_Sanyin_2(F: TColor32; var B: TColor32);
function BlendRegEx_SSE41_Sanyin_2(F, B: TColor32; M: Cardinal): TColor32;
function BlendRegEx_SSE41_Float_Sanyin(F, B: TColor32; M: Cardinal): TColor32;
procedure BlendMemEx_SSE41_Sanyin_2(F: TColor32; var B: TColor32; M: Cardinal);
procedure BlendMemEx_SSE41_Float_Sanyin(F: TColor32; var B: TColor32; M: Cardinal);
procedure BlendMems_SSE2_Sanyin(F: TColor32; B: PColor32; Count: Integer);
procedure BlendMems_SSE41_Sanyin(F: TColor32; B: PColor32; Count: Integer);
procedure BlendLineEx_SSE41_Sanyin_3(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineEx_SSE2_Sanyin_3(Src, Dst: PColor32; Count: Integer; M: Cardinal);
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

procedure MergeLine_SSE41_Float_Sanyin_2(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE2_Float_Sanyin_2(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE41_Sanyin_5(Src, Dst: PColor32; Count: Integer);
procedure MergeLine_SSE2_Sanyin_5(Src, Dst: PColor32; Count: Integer);
procedure MergeMems_SSE41_Sanyin_4(F: TColor32; B: PColor32; Count: Integer);
procedure MergeMems_SSE2_Sanyin_4(F: TColor32; B: PColor32; Count: Integer);
{$ifend}


//------------------------------------------------------------------------------
// Combine
//------------------------------------------------------------------------------
function CombineReg_SSE2(X, Y: TColor32; W: Cardinal): TColor32; {$IFDEF FPC} assembler; {$ENDIF}

procedure CombineMem_SSE2_128(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}
procedure CombineMem_SSE41_Kadaif(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}

procedure CombineLine_SSE2(Src, Dst: PColor32; Count: Integer; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}


//------------------------------------------------------------------------------
// Color algebra
//------------------------------------------------------------------------------
function ColorAdd_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function ColorSub_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function ColorMax_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function ColorMin_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function ColorDifference_SSE2(C1, C2: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}


//------------------------------------------------------------------------------
// Misc
//------------------------------------------------------------------------------
function LightenReg_SSE2(C: TColor32; Amount: Integer): TColor32; {$IFDEF FPC} assembler; {$ENDIF}


//------------------------------------------------------------------------------
// Premultiply/Unpremultiply
//------------------------------------------------------------------------------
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
{$if defined(TARGET_x64)}
        MOVDQA    XMM3, DQWORD PTR [RIP + SSE_00FF00FF_ALIGNED]
{$else}
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
{$ifend}
        PSUBW     XMM3, XMM2
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
{$if defined(TARGET_x64)}
        PADDW     XMM0, DQWORD PTR [RIP + SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [RIP + SSE_01010101_ALIGNED]
{$else}
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
{$ifend}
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
{$if defined(TARGET_x64)}
        MOVDQA    XMM3, DQWORD PTR [RIP + SSE_00FF00FF_ALIGNED]
{$else}
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
{$ifend}
        PSUBW     XMM3, XMM2
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
{$if defined(TARGET_x64)}
        PADDW     XMM0, DQWORD PTR [RIP + SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [RIP + SSE_01010101_ALIGNED]
{$else}
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
{$ifend}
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
        MOVDQA    XMM3, DQWORD PTR [RIP + SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        POR       XMM0, DQWORD PTR [RIP + SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [RIP + SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [RIP + SSE_01010101_ALIGNED]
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
        MOVDQA    XMM3, DQWORD PTR [RIP + SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2
        POR       XMM0, DQWORD PTR [RIP + SCALEMEMS_ALPHA_WEIGHT_ALIGNED]
        PMULLW    XMM0, XMM2
        PMULLW    XMM1, XMM3
        PADDW     XMM0, XMM1
        PADDW     XMM0, DQWORD PTR [RIP + SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [RIP + SSE_01010101_ALIGNED]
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
// MergeReg_SSE41_Table_Sanyin_6
//
// - SSE4.1 version of MergeReg_SSE2_Table_Sanyin_6.
//
// - FPC is not supported.
//------------------------------------------------------------------------------


//------------------------------------------------------------------------------
// MergeReg_SSE41_Sanyin_6
//
// - SSE4.1 version of MergeReg_SSE2_Sanyin_6.
//
// - FPC is not supported.
//------------------------------------------------------------------------------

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
{$ifend}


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

//------------------------------------------------------------------------------
// MergeLine_SSE2_Table_Sanyin_2
//
// - SSE2 version of MergeLine_SSE41_Table_Sanyin_2, with the same results.
//
// - PMULHRSW is replaced by PMULHW, as in BlendRegEx_SSE2_Sanyin_2.
//
// - FPC is not supported.
//------------------------------------------------------------------------------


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


//------------------------------------------------------------------------------
// MergeMems_SSE2_Float_Sanyin_2
//
// - SSE2 version of MergeMems_SSE41_Float_Sanyin_2, with the same results.
//
// - PINSRD/PEXTRD in the tail are replaced by MOVD and shuffles.
//
// - FPC is not supported.
//------------------------------------------------------------------------------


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
{$ifend}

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

  // MergeReg: SSE41_Sanyin_4 (-1) > SSE41_Float_Sanyin_2 (0) > SSE2_Sanyin_4 (0) > SSE2_Float_Sanyin_2 (+1) > Pas (+1)
{$if not defined(FPC)}
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Sanyin_4,       [isSSE41], BindingPriorityBetter).Name := 'MergeReg_SSE41_Sanyin_4';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Float_Sanyin_2, [isSSE41]).Name := 'MergeReg_SSE41_Float_Sanyin_2';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE2_Sanyin_4,        [isSSE2]).Name := 'MergeReg_SSE2_Sanyin_4';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE2_Float_Sanyin_2,  [isSSE2],  BindingPriorityWorse).Name := 'MergeReg_SSE2_Float_Sanyin_2';

  // MergeMem: SSE41_Sanyin_4 (-1) > SSE41_Float_Sanyin_2 (0) > SSE2_Sanyin_4 (0) > SSE2_Float_Sanyin_2 (+1) > Pas (+1)
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE41_Sanyin_4,       [isSSE41], BindingPriorityBetter).Name := 'MergeMem_SSE41_Sanyin_4';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE41_Float_Sanyin_2, [isSSE41]).Name := 'MergeMem_SSE41_Float_Sanyin_2';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE2_Sanyin_4,        [isSSE2]).Name := 'MergeMem_SSE2_Sanyin_4';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE2_Float_Sanyin_2,  [isSSE2],  BindingPriorityWorse).Name := 'MergeMem_SSE2_Float_Sanyin_2';

  // MergeLine: SSE41_Sanyin_5 (-1) > SSE2_Sanyin_5 (-1) > SSE41_Float_Sanyin_2 (0) > SSE2_Float_Sanyin_2 (0) > Pas (0)
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE41_Sanyin_5,      [isSSE41], BindingPriorityBetter).Name := 'MergeLine_SSE41_Sanyin_5';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE2_Sanyin_5,       [isSSE2],  BindingPriorityBetter).Name := 'MergeLine_SSE2_Sanyin_5';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE41_Float_Sanyin_2,[isSSE41]).Name := 'MergeLine_SSE41_Float_Sanyin_2';
  BlendRegistry[@@MergeLine].Add(      @MergeLine_SSE2_Float_Sanyin_2, [isSSE2]).Name := 'MergeLine_SSE2_Float_Sanyin_2';

  // MergeMems: SSE41_Sanyin_4 > SSE2_Sanyin_4 > Pas
  BlendRegistry[@@MergeMems].Add(      @MergeMems_SSE41_Sanyin_4,      [isSSE41]).Name := 'MergeMems_SSE41_Sanyin_4';
  BlendRegistry[@@MergeMems].Add(      @MergeMems_SSE2_Sanyin_4,       [isSSE2]).Name := 'MergeMems_SSE2_Sanyin_4';
{$ifend}

  // Combine
  BlendRegistry[@@CombineReg].Add(     @CombineReg_SSE2,               [isSSE2]).Name := 'CombineReg_SSE2';
  BlendRegistry[@@CombineMem].Add(     @CombineMem_SSE41_Kadaif,       [isSSE41]).Name := 'CombineMem_SSE41_Kadaif';
  BlendRegistry[@@CombineMem].Add(     @CombineMem_SSE2_128,           [isSSE2]).Name := 'CombineMem_SSE2_128';
  BlendRegistry[@@CombineLine].Add(    @CombineLine_SSE2,              [isSSE2]).Name := 'CombineLine_SSE2';

  // BlendReg / BlendMem / BlendMems
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE41,                [isSSE41]).Name := 'BlendReg_SSE41';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE2,                 [isSSE2]).Name := 'BlendReg_SSE2';
  BlendRegistry[@@BlendMem].Add(       @BlendMem_SSE41_Sanyin,         [isSSE41]).Name := 'BlendMem_SSE41_Sanyin';
  BlendRegistry[@@BlendMem].Add(       @BlendMem_SSE2_Sanyin,          [isSSE2]).Name := 'BlendMem_SSE2_Sanyin';
{$if not defined(FPC)}
  BlendRegistry[@@BlendMems].Add(      @BlendMems_SSE41_Sanyin,        [isSSE41]).Name := 'BlendMems_SSE41_Sanyin';
  BlendRegistry[@@BlendMems].Add(      @BlendMems_SSE2_Sanyin,         [isSSE2]).Name := 'BlendMems_SSE2_Sanyin';
  BlendRegistry[@@BlendLine].Add(      @BlendLine_SSE41_Sanyin_2,      [isSSE41]).Name := 'BlendLine_SSE41_Sanyin_2';
  BlendRegistry[@@BlendLine].Add(      @BlendLine_SSE2_Sanyin_2,       [isSSE2]).Name := 'BlendLine_SSE2_Sanyin_2';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE41_Sanyin_3,    [isSSE41]).Name := 'BlendLineEx_SSE41_Sanyin_3';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE2_Sanyin_3,     [isSSE2]).Name := 'BlendLineEx_SSE2_Sanyin_3';

  // BlendRegEx / BlendMemEx: SSE41_Sanyin_2 (-1) > SSE41_Float_Sanyin (0) > SSE2_Sanyin_2 (0) > ASM (0) > Pas (0)
  BlendRegistry[@@BlendRegEx].Add(     @BlendRegEx_SSE41_Sanyin_2,     [isSSE41], BindingPriorityBetter).Name := 'BlendRegEx_SSE41_Sanyin_2';
  BlendRegistry[@@BlendRegEx].Add(     @BlendRegEx_SSE41_Float_Sanyin, [isSSE41]).Name := 'BlendRegEx_SSE41_Float_Sanyin';
  BlendRegistry[@@BlendRegEx].Add(     @BlendRegEx_SSE2_Sanyin_2,      [isSSE2]).Name := 'BlendRegEx_SSE2_Sanyin_2';
  BlendRegistry[@@BlendMemEx].Add(     @BlendMemEx_SSE41_Sanyin_2,     [isSSE41], BindingPriorityBetter).Name := 'BlendMemEx_SSE41_Sanyin_2';
  BlendRegistry[@@BlendMemEx].Add(     @BlendMemEx_SSE41_Float_Sanyin, [isSSE41]).Name := 'BlendMemEx_SSE41_Float_Sanyin';
  BlendRegistry[@@BlendMemEx].Add(     @BlendMemEx_SSE2_Sanyin_2,      [isSSE2]).Name := 'BlendMemEx_SSE2_Sanyin_2';
{$ifend}

  // Color Algebra & Lighten
  BlendRegistry[@@ColorMax].Add(       @ColorMax_SSE2,                 [isSSE2]).Name := 'ColorMax_SSE2';
  BlendRegistry[@@ColorMin].Add(       @ColorMin_SSE2,                 [isSSE2]).Name := 'ColorMin_SSE2';
  BlendRegistry[@@ColorAdd].Add(       @ColorAdd_SSE2,                 [isSSE2]).Name := 'ColorAdd_SSE2';
  BlendRegistry[@@ColorSub].Add(       @ColorSub_SSE2,                 [isSSE2]).Name := 'ColorSub_SSE2';
  BlendRegistry[@@ColorDifference].Add(@ColorDifference_SSE2,          [isSSE2]).Name := 'ColorDifference_SSE2';
  BlendRegistry[@@LightenReg].Add(     @LightenReg_SSE2,               [isSSE]).Name := 'LightenReg_SSE2';
{$if not defined(FPC)}
  BlendRegistry[@@ColorModulate].Add(  @ColorModulate_SSE2_Sanyin,     [isSSE2]).Name := 'ColorModulate_SSE2_Sanyin';
  BlendRegistry[@@ColorExclusion].Add( @ColorExclusion_SSE2_Sanyin,    [isSSE2]).Name := 'ColorExclusion_SSE2_Sanyin';
  BlendRegistry[@@ColorScreen].Add(    @ColorScreen_SSE2_Sanyin,       [isSSE2]).Name := 'ColorScreen_SSE2_Sanyin';
  BlendRegistry[@@ColorDiv].Add(       @ColorDiv_SSE2_Sanyin,          [isSSE2]).Name := 'ColorDiv_SSE2_Sanyin';
  BlendRegistry[@@ColorDodge].Add(     @ColorDodge_SSE2_Sanyin,        [isSSE2]).Name := 'ColorDodge_SSE2_Sanyin';
  BlendRegistry[@@ColorBurn].Add(      @ColorBurn_SSE2_Sanyin,         [isSSE2]).Name := 'ColorBurn_SSE2_Sanyin';
  BlendRegistry[@@BlendColorAdd].Add(  @BlendColorAdd_SSE2_Sanyin,     [isSSE2]).Name := 'BlendColorAdd_SSE2_Sanyin';
  BlendRegistry[@@BlendColorModulate].Add(@BlendColorModulate_SSE2_Sanyin, [isSSE2]).Name := 'BlendColorModulate_SSE2_Sanyin';
  BlendRegistry[@@ColorScale].Add(     @ColorScale_SSE2_Sanyin,        [isSSE2]).Name := 'ColorScale_SSE2_Sanyin';
{$ifend}

  // Blend*RGB
{$if not defined(FPC)}
  BlendRegistry[@@BlendRegRGB].Add(    @BlendRegRGB_SSE41_Sanyin,      [isSSE41]).Name := 'BlendRegRGB_SSE41_Sanyin';
  BlendRegistry[@@BlendRegRGB].Add(    @BlendRegRGB_SSE2_Sanyin,       [isSSE2]).Name := 'BlendRegRGB_SSE2_Sanyin';
  BlendRegistry[@@BlendMemRGB].Add(    @BlendMemRGB_SSE41_Sanyin,      [isSSE41]).Name := 'BlendMemRGB_SSE41_Sanyin';
  BlendRegistry[@@BlendMemRGB].Add(    @BlendMemRGB_SSE2_Sanyin,       [isSSE2]).Name := 'BlendMemRGB_SSE2_Sanyin';
  BlendRegistry[@@BlendLineRGB].Add(   @BlendLineRGB_SSE41,            [isSSE41]).Name := 'BlendLineRGB_SSE41';
  BlendRegistry[@@BlendLineRGB].Add(   @BlendLineRGB_SSE2,             [isSSE2]).Name := 'BlendLineRGB_SSE2';
{$ifend}

  // ScaleMems & Premultiply / Unpremultiply
{$if not defined(FPC)}
  BlendRegistry[@@ScaleMems].Add(      @ScaleMems_SSE2_Sanyin,         [isSSE2]).Name := 'ScaleMems_SSE2_Sanyin';
  BlendRegistry[@@PremultiplyMem].Add( @PremultiplyMem_SSE2_Sanyin,    [isSSE2]).Name := 'PremultiplyMem_SSE2_Sanyin';
  BlendRegistry[@@UnpremultiplyMem].Add(@UnpremultiplyMem_SSE2_Sanyin, [isSSE2]).Name := 'UnpremultiplyMem_SSE2_Sanyin';
  BlendRegistry[@@PremultiplyLine].Add(@PremultiplyLine_SSE2_Sanyin,   [isSSE2]).Name := 'PremultiplyLine_SSE2_Sanyin';
  BlendRegistry[@@UnpremultiplyLine].Add(@UnpremultiplyLine_SSE2_Sanyin,[isSSE2]).Name := 'UnpremultiplyLine_SSE2_Sanyin';
{$ifend}

{$ifend}
end;

initialization
  RegisterBindingFunctions;
{$if not defined(PUREPASCAL)}
  InitUnpremultiplyTable;
{$if not defined(FPC)}
  BuildUnpremultiplyScale;
{$ifend}
{$ifend}
end.
