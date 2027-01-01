unit GR32.Blend.Experimental;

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
 * The Original Code is Experimental Blend Implementations for Graphics32 Benchmarks
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$I GR32.inc}

uses
  GR32;

procedure CombineMem_Pas_Table(X: TColor32; var Y: TColor32; W: Cardinal);
procedure CombineMem_Pas_Div255(X: TColor32; var Y: TColor32; W: Cardinal);

{$if not defined(PUREPASCAL)}
procedure CombineMem_SSE2_Table(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}
procedure CombineMem_SSE41_8081(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}
function BlendReg_SSE2_Org(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function BlendReg_SSE2_BoundaryFixes(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function BlendReg_SSE2_No_bias_ptr(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function BlendReg_SSE41_No_bias_ptr(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function BlendReg_SSE2_8081(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function BlendReg_SSE41_8081(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function BlendReg_SSE41_Sanyin(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; {$ENDIF}
function BlendRegRGB_SSE2(F, B: TColor32; W: Cardinal): TColor32; {$IFDEF FPC} assembler; {$ENDIF}

procedure BlendMemRGB_SSE2(F: TColor32; var B: TColor32; W: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}

procedure FastScaleMems_SSE41(Dst: PColor32; Count: Integer; Weight: Cardinal); {$IFDEF FPC} assembler; {$ENDIF}
{$if not defined(FPC)}

function BlendReg_SSE41_Sanyin2(F, B: TColor32): TColor32;
function BlendReg_SSE2_Sanyin2(F, B: TColor32): TColor32;
function BlendReg_SSE41_Sanyin_257_2(F, B: TColor32): TColor32;
procedure BlendLineEx_SSE41_Float_Sanyin(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineEx_SSE2_Sanyin_SkipTransp(Src, Dst: PColor32; Count: Integer; M: Cardinal);
procedure BlendLineEx_SSE41_Sanyin_SkipTransp(Src, Dst: PColor32; Count: Integer; M: Cardinal);

function MergeReg_SSE2_Table_Sanyin_6(F, B: TColor32): TColor32;
function MergeReg_SSE41_Table_Sanyin_6(F, B: TColor32): TColor32;
function MergeReg_SSE41_Table_Sanyin_4(F, B: TColor32): TColor32;

procedure MergeMem_SSE2_Table_Sanyin_6(F: TColor32; var B: TColor32);
procedure MergeMem_SSE41_Table_Sanyin_6(F: TColor32; var B: TColor32);

procedure MergeMems_SSE41_Float_Sanyin_2(F: TColor32; B: PColor32; Count: Integer);
procedure MergeMems_SSE2_Float_Sanyin_2(F: TColor32; B: PColor32; Count: Integer);
{$ifend}
{$ifend}

implementation

uses
  GR32_Blend,
  GR32_LowLevel,
  GR32_Bindings
{$if not defined(PUREPASCAL)}
  , GR32.Types.SIMD
{$ifend};

procedure CombineMem_Pas_Table(X: TColor32; var Y: TColor32; W: Cardinal);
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

procedure CombineMem_Pas_Div255(X: TColor32; var Y: TColor32; W: Cardinal);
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

  Ye.A := Div255(SmallInt(W) * (Xe.A - Ye.A)) + Ye.A;
  Ye.R := Div255(SmallInt(W) * (Xe.R - Ye.R)) + Ye.R;
  Ye.G := Div255(SmallInt(W) * (Xe.G - Ye.G)) + Ye.G;
  Ye.B := Div255(SmallInt(W) * (Xe.B - Ye.B)) + Ye.B;
end;

{$if not defined(PUREPASCAL)}

var
  // 128 KB lookup table used by MergeReg_SSE41_Table_Sanyin_4
  MergeWeightTable14: array[0..65535] of Word; // index = Fa*256 + Ba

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

{$if not defined(FPC)}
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
{$ifend}

{$if not defined(FPC)}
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

{$if not defined(FPC)}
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
{$ifend}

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
{$ifend}

{$if not defined(FPC)}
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
{$ifend}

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
// BlendReg_SSE2_Org
//
// Baseline; Copy of BlendReg_SSE2 from June 2026
//------------------------------------------------------------------------------
function BlendReg_SSE2_Org(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
  // blend foreground color (F) to a background color (B),
  // using alpha channel value of F
  // EAX <- F
  // EDX <- B
  // Result := Fa * (Fargb - Bargb) + Bargb

{$IFDEF TARGET_x86}
        MOVD      XMM0,EAX           // XMM0  <-  00 00 00 00 00 00 00 00 00 00 00 00 Fa Fr Fg Fb
        PXOR      XMM3,XMM3          // XMM3  <-  00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00
        MOVD      XMM2,EDX           // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Ba Br Bg Bb
        PUNPCKLBW XMM0,XMM3          // XMM0  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
        MOV       ECX,bias_ptr       // ECX   <-  Pointer to Bias
        PUNPCKLBW XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb
        MOVQ      XMM1,XMM0          // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
        PSHUFLW   XMM1,XMM1,$FF      // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fa 00 Fa 00 Fa
        PSUBW     XMM0,XMM2          // XMM0  <-  00 00 00 00 00 00 00 00 00 Da 00 Dr 00 Dg 00 Db
        PSLLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb 00
        PMULLW    XMM0,XMM1          // XMM0  <-  00 00 00 00 00 00 00 00 Pa ** Pr ** Pg ** Pb **
        PADDW     XMM2,[ECX]         // add bias
        PADDW     XMM2,XMM0          // XMM2  <-  00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb **
        PSRLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb
        PACKUSWB  XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Qa Qr Qg Qb
        MOVD      EAX,XMM2           // EAX   <-  Za Zr Zg Zb
        OR        EAX,$FF000000      // EAX   <-  FF Zr Zg Zb
{$ENDIF}

{$IFDEF TARGET_x64}
        MOVD      XMM0,ECX           // XMM0  <-  00 00 00 00 00 00 00 00 00 00 00 00 Fa Fr Fg Fb
        PXOR      XMM3,XMM3          // XMM3  <-  00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00
        MOVD      XMM2,EDX           // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Ba Br Bg Bb
        PUNPCKLBW XMM0,XMM3          // XMM0  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
{$IFNDEF FPC}
        MOV       RAX,bias_ptr       // RAX   <-  Pointer to Bias
{$ELSE}
        MOV       RAX,[RIP+bias_ptr] // XXX : Enabling PIC by relative offsetting for x64
{$ENDIF}
        PUNPCKLBW XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb
        MOVQ      XMM1,XMM0          // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
        PSHUFLW   XMM1,XMM1,$FF      // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fa 00 ** 00 **
        PSUBW     XMM0,XMM2          // XMM0  <-  00 00 00 00 00 00 00 00 00 Da 00 Dr 00 Dg 00 Db
        PSLLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb 00
        PMULLW    XMM0,XMM1          // XMM2  <-  00 00 00 00 00 00 00 00 Pa ** Pr ** Pg ** Pb **
        PADDW     XMM2,[RAX]         // add bias
        PADDW     XMM2,XMM0          // XMM2  <-  00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb **
        PSRLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb
        PACKUSWB  XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Qa Qr Qg Qb
        MOVD      EAX,XMM2           // EAX   <-  Za Zr Zg Zb
        OR        EAX,$FF000000      // EAX   <-  FF Zr Zg Zb
{$ENDIF}
end;

//------------------------------------------------------------------------------
// BlendReg_SSE2_BoundaryFixes
//
// BlendReg_SSE2_Org modified with early exits on fully transparent or fully
// opaque foreground.
//------------------------------------------------------------------------------
function BlendReg_SSE2_BoundaryFixes(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
  // blend foreground color (F) to a background color (B),
  // using alpha channel value of F
  // EAX <- F
  // EDX <- B
  // Result := Fa * (Fargb - Bargb) + Bargb

{$IFDEF TARGET_x86}
        TEST      EAX,$FF000000
        JZ        @1
        CMP       EAX,$FF000000
        JNC       @2

        MOVD      XMM0,EAX           // XMM0  <-  00 00 00 00 00 00 00 00 00 00 00 00 Fa Fr Fg Fb
        PXOR      XMM3,XMM3          // XMM3  <-  00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00
        MOVD      XMM2,EDX           // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Ba Br Bg Bb
        PUNPCKLBW XMM0,XMM3          // XMM0  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
        MOV       ECX,bias_ptr       // ECX   <-  Pointer to Bias
        PUNPCKLBW XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb
        MOVQ      XMM1,XMM0          // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
        PSHUFLW   XMM1,XMM1,$FF      // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fa 00 Fa 00 Fa
        PSUBW     XMM0,XMM2          // XMM0  <-  00 00 00 00 00 00 00 00 00 Da 00 Dr 00 Dg 00 Db
        PSLLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb 00
        PMULLW    XMM0,XMM1          // XMM0  <-  00 00 00 00 00 00 00 00 Pa ** Pr ** Pg ** Pb **
        PADDW     XMM2,[ECX]         // add bias
        PADDW     XMM2,XMM0          // XMM2  <-  00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb **
        PSRLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb
        PACKUSWB  XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Qa Qr Qg Qb
        MOVD      EAX,XMM2           // EAX   <-  Za Zr Zg Zb
        OR        EAX,$FF000000      // EAX   <-  FF Zr Zg Zb
        RET
@1:     MOV       EAX,EDX
@2:
{$ENDIF}

{$IFDEF TARGET_x64}
        MOV       EAX,ECX
        TEST      EAX,$FF000000
        JZ        @1
        CMP       EAX,$FF000000
        JNC       @2

        MOVD      XMM0,ECX           // XMM0  <-  00 00 00 00 00 00 00 00 00 00 00 00 Fa Fr Fg Fb
        PXOR      XMM3,XMM3          // XMM3  <-  00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00
        MOVD      XMM2,EDX           // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Ba Br Bg Bb
        PUNPCKLBW XMM0,XMM3          // XMM0  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
{$IFNDEF FPC}
        MOV       RAX,bias_ptr       // RAX   <-  Pointer to Bias
{$ELSE}
        MOV       RAX,[RIP+bias_ptr] // XXX : Enabling PIC by relative offsetting for x64
{$ENDIF}
        PUNPCKLBW XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb
        MOVQ      XMM1,XMM0          // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
        PSHUFLW   XMM1,XMM1,$FF      // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fa 00 ** 00 **
        PSUBW     XMM0,XMM2          // XMM0  <-  00 00 00 00 00 00 00 00 00 Da 00 Dr 00 Dg 00 Db
        PSLLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb 00
        PMULLW    XMM0,XMM1          // XMM2  <-  00 00 00 00 00 00 00 00 Pa ** Pr ** Pg ** Pb **
        PADDW     XMM2,[RAX]         // add bias
        PADDW     XMM2,XMM0          // XMM2  <-  00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb **
        PSRLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb
        PACKUSWB  XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Qa Qr Qg Qb
        MOVD      EAX,XMM2           // EAX   <-  Za Zr Zg Zb
        OR        EAX,$FF000000      // EAX   <-  FF Zr Zg Zb
        RET
@1:     MOV       EAX,EDX
@2:
{$ENDIF}
end;

//------------------------------------------------------------------------------
// BlendReg_SSE2_No_bias_ptr
//
// BlendReg_SSE2_BoundaryFixes modified with register-based bias generation to
// eliminate bias_ptr memory lookup.
//------------------------------------------------------------------------------
function BlendReg_SSE2_No_bias_ptr(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
  // blend foreground color (F) to a background color (B),
  // using alpha channel value of F
  // EAX <- F
  // EDX <- B
  // Result := Fa * (Fargb - Bargb) + Bargb

{$IFDEF TARGET_x86}
        TEST      EAX,$FF000000
        JZ        @1
        CMP       EAX,$FF000000
        JNC       @2

        MOVD      XMM0,EAX           // XMM0  <-  00 00 00 00 00 00 00 00 00 00 00 00 Fa Fr Fg Fb
        PXOR      XMM3,XMM3          // XMM3  <-  00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00
        MOVD      XMM2,EDX           // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Ba Br Bg Bb
        PUNPCKLBW XMM0,XMM3          // XMM0  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
        PUNPCKLBW XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb
        MOVQ      XMM1,XMM0          // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
        PSHUFLW   XMM1,XMM1,$FF      // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fa 00 Fa 00 Fa
        PSUBW     XMM0,XMM2          // XMM0  <-  00 00 00 00 00 00 00 00 00 Da 00 Dr 00 Dg 00 Db
        PSLLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb 00
        PMULLW    XMM0,XMM1          // XMM0  <-  00 00 00 00 00 00 00 00 Pa ** Pr ** Pg ** Pb **

        PCMPEQW   XMM1,XMM1
        PSRLW     XMM1,15
        PSLLW     XMM1,7             // XMM1  <-  00 00 00 00 00 80 00 80 00 80 00 80

        PADDW     XMM2,XMM1          // add bias
        PADDW     XMM2,XMM0          // XMM2  <-  00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb **
        PSRLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb
        PACKUSWB  XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Qa Qr Qg Qb
        MOVD      EAX,XMM2           // EAX   <-  Za Zr Zg Zb
        OR        EAX,$FF000000      // EAX   <-  FF Zr Zg Zb
        RET
@1:     MOV       EAX,EDX
@2:
{$ENDIF}

{$IFDEF TARGET_x64}
        TEST      ECX,$FF000000
        JZ        @1
        CMP       ECX,$FF000000
        JNC       @2

        MOVD      XMM0,ECX           // XMM0  <-  00 00 00 00 00 00 00 00 00 00 00 00 Fa Fr Fg Fb
        PXOR      XMM3,XMM3          // XMM3  <-  00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00
        MOVD      XMM2,EDX           // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Ba Br Bg Bb
        PUNPCKLBW XMM0,XMM3          // XMM0  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
        PUNPCKLBW XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb
        MOVQ      XMM1,XMM0          // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fr 00 Fg 00 Fb
        PSHUFLW   XMM1,XMM1,$FF      // XMM1  <-  00 00 00 00 00 00 00 00 00 Fa 00 Fa 00 Fa 00 Fa
        PSUBW     XMM0,XMM2          // XMM0  <-  00 00 00 00 00 00 00 00 00 Da 00 Dr 00 Dg 00 Db
        PSLLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 Ba 00 Br 00 Bg 00 Bb 00
        PMULLW    XMM0,XMM1          // XMM0  <-  00 00 00 00 00 00 00 00 Pa ** Pr ** Pg ** Pb **

        PCMPEQW   XMM1,XMM1
        PSRLW     XMM1,15
        PSLLW     XMM1,7             // XMM1  <-  00 00 00 00 00 80 00 80 00 80 00 80

        PADDW     XMM2,XMM1          // add bias
        PADDW     XMM2,XMM0          // XMM2  <-  00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb **
        PSRLW     XMM2,8             // XMM2  <-  00 00 00 00 00 00 00 00 00 Qa ** Qr ** Qg ** Qb
        PACKUSWB  XMM2,XMM3          // XMM2  <-  00 00 00 00 00 00 00 00 00 00 00 00 Qa Qr Qg Qb
        MOVD      EAX,XMM2           // EAX   <-  Za Zr Zg Zb
        OR        EAX,$FF000000      // EAX   <-  FF Zr Zg Zb
        RET
@1:     MOV       EAX,EDX
        RET
@2:     MOV       EAX,ECX
{$ENDIF}
end;

//------------------------------------------------------------------------------
// BlendReg_SSE41_No_bias_ptr
//
// BlendReg_SSE2_No_bias_ptr modified to use the SSE4.1 PMOVZXBW instruction to
// unpack the color components.
//------------------------------------------------------------------------------
function BlendReg_SSE41_No_bias_ptr(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x86}
        TEST      EAX,$FF000000
        JZ        @1
        CMP       EAX,$FF000000
        JNC       @2

        MOVD      XMM0,EAX
        MOVD      XMM2,EDX
        PMOVZXBW  XMM0,XMM0
        PMOVZXBW  XMM2,XMM2

        PSHUFLW   XMM1,XMM0,$FF      // Broadcast Fa

        PSUBW     XMM0,XMM2
        PSLLW     XMM2,8
        PMULLW    XMM0,XMM1

        PCMPEQW   XMM1,XMM1
        PSRLW     XMM1,15
        PSLLW     XMM1,7             // XMM1 = 0080

        PADDW     XMM2,XMM1
        PADDW     XMM2,XMM0
        PSRLW     XMM2,8

        PXOR      XMM3,XMM3
        PACKUSWB  XMM2,XMM3
        MOVD      EAX,XMM2
        OR        EAX,$FF000000
        RET
@1:     MOV       EAX,EDX
        RET
@2:     RET
{$ENDIF}

{$IFDEF TARGET_x64}
        TEST      ECX,$FF000000
        JZ        @1
        CMP       ECX,$FF000000
        JNC       @2

        MOVD      XMM0,ECX
        MOVD      XMM2,EDX
        PMOVZXBW  XMM0,XMM0
        PMOVZXBW  XMM2,XMM2

        PSHUFLW   XMM1,XMM0,$FF

        PSUBW     XMM0,XMM2
        PSLLW     XMM2,8
        PMULLW    XMM0,XMM1

        PCMPEQW   XMM1,XMM1
        PSRLW     XMM1,15
        PSLLW     XMM1,7

        PADDW     XMM2,XMM1
        PADDW     XMM2,XMM0
        PSRLW     XMM2,8

        PXOR      XMM3,XMM3
        PACKUSWB  XMM2,XMM3
        MOVD      EAX,XMM2
        OR        EAX,$FF000000
        RET
@1:     MOV       EAX,EDX
        RET
@2:     MOV       EAX,ECX
        RET
{$ENDIF}
end;

//------------------------------------------------------------------------------
// BlendReg_SSE2_8081
//
// New BlendReg using the $8081 formula for lossless div255 calculation.
//------------------------------------------------------------------------------
function BlendReg_SSE2_8081(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
  // blend foreground color (F) onto a background color (B),
  // using alpha channel value of F
  // Result Z = (Fa * Fargb + (255 - Fa) * Bargb + 128) / 255
  // Note: the background is assumed to be fully opaque (Ba=255).
  // Bit-perfect formula: Round(x / 255) = ((x * $8081 + $003FFF7F) shr 23)

{$IFDEF TARGET_x86}
        MOVD      XMM0, EAX           // XMM0 = [Fa, Fr, Fg, Fb]
        MOVD      XMM1, EDX           // XMM1 = [Ba, Br, Bg, Bb]
        PXOR      XMM5, XMM5
        PUNPCKLBW XMM0, XMM5          // words: [Fa, Fr, Fg, Fb]
        PUNPCKLBW XMM1, XMM5          // words: [Ba, Br, Bg, Bb]

        PSHUFLW   XMM2, XMM0, $FF     // words: [Fa, Fa, Fa, Fa]

        MOV       EAX, $00FF
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, 0       // words: [255, 255, 255, 255]
        PSUBW     XMM3, XMM2          // words: [255-Fa, ...]

        PMULLW    XMM0, XMM2          // Fa * F
        PMULLW    XMM1, XMM3          // (255-Fa) * B
        PADDW     XMM0, XMM1          // x = Fa*F + (255-Fa)*B

        // Multiplier trick x * $8081 using 32-bit math
        MOVDQA    XMM1, XMM0
        PUNPCKLWD XMM0, XMM5          // dwords: [x1, x0]
        PUNPCKHWD XMM1, XMM5          // dwords: [x3, x2]

        // x * $8081 = (x << 15) + (x << 7) + x
        MOVDQA    XMM2, XMM0
        PSLLD     XMM2, 15
        MOVDQA    XMM3, XMM0
        PSLLD     XMM3, 7
        PADDD     XMM0, XMM2
        PADDD     XMM0, XMM3

        MOVDQA    XMM2, XMM1
        PSLLD     XMM2, 15
        MOVDQA    XMM3, XMM1
        PSLLD     XMM3, 7
        PADDD     XMM1, XMM2
        PADDD     XMM1, XMM3

        MOV       EAX, $003FFF7F      // Bias
        MOVD      XMM2, EAX
        PSHUFD    XMM2, XMM2, 0
        PADDD     XMM0, XMM2
        PADDD     XMM1, XMM2

        PSRLD     XMM0, 23
        PSRLD     XMM1, 23

        PACKSSDW  XMM0, XMM1
        PACKUSWB  XMM0, XMM5
        MOVD      EAX, XMM0
        OR        EAX, $FF000000      // Force opaque result
        RET
{$ENDIF}

{$IFDEF TARGET_x64}
        MOVD      XMM0, ECX           // XMM0 = [Fa, Fr, Fg, Fb]
        MOVD      XMM1, EDX           // XMM1 = [Ba, Br, Bg, Bb]
        PXOR      XMM5, XMM5
        PUNPCKLBW XMM0, XMM5
        PUNPCKLBW XMM1, XMM5

        PSHUFLW   XMM2, XMM0, $FF     // Fa

        MOV       EAX, $00FF
        MOVD      XMM3, EAX
        PSHUFLW   XMM3, XMM3, 0       // 255
        PSUBW     XMM3, XMM2          // 255 - Fa

        PMULLW    XMM0, XMM2          // Fa * F
        PMULLW    XMM1, XMM3          // (255 - Fa) * B
        PADDW     XMM0, XMM1          // x

        MOVDQA    XMM1, XMM0
        PUNPCKLWD XMM0, XMM5          // [x1, x0]
        PUNPCKHWD XMM1, XMM5          // [x3, x2]

        MOVDQA    XMM2, XMM0
        PSLLD     XMM2, 15
        MOVDQA    XMM3, XMM0
        PSLLD     XMM3, 7
        PADDD     XMM0, XMM2
        PADDD     XMM0, XMM3

        MOVDQA    XMM2, XMM1
        PSLLD     XMM2, 15
        MOVDQA    XMM3, XMM1
        PSLLD     XMM3, 7
        PADDD     XMM1, XMM2
        PADDD     XMM1, XMM3

        MOV       EAX, $003FFF7F      // Bias
        MOVD      XMM2, EAX
        PSHUFD    XMM2, XMM2, 0
        PADDD     XMM0, XMM2
        PADDD     XMM1, XMM2

        PSRLD     XMM0, 23
        PSRLD     XMM1, 23

        PACKSSDW  XMM0, XMM1
        PACKUSWB  XMM0, XMM5
        MOVD      EAX, XMM0
        OR        EAX, $FF000000
        RET
{$ENDIF}
end;

//------------------------------------------------------------------------------
// BlendReg_SSE41_8081
//
// SSE4.1 version of BlendReg_SSE2_8081 using PMOVZXBD.
//------------------------------------------------------------------------------
function BlendReg_SSE41_8081(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
  // blend foreground color (F) onto a background color (B),
  // using alpha channel value of F
  // Result Z = (Fa * Fargb + (255 - Fa) * Bargb + 128) / 255
  // Bit-perfect formula: Round(x / 255) = ((x * $8081 + $003FFF7F) shr 23)

{$IFDEF TARGET_x86}
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
        PMOVZXBD  XMM0, XMM0          // components of F (dword)
        PMOVZXBD  XMM1, XMM1          // components of B (dword)

        PSHUFD    XMM2, XMM0, $FF     // Broadcast Fa

        MOV       EAX, $00FF
        MOVD      XMM3, EAX
        PSHUFD    XMM3, XMM3, 0       // 255
        PSUBD     XMM3, XMM2          // 255 - Fa

        PMULLD    XMM0, XMM2          // Fa * F
        PMULLD    XMM1, XMM3          // (255 - Fa) * B
        PADDD     XMM0, XMM1          // x

        MOV       EAX, $8081
        MOVD      XMM2, EAX
        PSHUFD    XMM2, XMM2, 0
        PMULLD    XMM0, XMM2          // x * $8081

        MOV       EAX, $003FFF7F      // Bias
        MOVD      XMM2, EAX
        PSHUFD    XMM2, XMM2, 0
        PADDD     XMM0, XMM2
        PSRLD     XMM0, 23

        PXOR      XMM5, XMM5
        PACKUSDW  XMM0, XMM5          // dword -> word
        PACKUSWB  XMM0, XMM5          // word -> byte
        MOVD      EAX, XMM0
        OR        EAX, $FF000000
        RET
{$ENDIF}

{$IFDEF TARGET_x64}
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
        PMOVZXBD  XMM0, XMM0
        PMOVZXBD  XMM1, XMM1

        PSHUFD    XMM2, XMM0, $FF     // Fa

        MOV       EAX, $00FF
        MOVD      XMM3, EAX
        PSHUFD    XMM3, XMM3, 0
        PSUBD     XMM3, XMM2          // 255 - Fa

        PMULLD    XMM0, XMM2
        PMULLD    XMM1, XMM3
        PADDD     XMM0, XMM1          // x

        MOV       EAX, $8081
        MOVD      XMM2, EAX
        PSHUFD    XMM2, XMM2, 0
        PMULLD    XMM0, XMM2          // * $8081

        MOV       EAX, $003FFF7F      // Bias
        MOVD      XMM2, EAX
        PSHUFD    XMM2, XMM2, 0
        PADDD     XMM0, XMM2
        PSRLD     XMM0, 23

        PXOR      XMM5, XMM5
        PACKUSDW  XMM0, XMM5
        PACKUSWB  XMM0, XMM5
        MOVD      EAX, XMM0
        OR        EAX, $FF000000
        RET
{$ENDIF}
end;

//------------------------------------------------------------------------------
// BlendReg_SSE41_Sanyin
//
// Sanyin's BlendReg using the `(x + (x shr 8)) shr 8`  formula for lossless
// div255 calculation.
//------------------------------------------------------------------------------
function BlendReg_SSE41_Sanyin(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
  // blend foreground color (F) onto a background color (B),
  // using alpha channel value of F
  // Result Z = (Fa * Fargb + (255 - Fa) * Bargb + 128) / 255
  //  t = x + 128;
  // Result = (t + (t shr 8)) shr 8;
{$IFDEF TARGET_x64}
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
{$ENDIF}
{$IFDEF TARGET_x86}
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
{$ENDIF}
        PMOVZXBW  XMM0, XMM0          // Components of F (word)
        PMOVZXBW  XMM1, XMM1          // Components of B (word)
        PSHUFLW   XMM2, XMM0, $FF     // Broadcast Fa into words
        PCMPEQW   XMM3, XMM3
        PSRLW     XMM3, 8             // XMM3 = $00FF
        PSUBW     XMM3, XMM2          // 255 - Fa
        PMULLW    XMM0, XMM2          // Fa * F
        PMULLW    XMM1, XMM3          // (255 - Fa) * B
        PADDW     XMM0, XMM1          // x = Fa * F + (255 - Fa) * B
{$if defined(FPC) and defined(TARGET_x64)}
        PADDW     XMM0, DQWORD PTR [RIP + SSE_00800080_ALIGNED] // x + 128
{$else}
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]        // x + 128
{$ifend}
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8
        PACKUSWB  XMM0, XMM0          // word -> byte
        MOVD      EAX, XMM0
        OR        EAX, $FF000000
end;

{$if not defined(FPC)}
//------------------------------------------------------------------------------

function BlendReg_SSE41_Sanyin2(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
  // blend foreground color (F) onto a background color (B),
  // using alpha channel value of F
  // Result Z = (Fa * Fargb + (255 - Fa) * Bargb + 128) / 255
  //  t = x + 128;
  // Result = (t + (t shr 8)) shr 8;
asm
{$IFDEF TARGET_x64}
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
{$ENDIF}
{$IFDEF TARGET_x86}
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
{$ENDIF}
        PMOVZXBW  XMM0, XMM0          // Components of F (word)
        PMOVZXBW  XMM1, XMM1          // Components of B (word)
        PSHUFLW   XMM2, XMM0, $FF     // Broadcast Fa into words
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2          // 255 - Fa
        PMULLW    XMM0, XMM2          // Fa * F
        PMULLW    XMM1, XMM3          // (255 - Fa) * B
        PADDW     XMM0, XMM1          // x = Fa * F + (255 - Fa) * B
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]        // x + 128
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8
        PACKUSWB  XMM0, XMM0          // word -> byte
        MOVD      EAX, XMM0
        OR        EAX, $FF000000
end;
{$ifend}

{$if not defined(FPC)}
//------------------------------------------------------------------------------

function BlendReg_SSE2_Sanyin2(F, B: TColor32): TColor32; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
  // blend foreground color (F) onto a background color (B),
  // using alpha channel value of F
  // Result Z = (Fa * Fargb + (255 - Fa) * Bargb + 128) / 255
  //  t = x + 128;
  // Result = (t + (t shr 8)) shr 8;
asm
{$IFDEF TARGET_x64}
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
{$ENDIF}
{$IFDEF TARGET_x86}
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
{$ENDIF}
        PXOR      XMM7, XMM7
        PUNPCKLBW XMM0, XMM7          // Components of F (word)
        PUNPCKLBW XMM1, XMM7          // Components of B (word)
        PSHUFLW   XMM2, XMM0, $FF     // Broadcast Fa into words
        MOVDQA    XMM3, DQWORD PTR [SSE_00FF00FF_ALIGNED]
        PSUBW     XMM3, XMM2          // 255 - Fa
        PMULLW    XMM0, XMM2          // Fa * F
        PMULLW    XMM1, XMM3          // (255 - Fa) * B
        PADDW     XMM0, XMM1          // x = Fa * F + (255 - Fa) * B
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]  // x + 128
        MOVDQA    XMM1, XMM0
        PSRLW     XMM1, 8
        PADDW     XMM0, XMM1
        PSRLW     XMM0, 8
        PACKUSWB  XMM0, XMM0          // words -> bytes
        MOVD      EAX, XMM0
        OR        EAX, $FF000000
end;
{$ifend}

{$if not defined(FPC)}
//------------------------------------------------------------------------------

function BlendReg_SSE41_Sanyin_257_2(F, B: TColor32): TColor32;
asm
  // TODO : Bug - x86 and x64 registers for F are swapped (x86 uses EAX, x64 uses ECX)
{$if defined(TARGET_x86)}
        MOVD      XMM0, ECX
        MOVD      XMM1, EDX
{$elseif defined(TARGET_x64)}
        MOVD      XMM0, EAX
        MOVD      XMM1, EDX
{$ifend}
        PMOVZXBW  XMM0, XMM0
        PMOVZXBW  XMM1, XMM1
        PSHUFLW   XMM2, XMM0, $FF          // Fa broadcast
        PMULLW    XMM0, XMM2                // Fa*F
        PSUBW     XMM2, DQWORD PTR [SSE_00FF00FF_ALIGNED]   // XMM2 = Fa - 255
        PMULLW    XMM1, XMM2                // B * (Fa - 255) = -(255 - Fa) * B
        PSUBW     XMM0, XMM1                // x = Fa * F - [-(255 - Fa) * B] = Fa * F + (255 - Fa) * B
        PADDW     XMM0, DQWORD PTR [SSE_00800080_ALIGNED]
        PMULHUW   XMM0, DQWORD PTR [SSE_01010101_ALIGNED]
        PACKUSWB  XMM0, XMM0                // words -> bytes
        MOVD      EAX, XMM0
        OR        EAX, $FF000000
end;
{$ifend}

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

{$ifend}

procedure RegisterBindingFunctions;
begin
  BlendRegistry[@@CombineMem].Add(     @CombineMem_Pas_Table,                [isPascal], BindingPriorityWorse).Name := 'CombineMem_Pas_Table';
  BlendRegistry[@@CombineMem].Add(     @CombineMem_Pas_Div255,               [isPascal], BindingPriorityWorse).Name := 'CombineMem_Pas_Div255';
{$if (not defined(PUREPASCAL)) and (not defined(OMIT_SSE2))}
  BlendRegistry[@@CombineMem].Add(     @CombineMem_SSE2_Table,               [isSSE2],   BindingPriorityWorse).Name := 'CombineMem_SSE2_Table';
  BlendRegistry[@@CombineMem].Add(     @CombineMem_SSE41_8081,               [isSSE41],  BindingPriorityWorse).Name := 'CombineMem_SSE41_8081';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE41_Sanyin,               [isSSE41], BindingPriorityWorse).Name := 'BlendReg_SSE41_Sanyin';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE41_8081,                 [isSSE41], BindingPriorityWorse).Name := 'BlendReg_SSE41_8081';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE2_8081,                  [isSSE2],  BindingPriorityWorse).Name := 'BlendReg_SSE2_8081';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE41_No_bias_ptr,          [isSSE41], BindingPriorityWorse).Name := 'BlendReg_SSE41_No_bias_ptr';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE2_No_bias_ptr,           [isSSE2],  BindingPriorityWorse).Name := 'BlendReg_SSE2_No_bias_ptr';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE2_BoundaryFixes,         [isSSE2],  BindingPriorityWorse).Name := 'BlendReg_SSE2_BoundaryFixes';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE2_Org,                   [isSSE2],  BindingPriorityWorse).Name := 'BlendReg_SSE2 (Original)';
  BlendRegistry[@@BlendRegRGB].Add(    @BlendRegRGB_SSE2,                    [isSSE2],  BindingPriorityWorse).Name := 'BlendRegRGB_SSE2';
  BlendRegistry[@@BlendMemRGB].Add(    @BlendMemRGB_SSE2,                    [isSSE2],  BindingPriorityWorse).Name := 'BlendMemRGB_SSE2';
  BlendRegistry[@@ScaleMems].Add(      @FastScaleMems_SSE41,                 [isSSE41], BindingPriorityWorse).Name := 'FastScaleMems_SSE41';
{$if not defined(FPC)}
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE41_Sanyin2,              [isSSE41], BindingPriorityWorse).Name := 'BlendReg_SSE41_Sanyin2';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE2_Sanyin2,               [isSSE2],  BindingPriorityWorse).Name := 'BlendReg_SSE2_Sanyin2';
  BlendRegistry[@@BlendReg].Add(       @BlendReg_SSE41_Sanyin_257_2,         [isSSE41], BindingPriorityWorse).Name := 'BlendReg_SSE41_Sanyin_257_2';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE41_Float_Sanyin,      [isSSE41], BindingPriorityWorse).Name := 'BlendLineEx_SSE41_Float_Sanyin';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE2_Sanyin_SkipTransp,  [isSSE2],  BindingPriorityWorse).Name := 'BlendLineEx_SSE2_Sanyin_SkipTransp';
  BlendRegistry[@@BlendLineEx].Add(    @BlendLineEx_SSE41_Sanyin_SkipTransp, [isSSE41], BindingPriorityWorse).Name := 'BlendLineEx_SSE41_Sanyin_SkipTransp';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE2_Table_Sanyin_6,        [isSSE2],  BindingPriorityWorse).Name := 'MergeReg_SSE2_Table_Sanyin_6';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Table_Sanyin_6,       [isSSE41], BindingPriorityWorse).Name := 'MergeReg_SSE41_Table_Sanyin_6';
  BlendRegistry[@@MergeReg].Add(       @MergeReg_SSE41_Table_Sanyin_4,       [isSSE41], BindingPriorityWorse).Name := 'MergeReg_SSE41_Table_Sanyin_4';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE2_Table_Sanyin_6,        [isSSE2],  BindingPriorityWorse).Name := 'MergeMem_SSE2_Table_Sanyin_6';
  BlendRegistry[@@MergeMem].Add(       @MergeMem_SSE41_Table_Sanyin_6,       [isSSE41], BindingPriorityWorse).Name := 'MergeMem_SSE41_Table_Sanyin_6';
  BlendRegistry[@@MergeMems].Add(      @MergeMems_SSE41_Float_Sanyin_2,      [isSSE41], BindingPriorityWorse).Name := 'MergeMems_SSE41_Float_Sanyin_2';
  BlendRegistry[@@MergeMems].Add(      @MergeMems_SSE2_Float_Sanyin_2,       [isSSE2],  BindingPriorityWorse).Name := 'MergeMems_SSE2_Float_Sanyin_2';
{$ifend}
{$ifend}
end;

initialization
{$if not defined(PUREPASCAL)}
  BuildMergeWeightTable14;
{$ifend}
  RegisterBindingFunctions;
end.
