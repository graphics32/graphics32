unit GR32.Transpose;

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
 * The Original Code is Transpose for Graphics32
 *
 * The Initial Developers of the Original Code are
 * Anders Melander <anders@melander.dk>
 * Mattias Andersson <mattias@centaurix.com>
 *
 * Portions created by the Initial Developer are Copyright (C) 2010
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

// Define USE_GLOBALBUFFER to use a shared, global block buffer in CacheObliviousTransposeEx32
{$define USE_GLOBALBUFFER}
// Define USE_MOVE to use Move() instead of MoveLongword()
{$define USE_MOVE}

uses
  Classes,
  SyncObjs,
  GR32,
  GR32_OrdinalMaps,
  GR32_LowLevel,
  GR32_Bindings;

//------------------------------------------------------------------------------
//
//      Low-level transpose API
//
//------------------------------------------------------------------------------
type
  TTranspose32 = procedure(Src, Dst: Pointer; SrcWidth, SrcHeight: integer);
  TTranspose8 = procedure(Src, Dst: Pointer; SrcWidth, SrcHeight: integer);


//------------------------------------------------------------------------------
//
//      TBitmap32 & TByteMap transpose routines
//
//------------------------------------------------------------------------------
procedure Transpose32(Src, Dst: TBitmap32); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
procedure Transpose32(Src, Dst: Pointer; SrcWidth, SrcHeight: integer); overload; {$IFDEF USEINLINING} inline; {$ENDIF}

procedure Transpose8(Src, Dst: TByteMap); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
procedure Transpose8(Src, Dst: Pointer; SrcWidth, SrcHeight: integer); overload; {$IFDEF USEINLINING} inline; {$ENDIF}


//------------------------------------------------------------------------------
//
//      Reference functions
//
//------------------------------------------------------------------------------
procedure ReferenceTranspose32(Src, Dst: Pointer; Width, Height: integer);
procedure ReferenceTranspose8(Src, Dst: Pointer; Width, Height: integer);


//------------------------------------------------------------------------------
//
//      Transpose implementations
//
//------------------------------------------------------------------------------
// Generally you will not use these directly. Instead use the Transpose32
// functions.
//------------------------------------------------------------------------------
procedure CacheObliviousTranspose32(Src, Dst: pointer; Width, Height: integer);
procedure CacheObliviousTransposeEx32(Src, Dst: pointer; Width, Height: integer);
procedure CacheObliviousTranspose8(Src, Dst: pointer; Width, Height: integer);
procedure TransposeGudkov32(Src, Dst: Pointer; Width, Height: integer);
{$if (not defined(PUREPASCAL)) and (not defined(OMIT_SSE2))}
procedure SuperDuperTranspose32(Src, Dst: Pointer; W, Height: integer); {$if defined(TARGET_x86) and defined(FPC)}assembler;{$ifend}
{$ifend}


//------------------------------------------------------------------------------
//
//      Bindings
//
//------------------------------------------------------------------------------
var
  _Transpose32: TTranspose32;
  _Transpose8: TTranspose8;

var
  TransposeRegistry: TFunctionRegistry;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation


//------------------------------------------------------------------------------
//
//      TBitmap32 transpose routine
//
//------------------------------------------------------------------------------
procedure Transpose32(Src, Dst: TBitmap32);
begin
  Dst.SetSize(Src.Height, Src.Width, False);
  _Transpose32(Src.Bits, Dst.Bits, Src.Width, Src.Height);
end;

procedure Transpose32(Src, Dst: Pointer; SrcWidth, SrcHeight: integer);
begin
  _Transpose32(Src, Dst, SrcWidth, SrcHeight);
end;

procedure Transpose8(Src, Dst: TByteMap);
begin
  Dst.SetSize(Src.Height, Src.Width, False);
  _Transpose8(Src.Bits, Dst.Bits, Src.Width, Src.Height);
end;

procedure Transpose8(Src, Dst: Pointer; SrcWidth, SrcHeight: integer);
begin
  _Transpose8(Src, Dst, SrcWidth, SrcHeight);
end;


//------------------------------------------------------------------------------
//
//      SuperDuperTranspose32
//
//------------------------------------------------------------------------------
// Based on:
//
// - MatrixTranspose by AW
//   http://masm32.com/board/index.php?topic=6140.msg65145#msg65145
//
// - 4x4 matrix transpose by Siekmanski
//   http://masm32.com/board/index.php?topic=6127.msg65026#msg65026
//
// Ported to Delphi by Anders Melander
//------------------------------------------------------------------------------
{$if (not defined(PUREPASCAL)) and (not defined(OMIT_SSE2))}
procedure SuperDuperTranspose32(Src, Dst: Pointer; W, Height: integer); {$if defined(TARGET_x86) and defined(FPC)}assembler;{$ifend}
// TODO : This has become a mess. Split into separate x86 and x64 implementations.
type
  dword = Cardinal;
  // Parameters (x86):
  //   EAX <- Source
  //   EDX <- Destination
  //   ECX <- Width
  //   Stack[0] <- Height
  //   Preserves: EDI, ESI, EBX
  //
  // Parameters (x64):
  //   RCX <- Source
  //   RDX <- Destination
  //   R8 <- Width
  //   R9 <- Height
  //   Preserves: RDI, RSI, RBX, XMM4, XMM5, XMM6
var
  Source, Destination: Pointer;
{$if defined(TARGET_x86)}
  Width: dword;
{$ifend}
  X4x4Required: dword;
  Y4x4Required: dword;
  remainderX: dword;
  remainderY: dword;
{$if defined(TARGET_x86)}
  destRowSize: dword; // R10
  sourceRowSize: dword; // R11
{$ifend}
  savedDest: Pointer;
{$if defined(TARGET_x64) and defined(FPC)}begin{$ifend}
asm
{$if defined(TARGET_x64)}
{$IFNDEF FPC}
  .PUSHNV RDI
  .PUSHNV RSI
  .PUSHNV RBX
  .SAVENV XMM4
  .SAVENV XMM5
  .SAVENV XMM6
{$ELSE}
  push RDI
  push RSI
  push RBX
{$ENDIF}
{$elseif defined(TARGET_x86)}
  push edi
  push esi
  push ebx
{$else}
{$message fatal 'Unsupported target'}
{$ifend}

{$if defined(TARGET_x64)}
{$elseif defined(TARGET_x86)}
{$ifend}

{$if defined(TARGET_x64)}
  mov Destination, RDX
  mov Source, RCX
{$elseif defined(TARGET_x86)}
  mov Destination, Dst
  mov Source, Src
{$ifend}
{$if defined(TARGET_x86)}
  mov Width, W
{$ifend}

  // How many cols % 4?
  mov eax, W
  mov ebx, 4
  mov edx, 0
  div ebx
  mov X4x4Required, eax
  mov remainderX, edx

  // How many rows %4?
  mov eax, Height
  mov ebx, 4
  mov edx, 0
  div ebx
  mov Y4x4Required, eax
  mov remainderY, edx

  mov eax, Height
  shl eax, 2
{$if defined(TARGET_x86)}
  mov destRowSize, eax
{$elseif defined(TARGET_x64)}
  mov r10, rax
{$ifend}

{$if defined(TARGET_x86)}
  mov eax, Width
{$elseif defined(TARGET_x64)}
  mov eax, W
{$ifend}
  shl eax, 2
{$if defined(TARGET_x86)}
  mov sourceRowSize, eax
{$elseif defined(TARGET_x64)}
  mov r11, rax
{$ifend}

  mov ebx, 0

  @@loop1outer:
  cmp ebx, Y4x4Required // while ebx<Y4x4Required // Height % 4
  jae @@loop1outer_exit

    // find starting point for source
    mov eax, ebx
{$if defined(TARGET_x86)}
    mul sourceRowSize
{$elseif defined(TARGET_x64)}
    mul r11
{$ifend}
    shl eax, 2

{$if defined(TARGET_x86)}
    mov esi, Source
    add esi, eax
    mov ecx, esi // save
{$elseif defined(TARGET_x64)}
    mov rsi, Source
    add rsi, rax
    mov rcx, rsi // save
{$ifend}
    // find starting point for destination
    mov eax, ebx
    shl eax, 4
{$if defined(TARGET_x86)}
    mov edi, Destination
    add edi, eax
    mov savedDest, edi // save
    push ebx
{$elseif defined(TARGET_x64)}
    mov rdi, Destination
    add rdi, rax
    mov savedDest, rdi // save
    push rbx
{$ifend}

    mov ebx, 0

    @@loop1inner:
    cmp ebx, X4x4Required// while ebx<X4x4Required
    jae @@loop1inner_exit

      mov eax, ebx
      shl eax, 4
{$if defined(TARGET_x86)}
      mov esi, ecx
      add esi, eax
      movups xmm0, [esi]
      add esi, sourceRowSize
      movups xmm1, [esi]
      add esi, sourceRowSize
      movups xmm2, [esi]
      add esi, sourceRowSize
      movups xmm3, [esi]
{$elseif defined(TARGET_x64)}
      mov rsi, rcx
      add rsi, rax
      movups xmm0, [rsi]
      add rsi, r11
      movups xmm1, [rsi]
      add rsi, r11
      movups xmm2, [rsi]
      add rsi, r11
      movups xmm3, [rsi]
{$ifend}

      movaps      xmm4,xmm0
      movaps      xmm5,xmm2
      unpcklps    xmm4,xmm1
      unpcklps    xmm5,xmm3
      unpckhps    xmm0,xmm1
      unpckhps    xmm2,xmm3
      movaps      xmm1,xmm4
      movaps      xmm6,xmm0
      movlhps     xmm4,xmm5
      movlhps     xmm6,xmm2
      movhlps     xmm5,xmm1
      movhlps     xmm2,xmm0

{$if defined(TARGET_x86)}
      mov eax, destRowSize
{$elseif defined(TARGET_x64)}
      mov rax, r10
{$ifend}
      shl eax, 2
      mul ebx
{$if defined(TARGET_x86)}
      mov edi, savedDest
      add edi, eax
{$elseif defined(TARGET_x64)}
      mov rdi, savedDest
      add rdi, rax
{$ifend}

{$if defined(TARGET_x86)}
      movups [edi], xmm4
      add edi, destRowSize
      movups [edi], xmm5
      add edi, destRowSize
      movups [edi], xmm6
      add edi, destRowSize
      movups [edi], xmm2
{$elseif defined(TARGET_x64)}
      movups [rdi], xmm4
      add rdi, r10
      movups [rdi], xmm5
      add rdi, r10
      movups [rdi], xmm6
      add rdi, r10
      movups [rdi], xmm2
{$ifend}

      inc ebx

      jmp @@loop1inner
    @@loop1inner_exit:
{$if defined(TARGET_x86)}
    pop ebx
{$elseif defined(TARGET_x64)}
    pop rbx
{$ifend}

    inc ebx

    jmp @@loop1outer
  @@loop1outer_exit:

  // deal with Height not multiple of 4
  cmp remainderX, 1 // .if remainderX >=1
  jb @@no_extra_x
    mov eax, X4x4Required
    shl eax, 4
{$if defined(TARGET_x86)}
    mov esi, Source
    add esi, eax
{$elseif defined(TARGET_x64)}
    mov rsi, Source
    add rsi, rax
{$ifend}

    mov eax, X4x4Required
    shl eax, 2
{$if defined(TARGET_x86)}
    mul destRowSize
    mov edi, Destination
    add edi, eax
{$elseif defined(TARGET_x64)}
    mul r10
    mov rdi, Destination
    add rdi, rax
{$ifend}

    mov edx, 0

    @@extra_x:
    cmp edx, remainderX // while edx < remainderX
    jae @@extra_x_exit

      mov ecx, 0
      mov eax, 0

      @@extra_x_y:
      cmp ecx, Height // while ecx < Height
      jae @@extra_x_y_exit

{$if defined(TARGET_x86)}
        mov ebx, dword ptr [esi+eax]
        mov dword ptr [edi+4*ecx], ebx
{$elseif defined(TARGET_x64)}
        mov ebx, dword ptr [rsi+rax]
        mov dword ptr [rdi+4*rcx], ebx
{$ifend}
{$if defined(TARGET_x86)}
        add eax, sourceRowSize
{$elseif defined(TARGET_x64)}
        add rax, r11
{$ifend}
        inc ecx

        jmp @@extra_x_y
      @@extra_x_y_exit:

{$if defined(TARGET_x86)}
      add esi, 4
      add edi, destRowSize
{$elseif defined(TARGET_x64)}
      add rsi, 4
      add rdi, r10
{$ifend}
      inc edx

      jmp @@extra_x
    @@extra_x_exit:

  @@no_extra_x:

  // deal with columns not multiple of 4
  cmp remainderY, 1 // if remainderY >=1
  jb @@no_extra_y

    mov eax, Y4x4Required
    shl eax, 2
{$if defined(TARGET_x86)}
    mul sourceRowSize
{$elseif defined(TARGET_x64)}
    mul r11
{$ifend}
{$if defined(TARGET_x86)}
    mov esi, Source
    add esi, eax
{$elseif defined(TARGET_x64)}
    mov rsi, Source
    add rsi, rax
{$ifend}

    mov eax, Y4x4Required
    shl eax, 4
{$if defined(TARGET_x86)}
    mov edi, Destination
    add edi, eax
{$elseif defined(TARGET_x64)}
    mov rdi, Destination
    add rdi, rax
{$ifend}

    mov edx,0

    @@extra_y:
    cmp edx, remainderY // while edx < remainderY
    jae @@extra_y_exit

      mov ecx, 0
      mov eax, 0

      @@extra_y_x:
{$if defined(TARGET_x86)}
      cmp ecx, Width // while ecx < Width
{$elseif defined(TARGET_x64)}
      cmp ecx, W // while ecx < Width
{$ifend}
      jae @@extra_y_x_exit

{$if defined(TARGET_x86)}
        mov ebx, dword ptr [esi+4*ecx]
        mov dword ptr [edi+eax], ebx
{$elseif defined(TARGET_x64)}
        mov ebx, dword ptr [rsi+4*rcx]
        mov dword ptr [rdi+rax], ebx
{$ifend}
{$if defined(TARGET_x86)}
        add eax, destRowSize
{$elseif defined(TARGET_x64)}
        add rax, r10
{$ifend}
        inc ecx

        jmp @@extra_y_x
      @@extra_y_x_exit:

{$if defined(TARGET_x86)}
      add esi, sourceRowSize
      add edi, 4
{$elseif defined(TARGET_x64)}
      add rsi, r11
      add rdi, 4
{$ifend}
      inc edx

      jmp @@extra_y
    @@extra_y_exit:

  @@no_extra_y:

{$if defined(TARGET_x64)}
{$IFDEF FPC}
  pop RDI
  pop RSI
  pop RBX
{$ENDIF}
{$elseif defined(TARGET_x86)}
  pop ebx
  pop esi
  pop edi
{$ifend}

{$if defined(TARGET_x64) and defined(FPC)}
end['XMM4', 'XMM5', 'XMM6'];
{$ifend}
end;

{$ifend}


//------------------------------------------------------------------------------
//
//      ReferenceTranspose32 / ReferenceTranspose8
//
//------------------------------------------------------------------------------
// Simple, no-nonsense transpose
//------------------------------------------------------------------------------
procedure ReferenceTranspose8(Src, Dst: pointer; Width, Height: integer);
var
  y, x: integer;
  pSrc: PByte;
begin
  pSrc := PByte(Src);
  for y := 0 to Height - 1 do
  begin
    for x := 0 to Width - 1 do
    begin
      (PByte(Dst) + x * Height + y)^ := pSrc^;
      Inc(pSrc);
    end;
  end;
end;

procedure ReferenceTranspose32(Src, Dst: pointer; Width, Height: integer);

  procedure CopyRow(Src, Dst: PColor32);
  var
    x: Integer;
  begin
    for x := 0 to Width-1 do
    begin
      Dst^ := Src^;
      Inc(Src);
      Inc(Dst, Height);
    end;
  end;

var
  y: integer;
begin
  for y := 0 to Height-1 do
  begin
    CopyRow(Src, Dst);
    Inc(PColor32(Src), Width);
    Inc(PColor32(Dst));
  end;
end;


//------------------------------------------------------------------------------
//
//      TransposeGudkov32
//
//------------------------------------------------------------------------------
// High-performance matrix transposition for 32-bit pixel data based on Andrei
// Gudkov's transpose optimization techniques (https://gudok.xyz/transpose/).
//
// Features:
// 1. 2D L1d block decomposition (32x32 pixel blocks) to bound working set size
//    within L1d cache.
// 2. Local output buffering (32x32 TColor32 buffer on stack) to eliminate
//    store-buffer / Request-For-Ownership (RFO) stalls on strided destination writes.
// 3. Software prefetching of source rows of the next 32x32 block in row-major
//    block order.
// 4. Fast 4x4 sub-block vector/scalar transpose kernels for full 32x32 blocks.
// 5. Handles arbitrary bitmap dimensions (including partial edge blocks) and
//    unaligned pointers.
//------------------------------------------------------------------------------

{$POINTERMATH ON}

type
  TGudkovTransposeBlock = procedure(pSrc: PColor32; SrcStrideBytes: Integer; pBuf: PColor32; pNextSrc: PColor32; HasNextBlock: LongBool);

var
  _GudkovTransposeBlock: TGudkovTransposeBlock = nil;

procedure GudkovTransposeBlock_Pascal(pSrc: PColor32; SrcStrideBytes: Integer; pBuf: PColor32; Unused_pNextSrc: PColor32; Unused_HasNextBlock: LongBool);
var
  br, bc: Integer;
  r0, c0: Integer;
  p0, p1, p2, p3: PColor32;
  a0, a1, a2, a3: TColor32;
  b0, b1, b2, b3: TColor32;
  c0_val, c1_val, c2_val, c3_val: TColor32;
  d0, d1, d2, d3: TColor32;
  dst0, dst1, dst2, dst3: PColor32;
begin
  for br := 0 to 7 do
  begin
    r0 := br * 4;
    for bc := 0 to 7 do
    begin
      c0 := bc * 4;

      p0 := PColor32(PByte(pSrc) + (r0 + 0) * SrcStrideBytes + c0 * SizeOf(TColor32));
      p1 := PColor32(PByte(pSrc) + (r0 + 1) * SrcStrideBytes + c0 * SizeOf(TColor32));
      p2 := PColor32(PByte(pSrc) + (r0 + 2) * SrcStrideBytes + c0 * SizeOf(TColor32));
      p3 := PColor32(PByte(pSrc) + (r0 + 3) * SrcStrideBytes + c0 * SizeOf(TColor32));

      a0 := p0[0]; a1 := p0[1]; a2 := p0[2]; a3 := p0[3];
      b0 := p1[0]; b1 := p1[1]; b2 := p1[2]; b3 := p1[3];
      c0_val := p2[0]; c1_val := p2[1]; c2_val := p2[2]; c3_val := p2[3];
      d0 := p3[0]; d1 := p3[1]; d2 := p3[2]; d3 := p3[3];

      dst0 := PColor32(PByte(pBuf) + (c0 + 0) * (32 * SizeOf(TColor32)) + r0 * SizeOf(TColor32));
      dst1 := PColor32(PByte(pBuf) + (c0 + 1) * (32 * SizeOf(TColor32)) + r0 * SizeOf(TColor32));
      dst2 := PColor32(PByte(pBuf) + (c0 + 2) * (32 * SizeOf(TColor32)) + r0 * SizeOf(TColor32));
      dst3 := PColor32(PByte(pBuf) + (c0 + 3) * (32 * SizeOf(TColor32)) + r0 * SizeOf(TColor32));

      dst0[0] := a0; dst0[1] := b0; dst0[2] := c0_val; dst0[3] := d0;
      dst1[0] := a1; dst1[1] := b1; dst1[2] := c1_val; dst1[3] := d1;
      dst2[0] := a2; dst2[1] := b2; dst2[2] := c2_val; dst2[3] := d2;
      dst3[0] := a3; dst3[1] := b3; dst3[2] := c3_val; dst3[3] := d3;
    end;
  end;
end;

{$if (not defined(PUREPASCAL)) and (not defined(OMIT_SSE2))}

{$if defined(TARGET_x64)}
procedure GudkovTransposeBlock_SSE2_x64(pSrc: PColor32; SrcStrideBytes: Integer; pBuf: PColor32; pNextSrc: PColor32; HasNextBlock: LongBool);
{$if defined(FPC)}begin{$ifend}
asm
{$if not defined(FPC)}
  .SAVENV XMM4
  .SAVENV XMM5

  .PUSHNV RBX
  .PUSHNV RSI
  .PUSHNV RDI
  .PUSHNV R12
{$ifend}

  movsxd  rdx, edx                    // Ensure RDX is 64-bit stride

  xor     r10, r10                    // r10 = br (0 to 28 step 4)

@RowLoop64:
  test    r9, r9
  jz      @NoPrefetch64
  mov     rax, r10
  imul    rax, rdx
  add     rax, r9
  prefetchnta [rax]
@NoPrefetch64:

  mov     rax, r10
  imul    rax, rdx
  add     rax, rcx                    // rax = r0_ptr (pSrc + r0 * SrcStrideBytes)

  mov     rsi, rax
  add     rax, rdx
  mov     rdi, rax
  add     rax, rdx
  mov     rbx, rax
  add     rax, rdx
  mov     r12, rax                    // r12 = r3_ptr

  xor     r11, r11                    // r11 = bc (0 to 28 step 4)

@ColLoop64:
  movups  xmm0, [rsi + r11 * 4]
  movups  xmm1, [rdi + r11 * 4]
  movups  xmm2, [rbx + r11 * 4]
  movups  xmm3, [r12 + r11 * 4]

  movaps   xmm4, xmm0
  movaps   xmm5, xmm2
  unpcklps xmm4, xmm1
  unpcklps xmm5, xmm3
  unpckhps xmm0, xmm1
  unpckhps xmm2, xmm3
  movaps   xmm1, xmm4
  movaps   xmm3, xmm0
  movlhps  xmm4, xmm5
  movlhps  xmm3, xmm2
  movhlps  xmm5, xmm1
  movhlps  xmm2, xmm0

  // Calculate pBuf row address for c0: rax = pBuf + r11 * 128 + r10 * 4
  mov     rax, r11
  shl     rax, 7
  add     rax, r8
  lea     rax, [rax + r10 * 4]

  movups  [rax],       xmm4
  movups  [rax + 128], xmm5
  movups  [rax + 256], xmm3
  movups  [rax + 384], xmm2

  add     r11, 4
  cmp     r11, 32
  jl      @ColLoop64

  add     r10, 4
  cmp     r10, 32
  jl      @RowLoop64

{$if defined(FPC)}
end['XMM4', 'XMM5', 'XMM5', 'RBX', 'RSI', 'RDI', 'R12'];
{$ifend}
end;

{$elseif defined(TARGET_x86)}

procedure GudkovTransposeBlock_SSE2_x86(pSrc: PColor32; SrcStrideBytes: Integer; pBuf: PColor32; pNextSrc: PColor32; HasNextBlock: LongBool);
var
  br, bc: Integer;
  r0_val, c0_val: Integer;
  p0, p1, p2, p3: PColor32;
  d0, d1, d2, d3: PColor32;
  pNextRow: PColor32;
begin
  for br := 0 to 7 do
  begin
    r0_val := br * 4;

    if HasNextBlock and (pNextSrc <> nil) then
    begin
      pNextRow := PColor32(PByte(pNextSrc) + r0_val * SrcStrideBytes);
      asm
        mov eax, pNextRow
        prefetchnta [eax]
      end;
    end;

    for bc := 0 to 7 do
    begin
      c0_val := bc * 4;

      p0 := PColor32(PByte(pSrc) + (r0_val + 0) * SrcStrideBytes + c0_val * SizeOf(TColor32));
      p1 := PColor32(PByte(pSrc) + (r0_val + 1) * SrcStrideBytes + c0_val * SizeOf(TColor32));
      p2 := PColor32(PByte(pSrc) + (r0_val + 2) * SrcStrideBytes + c0_val * SizeOf(TColor32));
      p3 := PColor32(PByte(pSrc) + (r0_val + 3) * SrcStrideBytes + c0_val * SizeOf(TColor32));

      d0 := PColor32(PByte(pBuf) + (c0_val + 0) * (32 * SizeOf(TColor32)) + r0_val * SizeOf(TColor32));
      d1 := PColor32(PByte(pBuf) + (c0_val + 1) * (32 * SizeOf(TColor32)) + r0_val * SizeOf(TColor32));
      d2 := PColor32(PByte(pBuf) + (c0_val + 2) * (32 * SizeOf(TColor32)) + r0_val * SizeOf(TColor32));
      d3 := PColor32(PByte(pBuf) + (c0_val + 3) * (32 * SizeOf(TColor32)) + r0_val * SizeOf(TColor32));

      asm
        mov eax, p0
        movups xmm0, [eax]
        mov eax, p1
        movups xmm1, [eax]
        mov eax, p2
        movups xmm2, [eax]
        mov eax, p3
        movups xmm3, [eax]

        movaps   xmm4, xmm0
        movaps   xmm5, xmm2
        unpcklps xmm4, xmm1
        unpcklps xmm5, xmm3
        unpckhps xmm0, xmm1
        unpckhps xmm2, xmm3
        movaps   xmm1, xmm4
        movaps   xmm3, xmm0
        movlhps  xmm4, xmm5
        movlhps  xmm3, xmm2
        movhlps  xmm5, xmm1
        movhlps  xmm2, xmm0

        mov eax, d0
        movups [eax], xmm4
        mov eax, d1
        movups [eax], xmm5
        mov eax, d2
        movups [eax], xmm3
        mov eax, d3
        movups [eax], xmm2
      end;
    end;
  end;
end;
{$ifEnd}
{$ifEnd}

procedure TransposeGudkov32(Src, Dst: Pointer; Width, Height: integer);
const
  BlockSize = 32;
var
  SrcStrideBytes, DstStrideBytes: Integer;
  NumRowBlocks, NumColBlocks: Integer;
  rb, cb, NextRB, NextCB: Integer;
  SrcY, SrcX, bh, bw, r, c: Integer;
  pSrcBlock, pNextSrcBlock, pSrcRow, pDstRow: PColor32;
  HasNextBlock: Boolean;
  LocalBuf: array[0..BlockSize * BlockSize - 1] of TColor32;
begin
  if (Width <= 0) or (Height <= 0) or (Src = nil) or (Dst = nil) then
    Exit;

  SrcStrideBytes := Width * SizeOf(TColor32);
  DstStrideBytes := Height * SizeOf(TColor32);

  NumRowBlocks := (Height + BlockSize - 1) div BlockSize;
  NumColBlocks := (Width + BlockSize - 1) div BlockSize;

  for rb := 0 to NumRowBlocks - 1 do
  begin
    SrcY := rb * BlockSize;
    bh := Height - SrcY;
    if bh > BlockSize then
      bh := BlockSize;

    for cb := 0 to NumColBlocks - 1 do
    begin
      SrcX := cb * BlockSize;
      bw := Width - SrcX;
      if bw > BlockSize then
        bw := BlockSize;

      pSrcBlock := PColor32(PByte(Src) + SrcY * SrcStrideBytes + SrcX * SizeOf(TColor32));

      // Calculate next block origin for software prefetching
      NextCB := cb + 1;
      NextRB := rb;
      if NextCB >= NumColBlocks then
      begin
        NextCB := 0;
        Inc(NextRB);
      end;

      HasNextBlock := NextRB < NumRowBlocks;
      if HasNextBlock then
        pNextSrcBlock := PColor32(PByte(Src) + (NextRB * BlockSize) * SrcStrideBytes + (NextCB * BlockSize) * SizeOf(TColor32))
      else
        pNextSrcBlock := nil;

      // Transpose source block into LocalBuf
      if (bh = BlockSize) and (bw = BlockSize) then
        _GudkovTransposeBlock(PColor32(pSrcBlock), SrcStrideBytes, @LocalBuf[0], PColor32(pNextSrcBlock), HasNextBlock)
      else
      begin
        // Partial block boundary transposition
        pSrcRow := pSrcBlock;
        for r := 0 to bh - 1 do
        begin
          for c := 0 to bw - 1 do
            LocalBuf[c * BlockSize + r] := pSrcRow[c];
          pSrcRow := PColor32(PByte(pSrcRow) + SrcStrideBytes);
        end;
      end;

      // Copy transposed rows from LocalBuf to Dst
      for c := 0 to bw - 1 do
      begin
        pDstRow := PColor32(PByte(Dst) + (SrcX + c) * DstStrideBytes + SrcY * SizeOf(TColor32));
        MoveLongword(LocalBuf[c * BlockSize], pDstRow^, bh);
      end;
    end;
  end;
end;

//------------------------------------------------------------------------------
//
//      CacheObliviousTranspose32
//
//------------------------------------------------------------------------------
// Recursive implementation of the cache oblivious transpose algorithm.
//------------------------------------------------------------------------------
// References:
//
// - Harald Prokop
//   Master Thesis, MIT, June 1999
//   "Cache-Oblivious Algorithms"
//
//------------------------------------------------------------------------------
const
  CacheObliviousBlockSize = 32;

procedure CacheObliviousTranspose32(Src, Dst: pointer; Width, Height: integer);

  procedure Recurse(Col, Row, ColCount, RowCount: integer);
  var
    y, x: integer;
    Split: integer;
  begin
    if (RowCount <= CacheObliviousBlockSize) and (ColCount <= CacheObliviousBlockSize) then
    begin
      // Transpose block
      for y := Row to Row+RowCount-1 do
        for x := Col to Col+ColCount-1 do
          // Dst[y, x] := Src[x, y]
          PColor32Array(Dst)[y + x * Height] := PColor32Array(Src)[x + y * Width];
    end else
    // Subdivide the longer side
    if (RowCount >= ColCount) then
    begin // Split vertically
      Split := RowCount div 2;
      Recurse(Col, Row, ColCount, Split);

      Inc(Row, Split);
      Dec(RowCount, Split);
      Recurse(Col, Row, ColCount, RowCount);
    end else
    begin // Split horizontally
      Split := ColCount div 2;
      Recurse(Col, Row, Split, RowCount);

      Inc(Col, Split);
      Dec(ColCount, Split);
      Recurse(Col, Row, ColCount, RowCount);
    end;
  end;

begin
  Recurse(0, 0, Width, Height);
end;

//------------------------------------------------------------------------------
// CacheObliviousTransposeEx32 internally transposes to a temporary block buffer
// which is small enough to be cached by the CPU, and then copies from that
// buffer to the destination.
//------------------------------------------------------------------------------
{$ifdef USE_GLOBALBUFFER}
var
  CacheObliviousTransposeBuffer: pointer;
{$endif USE_GLOBALBUFFER}

procedure CacheObliviousTransposeEx32(Src, Dst: pointer; Width, Height: integer);
var
  BlockBuffer: pointer;

  procedure Recurse(Src, Dst: PColor32; X, Y: integer; ColCount, RowCount: Integer);
  var
    Split: Integer;
    BlockX, BlockY: integer;
    p: PColor32;
  begin
    if (ColCount <= CacheObliviousBlockSize) and (RowCount <= CacheObliviousBlockSize) then
    begin
      // Transpose to block buffer
      for BlockY := 0 to RowCount-1 do
        for BlockX := 0 to ColCount-1 do
          // Dst[y, x] := Src[x, y]
          PColor32Array(BlockBuffer)[BlockY + BlockX * CacheObliviousBlockSize] := PColor32Array(Src)[BlockX + BlockY * Width];

      // Copy from block buffer
      p := BlockBuffer;
{$ifdef USE_MOVE}
      RowCount := RowCount * SizeOf(TColor32); // Count is now in bytes
{$endif USE_MOVE}
      for BlockY := 0 to ColCount-1 do
      begin
{$ifdef USE_MOVE}
        Move(p^, Dst^, RowCount);
{$else  USE_MOVE}
        MoveLongword(p^, Dst^, RowCount);
{$endif USE_MOVE}
        Inc(p, CacheObliviousBlockSize);
        Inc(Dst, Height);
      end;
    end else
    // Subdivide the longer side
    if (RowCount >= ColCount) then
    begin // Split vertically
      Split := RowCount div 2;
      Recurse(Src, Dst, X, Y, ColCount, Split);

      Inc(Src, Split*Width);
      Inc(Dst, Split);
      Inc(Y, Split);
      Dec(RowCount, Split);

      Recurse(Src, Dst, X, Y, ColCount, RowCount);
    end else
    begin // Split horizontally
      Split := ColCount div 2;
      Recurse(Src, Dst, X, Y, Split, RowCount);

      Inc(Src, Split);
      Inc(Dst, Split*Height);
      Inc(X, Split);
      Dec(ColCount, Split);

      Recurse(Src, Dst, X, Y, ColCount, RowCount);
    end;
  end;

{$ifdef USE_GLOBALBUFFER}
var
  LocalBuffer: pointer;
{$endif USE_GLOBALBUFFER}
begin
{$ifdef USE_GLOBALBUFFER}
{$ifndef FPC}
  BlockBuffer := TInterlocked.Exchange(CacheObliviousTransposeBuffer, nil);
{$else}
  BlockBuffer := InterlockedExchange(CacheObliviousTransposeBuffer, nil);
{$endif}
  if (BlockBuffer = nil) then
  begin
    GetMem(LocalBuffer, CacheObliviousBlockSize*CacheObliviousBlockSize*SizeOf(TColor32));
    BlockBuffer := LocalBuffer;
  end else
    LocalBuffer := nil;
{$else USE_GLOBALBUFFER}
  GetMem(BlockBuffer, CacheObliviousBlockSize*CacheObliviousBlockSize*SizeOf(TColor32));
{$endif USE_GLOBALBUFFER}

  Recurse(Src, Dst, 0, 0, Width, Height);

{$ifdef USE_GLOBALBUFFER}
  if (LocalBuffer <> nil) then
    FreeMem(LocalBuffer)
  else
    CacheObliviousTransposeBuffer := BlockBuffer;
{$else USE_GLOBALBUFFER}
  FreeMem(BlockBuffer);
{$endif USE_GLOBALBUFFER}
end;

//------------------------------------------------------------------------------
// CacheObliviousTranspose8 performs cache-friendly 8-bit byte map matrix transposition
// using recursive block subdivision.
//------------------------------------------------------------------------------
procedure CacheObliviousTranspose8(Src, Dst: pointer; Width, Height: integer);
{$IFOPT R+}{$DEFINE R_WAS_ON}{$R-}{$ENDIF}

  procedure Recurse(Col, Row, ColCount, RowCount: integer);
  var
    y, x: integer;
    Split: integer;
  begin
    if (RowCount <= CacheObliviousBlockSize) and (ColCount <= CacheObliviousBlockSize) then
    begin
      // Transpose block
      for y := Row to Row + RowCount - 1 do
        for x := Col to Col + ColCount - 1 do
          PByteArray(Dst)[y + x * Height] := PByteArray(Src)[x + y * Width];
    end
    else
    if (RowCount >= ColCount) then
    begin // Split vertically
      Split := RowCount div 2;
      Recurse(Col, Row, ColCount, Split);

      Inc(Row, Split);
      Dec(RowCount, Split);
      Recurse(Col, Row, ColCount, RowCount);
    end
    else
    begin // Split horizontally
      Split := ColCount div 2;
      Recurse(Col, Row, Split, RowCount);

      Inc(Col, Split);
      Dec(ColCount, Split);
      Recurse(Col, Row, ColCount, RowCount);
    end;
  end;

begin
  if (Width <= 0) or (Height <= 0) or (Src = nil) or (Dst = nil) then
    Exit;
  Recurse(0, 0, Width, Height);
end;
{$IFDEF R_WAS_ON}{$R+}{$UNDEF R_WAS_ON}{$ENDIF}


//------------------------------------------------------------------------------
//
//      Binding profiler benchmarks
//
//------------------------------------------------------------------------------
{$if defined(BINDING_PROFILING)}
const
  // Non-power-of-two dimensions avoid pathological cache-set aliasing while
  // exercising both inner SIMD blocks and edge tails.
  BENCHMARK_TRANSPOSE32_WIDTH = 300;
  BENCHMARK_TRANSPOSE32_HEIGHT = 200;
  BENCHMARK_TRANSPOSE8_WIDTH = 500;
  BENCHMARK_TRANSPOSE8_HEIGHT = 400;
  BENCHMARK_GUDKOV_BLOCKS = 8; // 8x8 grid of 32x32 blocks = 256x256 image

var
  BenchmarkSink32: TColor32;
  BenchmarkSink8: Byte;

//------------------------------------------------------------------------------
// TTranspose32
// Used by: _Transpose32
//------------------------------------------------------------------------------
procedure Benchmark_Transpose32(const Profiler: IBindingProfiler);
const
  Count = BENCHMARK_TRANSPOSE32_WIDTH * BENCHMARK_TRANSPOSE32_HEIGHT;
var
  Src, Dst: PColor32;
  RawProc: Pointer;
  Proc: TTranspose32;
  i, Iter, Iterations: Integer;
begin
  GetMem(Src, Count * SizeOf(TColor32));
  GetMem(Dst, Count * SizeOf(TColor32));
  try
    for i := 0 to Count - 1 do
      Src[i] := Cardinal(i) * $01010101;
    FillChar(Dst^, Count * SizeOf(TColor32), 0);

    while Profiler.Next(RawProc, Iterations) do
    begin
      Proc := TTranspose32(RawProc);
      for Iter := 1 to Iterations do
        Proc(Src, Dst, BENCHMARK_TRANSPOSE32_WIDTH, BENCHMARK_TRANSPOSE32_HEIGHT);
    end;
    BenchmarkSink32 := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(Src);
  end;
end;

//------------------------------------------------------------------------------
// TTranspose8
// Used by: _Transpose8
//------------------------------------------------------------------------------
procedure Benchmark_Transpose8(const Profiler: IBindingProfiler);
const
  Count = BENCHMARK_TRANSPOSE8_WIDTH * BENCHMARK_TRANSPOSE8_HEIGHT;
var
  Src, Dst: PByte;
  RawProc: Pointer;
  Proc: TTranspose8;
  i, Iter, Iterations: Integer;
begin
  GetMem(Src, Count);
  GetMem(Dst, Count);
  try
    for i := 0 to Count - 1 do
      Src[i] := Byte(i);
    FillChar(Dst^, Count, 0);

    while Profiler.Next(RawProc, Iterations) do
    begin
      Proc := TTranspose8(RawProc);
      for Iter := 1 to Iterations do
        Proc(Src, Dst, BENCHMARK_TRANSPOSE8_WIDTH, BENCHMARK_TRANSPOSE8_HEIGHT);
    end;
    BenchmarkSink8 := Dst[0];
  finally
    FreeMem(Dst);
    FreeMem(Src);
  end;
end;

//------------------------------------------------------------------------------
// TGudkovTransposeBlock (32x32 block transpose)
// Used by: _GudkovTransposeBlock
//------------------------------------------------------------------------------
procedure Benchmark_GudkovTransposeBlock(const Profiler: IBindingProfiler);
const
  ImgDim = BENCHMARK_GUDKOV_BLOCKS * 32;
  ImgCount = ImgDim * ImgDim;
  SrcStrideBytes = ImgDim * SizeOf(TColor32);
var
  Src, RawBuf, AlignedBuf: PColor32;
  pBlock, pNext: PColor32;
  RawProc: Pointer;
  Proc: TGudkovTransposeBlock;
  i, by, bx, Iter, Iterations: Integer;
  HasNext: LongBool;
begin
  GetMem(Src, ImgCount * SizeOf(TColor32));
  GetMem(RawBuf, 32 * 32 * SizeOf(TColor32) + 16);
  try
    AlignedBuf := PColor32((NativeUInt(RawBuf) + 15) and (not NativeUInt(15)));
    for i := 0 to ImgCount - 1 do
      Src[i] := Cardinal(i) * $01010101;

    while Profiler.Next(RawProc, Iterations) do
    begin
      Proc := TGudkovTransposeBlock(RawProc);
      for Iter := 1 to Iterations do
        for by := 0 to BENCHMARK_GUDKOV_BLOCKS - 1 do
          for bx := 0 to BENCHMARK_GUDKOV_BLOCKS - 1 do
          begin
            pBlock := PColor32(PByte(Src) + (by * 32) * SrcStrideBytes + (bx * 32) * SizeOf(TColor32));
            HasNext := (bx < BENCHMARK_GUDKOV_BLOCKS - 1);
            if HasNext then
              pNext := PColor32(PByte(pBlock) + 32 * SizeOf(TColor32))
            else
              pNext := nil;
            Proc(pBlock, SrcStrideBytes, AlignedBuf, pNext, HasNext);
          end;
    end;
    BenchmarkSink32 := AlignedBuf[0];
  finally
    FreeMem(RawBuf);
    FreeMem(Src);
  end;
end;

procedure RegisterBenchmarks;
begin
  TransposeRegistry[@@_GudkovTransposeBlock].RegisterBenchmark(Benchmark_GudkovTransposeBlock);
  TransposeRegistry[@@_Transpose32].RegisterBenchmark(Benchmark_Transpose32);
  TransposeRegistry[@@_Transpose8].RegisterBenchmark(Benchmark_Transpose8);
end;
{$ifend}


//------------------------------------------------------------------------------
//
//      Bindings
//
//------------------------------------------------------------------------------
procedure RegisterBindings;
begin
  TransposeRegistry := NewRegistry('GR32.Transpose');

  // Register _GudkovTransposeBlock before _Transpose32 so ProfileAll profiles
  // the block kernel before TransposeGudkov32 invokes it.
  TransposeRegistry.RegisterBinding(@@_GudkovTransposeBlock, '_GudkovTransposeBlock');
  TransposeRegistry.RegisterBinding(@@_Transpose32, '_Transpose32');
  TransposeRegistry.RegisterBinding(@@_Transpose8, '_Transpose8');

{$if defined(BINDING_PROFILING)}
  RegisterBenchmarks;
{$ifend}

  TransposeRegistry[@@_Transpose32].Add(@ReferenceTranspose32,          [isReference]).Name := 'ReferenceTranspose32';
  TransposeRegistry[@@_Transpose32].Add(@CacheObliviousTranspose32,     [isPascal],     -16).Name := 'CacheObliviousTranspose32';
  TransposeRegistry[@@_Transpose32].Add(@CacheObliviousTransposeEx32,   [isPascal],     -32).Name := 'CacheObliviousTransposeEx32';
  TransposeRegistry[@@_Transpose32].Add(@TransposeGudkov32,             [isPascal, isSSE2, isSSE41], -64).Name := 'TransposeGudkov32';

  TransposeRegistry[@@_Transpose8].Add(@ReferenceTranspose8,           [isReference]).Name := 'ReferenceTranspose8';
  TransposeRegistry[@@_Transpose8].Add(@CacheObliviousTranspose8,        [isPascal],     -32).Name := 'CacheObliviousTranspose8';

{$if (not defined(PUREPASCAL)) and (not defined(OMIT_SSE2))}
  // TODO : SuperDuperTranspose32 has been profiled to be on average 3 times slower
  // than CacheObliviousTransposeEx32 in the Gaussian blur benchmark.
  // It's still vastly faster in most real-world situations so we give it priority.
  TransposeRegistry[@@_Transpose32].Add(@SuperDuperTranspose32,         [isSSE2],       -48).Name := 'SuperDuperTranspose32';
{$ifend}

  TransposeRegistry[@@_GudkovTransposeBlock].Add(@GudkovTransposeBlock_Pascal, [isPascal], -16).Name := 'GudkovTransposeBlock_Pascal';
{$if (not defined(PUREPASCAL)) and (not defined(OMIT_SSE2))}
{$if defined(TARGET_x64)}
  TransposeRegistry[@@_GudkovTransposeBlock].Add(@GudkovTransposeBlock_SSE2_x64, [isSSE41], -32).Name := 'GudkovTransposeBlock_SSE2_x64';
{$elseif defined(TARGET_x86)}
  TransposeRegistry[@@_GudkovTransposeBlock].Add(@GudkovTransposeBlock_SSE2_x86, [isSSE2], -32).Name := 'GudkovTransposeBlock_SSE2_x86';
{$ifend}
{$ifend}

  TransposeRegistry.RebindAll;
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

initialization
{$ifdef USE_GLOBALBUFFER}
  GetMem(CacheObliviousTransposeBuffer, CacheObliviousBlockSize*CacheObliviousBlockSize*SizeOf(TColor32));
{$endif USE_GLOBALBUFFER}
  RegisterBindings;
finalization
{$ifdef USE_GLOBALBUFFER}
  FreeMem(CacheObliviousTransposeBuffer);
{$endif USE_GLOBALBUFFER}
end.
