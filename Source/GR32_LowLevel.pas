unit GR32_LowLevel;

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

{$IFDEF PUREPASCAL}
  {$DEFINE USENATIVECODE}
  {$DEFINE USEMOVE}
{$ENDIF}
{$IFDEF USEINLINING}
  {$DEFINE USENATIVECODE}
{$ENDIF}

// Define WRAP_USEFLOATMOD to have Wrap(Single, Single) forward to FloatMod().
// If WRAP_USEFLOATMOD is not defined then an iterative algorithm is used which is
// very ineffective when the value is much out of bounds.
{$define WRAP_USEFLOATMOD}

uses
{$if defined(FRAMEWORK_FMX)}
  FMX.Graphics,
{$elseif defined(FRAMEWORK_VCL)}
  VCL.Graphics,
{$else}
  Graphics,
{$ifend}
  System.UITypes,
  Math,
  GR32,
  GR32_Math,
  GR32_Bindings;


//------------------------------------------------------------------------------
//
//      FillLongword: An analogue of FillChar for 32 bit values
//
//------------------------------------------------------------------------------
var FillLongword: procedure(var X; Count: Cardinal; Value: Longword);

procedure FillWord(var X; Count: Cardinal; Value: Longword);


//------------------------------------------------------------------------------
//
//      MoveLongword: An analogue of Move optimized for 32 bit values
//      MoveWord: An analogue of Move optimized for 16 bit values
//
//------------------------------------------------------------------------------
{$IFDEF USEMOVE}
procedure MoveLongword(const Source; var Dest; Count: Integer); {$IFDEF USEINLINING} inline; {$ENDIF}
{$ELSE}
procedure MoveLongword(const Source; var Dest; Count: Integer);
{$ENDIF}
procedure MoveWord(const Source; var Dest; Count: Integer);


//------------------------------------------------------------------------------
//
//      StackAlloc: Allocates a 'small' block of memory on the stack
//
//------------------------------------------------------------------------------
{$IFDEF USESTACKALLOC}
function StackAlloc(Size: Integer): Pointer; register;

// Pops memory allocated by StackAlloc
procedure StackFree(P: Pointer); register;
{$ENDIF}


//------------------------------------------------------------------------------
//
//      Swap: Exchange values
//
//------------------------------------------------------------------------------
// Exchange two 32-bit values (except Swap(pointer, pointer))
procedure Swap(var A, B: Pointer); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
procedure Swap(var A, B: Integer); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
procedure Swap(var A, B: TFixed); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
procedure Swap(var A, B: TColor32); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
procedure Swap32(var A, B); overload; {$IFDEF USEINLINING} inline; {$ENDIF}

// Convert little-endian <-> big-endian
function Swap16(Value: Word): Word; {$IFDEF USENATIVECODE} inline; {$ENDIF}
function Swap32(Value: Cardinal): Cardinal; overload; {$IFDEF PUREPASCAL} inline; {$ENDIF}
function Swap64(Value: Int64): Int64; {$IFDEF USEINLINING} inline; {$ENDIF}

// Exchange A <-> B only if B < A
procedure TestSwap(var A, B: Integer); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
procedure TestSwap(var A, B: TFixed); overload; {$IFDEF USEINLINING} inline; {$ENDIF}

// Exchange A <-> B only if B < A then restrict both to [0..Size-1] range.
// Returns true if resulting range has common points with [0..Size-1] range.
function TestClip(var A, B: Integer; const Size: Integer): Boolean; overload;
function TestClip(var A, B: Integer; const Start, Stop: Integer): Boolean; overload;


//------------------------------------------------------------------------------
//
//      Min/Max: Returns min./max. value of A, B and C
//
//------------------------------------------------------------------------------
function Min(const A, B, C: Integer): Integer; overload; {$IFDEF USENATIVECODE} inline; {$ENDIF}
function Max(const A, B, C: Integer): Integer; overload; {$IFDEF USENATIVECODE} inline; {$ENDIF}


//------------------------------------------------------------------------------
//
//      Constrain, Clamp: Constrain value to range
//
//------------------------------------------------------------------------------
// Return value constrained to [Lo..Hi] range
function Constrain(const Value, Lo, Hi: Integer): Integer; overload; {$IFDEF USENATIVECODE} inline; {$ENDIF}
function Constrain(const Value, Lo, Hi: Single): Single; overload; {$IFDEF USEINLINING} inline; {$ENDIF}

// Returns value constrained to [min(Constrain1, Constrain2)..max(Constrain1, Constrain2] range
function SwapConstrain(const Value: Integer; Constrain1, Constrain2: Integer): Integer;

// Clamp integer value to [0..255] range
function Clamp(const Value: Integer): Integer; overload; {$IFDEF USEINLINING} inline; {$ENDIF}
// Clamp integer value to [0..Max] range
function Clamp(Value, Max: Integer): Integer; overload; {$IFDEF USENATIVECODE} inline; {$ENDIF}
// Clamp integer value to [Min..Max] range. Same as Constrain with same parameters.
function Clamp(Value, Min, Max: Integer): Integer; overload; {$IFDEF USENATIVECODE} inline; {$ENDIF}


//------------------------------------------------------------------------------
//
//      Wrap: Constrain value to range with wrap around
//
//------------------------------------------------------------------------------
// Wrap integer value to [0..Max] range
function Wrap(Value, Max: Integer): Integer; overload; {$IFDEF USENATIVECODE} inline; {$ENDIF}
// Same but [Min..Max] range. Min is assumed to be <= Max
function Wrap(Value, Min, Max: Integer): Integer; overload; {$IFDEF USEINLINING} inline; {$ENDIF}

// Wrap single value to [0..Max) range.
//  Basically the same as FloatMod except:
//  - The upper limit is expected to always be positive.
//  - If Max=0, then 0 is returned.
//  Unlike the integer version of Wrap, the upper limit is exclusive.
//  NAN is not checked.
function Wrap(Value, Max: Single): Single; overload; {$IFDEF USEINLINING} inline; {$ENDIF}
// Same as Wrap above but Value is by ref and Max is an integer
procedure WrapMem(var Value: Single; Max: Cardinal); {$IFDEF USEINLINING} inline; {$ENDIF}

// Fast Wrap alternatives for cases where range+1 is a power of two (e.g. 3, 7, 15, etc)
function WrapPow2(Value, Max: Integer): Integer; overload; {$IFDEF USEINLINING} inline; {$ENDIF}
function WrapPow2(Value, Min, Max: Integer): Integer; overload; {$IFDEF USEINLINING} inline; {$ENDIF}


//------------------------------------------------------------------------------
//
//      Mirror, Reflect: Constrain value to range with mirroring
//
//------------------------------------------------------------------------------
// Mirror:
// - Has symmetry around the center of the edge value/pixel.
// - Cycle is (2*Max).
// - Example (Max=3): 012321012321 (2 cycles)
// - Example (Max=4): 0123432101234321 (2 cycles)
//
// Reflect:
// - Has symmetry around the end of the edge value/pixel.
// - Cycle is (2*(Max+1)).
// - Example (Max=3): 0123321001233210 (2 cycles)
// - Example (Max=4): 01234432100123443210 (2 cycles)
//------------------------------------------------------------------------------

// Mirror integer value in [0..Max] range
function Mirror(Value, Max: Integer): Integer; overload;
// Mirror integer value in [Min..Max] range
function Mirror(Value, Min, Max: Integer): Integer; overload;

// Reflect integer value in [0..Max] range
function Reflect(Value, Max: Integer): Integer; overload;
// Reflect integer value in [Min..Max] range
function Reflect(Value, Min, Max: Integer): Integer; overload;

// Fast Reflect alternatives for cases where range+1 is a power of two (e.g. 3, 7, 15, etc)
function ReflectPow2(Value, Max: Integer): Integer; overload; {$IFDEF USEINLINING} inline; {$ENDIF}
function ReflectPow2(Value, Min, Max: Integer): Integer; overload; {$IFDEF USEINLINING} inline; {$ENDIF}


//------------------------------------------------------------------------------
//
//      Clamp/Wrap/Mirror/Reflect
//
//------------------------------------------------------------------------------
// Functions to determine appropriate wrap procs (normal or power of 2 optimized)
function GetOptimalWrap(Max: Integer): TWrapProc; overload; {$IFDEF USEINLINING} inline; {$ENDIF}
function GetOptimalWrap(Min, Max: Integer): TWrapProcEx; overload; {$IFDEF USEINLINING} inline; {$ENDIF}
function GetOptimalReflect(Max: Integer): TWrapProc; overload; {$IFDEF USEINLINING} inline; {$ENDIF}
function GetOptimalReflect(Min, Max: Integer): TWrapProcEx; overload; {$IFDEF USEINLINING} inline; {$ENDIF}

// Functions to retrieve correct WrapProc given WrapMode (and range) }
function GetWrapProc(WrapMode: TWrapMode): TWrapProc; overload;
function GetWrapProc(WrapMode: TWrapMode; Max: Integer): TWrapProc; overload;
function GetWrapProcEx(WrapMode: TWrapMode): TWrapProcEx; overload;
function GetWrapProcEx(WrapMode: TWrapMode; Min, Max: Integer): TWrapProcEx; overload;


const
  WRAP_PROCS: array[TWrapMode] of TWrapProc = (Clamp, Wrap, Mirror{$ifdef GR32_WRAPMODE_REFLECT}, Reflect{$endif});
  WRAP_PROCS_EX: array[TWrapMode] of TWrapProcEx = (Clamp, Wrap, Mirror{$ifdef GR32_WRAPMODE_REFLECT}, Reflect{$endif});


//------------------------------------------------------------------------------
//
//      Div255: Fast integer division by 255 with limited range
//
//------------------------------------------------------------------------------
// References:
//
// - Integer Division Using Reciprocals
//   Robert Alverson
//   Proceedings 10th IEEE Symposium on Computer Arithmetic, pages 186-190, June 1991
//   https://ieeexplore.ieee.org/document/145558
//
// - Division by Invariant Integers Using Multiplication
//   Torbjörn Granlund, Peter Montgomery
//   Proceedings of the ACM SIGPLAN 1994 conference on Programming language design and implementation
//   https://dl.acm.org/doi/10.1145/178243.178249
//   https://dl.acm.org/doi/pdf/10.1145/178243.178249
//
// - Integer Division by Constants
//   Henry S. Warren, Jr.
//   Hacker's Delight, Ch. 10
//   Addison-Wesley, 2003
//   http://www.hackersdelight.org/magic.htm (dead link)
//
//------------------------------------------------------------------------------
// Fast integer division by 255.
// Valid for the range [0..$ffff]
function Div255(Value: Word): Word; {$IFDEF USEINLINING} inline; {$ENDIF}

// Possibly even faster integer division by 255.
// Valid for the range [0..255*255] }
function FastDiv255(Value: Word): Word; {$IFDEF USEINLINING} inline; {$ENDIF}

// Fast rounded integer division by 255.
// Valid for the range [0..255*255]
function Div255Round(Value: Word): Word; {$IFDEF USEINLINING} inline; {$ENDIF}


//------------------------------------------------------------------------------
//
//      Div127: Fast integer division by 127 with limited range
//
//------------------------------------------------------------------------------
function Div127(Value: Word): Word; {$IFDEF USEINLINING} inline; {$ENDIF}


//------------------------------------------------------------------------------
//
//      FastRound, FastTrunc, FastFloor, and FastCeil
//      Fast alternatives to the RTL Round, Trunc, Floor and Ceil
//
//------------------------------------------------------------------------------
function FastFloor(Value: TFloat): Integer; overload; {$IFDEF USEINLINING} inline; {$ENDIF}
function FastFloor(Value: Double): Integer; overload; {$IFDEF USEINLINING} inline; {$ENDIF}
function FastCeil(Value: TFloat): Integer; overload; {$IFDEF USEINLINING} inline; {$ENDIF}
function FastCeil(Value: Double): Integer; overload; {$IFDEF USEINLINING} inline; {$ENDIF}

type
  TFastRoundSingleProc = function(Value: TFloat): Integer;
  TFastRoundDoubleProc = function(Value: Double): Integer;

var
  // Trunc, Round, Floor, Ceil bindings
  FastTrunc: TFastRoundSingleProc;
  FastRound: TFastRoundSingleProc;
  FastFloorSingle: TFastRoundSingleProc;
  FastFloorDouble: TFastRoundDoubleProc;
  FastCeilSingle: TFastRoundSingleProc;
  FastCeilDouble: TFastRoundDoubleProc;


//------------------------------------------------------------------------------
//
//      SetSSERoundMode
//
//------------------------------------------------------------------------------
// Mirrors the Delphi Math.SetSSERoundMode function
//------------------------------------------------------------------------------
{$IFDEF FPC}
type
  TRoundingMode = Math.TFPURoundingMode;
{$ENDIF}

function SetSSERoundMode(const RoundMode: TRoundingMode): TRoundingMode; {$IFDEF USEINLINING} inline; {$ENDIF}


//------------------------------------------------------------------------------
//
//      SAR: Shift right with sign conservation
//
//------------------------------------------------------------------------------
// Note that for PUREPASCAL SAR_n(x) is implemented as (x div 2^n).
// This works for positive values but not for negative values as both Delphi and FPC
// compiles (x div 2^n) to:
//
//   ADD EAX, $00007FFF
//   TEST EAX, EAX
//   JNS :positive
//   ADD EAX, $0000FFFF
//   :positive
//   SAR EAX, n
//
function SAR_3(Value: Integer): Integer; {$IFDEF PUREPASCAL} inline; {$ENDIF}
function SAR_4(Value: Integer): Integer; {$IFDEF PUREPASCAL} inline; {$ENDIF}
function SAR_6(Value: Integer): Integer; {$IFDEF PUREPASCAL} inline; {$ENDIF}
function SAR_8(Value: Integer): Integer; {$IFDEF PUREPASCAL} inline; {$ENDIF}
function SAR_9(Value: Integer): Integer; {$IFDEF PUREPASCAL} inline; {$ENDIF}
function SAR_11(Value: Integer): Integer; {$IFDEF PUREPASCAL} inline; {$ENDIF}
function SAR_12(Value: Integer): Integer; {$IFDEF PUREPASCAL} inline; {$ENDIF}
function SAR_13(Value: Integer): Integer; {$IFDEF PUREPASCAL} inline; {$ENDIF}
function SAR_14(Value: Integer): Integer; {$IFDEF PUREPASCAL} inline; {$ENDIF}
function SAR_15(Value: Integer): Integer; {$IFDEF PUREPASCAL} inline; {$ENDIF}
function SAR_16(Value: Integer): Integer; {$IFDEF PUREPASCAL} inline; {$ENDIF}


//------------------------------------------------------------------------------
//
//      ColorSwap exchanges ARGB <-> ABGR and fills A with $FF
//
//------------------------------------------------------------------------------
function ColorSwap(WinColor: TColor): TColor32;


//------------------------------------------------------------------------------
//
//      Bindings
//
//------------------------------------------------------------------------------
var
  LowLevelRegistry: TFunctionRegistry;

const
  FID_FILLLONGWORD      = 0;
  FID_FAST_TRUNC        = 1;
  FID_FAST_ROUND        = 2;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  SysUtils,
  GR32.Types.SIMD;

{$R-}{$Q-}  // switch off overflow and range checking

//------------------------------------------------------------------------------
//
//      FillLongword
//
//------------------------------------------------------------------------------
// Benchmark results:
//
// - FillLongword_Pas is consistently *much* slower than the assembler versions.
//
// - FillLongword_SSE2 is only faster than FillLongword_ASM for size<256.
//
// - FillLongword_ASM is 2-3 times faster than faster than FillLongword_SSE2 for
//   size 256->4096. For Size>4096 it is only marginally faster.
//
// - FillLongword_SSE2_Unrolled is about twice as fast as FillLongword_SSE2 for
//   size 256-4096. For Size>4096 it is about the same.
//
// - FillLongword_AVX2 is 15-20% faster than FillLongword_ASM for sizes<4096.
//   At 4096 it's slight slower, and above it's about the same.
//
// - FillLongword_AVX2_NT is 10-15 faster than the rest for sizes>1M. Below that
//   it's much slower than all the other SIMD variants. Below 1024 it's slower
//   than all.
//
// Verdict:
//
// - We apply the following registration
//   1. FillLongword_ASM: isAssembler
//   2. FillLongword_ASM: isSSE2
//   3. FillLongword_SSE2_Unrolled: isSSE2
//   4. FillLongword_AVX2: isAVX2
//
//   - FillLongword_ASM is registered twice; Once as isAssembler and once as
//     isSSE2.
//   - FillLongword_SSE2_Unrolled is also registered as isSSE2 but with a
//     worse priority.
//
// The remaining variants are moved to the benchmark unit and only kept for
// reference.
//------------------------------------------------------------------------------
procedure FillLongword_Pas(var X; Count: Cardinal; Value: Longword);
var
  I: Integer;
  P: PIntegerArray;
begin
  P := PIntegerArray(@X);
  for I := Count - 1 downto 0 do
    P[I] := Integer(Value);
end;

{$if (not defined(PUREPASCAL))}
procedure FillLongword_ASM(var X; Count: Cardinal; Value: Longword); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x86}
        // EAX = X;   EDX = Count;   ECX = Value
        PUSH    EDI

        MOV     EDI,EAX  // Point EDI to destination
        MOV     EAX,ECX
        MOV     ECX,EDX

        REP     STOSD    // Fill count dwords
@Exit:
        POP     EDI
{$ENDIF}
{$IFDEF TARGET_x64}
        // ECX = X;   EDX = Count;   R8 = Value
        PUSH    RDI

        MOV     RDI,RCX  // Point EDI to destination
        MOV     RAX,R8   // copy value from R8 to RAX (EAX)
        MOV     ECX,EDX  // copy count to ECX
        TEST    ECX,ECX
        JS      @Exit

        REP     STOSD    // Fill count dwords
@Exit:
        POP     RDI
{$ENDIF}
end;
{$ifend}

//------------------------------------------------------------------------------
// FillLongword_SSE2_Unrolled
//------------------------------------------------------------------------------
{$if (not defined(PUREPASCAL)) and (not defined(OMIT_SSE2))}
procedure FillLongword_SSE2_Unrolled(var X; Count: Integer; Value: Longword); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x86}
        TEST       EDX, EDX
        JLE        @Exit
        PUSH       EDI
        MOV        EDI, EAX

        MOVD       XMM0, ECX
        PUNPCKLDQ  XMM0, XMM0
        PUNPCKLDQ  XMM0, XMM0

        CMP        EDX, 16
        JL         @Remainder

        // Align EDI to 16 bytes
        MOV        EAX, EDI
        AND        EAX, 15
        JZ         @SetupMain
        SHR        EAX, 2
        NEG        EAX
        ADD        EAX, 4
        SUB        EDX, EAX

@AlignLoop:
        MOV        [EDI], ECX
        ADD        EDI, 4
        DEC        EAX
        JNZ        @AlignLoop

@SetupMain:
        MOV        EAX, EDX
        SHR        EAX, 4              // 16 dwords (64 bytes) per iteration
        JZ         @Remainder

@Loop:
        MOVDQA     [EDI], XMM0
        MOVDQA     [EDI + 16], XMM0
        MOVDQA     [EDI + 32], XMM0
        MOVDQA     [EDI + 48], XMM0
        ADD        EDI, 64
        DEC        EAX
        JNZ        @Loop

@Remainder:
        AND        EDX, 15
        JZ         @ExitPOP

@RemainderLoop:
        MOV        [EDI], ECX
        ADD        EDI, 4
        DEC        EDX
        JNZ        @RemainderLoop

@ExitPOP:
        POP        EDI
@Exit:
{$ENDIF}

{$IFDEF TARGET_x64}
        TEST       RDX, RDX
        JLE        @Exit
        MOV        R9, RCX

        MOVD       XMM0, R8D
        PUNPCKLDQ  XMM0, XMM0
        PUNPCKLDQ  XMM0, XMM0

        CMP        RDX, 16
        JL         @Remainder

        MOV        RAX, R9
        AND        RAX, 15
        JZ         @SetupMain
        SHR        RAX, 2
        NEG        RAX
        ADD        RAX, 4
        SUB        RDX, RAX

@AlignLoop:
        MOV        [R9], R8D
        ADD        R9, 4
        DEC        RAX
        JNZ        @AlignLoop

@SetupMain:
        MOV        RAX, RDX
        SHR        RAX, 4
        JZ         @Remainder

@Loop:
        MOVDQA     [R9], XMM0
        MOVDQA     [R9 + 16], XMM0
        MOVDQA     [R9 + 32], XMM0
        MOVDQA     [R9 + 48], XMM0
        ADD        R9, 64
        DEC        RAX
        JNZ        @Loop

@Remainder:
        AND        RDX, 15
        JZ         @Exit

@RemainderLoop:
        MOV        [R9], R8D
        ADD        R9, 4
        DEC        RDX
        JNZ        @RemainderLoop

@Exit:
{$ENDIF}
end;
{$ifend}

//------------------------------------------------------------------------------
// FillLongword_AVX2 (Cached)
//------------------------------------------------------------------------------
{$if defined(FPC) or (CompilerVersion >= 35.0)} // AVX supported from Delphi 11
{$if (not defined(PUREPASCAL)) and (not defined(OMIT_SSE2))}
procedure FillLongword_AVX2(var X; Count: Integer; Value: Longword); {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x86}
        TEST       EDX, EDX
        JLE        @Exit
        PUSH       EDI
        MOV        EDI, EAX

        MOVD       XMM0, ECX
        VPBROADCASTD YMM0, XMM0

        CMP        EDX, 32
        JL         @Remainder

        // Align EDI to 32 bytes
        MOV        EAX, EDI
        AND        EAX, 31
        JZ         @SetupMain
        SHR        EAX, 2
        NEG        EAX
        ADD        EAX, 8
        SUB        EDX, EAX

@AlignLoop:
        MOV        [EDI], ECX
        ADD        EDI, 4
        DEC        EAX
        JNZ        @AlignLoop

@SetupMain:
        MOV        EAX, EDX
        SHR        EAX, 5              // 32 dwords (128 bytes) per iteration
        JZ         @Remainder

@Loop:
        VMOVDQA    [EDI], YMM0
        VMOVDQA    [EDI + 32], YMM0
        VMOVDQA    [EDI + 64], YMM0
        VMOVDQA    [EDI + 96], YMM0
        ADD        EDI, 128
        DEC        EAX
        JNZ        @Loop

@Remainder:
        VZEROUPPER
        AND        EDX, 31
        JZ         @ExitPOP

@RemainderLoop:
        MOV        [EDI], ECX
        ADD        EDI, 4
        DEC        EDX
        JNZ        @RemainderLoop

@ExitPOP:
        POP        EDI
@Exit:
{$ENDIF}

{$IFDEF TARGET_x64}
        TEST       RDX, RDX
        JLE        @Exit
        MOV        R9, RCX

        MOVD       XMM0, R8D
        VPBROADCASTD YMM0, XMM0

        CMP        RDX, 32
        JL         @Remainder

        MOV        RAX, R9
        AND        RAX, 31
        JZ         @SetupMain
        SHR        RAX, 2
        NEG        RAX
        ADD        RAX, 8
        SUB        RDX, RAX

@AlignLoop:
        MOV        [R9], R8D
        ADD        R9, 4
        DEC        RAX
        JNZ        @AlignLoop

@SetupMain:
        MOV        RAX, RDX
        SHR        RAX, 5
        JZ         @Remainder

@Loop:
        VMOVDQA    [R9], YMM0
        VMOVDQA    [R9 + 32], YMM0
        VMOVDQA    [R9 + 64], YMM0
        VMOVDQA    [R9 + 96], YMM0
        ADD        R9, 128
        DEC        RAX
        JNZ        @Loop

@Remainder:
        VZEROUPPER
        AND        RDX, 31
        JZ         @Exit

@RemainderLoop:
        MOV        [R9], R8D
        ADD        R9, 4
        DEC        RDX
        JNZ        @RemainderLoop

@Exit:
{$ENDIF}
end;
{$ifend}
{$ifend}


//------------------------------------------------------------------------------
//
//      FillWord
//
//------------------------------------------------------------------------------
procedure FillWord(var X; Count: Cardinal; Value: LongWord);
{$IFDEF USENATIVECODE}
var
  I: Integer;
  P: PWordArray;
begin
  P := PWordArray(@X);
  for I := Count - 1 downto 0 do
    P[I] := Value;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x86}
        // EAX = X;   EDX = Count;   ECX = Value
        PUSH    EDI

        MOV     EDI,EAX  // Point EDI to destination
        MOV     EAX,ECX
        MOV     ECX,EDX
        TEST    ECX,ECX
        JZ      @exit

        REP     STOSW    // Fill count words
@exit:
        POP     EDI
{$ENDIF}

{$IFDEF TARGET_x64}
        // ECX = X;   EDX = Count;   R8D = Value
        PUSH    RDI

        MOV     RDI,RCX  // Point EDI to destination
        MOV     EAX,R8D
        MOV     ECX,EDX
        TEST    ECX,ECX
        JZ      @exit

        REP     STOSW    // Fill count words
@exit:
        POP     RDI
{$ENDIF}
{$ENDIF}
end;


//------------------------------------------------------------------------------
//
//      MoveLongword
//
//------------------------------------------------------------------------------
procedure MoveLongword(const Source; var Dest; Count: Integer);
{$IFDEF USEMOVE}
begin
  Move(Source, Dest, Count shl 2);
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x86}
        // EAX = Source;   EDX = Dest;   ECX = Count
        PUSH    ESI
        PUSH    EDI

        MOV     ESI,EAX
        MOV     EDI,EDX
        CMP     EDI,ESI
        JE      @exit

        REP     MOVSD
@exit:
        POP     EDI
        POP     ESI
{$ENDIF}

{$IFDEF TARGET_x64}
        // RCX = Source;   RDX = Dest;   R8 = Count
        PUSH    RSI
        PUSH    RDI

        MOV     RSI,RCX
        MOV     RDI,RDX
        MOV     RCX,R8
        CMP     RDI,RSI
        JE      @exit

        REP     MOVSD
@exit:
        POP     RDI
        POP     RSI
{$ENDIF}
{$ENDIF}
end;


//------------------------------------------------------------------------------
//
//      MoveWord
//
//------------------------------------------------------------------------------
procedure MoveWord(const Source; var Dest; Count: Integer);
{$IFDEF USEMOVE}
begin
  Move(Source, Dest, Count shl 1);
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x86}
        // EAX = X;   EDX = Count;   ECX = Value
        PUSH    ESI
        PUSH    EDI

        MOV     ESI,EAX
        MOV     EDI,EDX
        MOV     EAX,ECX
        CMP     EDI,ESI
        JE      @exit

        REP     MOVSW
@exit:
        POP     EDI
        POP     ESI
{$ENDIF}

{$IFDEF TARGET_x64}
        // RCX = Source;   RDX = Dest;   R8 = Count
        CMP     RCX,RDX
        JE      @exit

        TEST    R8,R8
        JZ      @exit

        PUSH    RSI
        PUSH    RDI

        MOV     RSI,RCX
        MOV     RDI,RDX
        MOV     RCX,R8

        REP     MOVSW

        POP     RDI
        POP     RSI
@exit:
{$ENDIF}
{$ENDIF}
end;


//------------------------------------------------------------------------------
//
//      Swap
//
//------------------------------------------------------------------------------
procedure Swap(var A, B: Pointer);
var
  T: Pointer;
begin
  T := A;
  A := B;
  B := T;
end;

//------------------------------------------------------------------------------

procedure Swap(var A, B: Integer);
var
  T: Integer;
begin
  T := A;
  A := B;
  B := T;
end;

//------------------------------------------------------------------------------

procedure Swap(var A, B: TFixed);
var
  T: TFixed;
begin
  T := A;
  A := B;
  B := T;
end;

//------------------------------------------------------------------------------

procedure Swap(var A, B: TColor32);
var
  T: TColor32;
begin
  T := A;
  A := B;
  B := T;
end;

//------------------------------------------------------------------------------

procedure Swap32(var A, B);
var
  T: Integer;
begin
  T := Integer(A);
  Integer(A) := Integer(B);
  Integer(B) := T;
end;

//------------------------------------------------------------------------------

function Swap16(Value: Word): Word;
{$IFDEF USENATIVECODE}
begin
  Result := System.Swap(Value);
{$ELSE}
asm
  {$IFDEF TARGET_x64}
  MOV     EAX, ECX
  {$ENDIF}
  XCHG    AL, AH
{$ENDIF}
end;

//------------------------------------------------------------------------------

function Swap32(Value: Cardinal): Cardinal;
{$IFDEF PUREPASCAL}
type
  TTwoWords = array [0..1] of Word;
begin
  TTwoWords(Result)[1] := System.Swap(TTwoWords(Value)[0]);
  TTwoWords(Result)[0] := System.Swap(TTwoWords(Value)[1]);
{$ELSE}
asm
  {$IFDEF TARGET_x64}
  MOV     EAX, ECX
  {$ENDIF}
  BSWAP   EAX
{$ENDIF}
end;

//------------------------------------------------------------------------------

function Swap64(Value: Int64): Int64;
type
  TFourWords = array [0..3] of Word;
begin
  TFourWords(Result)[3] := System.Swap(TFourWords(Value)[0]);
  TFourWords(Result)[2] := System.Swap(TFourWords(Value)[1]);
  TFourWords(Result)[1] := System.Swap(TFourWords(Value)[2]);
  TFourWords(Result)[0] := System.Swap(TFourWords(Value)[3]);
end;

//------------------------------------------------------------------------------

procedure TestSwap(var A, B: Integer);
var
  T: Integer;
begin
  if B < A then
  begin
    T := A;
    A := B;
    B := T;
  end;
end;

//------------------------------------------------------------------------------

procedure TestSwap(var A, B: TFixed);
var
  T: TFixed;
begin
  if B < A then
  begin
    T := A;
    A := B;
    B := T;
  end;
end;

//------------------------------------------------------------------------------

function TestClip(var A, B: Integer; const Size: Integer): Boolean;
begin
  TestSwap(A, B); // now A = min(A,B) and B = max(A, B)
  if A < 0 then
    A := 0;
  if B >= Size then
    B := Size - 1;
  Result := B >= A;
end;

//------------------------------------------------------------------------------

function TestClip(var A, B: Integer; const Start, Stop: Integer): Boolean;
begin
  TestSwap(A, B); // now A = min(A,B) and B = max(A, B)
  if A < Start then
    A := Start;
  if B >= Stop then
    B := Stop - 1;
  Result := B >= A;
end;


//------------------------------------------------------------------------------
//
//      Min/Max
//
//------------------------------------------------------------------------------
function Max(const A, B, C: Integer): Integer;
{$IFDEF USENATIVECODE}
begin
  if A > B then
    Result := A
  else
    Result := B;

  if C > Result then
    Result := C;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       RAX,RCX
        MOV       RCX,R8
{$ENDIF}
        CMP       EDX,EAX
        CMOVG     EAX,EDX
        CMP       ECX,EAX
        CMOVG     EAX,ECX
{$ENDIF}
end;

//------------------------------------------------------------------------------

function Min(const A, B, C: Integer): Integer;
{$IFDEF USENATIVECODE}
begin
  if A < B then
    Result := A
  else
    Result := B;

  if C < Result then
    Result := C;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       RAX,RCX
        MOV       RCX,R8
{$ENDIF}
        CMP       EDX,EAX
        CMOVL     EAX,EDX
        CMP       ECX,EAX
        CMOVL     EAX,ECX
{$ENDIF}
end;

//------------------------------------------------------------------------------
//
//      Constrain
//
//------------------------------------------------------------------------------
function Constrain(const Value, Lo, Hi: Integer): Integer;
{$IFDEF USENATIVECODE}
begin
  Result := Value;
  if Result < Lo then
    Result := Lo
  else
  if Result > Hi then
    Result := Hi;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
        MOV       ECX,R8D
{$ENDIF}
        CMP       EDX,EAX
        CMOVG     EAX,EDX
        CMP       ECX,EAX
        CMOVL     EAX,ECX
{$ENDIF}
end;

//------------------------------------------------------------------------------

function Constrain(const Value, Lo, Hi: Single): Single; overload;
begin
  Result := Value;
  if Result < Lo then
    Result := Lo
  else
  if Result > Hi then
    Result := Hi;
end;

//------------------------------------------------------------------------------

function SwapConstrain(const Value: Integer; Constrain1, Constrain2: Integer): Integer;
begin
  TestSwap(Constrain1, Constrain2);
  Result := Value;
  if Result < Constrain1 then
    Result := Constrain1
  else
  if Result > Constrain2 then
    Result := Constrain2;
end;


//------------------------------------------------------------------------------
//
//      Clamp
//
//------------------------------------------------------------------------------
function Clamp(const Value: Integer): Integer;
{$IFDEF USENATIVECODE}
begin
 Result := Value;
 if Result > 255 then
   Result := 255
 else
 if Result < 0 then
   Result := 0;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        // in x64 calling convention parameters are passed in ECX, EDX, R8 & R9
        MOV     EAX,ECX
{$ENDIF}
        TEST    EAX,$FFFFFF00
        JNZ     @1
        RET
@1:     JS      @2
        MOV     EAX,$FF
        RET
@2:     XOR     EAX,EAX
{$ENDIF}
end;

//------------------------------------------------------------------------------

function Clamp(Value, Max: Integer): Integer;
{$IFDEF USENATIVECODE}
begin
  Result := Value;
  if Result > Max then
    Result := Max
  else
  if Result < 0 then
    Result := 0;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV     EAX,ECX
        MOV     ECX,R8D
{$ENDIF}
        CMP     EAX,EDX
        JG      @Above
        TEST    EAX,EAX
        JL      @Below
        RET
@Above:
        MOV     EAX,EDX
        RET
@Below:
        MOV     EAX,0
        RET
{$ENDIF}
end;

//------------------------------------------------------------------------------

function Clamp(Value, Min, Max: Integer): Integer;
{$IFDEF USENATIVECODE}
begin
  Result := Value;
  if Result > Max then
    Result := Max
  else
  if Result < Min then
    Result := Min;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV     EAX,ECX
        MOV     ECX,R8D
{$ENDIF}
        CMP     EDX,EAX
        CMOVG   EAX,EDX
        CMP     ECX,EAX
        CMOVL   EAX,ECX
{$ENDIF}
end;


//------------------------------------------------------------------------------
//
//      Wrap
//
//------------------------------------------------------------------------------
function Wrap(Value, Max: Integer): Integer;
{$IFDEF USENATIVECODE}
begin
  Inc(Max);

  if (Value < 0) then
    Value := Value + Max * (-Value div Max + 1);

  Result := Value mod Max;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV     EAX,ECX
        MOV     ECX,R8D
        LEA     ECX,[RDX+1]
{$ELSE}
        LEA     ECX,[EDX+1]
{$ENDIF}
        CDQ
        IDIV    ECX
        MOV     EAX,EDX
        TEST    EAX,EAX
        JNL     @Exit
        ADD     EAX,ECX
@Exit:
{$ENDIF}
end;

//------------------------------------------------------------------------------

function Wrap(Value, Min, Max: Integer): Integer;
var
  Range: integer;
begin
  Range := Max - Min + 1;

  if (Value < Min) then
    Value := Value + Range * ((Min - Value) div Range + 1);

  Result := Min + (Value - Min) mod Range;
end;

//------------------------------------------------------------------------------

function Wrap(Value, Max: Single): Single;
var
  Maxbin: Cardinal absolute Max;
begin
{$if defined(WRAP_USEFLOATMOD)}
  if (Maxbin shl 1 <> 0) then // Single=0 test trick
    Result := FloatMod(Value, Max)
  else
    Result := 0;
{$else}
  if Max = 0 then
  begin
    Result := 0;
    Exit;
  end;

  Result := Value;
  while Result >= Max do
    Result := Result - Max;
  while Result < 0 do
    Result := Result + Max;
{$ifend}
end;

//------------------------------------------------------------------------------

procedure WrapMem(var Value: Single; Max: Cardinal);
begin
{$if defined(WRAP_USEFLOATMOD)}
  if (Max <> 0) then
    Value := FloatMod(Value, Max)
  else
    Value := 0;
{$else}
  if Max = 0 then
  begin
    Value := 0;
    Exit;
  end;

  while Value >= Max do
    Value := Value - Max;
  while Value < 0 do
    Value := Value + Max;
{$ifend}
end;

//------------------------------------------------------------------------------

{$IFDEF USENATIVECODE}
function DivMod(Dividend, Divisor: Integer; out Remainder: Integer): Integer;
begin
  Remainder := Dividend mod Divisor;
  Result := Dividend div Divisor;
end;
{$ELSE}
function DivMod(Dividend, Divisor: Integer; out Remainder: Integer): Integer; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x86}
        PUSH      EBX
        MOV       EBX,EDX
        CDQ
        IDIV      EBX
        MOV       [ECX],EDX
        POP       EBX
{$ENDIF}
{$IFDEF TARGET_x64}
        PUSH      RBX
        MOV       EAX,ECX
        MOV       ECX,R8D
        MOV       EBX,EDX
        CDQ
        IDIV      EBX
        MOV       [RCX],EDX
        POP       RBX
{$ENDIF}
end;
{$ENDIF}

//------------------------------------------------------------------------------

function WrapPow2(Value, Max: Integer): Integer; overload;
begin
  Result := Value and Max;
end;

//------------------------------------------------------------------------------

function WrapPow2(Value, Min, Max: Integer): Integer; overload;
begin
  Result := (Value - Min) and (Max - Min) + Min;
end;

//------------------------------------------------------------------------------

function GetOptimalWrap(Max: Integer): TWrapProc; overload;
begin
  if (Max >= 0) and IsPowerOf2(Max + 1) then
    Result := WrapPow2
  else
    Result := Wrap;
end;

//------------------------------------------------------------------------------

function GetOptimalWrap(Min, Max: Integer): TWrapProcEx; overload;
begin
  if (Min >= 0) and (Max >= Min) and IsPowerOf2(Max - Min + 1) then
    Result := WrapPow2
  else
    Result := Wrap;
end;


//------------------------------------------------------------------------------
//
//      Mirror
//
//------------------------------------------------------------------------------
{$IFDEF PUREPASCAL}
function Mirror(Value, Max: Integer): Integer;
begin
  if Value >= 0 then
    Result := Value
  else
    Result := -Value;

  while (Result > Max) do
    Result := Abs(Max + Max - Result);
end;
{$ELSE}
// FWIW, there's little, if any, benefit of using the assembler version; The pascal version is just as fast.
function Mirror(Value, Max: Integer): Integer; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX, ECX      // Value
{$ENDIF}
        // EAX: Value
        // EDX: Max

        // Max2 := 2*Max
        LEA       ECX, [EDX+EDX]

        // Result := Value

@Loop:
        // Result := Abs(Result)
        TEST      EAX, EAX
        JNL       @Positive
        NEG       EAX


@Positive:
        // while (Result > Max) do
        CMP       EAX, EDX
        JLE       @Exit

        // Result := 2*Max - Result
        NEG       EAX
        ADD       EAX, ECX

        JMP       @Loop
@Exit:
end;
{$ENDIF}

//------------------------------------------------------------------------------

function Mirror(Value, Min, Max: Integer): Integer;
begin
  Result := Min + Mirror(Value - Min, Max - Min);
end;


//------------------------------------------------------------------------------
//
//      Reflect
//
//------------------------------------------------------------------------------
function Reflect(Value, Max: Integer): Integer;
var
  Quotient: Integer;
begin
  if (Value < 0) then
  begin
    Value := Value - Max;
    Quotient := DivMod(Value, Max + 1, Result);
    Inc(Result, Max);
  end else
    Quotient := DivMod(Value, Max + 1, Result);

  if (Quotient and 1 <> 0) then
    Result := Max - Result;
end;

//------------------------------------------------------------------------------

function Reflect(Value, Min, Max: Integer): Integer;
var
  Quotient: Integer;
begin
  if (Value < Min) then
  begin
    Quotient := DivMod(Value - Max, Max - Min + 1, Result);
    Inc(Result, Max);
  end else
  begin
    Quotient := DivMod(Value - Min, Max - Min + 1, Result);
    Inc(Result, Min);
  end;

  if (Quotient and 1 <> 0) then
    Result := Max + Min - Result;
end;

//------------------------------------------------------------------------------

function ReflectPow2(Value, Max: Integer): Integer; overload;
begin
  if (Value and (Max + 1) = 0) then
    Result := Value and Max
  else
    Result := Max - (Value and Max);
end;

//------------------------------------------------------------------------------

function ReflectPow2(Value, Min, Max: Integer): Integer; overload;
begin
  Result := ReflectPow2(Value-Min, Max-Min)+Min;
end;

//------------------------------------------------------------------------------

function GetOptimalReflect(Max: Integer): TWrapProc; overload;
begin
  if (Max >= 0) and IsPowerOf2(Max + 1) then
    Result := ReflectPow2
  else
    Result := Reflect;
end;

//------------------------------------------------------------------------------

function GetOptimalReflect(Min, Max: Integer): TWrapProcEx; overload;
begin
  if (Min > 0) and (Max >= Min) and IsPowerOf2(Max - Min + 1) then
    Result := ReflectPow2
  else
    Result := Reflect;
end;


//------------------------------------------------------------------------------
//
//      Clamp/Wrap/Mirror
//
//------------------------------------------------------------------------------
function GetWrapProc(WrapMode: TWrapMode): TWrapProc; overload;
begin
  case WrapMode of
    wmRepeat:
      Result := Wrap;

    wmMirror:
      Result := Mirror;

{$ifdef GR32_WRAPMODE_REFLECT}
    wmReflect:
      Result := Reflect;
{$endif}

    else //wmClamp:
      Result := Clamp;
  end;
end;

//------------------------------------------------------------------------------

function GetWrapProc(WrapMode: TWrapMode; Max: Integer): TWrapProc; overload;
begin
  case WrapMode of
    wmRepeat:
      Result := GetOptimalWrap(Max);

    wmMirror:
      Result := Mirror;

{$ifdef GR32_WRAPMODE_REFLECT}
    wmReflect:
      Result := GetOptimalReflect(Max);
{$endif}

    else //wmClamp:
      Result := Clamp;
  end;
end;

//------------------------------------------------------------------------------

function GetWrapProcEx(WrapMode: TWrapMode): TWrapProcEx; overload;
begin
  case WrapMode of
    wmRepeat:
      Result := Wrap;

    wmMirror:
      Result := Mirror;

{$ifdef GR32_WRAPMODE_REFLECT}
    wmReflect:
      Result := Reflect;
{$endif}

    else //wmClamp:
      Result := Clamp;
  end;
end;

//------------------------------------------------------------------------------

function GetWrapProcEx(WrapMode: TWrapMode; Min, Max: Integer): TWrapProcEx; overload;
begin
  case WrapMode of
    wmRepeat:
      Result := GetOptimalWrap(Min, Max);

    wmMirror:
      Result := Mirror;

{$ifdef GR32_WRAPMODE_REFLECT}
    wmReflect:
      Result := GetOptimalReflect(Min, Max);
{$endif}

    else //wmClamp:
      Result := Clamp;
  end;
end;


//------------------------------------------------------------------------------
//
//      Div255: Fast integer division by 255 with limited range
//
//------------------------------------------------------------------------------
function Div255(Value: Word): Word;
begin
{$if (defined(FPC)) or ((CompilerVersion >= 36.0) and (defined(TARGET_x86)))}
  // Delphi 12, 32-bit, already knows how to optimize division by 255.
  // Unfortunately it always optimizes as if the argument is a signed 32-bit.
  Result := Value div 255;
{$else}
  // Input is 16 bit, intermediate result is 32-bit, result is 8 bit
  // Note: Algorithm doesn't take sign into account!
  Result := (Value * $8081) shr 23;
{$ifend}
end;

//------------------------------------------------------------------------------

function FastDiv255(Value: Word): Word;
begin
  // Input is 16 bit, intermediate result is 32-bit (25 used), result is 8 bit
  // Note: Algorithm doesn't take sign into account!
  Result := (Value + ((Value + 257) shr 8)) shr 8;
end;

//------------------------------------------------------------------------------

function Div255Round(Value: Word): Word;
begin
  // Input is 16 bit, intermediate result is 24-bit, result is 8 bit
  // Note: Algorithm doesn't take sign into account!
  Result := ((Value + 128) * 257) shr 16;
end;


//------------------------------------------------------------------------------
//
//      Div127: Fast integer division by 127 with limited range
//
//------------------------------------------------------------------------------
function Div127(Value: Word): Word;
begin
  // Input is 16 bit, intermediate result is 23-bit, result is 8 bit
  // Note: Algorithm doesn't take sign into account!
  Result := (Value + 127) shr 7;
end;

//------------------------------------------------------------------------------
//
//      FastRound
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// FastRound_Pas
//------------------------------------------------------------------------------
function FastRound_Pas(Value: TFloat): Integer;
begin
  Result := Round(Value);
end;

{$IFNDEF PUREPASCAL}
//------------------------------------------------------------------------------
// FastRound_SSE41
//------------------------------------------------------------------------------
function FastRound_SSE41(Value: TFloat): Integer; {$IFDEF FPC} assembler; {$IFDEF TARGET_X64} nostackframe; {$ENDIF}{$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVSS   xmm0, Value
{$ifend}

        ROUNDSS xmm0, xmm0, SSE_ROUND.TO_NEAREST_INT + SSE_ROUND.NO_EXC

        CVTSS2SI eax, xmm0
end;
{$ENDIF}

//------------------------------------------------------------------------------
//
//      FastTrunc
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// FastTrunc_Pas
//------------------------------------------------------------------------------
//
// Just defer to RTL Trunc
//
function FastTrunc_Pas(Value: TFloat): Integer;
begin
  Result := Trunc(Value);
end;

{$IFNDEF PUREPASCAL}
//------------------------------------------------------------------------------
// FastTrunc_SSE2
//------------------------------------------------------------------------------
//
// Faster that RTL Trunc on x86 and x64
//
{$IFNDEF OMIT_SSE2}
function FastTrunc_SSE2(Value: TFloat): Integer; {$IFDEF FPC} assembler; {$IFDEF TARGET_X64} nostackframe; {$ENDIF}{$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVSS      XMM0, Value
{$ifend}

        CVTTSS2SI  EAX, XMM0
end;
{$ENDIF}

//------------------------------------------------------------------------------
// SlowTrunc_SSE2
//------------------------------------------------------------------------------
//
// Faster that RTL Trunc on x64 (and sometimes on x86).
//
{$IFNDEF OMIT_SSE2}
function SlowTrunc_SSE2(Value: TFloat): Integer; {$IFDEF FPC} assembler; {$ENDIF}
var
  SaveMXCSR: Cardinal;
  NewMXCSR: Cardinal;
asm
        XOR     ECX, ECX

        // Save current rounding mode
        STMXCSR SaveMXCSR
        // Load rounding mode
        MOV     EAX, SaveMXCSR
        // Do we need to change anything?
        MOV     ECX, EAX
        NOT     ECX
        AND     ECX, MXCSR.TRUNC
        JZ      @SkipSetMXCSR // Skip expensive LDMXCSR
@SetMXCSR:
        // Save current rounding mode in ECX and flag that we need to restore it
        MOV     ECX, EAX
        // Set rounding mode to truncation
        AND     EAX, MXCSR.MASK
        OR      EAX, MXCSR.TRUNC
        // Set new rounding mode
        MOV     NewMXCSR, EAX
        LDMXCSR NewMXCSR
@SkipSetMXCSR:

{$if defined(TARGET_x86)}
        MOVSS   XMM0, Value
{$ifend}
        // Round/Trunc
        CVTSS2SI EAX, XMM0

        // Restore rounding mode
        // Did we modify it?
        TEST    ECX, ECX
        JZ      @SkipRestoreMXCSR // Skip expensive LDMXCSR
        // Restore old rounding mode
        LDMXCSR SaveMXCSR
@SkipRestoreMXCSR:
end;
{$ENDIF}

//------------------------------------------------------------------------------
// FastTrunc_SSE41
//------------------------------------------------------------------------------
//
// Faster that RTL Trunc on x86
//
{$IFNDEF OMIT_SSE2}
function FastTrunc_SSE41(Value: TFloat): Integer; {$IFDEF FPC} assembler; {$IFDEF TARGET_X64} nostackframe; {$ENDIF}{$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVSS   xmm0, Value
{$ifend}

        ROUNDSS xmm0, xmm0, SSE_ROUND.TO_ZERO + SSE_ROUND.NO_EXC
        CVTSS2SI eax, xmm0
end;
{$ENDIF}
{$ENDIF}

//------------------------------------------------------------------------------
//
//      FastFloor
//
//------------------------------------------------------------------------------
function FastFloor(Value: TFloat): Integer;
begin
  Result := FastFloorSingle(Value);
end;

function FastFloor(Value: Double): Integer;
begin
  Result := FastFloorDouble(Value);
end;

//------------------------------------------------------------------------------
// FastFloorSingle_Pas
//------------------------------------------------------------------------------
function FastFloorSingle_Pas(Value: TFloat): Integer;
begin
  Result := Integer(Trunc(Value));
  if Frac(Value) < 0 then
    Dec(Result);
end;

//------------------------------------------------------------------------------
// FastFloorDouble_Pas
//------------------------------------------------------------------------------
function FastFloorDouble_Pas(Value: Double): Integer;
begin
  Result := Integer(Trunc(Value));
  if Frac(Value) < 0 then
    Dec(Result);
end;

{$IFNDEF PUREPASCAL}
//------------------------------------------------------------------------------
// FastFloorSingle_SSE41
//------------------------------------------------------------------------------
{$IFNDEF OMIT_SSE2}
function FastFloorSingle_SSE41(Value: Single): Integer; {$IFDEF FPC} assembler; {$IFDEF TARGET_X64} nostackframe; {$ENDIF}{$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVSS   xmm0, Value
{$ifend}

        ROUNDSS xmm0, xmm0, SSE_ROUND.TO_NEG_INF + SSE_ROUND.NO_EXC

        CVTSS2SI eax, xmm0
end;
{$ENDIF}

//------------------------------------------------------------------------------
// FastFloorDouble_SSE41
//------------------------------------------------------------------------------
{$IFNDEF OMIT_SSE2}
function FastFloorDouble_SSE41(Value: Double): Integer; {$IFDEF FPC} assembler; {$IFDEF TARGET_X64} nostackframe; {$ENDIF}{$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVSD   xmm0, Value
{$ifend}

        ROUNDSD xmm0, xmm0, SSE_ROUND.TO_NEG_INF + SSE_ROUND.NO_EXC

        CVTTSD2SI eax, xmm0
end;
{$ENDIF}
{$ENDIF}


//------------------------------------------------------------------------------
//
//      FastCeil
//
//------------------------------------------------------------------------------
function FastCeil(Value: TFloat): Integer;
begin
  Result := FastCeilSingle(Value);
end;

function FastCeil(Value: Double): Integer;
begin
  Result := FastCeilDouble(Value);
end;

//------------------------------------------------------------------------------
// FastCeilSingle_Pas
//------------------------------------------------------------------------------
function FastCeilSingle_Pas(Value: TFloat): Integer;
begin
  Result := Integer(Trunc(Value));
  if Frac(Value) > 0 then
    Inc(Result);
end;

//------------------------------------------------------------------------------
// FastCeilDouble_Pas
//------------------------------------------------------------------------------
function FastCeilDouble_Pas(Value: Double): Integer;
begin
  Result := Integer(Trunc(Value));
  if Frac(Value) > 0 then
    Inc(Result);
end;

{$IFNDEF PUREPASCAL}
//------------------------------------------------------------------------------
// FastCeilSingle_SSE41
//------------------------------------------------------------------------------
function FastCeilSingle_SSE41(Value: Single): Integer; {$IFDEF FPC} assembler; {$IFDEF TARGET_X64} nostackframe; {$ENDIF}{$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVSS   xmm0, Value
{$ifend}

        ROUNDSS xmm0, xmm0, SSE_ROUND.TO_POS_INF + SSE_ROUND.NO_EXC

        CVTSS2SI eax, xmm0
end;

//------------------------------------------------------------------------------
// FastCeilDouble_SSE41
//------------------------------------------------------------------------------
function FastCeilDouble_SSE41(Value: Double): Integer; {$IFDEF FPC} assembler; {$IFDEF TARGET_X64} nostackframe; {$ENDIF}{$ENDIF}
asm
{$if defined(TARGET_x86)}
        MOVSD   xmm0, Value
{$ifend}

        ROUNDSD xmm0, xmm0, SSE_ROUND.TO_POS_INF + SSE_ROUND.NO_EXC

        CVTTSD2SI eax, xmm0
end;
{$ENDIF}


//------------------------------------------------------------------------------
//
//      SetSSERoundMode
//
//------------------------------------------------------------------------------
function SetSSERoundMode(const RoundMode: TRoundingMode): TRoundingMode;
{$if (not defined(FPC))}
{$WARN SYMBOL_PLATFORM OFF}
begin
  Result := Math.SetSSERoundMode(RoundMode);
end;
{$else}
begin
  Result := Math.SetRoundMode(RoundMode);
end;
(*
var
  MXCSR: Cardinal;
begin
  MXCSR := Math.GetMXCSR;
  case (MXCSR and $6000) of
    $0000: Result := rmNearest;
    $2000: Result := rmDown;
    $4000: Result := rmUp;
    $6000: Result := rmTruncate;
  else
    Result := rmNearest;
  end;

  MXCSR := MXCSR and not $6000;
  case RoundMode of
    rmNearest:  ; // already 00
    rmDown:     MXCSR := MXCSR or $2000;
    rmUp:       MXCSR := MXCSR or $4000;
    rmTruncate: MXCSR := MXCSR or $6000;
  end;
  Math.SetMXCSR(MXCSR);
end;
*)
{$ifend}


//------------------------------------------------------------------------------
//
//      SAR: Shift right with sign conservation
//
//------------------------------------------------------------------------------
function SAR_3(Value: Integer): Integer;
{$IFDEF PUREPASCAL}
begin
  Result := Value div 8;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        SAR       EAX,3
{$ENDIF}
end;

//------------------------------------------------------------------------------

function SAR_4(Value: Integer): Integer;
{$IFDEF PUREPASCAL}
begin
  Result := Value div 16;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        SAR       EAX,4
{$ENDIF}
end;

//------------------------------------------------------------------------------

function SAR_6(Value: Integer): Integer;
{$IFDEF PUREPASCAL}
begin
  Result := Value div 64;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        SAR       EAX,6
{$ENDIF}
end;

//------------------------------------------------------------------------------

function SAR_8(Value: Integer): Integer;
{$IFDEF PUREPASCAL}
begin
  Result := Value div 256;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        SAR       EAX,8
{$ENDIF}
end;

//------------------------------------------------------------------------------

function SAR_9(Value: Integer): Integer;
{$IFDEF PUREPASCAL}
begin
  Result := Value div 512;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        SAR       EAX,9
{$ENDIF}
end;

//------------------------------------------------------------------------------

function SAR_11(Value: Integer): Integer;
{$IFDEF PUREPASCAL}
begin
  Result := Value div 2048;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        SAR       EAX,11
{$ENDIF}
end;

//------------------------------------------------------------------------------

function SAR_12(Value: Integer): Integer;
{$IFDEF PUREPASCAL}
begin
  Result := Value div 4096;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        SAR       EAX,12
{$ENDIF}
end;

//------------------------------------------------------------------------------

function SAR_13(Value: Integer): Integer;
{$IFDEF PUREPASCAL}
begin
  Result := Value div 8192;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        SAR       EAX,13
{$ENDIF}
end;

//------------------------------------------------------------------------------

function SAR_14(Value: Integer): Integer;
{$IFDEF PUREPASCAL}
begin
  Result := Value div 16384;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        SAR       EAX,14
{$ENDIF}
end;

//------------------------------------------------------------------------------

function SAR_15(Value: Integer): Integer;
{$IFDEF PUREPASCAL}
begin
  Result := Value div 32768;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        SAR       EAX,15
{$ENDIF}
end;

//------------------------------------------------------------------------------

function SAR_16(Value: Integer): Integer;
{$IFDEF PUREPASCAL}
begin
  Result := Value div 65536;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        SAR       EAX,16
{$ENDIF}
end;


//------------------------------------------------------------------------------
//
//      ColorSwap
//
//------------------------------------------------------------------------------
function ColorSwap(WinColor: TColor): TColor32;
{$IFDEF USENATIVECODE}
var
  WCEn: TColor32Entry absolute WinColor;
  REn : TColor32Entry absolute Result;
begin
  Result := WCEn.ARGB;
  REn.A := $FF;
  REn.R := WCEn.B;
  REn.B := WCEn.R;
{$ELSE}
{$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
// EAX = WinColor
// this function swaps R and B bytes in ABGR
// and writes $FF into A component
{$IFDEF TARGET_x64}
        MOV       EAX,ECX
{$ENDIF}
        BSWAP     EAX
        MOV       AL, $FF
        ROR       EAX,8
{$ENDIF}
end;


//------------------------------------------------------------------------------
//
//      StackAlloc
//
//------------------------------------------------------------------------------
{$IFDEF USESTACKALLOC}
{$IFDEF PUREPASCAL}

function StackAlloc(Size: Integer): Pointer;
begin
  GetMem(Result, Size);
end;

procedure StackFree(P: Pointer);
begin
  FreeMem(P);
end;

{$ELSE}

{ StackAlloc allocates a 'small' block of memory from the stack by
  decrementing SP.  This provides the allocation speed of a local variable,
  but the runtime size flexibility of heap allocated memory.

  x64 implementation by Jameel Halabi
  }
function StackAlloc(Size: Integer): Pointer; register; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x86}
        POP       ECX          // return address
        MOV       EDX, ESP
        ADD       EAX, 3
        AND       EAX, not 3   // round up to keep ESP dword aligned
        CMP       EAX, 4092
        JLE       @@2
@@1:
        SUB       ESP, 4092
        PUSH      EAX          // make sure we touch guard page, to grow stack
        SUB       EAX, 4096
        JNS       @@1
        ADD       EAX, 4096
@@2:
        SUB       ESP, EAX
        MOV       EAX, ESP     // function result = low memory address of block
        PUSH      EDX          // save original SP, for cleanup
        MOV       EDX, ESP
        SUB       EDX, 4
        PUSH      EDX          // save current SP, for sanity check  (sp = [sp])
        PUSH      ECX          // return to caller
{$ENDIF}
{$IFDEF TARGET_x64}
        {$IFNDEF FPC}
        .NOFRAME
        {$ENDIF}
        POP       R8           // return address
        MOV       RDX, RSP     // original SP
        ADD       ECX, 15
        AND       ECX, NOT 15  // round up to keep SP dqword aligned
        CMP       ECX, 4088
        JLE       @@2
@@1:
        SUB       RSP, 4088
        PUSH      RCX          // make sure we touch guard page, to grow stack
        SUB       ECX, 4096
        JNS       @@1
        ADD       ECX, 4096
@@2:
        SUB       RSP, RCX
        MOV       RAX, RSP     // function result = low memory address of block
        PUSH      RDX          // save original SP, for cleanup
        MOV       RDX, RSP
        SUB       RDX, 8
        PUSH      RDX          // save current SP, for sanity check  (sp = [sp])
        PUSH      R8           // return to caller
{$ENDIF}
end;

{ StackFree pops the memory allocated by StackAlloc off the stack.
- Calling StackFree is optional - SP will be restored when the calling routine
  exits, but it's a good idea to free the stack allocated memory ASAP anyway.
- StackFree must be called in the same stack context as StackAlloc - not in
  a subroutine or finally block.
- Multiple StackFree calls must occur in reverse order of their corresponding
  StackAlloc calls.
- Built-in sanity checks guarantee that an improper call to StackFree will not
  corrupt the stack. Worst case is that the stack block is not released until
  the calling routine exits. }
procedure StackFree(P: Pointer); register; {$IFDEF FPC} assembler; nostackframe; {$ENDIF}
asm
{$IFDEF TARGET_x86}
        POP       ECX                     // return address
        MOV       EDX, DWORD PTR [ESP]
        SUB       EAX, 8
        CMP       EDX, ESP                // sanity check #1 (SP = [SP])
        JNE       @Exit
        CMP       EDX, EAX                // sanity check #2 (P = this stack block)
        JNE       @Exit
        MOV       ESP, DWORD PTR [ESP+4]  // restore previous SP
@Exit:
        PUSH      ECX                     // return to caller
{$ENDIF}
{$IFDEF TARGET_x64}
        {$IFNDEF FPC}
        .NOFRAME
        {$ENDIF}
        POP       R8                       // return address
        MOV       RDX, QWORD PTR [RSP]
        SUB       RCX, 16
        CMP       RDX, RSP                 // sanity check #1 (SP = [SP])
        JNE       @Exit
        CMP       RDX, RCX                 // sanity check #2 (P = this stack block)
        JNE       @Exit
        MOV       RSP, QWORD PTR [RSP + 8] // restore previous SP
 @Exit:
        PUSH      R8                       // return to caller
{$ENDIF}
end;
{$ENDIF}

{$ENDIF}


//------------------------------------------------------------------------------
//
//      Binding profiler benchmarks
//
//------------------------------------------------------------------------------
{$if defined(BINDING_PROFILING)}
const
  BENCHMARK_FILL_SLICE = 32768;
  BENCHMARK_FILL_SLICES = 4;
  BENCHMARK_ROUND_COUNT = 16384;

type
  TFillLongWordProc = procedure(var X; Count: Cardinal; Value: Longword);

var
  BenchmarkSinkI: Integer;
  BenchmarkSinkU: Longword;

//------------------------------------------------------------------------------
// TFillLongWordProc
// Used by: FillLongWord
//------------------------------------------------------------------------------
procedure Benchmark_FillLongWord(const Profiler: IBindingProfiler);
var
  Buf: PLongword;
  RawProc: Pointer;
  Proc: TFillLongWordProc;
  s, Iter, Iterations: Integer;
begin
  GetMem(Buf, BENCHMARK_FILL_SLICE * SizeOf(Longword));
  try
    // Touch buffer pages before timing
    FillChar(Buf^, BENCHMARK_FILL_SLICE * SizeOf(Longword), 0);

    while Profiler.Next(RawProc, Iterations) do
    begin
      Proc := TFillLongWordProc(RawProc);
      for Iter := 1 to Iterations do
        for s := 0 to BENCHMARK_FILL_SLICES - 1 do
          Proc(Buf^, BENCHMARK_FILL_SLICE, $A55A1234 xor Cardinal(s));
    end;
    BenchmarkSinkU := Buf^;
  finally
    FreeMem(Buf);
  end;
end;

//------------------------------------------------------------------------------
// TFastRoundSingleProc
// Shared by: FastTrunc, FastRound, FastFloorSingle, FastCeilSingle
//------------------------------------------------------------------------------
procedure Benchmark_FastRoundSingle(const Profiler: IBindingProfiler);
type
  PBenchFloatArray = ^TBenchFloatArray;
  TBenchFloatArray = array[0..BENCHMARK_ROUND_COUNT - 1] of TFloat;
var
  Values: PBenchFloatArray;
  RawProc: Pointer;
  Proc: TFastRoundSingleProc;
  i, Iter, Iterations, Acc: Integer;
begin
  GetMem(Values, BENCHMARK_ROUND_COUNT * SizeOf(TFloat));
  try
    for i := 0 to BENCHMARK_ROUND_COUNT - 1 do
      Values[i] := ((i and 2047) - 1024) * 0.375;

    Acc := 0;
    while Profiler.Next(RawProc, Iterations) do
    begin
      Proc := TFastRoundSingleProc(RawProc);
      for Iter := 1 to Iterations do
        for i := 0 to BENCHMARK_ROUND_COUNT - 1 do
          Acc := Acc xor Proc(Values[i]);
    end;
    BenchmarkSinkI := Acc;
  finally
    FreeMem(Values);
  end;
end;

//------------------------------------------------------------------------------
// TFastRoundDoubleProc
// Shared by: FastFloorDouble, FastCeilDouble
//------------------------------------------------------------------------------
procedure Benchmark_FastRoundDouble(const Profiler: IBindingProfiler);
type
  PBenchDoubleArray = ^TBenchDoubleArray;
  TBenchDoubleArray = array[0..BENCHMARK_ROUND_COUNT - 1] of Double;
var
  Values: PBenchDoubleArray;
  RawProc: Pointer;
  Proc: TFastRoundDoubleProc;
  i, Iter, Iterations, Acc: Integer;
begin
  GetMem(Values, BENCHMARK_ROUND_COUNT * SizeOf(Double));
  try
    for i := 0 to BENCHMARK_ROUND_COUNT - 1 do
      Values[i] := ((i and 2047) - 1024) * 0.375;

    Acc := 0;
    while Profiler.Next(RawProc, Iterations) do
    begin
      Proc := TFastRoundDoubleProc(RawProc);
      for Iter := 1 to Iterations do
        for i := 0 to BENCHMARK_ROUND_COUNT - 1 do
          Acc := Acc xor Proc(Values[i]);
    end;
    BenchmarkSinkI := Acc;
  finally
    FreeMem(Values);
  end;
end;

procedure RegisterBenchmarks;
begin
  LowLevelRegistry[@@FillLongWord].RegisterBenchmark(Benchmark_FillLongWord);
  LowLevelRegistry[@@FastTrunc].RegisterBenchmark(Benchmark_FastRoundSingle);
  LowLevelRegistry[@@FastRound].RegisterBenchmark(Benchmark_FastRoundSingle);
  LowLevelRegistry[@@FastFloorSingle].RegisterBenchmark(Benchmark_FastRoundSingle);
  LowLevelRegistry[@@FastFloorDouble].RegisterBenchmark(Benchmark_FastRoundDouble);
  LowLevelRegistry[@@FastCeilSingle].RegisterBenchmark(Benchmark_FastRoundSingle);
  LowLevelRegistry[@@FastCeilDouble].RegisterBenchmark(Benchmark_FastRoundDouble);
end;
{$ifend}


//------------------------------------------------------------------------------
//
//      Bindings
//
//------------------------------------------------------------------------------
procedure RegisterBindings;
begin
  {$WARN SYMBOL_EXPERIMENTAL OFF}

  LowLevelRegistry := NewRegistry('GR32_LowLevel');

  LowLevelRegistry.RegisterBinding(FID_FILLLONGWORD, @@FillLongWord, 'FillLongWord');
  LowLevelRegistry.RegisterBinding(FID_FAST_TRUNC, @@FastTrunc, 'FastTrunc');
  LowLevelRegistry.RegisterBinding(FID_FAST_ROUND, @@FastRound, 'FastRound');
  LowLevelRegistry.RegisterBinding(@@FastFloorSingle, 'FastFloorSingle');
  LowLevelRegistry.RegisterBinding(@@FastFloorDouble, 'FastFloorDouble');
  LowLevelRegistry.RegisterBinding(@@FastCeilSingle, 'FastCeilSingle');
  LowLevelRegistry.RegisterBinding(@@FastCeilDouble, 'FastCeilDouble');

{$if defined(BINDING_PROFILING)}
  RegisterBenchmarks;
{$ifend}

  LowLevelRegistry[@@FillLongWord].Add(         @FillLongWord_Pas,      [isPascal]).Name := 'FillLongWord_Pas';
  LowLevelRegistry[@@FastTrunc].Add(            @FastTrunc_Pas,         [isPascal]).Name := 'FastTrunc_Pas';
  LowLevelRegistry[@@FastRound].Add(            @FastRound_Pas,         [isPascal]).Name := 'FastRound_Pas';
  LowLevelRegistry[@@FastFloorSingle].Add(      @FastFloorSingle_Pas,   [isPascal]).Name := 'FastFloorSingle_Pas';
  LowLevelRegistry[@@FastFloorDouble].Add(      @FastFloorDouble_Pas,   [isPascal]).Name := 'FastFloorDouble_Pas';
  LowLevelRegistry[@@FastCeilSingle].Add(       @FastCeilSingle_Pas,    [isPascal]).Name := 'FastCeilSingle_Pas';
  LowLevelRegistry[@@FastCeilDouble].Add(       @FastCeilDouble_Pas,    [isPascal]).Name := 'FastCeilDouble_Pas';

{$if (not defined(PUREPASCAL))}
  LowLevelRegistry[@@FillLongWord].Add(         @FillLongWord_ASM,      [isAssembler]).Name := 'FillLongWord_ASM';
{$ifend}

{$if (not defined(PUREPASCAL)) and (not defined(OMIT_SSE2))}
  LowLevelRegistry[@@FillLongWord].Add(         @FillLongword_SSE2_Unrolled, [isSSE2], BindingPriorityWorse).Name := 'FillLongword_SSE2_Unrolled';
{$if defined(FPC) or (CompilerVersion >= 35.0)} // AVX supported from Delphi 11
  LowLevelRegistry[@@FillLongWord].Add(         @FillLongword_AVX2,     [isAVX2]).Name := 'FillLongword_AVX2';
{$ifend}
  LowLevelRegistry[@@FastTrunc].Add(            @FastTrunc_SSE2,        [isSSE2]).Name := 'FastTrunc_SSE2';
  LowLevelRegistry[@@FastRound].Add(            @FastRound_SSE41,       [isSSE41]).Name := 'FastRound_SSE41';
  LowLevelRegistry[@@FastFloorSingle].Add(      @FastFloorSingle_SSE41, [isSSE41]).Name := 'FastFloorSingle_SSE41';
  LowLevelRegistry[@@FastFloorDouble].Add(      @FastFloorDouble_SSE41, [isSSE41]).Name := 'FastFloorDouble_SSE41';
  LowLevelRegistry[@@FastCeilSingle].Add(       @FastCeilSingle_SSE41,  [isSSE41]).Name := 'FastCeilSingle_SSE41';
  LowLevelRegistry[@@FastCeilDouble].Add(       @FastCeilDouble_SSE41,  [isSSE41]).Name := 'FastCeilDouble_SSE41';

{$if defined(BENCHMARK)}
  LowLevelRegistry[@@FastTrunc].Add(            @SlowTrunc_SSE2, [isSSE2], BindingPriorityWorse).Name := 'SlowTrunc_SSE2';
{$ifend}
{$ifend}


{$if defined(BENCHMARK)}
  LowLevelRegistry[@@FastFloorSingle].Add(      @System.Math.Floor, [isReference], BindingPriorityWorse).Name := 'Math.Floor';
{$ifend}

  LowLevelRegistry.RebindAll;
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

initialization
  RegisterBindings;

end.
