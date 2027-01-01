unit GR32_BlendReference;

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
 * Contributor(s):
 *   Christian-W. Budde
 *      - 2011/07/07 - MMX Blendmodes
 *
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$I ..\..\Source\GR32.inc}

// Define UseLookupTables to have the reference implementations use the division and div255 lookup tables.
// This is not recommended as it would make the reference implementations replicate any errors caused by those tables.
{-$DEFINE UseLookupTables}

// Contrary to the documentation the result alpha of a Blend operation is either left as-is or set to $FF.
// Define BlendAlpha255 to have the result alpha forced to 255.
{$DEFINE BlendAlpha255}

// Define USE_DIV255 to have the reference implementations use the Div255 function instead of Round(x/255).
{-$define USE_DIV255}

uses
  SysUtils,
  GR32,
  GR32_Bindings,
  GR32_Blend;

function BlendReg_Reference(Foreground, Background: TColor32): TColor32;
procedure BlendMem_Reference(Foreground: TColor32; var Background: TColor32);
function BlendRegEx_Reference(Foreground, Background: TColor32; Master: Cardinal): TColor32;
procedure BlendMemEx_Reference(Foreground: TColor32; var Background: TColor32; Master: Cardinal);
procedure BlendLine_Reference(Source, Destination: PColor32; Count: Integer);
procedure BlendLineEx_Reference(Source, Destination: PColor32; Count: Integer; Master: Cardinal);
function BlendRegRGB_Reference(Foreground, Background: TColor32; Weights: Cardinal): TColor32;
procedure BlendMemRGB_Reference(Foreground: TColor32; var Background: TColor32; Weights: Cardinal);
procedure BlendLineRGB_Reference(Weights: Pointer; Destination: PColor32; Color: TColor32; Count: Integer);

function CombineReg_Reference(ForeGround, Background: TColor32; Weight: Cardinal): TColor32;
procedure CombineMem_Reference(ForeGround: TColor32; var Background: TColor32; Weight: Cardinal);
procedure CombineLine_Reference(Source, Destination: PColor32; Count: Integer; Weight: Cardinal);

function MergeReg_Reference(Foreground, Background: TColor32): TColor32;
procedure MergeMem_Reference(Foreground: TColor32; var Background: TColor32);
function MergeRegEx_Reference(Foreground, Background: TColor32; Master: Cardinal): TColor32;
procedure MergeMemEx_Reference(Foreground: TColor32; var Background: TColor32; Master: Cardinal);
procedure MergeLine_Reference(Source, Destination: PColor32; Count: Cardinal);
procedure MergeLineEx_Reference(Source, Destination: PColor32; Count: Cardinal; Master: Cardinal);

function ColorAdd_Reference(C1, C2: TColor32): TColor32;
function ColorSub_Reference(C1, C2: TColor32): TColor32;
function ColorMax_Reference(C1, C2: TColor32): TColor32;
function ColorMin_Reference(C1, C2: TColor32): TColor32;
function ColorDifference_Reference(C1, C2: TColor32): TColor32;
function ColorExclusion_Reference(C1, C2: TColor32): TColor32;
function ColorScreen_Reference(B, S: TColor32): TColor32;
function ColorModulate_Reference(Color1, Color2: TColor32): TColor32;
function LightenReg_Reference(Color: TColor32; Amount: Integer): TColor32;
function ColorScale_Reference(Color: TColor32; W: Cardinal): TColor32;
function ColorDiv_Reference(Color1, Color2: TColor32): TColor32;
function ColorDodge_Reference(B, S: TColor32): TColor32;
function ColorBurn_Reference(B, S: TColor32): TColor32;
function BlendColorAdd_Reference(C1, C2: TColor32): TColor32;
function BlendColorModulate_Reference(C1, C2: TColor32): TColor32;
procedure ScaleMems_Reference(Dst: PColor32; Count: Integer; Weight: Cardinal);

implementation

uses
  Math,
  GR32_LowLevel;

{$IFDEF UseLookupTables}
var
  GRcTable: array [Byte, Byte] of Byte;
  GDivTable: array [Byte, Byte] of Byte;
{$ENDIF}

const
  COne255th : Double = 1 / 255;

function BlendReg_Reference(Foreground, Background: TColor32): TColor32;
var
  ForegroundColor : TColor32Entry absolute Foreground;
  BackgroundColor : TColor32Entry absolute Background;
{$IFDEF UseLookupTables}
  AlphaForeground : PByteArray;
  AlphaBackground : PByteArray;
{$ELSE}
  Scale : array [0..1] of Double;
{$ENDIF}
begin
  if ForegroundColor.A = 0 then
  begin
    Result := Background;
    Exit;
  end;

  if ForegroundColor.A = $FF then
  begin
    Result := Foreground;
    Exit;
  end;

{$IFDEF UseLookupTables}
  AlphaForeground := @GDivTable[ForegroundColor.A];
  AlphaBackground := @GDivTable[not ForegroundColor.A];
{$ifdef BlendAlpha255}
  BackgroundColor.A := $FF;
{$else BlendAlpha255}
  BackgroundColor.A := AlphaForeground[ForegroundColor.A] + AlphaBackground[BackgroundColor.A];
{$endif BlendAlpha255}
  BackgroundColor.R := AlphaForeground[ForegroundColor.R] + AlphaBackground[BackgroundColor.R];
  BackgroundColor.G := AlphaForeground[ForegroundColor.G] + AlphaBackground[BackgroundColor.G];
  BackgroundColor.B := AlphaForeground[ForegroundColor.B] + AlphaBackground[BackgroundColor.B];
{$ELSE}
  Scale[0] := ForegroundColor.A * COne255th;
  Scale[1] := 1 - Scale[0];
{$ifdef BlendAlpha255}
  BackgroundColor.A := $FF;
{$else BlendAlpha255}
  BackgroundColor.A := EnsureRange(Round(Scale[1] * BackgroundColor.A + Scale[0] * ForegroundColor.A), 0, $FF);
{$endif BlendAlpha255}
  BackgroundColor.R := EnsureRange(Round(Scale[1] * BackgroundColor.R + Scale[0] * ForegroundColor.R), 0, $FF);
  BackgroundColor.G := EnsureRange(Round(Scale[1] * BackgroundColor.G + Scale[0] * ForegroundColor.G), 0, $FF);
  BackgroundColor.B := EnsureRange(Round(Scale[1] * BackgroundColor.B + Scale[0] * ForegroundColor.B), 0, $FF);
{$ENDIF}

  Result := Background;
end;

procedure BlendMem_Reference(Foreground: TColor32; var Background: TColor32);
var
  ForegroundColor : TColor32Entry absolute Foreground;
  BackgroundColor : TColor32Entry absolute Background;
{$IFDEF UseLookupTables}
  AlphaForeground : PByteArray;
  AlphaBackground : PByteArray;
{$ELSE}
  Scale : array [0..1] of Double;
{$ENDIF}
begin
  if ForegroundColor.A = 0 then
    Exit;

  if ForegroundColor.A = $FF then
  begin
    Background := Foreground;
    Exit;
  end;

{$IFDEF UseLookupTables}
  AlphaForeground := @GDivTable[ForegroundColor.A];
  AlphaBackground := @GDivTable[not ForegroundColor.A];
{$ifdef BlendAlpha255}
  BackgroundColor.A := $FF;
{$else BlendAlpha255}
  BackgroundColor.A := AlphaForeground[ForegroundColor.A] + AlphaBackground[BackgroundColor.A];
{$endif BlendAlpha255}
  BackgroundColor.R := AlphaForeground[ForegroundColor.R] + AlphaBackground[BackgroundColor.R];
  BackgroundColor.G := AlphaForeground[ForegroundColor.G] + AlphaBackground[BackgroundColor.G];
  BackgroundColor.B := AlphaForeground[ForegroundColor.B] + AlphaBackground[BackgroundColor.B];
{$ELSE}
  Scale[0] := ForegroundColor.A * COne255th;
  Scale[1] := 1.0 - Scale[0];
{$ifdef BlendAlpha255}
  BackgroundColor.A := $FF;
{$else BlendAlpha255}
  BackgroundColor.A := EnsureRange(Round(Scale[1] * BackgroundColor.A + Scale[0] * ForegroundColor.A), 0, $FF);
{$endif BlendAlpha255}
  BackgroundColor.R := EnsureRange(Round(Scale[1] * BackgroundColor.R + Scale[0] * ForegroundColor.R), 0, $FF);
  BackgroundColor.G := EnsureRange(Round(Scale[1] * BackgroundColor.G + Scale[0] * ForegroundColor.G), 0, $FF);
  BackgroundColor.B := EnsureRange(Round(Scale[1] * BackgroundColor.B + Scale[0] * ForegroundColor.B), 0, $FF);
{$ENDIF}
end;

function BlendRegEx_Reference(Foreground, Background: TColor32; Master: Cardinal): TColor32;
var
  ForegroundColor : TColor32Entry absolute Foreground;
  BackgroundColor : TColor32Entry absolute Background;
  MasterAlpha     : Byte absolute Master;
{$IFDEF UseLookupTables}
  AlphaForeground : PByteArray;
  AlphaBackground : PByteArray;
{$ELSE}
  Scale : array [0..1] of Double;
{$ENDIF}
begin
  if (ForegroundColor.A = 0) or (MasterAlpha = 0) then
  begin
    Result := Background;
    Exit;
  end;

  if (ForegroundColor.A = $FF) and (MasterAlpha = $FF) then
  begin
    Result := Foreground;
    Exit;
  end;

{$IFDEF UseLookupTables}
  AlphaForeground := @GDivTable[MasterAlpha];
  MasterAlpha := AlphaForeground[ForegroundColor.A];
  AlphaForeground := @GDivTable[MasterAlpha];
  AlphaBackground := @GDivTable[not MasterAlpha];

{$ifdef BlendAlpha255}
  BackgroundColor.A := $FF;
{$else BlendAlpha255}
  BackgroundColor.A := AlphaForeground[ForegroundColor.A] + AlphaBackground[BackgroundColor.A];
{$endif BlendAlpha255}
  BackgroundColor.R := AlphaForeground[ForegroundColor.R] + AlphaBackground[BackgroundColor.R];
  BackgroundColor.G := AlphaForeground[ForegroundColor.G] + AlphaBackground[BackgroundColor.G];
  BackgroundColor.B := AlphaForeground[ForegroundColor.B] + AlphaBackground[BackgroundColor.B];
{$ELSE}
  Scale[0] := MasterAlpha * ForegroundColor.A * Sqr(COne255th);
  Scale[1] := 1 - Scale[0];
{$ifdef BlendAlpha255}
  BackgroundColor.A := $FF;
{$else BlendAlpha255}
  BackgroundColor.A := EnsureRange(Round(Scale[1] * BackgroundColor.A + Scale[0] * ForegroundColor.A), 0, $FF);
{$endif BlendAlpha255}
  BackgroundColor.R := EnsureRange(Round(Scale[1] * BackgroundColor.R + Scale[0] * ForegroundColor.R), 0, $FF);
  BackgroundColor.G := EnsureRange(Round(Scale[1] * BackgroundColor.G + Scale[0] * ForegroundColor.G), 0, $FF);
  BackgroundColor.B := EnsureRange(Round(Scale[1] * BackgroundColor.B + Scale[0] * ForegroundColor.B), 0, $FF);
{$ENDIF}
  Result := Background;
end;

procedure BlendMemEx_Reference(Foreground: TColor32; var Background: TColor32; Master: Cardinal);
var
  ForegroundColor : TColor32Entry absolute Foreground;
  BackgroundColor : TColor32Entry absolute Background;
  MasterAlpha     : Byte absolute Master;
{$IFDEF UseLookupTables}
  AlphaForeground : PByteArray;
  AlphaBackground : PByteArray;
{$ELSE}
  Scale : array [0..1] of Double;
{$ENDIF}
begin
  if (MasterAlpha = 0) or (ForegroundColor.A = 0) then
    Exit;

  if (MasterAlpha = $FF) and (ForegroundColor.A = $FF) then
  begin
    Background := Foreground;
    Exit;
  end;

{$IFDEF UseLookupTables}
  AlphaForeground := @GDivTable[MasterAlpha];
  MasterAlpha := AlphaForeground[ForegroundColor.A];
  AlphaForeground := @GDivTable[MasterAlpha];
  AlphaBackground := @GDivTable[not MasterAlpha];

{$ifdef BlendAlpha255}
  BackgroundColor.A := $FF;
{$else BlendAlpha255}
  BackgroundColor.A := AlphaForeground[ForegroundColor.A] + AlphaBackground[BackgroundColor.A];
{$endif BlendAlpha255}
  BackgroundColor.R := AlphaForeground[ForegroundColor.R] + AlphaBackground[BackgroundColor.R];
  BackgroundColor.G := AlphaForeground[ForegroundColor.G] + AlphaBackground[BackgroundColor.G];
  BackgroundColor.B := AlphaForeground[ForegroundColor.B] + AlphaBackground[BackgroundColor.B];
{$ELSE}
  Scale[0] := MasterAlpha * ForegroundColor.A * Sqr(COne255th);
  Scale[1] := 1.0 - Scale[0];
{$ifdef BlendAlpha255}
  BackgroundColor.A := $FF;
{$else BlendAlpha255}
  BackgroundColor.A := EnsureRange(Round(Scale[1] * BackgroundColor.A + Scale[0] * ForegroundColor.A), 0, $FF);
{$endif BlendAlpha255}
  BackgroundColor.R := EnsureRange(Round(Scale[1] * BackgroundColor.R + Scale[0] * ForegroundColor.R), 0, $FF);
  BackgroundColor.G := EnsureRange(Round(Scale[1] * BackgroundColor.G + Scale[0] * ForegroundColor.G), 0, $FF);
  BackgroundColor.B := EnsureRange(Round(Scale[1] * BackgroundColor.B + Scale[0] * ForegroundColor.B), 0, $FF);
{$ENDIF}
end;

procedure BlendLine_Reference(Source, Destination: PColor32; Count: Integer);
begin
  while Count > 0 do
  begin
    BlendMem_Reference(Source^, Destination^);
    Inc(Source);
    Inc(Destination);
    Dec(Count);
  end;
end;

procedure BlendLineEx_Reference(Source, Destination: PColor32; Count: Integer; Master: Cardinal);
begin
  while Count > 0 do
  begin
    BlendMemEx_Reference(Source^, Destination^, Master);
    Inc(Source);
    Inc(Destination);
    Dec(Count);
  end;
end;

function BlendRegRGB_Reference(Foreground, Background: TColor32; Weights: Cardinal): TColor32;
begin
  Result := Background;
  BlendMemRGB_Reference(Foreground, Result, Weights);
end;

procedure BlendMemRGB_Reference(Foreground: TColor32; var Background: TColor32; Weights: Cardinal);
var
  ForegroundColor : TColor32Entry absolute Foreground;
  BackgroundColor : TColor32Entry absolute Background;
  WeightColor     : TColor32Entry absolute Weights;
begin
  // Blend contract: Background.A is assumed to be $FF.
  // Result.A = $FF if Background.A = $FF; Result.A is undefined if Background.A <> $FF.
  if (Weights and $00FFFFFF) = $00FFFFFF then
  begin
    Background := Foreground or $FF000000;
    Exit;
  end;

{$ifdef BlendAlpha255}
  BackgroundColor.A := $FF;
{$endif BlendAlpha255}
  BackgroundColor.R := Round((WeightColor.B * ForegroundColor.R + (255 - WeightColor.B) * BackgroundColor.R) * COne255th);
  BackgroundColor.G := Round((WeightColor.G * ForegroundColor.G + (255 - WeightColor.G) * BackgroundColor.G) * COne255th);
  BackgroundColor.B := Round((WeightColor.R * ForegroundColor.B + (255 - WeightColor.R) * BackgroundColor.B) * COne255th);
end;

procedure BlendLineRGB_Reference(Weights: Pointer; Destination: PColor32; Color: TColor32; Count: Integer);
var
  Weight: PByte;
begin
  Weight := Weights;
  while Count > 0 do
  begin
    BlendMemRGB_Reference(Color, Destination^, PCardinal(Weight)^);
    Inc(Weight, 3);
    Inc(Destination);
    Dec(Count);
  end;
end;

function CombineReg_Reference(ForeGround, Background: TColor32; Weight: Cardinal): TColor32;
var
  ForegroundColor : TColor32Entry absolute Foreground;
  BackgroundColor : TColor32Entry absolute Background;
{$IFDEF UseLookupTables}
  AlphaForeground : PByteArray;
  AlphaBackground : PByteArray;
{$ELSE}
{$ifndef USE_DIV255}
var
  ScaleFG: Double;
  ScaleBG: Double;
{$endif}
{$ENDIF}
begin
  if Weight = 0 then
  begin
    Result := Background;
    Exit;
  end;

  if Weight >= $FF then
  begin
    Result := ForeGround;
    Exit;
  end;

{$IFDEF UseLookupTables}
  AlphaForeground := @GDivTable[Weight];
  AlphaBackground := @GDivTable[255 - Weight];
  BackgroundColor.R := AlphaBackground[BackgroundColor.R] + AlphaForeground[ForegroundColor.R];
  BackgroundColor.G := AlphaBackground[BackgroundColor.G] + AlphaForeground[ForegroundColor.G];
  BackgroundColor.B := AlphaBackground[BackgroundColor.B] + AlphaForeground[ForegroundColor.B];
  BackgroundColor.A := AlphaBackground[BackgroundColor.A] + AlphaForeground[ForegroundColor.A];
{$ELSE}
{$ifdef USE_DIV255}
  BackgroundColor.A := Div255(SmallInt(Weight) * (ForegroundColor.A - BackgroundColor.A)) + BackgroundColor.A;
  BackgroundColor.B := Div255(SmallInt(Weight) * (ForegroundColor.B - BackgroundColor.B)) + BackgroundColor.B;
  BackgroundColor.G := Div255(SmallInt(Weight) * (ForegroundColor.G - BackgroundColor.G)) + BackgroundColor.G;
  BackgroundColor.R := Div255(SmallInt(Weight) * (ForegroundColor.R - BackgroundColor.R)) + BackgroundColor.R;
{$else USE_DIV255}
  ScaleFG := Weight * COne255th;
  ScaleBG := 1 - ScaleFG;
  BackgroundColor.R := EnsureRange(Round(ScaleBG * BackgroundColor.R + ScaleFG * ForegroundColor.R), 0, $FF);
  BackgroundColor.G := EnsureRange(Round(ScaleBG * BackgroundColor.G + ScaleFG * ForegroundColor.G), 0, $FF);
  BackgroundColor.B := EnsureRange(Round(ScaleBG * BackgroundColor.B + ScaleFG * ForegroundColor.B), 0, $FF);
  BackgroundColor.A := EnsureRange(Round(ScaleBG * BackgroundColor.A + ScaleFG * ForegroundColor.A), 0, $FF);
{$endif USE_DIV255}
{$ENDIF}

  Result := Background;
end;

procedure CombineMem_Reference(ForeGround: TColor32; var Background: TColor32; Weight: Cardinal);
var
  ForegroundColor : TColor32Entry absolute Foreground;
  BackgroundColor : TColor32Entry absolute Background;
{$IFDEF UseLookupTables}
  AlphaForeground : PByteArray;
  AlphaBackground : PByteArray;
{$ELSE}
{$ifndef USE_DIV255}
var
  ScaleFG: Double;
  ScaleBG: Double;
{$endif}
{$ENDIF}
begin
  if Weight = 0 then
    Exit;

  if Weight >= $FF then
  begin
    Background := ForeGround;
    Exit;
  end;

{$IFDEF UseLookupTables}
  AlphaForeground := @GDivTable[Weight];
  AlphaBackground := @GDivTable[255 - Weight];
  BackgroundColor.R := AlphaBackground[BackgroundColor.R] + AlphaForeground[ForegroundColor.R];
  BackgroundColor.G := AlphaBackground[BackgroundColor.G] + AlphaForeground[ForegroundColor.G];
  BackgroundColor.B := AlphaBackground[BackgroundColor.B] + AlphaForeground[ForegroundColor.B];
  BackgroundColor.A := AlphaBackground[BackgroundColor.A] + AlphaForeground[ForegroundColor.A];
{$ELSE}
{$ifdef USE_DIV255}
  BackgroundColor.A := Div255(SmallInt(Weight) * (ForegroundColor.A - BackgroundColor.A)) + BackgroundColor.A;
  BackgroundColor.B := Div255(SmallInt(Weight) * (ForegroundColor.B - BackgroundColor.B)) + BackgroundColor.B;
  BackgroundColor.G := Div255(SmallInt(Weight) * (ForegroundColor.G - BackgroundColor.G)) + BackgroundColor.G;
  BackgroundColor.R := Div255(SmallInt(Weight) * (ForegroundColor.R - BackgroundColor.R)) + BackgroundColor.R;
{$else USE_DIV255}
  ScaleFG := Weight * COne255th;
  ScaleBG := 1 - ScaleFG;
  BackgroundColor.R := EnsureRange(Round(ScaleBG * BackgroundColor.R + ScaleFG * ForegroundColor.R), 0, $FF);
  BackgroundColor.G := EnsureRange(Round(ScaleBG * BackgroundColor.G + ScaleFG * ForegroundColor.G), 0, $FF);
  BackgroundColor.B := EnsureRange(Round(ScaleBG * BackgroundColor.B + ScaleFG * ForegroundColor.B), 0, $FF);
  BackgroundColor.A := EnsureRange(Round(ScaleBG * BackgroundColor.A + ScaleFG * ForegroundColor.A), 0, $FF);
{$endif USE_DIV255}
{$ENDIF}
end;

procedure CombineLine_Reference(Source, Destination: PColor32; Count: Integer;
  Weight: Cardinal);
begin
  while Count > 0 do
  begin
    CombineMem(Source^, Destination^, Weight);
    Inc(Source);
    Inc(Destination);
    Dec(Count);
  end;
end;


function MergeReg_Reference(Foreground, Background: TColor32): TColor32;
var
  ForegroundColor  : TColor32Entry absolute Foreground;
  BackgroundColor  : TColor32Entry absolute Background;
  ResultColor      : TColor32Entry absolute Result;
{$IFDEF UseLookupTables}
  ForegroundWeight : PByteArray;
  BackgroundWeight : PByteArray;
  WeightAlpha      : Byte;
{$ELSE}
var
  Alpha : Double;
  Scale : Double;
  AlphaFG : Double;
//  AlphaBG : Double;
{$ENDIF}
begin
  if ForegroundColor.A = $FF then
    Result := Foreground
  else
  if ForegroundColor.A = $0 then
    Result := Background
  else
  if BackgroundColor.A = $0 then
    Result := Foreground
  else
  if BackgroundColor.A = $FF then
    Result := BlendReg_Reference(Foreground, Background)
  else
  begin
{$IFDEF UseLookupTables}
    ResultColor.A := GDivTable[ForegroundColor.A xor 255, BackgroundColor.A xor 255] xor 255;
    WeightAlpha := GRcTable[ResultColor.A, ForegroundColor.A];
    ForegroundWeight := @GDivTable[WeightAlpha];
    BackgroundWeight := @GDivTable[WeightAlpha xor $FF];
    ResultColor.R := ForegroundWeight[ForegroundColor.R] + BackgroundWeight[BackgroundColor.R];
    ResultColor.G := ForegroundWeight[ForegroundColor.G] + BackgroundWeight[BackgroundColor.G];
    ResultColor.B := ForegroundWeight[ForegroundColor.B] + BackgroundWeight[BackgroundColor.B];
{$ELSE}
    Alpha := 1.0 - (1.0 - ForegroundColor.A * COne255th) * (1.0 - BackgroundColor.A * COne255th);
    ResultColor.A := Round(255 * Alpha);

    if ResultColor.A = 0 then
      Scale := 0 // Even though we test for FG.A=BG.A=0 above this can occur due to rounding
    else
      Scale := 1 / Alpha;

    AlphaFG := ForegroundColor.A * COne255th;

    (*
      Given that:

        Ra = Fa + Ba * (1 - Fa)
        Rc = (Fa * (Fc - Bc * Ba) + Bc * Ba) / Ra

      ...can be rewritten as:

        Ra := 1 - (1 - Fa) * (1 - Ba);
        Wa := Fa / Ra;
        Rc := Bc + Wa * (Fc - Bc);

    *)

    (*
    This:

    AlphaBG := BackgroundColor.A * COne255th;
    ResultColor.R := Round(((AlphaFG * ForegroundColor.R) + (AlphaBG * (1 - AlphaFG) * BackgroundColor.R)) * Scale);
    ResultColor.G := Round(((AlphaFG * ForegroundColor.G) + (AlphaBG * (1 - AlphaFG) * BackgroundColor.G)) * Scale);
    ResultColor.B := Round(((AlphaFG * ForegroundColor.B) + (AlphaBG * (1 - AlphaFG) * BackgroundColor.B)) * Scale);

    becomes:
    *)

    Scale := AlphaFG * Scale;

    ResultColor.R := BackgroundColor.R + Round((ForegroundColor.R - BackgroundColor.R) * Scale);
    ResultColor.G := BackgroundColor.G + Round((ForegroundColor.G - BackgroundColor.G) * Scale);
    ResultColor.B := BackgroundColor.B + Round((ForegroundColor.B - BackgroundColor.B) * Scale);

{$ENDIF}
  end;
end;

procedure MergeMem_Reference(Foreground: TColor32; var Background: TColor32);
begin
  Background := MergeReg_Reference(Foreground, Background);
end;

procedure MergeLine_Reference(Source, Destination: PColor32; Count: Cardinal);
begin
  while Count > 0 do
  begin
    Destination^ := MergeReg_Reference(Source^, Destination^);
    Inc(Source);
    Inc(Destination);
    Dec(Count);
  end;
end;

procedure MergeLineEx_Reference(Source, Destination: PColor32; Count: Cardinal; Master: Cardinal);
begin
  while Count > 0 do
  begin
    Destination^ := MergeRegEx_Reference(Source^, Destination^, Master);
    Inc(Source);
    Inc(Destination);
    Dec(Count);
  end;
end;

function MergeRegEx_Reference(Foreground, Background: TColor32; Master: Cardinal): TColor32;
var
  TempColor       : TColor32Entry;
  ForegroundColor : TColor32Entry absolute Foreground;
  MasterAlpha     : Byte absolute Master;
begin
  TempColor.ARGB := Foreground;
  TempColor.A := Round(TempColor.A * MasterAlpha / 255);
  Result := MergeReg_Reference(TempColor.ARGB, Background);
end;

procedure MergeMemEx_Reference(Foreground: TColor32; var Background: TColor32; Master: Cardinal);
var
  TempColor       : TColor32Entry;
  ForegroundColor : TColor32Entry absolute Foreground;
  MasterAlpha     : Byte absolute Master;
begin
  TempColor.ARGB := Foreground;
  TempColor.A := Round(TempColor.A * MasterAlpha / 255);
  Background := MergeReg_Reference(TempColor.ARGB, Background);
end;


function ColorAdd_Reference(C1, C2: TColor32): TColor32;
var
  C1e: TColor32Entry absolute C1;
  C2e: TColor32Entry absolute C2;
  Res: TColor32Entry absolute Result;
begin
  Res.A := Min(Integer(C1e.A) + C2e.A, $FF);
  Res.R := Min(Integer(C1e.R) + C2e.R, $FF);
  Res.G := Min(Integer(C1e.G) + C2e.G, $FF);
  Res.B := Min(Integer(C1e.B) + C2e.B, $FF);
end;

function ColorSub_Reference(C1, C2: TColor32): TColor32;
var
  C1e: TColor32Entry absolute C1;
  C2e: TColor32Entry absolute C2;
  Res: TColor32Entry absolute Result;
begin
  Res.A := Max(Integer(C1e.A) - C2e.A, 0);
  Res.R := Max(Integer(C1e.R) - C2e.R, 0);
  Res.G := Max(Integer(C1e.G) - C2e.G, 0);
  Res.B := Max(Integer(C1e.B) - C2e.B, 0);
end;

function ColorMax_Reference(C1, C2: TColor32): TColor32;
var
  C1e: TColor32Entry absolute C1;
  C2e: TColor32Entry absolute C2;
  Res: TColor32Entry absolute Result;
begin
  Res.A := Max(C1e.A, C2e.A);
  Res.R := Max(C1e.R, C2e.R);
  Res.G := Max(C1e.G, C2e.G);
  Res.B := Max(C1e.B, C2e.B);
end;

function ColorMin_Reference(C1, C2: TColor32): TColor32;
var
  C1e: TColor32Entry absolute C1;
  C2e: TColor32Entry absolute C2;
  Res: TColor32Entry absolute Result;
begin
  Res.A := Min(C1e.A, C2e.A);
  Res.R := Min(C1e.R, C2e.R);
  Res.G := Min(C1e.G, C2e.G);
  Res.B := Min(C1e.B, C2e.B);
end;

function ColorDifference_Reference(C1, C2: TColor32): TColor32;
var
  C1e: TColor32Entry absolute C1;
  C2e: TColor32Entry absolute C2;
  Res: TColor32Entry absolute Result;
begin
  Res.A := Abs(Integer(C1e.A) - C2e.A);
  Res.R := Abs(Integer(C1e.R) - C2e.R);
  Res.G := Abs(Integer(C1e.G) - C2e.G);
  Res.B := Abs(Integer(C1e.B) - C2e.B);
end;

function ColorExclusion_Reference(C1, C2: TColor32): TColor32;
var
  C1e: TColor32Entry absolute C1;
  C2e: TColor32Entry absolute C2;
  Res: TColor32Entry absolute Result;
begin
  Res.A := EnsureRange(Round(C1e.A + C2e.A - 2.0 * C1e.A * C2e.A * COne255th), 0, $FF);
  Res.R := EnsureRange(Round(C1e.R + C2e.R - 2.0 * C1e.R * C2e.R * COne255th), 0, $FF);
  Res.G := EnsureRange(Round(C1e.G + C2e.G - 2.0 * C1e.G * C2e.G * COne255th), 0, $FF);
  Res.B := EnsureRange(Round(C1e.B + C2e.B - 2.0 * C1e.B * C2e.B * COne255th), 0, $FF);
end;

function ColorScreen_Reference(B, S: TColor32): TColor32;
var
  Be: TColor32Entry absolute B;
  Se: TColor32Entry absolute S;
  Res: TColor32Entry absolute Result;
begin
  Res.A := EnsureRange(Round(Be.A + Se.A - Be.A * Se.A * COne255th), 0, $FF);
  Res.R := EnsureRange(Round(Be.R + Se.R - Be.R * Se.R * COne255th), 0, $FF);
  Res.G := EnsureRange(Round(Be.G + Se.G - Be.G * Se.G * COne255th), 0, $FF);
  Res.B := EnsureRange(Round(Be.B + Se.B - Be.B * Se.B * COne255th), 0, $FF);
end;

function BlendColorAdd_Reference(C1, C2: TColor32): TColor32;
var
  C1e: TColor32Entry absolute C1;
  C2e: TColor32Entry absolute C2;
  Res: TColor32Entry absolute Result;
  Wa, InvWa: Integer;
begin
  Wa := C1e.A;
  InvWa := 255 - Wa;
  Res.A := EnsureRange(Round((Min(Integer(C1e.A) + C2e.A, $FF) * Wa + C2e.A * InvWa) * COne255th), 0, $FF);
  Res.R := EnsureRange(Round((Min(Integer(C1e.R) + C2e.R, $FF) * Wa + C2e.R * InvWa) * COne255th), 0, $FF);
  Res.G := EnsureRange(Round((Min(Integer(C1e.G) + C2e.G, $FF) * Wa + C2e.G * InvWa) * COne255th), 0, $FF);
  Res.B := EnsureRange(Round((Min(Integer(C1e.B) + C2e.B, $FF) * Wa + C2e.B * InvWa) * COne255th), 0, $FF);
end;

function BlendColorModulate_Reference(C1, C2: TColor32): TColor32;
var
  C1e: TColor32Entry absolute C1;
  C2e: TColor32Entry absolute C2;
  Res: TColor32Entry absolute Result;
  Wa, InvWa: Integer;
  Ta, Tr, Tg, Tb: Integer;
begin
  Wa := C1e.A;
  InvWa := 255 - Wa;
  Ta := Round(C1e.A * C2e.A * COne255th);
  Tr := Round(C1e.R * C2e.R * COne255th);
  Tg := Round(C1e.G * C2e.G * COne255th);
  Tb := Round(C1e.B * C2e.B * COne255th);
  Res.A := EnsureRange(Round((Ta * Wa + C2e.A * InvWa) * COne255th), 0, $FF);
  Res.R := EnsureRange(Round((Tr * Wa + C2e.R * InvWa) * COne255th), 0, $FF);
  Res.G := EnsureRange(Round((Tg * Wa + C2e.G * InvWa) * COne255th), 0, $FF);
  Res.B := EnsureRange(Round((Tb * Wa + C2e.B * InvWa) * COne255th), 0, $FF);
end;

// Scales RGB channels by Weight (0..255), leaving Alpha unchanged.
procedure ScaleMems_Reference(Dst: PColor32; Count: Integer; Weight: Cardinal);
var
  C: TColor32Entry;
begin
  if (Count <= 0) or (Weight >= 255) then
    Exit;

  while Count > 0 do
  begin
    C.ARGB := Dst^;
    C.R := Round(C.R * Weight * COne255th);
    C.G := Round(C.G * Weight * COne255th);
    C.B := Round(C.B * Weight * COne255th);
    Dst^ := C.ARGB;
    Inc(Dst);
    Dec(Count);
  end;
end;

function ColorModulate_Reference(Color1, Color2: TColor32): TColor32;
var
  Color1Entry : TColor32Entry absolute Color1;
  Color2Entry : TColor32Entry absolute Color2;
  ResultColor : TColor32Entry absolute Result;
begin
  ResultColor.A := Round(Color1Entry.A * Color2Entry.A * COne255th);
  ResultColor.R := Round(Color1Entry.R * Color2Entry.R * COne255th);
  ResultColor.G := Round(Color1Entry.G * Color2Entry.G * COne255th);
  ResultColor.B := Round(Color1Entry.B * Color2Entry.B * COne255th);
end;

function LightenReg_Reference(Color: TColor32; Amount: Integer): TColor32;
var
  ColorEntry  : TColor32Entry absolute Color;
  ResultColor : TColor32Entry absolute Result;
begin
  ResultColor.A := ColorEntry.A;
  ResultColor.R := EnsureRange(Int64(ColorEntry.R) + Amount, 0, $FF);
  ResultColor.G := EnsureRange(Int64(ColorEntry.G) + Amount, 0, $FF);
  ResultColor.B := EnsureRange(Int64(ColorEntry.B) + Amount, 0, $FF);
end;

// Rc = Min(Round(Cc * W / 255), 255): W = 255 is no change, W > 255 makes the color brighter
function ColorScale_Reference(Color: TColor32; W: Cardinal): TColor32;
var
  ColorEntry  : TColor32Entry absolute Color;
  ResultColor : TColor32Entry absolute Result;
begin
  ResultColor.A := Min(Round(ColorEntry.A * Int64(W) / 255), $FF);
  ResultColor.R := Min(Round(ColorEntry.R * Int64(W) / 255), $FF);
  ResultColor.G := Min(Round(ColorEntry.G * Int64(W) / 255), $FF);
  ResultColor.B := Min(Round(ColorEntry.B * Int64(W) / 255), $FF);
end;

// Rc = Min(Round(255 * C2c / C1c), 255), ties rounded up; C1c = 0 gives 255
function ColorDiv_Reference(Color1, Color2: TColor32): TColor32;

  function DivChannel(C1c, C2c: Integer): Byte;
  begin
    if C2c >= C1c then
      Result := $FF
    else
      Result := (510 * C2c + C1c) div (2 * C1c);
  end;

var
  Color1Entry : TColor32Entry absolute Color1;
  Color2Entry : TColor32Entry absolute Color2;
  ResultColor : TColor32Entry absolute Result;
begin
  ResultColor.A := DivChannel(Color1Entry.A, Color2Entry.A);
  ResultColor.R := DivChannel(Color1Entry.R, Color2Entry.R);
  ResultColor.G := DivChannel(Color1Entry.G, Color2Entry.G);
  ResultColor.B := DivChannel(Color1Entry.B, Color2Entry.B);
end;

// Bc = 0: 0; Bc >= Ac: 255; else Round(255 * Bc / Ac), ties rounded up
function DivCore_Reference(Ac, Bc: Integer): Integer;
begin
  if Bc = 0 then
    Result := 0
  else
  if Bc >= Ac then
    Result := $FF
  else
    Result := (510 * Bc + Ac) div (2 * Ac);
end;

// Rc = 0 when Bc = 0, else Min(Round(255 * Bc / (255 - Sc)), 255)
function ColorDodge_Reference(B, S: TColor32): TColor32;
var
  BEntry      : TColor32Entry absolute B;
  SEntry      : TColor32Entry absolute S;
  ResultColor : TColor32Entry absolute Result;
begin
  ResultColor.A := DivCore_Reference(255 - SEntry.A, BEntry.A);
  ResultColor.R := DivCore_Reference(255 - SEntry.R, BEntry.R);
  ResultColor.G := DivCore_Reference(255 - SEntry.G, BEntry.G);
  ResultColor.B := DivCore_Reference(255 - SEntry.B, BEntry.B);
end;

// Rc = 255 when Bc = 255, else 255 - Min(Round(255 * (255 - Bc) / Sc), 255)
function ColorBurn_Reference(B, S: TColor32): TColor32;
var
  BEntry      : TColor32Entry absolute B;
  SEntry      : TColor32Entry absolute S;
  ResultColor : TColor32Entry absolute Result;
begin
  ResultColor.A := 255 - DivCore_Reference(SEntry.A, 255 - BEntry.A);
  ResultColor.R := 255 - DivCore_Reference(SEntry.R, 255 - BEntry.R);
  ResultColor.G := 255 - DivCore_Reference(SEntry.G, 255 - BEntry.G);
  ResultColor.B := 255 - DivCore_Reference(SEntry.B, 255 - BEntry.B);
end;


{ Global Functions }

{$IFDEF UseLookupTables}
procedure CreateTables;
var
  I, J : Integer;
begin
  for J := 0 to 255 do
    for I := 0 to 255 do
    begin
      GDivTable[I, J] := Round(I * J * COne255th);
      if I > 0 then
        GRcTable[I, J] := Round(J * 255 / I)
      else
        GRcTable[I, J] := 0;
    end;
end;

procedure FreeTables;
begin
end;
{$ENDIF}

{$IFDEF UseLookupTables}
initialization
  CreateTables;

finalization
  FreeTables;
{$ENDIF}

end.
