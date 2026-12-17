unit GR32.Text.Win;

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
 * Alternatively, the contents of this file may be used under the terms of
 * Free Pascal modified version of the GNU Lesser General Public License
 * Version 2.1 (the "FPC modified LGPL License"), in which case the provisions
 * of this license are applicable instead of those above.
 * Please see the file LICENSE.txt for additional information concerning this
 * license.
 *
 * The Original Code is Delphi/Windows text vectorization utilities for Graphics32
 *
 * The Initial Developer of the Original Code is
 * Mattias Andersson <mattias@centaurix.com>
 *
 * Portions created by the Initial Developer are Copyright (C) 2012
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

//------------------------------------------------------------------------------
//
//      Font provider for Windows platform
//
//------------------------------------------------------------------------------
//
//      This unit should be considered internal to Graphics32.
//
//      Use the corresponding functions in the backend instead.
//
//------------------------------------------------------------------------------

uses
  Windows,
  Types,
  Graphics,

  GR32,
  GR32_Paths,
  GR32.Text.Types,
  GR32.Text.Layout,
  GR32.Text.FontFace,
  GR32.Text.Cache,
  GR32.Text.Win.GDI,
  GR32.Text.Win.DirectWrite;

type
  TFontData = GR32.Text.Win.GDI.TFontData;
  IFontItem = GR32.Text.Win.GDI.IFontItem;
  TFontFace32 = GR32.Text.Win.GDI.TGDIFontFace32;


//------------------------------------------------------------------------------
//
//      Windows Text Provider Selection
//
//------------------------------------------------------------------------------
type
  TWindowsTextProvider = (
    wtpAuto,            // Default: DirectWrite primary, automatic fallback to Uniscribe + GDI
    wtpDirectWrite,     // Force DirectWrite (raises if unavailable)
    wtpUniscribeGDI     // Force Uniscribe + GDI
  );

function GetWindowsTextProvider: TWindowsTextProvider;
procedure SetWindowsTextProvider(AProvider: TWindowsTextProvider);


//------------------------------------------------------------------------------
//
//      TFontFaceProvider
//
//------------------------------------------------------------------------------
// Implements IFontFaceProvider32 for Windows
//------------------------------------------------------------------------------
type
  TFontFaceProvider = class(TInterfacedObject, IFontFaceProvider32)
  private
    // IFontFaceProvider32
    function CreateFontFace(AFont: TFont): IFontFace32;
  end;


//------------------------------------------------------------------------------
//
//      Text functions for Windows
//
//------------------------------------------------------------------------------
type
  TextToolsWin = record
    class function CreateFontFace(AFont: HFont): IFontFace32; static;
    class function CreateShaper(const AFontFace: IFontFace32 = nil): ITextShaper32; static;
    class procedure CreateFontFaceAndShaper(AFont: HFont; out AFontFace: IFontFace32; out AShaper: ITextShaper32); static;
    class function ShapeText(AFont: HFont; const AText: string; const ALayout: TTextLayout; out ARun: TShapedGlyphRun32): Boolean; static;
    class procedure ShapedGlyphsToPath(AFont: HFont; APath: TCustomPath; const X, Y: TFloat; const ARun: TShapedGlyphRun32); static;

    class procedure TextToPath(AFont: HFont; APath: TCustomPath; const ARect: TFloatRect; const AText: string; AFlags: Cardinal = 0); overload; static;
    class procedure TextToPath(AFont: HFont; APath: TCustomPath; const ARect: TFloatRect; const AText: string; const ALayout: TTextLayout); overload; static;

    class function TextToPolyPolygon(AFont: HFont; const ARect: TFloatRect; const AText: string; AFlags: Cardinal = 0): TArrayOfArrayOfFloatPoint; static; deprecated;

    class function MeasureText(AFont: HFont; const ARect: TFloatRect; const AText: string; AFlags: Cardinal = 0): TFloatRect; overload; static;
    class function MeasureText(AFont: HFont; const ARect: TFloatRect; const AText: string; const ALayout: TTextLayout): TFloatRect; overload; static;

    class function GetFontFaceMetrics(AFont: HFont; const ATextLayout: TTextLayout; var AFontFaceMetrics: TFontFaceMetrics32): boolean; static;
    class function GetGlyphMetrics(AFont: HFont; const Text: string; var GlyphMetrics: TGlyphStringMetrics32): boolean; static;
    class function GetCodepointKerningPair(AFont: HFont; FirstCodepoint, SecondCodepoint: Cardinal): Single; static;
    class function GetCodepointKerningPairs(AFont: HFont; const Codepoints: TCodepointString): TGlyphStringKerning; static;
    class function GetGlyphKerningPair(AFont: HFont; FirstGlyph, SecondGlyph: Cardinal): Single; static;
    class function GetGlyphKerningPairs(AFont: HFont; const Glyphs: TGlyphString): TGlyphStringKerning; static;
  end;


//------------------------------------------------------------------------------

{$ifdef IGNORE_HINTING_DEPRECATED}
const
{$else}
var
{$endif}
  UseHinting: Boolean = False {$ifndef IGNORE_HINTING_DEPRECATED}deprecated 'Hinting is no longer supported. See IGNORE_HINTING_DEPRECATED in GR32.inc'{$endif};



//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  SysUtils,
  GR32.Text.Unicode;

var
  GWindowsTextProvider: TWindowsTextProvider = wtpAuto;

function GetWindowsTextProvider: TWindowsTextProvider;
begin
  Result := GWindowsTextProvider;
end;

procedure SetWindowsTextProvider(AProvider: TWindowsTextProvider);
begin
  GWindowsTextProvider := AProvider;
end;


//------------------------------------------------------------------------------
//
//      TextToolsWin
//
//------------------------------------------------------------------------------
class procedure TextToolsWin.CreateFontFaceAndShaper(AFont: HFont; out AFontFace: IFontFace32; out AShaper: ITextShaper32);
begin
  case GWindowsTextProvider of
    wtpDirectWrite:
      begin
        AFontFace := TDWriteFontFace32.Create(AFont);
        AShaper := TDWriteTextShaper32.Create;
      end;

    wtpUniscribeGDI:
      begin
        AFontFace := TGDIFontFace32.Create(AFont);
        AShaper := TUniscribeTextShaper32.Create;
      end;
  else
    // wtpAuto: DirectWrite primary with transparent per-font fallback to Uniscribe + GDI
    if TDWriteFontFace32.TryCreate(AFont, AFontFace) then
      AShaper := TDWriteTextShaper32.Create
    else
    begin
      AFontFace := TGDIFontFace32.Create(AFont);
      AShaper := TUniscribeTextShaper32.Create;
    end;
  end;
end;

class function TextToolsWin.CreateFontFace(AFont: HFont): IFontFace32;
var
  Shaper: ITextShaper32;
begin
  CreateFontFaceAndShaper(AFont, Result, Shaper);
end;

class function TextToolsWin.CreateShaper(const AFontFace: IFontFace32): ITextShaper32;
begin
  if (AFontFace <> nil) then
  begin
    if (AFontFace is TDWriteFontFace32) then
      Exit(TDWriteTextShaper32.Create);
    if (AFontFace is TGDIFontFace32) then
      Exit(TUniscribeTextShaper32.Create);
  end;

  case GWindowsTextProvider of
    wtpDirectWrite:
      Result := TDWriteTextShaper32.Create;
    wtpUniscribeGDI:
      Result := TUniscribeTextShaper32.Create;
  else
    if IsDirectWriteAvailable then
      Result := TDWriteTextShaper32.Create
    else
      Result := TUniscribeTextShaper32.Create;
  end;
end;

class function TextToolsWin.ShapeText(AFont: HFont; const AText: string; const ALayout: TTextLayout; out ARun: TShapedGlyphRun32): Boolean;
var
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  TextUTF16: UnicodeString;
begin
  CreateFontFaceAndShaper(AFont, FontFace, Shaper);
  TextUTF16 := Graphics32Unicode.ToUTF16(AText);
  Result := Shaper.ShapeText(FontFace, TextUTF16, 1, Length(TextUTF16), ALayout, ARun);
end;

class procedure TextToolsWin.ShapedGlyphsToPath(AFont: HFont; APath: TCustomPath; const X, Y: TFloat; const ARun: TShapedGlyphRun32);
var
  FontFace: IFontFace32;
  Metrics: TGlyphMetrics32;
  PenX: TFloat;
  i: Integer;
begin
  if (APath = nil) or (Length(ARun.Glyphs) = 0) then
    Exit;

  if (ARun.FontFace = nil) or (not Supports(ARun.FontFace, IFontFace32, FontFace)) then
    FontFace := CreateFontFace(AFont);

  PenX := X;
  FontFace.BeginSession;
  try
    APath.BeginUpdate;
    try
      for i := 0 to High(ARun.Glyphs) do
      begin
        FontFace.GetGlyphOutline(ARun.Glyphs[i].GlyphID, Metrics, APath,
          PenX + ARun.Glyphs[i].AdvanceOffset,
          Y - ARun.Glyphs[i].AscenderOffset);
        PenX := PenX + ARun.Glyphs[i].AdvanceX;
      end;
    finally
      APath.EndUpdate;
    end;
  finally
    FontFace.EndSession;
  end;
end;

class procedure TextToolsWin.TextToPath(AFont: HFont; APath: TCustomPath; const ARect: TFloatRect; const AText: string; const ALayout: TTextLayout);
var
  R: TFloatRect;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
begin
  CreateFontFaceAndShaper(AFont, FontFace, Shaper);

  FontFace.BeginSession;

  R := ARect;

  LayoutEngine.TextToPath(FontFace, Shaper, APath, R, AText, ALayout);

  FontFace.EndSession;
end;

class procedure TextToolsWin.TextToPath(AFont: HFont; APath: TCustomPath; const ARect: TFloatRect; const AText: string; AFlags: Cardinal);
var
  TextLayout: TTextLayout;
begin
  TextLayout := DefaultTextLayout;
  TextFlagsToLayout(AFlags, TextLayout);

  TextToPath(AFont, APath, ARect, AText, TextLayout);
end;

//------------------------------------------------------------------------------

class function TextToolsWin.GetGlyphKerningPair(AFont: HFont; FirstGlyph, SecondGlyph: Cardinal): Single;
begin
  // At the moment we don't support glyphs, only codepoints
  Result := GetCodepointKerningPair(AFont, FirstGlyph, SecondGlyph);
end;

class function TextToolsWin.GetGlyphKerningPairs(AFont: HFont; const Glyphs: TGlyphString): TGlyphStringKerning;
begin
  // At the moment we don't support glyphs, only codepoints
  Result := GetCodepointKerningPairs(AFont, Glyphs);
end;

class function TextToolsWin.GetCodepointKerningPair(AFont: HFont; FirstCodepoint, SecondCodepoint: Cardinal): Single;
var
  FontFace: IFontFace32;
begin
  FontFace := TFontFace32.Create(AFont);
  Result := FontFace.GetKerning(FirstCodepoint, SecondCodepoint);
end;

class function TextToolsWin.GetCodepointKerningPairs(AFont: HFont; const Codepoints: TCodepointString): TGlyphStringKerning;
var
  FontFace: IFontFace32;
  i: integer;
begin
  if (Length(Codepoints) < 2) then
  begin
    SetLength(Result, 0);
    Exit;
  end;

  FontFace := TFontFace32.Create(AFont);
  SetLength(Result, Length(Codepoints)-1);
  for i := 0 to High(Result) do
    Result[i] := FontFace.GetKerning(Codepoints[i], Codepoints[i+1]);
end;

//------------------------------------------------------------------------------

class function TextToolsWin.GetFontFaceMetrics(AFont: HFont; const ATextLayout: TTextLayout;
  var AFontFaceMetrics: TFontFaceMetrics32): boolean;
var
  FontFace: IFontFace32;
begin
  FontFace := CreateFontFace(AFont);

  Result := FontFace.GetFontFaceMetrics(ATextLayout, AFontFaceMetrics);
end;

//------------------------------------------------------------------------------

class function TextToolsWin.GetGlyphMetrics(AFont: HFont; const Text: string; var GlyphMetrics: TGlyphStringMetrics32): boolean;
var
  FontFace: IFontFace32;
  CodePoints: TCodePoints;
  Glyphs: TGlyphString;
  i: integer;
begin
  Result := False;

  CodePoints := Graphics32Unicode.UTF16ToUTF32(Graphics32Unicode.ToUTF16(Text));
  if (Length(CodePoints) = 0) then
  begin
    SetLength(GlyphMetrics, 0);
    Exit;
  end;

  FontFace := CreateFontFace(AFont);
  FontFace.GetGlyphIDs(CodePoints, Glyphs);

  SetLength(GlyphMetrics, Length(Glyphs));
  for i := 0 to High(Glyphs) do
  begin
    if (FontFace.GetGlyphMetrics(Glyphs[i], GlyphMetrics[i])) then
      Result := Result or GlyphMetrics[i].Valid
    else
      GlyphMetrics[i].Valid := False;
  end;
end;

//------------------------------------------------------------------------------

class function TextToolsWin.MeasureText(AFont: HFont; const ARect: TFloatRect; const AText: string; const ALayout: TTextLayout): TFloatRect;
var
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
begin
  Result := ARect;

  CreateFontFaceAndShaper(AFont, FontFace, Shaper);

  LayoutEngine.TextToPath(FontFace, Shaper, nil, Result, AText, ALayout);
end;

class function TextToolsWin.MeasureText(AFont: HFont; const ARect: TFloatRect; const AText: string; AFlags: Cardinal): TFloatRect;
var
  TextLayout: TTextLayout;
begin
  TextLayout := DefaultTextLayout;
  TextFlagsToLayout(AFlags, TextLayout);

  Result := MeasureText(AFont, ARect, AText, TextLayout);
end;

//------------------------------------------------------------------------------

class function TextToolsWin.TextToPolyPolygon(AFont: HFont; const ARect: TFloatRect; const AText: string; AFlags: Cardinal): TArrayOfArrayOfFloatPoint;
var
  Path: TFlattenedPath;
begin
  Path := TFlattenedPath.Create;
  try

    TextToPath(AFont, Path, ARect, AText, AFlags);
    Result := Path.Path;

  finally
    Path.Free;
  end;
end;


//------------------------------------------------------------------------------
//
//      TFontFaceProvider
//
//------------------------------------------------------------------------------
function TFontFaceProvider.CreateFontFace(AFont: TFont): IFontFace32;
begin
  Result := TextToolsWin.CreateFontFace(AFont.Handle);
end;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

initialization

  EnableGlyphCache;

end.
