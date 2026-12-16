unit GR32.Text.FontFace;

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
 * The Original Code is Text Layout Engine for Graphics32
 *
 * The Initial Developer of the Original Code is Anders Melander
 *
 * Portions created by the Initial Developer are Copyright (C) 2025
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

uses
  Generics.Defaults,
  Graphics,
  GR32_Paths,
  GR32.Text.Types;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//
//      Platform independent font API
//
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------


//------------------------------------------------------------------------------
//
//      TFontKey
//
//------------------------------------------------------------------------------
// A font key is used to uniquely identify a font face, sans size, for example
// as a dictionary key.
//------------------------------------------------------------------------------
type
  TFontKey = TArray<byte>;


//------------------------------------------------------------------------------
//
//      IFontFace32
//
//------------------------------------------------------------------------------
// Wraps a font face.
// The platform layer must provide a concrete implementation.
//
// Note: All AGlyph parameters on IFontFace32 are strictly font Glyph IDs
// (0..65535, where 0 is .notdef), never Unicode codepoints.
//------------------------------------------------------------------------------
type
  IFontFace32 = interface
    ['{D7E4A651-8A3F-4D62-9F8E-3B2C1D0E5A94}']
    procedure BeginSession;
    procedure EndSession;

    function GetFontFaceMetrics(const ATextLayout: TTextLayout; var AFontFaceMetrics: TFontFaceMetrics32): boolean;

    // Map nominal Unicode UCS-4 codepoints to font Glyph IDs (cmap lookup, unshaped).
    // Returns 0 (.notdef) if the codepoint is missing from the font.
    function GetGlyphID(ACodePoint: Cardinal): Cardinal;
    function GetGlyphIDs(const ACodePoints: TCodepointString; out AGlyphs: TGlyphString): boolean;

    // AGlyph MUST be a font Glyph ID (not a Unicode codepoint).
    function GetGlyphMetrics(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32): boolean;
    function GetGlyphOutline(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32; APath: TCustomPath; OffsetX: Single = 0; OffsetY: Single = 0): boolean;
    function GetKerning(AFirstGlyph, ASecondGlyph: Cardinal): Single;
  end;


//------------------------------------------------------------------------------
//
//      ITextShaper32
//
//------------------------------------------------------------------------------
// Shapes a UTF-16 text slice into positioned font glyphs and clusters.
// The platform layer provides OpenType-capable implementations (e.g. DirectWrite
// and Uniscribe on Windows).
//------------------------------------------------------------------------------
type
  ITextShaper32 = interface
    ['{58C4E912-3F1B-4C7A-A6D4-91E20B7C4F83}']
    // Shapes a single-paragraph UTF-16 slice [AStartIndex .. AStartIndex + ALength - 1]
    // (1-based indexing into AText) using AFontFace and ATextLayout.
    function ShapeText(const AFontFace: IFontFace32; const AText: UnicodeString;
      AStartIndex, ALength: Integer; const ATextLayout: TTextLayout;
      out ARun: TShapedGlyphRun32): boolean;
  end;


//------------------------------------------------------------------------------
//
//      TNominalTextShaper32
//
//------------------------------------------------------------------------------
// Platform-independent 1:1 nominal cmap bootstrap shaper.
// Maps each Unicode codepoint directly via IFontFace32.GetGlyphID and
// IFontFace32.GetGlyphMetrics without OpenType GSUB/GPOS shaping.
//------------------------------------------------------------------------------
type
  TNominalTextShaper32 = class(TInterfacedObject, ITextShaper32)
  public
    function ShapeText(const AFontFace: IFontFace32; const AText: UnicodeString;
      AStartIndex, ALength: Integer; const ATextLayout: TTextLayout;
      out ARun: TShapedGlyphRun32): boolean;
  end;


//------------------------------------------------------------------------------
//
//      IFontFaceProvider32
//
//------------------------------------------------------------------------------
// A font face provider.
// The platform layer must provide a concrete implementation.
//------------------------------------------------------------------------------
type
  IFontFaceProvider32 = interface
    ['{62B072F5-7FCC-41AA-A04E-ED82B90C1F75}']
    function CreateFontFace(AFont: TFont): IFontFace32;
  end;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  Character,
  GR32.Text.Unicode;

{$ifndef FPC}
function NominalGetUnicodeCategory(ACodePoint: Cardinal): TUnicodeCategory; {$ifdef UseInlining}inline;{$endif}
begin
  Result := Char(ACodePoint).GetUnicodeCategory;
end;
{$else}
function NominalGetUnicodeCategory(ACodePoint: Cardinal): TUnicodeCategory; {$ifdef UseInlining}inline;{$endif}
begin
  Result := TCharacter.GetUnicodeCategory(UnicodeChar(ACodePoint));
end;
{$endif}

{ TNominalTextShaper32 }

function TNominalTextShaper32.ShapeText(const AFontFace: IFontFace32;
  const AText: UnicodeString; AStartIndex, ALength: Integer;
  const ATextLayout: TTextLayout; out ARun: TShapedGlyphRun32): boolean;
var
  EndIndex: Integer;
  TextPos: Integer;
  ClusterStart: Integer;
  CodePoint: TCodePoint;
  GlyphID: Cardinal;
  Metrics: TGlyphMetrics32;
  Count: Integer;
  Category: TUnicodeCategory;
  IsSpace: Boolean;
  BreakCat: TTextBreakCategory;
  i: Integer;
  Kern: Single;
  CodePoints: TCodepointString;
begin
  ARun := Default(TShapedGlyphRun32);
  ARun.FontFace := AFontFace;
  ARun.IsRightToLeft := False;

  if (AFontFace = nil) or (ALength <= 0) or (AStartIndex < 1) or (AStartIndex > Length(AText)) then
    Exit(True);

  EndIndex := AStartIndex + ALength - 1;
  if (EndIndex > Length(AText)) then
    EndIndex := Length(AText);

  SetLength(ARun.Glyphs, EndIndex - AStartIndex + 1);
  SetLength(ARun.Clusters, EndIndex - AStartIndex + 1);
  SetLength(CodePoints, EndIndex - AStartIndex + 1);

  Count := 0;
  TextPos := AStartIndex;

  AFontFace.BeginSession;
  try
    while (TextPos <= EndIndex) do
    begin
      ClusterStart := TextPos;
      CodePoint := Graphics32Unicode.UTF16ToUTF32(AText, TextPos);
      // Clamp TextPos in case a malformed high surrogate sat at EndIndex
      if (TextPos > EndIndex + 1) then
        TextPos := EndIndex + 1;

      GlyphID := AFontFace.GetGlyphID(CodePoint);
      if (not AFontFace.GetGlyphMetrics(GlyphID, Metrics)) then
        Metrics := Default(TGlyphMetrics32);

      Category := NominalGetUnicodeCategory(CodePoint);
      case CodePoint of
        $00A0, // No-break space
        $2007, // Figure space
        $202F, // Narrow no-break space
        $2060, // Word joiner
        $FEFF: // Zero width no-break space
          begin
            BreakCat := TextBreakNoBreak;
            IsSpace := False;
          end;
      else
        if (Category = TUnicodeCategory.ucSpaceSeparator) then
        begin
          BreakCat := TextBreakBreakable;
          IsSpace := True;
        end else
        begin
          BreakCat := TextBreakNoBreak;
          IsSpace := False;
        end;
      end;

      CodePoints[Count] := CodePoint;

      ARun.Glyphs[Count].GlyphID := GlyphID;
      ARun.Glyphs[Count].Cluster := ClusterStart - AStartIndex;
      ARun.Glyphs[Count].AdvanceX := Metrics.AdvanceX;
      ARun.Glyphs[Count].AdvanceY := Metrics.AdvanceY;
      ARun.Glyphs[Count].AdvanceOffset := 0.0;
      ARun.Glyphs[Count].AscenderOffset := 0.0;
      ARun.Glyphs[Count].Flags := [sgfClusterStart];
      if (IsSpace) then
        Include(ARun.Glyphs[Count].Flags, sgfWhitespace);
      if (Metrics.AdvanceX = 0.0) and (Metrics.Width = 0.0) then
        Include(ARun.Glyphs[Count].Flags, sgfZeroWidth);

      ARun.Clusters[Count].TextIndex := ClusterStart - AStartIndex;
      ARun.Clusters[Count].TextLength := TextPos - ClusterStart;
      ARun.Clusters[Count].GlyphIndex := Count;
      ARun.Clusters[Count].GlyphCount := 1;
      ARun.Clusters[Count].BreakCategory := BreakCat;
      ARun.Clusters[Count].IsWhitespace := IsSpace;
      ARun.Clusters[Count].UnsafeToBreak := False;
      ARun.Clusters[Count].AdvanceX := Metrics.AdvanceX;

      Inc(Count);
    end;

    SetLength(ARun.Glyphs, Count);
    SetLength(ARun.Clusters, Count);
    SetLength(CodePoints, Count);

    // Apply legacy codepoint pair kerning if requested
    if (ATextLayout.Kerning) and (Count >= 2) then
    begin
      for i := 0 to Count - 2 do
      begin
        Kern := AFontFace.GetKerning(CodePoints[i], CodePoints[i + 1]);
        if (Kern <> 0.0) then
        begin
          ARun.Glyphs[i].AdvanceX := ARun.Glyphs[i].AdvanceX + Kern;
          ARun.Clusters[i].AdvanceX := ARun.Clusters[i].AdvanceX + Kern;
        end;
      end;
    end;
  finally
    AFontFace.EndSession;
  end;

  Result := True;
end;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

end.
