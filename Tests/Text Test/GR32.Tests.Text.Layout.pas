unit GR32.Tests.Text.Layout;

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
 * Anders Melander <anders@melander.dk>
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$I GR32.inc}

uses
{$IFDEF FPC}
  fpcunit, testregistry,
{$ELSE}
  TestFramework,
{$ENDIF}
  SysUtils,
  Types,
  GR32,
  GR32_Paths,
  GR32_Brushes,
  GR32.Text.Types,
  GR32.Text.FontFace,
  GR32.Text.Layout,
  GR32.Text.Win;

type
  TTestTextLayout = class(TTestCase)
  private
    function CreateMockFontFace: IFontFace32;
  published
    procedure TestTextToParagraphsEmpty;
    procedure TestTextToParagraphsSingleLine;
    procedure TestTextToParagraphsMultiLineBreaks;
    procedure TestTextToParagraphsNonBreakingSpaces;
    procedure TestApplyKerningEmptyAndSingleChar;
    procedure TestApplyKerningPair;
    procedure TestWordWrapAndTrimSideBearings;
    procedure TestHorizontalAlignment;
    procedure TestVerticalAlignmentAndParagraphSpacing;
    procedure TestJustification;
    procedure TestTextToPathEmptyWithKerning;
    procedure TestCanvas32MeasureAndRenderText;
    procedure TestOpenTypeFeatureHelpers;
    procedure TestNominalShaperClustersAndKerning;
    procedure TestWinFontFaceGlyphIDsAndOutlines;
  end;

implementation

type
  // Deterministic mock font face:
  // - Regular chars: AdvanceX = 10, OffsetX (LSB) = 1, Width = 8 (so RSB = 1), Height = 12
  // - Space (32): AdvanceX = 5, OffsetX = 0, Width = 0 (RSB = 5)
  // - Kerning pair ('A', 'V'): -2.0
  // - Ascent = 10, Descent = -4 (Height = 14), LineGap = 2, EMSpaceWidth = 10
  TMockFontFace = class(TInterfacedObject, IFontFace32)
  private
    procedure BeginSession;
    procedure EndSession;
    function GetFontFaceMetrics(const ATextLayout: TTextLayout; var AFontFaceMetrics: TFontFaceMetrics32): Boolean;
    function GetGlyphID(ACodePoint: Cardinal): Cardinal;
    function GetGlyphIDs(const ACodePoints: TCodepointString; out AGlyphs: TGlyphString): Boolean;
    function GetGlyphMetrics(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32): Boolean;
    function GetGlyphOutline(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32;
      APath: TCustomPath; OffsetX: Single = 0; OffsetY: Single = 0): Boolean;
    function GetKerning(AFirstGlyph, ASecondGlyph: Cardinal): Single;
  end;

{ TMockFontFace }

procedure TMockFontFace.BeginSession;
begin
end;

procedure TMockFontFace.EndSession;
begin
end;

function TMockFontFace.GetFontFaceMetrics(const ATextLayout: TTextLayout;
  var AFontFaceMetrics: TFontFaceMetrics32): Boolean;
begin
  AFontFaceMetrics := Default(TFontFaceMetrics32);
  AFontFaceMetrics.Valid := True;
  AFontFaceMetrics.Ascent := 10.0;
  AFontFaceMetrics.Descent := -4.0;
  AFontFaceMetrics.LineGap := 2.0;
  AFontFaceMetrics.EMSize := 2048;
  AFontFaceMetrics.EMSpaceWidth := 10.0;
  AFontFaceMetrics.UnderlinePosition := -2.0;
  AFontFaceMetrics.UnderlineThickness := 1.0;
  AFontFaceMetrics.StrikeoutPosition := 4.0;
  AFontFaceMetrics.StrikeoutThickness := 1.0;
  Result := True;
end;

function TMockFontFace.GetGlyphID(ACodePoint: Cardinal): Cardinal;
begin
  // Mock font uses a shifted glyph ID (CodePoint + 100) to verify callers
  // pass Glyph IDs rather than raw Unicode codepoints to GetGlyphMetrics/Outline.
  if ACodePoint = 0 then
    Result := 0
  else
    Result := ACodePoint + 100;
end;

function TMockFontFace.GetGlyphIDs(const ACodePoints: TCodepointString; out AGlyphs: TGlyphString): Boolean;
var
  i: Integer;
begin
  SetLength(AGlyphs, Length(ACodePoints));
  for i := 0 to High(ACodePoints) do
    AGlyphs[i] := GetGlyphID(ACodePoints[i]);
  Result := True;
end;

function TMockFontFace.GetGlyphMetrics(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32): Boolean;
begin
  AGlyphMetrics := Default(TGlyphMetrics32);
  AGlyphMetrics.Valid := True;
  if AGlyph = (32 + 100) then
  begin
    AGlyphMetrics.OffsetX := 0.0;
    AGlyphMetrics.OffsetY := 0.0;
    AGlyphMetrics.Width := 0.0;
    AGlyphMetrics.Height := 0.0;
    AGlyphMetrics.AdvanceX := 5.0;
    AGlyphMetrics.AdvanceY := 0.0;
  end else
  begin
    AGlyphMetrics.OffsetX := 1.0;
    AGlyphMetrics.OffsetY := 10.0;
    AGlyphMetrics.Width := 8.0;
    AGlyphMetrics.Height := 12.0;
    AGlyphMetrics.AdvanceX := 10.0;
    AGlyphMetrics.AdvanceY := 0.0;
  end;
  Result := True;
end;

function TMockFontFace.GetGlyphOutline(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32;
  APath: TCustomPath; OffsetX, OffsetY: Single): Boolean;
begin
  Result := GetGlyphMetrics(AGlyph, AGlyphMetrics);
  if (APath <> nil) and (AGlyph <> (32 + 100)) then
  begin
    APath.BeginPath;
    APath.MoveTo(OffsetX + 1.0, OffsetY - 10.0);
    APath.LineTo(OffsetX + 9.0, OffsetY - 10.0);
    APath.LineTo(OffsetX + 9.0, OffsetY + 2.0);
    APath.LineTo(OffsetX + 1.0, OffsetY + 2.0);
    APath.EndPath(True);
  end;
end;

function TMockFontFace.GetKerning(AFirstGlyph, ASecondGlyph: Cardinal): Single;
begin
  if (AFirstGlyph = Ord('A')) and (ASecondGlyph = Ord('V')) then
    Result := -2.0
  else
    Result := 0.0;
end;

{ TTestTextLayout }

function TTestTextLayout.CreateMockFontFace: IFontFace32;
begin
  Result := TMockFontFace.Create;
end;

procedure TTestTextLayout.TestTextToParagraphsEmpty;
var
  Layout: TTextLayout;
  Paragraphs: TTextParagraphs;
  Chars: TTextCharacterString;
begin
  Layout := DefaultTextLayout;
  Layout.SingleLine := True;
  Chars := LayoutEngine.TextToParagraphs('', Paragraphs, Layout);
  CheckEquals(0, Length(Chars));
  CheckEquals(1, Length(Paragraphs));
  CheckEquals(0, Paragraphs[0].Count);

  Layout.SingleLine := False;
  Chars := LayoutEngine.TextToParagraphs('', Paragraphs, Layout);
  CheckEquals(0, Length(Chars));
  CheckEquals(0, Length(Paragraphs));
end;

procedure TTestTextLayout.TestTextToParagraphsSingleLine;
var
  Layout: TTextLayout;
  Paragraphs: TTextParagraphs;
  Chars: TTextCharacterString;
begin
  Layout := DefaultTextLayout;
  Layout.SingleLine := True;

  // CRLF should collapse to a single space, control char #1 should be ignored
  Chars := LayoutEngine.TextToParagraphs('A'#13#10'B'#1'C', Paragraphs, Layout);
  CheckEquals(4, Length(Chars));
  CheckEquals(Cardinal(Ord('A')), Chars[0].CodePoint);
  CheckEquals(Cardinal(32), Chars[1].CodePoint);
  CheckEquals(Cardinal(Ord('B')), Chars[2].CodePoint);
  CheckEquals(Cardinal(Ord('C')), Chars[3].CodePoint);
  CheckEquals(1, Length(Paragraphs));
  CheckEquals(4, Paragraphs[0].Count);
end;

procedure TTestTextLayout.TestTextToParagraphsMultiLineBreaks;
var
  Layout: TTextLayout;
  Paragraphs: TTextParagraphs;
  Chars: TTextCharacterString;
begin
  Layout := DefaultTextLayout;
  Layout.SingleLine := False;
  Layout.LineBreakIsParagraph := False;
  Layout.DoubleLineBreakIsParagraph := True;
  Layout.RemoveLeadingSpace := True;

  // Single CRLF = line break; double LF = paragraph break; leading spaces trimmed
  Chars := LayoutEngine.TextToParagraphs('  AB'#13#10'  CD'#10#10'EF', Paragraphs, Layout);
  CheckEquals(6, Length(Chars));
  CheckEquals(3, Length(Paragraphs));

  CheckEquals(0, Paragraphs[0].StartIndex);
  CheckEquals(2, Paragraphs[0].Count);
  CheckFalse(Paragraphs[0].IsParagraph, 'Single CRLF should be a line break, not paragraph break');

  CheckEquals(2, Paragraphs[1].StartIndex);
  CheckEquals(2, Paragraphs[1].Count);
  CheckTrue(Paragraphs[1].IsParagraph, 'Double LF should promote previous break to paragraph break');

  CheckEquals(4, Paragraphs[2].StartIndex);
  CheckEquals(2, Paragraphs[2].Count);
  CheckTrue(Paragraphs[2].IsParagraph);
end;

procedure TTestTextLayout.TestTextToParagraphsNonBreakingSpaces;
var
  Layout: TTextLayout;
  Paragraphs: TTextParagraphs;
  Chars: TTextCharacterString;
begin
  Layout := DefaultTextLayout;
  Layout.SingleLine := False;

  Chars := LayoutEngine.TextToParagraphs('A'#$00A0'B C', Paragraphs, Layout);
  CheckEquals(5, Length(Chars));
  CheckEquals(Ord(TextBreakNoBreak), Ord(Chars[1].BreakCategory), 'NBSP must not be breakable');
  CheckEquals(Ord(TextBreakBreakable), Ord(Chars[3].BreakCategory), 'Regular space must be breakable');
end;

procedure TTestTextLayout.TestApplyKerningEmptyAndSingleChar;
var
  FontFace: IFontFace32;
  Chars: TTextCharacterString;
begin
  FontFace := CreateMockFontFace;

  // Empty array must not raise range check error or AV
  SetLength(Chars, 0);
  LayoutEngine.ApplyKerning(FontFace, Chars);

  // Single char array must be untouched
  SetLength(Chars, 1);
  Chars[0].CodePoint := Ord('A');
  FontFace.GetGlyphMetrics(Chars[0].CodePoint, Chars[0].Metrics);
  LayoutEngine.ApplyKerning(FontFace, Chars);
  CheckEquals(10.0, Chars[0].Metrics.AdvanceX, 1E-4);
end;

procedure TTestTextLayout.TestApplyKerningPair;
var
  FontFace: IFontFace32;
  Layout: TTextLayout;
  Paragraphs: TTextParagraphs;
  Chars: TTextCharacterString;
begin
  FontFace := CreateMockFontFace;
  Layout := DefaultTextLayout;
  Layout.SingleLine := True;
  Layout.Kerning := True;

  Chars := LayoutEngine.TextToParagraphs('AVA', Paragraphs, Layout);
  LayoutEngine.GetGlyphMetrics(Chars, FontFace);
  LayoutEngine.ApplyKerning(FontFace, Chars);

  // 'A' followed by 'V' has -2.0 kerning -> 10.0 - 2.0 = 8.0
  CheckEquals(8.0, Chars[0].Metrics.AdvanceX, 1E-4);
  CheckEquals(10.0, Chars[1].Metrics.AdvanceX, 1E-4);
  CheckEquals(10.0, Chars[2].Metrics.AdvanceX, 1E-4);
end;

procedure TTestTextLayout.TestWordWrapAndTrimSideBearings;
var
  FontFace: IFontFace32;
  Layout: TTextLayout;
  R: TFloatRect;
begin
  FontFace := CreateMockFontFace;
  Layout := DefaultTextLayout;
  Layout.SingleLine := False;
  Layout.WordWrap := True;
  Layout.TrimSideBearings := True;

  // "AA BB":
  // Each letter = Advance 10, LSB = 1, RSB = 1. Space = Advance 5.
  // "AA" trimmed width = 10 + 10 - 1 - 1 = 18.
  // "AA BB" trimmed width = 10+10+5+10+10 - 1 - 1 = 43.
  // With MaxWidth = 30, wraps into 2 lines ("AA" and "BB"), each width 18.
  // Height of 2 lines = 2 * (14 + 2) - 2 = 30.
  R := FloatRect(0, 0, 30, 100);
  LayoutEngine.TextToPath(FontFace, nil, R, 'AA BB', Layout);
  CheckEquals(0.0, R.Left, 1E-3);
  CheckEquals(18.0, R.Right, 1E-3);
  CheckEquals(0.0, R.Top, 1E-3);
  CheckEquals(30.0, R.Bottom, 1E-3);

  // With TrimSideBearings = False, each line width is 20.
  Layout.TrimSideBearings := False;
  R := FloatRect(0, 0, 30, 100);
  LayoutEngine.TextToPath(FontFace, nil, R, 'AA BB', Layout);
  CheckEquals(20.0, R.Right, 1E-3);
end;

procedure TTestTextLayout.TestHorizontalAlignment;
var
  FontFace: IFontFace32;
  Layout: TTextLayout;
  R: TFloatRect;
begin
  FontFace := CreateMockFontFace;
  Layout := DefaultTextLayout;
  Layout.SingleLine := True;
  Layout.TrimSideBearings := False;

  // "AB" has width 20 inside rect [0, 100]
  Layout.AlignmentHorizontal := TextAlignHorCenter;
  R := FloatRect(0, 0, 100, 50);
  LayoutEngine.TextToPath(FontFace, nil, R, 'AB', Layout);
  CheckEquals(40.0, R.Left, 1E-3);
  CheckEquals(60.0, R.Right, 1E-3);

  Layout.AlignmentHorizontal := TextAlignHorRight;
  R := FloatRect(0, 0, 100, 50);
  LayoutEngine.TextToPath(FontFace, nil, R, 'AB', Layout);
  CheckEquals(80.0, R.Left, 1E-3);
  CheckEquals(100.0, R.Right, 1E-3);
end;

procedure TTestTextLayout.TestVerticalAlignmentAndParagraphSpacing;
var
  FontFace: IFontFace32;
  Layout: TTextLayout;
  R: TFloatRect;
begin
  FontFace := CreateMockFontFace;
  Layout := DefaultTextLayout;
  Layout.SingleLine := True;

  // Single line height = Ascent - Descent = 14 inside [0, 100]
  Layout.AlignmentVertical := TextAlignVerCenter;
  R := FloatRect(0, 0, 100, 100);
  LayoutEngine.TextToPath(FontFace, nil, R, 'A', Layout);
  CheckEquals(43.0, R.Top, 1E-3);
  CheckEquals(57.0, R.Bottom, 1E-3);

  Layout.AlignmentVertical := TextAlignVerBottom;
  R := FloatRect(0, 0, 100, 100);
  LayoutEngine.TextToPath(FontFace, nil, R, 'A', Layout);
  CheckEquals(86.0, R.Top, 1E-3);
  CheckEquals(100.0, R.Bottom, 1E-3);
end;

procedure TTestTextLayout.TestJustification;
var
  FontFace: IFontFace32;
  Layout: TTextLayout;
  Path: TFlattenedPath;
  R: TFloatRect;
begin
  FontFace := CreateMockFontFace;
  Layout := DefaultTextLayout;
  Layout.SingleLine := False;
  Layout.WordWrap := True;
  Layout.TrimSideBearings := True;
  Layout.AlignmentHorizontal := TextAlignHorJustify;
  Layout.AlignmentHorizontalLastLine := TextAlignHorLastStart;
  Layout.MaxInterWordSpaceFactor := 3.0;

  // Line 1: "AA BB" (width 43) justified to rect width 50 -> space expands from 5 to 12 (factor 2.4 <= 3.0)
  // Line 2: "CC" (last line -> left aligned, width 18)
  Path := TFlattenedPath.Create;
  try
    R := FloatRect(0, 0, 50, 100);
    LayoutEngine.TextToPath(FontFace, Path, R, 'AA BB CC', Layout);
    // Justified first line reaches right margin (50.0)
    CheckEquals(50.0, R.Right, 1E-2);
    // 6 non-space glyphs emitted
    CheckEquals(6, Length(Path.Path));
  finally
    Path.Free;
  end;
end;

procedure TTestTextLayout.TestTextToPathEmptyWithKerning;
var
  FontFace: IFontFace32;
  Layout: TTextLayout;
  Path: TFlattenedPath;
  R: TFloatRect;
begin
  FontFace := CreateMockFontFace;
  Layout := DefaultTextLayout;
  Layout.SingleLine := False;
  Layout.Kerning := True;

  Path := TFlattenedPath.Create;
  try
    R := FloatRect(0, 0, 100, 100);
    LayoutEngine.TextToPath(FontFace, Path, R, '', Layout);
    CheckEquals(0, Length(Path.Path));

    // Control-only string reduces to 0 characters
    R := FloatRect(0, 0, 100, 100);
    LayoutEngine.TextToPath(FontFace, Path, R, #1#2#3, Layout);
    CheckEquals(0, Length(Path.Path));
  finally
    Path.Free;
  end;
end;

procedure TTestTextLayout.TestCanvas32MeasureAndRenderText;
var
  Bmp: TBitmap32;
  Canvas: TCanvas32;
  Brush: TSolidBrush;
  Layout: TTextLayout;
  Bounds: TFloatRect;
  i: Integer;
  NonWhitePixels: Integer;
begin
  Bmp := TBitmap32.Create;
  try
    Bmp.SetSize(200, 60);
    Bmp.Clear(clWhite32);
    Bmp.Font.Name := 'Arial';
    Bmp.Font.Size := 16;

    Canvas := TCanvas32.Create(Bmp);
    try
      Brush := TSolidBrush(Canvas.Brushes.Add(TSolidBrush));
      Brush.FillColor := clBlack32;

      Layout := DefaultTextLayout;
      Layout.SingleLine := True;
      Layout.Kerning := True;

      Bounds := Canvas.MeasureText(FloatRect(0, 0, 200, 60), 'Hello AV', Layout);
      CheckTrue(Bounds.Width > 0, 'Measured text width should be positive');
      CheckTrue(Bounds.Height > 0, 'Measured text height should be positive');

      Canvas.RenderText(FloatRect(0, 0, 200, 60), 'Hello AV', Layout);

      NonWhitePixels := 0;
      for i := 0 to Bmp.Width * Bmp.Height - 1 do
        if Bmp.Bits[i] <> clWhite32 then
          Inc(NonWhitePixels);

      CheckTrue(NonWhitePixels > 50, 'Rendered text should draw visible pixels');
    finally
      Canvas.Free;
    end;
  finally
    Bmp.Free;
  end;
end;

procedure TTestTextLayout.TestOpenTypeFeatureHelpers;
var
  Tag: TOpenTypeTag;
  Feature: TTextFontFeature;
begin
  Tag := 'kern';
  CheckTrue(Tag = OT_TAG_KERN);
  CheckEquals('kern', Tag.AsString);
  CheckEquals(Cardinal($6E72656B), Tag.AsCardinal, 'Little-endian 4CC layout must match DirectWrite/Uniscribe');

  Tag := TOpenTypeTag.Create('liga');
  CheckTrue(Tag = OT_TAG_LIGA);
  CheckTrue(Tag <> OT_TAG_KERN);

  // Short tags are right-padded with spaces per OpenType spec
  Tag := 'ab';
  CheckEquals('ab  ', Tag.AsString);

  CheckTrue(TryParseOpenTypeTag('smcp', Tag));
  CheckTrue(Tag = OT_TAG_SMCP);

  CheckFalse(TryParseOpenTypeTag('ker', Tag));
  CheckFalse(TryParseOpenTypeTag('kerns', Tag));
  CheckFalse(TryParseOpenTypeTag('k'#0'rn', Tag));
  CheckFalse(TryParseOpenTypeTag('k'#$00E9'rn', Tag));

  Feature := MakeFontFeature('liga', 0);
  CheckTrue(Feature.Tag = OT_TAG_LIGA);
  CheckEquals(Cardinal(0), Feature.Value);

  Feature := MakeFontFeature(OT_TAG_TNUM, 1);
  CheckTrue(Feature.Tag = OT_TAG_TNUM);
  CheckEquals(Cardinal(1), Feature.Value);

  CheckEquals(0, Length(DefaultTextLayout.Features));
end;

procedure TTestTextLayout.TestNominalShaperClustersAndKerning;
var
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  Layout: TTextLayout;
  Run: TShapedGlyphRun32;
  TextWithSurrogate: UnicodeString;
begin
  FontFace := CreateMockFontFace;
  Shaper := TNominalTextShaper32.Create;

  Layout := DefaultTextLayout;
  Layout.Kerning := False;

  // 'A', 'V', space, U+1D400 (surrogate pair D835 DC00)
  TextWithSurrogate := 'AV ' + WideChar($D835) + WideChar($DC00);
  CheckTrue(Shaper.ShapeText(FontFace, TextWithSurrogate, 1, Length(TextWithSurrogate), Layout, Run));

  CheckEquals(4, Length(Run.Glyphs));
  CheckEquals(4, Length(Run.Clusters));

  // Verify GlyphIDs (MockFontFace maps CodePoint -> CodePoint + 100)
  CheckEquals(Cardinal(Ord('A') + 100), Run.Glyphs[0].GlyphID);
  CheckEquals(Cardinal(Ord('V') + 100), Run.Glyphs[1].GlyphID);
  CheckEquals(Cardinal(32 + 100), Run.Glyphs[2].GlyphID);
  CheckEquals(Cardinal($1D400 + 100), Run.Glyphs[3].GlyphID);

  // Verify cluster UTF-16 indices and lengths
  CheckEquals(0, Run.Clusters[0].TextIndex);
  CheckEquals(1, Run.Clusters[0].TextLength);
  CheckEquals(2, Run.Clusters[2].TextIndex);
  CheckTrue(Run.Clusters[2].IsWhitespace);
  CheckEquals(Ord(TextBreakBreakable), Ord(Run.Clusters[2].BreakCategory));
  CheckEquals(3, Run.Clusters[3].TextIndex);
  CheckEquals(2, Run.Clusters[3].TextLength, 'Surrogate pair cluster must span 2 UTF-16 WideChars');

  // Unkerned 'A' advance = 10.0
  CheckEquals(10.0, Run.Glyphs[0].AdvanceX, 1E-4);

  // With Kerning = True, 'A'+'V' applies -2.0 -> 8.0
  Layout.Kerning := True;
  CheckTrue(Shaper.ShapeText(FontFace, TextWithSurrogate, 1, Length(TextWithSurrogate), Layout, Run));
  CheckEquals(8.0, Run.Glyphs[0].AdvanceX, 1E-4);
  CheckEquals(8.0, Run.Clusters[0].AdvanceX, 1E-4);
end;

procedure TTestTextLayout.TestWinFontFaceGlyphIDsAndOutlines;
var
  Bmp: TBitmap32;
  FontFace: IFontFace32;
  GlyphA, GlyphSpace: Cardinal;
  CodePoints: TCodepointString;
  Glyphs: TGlyphString;
  Metrics: TGlyphMetrics32;
  FaceMetrics: TFontFaceMetrics32;
  Path: TFlattenedPath;
begin
  Bmp := TBitmap32.Create;
  try
    Bmp.Font.Name := 'Arial';
    Bmp.Font.Height := -32;

    FontFace := TFontFace32.Create(Bmp.Font.Handle);

    GlyphA := FontFace.GetGlyphID(Ord('A'));
    GlyphSpace := FontFace.GetGlyphID(32);

    // TrueType Arial maps 'A' -> glyph 36 and ' ' -> glyph 3 (distinct from ASCII 65 and 32)
    CheckTrue(GlyphA > 0, 'Arial must have a valid glyph ID for A');
    CheckTrue(GlyphSpace > 0, 'Arial must have a valid glyph ID for space');
    CheckNotEquals(Cardinal(Ord('A')), GlyphA, 'Glyph ID for A should differ from ASCII codepoint 65');
    CheckNotEquals(Cardinal(32), GlyphSpace, 'Glyph ID for space should differ from ASCII codepoint 32');

    // Batch lookup matches single lookup
    SetLength(CodePoints, 2);
    CodePoints[0] := Ord('A');
    CodePoints[1] := 32;
    CheckTrue(FontFace.GetGlyphIDs(CodePoints, Glyphs));
    CheckEquals(2, Length(Glyphs));
    CheckEquals(GlyphA, Glyphs[0]);
    CheckEquals(GlyphSpace, Glyphs[1]);

    // Metrics by GlyphID
    CheckTrue(FontFace.GetGlyphMetrics(GlyphSpace, Metrics));
    CheckTrue(Metrics.Valid);
    CheckTrue(Metrics.AdvanceX > 0, 'Space glyph must have positive advance');

    // Outline by GlyphID (via GGO_GLYPH_INDEX)
    Path := TFlattenedPath.Create;
    try
      CheckTrue(FontFace.GetGlyphOutline(GlyphA, Metrics, Path, 0, 0));
      CheckTrue(Length(Path.Path) >= 2, 'Letter A outline should have outer + inner hole contours');
    finally
      Path.Free;
    end;

    // Font face metrics (verifies EMSpaceWidth lookup uses GlyphID)
    CheckTrue(FontFace.GetFontFaceMetrics(DefaultTextLayout, FaceMetrics));
    CheckTrue(FaceMetrics.Valid);
    CheckTrue(FaceMetrics.EMSpaceWidth > 0);
  finally
    Bmp.Free;
  end;
end;

initialization
  RegisterTest(TTestTextLayout.Suite);

end.
