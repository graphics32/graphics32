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
    procedure TestSplitParagraphs;
    procedure TestShapedLigatureCluster;
    procedure TestShapedCombiningMarkOffsetsAndJustification;
    procedure TestUnsafeToBreakReshaping;
  end;

implementation

type
  // Deterministic mock font face:
  // - Regular chars: AdvanceX = 10, OffsetX (LSB) = 1, Width = 8 (so RSB = 1), Height = 12
  // - Space (32): AdvanceX = 5, OffsetX = 0, Width = 0 (RSB = 5)
  // - Kerning pair ('A', 'V'): -2.0
  // - Ascent = 10, Descent = -4 (Height = 14), LineGap = 2, EMSpaceWidth = 10
  TEmittedGlyph = record
    GlyphID: Cardinal;
    X: Single;
    Y: Single;
  end;

  TMockFontFace = class(TInterfacedObject, IFontFace32)
  public
    Emitted: TArray<TEmittedGlyph>;
    EmittedCount: Integer;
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

  // Synthetic shaper for testing N-to-1 ligatures, 1-to-N combining marks with
  // 2D GPOS offsets, and UnsafeToBreak line-boundary re-shaping.
  TComplexMockShaper = class(TInterfacedObject, ITextShaper32)
  public
    ShapeCalls: Integer;
    MarkUnsafe: Boolean;
    function ShapeText(const AFontFace: IFontFace32; const AText: UnicodeString;
      AStartIndex, ALength: Integer; const ATextLayout: TTextLayout;
      out ARun: TShapedGlyphRun32): Boolean;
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
    if EmittedCount >= Length(Emitted) then
      SetLength(Emitted, EmittedCount + 16);
    Emitted[EmittedCount].GlyphID := AGlyph;
    Emitted[EmittedCount].X := OffsetX;
    Emitted[EmittedCount].Y := OffsetY;
    Inc(EmittedCount);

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

{ TComplexMockShaper }

function TComplexMockShaper.ShapeText(const AFontFace: IFontFace32;
  const AText: UnicodeString; AStartIndex, ALength: Integer;
  const ATextLayout: TTextLayout; out ARun: TShapedGlyphRun32): Boolean;
const
  GLYPH_FI_LIGATURE = 500;
  GLYPH_COMBINING_ACUTE = 600;
var
  i, EndIdx: Integer;
  GCount, CCount: Integer;
  Ch, NextCh: WideChar;
begin
  Inc(ShapeCalls);
  ARun := Default(TShapedGlyphRun32);
  ARun.FontFace := AFontFace;
  ARun.IsRightToLeft := False;

  EndIdx := AStartIndex + ALength - 1;
  if (EndIdx > Length(AText)) then
    EndIdx := Length(AText);

  SetLength(ARun.Glyphs, ALength * 2);
  SetLength(ARun.Clusters, ALength);
  GCount := 0;
  CCount := 0;
  i := AStartIndex;

  while (i <= EndIdx) do
  begin
    Ch := AText[i];

    // N-to-1 ligature: 'f' + 'i' -> single glyph 500, AdvanceX = 12
    if (Ch = 'f') and (i < EndIdx) and (AText[i + 1] = 'i') then
    begin
      ARun.Glyphs[GCount].GlyphID := GLYPH_FI_LIGATURE;
      ARun.Glyphs[GCount].Cluster := i - AStartIndex;
      ARun.Glyphs[GCount].AdvanceX := 12.0;
      ARun.Glyphs[GCount].AdvanceY := 0.0;
      ARun.Glyphs[GCount].AdvanceOffset := 0.0;
      ARun.Glyphs[GCount].AscenderOffset := 0.0;
      ARun.Glyphs[GCount].Flags := [sgfClusterStart];

      ARun.Clusters[CCount].TextIndex := i - AStartIndex;
      ARun.Clusters[CCount].TextLength := 2;
      ARun.Clusters[CCount].GlyphIndex := GCount;
      ARun.Clusters[CCount].GlyphCount := 1;
      ARun.Clusters[CCount].BreakCategory := TextBreakNoBreak;
      ARun.Clusters[CCount].IsWhitespace := False;
      ARun.Clusters[CCount].UnsafeToBreak := MarkUnsafe;
      ARun.Clusters[CCount].AdvanceX := 12.0;

      Inc(GCount);
      Inc(CCount);
      Inc(i, 2);
      continue;
    end;

    // 1 cluster -> 2 glyphs: base char + combining acute U+0301
    if (i < EndIdx) and (AText[i + 1] = WideChar($0301)) then
    begin
      // Base glyph
      ARun.Glyphs[GCount].GlyphID := AFontFace.GetGlyphID(Ord(Ch));
      ARun.Glyphs[GCount].Cluster := i - AStartIndex;
      ARun.Glyphs[GCount].AdvanceX := 10.0;
      ARun.Glyphs[GCount].AdvanceY := 0.0;
      ARun.Glyphs[GCount].AdvanceOffset := 0.0;
      ARun.Glyphs[GCount].AscenderOffset := 0.0;
      ARun.Glyphs[GCount].Flags := [sgfClusterStart];

      // Combining mark glyph: 0 advance, shifted (-6, +4 up)
      ARun.Glyphs[GCount + 1].GlyphID := GLYPH_COMBINING_ACUTE;
      ARun.Glyphs[GCount + 1].Cluster := i - AStartIndex;
      ARun.Glyphs[GCount + 1].AdvanceX := 0.0;
      ARun.Glyphs[GCount + 1].AdvanceY := 0.0;
      ARun.Glyphs[GCount + 1].AdvanceOffset := -6.0;
      ARun.Glyphs[GCount + 1].AscenderOffset := 4.0;
      ARun.Glyphs[GCount + 1].Flags := [];

      ARun.Clusters[CCount].TextIndex := i - AStartIndex;
      ARun.Clusters[CCount].TextLength := 2;
      ARun.Clusters[CCount].GlyphIndex := GCount;
      ARun.Clusters[CCount].GlyphCount := 2;
      ARun.Clusters[CCount].BreakCategory := TextBreakNoBreak;
      ARun.Clusters[CCount].IsWhitespace := False;
      ARun.Clusters[CCount].UnsafeToBreak := MarkUnsafe;
      ARun.Clusters[CCount].AdvanceX := 10.0;

      Inc(GCount, 2);
      Inc(CCount);
      Inc(i, 2);
      continue;
    end;

    // Regular single character
    NextCh := Ch;
    ARun.Glyphs[GCount].GlyphID := AFontFace.GetGlyphID(Ord(NextCh));
    ARun.Glyphs[GCount].Cluster := i - AStartIndex;
    if (NextCh = ' ') then
      ARun.Glyphs[GCount].AdvanceX := 5.0
    else
      ARun.Glyphs[GCount].AdvanceX := 10.0;
    ARun.Glyphs[GCount].AdvanceY := 0.0;
    ARun.Glyphs[GCount].AdvanceOffset := 0.0;
    ARun.Glyphs[GCount].AscenderOffset := 0.0;
    ARun.Glyphs[GCount].Flags := [sgfClusterStart];
    if (NextCh = ' ') then
      Include(ARun.Glyphs[GCount].Flags, sgfWhitespace);

    ARun.Clusters[CCount].TextIndex := i - AStartIndex;
    ARun.Clusters[CCount].TextLength := 1;
    ARun.Clusters[CCount].GlyphIndex := GCount;
    ARun.Clusters[CCount].GlyphCount := 1;
    if (NextCh = ' ') then
      ARun.Clusters[CCount].BreakCategory := TextBreakBreakable
    else
      ARun.Clusters[CCount].BreakCategory := TextBreakNoBreak;
    ARun.Clusters[CCount].IsWhitespace := (NextCh = ' ');
    ARun.Clusters[CCount].UnsafeToBreak := MarkUnsafe and (NextCh <> ' ');
    ARun.Clusters[CCount].AdvanceX := ARun.Glyphs[GCount].AdvanceX;

    Inc(GCount);
    Inc(CCount);
    Inc(i);
  end;

  SetLength(ARun.Glyphs, GCount);
  SetLength(ARun.Clusters, CCount);
  Result := True;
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
  Features, FeaturesB, Merged: TOpenTypeFeatures;
  EnumCount: Integer;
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

  // DefaultTextLayout.Features starts empty
  CheckEquals(0, DefaultTextLayout.Features.Count);

  // Boolean indexed property & toggle
  Features := Default(TOpenTypeFeatures);
  Features['liga'] := False;
  CheckTrue('liga' in Features);
  CheckTrue(Features.Contains(OT_TAG_LIGA));
  CheckTrue(Features.IsDisabled(OT_TAG_LIGA));
  CheckFalse(Features.IsEnabled(OT_TAG_LIGA));
  CheckFalse(Features['liga']);
  CheckEquals(Cardinal(0), Features.Parameter['liga']);

  // Re-enabling via Enabled[] property
  Features['liga'] := True;
  CheckTrue(Features.IsEnabled(OT_TAG_LIGA));
  CheckFalse(Features.IsDisabled(OT_TAG_LIGA));
  CheckEquals(Cardinal(1), Features.Parameter['liga']);

  // Optional Cardinal parameter (e.g. alternate index)
  Features.Parameter['salt'] := 2;
  CheckTrue(Features.IsEnabled('salt'));
  CheckEquals(Cardinal(2), Features.Parameter['salt']);
  CheckEquals(2, Features.Count);

  // Setting Parameter to 0 disables without removing
  Features.Parameter['salt'] := 0;
  CheckTrue('salt' in Features);
  CheckTrue(Features.IsDisabled('salt'));
  CheckFalse(Features['salt']);

  // Implicit construction from TTableNames and operator +
  FeaturesB := TTableNames.Create('smcp', 'tnum');
  CheckEquals(2, FeaturesB.Count);
  CheckTrue(FeaturesB['smcp']);
  CheckTrue(FeaturesB['tnum']);

  FeaturesB := FeaturesB + 'onum';
  CheckEquals(3, FeaturesB.Count);
  CheckTrue(FeaturesB['onum']);

  // Merging feature sets: disabled state wins over enabled
  FeaturesB.Add('liga', True);
  Features['liga'] := False;
  Merged := Features + FeaturesB;
  CheckTrue(Merged.IsDisabled('liga'));
  CheckTrue(Merged.IsEnabled('smcp'));
  CheckTrue(Merged.IsEnabled('tnum'));
  CheckTrue(Merged.IsEnabled('onum'));

  // Intersects ignores disabled features
  CheckFalse(Features.Intersects(FeaturesB));
  Features['smcp'] := True;
  CheckTrue(Features.Intersects(FeaturesB));

  // Enumerator iterates all entries
  EnumCount := 0;
  for Tag in Merged do
    Inc(EnumCount);
  CheckEquals(Merged.Count, EnumCount);

  // Remove and Clear
  Merged.Remove('smcp');
  CheckFalse('smcp' in Merged);
  Merged.Clear;
  CheckEquals(0, Merged.Count);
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

procedure TTestTextLayout.TestSplitParagraphs;
var
  Layout: TTextLayout;
  Slices: TParagraphSlices;
  SurrogateStr: string;
begin
  Layout := DefaultTextLayout;
  Layout.SingleLine := True;
  Slices := LayoutEngine.SplitParagraphs('A'#13#10'B'#1'C', Layout);
  CheckEquals(1, Length(Slices));
  CheckEquals(UnicodeString('A BC'), Slices[0].Text);

  Layout.SingleLine := False;
  Layout.LineBreakIsParagraph := False;
  Layout.DoubleLineBreakIsParagraph := True;
  Layout.RemoveLeadingSpace := True;
  SurrogateStr := '  A' + Char($D835) + Char($DC00) + #13#10'  B'#10#10'C';
  Slices := LayoutEngine.SplitParagraphs(SurrogateStr, Layout);
  CheckEquals(3, Length(Slices));
  CheckEquals(3, Length(Slices[0].Text), 'Surrogate pair must remain 2 WideChars');
  CheckFalse(Slices[0].IsParagraph);
  CheckEquals(UnicodeString('B'), Slices[1].Text);
  CheckTrue(Slices[1].IsParagraph);
  CheckEquals(UnicodeString('C'), Slices[2].Text);
  CheckTrue(Slices[2].IsParagraph);
end;

procedure TTestTextLayout.TestShapedLigatureCluster;
var
  MockFace: TMockFontFace;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  Layout: TTextLayout;
  Path: TFlattenedPath;
  R: TFloatRect;
begin
  MockFace := TMockFontFace.Create;
  FontFace := MockFace;
  Shaper := TComplexMockShaper.Create;

  Layout := DefaultTextLayout;
  Layout.SingleLine := True;
  Layout.TrimSideBearings := False;

  Path := TFlattenedPath.Create;
  try
    R := FloatRect(0, 0, 100, 50);
    LayoutEngine.TextToPath(FontFace, Shaper, Path, R, 'fiA', Layout);

    // 'fi' collapses to 1 ligature glyph (500, advance 12), 'A' is glyph 165 (advance 10)
    CheckEquals(2, MockFace.EmittedCount);
    CheckEquals(Cardinal(500), MockFace.Emitted[0].GlyphID);
    CheckEquals(0.0, MockFace.Emitted[0].X, 1E-4);
    CheckEquals(Cardinal(Ord('A') + 100), MockFace.Emitted[1].GlyphID);
    CheckEquals(12.0, MockFace.Emitted[1].X, 1E-4);
    CheckEquals(22.0, R.Right, 1E-4);
  finally
    Path.Free;
  end;
end;

procedure TTestTextLayout.TestShapedCombiningMarkOffsetsAndJustification;
var
  MockFace: TMockFontFace;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  Layout: TTextLayout;
  Path: TFlattenedPath;
  R: TFloatRect;
begin
  MockFace := TMockFontFace.Create;
  FontFace := MockFace;
  Shaper := TComplexMockShaper.Create;

  Layout := DefaultTextLayout;
  Layout.SingleLine := False;
  Layout.WordWrap := False;
  Layout.TrimSideBearings := False;
  Layout.AlignmentHorizontal := TextAlignHorJustify;
  Layout.AlignmentHorizontalLastLine := TextAlignHorLastJustify;
  Layout.MaxInterCharSpaceFactor := 1.0; // Allow up to 10px extra inter-cluster space

  // Two clusters, no spaces:
  // Cluster 0: 'e' + U+0301 -> base glyph (AdvanceX 10) + acute glyph (AdvanceX 0, Offset (-6, +4 up))
  // Cluster 1: 'A'          -> glyph (AdvanceX 10)
  // Total unadjusted width = 20. Justifying into width 24 adds 4px between Cluster 0 and Cluster 1 ONLY.
  Path := TFlattenedPath.Create;
  try
    R := FloatRect(0, 0, 24, 50);
    LayoutEngine.TextToPath(FontFace, Shaper, Path, R, 'e' + Char($0301) + 'A', Layout);

    CheckEquals(3, MockFace.EmittedCount);

    // Base 'e' at (0, Baseline=10)
    CheckEquals(Cardinal(Ord('e') + 100), MockFace.Emitted[0].GlyphID);
    CheckEquals(0.0, MockFace.Emitted[0].X, 1E-4);
    CheckEquals(10.0, MockFace.Emitted[0].Y, 1E-4);

    // Combining acute MUST stay attached to 'e': X = 10 + (-6) = 4, Y = 10 - 4 = 6 (positive AscenderOffset moves UP)
    CheckEquals(Cardinal(600), MockFace.Emitted[1].GlyphID);
    CheckEquals(4.0, MockFace.Emitted[1].X, 1E-4);
    CheckEquals(6.0, MockFace.Emitted[1].Y, 1E-4);

    // Next cluster 'A' receives the +4px inter-cluster justification space: X = 10 + 4 = 14
    CheckEquals(Cardinal(Ord('A') + 100), MockFace.Emitted[2].GlyphID);
    CheckEquals(14.0, MockFace.Emitted[2].X, 1E-4);
    CheckEquals(10.0, MockFace.Emitted[2].Y, 1E-4);
  finally
    Path.Free;
  end;
end;

procedure TTestTextLayout.TestUnsafeToBreakReshaping;
var
  MockFace: TMockFontFace;
  FontFace: IFontFace32;
  MockShaper: TComplexMockShaper;
  Shaper: ITextShaper32;
  Layout: TTextLayout;
  R: TFloatRect;
begin
  MockFace := TMockFontFace.Create;
  FontFace := MockFace;
  MockShaper := TComplexMockShaper.Create;
  MockShaper.MarkUnsafe := True;
  Shaper := MockShaper;

  Layout := DefaultTextLayout;
  Layout.SingleLine := False;
  Layout.WordWrap := True;
  Layout.TrimSideBearings := False;

  // "AA BB" wraps at width 25 into 2 lines; because clusters are marked UnsafeToBreak,
  // both wrapped lines should be re-shaped (1 initial paragraph shape + 2 line re-shapes = 3 calls).
  R := FloatRect(0, 0, 25, 100);
  LayoutEngine.TextToPath(FontFace, Shaper, nil, R, 'AA BB', Layout);
  CheckEquals(3, MockShaper.ShapeCalls, 'UnsafeToBreak boundary must trigger line re-shaping');
end;

initialization
  RegisterTest(TTestTextLayout.Suite);

end.
