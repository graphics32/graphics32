unit GR32.Tests.Text.Shaping;

interface

uses
  Winapi.Windows,
  System.Types,
  System.SysUtils,
  System.Math,
  TestFramework,
  GR32,
  GR32_Paths,
  GR32.Text.Types,
  GR32.Text.FontFace,
  GR32.Text.Win,
  GR32.Text.Win.GDI;

type
  TTestTextShapingUniscribe = class(TTestCase)
  private
    function CreateTestHFont(const AFaceName: string; AHeightPx: Integer): HFONT;
    function SumGlyphAdvances(const ARun: TShapedGlyphRun32): Single;
  published
    procedure TestGposKerningOnOff;
    procedure TestExplicitKernFeatureOverride;
    procedure TestLigatureDefaultAndDisabled;
    procedure TestCombiningMarkClusterAndOffsets;
    procedure TestNonBreakingSpaceNotBreakable;
    procedure TestEndToEndMeasureAndPath;
  end;

implementation

{ TTestTextShapingUniscribe }

function TTestTextShapingUniscribe.CreateTestHFont(const AFaceName: string; AHeightPx: Integer): HFONT;
var
  LF: TLogFont;
begin
  FillChar(LF, SizeOf(LF), 0);
  LF.lfHeight := -Abs(AHeightPx);
  LF.lfWeight := FW_NORMAL;
  LF.lfCharSet := DEFAULT_CHARSET;
  LF.lfOutPrecision := OUT_TT_PRECIS;
  LF.lfQuality := ANTIALIASED_QUALITY;
  StrPLCopy(LF.lfFaceName, AFaceName, High(LF.lfFaceName));
  Result := CreateFontIndirect(LF);
  CheckTrue(Result <> 0, 'CreateFontIndirect failed for ' + AFaceName);
end;

function TTestTextShapingUniscribe.SumGlyphAdvances(const ARun: TShapedGlyphRun32): Single;
var
  i: Integer;
begin
  Result := 0.0;
  for i := 0 to High(ARun.Glyphs) do
    Result := Result + ARun.Glyphs[i].AdvanceX;
end;

procedure TTestTextShapingUniscribe.TestGposKerningOnOff;
var
  Font: HFONT;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  Layout: TTextLayout;
  RunKernOn, RunKernOff: TShapedGlyphRun32;
  MetricsA, MetricsV: TGlyphMetrics32;
  AdvOn, AdvOff, NominalSum: Single;
begin
  Font := CreateTestHFont('Segoe UI', 48);
  try
    FontFace := TGDIFontFace32.Create(Font);
    Shaper := TUniscribeTextShaper32.Create;

    // Shape "AV" with kerning enabled
    Layout := DefaultTextLayout;
    Layout.Kerning := True;
    CheckTrue(Shaper.ShapeText(FontFace, 'AV', 1, 2, Layout, RunKernOn));
    CheckEquals(2, Length(RunKernOn.Glyphs), '"AV" should produce 2 glyphs');
    CheckEquals(2, Length(RunKernOn.Clusters), '"AV" should produce 2 clusters');

    // Shape "AV" with kerning disabled
    Layout.Kerning := False;
    CheckTrue(Shaper.ShapeText(FontFace, 'AV', 1, 2, Layout, RunKernOff));
    CheckEquals(2, Length(RunKernOff.Glyphs));

    AdvOn := SumGlyphAdvances(RunKernOn);
    AdvOff := SumGlyphAdvances(RunKernOff);

    CheckTrue(AdvOn < AdvOff - 0.5,
      Format('Expected GPOS-kerned "AV" advance (%.3f) to be tighter than unkerned (%.3f)', [AdvOn, AdvOff]));

    // With Kerning = False, advances must match exact nominal glyph metrics
    CheckTrue(FontFace.GetGlyphMetrics(RunKernOff.Glyphs[0].GlyphID, MetricsA));
    CheckTrue(FontFace.GetGlyphMetrics(RunKernOff.Glyphs[1].GlyphID, MetricsV));
    NominalSum := MetricsA.AdvanceX + MetricsV.AdvanceX;

    CheckEquals(MetricsA.AdvanceX, RunKernOff.Glyphs[0].AdvanceX, 0.05,
      'Unkerned "A" advance should match nominal glyph metric');
    CheckEquals(MetricsV.AdvanceX, RunKernOff.Glyphs[1].AdvanceX, 0.05,
      'Unkerned "V" advance should match nominal glyph metric');
    CheckEquals(NominalSum, AdvOff, 0.05,
      'Total unkerned advance should match sum of nominal metrics');
  finally
    DeleteObject(Font);
  end;
end;

procedure TTestTextShapingUniscribe.TestExplicitKernFeatureOverride;
var
  Font: HFONT;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  Layout: TTextLayout;
  RunKernOn, RunKernOff, RunOverrideOff, RunOverrideOn: TShapedGlyphRun32;
begin
  Font := CreateTestHFont('Segoe UI', 48);
  try
    FontFace := TGDIFontFace32.Create(Font);
    Shaper := TUniscribeTextShaper32.Create;

    Layout := DefaultTextLayout;
    Layout.Kerning := True;
    CheckTrue(Shaper.ShapeText(FontFace, 'To', 1, 2, Layout, RunKernOn));

    Layout.Kerning := False;
    CheckTrue(Shaper.ShapeText(FontFace, 'To', 1, 2, Layout, RunKernOff));

    CheckTrue(SumGlyphAdvances(RunKernOn) < SumGlyphAdvances(RunKernOff) - 0.5,
      '"To" on Segoe UI should have GPOS kerning');

    // Kerning = True overridden by Features = [('kern', 0)]
    Layout := DefaultTextLayout;
    Layout.Kerning := True;
    SetLength(Layout.Features, 1);
    Layout.Features[0] := MakeFontFeature(OT_TAG_KERN, 0);
    CheckTrue(Shaper.ShapeText(FontFace, 'To', 1, 2, Layout, RunOverrideOff));
    CheckEquals(SumGlyphAdvances(RunKernOff), SumGlyphAdvances(RunOverrideOff), 0.01,
      'Explicit kern=0 feature should override Kerning=True');

    // Kerning = False overridden by Features = [('kern', 1)]
    Layout := DefaultTextLayout;
    Layout.Kerning := False;
    SetLength(Layout.Features, 1);
    Layout.Features[0] := MakeFontFeature(OT_TAG_KERN, 1);
    CheckTrue(Shaper.ShapeText(FontFace, 'To', 1, 2, Layout, RunOverrideOn));
    CheckEquals(SumGlyphAdvances(RunKernOn), SumGlyphAdvances(RunOverrideOn), 0.01,
      'Explicit kern=1 feature should override Kerning=False');
  finally
    DeleteObject(Font);
  end;
end;

procedure TTestTextShapingUniscribe.TestLigatureDefaultAndDisabled;
var
  Font: HFONT;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  Layout: TTextLayout;
  RunDefault, RunLigaOn, RunNoLiga: TShapedGlyphRun32;
begin
  // Calibri ships on Windows with standard OpenType 'liga' for "fi" and "fl"
  Font := CreateTestHFont('Calibri', 48);
  try
    FontFace := TGDIFontFace32.Create(Font);
    Shaper := TUniscribeTextShaper32.Create;

    // Default shaping should collapse "fi" into a single ligature glyph
    Layout := DefaultTextLayout;
    CheckTrue(Shaper.ShapeText(FontFace, 'fi', 1, 2, Layout, RunDefault));

    // Explicit liga=1
    SetLength(Layout.Features, 1);
    Layout.Features[0] := MakeFontFeature(OT_TAG_LIGA, 1);
    CheckTrue(Shaper.ShapeText(FontFace, 'fi', 1, 2, Layout, RunLigaOn));

    // Disabling 'liga' should keep "f" and "i" as 2 separate glyphs
    Layout.Features[0] := MakeFontFeature(OT_TAG_LIGA, 0);
    CheckTrue(Shaper.ShapeText(FontFace, 'fi', 1, 2, Layout, RunNoLiga));

    CheckEquals(1, Length(RunDefault.Glyphs),
      Format('Default Calibri "fi" glyphs=%d (explicit liga=1 glyphs=%d, liga=0 glyphs=%d)',
        [Length(RunDefault.Glyphs), Length(RunLigaOn.Glyphs), Length(RunNoLiga.Glyphs)]));
    CheckEquals(1, Length(RunDefault.Clusters), 'Ligature "fi" should form 1 cluster');
    CheckEquals(0, RunDefault.Clusters[0].TextIndex);
    CheckEquals(2, RunDefault.Clusters[0].TextLength);
    CheckEquals(1, RunDefault.Clusters[0].GlyphCount);

    CheckEquals(2, Length(RunNoLiga.Glyphs), 'With liga=0, "fi" should stay 2 glyphs');
    CheckEquals(2, Length(RunNoLiga.Clusters), 'With liga=0, "fi" should stay 2 clusters');
  finally
    DeleteObject(Font);
  end;
end;

procedure TTestTextShapingUniscribe.TestCombiningMarkClusterAndOffsets;
var
  Font: HFONT;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  Layout: TTextLayout;
  RunBase, RunAcute, RunStacked: TShapedGlyphRun32;
  TextAcute, TextStacked: UnicodeString;
  HasMarkOffset: Boolean;
  i: Integer;
begin
  Font := CreateTestHFont('Segoe UI', 48);
  try
    FontFace := TGDIFontFace32.Create(Font);
    Shaper := TUniscribeTextShaper32.Create;
    Layout := DefaultTextLayout;

    // Baseline single 'e'
    CheckTrue(Shaper.ShapeText(FontFace, 'e', 1, 1, Layout, RunBase));
    CheckEquals(1, Length(RunBase.Glyphs));

    // 'e' + U+0301 (combining acute accent)
    TextAcute := 'e' + #$0301;
    CheckTrue(Shaper.ShapeText(FontFace, TextAcute, 1, Length(TextAcute), Layout, RunAcute));
    CheckEquals(1, Length(RunAcute.Clusters), 'e + U+0301 should form a single cluster');
    CheckEquals(2, RunAcute.Clusters[0].TextLength, 'Cluster should cover both base and mark');
    // The combining mark must not add horizontal spacing advance beyond base 'e'
    CheckEquals(RunBase.Clusters[0].AdvanceX, RunAcute.Clusters[0].AdvanceX, 0.5,
      'Combining mark should not advance horizontally like a spacing character');

    // 'q' + U+0308 (diaeresis) + U+0304 (macron) -> cannot precompose, so must
    // produce multiple glyphs in 1 cluster with zero-advance marks and GPOS 2D offsets
    TextStacked := 'q' + #$0308 + #$0304;
    CheckTrue(Shaper.ShapeText(FontFace, TextStacked, 1, Length(TextStacked), Layout, RunStacked));
    CheckEquals(1, Length(RunStacked.Clusters), 'q + U+0308 + U+0304 should form 1 cluster');
    CheckEquals(3, RunStacked.Clusters[0].TextLength);
    CheckTrue(Length(RunStacked.Glyphs) >= 2, 'Stacked diacritics should produce multiple glyphs in cluster');

    HasMarkOffset := False;
    for i := 1 to High(RunStacked.Glyphs) do
    begin
      CheckEquals(0.0, RunStacked.Glyphs[i].AdvanceX, 0.05,
        'Combining mark glyph should have 0 horizontal advance');
      if (Abs(RunStacked.Glyphs[i].AdvanceOffset) > 0.01) or (Abs(RunStacked.Glyphs[i].AscenderOffset) > 0.01) then
        HasMarkOffset := True;
    end;
    CheckTrue(HasMarkOffset, 'Stacked combining marks should have non-zero GPOS 2D placement offsets');
  finally
    DeleteObject(Font);
  end;
end;

procedure TTestTextShapingUniscribe.TestNonBreakingSpaceNotBreakable;
var
  Font: HFONT;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  Layout: TTextLayout;
  Run: TShapedGlyphRun32;
  S: UnicodeString;
begin
  Font := CreateTestHFont('Segoe UI', 24);
  try
    FontFace := TGDIFontFace32.Create(Font);
    Shaper := TUniscribeTextShaper32.Create;
    Layout := DefaultTextLayout;

    // Regular space vs NBSP (U+00A0)
    S := 'A B' + #$00A0 + 'C';
    CheckTrue(Shaper.ShapeText(FontFace, S, 1, Length(S), Layout, Run));
    CheckEquals(5, Length(Run.Clusters));

    CheckTrue(Run.Clusters[1].IsWhitespace, 'Regular space should be whitespace');
    CheckEquals(Ord(TextBreakBreakable), Ord(Run.Clusters[1].BreakCategory), 'Regular space should be breakable');

    CheckFalse(Run.Clusters[3].IsWhitespace, 'U+00A0 NBSP must not be stretchable whitespace');
    CheckEquals(Ord(TextBreakNoBreak), Ord(Run.Clusters[3].BreakCategory), 'U+00A0 NBSP must be TextBreakNoBreak');
  finally
    DeleteObject(Font);
  end;
end;

procedure TTestTextShapingUniscribe.TestEndToEndMeasureAndPath;
var
  Font: HFONT;
  Layout: TTextLayout;
  RectOn, RectOff, Bounds: TFloatRect;
  Path: TFlattenedPath;
  WidthOn, WidthOff: Single;
begin
  Font := CreateTestHFont('Segoe UI', 48);
  try
    Layout := DefaultTextLayout;
    Layout.SingleLine := True;
    Layout.Kerning := True;
    RectOn := TextToolsWin.MeasureText(Font, FloatRect(0, 0, 1000, 200), 'AVAV', Layout);

    Layout.Kerning := False;
    RectOff := TextToolsWin.MeasureText(Font, FloatRect(0, 0, 1000, 200), 'AVAV', Layout);

    WidthOn := RectOn.Right - RectOn.Left;
    WidthOff := RectOff.Right - RectOff.Left;
    CheckTrue(WidthOn < WidthOff - 1.0,
      Format('End-to-end MeasureText("AVAV") kerned (%.3f) should be narrower than unkerned (%.3f)', [WidthOn, WidthOff]));

    Path := TFlattenedPath.Create;
    try
      Layout := DefaultTextLayout;
      Layout.SingleLine := True;
      Bounds := FloatRect(0, 0, 1000, 200);
      TextToolsWin.TextToPath(Font, Path, Bounds, 'fi e' + #$0301, Layout);
      CheckTrue(Length(Path.Path) > 0, 'TextToPath should emit vector contours for shaped text');
    finally
      Path.Free;
    end;
  finally
    DeleteObject(Font);
  end;
end;

initialization
  RegisterTest('Text/Shaping/Uniscribe', TTestTextShapingUniscribe.Suite);

end.
