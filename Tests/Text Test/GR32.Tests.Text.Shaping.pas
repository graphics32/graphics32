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
  GR32.Text.Cache,
  GR32.Text.Win,
  GR32.Text.Win.GDI,
  GR32.Text.Win.DirectWrite;

type
  TTestTextShapingBase = class(TTestCase)
  protected
    FPrevProvider: TWindowsTextProvider;
    function ProviderKind: TWindowsTextProvider; virtual; abstract;
    procedure CreateFontFaceAndShaper(AFont: HFONT; out AFontFace: IFontFace32; out AShaper: ITextShaper32); virtual; abstract;
    function CreateTestHFont(const AFaceName: string; AHeightPx: Integer): HFONT;
    function SumGlyphAdvances(const ARun: TShapedGlyphRun32): Single;
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestGposKerningOnOff;
    procedure TestExplicitKernFeatureOverride;
    procedure TestLigatureDefaultAndDisabled;
    procedure TestCombiningMarkClusterAndOffsets;
    procedure TestNonBreakingSpaceNotBreakable;
    procedure TestEndToEndMeasureAndPath;
    procedure TestGlyphOutlineAndCacheReplay;
  end;

  TTestTextShapingUniscribe = class(TTestTextShapingBase)
  protected
    function ProviderKind: TWindowsTextProvider; override;
    procedure CreateFontFaceAndShaper(AFont: HFONT; out AFontFace: IFontFace32; out AShaper: ITextShaper32); override;
  end;

  TTestTextShapingDirectWrite = class(TTestTextShapingBase)
  protected
    function ProviderKind: TWindowsTextProvider; override;
    procedure CreateFontFaceAndShaper(AFont: HFONT; out AFontFace: IFontFace32; out AShaper: ITextShaper32); override;
  end;

  TTestTextProviderParity = class(TTestCase)
  private
    function CreateTestHFont(const AFaceName: string; AHeightPx: Integer): HFONT;
  published
    procedure TestDirectWriteAvailableAndProviderSwitching;
    procedure TestCrossProviderGlyphAndAdvanceParity;
  end;

implementation

{ TTestTextShapingBase }

procedure TTestTextShapingBase.SetUp;
begin
  inherited;
  FPrevProvider := GetWindowsTextProvider;
  SetWindowsTextProvider(ProviderKind);
end;

procedure TTestTextShapingBase.TearDown;
begin
  SetWindowsTextProvider(FPrevProvider);
  inherited;
end;

function TTestTextShapingBase.CreateTestHFont(const AFaceName: string; AHeightPx: Integer): HFONT;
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

function TTestTextShapingBase.SumGlyphAdvances(const ARun: TShapedGlyphRun32): Single;
var
  i: Integer;
begin
  Result := 0.0;
  for i := 0 to High(ARun.Glyphs) do
    Result := Result + ARun.Glyphs[i].AdvanceX;
end;

procedure TTestTextShapingBase.TestGposKerningOnOff;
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
    CreateFontFaceAndShaper(Font, FontFace, Shaper);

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

procedure TTestTextShapingBase.TestExplicitKernFeatureOverride;
var
  Font: HFONT;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  Layout: TTextLayout;
  RunKernOn, RunKernOff, RunOverrideOff, RunOverrideOn: TShapedGlyphRun32;
begin
  Font := CreateTestHFont('Segoe UI', 48);
  try
    CreateFontFaceAndShaper(Font, FontFace, Shaper);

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

procedure TTestTextShapingBase.TestLigatureDefaultAndDisabled;
var
  Font: HFONT;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  Layout: TTextLayout;
  RunDefault, RunNoLiga: TShapedGlyphRun32;
begin
  // Calibri ships on Windows with standard OpenType 'liga' for "fi" and "fl"
  Font := CreateTestHFont('Calibri', 48);
  try
    CreateFontFaceAndShaper(Font, FontFace, Shaper);

    // Default shaping should collapse "fi" into a single ligature glyph
    Layout := DefaultTextLayout;
    CheckTrue(Shaper.ShapeText(FontFace, 'fi', 1, 2, Layout, RunDefault));

    // Disabling 'liga' should keep "f" and "i" as 2 separate glyphs
    SetLength(Layout.Features, 1);
    Layout.Features[0] := MakeFontFeature(OT_TAG_LIGA, 0);
    CheckTrue(Shaper.ShapeText(FontFace, 'fi', 1, 2, Layout, RunNoLiga));

    CheckEquals(1, Length(RunDefault.Glyphs), 'Default Calibri "fi" should form 1 ligature glyph');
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

procedure TTestTextShapingBase.TestCombiningMarkClusterAndOffsets;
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
    CreateFontFaceAndShaper(Font, FontFace, Shaper);
    Layout := DefaultTextLayout;

    // Baseline single 'e'
    CheckTrue(Shaper.ShapeText(FontFace, 'e', 1, 1, Layout, RunBase));
    CheckEquals(1, Length(RunBase.Glyphs));

    // 'e' + U+0301 (combining acute accent)
    TextAcute := 'e' + #$0301;
    CheckTrue(Shaper.ShapeText(FontFace, TextAcute, 1, Length(TextAcute), Layout, RunAcute));
    CheckEquals(1, Length(RunAcute.Clusters), 'e + U+0301 should form a single cluster');
    CheckEquals(2, RunAcute.Clusters[0].TextLength, 'Cluster should cover both base and mark');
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

procedure TTestTextShapingBase.TestNonBreakingSpaceNotBreakable;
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
    CreateFontFaceAndShaper(Font, FontFace, Shaper);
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

procedure TTestTextShapingBase.TestEndToEndMeasureAndPath;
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

procedure TTestTextShapingBase.TestGlyphOutlineAndCacheReplay;
var
  Font: HFONT;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
  GlyphID: Cardinal;
  Metrics1, Metrics2: TGlyphMetrics32;
  Path1, Path2: TFlattenedPath;
begin
  Font := CreateTestHFont('Segoe UI', 48);
  try
    CreateFontFaceAndShaper(Font, FontFace, Shaper);
    GlyphID := FontFace.GetGlyphID(Ord('A'));
    CheckTrue(GlyphID <> 0, 'Glyph ID for "A" should be non-zero');

    Path1 := TFlattenedPath.Create;
    Path2 := TFlattenedPath.Create;
    try
      // First call populates glyph cache, second call replays from glyph cache
      CheckTrue(FontFace.GetGlyphOutline(GlyphID, Metrics1, Path1, 10, 20));
      CheckTrue(FontFace.GetGlyphOutline(GlyphID, Metrics2, Path2, 10, 20));

      CheckTrue(Length(Path1.Path) >= 2, '"A" outline should have outer + inner counter contours');
      CheckEquals(Length(Path1.Path), Length(Path2.Path), 'Cached replay contour count should match');
      CheckEquals(Length(Path1.Path[0]), Length(Path2.Path[0]), 'Cached replay vertex count should match');
      CheckEquals(Path1.Path[0, 0].X, Path2.Path[0, 0].X, 0.01, 'Cached replay X coordinate should match');
      CheckEquals(Path1.Path[0, 0].Y, Path2.Path[0, 0].Y, 0.01, 'Cached replay Y coordinate should match');
    finally
      Path2.Free;
      Path1.Free;
    end;
  finally
    DeleteObject(Font);
  end;
end;

{ TTestTextShapingUniscribe }

function TTestTextShapingUniscribe.ProviderKind: TWindowsTextProvider;
begin
  Result := wtpUniscribeGDI;
end;

procedure TTestTextShapingUniscribe.CreateFontFaceAndShaper(AFont: HFONT;
  out AFontFace: IFontFace32; out AShaper: ITextShaper32);
begin
  AFontFace := TGDIFontFace32.Create(AFont);
  AShaper := TUniscribeTextShaper32.Create;
end;

{ TTestTextShapingDirectWrite }

function TTestTextShapingDirectWrite.ProviderKind: TWindowsTextProvider;
begin
  Result := wtpDirectWrite;
end;

procedure TTestTextShapingDirectWrite.CreateFontFaceAndShaper(AFont: HFONT;
  out AFontFace: IFontFace32; out AShaper: ITextShaper32);
begin
  AFontFace := TDWriteFontFace32.Create(AFont);
  AShaper := TDWriteTextShaper32.Create;
end;

{ TTestTextProviderParity }

function TTestTextProviderParity.CreateTestHFont(const AFaceName: string; AHeightPx: Integer): HFONT;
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

procedure TTestTextProviderParity.TestDirectWriteAvailableAndProviderSwitching;
var
  Prev: TWindowsTextProvider;
  Font: HFONT;
  FontFace: IFontFace32;
  Shaper: ITextShaper32;
begin
  CheckTrue(IsDirectWriteAvailable, 'DirectWrite should be available on Windows 7+');

  Prev := GetWindowsTextProvider;
  Font := CreateTestHFont('Segoe UI', 32);
  try
    SetWindowsTextProvider(wtpAuto);
    TextToolsWin.CreateFontFaceAndShaper(Font, FontFace, Shaper);
    CheckTrue(FontFace is TDWriteFontFace32, 'wtpAuto should select DirectWrite by default');
    CheckTrue(Shaper is TDWriteTextShaper32);

    SetWindowsTextProvider(wtpUniscribeGDI);
    TextToolsWin.CreateFontFaceAndShaper(Font, FontFace, Shaper);
    CheckTrue(FontFace is TGDIFontFace32, 'wtpUniscribeGDI should select GDI + Uniscribe');
    CheckTrue(Shaper is TUniscribeTextShaper32);

    SetWindowsTextProvider(wtpDirectWrite);
    TextToolsWin.CreateFontFaceAndShaper(Font, FontFace, Shaper);
    CheckTrue(FontFace is TDWriteFontFace32, 'wtpDirectWrite should select DirectWrite');
    CheckTrue(Shaper is TDWriteTextShaper32);
  finally
    DeleteObject(Font);
    SetWindowsTextProvider(Prev);
  end;
end;

procedure TTestTextProviderParity.TestCrossProviderGlyphAndAdvanceParity;
var
  Font: HFONT;
  FaceDW, FaceGDI: IFontFace32;
  ShaperDW, ShaperGDI: ITextShaper32;
  Layout: TTextLayout;
  RunDW, RunGDI: TShapedGlyphRun32;
  i: Integer;
begin
  Font := CreateTestHFont('Calibri', 48);
  try
    FaceDW := TDWriteFontFace32.Create(Font);
    ShaperDW := TDWriteTextShaper32.Create;
    FaceGDI := TGDIFontFace32.Create(Font);
    ShaperGDI := TUniscribeTextShaper32.Create;

    // Compare shaped glyphs and advances for "AV fi To"
    Layout := DefaultTextLayout;
    Layout.Kerning := True;
    CheckTrue(ShaperDW.ShapeText(FaceDW, 'AV fi To', 1, 8, Layout, RunDW));
    CheckTrue(ShaperGDI.ShapeText(FaceGDI, 'AV fi To', 1, 8, Layout, RunGDI));

    CheckEquals(Length(RunGDI.Glyphs), Length(RunDW.Glyphs),
      'DirectWrite and Uniscribe should produce the same glyph count for "AV fi To"');
    CheckEquals(Length(RunGDI.Clusters), Length(RunDW.Clusters),
      'DirectWrite and Uniscribe should produce the same cluster count for "AV fi To"');

    for i := 0 to High(RunDW.Glyphs) do
    begin
      CheckEquals(RunGDI.Glyphs[i].GlyphID, RunDW.Glyphs[i].GlyphID,
        Format('GlyphID mismatch at index %d', [i]));
      CheckEquals(RunGDI.Glyphs[i].AdvanceX, RunDW.Glyphs[i].AdvanceX, 0.05,
        Format('AdvanceX mismatch at index %d', [i]));
    end;
  finally
    DeleteObject(Font);
  end;
end;

initialization
  RegisterTest('Text/Shaping/Uniscribe', TTestTextShapingUniscribe.Suite);
  RegisterTest('Text/Shaping/DirectWrite', TTestTextShapingDirectWrite.Suite);
  RegisterTest('Text/Shaping/Parity', TTestTextProviderParity.Suite);

end.
