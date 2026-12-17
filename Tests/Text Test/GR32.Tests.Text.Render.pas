unit GR32.Tests.Text.Render;

interface

uses
  Winapi.Windows,
  System.Types,
  System.SysUtils,
  Vcl.Graphics,
  TestFramework,
  GR32,
  GR32_Backends,
  GR32_Brushes,
  GR32_Paths,
  GR32.Text.Types;

type
  TTestTextRenderAndCanvas = class(TTestCase)
  private
    function CountNonZeroPixels(ABitmap: TBitmap32): Integer;
    function CountPartialAlphaPixels(ABitmap: TBitmap32): Integer;
  published
    procedure TestCanvasShapingSupportAndRenderShapedGlyph;
    procedure TestBitmapRenderTextAntiAliasVsAliased;
    procedure TestBitmapRenderTextClipping;
    procedure TestBitmapRenderTextUnderlineAndStrikeout;
    procedure TestBitmapRenderTextTranslucentMergeAndBlend;
    procedure TestBitmapRenderTextComplexDiacritic;
  end;

implementation

{ TTestTextRenderAndCanvas }

function TTestTextRenderAndCanvas.CountNonZeroPixels(ABitmap: TBitmap32): Integer;
var
  i: Integer;
  P: PColor32;
begin
  Result := 0;
  P := PColor32(ABitmap.Bits);
  for i := 0 to ABitmap.Width * ABitmap.Height - 1 do
  begin
    if (P^ <> 0) then
      Inc(Result);
    Inc(P);
  end;
end;

function TTestTextRenderAndCanvas.CountPartialAlphaPixels(ABitmap: TBitmap32): Integer;
var
  i: Integer;
  P: PColor32;
  A: Byte;
begin
  Result := 0;
  P := PColor32(ABitmap.Bits);
  for i := 0 to ABitmap.Width * ABitmap.Height - 1 do
  begin
    A := AlphaComponent(P^);
    if (A > 0) and (A < 255) then
      Inc(Result);
    Inc(P);
  end;
end;

procedure TTestTextRenderAndCanvas.TestCanvasShapingSupportAndRenderShapedGlyph;
var
  Bmp: TBitmap32;
  Canvas32: TCanvas32;
  Brush: TSolidBrush;
  ShapingSupport: ITextShapingSupport;
  Layout: TTextLayout;
  Run: TShapedGlyphRun32;
  Metrics: TGlyphMetrics32;
  PenX: TFloat;
  i: Integer;
begin
  Bmp := TBitmap32.Create(200, 100);
  try
    Bmp.Clear(0);
    Bmp.Font.Name := 'Calibri';
    Bmp.Font.Size := 28;
    Bmp.CombineMode := cmMerge;

    CheckTrue(Supports(Bmp.Backend, ITextShapingSupport, ShapingSupport),
      'TGDIBackend must support ITextShapingSupport');

    Canvas32 := TCanvas32.Create(Bmp);
    try
      Brush := TSolidBrush.Create(Canvas32.Brushes);
      Brush.FillColor := clWhite32;

      Layout := DefaultTextLayout;
      CheckTrue(Canvas32.ShapeText('fi', Layout, Run));
      CheckEquals(1, Length(Run.Glyphs), 'Calibri "fi" should shape to 1 ligature glyph');

      CheckTrue(Canvas32.GetSingleGlyphMetrics(Run.Glyphs[0].GlyphID, Metrics));
      CheckTrue(Metrics.Valid);
      CheckTrue(Metrics.AdvanceX > 0);

      PenX := 10;
      Canvas32.BeginUpdate;
      try
        for i := 0 to High(Run.Glyphs) do
        begin
          Canvas32.RenderShapedGlyph(Run.Glyphs[i].GlyphID,
            PenX + Run.Glyphs[i].AdvanceOffset,
            60 - Run.Glyphs[i].AscenderOffset);
          PenX := PenX + Run.Glyphs[i].AdvanceX;
        end;
      finally
        Canvas32.EndUpdate;
      end;

      CheckTrue(CountNonZeroPixels(Bmp) > 50, 'RenderShapedGlyph should render visible pixels');
    finally
      Canvas32.Free;
    end;
  finally
    Bmp.Free;
  end;
end;

procedure TTestTextRenderAndCanvas.TestBitmapRenderTextAntiAliasVsAliased;
var
  BmpAA, BmpAliased: TBitmap32;
begin
  BmpAA := TBitmap32.Create(200, 100);
  BmpAliased := TBitmap32.Create(200, 100);
  try
    BmpAA.Clear(0);
    BmpAA.CombineMode := cmMerge;
    BmpAA.Font.Name := 'Segoe UI';
    BmpAA.Font.Size := 28;
    BmpAA.RenderText(10, 10, 'AVO', clWhite32, True);

    BmpAliased.Clear(0);
    BmpAliased.CombineMode := cmMerge;
    BmpAliased.Font.Name := 'Segoe UI';
    BmpAliased.Font.Size := 28;
    BmpAliased.RenderText(10, 10, 'AVO', clWhite32, False);

    CheckTrue(CountNonZeroPixels(BmpAA) > 100, 'Anti-aliased RenderText should draw visible pixels');
    CheckTrue(CountPartialAlphaPixels(BmpAA) > 20, 'Anti-aliased RenderText should produce partial-alpha edge pixels');

    CheckTrue(CountNonZeroPixels(BmpAliased) > 100, 'Aliased RenderText should draw visible pixels');
    CheckEquals(0, CountPartialAlphaPixels(BmpAliased),
      'Aliased RenderText with opaque color should have strictly binary alpha (0 or 255)');
  finally
    BmpAliased.Free;
    BmpAA.Free;
  end;
end;

procedure TTestTextRenderAndCanvas.TestBitmapRenderTextClipping;
var
  Bmp: TBitmap32;
  Clip: TRect;
  x, y: Integer;
begin
  Bmp := TBitmap32.Create(200, 100);
  try
    Bmp.Clear(0);
    Bmp.CombineMode := cmMerge;
    Bmp.Font.Name := 'Segoe UI';
    Bmp.Font.Size := 32;

    Clip := Rect(20, 20, 60, 60);
    Bmp.ClipRect := Clip;
    Bmp.RenderText(10, 10, 'HELLO WORLD', clWhite32, True);

    // Ensure pixels exist inside ClipRect and zero pixels exist outside ClipRect
    CheckTrue(CountNonZeroPixels(Bmp) > 0, 'RenderText should draw pixels inside ClipRect');
    for y := 0 to Bmp.Height - 1 do
      for x := 0 to Bmp.Width - 1 do
        if (x < Clip.Left) or (x >= Clip.Right) or (y < Clip.Top) or (y >= Clip.Bottom) then
          CheckEquals(0, Integer(Bmp.Pixel[x, y]),
            Format('Pixel (%d,%d) outside ClipRect must remain untouched', [x, y]));
  finally
    Bmp.Free;
  end;
end;

procedure TTestTextRenderAndCanvas.TestBitmapRenderTextUnderlineAndStrikeout;
var
  BmpPlain, BmpDecorated: TBitmap32;
  PlainCount, DecoratedCount: Integer;
begin
  BmpPlain := TBitmap32.Create(200, 100);
  BmpDecorated := TBitmap32.Create(200, 100);
  try
    BmpPlain.Clear(0);
    BmpPlain.CombineMode := cmMerge;
    BmpPlain.Font.Name := 'Segoe UI';
    BmpPlain.Font.Size := 24;
    BmpPlain.RenderText(10, 10, 'Test', clWhite32, True);
    PlainCount := CountNonZeroPixels(BmpPlain);

    BmpDecorated.Clear(0);
    BmpDecorated.CombineMode := cmMerge;
    BmpDecorated.Font.Name := 'Segoe UI';
    BmpDecorated.Font.Size := 24;
    BmpDecorated.Font.Style := [fsUnderline, fsStrikeOut];
    BmpDecorated.RenderText(10, 10, 'Test', clWhite32, True);
    DecoratedCount := CountNonZeroPixels(BmpDecorated);

    CheckTrue(DecoratedCount > PlainCount + 30,
      Format('Underline+Strikeout pixel count (%d) should exceed plain (%d)', [DecoratedCount, PlainCount]));
  finally
    BmpDecorated.Free;
    BmpPlain.Free;
  end;
end;

procedure TTestTextRenderAndCanvas.TestBitmapRenderTextTranslucentMergeAndBlend;
var
  Bmp: TBitmap32;
  BgColor: TColor32;
  i: Integer;
  P: PColor32;
  ChangedCount: Integer;
begin
  BgColor := Color32(40, 80, 120, 128);
  Bmp := TBitmap32.Create(160, 80);
  try
    Bmp.Clear(BgColor);
    Bmp.CombineMode := cmMerge;
    Bmp.Font.Name := 'Segoe UI';
    Bmp.Font.Size := 24;
    Bmp.RenderText(10, 10, 'Alpha', SetAlpha(clRed32, 180), True);

    ChangedCount := 0;
    P := PColor32(Bmp.Bits);
    for i := 0 to Bmp.Width * Bmp.Height - 1 do
    begin
      if (P^ <> BgColor) then
      begin
        Inc(ChangedCount);
        CheckTrue(AlphaComponent(P^) >= AlphaComponent(BgColor),
          'cmMerge on translucent background should not lower alpha');
      end;
      Inc(P);
    end;
    CheckTrue(ChangedCount > 50, 'Translucent RenderText should modify pixels');
  finally
    Bmp.Free;
  end;
end;

procedure TTestTextRenderAndCanvas.TestBitmapRenderTextComplexDiacritic;
var
  Bmp: TBitmap32;
begin
  Bmp := TBitmap32.Create(160, 80);
  try
    Bmp.Clear(0);
    Bmp.CombineMode := cmMerge;
    Bmp.Font.Name := 'Segoe UI';
    Bmp.Font.Size := 28;
    Bmp.RenderText(10, 10, 'e' + #$0301 + ' q' + #$0308 + #$0304, clWhite32, True);
    CheckTrue(CountNonZeroPixels(Bmp) > 50, 'Complex diacritic RenderText should render visible pixels');
  finally
    Bmp.Free;
  end;
end;

initialization
  RegisterTest('Text/Render', TTestTextRenderAndCanvas.Suite);

end.
