unit GR32.Tests.SVG.Renderer;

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
 * Portions created by the Initial Developer are Copyright (C) 2008-2026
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
  SysUtils, Classes,
  GR32, GR32_Transforms, GR32_Polygons,
  GR32.SVG.Types, GR32.SVG.Tree, GR32.SVG.Renderer;

type
  TTestSvgRenderer = class(TTestCase)
  private
    procedure CheckColor(Expected, Actual: TColor32; Tolerance: TColor32; const Msg: string = '');
  published
    procedure TestPathRasterization;
    procedure TestTransformStack;
    procedure TestGradientFillRendering;
    procedure TestGroupOpacityCompositing;
    procedure TestClipPathCompositing;
    procedure TestDirectShapeClipPath;
    procedure TestClipRuleEvenOdd;
    procedure TestMaskCompositing;
    procedure TestBitmapPool;
    procedure TestPatternFillAndStrokeRendering;
    procedure TestPatternWithDefaultChildFill;
    procedure TestPatternSizingAndLargeBounds;
    procedure TestInkscapeGradientWithFallbackColor;
    procedure TestStrokeWidthRendering;
    procedure TestRadialGradientReflect;
    procedure TestMarkerRendering;
    procedure TestObjectBoundingBoxMaskAndGradient;
    procedure TestMixBlendModeAndIsolationRendering;
    procedure TestSymbolRendering;
    procedure TestFilterRendering;
    procedure TestFilterWithClipPath;
    procedure TestGroupMaskFilterCombination;
    procedure TestFilterBackgroundImage;
    procedure TestEnableBackgroundRootZoomPan;
    procedure TestFilterFillAndStrokePaint;
    procedure TestNullAndUnresolvedFilterRendering;
    procedure TestFeColorMatrixRendering;
    procedure TestFeCompositeArithmeticRendering;
    procedure TestFeCompositeDropShadowRendering;
    procedure TestFeComponentTransferRendering;
    procedure TestNestedSvgViewportComponentTransfer;
    procedure TestFeDropShadowRendering;
    procedure TestFeDropShadowFilterRegionClipping;
    procedure TestFeDropShadowWithPercentageCoordinates;
    procedure TestFeDropShadowAnisotropicBlur;
    procedure TestFeTurbulenceRendering;
    procedure TestFeMorphologyFilterRendering;
    procedure TestFeDisplacementMapFilterRendering;
    procedure TestFeConvolveMatrixFilterRendering;
    procedure TestFeImageFilterRendering;
    procedure TestTextRendering;
    procedure TestTextAreaRendering;
    procedure TestTextRotationRendering;
    procedure TestTextPathRendering;
    procedure TestTextPathTextLengthRendering;
    procedure TestTextOpacityRendering;
    procedure TestEscapedTextRendering;
    procedure TestUserTransformTextSnippet;
    procedure TestImageRendering;
    procedure TestSvgSubDocumentImageScaling;
    procedure TestSvgSubDocumentImageNoViewBox;
    procedure TestNestedSvgAndCurrentColorRendering;
    procedure TestColorInheritRendering;
    procedure TestDocumentAndRendererCurrentColorRendering;
    procedure TestUncoloredSvgGlyphCurrentColorRendering;
    procedure TestSwitchRendering;
    procedure TestUserSpaceOnUsePercentageGradient;
    procedure TestPatternScaling;
    procedure TestRoiPolygonRendering;
    procedure TestRoiFilterBlurRendering;
    procedure TestTransformedFilterRendering;
    procedure TestTransformedFilterTileRendering;
    procedure TestObjectBoundingBoxClipPathRoi;
    procedure TestGradientAndPatternFillOpacity;
    procedure TestPatternTransform;
    procedure TestGradientTransformObjectBoundingBox;
    procedure TestFeGaussianBlurDirectional;
    procedure TestDirectionalFilterOffsetRoi;
    procedure TestFeTileFilterRendering;
    procedure TestFilterPrimitiveSubregionAllocation;
    procedure TestThemeFillAndStrokeColor;
    procedure TestConicalGradientRendering;
    procedure TestMarkerViewBoxOffset;
    procedure TestFilterPrimitiveUnitsObjectBoundingBox;
    procedure TestTransformedFilterSmallBitmap;
    procedure TestTextPathRepeatedRenderNoShift;
    procedure TestShapeFlatteningAtLargeCanvasScale;
    procedure TestClipPathOpacityIgnored;
    procedure TestClipPathChildFillNone;
    procedure TestClipPathTransform;
    procedure TestFeDiffuseLightingAndSpecularLighting;
    procedure TestW3CFiltersLight03;
    procedure TestStrokeLinejoinArcsNearStraightCubicBeziers;
    procedure TestVisibilityHiddenOnGroupWithVisibleChild;
    procedure TestVisibilityInheritanceThroughUse;
    procedure TestMixedXmlSpaceRendering;
    procedure TestKerningAndFontKerningRendering;
    procedure TestImageClipProperty;
    procedure TestMatrixIsSimilarity;
    procedure TestSimilarityTransformGaussianBlurFastPath;
    procedure TestBitmapPoolAgeAndLRUEviction;
    procedure TestClipPathCircleShorthand;
    procedure TestClipPathCircleRadiusAndPosition;
    procedure TestClipPathEllipseShorthand;
    procedure TestClipPathEllipseRadiiAndPosition;
    procedure TestClipPathRectBasicAndGeometryBox;
    procedure TestClipPathRectRoundedAndEdgeCases;
    procedure TestClipPathInsetBasicAndGeometryBox;
    procedure TestClipPathInsetRoundedAndEdgeCases;
    procedure TestClipPathXywhBasicAndGeometryBox;
    procedure TestClipPathXywhRoundedAndEdgeCases;
    procedure TestClipPathGeometryBoxStandalone;
    procedure TestClipPathPolygonBasicAndGeometryBox;
    procedure TestClipPathPolygonFillRuleAndEdgeCases;
    procedure TestClipPathPathBasicAndGeometryBox;
    procedure TestClipPathPathFillRuleCurvesAndEdgeCases;
    procedure TestClipPathOnTransformedText;
    procedure TestClipPathWithStyledTextChild;
    procedure TestMaskType;
    procedure TestMaskOnSelf;
    procedure TestFillAndStrokeInherit;
    procedure TestMarkerDefaultClipAndOverflow;
    procedure TestTextDecorationRendering;
    procedure TestShapedGlyphTextRendering;
    procedure TestTextAnchorMultiTspanChunk;
    procedure TestTspanObjectBoundingBoxGradient;
    procedure TestStrokePaintServerUsesUnstrokedObjectBounds;
    procedure TestFilterObjectBoundingBoxOnText;
    procedure TestGroupNoFillZeroStrokeWidthNotCulled;
    procedure TestGroupWithNestedTspanNotCulledOnPan;
    procedure TestTspanAndTextPathTransformIgnored;
    procedure TestFilterTransformIgnoredAndBlurSigma;
    procedure TestSvgBackgroundColor;
  end;

implementation

uses
  Types,
  Math,
  GR32.SVG.Utf8;

{ TTestSvgRenderer }

procedure TTestSvgRenderer.TestPathRasterization;

  function Hue(RGB: TColor32): Single;
  const
    // reciprocal mul. opt.
    R6 = 1 / 6;
  var
    R, G, B, D, Cmax, Cmin: Single;
  begin
    R := RedComponent(RGB) * COne255th;
    G := GreenComponent(RGB) * COne255th;
    B := BlueComponent(RGB) * COne255th;

    Cmax := Max(R, Max(G, B));
    Cmin := Min(R, Min(G, B));

    if Cmax = Cmin then
      Result := 0
    else
    begin
      D := Cmax - Cmin;
      if R = Cmax then
        Result := (G - B) / D
      else
      if G = Cmax then
        Result := 2 + (B - R) / D
      else
        Result := 4 + (R - G) / D;

      Result := Result * R6;

      if Result < 0 then
        Result := Result + 1;
    end;
  end;


var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
  centerPixel: TColor32;
  expectedRangeCount, doubleTransformedRangeCount, x, y: Integer;
  RedCount: integer;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(100, 100, False);
    bmp.Clear(clWhite32);

    xml := '<svg width="100" height="100">' +
           '  <rect x="25" y="25" width="50" height="50" fill="red"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        centerPixel := bmp.Pixel[50, 50];
        CheckEquals(clRed32, centerPixel, 'Center pixel should be red');
        CheckEquals(clWhite32, bmp.Pixel[5, 5], 'Top-left pixel should be white');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    // Test tspan inside textPath with dy baseline shift and custom fill color
    bmp.SetSize(400, 200, True);
    xml := '<svg width="400" height="200">' +
           '  <defs><path id="line1" d="M 50 100 L 350 100"/></defs>' +
           '  <text font-size="24px" fill="blue">' +
           '    <textPath href="#line1">Normal <tspan dy="-30" fill="red">Up</tspan><tspan dy="30"> Down</tspan></textPath>' +
           '  </text>' +
           '</svg>';
    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'tspan inside textPath docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Verify that red pixels exist above the baseline (y < 90) for tspan dy="-30" fill="red"
        RedCount := 0;
        for y := 50 to 85 do
          for x := 0 to 399 do
            if (AlphaComponent(bmp.Pixel[x, y]) > 0) and (0.5 - Abs(Hue(bmp.Pixel[x, y]) - 0.5) < 0.01) then
              Inc(RedCount);

        Check(RedCount > 10, Format('tspan dy="-30" fill="red" inside textPath should render red pixels above baseline (found %d red pixels)', [RedCount]));
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    // Test transformed text on path (<text transform="translate(0, 50)"> <textPath href="#curve3">)
    // Ensures text is transformed exactly 1x (Y=100) rather than double-transformed (Y=150)
    xml := '<svg width="200" height="200">' +
           '  <defs><path id="curve3" d="M 10 50 L 190 50"/></defs>' +
           '  <text transform="translate(0, 50)" font-size="20px" fill="blue">' +
           '    <textPath href="#curve3">Transformed Text</textPath>' +
           '  </text>' +
           '</svg>';
    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Transformed textPath docNode should not be nil');
    try
      bmp.SetSize(Ceil(docNode.Width.ToPixels), Ceil(docNode.Height.ToPixels));
      bmp.Clear(clWhite32);

      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        expectedRangeCount := 0;
        doubleTransformedRangeCount := 0;

        for y := 80 to 120 do
          for x := 0 to 199 do
            if bmp.Pixel[x, y] <> clWhite32 then
              Inc(expectedRangeCount);

        for y := 140 to 180 do
          for x := 0 to 199 do
            if bmp.Pixel[x, y] <> clWhite32 then
              Inc(doubleTransformedRangeCount);

        Check(expectedRangeCount > 30, Format('Transformed text on path should render around expected Y=100 (found %d pixels)', [expectedRangeCount]));
        CheckEquals(0, doubleTransformedRangeCount, Format('Transformed text on path should not be double-transformed to Y=150 (found %d pixels)', [doubleTransformedRangeCount]));
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    // Additional check: Default strokeWidth marker scaling under viewBox scaling (preventing double scaling)
    bmp.SetSize(500, 500);
    bmp.Clear(clWhite32);
    xml := '<svg viewBox="0 0 100 100" xmlns="http://www.w3.org/2000/svg">' +
           '  <defs>' +
           '    <marker id="dot500" viewBox="0 0 10 10" refX="5" refY="5" markerWidth="5" markerHeight="5">' +
           '      <circle cx="5" cy="5" r="5" fill="red" />' +
           '    </marker>' +
           '  </defs>' +
           '  <polyline points="15,80 29,50 43,60 57,30 71,40 85,15" fill="none" stroke="grey" ' +
           '   marker-start="url(#dot500)" marker-mid="url(#dot500)" marker-end="url(#dot500)" />' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode for scaled marker test should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Mid-vertex at (29,50) in 100x100 viewBox maps to (145,250) on 500x500 canvas.
        CheckEquals(clRed32, bmp.Pixel[145, 250], 'Marker center at (145,250) should be rendered red');

        // Check pixel slightly outside marker radius (e.g. 25 pixels away at 145, 220).
        // With markerWidth=5 (radius 2.5 in viewBox = 12.5 px on 500x500 canvas), (145, 220) is 30 px away and MUST remain white background!
        // If double-scaled, marker radius would be 12.5 * 5 = 62.5 px and fill (145, 220) with red.
        CheckEquals(clWhite32, bmp.Pixel[145, 220], 'Pixel 30px away from marker center must remain white (marker is not double-scaled)');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    // Test W3C filters-offset-01-b.svg (filterUnits="objectBoundingBox", primitiveUnits default "userSpaceOnUse")
    xml := '<svg width="480" height="360" viewBox="0 0 480 360">' +
           '  <defs>' +
           '    <filter id="FOMTest" filterUnits="objectBoundingBox" x="0" y="0" width="2.5" height="4">' +
           '      <feOffset result="Off1" dx="40" dy="30"/>' +
           '      <feFlood result="F1" flood-color="#408000" flood-opacity=".8"/>' +
           '      <feComposite in2="Off1" operator="in" result="C1"/>' +
           '      <feOffset in="SourceGraphic" result="Off2" dx="80" dy="60"/>' +
           '      <feFlood result="F2" flood-color="#408000" flood-opacity=".6"/>' +
           '      <feComposite in2="Off2" operator="in" result="C2"/>' +
           '      <feOffset in="SourceGraphic" result="Off3" dx="120" dy="90"/>' +
           '      <feFlood result="F3" flood-color="#408000" flood-opacity=".4"/>' +
           '      <feComposite in2="Off3" operator="in" result="C3"/>' +
           '      <feMerge>' +
           '        <feMergeNode in="C3"/>' +
           '        <feMergeNode in="C2"/>' +
           '        <feMergeNode in="C1"/>' +
           '        <feMergeNode in="SourceGraphic"/>' +
           '      </feMerge>' +
           '    </filter>' +
           '  </defs>' +
           '  <circle cx="160" cy="50" r="40" fill="#000" filter="url(#FOMTest)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'FOMTest docNode should not be nil');
    try
      docNode.Resolve;
      renderer := TSvgRenderer.Create;
      try
        bmp.SetSize(480, 360);
        bmp.Clear(clWhite32);
        renderer.RenderDocument(bmp, docNode);

        // Outside filter region at (50, 50) should remain pure white
        CheckEquals(clWhite32, bmp.Pixel[50, 50], 'Pixel outside filter region at (50, 50) should remain white');

        // Original circle center (160, 50) should be black
        CheckEquals(clBlack32, bmp.Pixel[160, 50], 'Original circle center at (160, 50) should be black');

        // Offset circle 1 at (160+40, 50+30) = (200, 80) should be green (flood color #408000)
        Check(GreenComponent(bmp.Pixel[200, 80]) > 100, 'Offset circle 1 at (200, 80) should contain green flood color');

        // Offset circle 2 at (160+80, 50+60) = (240, 110) should be green
        Check(GreenComponent(bmp.Pixel[240, 110]) > 100, 'Offset circle 2 at (240, 110) should contain green flood color');

        // Offset circle 3 at (160+120, 50+90) = (280, 140) should be green
        Check(GreenComponent(bmp.Pixel[280, 140]) > 100, 'Offset circle 3 at (280, 140) should contain green flood color');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestFilterFillAndStrokePaint;
var
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  docNode: TSvgDocumentNode;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);

    xml := '<svg width="200" height="200">' +
           '  <defs>' +
           '    <filter id="f_paint" x="-30%" y="-30%" width="160%" height="160%">' +
           '      <feOffset in="FillPaint" dx="20" dy="20" result="off_fill"/>' +
           '      <feOffset in="StrokePaint" dx="-20" dy="-20" result="off_stroke"/>' +
           '      <feMerge>' +
           '        <feMergeNode in="off_fill"/>' +
           '        <feMergeNode in="off_stroke"/>' +
           '        <feMergeNode in="SourceGraphic"/>' +
           '      </feMerge>' +
           '    </filter>' +
           '  </defs>' +
           '  <rect x="50" y="50" width="100" height="100" fill="red" stroke="blue" stroke-width="10" filter="url(#f_paint)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        bmp.Clear(clWhite32);
        renderer.RenderDocument(bmp, docNode);

        // Check FillPaint offset (+20, +20) at (160, 160) -> should render red fill paint
        CheckEquals(clRed32, bmp.Pixel[160, 160], 'Shifted FillPaint region at (160, 160) should render red');

        // Check StrokePaint offset (-20, -20) at (30, 30) -> should render blue stroke paint
        CheckEquals(clBlue32, bmp.Pixel[30, 30], 'Shifted StrokePaint region at (30, 30) should render blue');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestFilterPrimitiveSubregionAllocation;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(500, 400);
    bmp.Clear(clBlack32);

    xml := '<svg viewBox="0 0 500 400" width="500" height="400">' +
           '  <defs>' +
           '    <filter id="feTileFilter" filterUnits="userSpaceOnUse" primitiveUnits="userSpaceOnUse" x="115" y="40" width="250" height="250">' +
           '      <feFlood x="115" y="40" width="54" height="19" flood-color="lime" result="flood"/>' +
           '      <feOffset in="flood" x="115" y="40" width="50" height="25" dx="6" dy="6" result="offset"/>' +
           '      <feTile in="offset"/>' +
           '    </filter>' +
           '  </defs>' +
           '  <rect x="115" y="40" width="250" height="250" filter="url(#feTileFilter)" />' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'feTileFilter docNode should not be nil');
    try
      docNode.Resolve;
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Outside filter region at (50, 20) should remain black
        CheckEquals(clBlack32, bmp.Pixel[50, 20], 'Pixel outside filter region at (50, 20) should remain black');

        // Inside tile 1 at (115+10, 40+10) = (125, 50), lime green shadow from offset tile should be visible
        Check(GreenComponent(bmp.Pixel[125, 50]) > 200, 'Inside tile 1 at (125, 50) should be lime');

        // Inside tile 1 transparent offset margin at (115+2, 40+2) = (117, 42) should remain black
        CheckEquals(clBlack32, bmp.Pixel[117, 42], 'Inside tile 1 offset margin at (117, 42) should be black');

        // Repeated tile 2 at (115+50+10, 40+10) = (175, 50) should be lime
        Check(GreenComponent(bmp.Pixel[175, 50]) > 200, 'Repeated tile 2 at (175, 50) should be lime');

        // Repeated tile 3 vertically at (125, 40+25+10) = (125, 75) should be lime
        Check(GreenComponent(bmp.Pixel[125, 75]) > 200, 'Repeated tile 3 vertically at (125, 75) should be lime');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestTextAreaRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    xml := '<svg width="200" height="200">' +
           '  <textArea x="10" y="10" width="180" height="100" font-size="16px" fill="blue" text-align="center">' +
           '    Multi-line wrapped text inside a textArea element.' +
           '  </textArea>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'TextArea docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        // Background at (0,0) must remain white
        CheckEquals(clWhite32, bmp.Pixel[0, 0], 'Background at (0,0) should remain white');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeGaussianBlurDirectional;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);

    // 1. stdDeviation="5 0" on unrotated rect x=40, y=40, width=120, height=120
    bmp.Clear(clWhite32);
    xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
           '  <filter id="f1"><feGaussianBlur stdDeviation="5 0"/></filter>' +
           '  <rect x="40" y="40" width="120" height="120" fill="seagreen" filter="url(#f1)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center inside rect (100, 100) should be seagreen
        Check(bmp.Pixel[100, 100] <> clWhite32, 'Center of rect should be painted');

        // Horizontal blur expansion at x=30, y=100 (left of rect x=40) should contain green channel
        Check(bmp.Pixel[30, 100] <> clWhite32, 'Horizontal blur should expand to the left of rect at x=30');

        // Vertical boundary at y=30, x=100 (above rect y=40) MUST remain pure white because stdDeviationY = 0
        CheckEquals(clWhite32, bmp.Pixel[100, 30], 'Pixel above rect at y=30 must remain white when stdDeviationY=0');

        // Vertical boundary at y=170, x=100 (below rect y=160) MUST remain pure white because stdDeviationY = 0
        CheckEquals(clWhite32, bmp.Pixel[100, 170], 'Pixel below rect at y=170 must remain white when stdDeviationY=0');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    // 2. stdDeviation="12 0" on rotated rect rotate(45 60 60)
    bmp.Clear(clWhite32);
    xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
           '  <filter id="f1"><feGaussianBlur stdDeviation="12 0"/></filter>' +
           '  <rect x="80" y="10" width="80" height="80" fill="seagreen" filter="url(#f1)" transform="rotate(45 60 60)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Rotated rect docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Rotated rect region in world space around (116, 50) should be painted
        Check(bmp.Pixel[116, 50] <> clWhite32, 'Rotated rect body region should be painted');

        // Outside unblurred local top edge at (100, 30) MUST remain pure white when stdDeviationY=0
        CheckEquals(clWhite32, bmp.Pixel[100, 30], 'Pixel outside local top edge of rotated rect at (100, 30) must remain white when stdDeviationY=0');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    // 3. Vertical-only blur stdDeviation="0 8" on rect x=40, y=40, width=120, height=120
    bmp.Clear(clWhite32);
    xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
           '  <filter id="f1"><feGaussianBlur stdDeviation="0 8"/></filter>' +
           '  <rect x="40" y="40" width="120" height="120" fill="seagreen" filter="url(#f1)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Vertical blur docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Vertical blur expansion at y=30, x=100 (above rect y=40) should contain green channel
        Check(bmp.Pixel[100, 30] <> clWhite32, 'Vertical blur should expand above rect at y=30');

        // Horizontal boundary at x=30, y=100 (left of rect x=40) MUST remain pure white when stdDeviationX = 0
        CheckEquals(clWhite32, bmp.Pixel[30, 100], 'Pixel left of rect at x=30 must remain white when stdDeviationX=0');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestPatternTransform;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    xml := '<svg id="svg1" viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
           '    <pattern id="patt1" patternUnits="userSpaceOnUse" width="40" height="25" patternTransform="skewX(10)">' +
           '        <rect id="rect1" x="0" y="0" width="100" height="40" fill="none" stroke="green"/>' +
           '        <rect id="rect2" x="0" y="0" width="20" height="25" fill="red"/>' +
           '    </pattern>' +
           '    <rect id="rect3" x="20" y="20" width="160" height="160" fill="url(#patt1)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Pattern docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center of rectangle filled with pattern should be painted
        Check(bmp.Pixel[100, 100] <> clWhite32, 'Center of rect filled with pattern should be painted');
        // Transformed pattern tile at (36, 100) should be predominantly red, accommodating bilinear interpolation
        Check((RedComponent(bmp.Pixel[36, 100]) > 200) and (GreenComponent(bmp.Pixel[36, 100]) < 20) and (BlueComponent(bmp.Pixel[36, 100]) < 20),
          'Transformed pattern tile at skewed coordinate should be painted red');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestTransformedFilterRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(300, 300);
    bmp.Clear(clWhite32);

    // Filtered group with transform matrix/translation
    xml := '<svg width="300" height="300">' +
           '  <defs>' +
           '    <filter id="f_offset">' +
           '      <feOffset dx="10" dy="10" result="off"/>' +
           '      <feMerge>' +
           '        <feMergeNode in="off"/>' +
           '        <feMergeNode in="SourceGraphic"/>' +
           '      </feMerge>' +
           '    </filter>' +
           '  </defs>' +
           '  <g transform="translate(100, 100)" filter="url(#f_offset)">' +
           '    <rect x="0" y="0" width="50" height="50" fill="red"/>' +
           '  </g>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Transformed filter docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center of rect translated to (100, 100) + (25, 25) = (125, 125) should be red
        CheckEquals(clRed32, bmp.Pixel[125, 125], 'Center of transformed filtered rect should be red');

        // Offset rect at (125+10, 125+10) = (135, 135) should also be red
        CheckEquals(clRed32, bmp.Pixel[135, 135], 'Offset position of transformed filter should be red');

        // Pixel outside ROI at (20, 20) should remain pure white
        CheckEquals(clWhite32, bmp.Pixel[20, 20], 'Pixel outside ROI at (20, 20) must remain white');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestTransformedFilterTileRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
  nonWhitePixels: Integer;
  x, y: Integer;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    xml := '<svg id="svg1" viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
           '  <filter id="filter1">' +
           '    <feFlood flood-color="seagreen" x="28" y="28" width="10" height="10"/>' +
           '    <feOffset dx="5" dy="5"/>' +
           '    <feTile/>' +
           '  </filter>' +
           '  <rect id="rect1" x="40" y="30" width="90" height="75" filter="url(#filter1)" transform="skewX(30) rotate(30)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Transformed filter tile docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Count seagreen pixels rendered on canvas from the transformed tiled filter
        nonWhitePixels := 0;
        for y := 0 to 199 do
          for x := 0 to 199 do
            if bmp.Pixel[x, y] <> clWhite32 then
              Inc(nonWhitePixels);

        Check(nonWhitePixels > 100, Format('Transformed filter with feTile should render tiled pattern onto canvas (found %d pixels)', [nonWhitePixels]));
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestPatternScaling;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    xml := '<svg id="svg1" viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
           '  <defs>' +
           '    <pattern id="patt1" patternUnits="userSpaceOnUse" width="20" height="20">' +
           '      <rect id="rect1" x="0" y="0" width="10" height="10" fill="grey"/>' +
           '      <rect id="rect2" x="10" y="10" width="10" height="10" fill="green"/>' +
           '    </pattern>' +
           '  </defs>' +
           '  <rect id="rect3" x="20" y="20" width="160" height="160" rx="20" ry="20" fill="url(#patt1)" stroke="darkblue"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Pattern docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Rect center region should be painted with pattern colors, NOT plain white
        Check(bmp.Pixel[100, 100] <> clWhite32, 'Center of rect filled with pattern should be painted');
        Check((bmp.Pixel[100, 100] = clGreen32) or (RedComponent(bmp.Pixel[100, 100]) < 200),
          'Pattern pixels should be green or grey');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestGradientAndPatternFillOpacity;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
  pxGrad, pxPatt: TColor32;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 100);
    bmp.Clear(clWhite32);

    xml := '<svg width="200" height="100">' +
           '  <defs>' +
           '    <linearGradient id="lg1">' +
           '      <stop offset="0" stop-color="black"/>' +
           '      <stop offset="1" stop-color="black"/>' +
           '    </linearGradient>' +
           '    <pattern id="patt1" patternUnits="userSpaceOnUse" width="20" height="20">' +
           '      <rect x="0" y="0" width="20" height="20" fill="black"/>' +
           '    </pattern>' +
           '  </defs>' +
           '  <rect id="r1" x="0" y="0" width="100" height="100" fill="url(#lg1)" fill-opacity="0.5"/>' +
           '  <rect id="r2" x="100" y="0" width="100" height="100" fill="url(#patt1)" fill-opacity="0.5"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        pxGrad := bmp.Pixel[50, 50];
        pxPatt := bmp.Pixel[150, 50];
        // On white canvas, black at 0.5 opacity blends to approx 128 gray
        Check(RedComponent(pxGrad) > 50, 'Gradient fill-opacity 0.5 on white should not be solid black');
        Check(RedComponent(pxGrad) < 200, 'Gradient fill-opacity 0.5 on white should not be pure white');
        Check(RedComponent(pxPatt) > 50, 'Pattern fill-opacity 0.5 on white should not be solid black');
        Check(RedComponent(pxPatt) < 200, 'Pattern fill-opacity 0.5 on white should not be pure white');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestObjectBoundingBoxClipPathRoi;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    xml := '<svg id="svg1" viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
           '  <clipPath id="clip1" clipPathUnits="objectBoundingBox">' +
           '    <circle id="circle1" cx="0.5" cy="0.5" r="0.45"/>' +
           '  </clipPath>' +
           '  <g id="g2" clip-path="url(#clip1)">' +
           '    <rect id="rect3" x="20" y="20" width="160" height="160" fill="red" visibility="hidden"/>' +
           '    <rect id="rect4" x="40" y="40" width="120" height="120" fill="green"/>' +
           '  </g>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'objectBoundingBox clipPath docNode should not be nil');
    try
      // 1. Square target canvas (200x200)
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        CheckEquals(clGreen32, bmp.Pixel[100, 100], $00010101, 'Center (100,100) inside square canvas objectBoundingBox clipPath must be green');
        CheckColor(clGreen32, bmp.Pixel[50, 50], $00010101, 'Top-left (50,50) inside square canvas objectBoundingBox clipPath must be green');
      finally
        renderer.Free;
      end;

      // 2. Resized non-square target canvas (400x200) - viewBox 200x200 scaled with xMidYMid meet alignment
      bmp.SetSize(400, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        CheckEquals(clGreen32, bmp.Pixel[200, 100], $00010101, 'Center (200,100) inside resized non-square canvas objectBoundingBox clipPath must be green');
        CheckColor(clGreen32, bmp.Pixel[150, 50], $00010101, 'Top-left (150,50) inside resized non-square canvas objectBoundingBox clipPath must be green');
      finally
        renderer.Free;
      end;

    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipRuleEvenOdd;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    xml := '<svg width="200" height="200">' +
           '  <defs>' +
           '    <clipPath id="clip1">' +
           '      <path d="M 100 15 l 50 160 l -130 -100 l 160 0 l -130 100 z" clip-rule="evenodd"/>' +
           '    </clipPath>' +
           '  </defs>' +
           '  <rect x="0" y="0" width="200" height="200" fill="green" clip-path="url(#clip1)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        CheckEquals(clGreen32, bmp.Pixel[100, 30], 'Star arm point should be clipped inside (green)');
        CheckEquals(clWhite32, bmp.Pixel[100, 100], 'Center pentagon hole with evenodd clip-rule should be outside (white)');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestDirectShapeClipPath;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);

    xml := '<svg width="100" height="100">' +
           '  <defs>' +
           '    <clipPath id="clip1">' +
           '      <rect x="0" y="0" width="50" height="100"/>' +
           '    </clipPath>' +
           '  </defs>' +
           '  <rect x="0" y="0" width="100" height="100" fill="green" clip-path="url(#clip1)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        CheckEquals(clGreen32, bmp.Pixel[25, 50], 'Clipped region inside direct rect should be green');
        CheckEquals(clWhite32, bmp.Pixel[75, 50], 'Clipped region outside direct rect should be white');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestInkscapeGradientWithFallbackColor;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(406, 206);
    bmp.Clear(clWhite32);

    xml := '<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" height="206" width="406">' +
           '  <defs>' +
           '    <linearGradient id="linearGradient2195">' +
           '      <stop id="stop2197" offset="0" style="stop-color: rgb(50, 50, 50); stop-opacity: 1;"/>' +
           '      <stop id="stop2199" offset="1" style="stop-color: rgb(150, 150, 150); stop-opacity: 1;"/>' +
           '    </linearGradient>' +
           '    <radialGradient xlink:href="#linearGradient2195" id="radialGradient3100" gradientUnits="userSpaceOnUse" ' +
           '      gradientTransform="matrix(0.793492, 0, 0, 1.26025, -124.125, -349.237)" spreadMethod="reflect" ' +
           '      cx="195.339" cy="367.994" fx="195.339" fy="367.994" r="10.189"/>' +
           '  </defs>' +
           '  <rect height="200" id="rect2052" rx="20" ry="20" style="fill: url(#radialGradient3100) rgb(0, 0, 0); fill-opacity: 1;" width="375" x="25" y="3"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Inkscape gradient docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Rect should be painted with gradient colors, NOT opaque black
        Check(bmp.Pixel[200, 100] <> clBlack32, 'Center of rect with Inkscape url(#id) rgb(...) should be painted with gradient, not solid black');
        Check(bmp.Pixel[200, 100] <> clWhite32, 'Center of rect should be painted');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestPatternWithDefaultChildFill;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(230, 100);
    bmp.Clear(clWhite32);

    xml := '<svg viewBox="0 0 230 100" xmlns="http://www.w3.org/2000/svg">' +
           '  <defs>' +
           '    <pattern id="star" viewBox="0,0,10,10" width="10%" height="10%">' +
           '      <polygon points="0,0 2,5 0,10 5,8 10,10 8,5 10,0 5,2"/>' +
           '    </pattern>' +
           '  </defs>' +
           '  <circle cx="60" cy="50" r="50" fill="url(#star)"/>' +
           '  <circle cx="170" cy="50" r="40" fill="none" stroke-width="20" stroke="url(#star)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Pattern with default child fill docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Pattern fill check on the left circle (cx=60, cy=50)
        Check(bmp.Pixel[60, 50] <> clWhite32, 'Center region of left circle should be painted by pattern fill');

        // Pattern stroke check on the right circle (cx=170, cy=50, r=40, stroke-width=20)
        Check(bmp.Pixel[170, 10] <> clWhite32, 'Stroke ring top edge of right circle should be painted by pattern stroke');
        Check(bmp.Pixel[170, 50] = clWhite32, 'Center of hollow stroked circle should remain white background');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestTextRotationRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
  nonWhiteCount, x, y: Integer;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    xml := '<svg width="200" height="200">' +
           '  <text x="100" y="100" font-size="32px" fill="red" rotate="45">Rotated</text>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Rotated text docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        nonWhiteCount := 0;
        for y := 0 to 199 do
          for x := 0 to 199 do
            if bmp.Pixel[x, y] <> clWhite32 then
              Inc(nonWhiteCount);

        Check(nonWhiteCount > 50, Format('Rotated text should render pixels on canvas (found %d non-white pixels)', [nonWhiteCount]));
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestTextOpacityRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
  pxTextOpacity, pxPathOpacity: TColor32;
  x, y: Integer;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 100);
    bmp.Clear(clWhite32);

    xml := '<svg width="200" height="100">' +
           '  <defs><path id="curve" d="M 10 70 L 190 70"/></defs>' +
           '  <text x="10" y="30" font-size="24px" fill="black" opacity="0.5">Opacity Text</text>' +
           '  <text font-size="24px" fill="black" opacity="0.5">' +
           '    <textPath href="#curve">Opacity TextPath</textPath>' +
           '  </text>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        pxTextOpacity := clWhite32;
        pxPathOpacity := clWhite32;

        for y := 0 to 99 do
          for x := 0 to 199 do
          begin
            if (bmp.Pixel[x, y] <> clWhite32) then
            begin
              // Track representative darkest core pixel for each text line to avoid anti-aliased edge pixels
              if (y < 45) and (RedComponent(bmp.Pixel[x, y]) < RedComponent(pxTextOpacity)) then
                pxTextOpacity := bmp.Pixel[x, y]
              else if (y >= 45) and (RedComponent(bmp.Pixel[x, y]) < RedComponent(pxPathOpacity)) then
                pxPathOpacity := bmp.Pixel[x, y];
            end;
          end;

        Check(pxTextOpacity <> clWhite32, 'Text with opacity="0.5" should render pixels');
        Check(RedComponent(pxTextOpacity) > 50, 'Text with opacity="0.5" on white should not be solid black');
        Check(RedComponent(pxTextOpacity) < 200, 'Text with opacity="0.5" on white should not be pure white');

        Check(pxPathOpacity <> clWhite32, 'TextPath with opacity="0.5" should render pixels');
        Check(RedComponent(pxPathOpacity) > 50, 'TextPath with opacity="0.5" on white should not be solid black');
        Check(RedComponent(pxPathOpacity) < 200, 'TextPath with opacity="0.5" on white should not be pure white');

      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestTextPathTextLengthRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
  nonWhiteCount, x, y: Integer;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(300, 200);
    bmp.Clear(clWhite32);

    xml := '<svg width="300" height="200">' +
           '  <defs>' +
           '    <path id="line1" d="M 10 50 L 290 50"/>' +
           '    <path id="line2" d="M 10 150 L 290 150"/>' +
           '  </defs>' +
           '  <text font-size="20px" fill="black">' +
           '    <textPath href="#line1" textLength="250px" lengthAdjust="spacing">TextPath Spacing</textPath>' +
           '    <textPath href="#line2" textLength="250px" lengthAdjust="spacingAndGlyphs">TextPath Glyphs</textPath>' +
           '  </text>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'TextPath textLength docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderNode(bmp, docNode);

        nonWhiteCount := 0;
        for y := 0 to bmp.Height - 1 do
          for x := 0 to bmp.Width - 1 do
            if bmp.Pixel[x, y] <> clWhite32 then
              Inc(nonWhiteCount);

        Check(nonWhiteCount > 50, Format('TextPath with textLength should render glyphs (found %d non-white pixels)', [nonWhiteCount]));
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestTextPathRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
  nonWhiteCount, x, y: Integer;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    xml := '<svg width="200" height="200">' +
           '  <defs>' +
           '    <path id="curve" d="M 20 100 Q 100 20 180 100"/>' +
           '  </defs>' +
           '  <text font-size="24px" fill="blue">' +
           '    <textPath href="#curve" startOffset="10px" rotate="-10 15 20">Text with spaces on path</textPath>' +
           '  </text>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'TextPath docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        nonWhiteCount := 0;
        for y := 0 to 199 do
          for x := 0 to 199 do
            if bmp.Pixel[x, y] <> clWhite32 then
              Inc(nonWhiteCount);

        Check(nonWhiteCount > 50, Format('Text along path should render pixels on canvas (found %d non-white pixels)', [nonWhiteCount]));
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    // Test startOffset="-9999" (all glyphs clipped off-path)
    bmp.Clear(clWhite32);
    xml := '<svg width="200" height="200">' +
           '  <defs><path id="curve2" d="M 20 100 L 180 100"/></defs>' +
           '  <text font-size="24px" fill="blue">' +
           '    <textPath href="#curve2" startOffset="-9999px">Clipped Away</textPath>' +
           '  </text>' +
           '</svg>';
    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Out of bounds textPath docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        nonWhiteCount := 0;
        for y := 0 to 199 do
          for x := 0 to 199 do
            if bmp.Pixel[x, y] <> clWhite32 then
              Inc(nonWhiteCount);

        CheckEquals(0, nonWhiteCount, 'Text positioned completely before start of path should be clipped away (0 rendered pixels)');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestEscapedTextRendering;
var
  docNode: TSvgDocumentNode;
  textNode: TSvgTextNode;
  xml: UTF8String;
begin
  xml := '<svg width="200" height="100">' +
         '  <text id="t1" x="20" y="50" font-size="24px" fill="black">&lt;A &amp; B&gt;</text>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'Escaped text docNode should not be nil');
  try
    textNode := TSvgTextNode(docNode.FindNodeById('t1'));
    Check(textNode <> nil, 'textNode t1 should exist');
    CheckEquals('<A & B>', textNode.TextContent, 'Escaped text content should be unescaped during XML parsing');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathChildFillNone;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // Test W3C SVG 1.1 testcase masking-intro-01-f.svg
  // Shapes inside <clipPath> with fill="none" must still contribute shape fill geometry to the clip path per §14.3.5
  xml := '<svg viewBox="0 0 480 360" width="480" height="360">' +
         '  <defs>' +
         '    <clipPath id="one" clipPathUnits="objectBoundingBox">' +
         '      <circle cx="0.3" cy="0.5" r="0.2" stroke-width="0.15" fill="none" stroke="red"/>' +
         '      <circle cx="0.7" cy="0.5" r="0.2" stroke-width="0.15" fill="none" stroke="none"/>' +
         '    </clipPath>' +
         '  </defs>' +
         '  <rect x="150" y="0" width="200" height="200" fill="darkblue" clip-path="url(#one)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(480, 360);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Left circle center at x=150+0.3*200 = 210, y=0+0.5*200 = 100 should be painted darkblue
    CheckEquals(clDarkBlue32, bmp.Pixel[210, 100], 'Left circle inside clip-path with fill="none" should render darkblue');

    // Right circle center at x=150+0.7*200 = 290, y=0+0.5*200 = 100 should be painted darkblue
    CheckEquals(clDarkBlue32, bmp.Pixel[290, 100], 'Right circle inside clip-path with fill="none" should render darkblue');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeDiffuseLightingAndSpecularLighting;
var
  xmlDiff, xmlSpec, xmlSmoothDiff, xml270deg: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  pixelColor: TColor32;
  x, y, NonZeroCount, uniqueColorCount: Integer;
  colorSeen: array[0..255] of Boolean;
  rVal: Byte;
begin
  // 1. feDiffuseLighting with feDistantLight
  xmlDiff := '<svg width="100" height="100">' +
             '  <defs>' +
             '    <filter id="f_diff">' +
             '      <feDiffuseLighting in="SourceGraphic" surfaceScale="5" diffuseConstant="1" lighting-color="white">' +
             '        <feDistantLight azimuth="45" elevation="60"/>' +
             '      </feDiffuseLighting>' +
             '    </filter>' +
             '  </defs>' +
             '  <rect x="20" y="20" width="60" height="60" fill="white" filter="url(#f_diff)"/>' +
             '</svg>';

  docNode := ParseSvgXml(xmlDiff);
  Check(docNode <> nil, 'feDiffuseLighting docNode should parse');
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(100, 100);
      bmp.Clear(clBlack32);

      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode, FloatRect(0, 0, 100, 100));

        pixelColor := bmp.Pixel[50, 50];
        Check(TColor32Entry(pixelColor).A = 255, 'feDiffuseLighting output alpha must be 255 (opaque)');
        Check(TColor32Entry(pixelColor).R > 0, 'feDiffuseLighting output red channel should be non-zero');

        NonZeroCount := 0;
        for y := 20 to 79 do
          for x := 20 to 79 do
            if bmp.Pixel[x, y] <> clBlack32 then
              Inc(NonZeroCount);

        Check(NonZeroCount > 100, Format('feDiffuseLighting should produce non-zero illuminated pixels in filter region (found %d)', [NonZeroCount]));
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 2. feSpecularLighting with fePointLight
  xmlSpec := '<svg width="100" height="100">' +
             '  <defs>' +
             '    <filter id="f_spec">' +
             '      <feSpecularLighting in="SourceGraphic" surfaceScale="5" specularConstant="1" specularExponent="20" lighting-color="white">' +
             '        <fePointLight x="50" y="50" z="30"/>' +
             '      </feSpecularLighting>' +
             '    </filter>' +
             '  </defs>' +
             '  <circle cx="50" cy="50" r="30" fill="white" filter="url(#f_spec)"/>' +
             '</svg>';

  docNode := ParseSvgXml(xmlSpec);
  Check(docNode <> nil, 'feSpecularLighting docNode should parse');
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(100, 100);
      bmp.Clear(clBlack32);

      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode, FloatRect(0, 0, 100, 100));

        pixelColor := bmp.Pixel[50, 50];
        Check(TColor32Entry(pixelColor).R > 0, 'feSpecularLighting center highlight red channel should be non-zero');
        Check(TColor32Entry(pixelColor).A > 0, 'feSpecularLighting center highlight alpha channel should be non-zero');

        NonZeroCount := 0;
        for y := 0 to 99 do
          for x := 0 to 99 do
            if bmp.Pixel[x, y] <> clBlack32 then
              Inc(NonZeroCount);

        Check(NonZeroCount > 50, Format('feSpecularLighting should produce specular highlight pixels (found %d)', [NonZeroCount]));
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 3. feDiffuseLighting with radial heightmap verifying smooth linear-to-sRGB tonal distribution
  xmlSmoothDiff := '<svg width="200" height="200">' +
                   '  <defs>' +
                   '    <filter id="f_smooth_diff">' +
                   '      <feGaussianBlur in="SourceGraphic" stdDeviation="15" result="blur"/>' +
                   '      <feDiffuseLighting in="blur" surfaceScale="20" diffuseConstant="1" lighting-color="white">' +
                   '        <fePointLight x="100" y="100" z="40"/>' +
                   '      </feDiffuseLighting>' +
                   '    </filter>' +
                   '  </defs>' +
                   '  <circle cx="100" cy="100" r="70" fill="white" filter="url(#f_smooth_diff)"/>' +
                   '</svg>';

  docNode := ParseSvgXml(xmlSmoothDiff);
  Check(docNode <> nil, 'feDiffuseLighting smooth docNode should parse');
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clBlack32);

      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode, FloatRect(0, 0, 200, 200));

        FillChar(colorSeen, SizeOf(colorSeen), 0);
        for y := 0 to 199 do
          for x := 0 to 199 do
          begin
            rVal := TColor32Entry(bmp.Pixel[x, y]).R;
            colorSeen[rVal] := True;
          end;

        uniqueColorCount := 0;
        for x := 0 to 255 do
          if colorSeen[x] then
            Inc(uniqueColorCount);

        Check(uniqueColorCount > 240, Format('feDiffuseLighting with 16-bit sRGB gamma mapping should produce smooth color range (found %d unique color shades)', [uniqueColorCount]));
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 4. feDistantLight with elevation=270 deg (light directly from below/behind, L = (0, 0, -1))
  xml270deg := '<svg width="100" height="100">' +
               '  <defs>' +
               '    <filter id="f_270">' +
               '      <feSpecularLighting in="SourceGraphic" surfaceScale="10" specularConstant="1" specularExponent="1" lighting-color="white">' +
               '        <feDistantLight azimuth="0" elevation="270"/>' +
               '      </feSpecularLighting>' +
               '    </filter>' +
               '  </defs>' +
               '  <circle cx="50" cy="50" r="30" fill="white" filter="url(#f_270)"/>' +
               '</svg>';

  docNode := ParseSvgXml(xml270deg);
  Check(docNode <> nil, '270 deg elevation docNode should parse');
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(100, 100);
      bmp.Clear(clBlack32);

      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode, FloatRect(0, 0, 100, 100));

        // For elevation=270 deg, light direction vector L = (0, 0, -1).
        // Eye vector E = (0, 0, 1).
        // Halfway vector H = L + E = (0, 0, 0).
        // Specular intensity Is = Ks * max(N . H, 0)^Exponent = 0 everywhere (no spurious right-side half-circle!).
        NonZeroCount := 0;
        for y := 0 to 99 do
          for x := 0 to 99 do
            if TColor32Entry(bmp.Pixel[x, y]).R > 0 then
              Inc(NonZeroCount);

        CheckEquals(0, NonZeroCount, Format('270 deg elevation specular light must yield zero intensity everywhere (found %d non-zero pixels)', [NonZeroCount]));
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeDisplacementMapFilterRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp1, bmp2, bmp3: TBitmap32;
  HasNonZero: Boolean;
  x, y: Integer;
  p1: TColor32;
begin
  xml := '<svg width="40" height="40">' +
         '  <defs>' +
         '    <filter id="f_disp">' +
         '      <feTurbulence type="turbulence" baseFrequency="0.1" numOctaves="1" seed="1" result="turb"/>' +
         '      <feDisplacementMap in="SourceGraphic" in2="turb" scale="10" xChannelSelector="R" yChannelSelector="G"/>' +
         '    </filter>' +
         '    <filter id="f_disp_zero">' +
         '      <feTurbulence type="turbulence" baseFrequency="0.1" numOctaves="1" seed="1" result="turb"/>' +
         '      <feDisplacementMap in="SourceGraphic" in2="turb" scale="0" xChannelSelector="R" yChannelSelector="G"/>' +
         '    </filter>' +
         '    <filter id="f_disp_const" x="-50%" y="-50%" width="200%" height="200%">' +
         '      <feFlood flood-color="rgb(255, 128, 128)" flood-opacity="1" result="map"/>' +
         '      <feDisplacementMap in="SourceGraphic" in2="map" scale="10" xChannelSelector="R" yChannelSelector="G"/>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect id="r_disp" x="10" y="10" width="20" height="20" fill="red" filter="url(#f_disp)"/>' +
         '  <rect id="r_zero" x="10" y="10" width="20" height="20" fill="red" filter="url(#f_disp_zero)"/>' +
         '  <rect id="r_const" x="10" y="10" width="20" height="20" fill="red" filter="url(#f_disp_const)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp1 := TBitmap32.Create;
  bmp2 := TBitmap32.Create;
  bmp3 := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp1.SetSize(40, 40);
    bmp1.Clear(0);

    // Render rect with scale=10 turbulence displacement
    renderer.RenderNode(bmp1, docNode.FindNodeById('r_disp'));

    HasNonZero := False;
    for y := 0 to 39 do
      for x := 0 to 39 do
      begin
        p1 := bmp1.Pixel[x, y];
        if (p1 <> 0) then
          HasNonZero := True;
      end;
    Check(HasNonZero, 'feDisplacementMap should produce non-zero pixels');

    // Render rect with scale=0
    bmp2.SetSize(40, 40);
    bmp2.Clear(0);
    renderer.RenderNode(bmp2, docNode.FindNodeById('r_zero'));

    // Center pixel (20, 20) should be red in scale=0
    CheckEquals(clRed32, bmp2.Pixel[20, 20], 'Zero scale center pixel should be red');

    // Render rect with constant map displacement (R=255 => Dx=+5, G=128 => Dy=0)
    bmp3.SetSize(40, 40);
    bmp3.Clear(0);
    renderer.RenderNode(bmp3, docNode.FindNodeById('r_const'));

    // Pixel at (5, 20) looks up source pixel (5+5, 20) = (10, 20) which is inside red rect
    CheckColor(clRed32, bmp3.Pixel[5, 20], $00010000, 'Pixel (5, 20) should be displaced red pixel');

    // Pixel at (28, 20) looks up source pixel (28+5, 20) = (33, 20) which is outside red rect
    CheckEquals(0, bmp3.Pixel[28, 20], 'Pixel (28, 20) should be empty after displacement shift');
  finally
    renderer.Free;
    bmp1.Free;
    bmp2.Free;
    bmp3.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeMorphologyFilterRendering;
var
  xmlDilate, xmlErode: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
begin
  // 1. Dilate test: A 20x20 white square from (40,40) to (60,60) on a black background dilated with radius 10
  // should expand to a 40x40 square from (30,30) to (70,70). Filter region must accommodate the dilated bounds.
  xmlDilate := '<svg width="100" height="100">' +
               '  <defs>' +
               '    <filter id="f_dilate" x="-50%" y="-50%" width="200%" height="200%">' +
               '      <feMorphology operator="dilate" radius="10"/>' +
               '    </filter>' +
               '  </defs>' +
               '  <rect x="40" y="40" width="20" height="20" fill="white" filter="url(#f_dilate)"/>' +
               '</svg>';

  docNode := ParseSvgXml(xmlDilate);
  Check(docNode <> nil, 'docNode should not be nil for dilate test');
  bmp := TBitmap32.Create;
  bmp.SetSize(100, 100);
  bmp.Clear(clBlack32);
  renderer := TSvgRenderer.Create;
  try
    renderer.RenderDocument(bmp, docNode);
    // (35, 35) was originally outside the square (40,40..60,60), but with dilate radius=10 it becomes white.
    CheckEquals(clWhite32, bmp.Pixel[35, 35], 'Dilate filter should expand white square to include (35,35)');
    CheckEquals(clWhite32, bmp.Pixel[50, 50], 'Center of dilated square should remain white');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;

  // 2. Erode test: A 40x40 white square from (30,30) to (70,70) eroded with radius 10
  // should shrink to a 20x20 square from (40,40) to (60,60).
  xmlErode := '<svg width="100" height="100">' +
              '  <defs>' +
              '    <filter id="f_erode" x="0" y="0" width="1" height="1">' +
              '      <feMorphology operator="erode" radius="10"/>' +
              '    </filter>' +
              '  </defs>' +
              '  <rect x="30" y="30" width="40" height="40" fill="white" filter="url(#f_erode)"/>' +
              '</svg>';

  docNode := ParseSvgXml(xmlErode);
  Check(docNode <> nil, 'docNode should not be nil for erode test');
  bmp := TBitmap32.Create;
  bmp.SetSize(100, 100);
  bmp.Clear(clBlack32);
  renderer := TSvgRenderer.Create;
  try
    renderer.RenderDocument(bmp, docNode);
    // (35, 35) was inside the original 40x40 square (30,30..70,70), but after erosion radius=10 it becomes black/transparent.
    CheckEquals(clBlack32, bmp.Pixel[35, 35], 'Erode filter should shrink white square away from (35,35)');
    CheckEquals(clWhite32, bmp.Pixel[50, 50], 'Center of eroded square should remain white');
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeImageFilterRendering;
var
  xmlElementRef, xmlDataUri, xmlDataUriTransformed, xmlXYSpecified: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
begin
  // 1. Internal element reference test: feImage referencing #red_rect
  xmlElementRef := '<svg width="100" height="100">' +
                   '  <defs>' +
                   '    <rect id="red_rect" x="0" y="0" width="50" height="50" fill="red"/>' +
                   '    <filter id="f_elem" x="0" y="0" width="1" height="1">' +
                   '      <feImage href="#red_rect"/>' +
                   '    </filter>' +
                   '  </defs>' +
                   '  <rect x="0" y="0" width="100" height="100" fill="blue" filter="url(#f_elem)"/>' +
                   '</svg>';

  docNode := ParseSvgXml(xmlElementRef);
  Check(docNode <> nil, 'docNode should not be nil for feImage element ref test');
  bmp := TBitmap32.Create;
  bmp.SetSize(100, 100);
  bmp.Clear(clBlack32);
  renderer := TSvgRenderer.Create;
  try
    renderer.RenderDocument(bmp, docNode);
    // The red_rect (50x50) scaled into filter primitive subregion (100x100) should produce red pixels
    CheckEquals(clRed32, bmp.Pixel[50, 50], 'Pixel at (50,50) should be red from feImage element reference');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;

  // 2. Data URI SVG image test
  xmlDataUri := '<svg width="100" height="100">' +
                '  <defs>' +
                '    <filter id="f_data" x="0" y="0" width="1" height="1">' +
                '      <feImage href="data:image/svg+xml;utf8,&lt;svg xmlns=&quot;http://www.w3.org/2000/svg&quot; viewBox=&quot;0 0 50 50&quot; width=&quot;50&quot; height=&quot;50&quot;&gt;&lt;rect width=&quot;50&quot; height=&quot;50&quot; fill=&quot;lime&quot;/&gt;&lt;/svg&gt;"/>' +
                '    </filter>' +
                '  </defs>' +
                '  <rect x="0" y="0" width="100" height="100" fill="black" filter="url(#f_data)"/>' +
                '</svg>';

  docNode := ParseSvgXml(xmlDataUri);
  Check(docNode <> nil, 'docNode should not be nil for feImage data URI test');
  bmp := TBitmap32.Create;
  bmp.SetSize(100, 100);
  bmp.Clear(clBlack32);
  renderer := TSvgRenderer.Create;
  try
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clLime32, bmp.Pixel[50, 50], 'Pixel at (50,50) should be lime from feImage data URI');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;

  // 3. Transformed container parent test: feImage inside transformed group
  xmlDataUriTransformed := '<svg width="100" height="100">' +
                           '  <defs>' +
                           '    <filter id="f_trans" x="0" y="0" width="1" height="1">' +
                           '      <feImage href="data:image/svg+xml;utf8,&lt;svg xmlns=&quot;http://www.w3.org/2000/svg&quot; width=&quot;50&quot; height=&quot;50&quot;&gt;&lt;rect width=&quot;50&quot; height=&quot;50&quot; fill=&quot;yellow&quot;/&gt;&lt;/svg&gt;"/>' +
                           '    </filter>' +
                           '  </defs>' +
                           '  <g transform="translate(20 20)">' +
                           '    <rect x="0" y="0" width="50" height="50" fill="black" filter="url(#f_trans)"/>' +
                           '  </g>' +
                           '</svg>';

  docNode := ParseSvgXml(xmlDataUriTransformed);
  Check(docNode <> nil, 'docNode should not be nil for feImage transformed parent test');
  bmp := TBitmap32.Create;
  bmp.SetSize(100, 100);
  bmp.Clear(clBlack32);
  renderer := TSvgRenderer.Create;
  try
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clYellow32, bmp.Pixel[45, 45], 'Pixel at (45,45) should be yellow from transformed feImage');
    CheckEquals(clBlack32, bmp.Pixel[10, 10], 'Pixel outside rect at (10,10) should remain black');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;

  // 4. Primitive subregion x, y specified test (feImage x="67.7%" y="34.6%")
  xmlXYSpecified := '<svg width="480" height="360" viewBox="0 0 480 360">' +
                    '  <defs>' +
                    '    <filter id="f_xy" x="0" y="0" width="1" height="1">' +
                    '      <feImage x="67.7%" y="34.6%" href="data:image/svg+xml;utf8,&lt;svg xmlns=&quot;http://www.w3.org/2000/svg&quot; width=&quot;50&quot; height=&quot;50&quot;&gt;&lt;rect width=&quot;50&quot; height=&quot;50&quot; fill=&quot;red&quot;/&gt;&lt;/svg&gt;"/>' +
                    '    </filter>' +
                    '  </defs>' +
                    '  <g transform="translate(60 100)">' +
                    '    <rect x="300" y="100" width="50" height="50" fill="black" filter="url(#f_xy)"/>' +
                    '  </g>' +
                    '</svg>';

  docNode := ParseSvgXml(xmlXYSpecified);
  Check(docNode <> nil, 'docNode should not be nil for feImage x,y specified test');
  bmp := TBitmap32.Create;
  bmp.SetSize(480, 360);
  bmp.Clear(clBlack32);
  renderer := TSvgRenderer.Create;
  try
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clRed32, bmp.Pixel[395, 235], 'Pixel at (395,235) should be red from shifted feImage');
    CheckEquals(clBlack32, bmp.Pixel[370, 210], 'Pixel at (370,210) should remain black/transparent');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeConvolveMatrixFilterRendering;
var
  xmlIdentity, xmlBlur: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
begin
  // 1. Identity kernel test: 3x3 kernel with 1 in center and 0 elsewhere
  xmlIdentity := '<svg width="100" height="100">' +
                 '  <defs>' +
                 '    <filter id="f_identity" x="0" y="0" width="1" height="1">' +
                 '      <feConvolveMatrix order="3 3" kernelMatrix="0 0 0 0 1 0 0 0 0"/>' +
                 '    </filter>' +
                 '  </defs>' +
                 '  <rect x="20" y="20" width="60" height="60" fill="red" filter="url(#f_identity)"/>' +
                 '</svg>';

  docNode := ParseSvgXml(xmlIdentity);
  Check(docNode <> nil, 'docNode should not be nil for identity convolve test');
  bmp := TBitmap32.Create;
  bmp.SetSize(100, 100);
  bmp.Clear(clBlack32);
  renderer := TSvgRenderer.Create;
  try
    renderer.RenderDocument(bmp, docNode);
    // Center pixel of red rect should remain red
    CheckEquals(clRed32, bmp.Pixel[50, 50], 'Identity kernel should preserve red color at (50,50)');
    // Outside pixel should remain black
    CheckEquals(clBlack32, bmp.Pixel[10, 10], 'Pixel outside rect at (10,10) should remain black');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;

  // 2. Box blur kernel test with preserveAlpha="true"
  xmlBlur := '<svg width="100" height="100">' +
             '  <defs>' +
             '    <filter id="f_blur" x="0" y="0" width="1" height="1">' +
             '      <feConvolveMatrix order="3 3" kernelMatrix="1 1 1 1 1 1 1 1 1" preserveAlpha="true"/>' +
             '    </filter>' +
             '  </defs>' +
             '  <rect x="40" y="40" width="20" height="20" fill="white" filter="url(#f_blur)"/>' +
             '</svg>';

  docNode := ParseSvgXml(xmlBlur);
  Check(docNode <> nil, 'docNode should not be nil for blur convolve test');
  bmp := TBitmap32.Create;
  bmp.SetSize(100, 100);
  bmp.Clear(clBlack32);
  renderer := TSvgRenderer.Create;
  try
    renderer.RenderDocument(bmp, docNode);
    // Center of white rect (50,50) should remain white
    CheckEquals(clWhite32, bmp.Pixel[50, 50], 'Center of box blurred square should remain white');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;

  // 3. Semi-transparent pixel premultiplied convolution test
  xmlIdentity := '<svg width="100" height="100">' +
                 '  <defs>' +
                 '    <filter id="f_premult" x="0" y="0" width="1" height="1">' +
                 '      <feConvolveMatrix order="3 3" kernelMatrix="0 0 0 0 1 0 0 0 0" preserveAlpha="true"/>' +
                 '    </filter>' +
                 '  </defs>' +
                 '  <rect x="20" y="20" width="60" height="60" fill="blue" fill-opacity="0.5" filter="url(#f_premult)"/>' +
                 '</svg>';

  docNode := ParseSvgXml(xmlIdentity);
  Check(docNode <> nil, 'docNode should not be nil for premult convolve test');
  bmp := TBitmap32.Create;
  bmp.SetSize(100, 100);
  renderer := TSvgRenderer.Create;
  try
    renderer.RenderDocument(bmp, docNode);
    // Semi-transparent blue rect (fill="blue", fill-opacity="0.5") -> Blue=255, Alpha=128
    CheckEquals(128, TColor32Entry(bmp.Pixel[50, 50]).A, 1, 'Alpha of semi-transparent pixel should be ~128');
    CheckEquals(255, TColor32Entry(bmp.Pixel[50, 50]).B, 2, 'Unpremultiplied Blue channel of semi-transparent pixel should remain ~255');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestConicalGradientRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  pRight, pLeft: TColor32;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);

    xml := '<svg width="100" height="100">' +
           '  <defs>' +
           '    <conicGradient id="cg1" gradientUnits="userSpaceOnUse" cx="50" cy="50" angle="0">' +
           '      <stop offset="0" stop-color="red"/>' +
           '      <stop offset="0.5" stop-color="green"/>' +
           '      <stop offset="1" stop-color="blue"/>' +
           '    </conicGradient>' +
           '  </defs>' +
           '  <rect x="0" y="0" width="100" height="100" fill="url(#cg1)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'ParseSvgXml should return a non-nil TSvgDocumentNode');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        pRight := bmp.PixelS[75, 50];  // 0 deg (Offset 0.0) -> Red
        pLeft := bmp.PixelS[25, 50];   // 180 deg (Offset 0.5) -> Green (#008000, G=128)

        Check(RedComponent(pRight) > 200, 'Right edge should be predominantly red at offset 0');
        Check(GreenComponent(pLeft) > 100, 'Left edge should be predominantly green at offset 0.5');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestMarkerViewBoxOffset;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    // Marker with non-zero viewBox origin "20 20 10 10", refX="25" refY="25", markerWidth="2" markerHeight="2", strokeWidth=8
    // refX=25, refY=25 in viewBox maps to (1,1) in 2x2 marker viewport.
    // Scaled by strokeWidth=8 -> 8x8 marker bounds with reference origin (8,8) placed at path vertex (130, 40).
    // The 10x10 rect at (20,20) in viewBox covers (0,0)..(2,2) in marker viewport -> (-8,-8)..(8,8) in vertex-relative coords.
    xml := '<svg width="200" height="200">' +
           '  <defs>' +
           '    <marker id="marker1" viewBox="20 20 10 10" markerWidth="2" markerHeight="2" refX="25" refY="25" markerUnits="strokeWidth">' +
           '      <rect x="20" y="20" width="10" height="10" fill="purple" stroke="none"/>' +
           '    </marker>' +
           '  </defs>' +
           '  <path fill="none" stroke="black" stroke-width="8" marker-start="url(#marker1)" d="M 130 40 L 180 40"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // At path vertex (130, 40), the purple rect marker should be aligned at the vertex, not detached/shifted away.
        Check(bmp.Pixel[130, 40] <> clWhite32, 'Marker vertex at (130,40) should be painted with marker fill');
        Check(RedComponent(bmp.Pixel[130, 40]) > 100, 'Marker vertex at (130,40) should contain red channel of purple');
        Check(BlueComponent(bmp.Pixel[130, 40]) > 100, 'Marker vertex at (130,40) should contain blue channel of purple');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestThemeFillAndStrokeColor;
var
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  docNode: TSvgDocumentNode;
  xml: UTF8String;
begin
  xml := '<svg width="100" height="100">' +
         '  <rect id="r1" x="10" y="10" width="30" height="30" fill="red" stroke="black" stroke-width="4"/>' +
         '  <rect id="r2" x="60" y="10" width="30" height="30" fill="none" stroke="black" stroke-width="4"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(100, 100);

    // 1. Default rendering (no theme overrides active)
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clRed32, bmp.Pixel[25, 25], 'Default fill should be red');
    CheckEquals(clBlack32, bmp.Pixel[10, 25], 'Default stroke should be black');
    CheckEquals(clWhite32, bmp.Pixel[75, 25], 'Unfilled rect interior should remain white');

    // 2. Set ThemeFillColor to Lime32 and ThemeStrokeColor to Blue32
    renderer.ThemeFillColor32 := clLime32;
    renderer.ThemeStrokeColor32 := clBlue32;
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clLime32, bmp.Pixel[25, 25], 'Theme fill should override red with lime');
    CheckEquals(clBlue32, bmp.Pixel[10, 25], 'Theme stroke should override black with blue');
    CheckEquals(clWhite32, bmp.Pixel[75, 25], 'Unfilled rect interior must remain white even with ThemeFillColor active');

    // 3. Clear theme colors and re-verify original rendering
    renderer.ClearThemeColors;
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clRed32, bmp.Pixel[25, 25], 'Restored fill should be red');
    CheckEquals(clBlack32, bmp.Pixel[10, 25], 'Restored stroke should be black');

  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestGradientTransformObjectBoundingBox;
var
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  docNode: TSvgDocumentNode;
  xml: UTF8String;
  topPixel, bottomPixel: TColor32;
begin
  // Verifies that gradientTransform on linearGradient with objectBoundingBox units
  // is correctly transformed in normalized [0..1] space before mapping to element bounding box.
  xml := '<svg viewBox="0 0 10 10" width="100" height="100" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink">' +
         '  <defs>' +
         '    <circle id="myCircle" cx="0" cy="0" r="5" />' +
         '    <linearGradient id="myGradient" gradientTransform="rotate(90)">' +
         '      <stop offset="20%" stop-color="gold" />' +
         '      <stop offset="90%" stop-color="red" />' +
         '    </linearGradient>' +
         '  </defs>' +
         '  <use x="5" y="5" xlink:href="#myCircle" fill="url(#myGradient)" />' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    renderer := TSvgRenderer.Create;
    try
      bmp.SetSize(100, 100);
      bmp.Clear(clWhite32);
      renderer.RenderDocument(bmp, docNode);

      // Top inside circle (around y=25 on 100x100 canvas, i.e. y=2.5 in 10x10 viewBox)
      topPixel := bmp.Pixel[50, 25];
      // Bottom inside circle (around y=85 on 100x100 canvas, i.e. y=8.5 in 10x10 viewBox)
      bottomPixel := bmp.Pixel[50, 85];

      // Gold stop (offset 20%) at top has high green component (> 150)
      Check(GreenComponent(topPixel) > 150, 'Top of circle should be gold (high green component)');
      // Red stop (offset 90%) at bottom has low green component (< 50)
      Check(GreenComponent(bottomPixel) < 50, 'Bottom of circle should be red (low green component)');
    finally
      renderer.Free;
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeDropShadowWithPercentageCoordinates;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
begin
  // Test user's SVG snippet with viewBox="0 0 30 10" and percentage coordinates cy="50%"
  xml := '<svg viewBox="0 0 30 10" xmlns="http://www.w3.org/2000/svg">' +
         '  <defs>' +
         '    <filter id="shadow">' +
         '      <feDropShadow dx="0.2" dy="0.4" stdDeviation="0.2"/>' +
         '    </filter>' +
         '    <filter id="shadow2">' +
         '      <feDropShadow dx="0" dy="0" stdDeviation="0.5" flood-color="cyan"/>' +
         '    </filter>' +
         '    <filter id="shadow3">' +
         '      <feDropShadow dx="-0.8" dy="-0.8" stdDeviation="0" flood-color="pink" flood-opacity="0.5"/>' +
         '    </filter>' +
         '  </defs>' +
         '  <circle cx="5" cy="50%" r="4" style="fill:pink; filter:url(#shadow);"/>' +
         '  <circle cx="15" cy="50%" r="4" style="fill:pink; filter:url(#shadow2);"/>' +
         '  <circle cx="25" cy="50%" r="4" style="fill:pink; filter:url(#shadow3);"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(300, 100);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Circle 1 center (cx=5, cy=5) -> bitmap (50, 50) should be painted pink
    Check(bmp.Pixel[50, 50] <> clWhite32, 'Circle 1 center at (50, 50) should be painted');

    // Circle 2 center (cx=15, cy=5) -> bitmap (150, 50) should be painted pink
    Check(bmp.Pixel[150, 50] <> clWhite32, 'Circle 2 center at (150, 50) should be painted');

    // Circle 3 center (cx=25, cy=5) -> bitmap (250, 50) should be painted pink
    Check(bmp.Pixel[250, 50] <> clWhite32, 'Circle 3 center at (250, 50) should be painted');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeTurbulenceRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp1, bmp2: TBitmap32;
  p1, p2: TColor32;
  x, y: Integer;
  HasNonZero: Boolean;
begin
  // Test feTurbulence and feFractalNoise generating non-empty pixels
  xml := '<svg width="20" height="20">' +
         '  <defs>' +
         '    <filter id="f_turb">' +
         '      <feTurbulence type="turbulence" baseFrequency="0.1" numOctaves="2" seed="1"/>' +
         '    </filter>' +
         '    <filter id="f_fractal">' +
         '      <feTurbulence type="fractalNoise" baseFrequency="0.1" numOctaves="2" seed="1"/>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect id="r1" width="20" height="20" filter="url(#f_turb)"/>' +
         '  <rect id="r2" width="20" height="20" filter="url(#f_fractal)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp1 := TBitmap32.Create;
  bmp2 := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp1.SetSize(20, 20);
    bmp1.Clear(0);

    // Render r1 (turbulence)
    renderer.RenderNode(bmp1, docNode.FindNodeById('r1'));

    HasNonZero := False;
    for y := 0 to 19 do
      for x := 0 to 19 do
      begin
        p1 := bmp1.Pixel[x, y];
        if (p1 <> 0) then
          HasNonZero := True;
      end;
    Check(HasNonZero, 'feTurbulence should produce non-zero pixels');

    // Render r2 (fractalNoise)
    bmp2.SetSize(20, 20);
    bmp2.Clear(0);

    renderer.RenderNode(bmp2, docNode.FindNodeById('r2'));

    HasNonZero := False;
    for y := 0 to 19 do
      for x := 0 to 19 do
      begin
        p2 := bmp2.Pixel[x, y];
        if (p2 <> 0) then
          HasNonZero := True;
      end;
    Check(HasNonZero, 'feFractalNoise should produce non-zero pixels');

    // Compare turbulence vs fractalNoise output at same seed
    p1 := bmp1.Pixel[10, 10];
    p2 := bmp2.Pixel[10, 10];
    Check(p1 <> p2, 'feTurbulence and feFractalNoise should produce distinct results');

  finally
    renderer.Free;
    bmp1.Free;
    bmp2.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeDropShadowAnisotropicBlur;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
begin
  // Test anisotropic drop shadow (stdDeviationX != stdDeviationY) on a non-square surface (200x100)
  xml := '<svg width="200" height="100">' +
         '  <defs>' +
         '    <filter id="f_aniso">' +
         '      <feDropShadow dx="10" dy="15" stdDeviation="12 3" flood-color="blue"/>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect x="20" y="20" width="120" height="40" fill="red" filter="url(#f_aniso)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(200, 100);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Center of rect (80, 40) should be painted red
    CheckEquals(clRed32, bmp.Pixel[80, 40], 'Center of rect should be red');

    // Anisotropic shadow region outside opaque red rect [20..140, 20..60] within filter region [8..151, 16..63] at (142, 62) should contain blue shadow
    Check(bmp.Pixel[142, 62] <> clWhite32, 'Shadow region at (142, 62) should be painted');
    Check(BlueComponent(bmp.Pixel[142, 62]) > 0, 'Shadow region should contain blue channel');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeDropShadowFilterRegionClipping;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
begin
  // Circle at cx=100, cy=100, r=60 -> bbox [40, 40, 160, 160] (120x120)
  // Default filter region x=-10%, y=-10%, width=120%, height=120% -> [28, 28, 172, 172]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <filter id="filter1">' +
         '    <feDropShadow dx="20" dy="30" stdDeviation="6" flood-color="red"/>' +
         '  </filter>' +
         '  <circle id="circle1" cx="100" cy="100" r="60" fill="seagreen" filter="url(#filter1)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Inside circle (100, 100) should be seagreen
    Check(bmp.Pixel[100, 100] <> clWhite32, 'Center of circle should be painted');

    // Inside filter region shadow area (165, 165) should contain red shadow
    Check(bmp.Pixel[165, 165] <> clWhite32, 'Shadow inside filter region at (165, 165) should be painted');

    // Outside default filter region [28, 28, 172, 172] at (180, 180) MUST remain pure white (clipped to filter region)
    CheckEquals(clWhite32, bmp.Pixel[180, 180], 'Shadow extending outside filter region at (180, 180) must be clipped to white');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeDropShadowRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  pCenter, pShadow: TColor32;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <filter id="f_ds">' +
         '      <feDropShadow dx="20" dy="20" stdDeviation="0" flood-color="red"/>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect x="20" y="20" width="50" height="50" fill="blue" filter="url(#f_ds)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Center of original rect (45, 45) should be blue (SourceGraphic composited over shadow)
    pCenter := bmp.Pixel[45, 45];
    CheckEquals(clBlue32, pCenter, 'Original rect area should be blue');

    // Offset shadow region outside original rect [20..70, 20..70] within filter region [15..74, 15..74] at (72, 72) should be red shadow
    pShadow := bmp.Pixel[72, 72];
    CheckEquals(clRed32, pShadow, 'Offset shadow region at (72, 72) should be red');

    // Unpainted area at (5, 5) should remain white
    CheckEquals(clWhite32, bmp.Pixel[5, 5], 'Background at (5, 5) should remain white');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestPatternSizingAndLargeBounds;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(1000, 1000);
    bmp.Clear(clWhite32);

    xml := '<svg viewBox="0 0 1000 1000" xmlns="http://www.w3.org/2000/svg">' +
           '  <defs>' +
           '    <pattern id="star" viewBox="0,0,10,10" width="10%" height="10%">' +
           '      <polygon points="0,0 2,5 0,10 5,8 10,10 8,5 10,0 5,2" fill="green"/>' +
           '    </pattern>' +
           '  </defs>' +
           '  <rect x="0" y="0" width="1000" height="1000" fill="url(#star)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil for large pattern fill');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center of rect should be painted by green star pattern tile, not blank white
        Check(bmp.Pixel[500, 500] <> clWhite32, 'Center region of large rect should be painted by pattern fill');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestUserSpaceOnUsePercentageGradient;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 100);
    bmp.Clear(clWhite32);

    xml := '<svg id="svg1" viewBox="0 0 200 100" xmlns="http://www.w3.org/2000/svg">' +
           '  <linearGradient id="lg1" x1="15%" y2="80%" gradientUnits="userSpaceOnUse">' +
           '    <stop offset="0.4" stop-color="white"/>' +
           '    <stop offset="0.6" stop-color="black"/>' +
           '  </linearGradient>' +
           '  <rect id="rect1" x="20" y="20" width="160" height="60" fill="url(#lg1)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'UserSpaceOnUse % gradient docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Rect center at (100, 50) should be transition color (~gray), NOT pure white
        Check(bmp.Pixel[100, 50] <> clWhite32, 'Center of rect with userSpaceOnUse % gradient should not be pure white');

        // Rect near bottom-right at (170, 75) should be dark/black (stop 0.6)
        Check(RedComponent(bmp.Pixel[170, 75]) < 50, 'Bottom-right of rect should be near black');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestRoiPolygonRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(500, 500);
    bmp.Clear(clWhite32);

    // Polygon with stroke and opacity rendering into a 500x500 canvas
    xml := '<svg width="500" height="500">' +
           '  <polygon points="100,100 200,100 200,200 100,200" fill="blue" stroke="red" stroke-width="20" opacity="0.8"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Polygon ROI docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center inside polygon (150, 150) should be painted semi-transparent blue
        Check(bmp.Pixel[150, 150] <> clWhite32, 'Center inside ROI polygon should be painted');
        Check(BlueComponent(bmp.Pixel[150, 150]) > 150, 'Center inside ROI polygon should be predominantly blue');

        // Stroke ring region at (95, 150) should be painted semi-transparent red
        Check(bmp.Pixel[95, 150] <> clWhite32, 'Stroked ROI expansion region at (95,150) should be painted');
        Check(RedComponent(bmp.Pixel[95, 150]) > 150, 'Stroked ROI expansion region should be predominantly red');

        // Region far outside ROI (10, 10) and (450, 450) must remain untouched white background
        CheckEquals(clWhite32, bmp.Pixel[10, 10], 'Pixel far outside ROI at (10,10) must remain white');
        CheckEquals(clWhite32, bmp.Pixel[450, 450], 'Pixel far outside ROI at (450,450) must remain white');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeTileFilterRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    // Filter creates a 20x20 red offset tile and repeats it across a 200x200 canvas via feTile
    xml := '<svg width="200" height="200">' +
           '  <defs>' +
           '    <filter id="f_tile" x="0%" y="0%" width="100%" height="100%">' +
           '      <feOffset in="SourceGraphic" dx="0" dy="0" result="tilePattern"/>' +
           '      <feTile in="tilePattern"/>' +
           '    </filter>' +
           '  </defs>' +
           '  <rect x="0" y="0" width="20" height="20" fill="red" filter="url(#f_tile)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'feTile docNode should not be nil');
    try
      docNode.Resolve;
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Tile 1 at (10, 10) should be red
        Check(RedComponent(bmp.Pixel[10, 10]) > 200, 'Tile 1 at (10,10) should be red');

        // Tile 2 repeated at (30, 10) (outside original 20x20 rect) should be red via feTile
        Check(RedComponent(bmp.Pixel[30, 10]) > 200, 'Repeated tile 2 at (30,10) should be red');

        // Tile 3 repeated at (110, 110) should also be red via feTile
        Check(RedComponent(bmp.Pixel[110, 110]) > 200, 'Repeated tile 3 at (110,110) should be red');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestDirectionalFilterOffsetRoi;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(400, 400);
    bmp.Clear(clWhite32);

    // Filter with positive offset dx=50, dy=50
    xml := '<svg width="400" height="400">' +
           '  <defs>' +
           '    <filter id="f_offset" x="-50%" y="-50%" width="200%" height="200%">' +
           '      <feOffset dx="50" dy="50"/>' +
           '    </filter>' +
           '  </defs>' +
           '  <rect x="100" y="100" width="50" height="50" fill="red" filter="url(#f_offset)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Offset filter docNode should not be nil');
    try
      docNode.Resolve;
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Original rect at (100, 100, 150, 150) shifted by (+50, +50) is now at (150, 150, 200, 200)
        Check(RedComponent(bmp.Pixel[175, 175]) > 200, 'Shifted rect center (175,175) should be red');

        // Top-left area before offset (80, 80) should remain white (not inflated symmetrically)
        CheckEquals(clWhite32, bmp.Pixel[80, 80], 'Unexpanded top-left region (80,80) must remain white');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestRoiFilterBlurRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(500, 500);
    bmp.Clear(clWhite32);

    // Small shape with Gaussian blur filter in large 500x500 canvas
    xml := '<svg width="500" height="500">' +
           '  <defs>' +
           '    <filter id="f_blur" x="-50%" y="-50%" width="200%" height="200%">' +
           '      <feGaussianBlur stdDeviation="10"/>' +
           '    </filter>' +
           '  </defs>' +
           '  <rect x="200" y="200" width="100" height="100" fill="red" filter="url(#f_blur)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Filter ROI blur docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center of blurred rect (250, 250) should be painted red
        Check(RedComponent(bmp.Pixel[250, 250]) > 150, 'Center of blurred rect should be red');

        // Blur margin region (180, 250) should contain soft blurred red alpha
        Check(bmp.Pixel[180, 250] <> clWhite32, 'Blur margin region at (180,250) should contain blurred pixels');
        Check(RedComponent(bmp.Pixel[180, 250]) > 0, 'Blur margin region should have red channel from blur');

        // Pixels outside filter ROI (50, 50) and (450, 450) must remain pure white
        CheckEquals(clWhite32, bmp.Pixel[50, 50], 'Pixel far outside blur ROI at (50,50) must remain white');
        CheckEquals(clWhite32, bmp.Pixel[450, 450], 'Pixel far outside blur ROI at (450,450) must remain white');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestUserTransformTextSnippet;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
  blackPixelCount, x, y: Integer;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    xml := '<svg id="svg1" viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Noto Sans" font-size="64">' +
           '  <g id="g1" transform="skewX(30) translate(-40 0)">' +
           '    <text id="text1" x="100" y="100" text-anchor="middle">Text</text>' +
           '  </g>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'User snippet docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        blackPixelCount := 0;
        for y := 0 to 199 do
          for x := 0 to 199 do
            if bmp.Pixel[x, y] = clBlack32 then
              Inc(blackPixelCount);

        Check(blackPixelCount > 100, Format('Transformed text should render non-white pixels (found %d black pixels)', [blackPixelCount]));
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.CheckColor(Expected, Actual, Tolerance: TColor32; const Msg: string);
begin
  if (Abs(TColor32Entry(Expected).R - TColor32Entry(Actual).R) > TColor32Entry(Tolerance).R) or
     (Abs(TColor32Entry(Expected).G - TColor32Entry(Actual).G) > TColor32Entry(Tolerance).G) or
     (Abs(TColor32Entry(Expected).B - TColor32Entry(Actual).B) > TColor32Entry(Tolerance).B) or
     (Abs(TColor32Entry(Expected).A - TColor32Entry(Actual).A) > TColor32Entry(Tolerance).A) then
    CheckEquals(IntToHex(TColor32Entry(Expected).R, 8), IntToHex(TColor32Entry(Actual).R, 8), Msg);
end;

procedure TTestSvgRenderer.TestBitmapPool;
var
  pool: TSvgBitmapPool;
  bmp1, bmp2, bmp3: TCustomBitmap32;
begin
  pool := TSvgBitmapPool.Create;
  try
    pool.BitmapMaxOversize := 128*1024; // Larger than 200*200*4-100*100*4

    // 1. Acquire new bitmap
    bmp1 := pool.Acquire(200, 200, True);
    Check(bmp1 <> nil, 'Acquire should return a valid TBitmap32');
    CheckEquals(200, bmp1.Width, 'Bitmap width should be 200');
    CheckEquals(200, bmp1.Height, 'Bitmap height should be 200');
    CheckEquals(0, Integer(bmp1.Pixel[0, 0]), 'Bitmap should be cleared');

    // Paint pixels to verify reuse on re-acquisition
    bmp1.Clear(clRed32);

    // 2. Release bitmap back to pool
    pool.Release(bmp1);

    // 3. Acquire smaller surface (100x100) -> Pool candidate (200x200) has sufficient buffer size
    bmp2 := pool.Acquire(100, 100, False);
    Check(bmp2 = bmp1, 'Pool should reuse candidate bitmap bmp1');
    CheckEquals(100, bmp2.Width, 'Bitmap physical width should be 100');
    CheckEquals(100, bmp2.Height, 'Bitmap physical height should be 100');
    CheckEquals(clRed32, bmp2.Pixel[10, 10], 'Surface should survive resize');

    // 4. Acquire surface requiring larger buffer (300x300) -> Candidate (200x200) is too small
    bmp3 := pool.Acquire(300, 300, False);
    Check(bmp3 <> bmp2, 'Pool should instantiate a new bitmap when candidate buffer is too small');
    CheckEquals(300, bmp3.Width, 'New bitmap width should be 300');
    CheckEquals(300, bmp3.Height, 'New bitmap height should be 300');

    pool.Release(bmp2);
    pool.Release(bmp3);
  finally
    pool.Free;
  end;
end;

procedure TTestSvgRenderer.TestTransformStack;

  function ParseSvgTransformHelper(const AStr: string): TFloatMatrix;
  var
    Value: TValuePUtf8Char;
  begin
    Value.Text := pointer(UTF8String(AStr));
    Value.Len := Length(AStr);
    Result := ParseSvgTransform(Value);
  end;

var
  renderer: TSvgRenderer;
  initialMat: TFloatMatrix;
begin
  renderer := TSvgRenderer.Create;
  try
    initialMat := renderer.Transformation.Matrix;
    renderer.Transformation.Push;
    renderer.ApplyMatrix(ParseSvgTransformHelper('translate(20, 30)'));

    Check(FloatRect(0, 0, 0, 0) <> FloatRect(1, 1, 1, 1), 'Dummy check');
    Check(renderer.Transformation.Matrix[2, 0] = 20.0, 'Translate X should be 20');
    Check(renderer.Transformation.Matrix[2, 1] = 30.0, 'Translate Y should be 30');

    renderer.Transformation.Pop;
    Check(renderer.Transformation.Matrix[2, 0] = initialMat[2, 0], 'Matrix X should be restored');
    Check(renderer.Transformation.Matrix[2, 1] = initialMat[2, 1], 'Matrix Y should be restored');
  finally
    renderer.Free;
  end;
end;

procedure TTestSvgRenderer.TestGradientFillRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);

    xml := '<svg width="100" height="100">' +
           '  <defs>' +
           '    <linearGradient id="grad1" x1="0%" y1="0%" x2="100%" y2="0%">' +
           '      <stop offset="0%" stop-color="red"/>' +
           '      <stop offset="100%" stop-color="blue"/>' +
           '    </linearGradient>' +
           '  </defs>' +
           '  <rect x="0" y="0" width="100" height="100" fill="url(#grad1)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Gradient docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        Check(bmp.Pixel[5, 50] <> clWhite32, 'Left side should be colored');
        Check(bmp.Pixel[95, 50] <> clWhite32, 'Right side should be colored');
        Check(RedComponent(bmp.Pixel[5, 50]) > BlueComponent(bmp.Pixel[5, 50]), 'Left side should be predominantly red');
        Check(BlueComponent(bmp.Pixel[95, 50]) > RedComponent(bmp.Pixel[95, 50]), 'Right side should be predominantly blue');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestGroupOpacityCompositing;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);

    xml := '<svg width="100" height="100">' +
           '  <g opacity="0.5">' +
           '    <rect x="0" y="0" width="100" height="100" fill="black"/>' +
           '  </g>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Opacity docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        // Black rendered with 0.5 opacity over white results in gray (~127..128)
        Check(RedComponent(bmp.Pixel[50, 50]) > 100, 'Semi-transparent black over white should be gray');
        Check(RedComponent(bmp.Pixel[50, 50]) < 160, 'Semi-transparent black over white should be gray');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathCompositing;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);

    xml := '<svg width="100" height="100">' +
           '  <defs>' +
           '    <clipPath id="clip1">' +
           '      <rect x="0" y="0" width="50" height="100"/>' +
           '    </clipPath>' +
           '  </defs>' +
           '  <g clip-path="url(#clip1)">' +
           '    <rect x="0" y="0" width="100" height="100" fill="red"/>' +
           '  </g>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'ClipPath docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        CheckEquals(clRed32, bmp.Pixel[25, 50], 'Clipped region inside should be red');
        CheckEquals(clWhite32, bmp.Pixel[75, 50], 'Clipped region outside should be white');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestPatternFillAndStrokeRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 100);
    bmp.Clear(clWhite32);

    xml := '<svg viewBox="0 0 200 100" xmlns="http://www.w3.org/2000/svg">' +
           '  <defs>' +
           '    <pattern id="star" viewBox="0,0,10,10" width="10" height="10" patternUnits="userSpaceOnUse">' +
           '      <polygon points="0,0 2,5 0,10 5,8 10,10 8,5 10,0 5,2" fill="red"/>' +
           '    </pattern>' +
           '  </defs>' +
           '  <circle cx="50" cy="50" r="40" fill="url(#star)"/>' +
           '  <circle cx="150" cy="50" r="30" fill="none" stroke-width="20" stroke="url(#star)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Pattern fill/stroke docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Check top-left corner (0,0) where <defs> was placed - must remain white background!
        CheckEquals(clWhite32, bmp.Pixel[0, 0], 'Top-left corner where <defs> is defined must not render directly');

        // Pattern fill check on the left circle
        Check(bmp.Pixel[50, 50] <> clWhite32, 'Center of left circle should be painted by pattern fill');

        // Pattern stroke check on the right circle (ring region around r=30)
        Check(bmp.Pixel[150, 20] <> clWhite32, 'Stroke ring of right circle top edge should be painted by pattern stroke');
        Check(bmp.Pixel[150, 50] = clWhite32, 'Center of hollow stroked circle should remain white background');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestStrokeWidthRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
  minY, maxY, y: Integer;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);

    // Line from x=10 to x=90 at y=50 with stroke-width 10
    xml := '<svg width="100" height="100">' +
           '  <line x1="10" y1="50" x2="90" y2="50" stroke="green" stroke-width="10"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        minY := 100;
        maxY := -1;
        for y := 0 to 99 do
        begin
          if bmp.Pixel[50, y] = clGreen32 then
          begin
            if y < minY then minY := y;
            if y > maxY then maxY := y;
          end;
        end;

        // Line y=50, stroke-width=10 -> expected green pixels from y=45 to y=55 (height 10 or 11)
        Check(minY >= 44, Format('minY was %d, expected >= 44', [minY]));
        Check(maxY <= 55, Format('maxY was %d, expected <= 55', [maxY]));
        Check((maxY - minY + 1) <= 12, Format('Stroke height was %d, expected ~10', [maxY - minY + 1]));

      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    // Test User complete SVG snippet with viewBox scale (12cm x 5.25cm, viewBox 1200x400)
    bmp.Clear(clWhite32);
    bmp.SetSize(454, 198); // 12cm x 5.25cm at 96 DPI
    xml := '<?xml version="1.0" standalone="no"?>' +
           '<svg width="12cm" height="5.25cm" viewBox="0 0 1200 400" xmlns="http://www.w3.org/2000/svg" version="1.1">' +
           '  <rect x="10" y="5" width="1140" height="390" fill="white" stroke="green" stroke-width="10" />' +
           '  <path d="M300,200 h-150 a150,150 0 1,0 150,-150 z" fill="red" stroke="blue" stroke-width="5" />' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'user snippet docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Rect top edge: rect y=5 in viewBox 1200x400 scaled to 454x198 bitmap under xMidYMid meet alignment.
        // scale = Min(454/1200, 198/400) = 0.378333.
        // Vertical offset ty = (198 - 400 * 0.378333) / 2 = 23.33 pixels.
        // Rect y=5 in viewBox -> bitmap y = 23.33 + 5 * 0.378333 = 25.22.
        // stroke-width 10 in viewBox -> ~3.8 pixels on bitmap (y = 23..27).
        minY := 198;
        maxY := -1;
        for y := 0 to 50 do
        begin
          if bmp.Pixel[200, y] = clGreen32 then
          begin
            if y < minY then minY := y;
            if y > maxY then maxY := y;
          end;
        end;

        Check(minY >= 21, Format('ViewBox scaled rect top minY was %d, expected ~23', [minY]));
        Check(maxY <= 29, Format('ViewBox scaled rect top maxY was %d, expected ~27', [maxY]));
        Check((maxY - minY + 1) <= 6, Format('ViewBox scaled stroke height was %d, expected ~4 pixels', [maxY - minY + 1]));

      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestMixBlendModeAndIsolationRendering;
var
  bmpAuto, bmpIsolate: TBitmap32;
  docNodeAuto, docNodeIsolate: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xmlAuto, xmlIsolate: UTF8String;
  overlapPixel: TColor32;
  pixelAuto, pixelIsolate: TColor32;
begin
  bmpAuto := TBitmap32.Create;
  bmpIsolate := TBitmap32.Create;
  try
    bmpAuto.SetSize(100, 100);
    bmpIsolate.SetSize(100, 100);

    // 1. Multiply blend mode test: Red (255,0,0) * Blue (0,0,255) = Black (0,0,0)
    bmpAuto.Clear(clWhite32);
    xmlAuto := '<svg width="100" height="100">' +
               '  <rect x="0" y="0" width="100" height="100" fill="red"/>' +
               '  <rect x="0" y="0" width="100" height="100" fill="blue" mix-blend-mode="multiply"/>' +
               '</svg>';

    docNodeAuto := ParseSvgXml(xmlAuto);
    Check(docNodeAuto <> nil, 'Multiply blend docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmpAuto, docNodeAuto);
        overlapPixel := bmpAuto.Pixel[50, 50];
        CheckEquals(clBlack32, overlapPixel, 'Red multiplied by Blue should yield Black');
      finally
        renderer.Free;
      end;
    finally
      docNodeAuto.Free;
    end;

    // 2. Screen blend mode test: Red (255,0,0) + Blue (0,0,255) = Magenta (255,0,255)
    bmpAuto.Clear(clWhite32);
    xmlAuto := '<svg width="100" height="100">' +
               '  <rect x="0" y="0" width="100" height="100" fill="red"/>' +
               '  <rect x="0" y="0" width="100" height="100" fill="blue" mix-blend-mode="screen"/>' +
               '</svg>';

    docNodeAuto := ParseSvgXml(xmlAuto);
    Check(docNodeAuto <> nil, 'Screen blend docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmpAuto, docNodeAuto);
        overlapPixel := bmpAuto.Pixel[50, 50];
        CheckEquals(Color32(255, 0, 255, 255), overlapPixel, 'Red screened with Blue should yield Magenta');
      finally
        renderer.Free;
      end;
    finally
      docNodeAuto.Free;
    end;

    // 3. Compare isolation="auto" vs isolation="isolate" on a group with mix-blend-mode="multiply"
    xmlAuto := '<svg width="100" height="100">' +
               '  <rect width="100" height="100" fill="#CCCCCC"/>' +
               '  <g style="isolation: auto; mix-blend-mode: multiply;">' +
               '    <rect width="100" height="100" fill="#00FFFF"/>' +
               '  </g>' +
               '</svg>';

    xmlIsolate := '<svg width="100" height="100">' +
                 '  <rect width="100" height="100" fill="#CCCCCC"/>' +
                 '  <g style="isolation: isolate; mix-blend-mode: multiply;">' +
                 '    <rect width="100" height="100" fill="#00FFFF"/>' +
                 '  </g>' +
                 '</svg>';

    docNodeAuto := ParseSvgXml(xmlAuto);
    docNodeIsolate := ParseSvgXml(xmlIsolate);
    try
      bmpAuto.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmpAuto, docNodeAuto);
      finally
        renderer.Free;
      end;

      bmpIsolate.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmpIsolate, docNodeIsolate);
      finally
        renderer.Free;
      end;

      pixelAuto := bmpAuto.Pixel[50, 50];
      pixelIsolate := bmpIsolate.Pixel[50, 50];

      CheckEquals(pixelAuto, pixelIsolate, 'Single child inside group should match under both isolation modes');
    finally
      docNodeAuto.Free;
      docNodeIsolate.Free;
    end;

  finally
    bmpAuto.Free;
    bmpIsolate.Free;
  end;
end;

procedure TTestSvgRenderer.TestMaskCompositing;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);

    xml := '<svg width="100" height="100">' +
           '  <defs>' +
           '    <mask id="mask1">' +
           '      <rect x="0" y="0" width="50" height="100" fill="white"/>' +
           '    </mask>' +
           '  </defs>' +
           '  <g mask="url(#mask1)">' +
           '    <rect x="0" y="0" width="100" height="100" fill="blue"/>' +
           '  </g>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Mask docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        CheckEquals(clBlue32, bmp.Pixel[25, 50], 'Masked region inside should be blue');
        CheckEquals(clWhite32, bmp.Pixel[75, 50], 'Masked region outside should remain white background');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestMarkerRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);

    xml := '<svg width="100" height="100">' +
           '  <defs>' +
           '    <marker id="dot" refX="5" refY="5" markerWidth="10" markerHeight="10" markerUnits="userSpaceOnUse">' +
           '      <circle cx="5" cy="5" r="5" fill="red"/>' +
           '    </marker>' +
           '    <marker id="arrow" refX="0" refY="5" markerWidth="10" markerHeight="10" orient="auto" markerUnits="userSpaceOnUse">' +
           '      <rect x="0" y="0" width="10" height="10" fill="green"/>' +
           '    </marker>' +
           '  </defs>' +
           '  <path d="M 20 20 L 80 20 L 80 80" stroke="blue" stroke-width="2" marker-start="url(#dot)" marker-mid="url(#dot)" marker-end="url(#dot)"/>' +
           '  <path d="M 10 90 L 90 90" stroke="black" stroke-width="2" marker-end="url(#arrow)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Marker docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Check top-left corner where <defs> is defined - must remain white background!
        CheckEquals(clWhite32, bmp.Pixel[0, 0], 'Top-left corner where <defs> is defined must not render directly');

        // Check marker position 1 (start vertex at 20, 20)
        CheckEquals(clRed32, bmp.Pixel[20, 20], 'Marker start vertex at (20,20) should render red dot');

        // Check marker position 2 (mid vertex at 80, 20)
        CheckEquals(clRed32, bmp.Pixel[80, 20], 'Marker mid vertex at (80,20) should render red dot');

        // Check marker position 3 (end vertex at 80, 80)
        CheckEquals(clRed32, bmp.Pixel[80, 80], 'Marker end vertex at (80,80) should render red dot');

        // Check angled marker position 4 (end vertex at 90, 90)
        CheckEquals(clGreen32, bmp.Pixel[95, 90], 'Angled arrow marker at (90,90) should render green rect at target location');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    // Additional check: Marker with viewBox (0 0 20 20) scaling to markerWidth 10 height 10 and refX="10" refY="10"
    bmp.Clear(clWhite32);
    xml := '<svg width="100" height="100">' +
           '  <defs>' +
           '    <marker id="vb_marker" viewBox="0 0 20 20" refX="10" refY="10" markerWidth="10" markerHeight="10" markerUnits="userSpaceOnUse">' +
           '      <circle cx="10" cy="10" r="10" fill="red"/>' +
           '    </marker>' +
           '  </defs>' +
           '  <path d="M 50 50 L 90 50" stroke="blue" stroke-width="2" marker-start="url(#vb_marker)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'viewBox marker docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        CheckEquals(clRed32, bmp.Pixel[50, 50], 'viewBox marker with refX=10, refY=10 should center red dot at (50,50)');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestObjectBoundingBoxMaskAndGradient;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);

    xml := '<svg width="100" height="100">' +
           '  <defs>' +
           '    <mask id="m1" maskContentUnits="objectBoundingBox">' +
           '      <rect x="0" y="0" width="0.5" height="1.0" fill="white"/>' +
           '    </mask>' +
           '  </defs>' +
           '  <g mask="url(#m1)">' +
           '    <rect x="20" y="20" width="60" height="60" fill="red"/>' +
           '  </g>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'ObjectBoundingBox mask docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        CheckEquals(clRed32, bmp.Pixel[35, 50], 'Inside objectBoundingBox mask should be red');
        CheckEquals(clWhite32, bmp.Pixel[65, 50], 'Outside objectBoundingBox mask should remain white');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestRadialGradientReflect;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
  p1, p2, p3: TColor32;
  differentColors: Boolean;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    xml := '<?xml version="1.0" encoding="UTF-8"?>' +
           '<svg width="200" height="200">' +
           '  <defs>' +
           '    <linearGradient id="baseGrad">' +
           '      <stop offset="0" stop-color="black"/>' +
           '      <stop offset="1" stop-color="white"/>' +
           '    </linearGradient>' +
           '    <radialGradient id="radReflect" href="#baseGrad" cx="10" cy="10" r="10" spreadMethod="reflect" gradientUnits="userSpaceOnUse"/>' +
           '  </defs>' +
           '  <rect x="0" y="0" width="200" height="200" fill="url(#radReflect)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Radial reflect docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center near (10, 10) is dark/black (stop 0)
        // Distance 10 (e.g. 20, 10) is white (stop 1)
        // Distance 20 (e.g. 30, 10) reflects back to black (stop 0)
        p1 := bmp.Pixel[10, 10];
        p2 := bmp.Pixel[20, 10];
        p3 := bmp.Pixel[30, 10];

        Check(RedComponent(p1) < 50, 'Center at (10,10) should be near black');
        Check(RedComponent(p2) > 200, 'Radius at (20,10) should be near white');
        Check(RedComponent(p3) < 50, 'Reflected radius at (30,10) should reflect back to near black');

        differentColors := (p1 <> p2) and (p2 <> p3);
        Check(differentColors, 'Radial gradient with spreadMethod="reflect" must render varying reflection wave colors across canvas');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    // Test user Inkscape wave pattern snippet with gradientTransform, spreadMethod="reflect", and style="..." on <stop> tags
    bmp.Clear(clWhite32);
    bmp.SetSize(406, 206);
    xml := '<?xml version="1.0" encoding="UTF-8"?>' +
           '<svg width="406.25" height="206.25">' +
           '  <defs>' +
           '    <linearGradient id="g1">' +
           '      <stop offset="0" style="stop-color: rgb(50, 50, 50); stop-opacity: 1;"/>' +
           '      <stop offset="1" style="stop-color: rgb(150, 150, 150); stop-opacity: 1;"/>' +
           '    </linearGradient>' +
           '    <radialGradient id="r1" href="#g1" gradientUnits="userSpaceOnUse" ' +
           '      gradientTransform="matrix(0.793492, 0, 0, 1.26025, -124.125, -349.237)" ' +
           '      spreadMethod="reflect" cx="195.33907" cy="367.99432" r="10.189606"/>' +
           '  </defs>' +
           '  <rect x="25.875" y="3.125" width="375" height="200" fill="url(#r1)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'User snippet docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center is at (30.875, 114.528) -> rgb(50,50,50)
        // Radii rx ~ 8, ry ~ 12.8 -> alternating rgb(150,150,150) and rgb(50,50,50) wave rings
        p1 := bmp.Pixel[31, 115];
        p2 := bmp.Pixel[39, 115];
        p3 := bmp.Pixel[47, 115];

        Check(RedComponent(p1) < 80, 'User snippet center at (31,115) should be near rgb(50,50,50)');
        Check(RedComponent(p2) > 120, 'User snippet radius at (39,115) should be near rgb(150,150,150)');
        Check(RedComponent(p3) < 80, 'User snippet reflected radius at (47,115) should reflect back to near rgb(50,50,50)');

        differentColors := (p1 <> p2) and (p2 <> p3);
        Check(differentColors, 'Inkscape wave snippet must render varying stop colors across canvas');

      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestSymbolRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    xml := '<svg width="200" height="200">' +
           '  <defs>' +
           '    <symbol id="mySymbol" viewBox="0 0 20 20">' +
           '      <circle cx="10" cy="10" r="10" fill="red"/>' +
           '    </symbol>' +
           '  </defs>' +
           '  <use href="#mySymbol" x="50" y="50" width="100" height="100"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil');
      try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Check top-left corner (0,0) where <defs> symbol template was defined - must remain white background!
        CheckEquals(clWhite32, bmp.Pixel[10, 10], 'Unreferenced symbol template must not render at top-left origin');

        // Check center of instantiated symbol at x=50, y=50, width=100, height=100 (center at 100, 100)
        CheckEquals(clRed32, bmp.Pixel[100, 100], 'Center of instantiated symbol at (100,100) should be rendered red');

        // Check outside instantiated symbol bounds (e.g. 10, 100)
        CheckEquals(clWhite32, bmp.Pixel[10, 100], 'Outside instantiated symbol bounds must remain white');
      finally
        renderer.Free;
      end;
      finally
      docNode.Free;
      end;
    finally
    bmp.Free;
    end;
end;

procedure TTestSvgRenderer.TestFilterRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  pCenter, pOffset: TColor32;
begin
  // Test feGaussianBlur, feOffset, feFlood, feComposite, feBlend, feMerge primitive rendering
  xml := '<svg width="100" height="100">' +
         '  <defs>' +
         '    <filter id="f_offset">' +
         '      <feOffset in="SourceGraphic" dx="10" dy="10" result="off1"/>' +
         '      <feMerge>' +
         '        <feMergeNode in="off1"/>' +
         '        <feMergeNode in="SourceGraphic"/>' +
         '      </feMerge>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect x="10" y="10" width="30" height="30" fill="blue" filter="url(#f_offset)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    Check(renderer.ProcessingMode = pmSecureStatic, 'ProcessingMode should default to pmSecureStatic');

    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    pCenter := bmp.Pixel[20, 20];
    pOffset := bmp.Pixel[35, 35];

    CheckEquals(clBlue32, pCenter, 'Original rect position should be painted blue');
    CheckEquals(clBlue32, pOffset, 'Offset merged rect position should also be painted blue');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFilterWithClipPath;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  pOutside, pStarTip: TColor32;
begin
  // Test element with both filter and clip-path.
  // Per W3C SVG 1.1 §15.2, clip-path applies to the element AFTER filter processing.
  xml := '<svg id="svg1" viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <filter id="filter1">' +
         '    <feGaussianBlur stdDeviation="4"/>' +
         '  </filter>' +
         '  <clipPath id="clip1">' +
         '    <path id="path1" d="M 100 15 l 50 160 l -130 -100 l 160 0 l -130 100 z"/>' +
         '  </clipPath>' +
         '  <rect id="rect1" x="40" y="40" width="120" height="120" fill="seagreen" ' +
         '        clip-path="url(#clip1)" filter="url(#filter1)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Pixels strictly outside the clip path star shape must remain white (clipped)
    pOutside := bmp.Pixel[10, 10];
    CheckEquals(clWhite32, pOutside, 'Pixel outside clip-path star shape should be white');

    // Pixels inside the star tip outside rect x=40..160, y=40..160 within blur reach (e.g. at (100, 32))
    // must contain blurred seagreen (non-white)
    pStarTip := bmp.Pixel[100, 32];
    Check(pStarTip <> clWhite32, 'Star tip inside clip-path should show blurred seagreen content');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestGroupMaskFilterCombination;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  pxInsideRect3: TColor32;
begin
  // Test parent group mask with child transformed filter node (feFlood).
  // Verifies that group offscreen surface ROI includes child filter region expansion
  // so the flood fill reaches y=104 inside mask (y=40..160) without top clipping.
  xml := '<svg id="svg1" viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <mask id="mask1" maskUnits="userSpaceOnUse">' +
         '    <rect id="rect1" x="40" y="40" width="120" height="120" fill="white"/>' +
         '  </mask>' +
         '  <filter id="filter1">' +
         '    <feFlood flood-color="seagreen"/>' +
         '  </filter>' +
         '  <g id="g1" mask="url(#mask1)">' +
         '    <rect id="rect2" x="20" y="20" width="160" height="160" fill="green" ' +
         '          filter="url(#filter1)" transform="translate(0 100)"/>' +
         '  </g>' +
         '  <rect id="rect3" x="40" y="104" width="120" height="56" fill="none" stroke="black"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Pixel at (100, 110) inside rect3 (y=104..160) and mask1 (y=40..160) must be seagreen
    pxInsideRect3 := bmp.Pixel[100, 110];
    Check(GreenComponent(pxInsideRect3) > 100, 'Top region inside rect3 (100, 110) must be filled with seagreen');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFilterBackgroundImage;
var
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  docNode: TSvgDocumentNode;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);

    // 1. Direct canvas rendering with feBlend in2="BackgroundImage"
    // Background: green rectangle covering x=20..80, y=20..80.
    // Foreground shape: red rectangle covering x=40..100, y=40..100 with filter.
    // Filter blends SourceGraphic (red) over BackgroundImage (green).
    xml := '<svg width="200" height="200">' +
           '  <defs>' +
           '    <filter id="f_bg">' +
           '      <feBlend in="SourceGraphic" in2="BackgroundImage" mode="normal"/>' +
           '    </filter>' +
           '  </defs>' +
           '  <rect x="20" y="20" width="60" height="60" fill="green"/>' +
           '  <rect x="40" y="40" width="60" height="60" fill="red" filter="url(#f_bg)"/>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        bmp.Clear(clWhite32);
        renderer.RenderDocument(bmp, docNode);

        // Non-overlapped green background at (30, 30) should remain green
        CheckEquals(clGreen32, bmp.Pixel[30, 30], 'Background outside filter shape should remain green');

        // Overlapped filter region at (50, 50) renders SourceGraphic (red) over BackgroundImage (green) -> red
        CheckEquals(clRed32, bmp.Pixel[50, 50], 'Overlap region (50, 50) blending red over green BackgroundImage should render red');

        // Non-overlapped filter shape region at (90, 90) renders red over white BackgroundImage -> red
        CheckEquals(clRed32, bmp.Pixel[90, 90], 'Filter shape region outside background (90, 90) should render red');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    // 2. Offscreen group container rendering with feComposite in2="BackgroundImage"
    xml := '<svg width="200" height="200">' +
           '  <defs>' +
           '    <filter id="f_comp_bg">' +
           '      <feComposite in="SourceGraphic" in2="BackgroundImage" operator="over"/>' +
           '    </filter>' +
           '  </defs>' +
           '  <rect x="20" y="20" width="60" height="60" fill="green"/>' +
           '  <g transform="translate(20, 20)" opacity="0.9">' +
           '    <rect x="20" y="20" width="60" height="60" fill="red" filter="url(#f_comp_bg)"/>' +
           '  </g>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'docNode inside group should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        bmp.Clear(clWhite32);
        renderer.RenderDocument(bmp, docNode);

        // Background outside group rect at (30, 30) should be green
        CheckEquals(clGreen32, bmp.Pixel[30, 30], 'Background at (30, 30) should be green');

        // Overlapping filtered element in offscreen group at world (50, 50) should contain red/green blend from BackgroundImage
        Check(bmp.Pixel[50, 50] <> clWhite32, 'Overlapping filter inside group at world (50, 50) should be painted');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestEnableBackgroundRootZoomPan;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
  targetRect: TFloatRect;
begin
  // Test that style="enable-background:new" on the root document node does not
  // force FDocumentRoot into a clamped offscreen group buffer during zoom and pan,
  // ensuring filtered elements using in2="BackgroundImage" are rendered at the correct
  // scale and align with unfiltered reference elements (per issue with clamped resolution filter processing).
  xml := '<svg width="200" height="200" style="enable-background:new">' +
         '  <defs>' +
         '    <filter id="f_blend">' +
         '      <feBlend in="SourceGraphic" in2="BackgroundImage" mode="normal"/>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect x="0" y="0" width="200" height="200" fill="white"/>' +
         '  <!-- Unfiltered red square at (40, 20) -->' +
         '  <rect x="40" y="20" width="20" height="20" fill="red"/>' +
         '  <!-- Filtered red square at (40, 60) with identical width and X coordinate -->' +
         '  <rect x="40" y="60" width="20" height="20" fill="red" filter="url(#f_blend)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    renderer := TSvgRenderer.Create;
    bmp := TBitmap32.Create;
    try
      // Render zoomed 2x and panned so the left side is partially outside the target canvas
      // Target viewport: size 200x200, but document TargetRect is scaled to 400x400 and offset to (-40, -20)
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);

      targetRect := FloatRect(-40, -20, 360, 380);
      renderer.RenderDocument(bmp, docNode, targetRect);

      // Under 2x zoom and -40px X translation:
      // Both squares have user X = 40..60.
      // Screen X = 40 * 2 - 40 = 40 to 60 * 2 - 40 = 80.
      // Width on screen must be 40 pixels (from X=40 to X=79).
      // Screen Y for unfiltered square (user Y=20..40): 20 * 2 - 20 = 20 to 40 * 2 - 20 = 60.
      // Screen Y for filtered square (user Y=60..80): 60 * 2 - 20 = 100 to 80 * 2 - 20 = 140.

      // 1. Verify unfiltered square at screen (60, 40) is red, and outside is white
      CheckEquals(clRed32, bmp.Pixel[60, 40], 'Unfiltered square center (60, 40) should be red');
      CheckEquals(clWhite32, bmp.Pixel[35, 40], 'Outside unfiltered square at X=35 should be white');
      CheckEquals(clWhite32, bmp.Pixel[85, 40], 'Outside unfiltered square at X=85 should be white');

      // 2. Verify filtered square with enable-background has the EXACT same screen X bounds (40..79):
      // Center (60, 120) should be red
      CheckEquals(clRed32, bmp.Pixel[60, 120], 'Filtered square center (60, 120) should be red');
      // Left inside edge (X=45) should be red
      CheckEquals(clRed32, bmp.Pixel[45, 120], 'Filtered square left side (45, 120) should be red');
      // Right inside edge (X=75) should be red
      CheckEquals(clRed32, bmp.Pixel[75, 120], 'Filtered square right side (75, 120) should be red');
      // Outside left (X=35) must be white (not shifted/inflated)
      CheckEquals(clWhite32, bmp.Pixel[35, 120], 'Outside filtered square at X=35 should be white (not shifted/inflated)');
      // Outside right (X=85) must be white (not shifted/inflated)
      CheckEquals(clWhite32, bmp.Pixel[85, 120], 'Outside filtered square at X=85 should be white (not shifted/inflated)');
    finally
      renderer.Free;
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestNullAndUnresolvedFilterRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
begin
  // Test null and unresolved filters per SVG 1.1 spec (filters-felem-01-b.svg testcase)
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <filter id="null"/>' +
         '    <filter id="nullreg" filterUnits="objectBoundingBox" x="40%" y="40%" width="20%" height="20%"/>' +
         '  </defs>' +
         '  <rect x="0" y="0" width="200" height="200" fill="lime"/>' +
         '  <circle cx="50" cy="50" r="40" fill="red" filter="url(#notthere)"/>' +
         '  <circle cx="150" cy="50" r="40" fill="red" filter="url(#null)"/>' +
         '  <circle cx="50" cy="150" r="40" fill="red" filter="url(#nullreg)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    CheckEquals(clLime32, bmp.Pixel[50, 50], 'Non-existent filter should render transparent black, leaving lime background visible');
    CheckEquals(clLime32, bmp.Pixel[150, 50], 'Null filter element should render transparent black, leaving lime background visible');
    CheckEquals(clLime32, bmp.Pixel[50, 150], 'Null filter with small region should render transparent black, leaving lime background visible');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestSwitchRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
begin
  xml := '<svg width="100" height="100">' +
         '  <switch>' +
         '    <rect width="100" height="100" fill="red" systemLanguage="fr"/>' +
         '    <rect width="100" height="100" fill="green" systemLanguage="en"/>' +
         '    <rect width="100" height="100" fill="blue"/>' +
         '  </switch>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(100, 100);

    // 1. Render when SystemLanguage is 'en' -> Green rectangle selected
    SetSystemLanguage('en');
    docNode.Resolve; // switch is resolved at parse time, so we must resolve again
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clGreen32, bmp.Pixel[50, 50], 'Switch should render green rect when language is en');

    // 2. Render when SystemLanguage is 'fr' -> Red rectangle selected
    SetSystemLanguage('fr');
    docNode.Resolve; // switch is resolved at parse time, so we must resolve again
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clRed32, bmp.Pixel[50, 50], 'Switch should render red rect when language is fr');

    // 3. Render when SystemLanguage is 'de' -> Blue fallback rectangle selected
    SetSystemLanguage('de');
    docNode.Resolve; // switch is resolved at parse time, so we must resolve again
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clBlue32, bmp.Pixel[50, 50], 'Switch should render blue fallback rect when language is de');

  finally
    SetSystemLanguage('en');
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestTextRendering;
var
  bmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  xml: UTF8String;
begin
  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 100);
    bmp.Clear(clWhite32);

    xml := '<svg width="200" height="100">' +
           '  <text x="20" y="50" font-size="24px" fill="red">SVG Text</text>' +
           '</svg>';

    docNode := ParseSvgXml(xml);
    Check(docNode <> nil, 'Text docNode should not be nil');
    try
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
        // Background at (0,0) must remain white
        CheckEquals(clWhite32, bmp.Pixel[0, 0], 'Background at (0,0) should remain white');
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeColorMatrixRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  pPixel: TColor32;
begin
  // Test 1: Custom diagonal values in feColorMatrix (swap Red and Blue channels)
  xml := '<svg width="10" height="10">' +
         '  <defs>' +
         '    <filter id="f_swap">' +
         '      <feColorMatrix type="matrix" values="0 0 1 0 0  0 1 0 0 0  1 0 0 0 0  0 0 0 1 0"/>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect width="10" height="10" fill="red" filter="url(#f_swap)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(10, 10);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    pPixel := bmp.Pixel[5, 5];
    CheckEquals(clBlue32, pPixel, 'Red channel swapped to Blue should render clBlue32');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeCompositeArithmeticRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  pPixel: TColor32;
begin
  // Test 2: Arithmetic compositing with K2=0.5, K3=0.5
  xml := '<svg width="10" height="10">' +
         '  <defs>' +
         '    <filter id="f_arith">' +
         '      <feFlood flood-color="blue" result="blue_bg"/>' +
         '      <feComposite in="SourceGraphic" in2="blue_bg" operator="arithmetic" k1="0" k2="0.5" k3="0.5" k4="0"/>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect width="10" height="10" fill="red" filter="url(#f_arith)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(10, 10);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    pPixel := bmp.Pixel[5, 5];
    if (Abs(RedComponent(pPixel) - 128) > 1) then
      CheckEquals(128, RedComponent(pPixel), 'Arithmetic K2=0.5 of Red (255) should give 128 Red');
    if (Abs(BlueComponent(pPixel) - 128) > 1) then
      CheckEquals(128, BlueComponent(pPixel), 'Arithmetic K3=0.5 of Blue (255) should give 128 Blue');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeCompositeDropShadowRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  shadowPixel: TColor32;
begin
  // Test feOffset -> feGaussianBlur -> feFlood -> feComposite (in2 omitted) -> feComposite (SourceGraphic over shadow)
  xml := '<svg width="100" height="100" viewBox="0 0 100 100">' +
         '  <defs>' +
         '    <filter id="f_dropshadow" x="-20%" y="-20%" width="160%" height="160%">' +
         '      <feOffset dx="10" dy="10"/>' +
         '      <feGaussianBlur result="blur" stdDeviation="0"/>' +
         '      <feFlood flood-color="#000000" flood-opacity="1"/>' +
         '      <feComposite in2="blur" operator="in"/>' +
         '      <feComposite in="SourceGraphic"/>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect x="10" y="10" width="30" height="30" fill="red" filter="url(#f_dropshadow)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // SourceGraphic red square is at (10,10)..(40,40)
    CheckEquals(clRed32, bmp.Pixel[20, 20], 'Original shape at (20,20) should render red');

    // Shadow offset square is at (20,20)..(50,50). At (45,45), shape is absent but shadow is present.
    shadowPixel := bmp.Pixel[45, 45];
    CheckEquals(clBlack32, shadowPixel, 'Offset drop shadow at (45,45) should render black');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFeComponentTransferRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  pixel: TColor32;
begin
  // Test feComponentTransfer with linear and table functions IN sRGB COLOR SPACE
  xml := '<svg width="10" height="10">' +
         '  <defs>' +
         '    <filter id="f_ct">' +
         '      <feComponentTransfer color-interpolation-filters="sRGB">' +
         '        <feFuncR type="linear" slope="0.5" intercept="0"/>' +
         '        <feFuncG type="table" tableValues="1 0"/>' +
         '        <feFuncB type="discrete" tableValues="0 1"/>' +
         '      </feComponentTransfer>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect width="10" height="10" fill="rgb(200,255,0)" filter="url(#f_ct)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(10, 10);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    pixel := bmp.Pixel[5, 5];
    // R: 200 * 0.5 = 100
    CheckEquals(100, RedComponent(pixel), 'Red channel should be scaled by slope 0.5 to 100');
    // G: table "1 0" inverts 255 (1.0) to 0 (0.0)
    CheckEquals(0, GreenComponent(pixel), 'Green channel 255 inverted via table "1 0" should be 0');
    // B: discrete "0 1" for 0 maps to index 0 -> 0
    CheckEquals(0, BlueComponent(pixel), 'Blue channel 0 mapped via discrete "0 1" should be 0');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestNestedSvgViewportComponentTransfer;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  pIdentity, pTable, pLinear, pGamma: TColor32;
begin
  // Test nested <svg> element with viewBox, linearGradient, and feComponentTransfer (identity, table, linear, gamma)
  xml := '<svg width="480" height="360" viewBox="0 0 480 360">' +
         '  <g>' +
         '    <svg x="15" y="5" width="450" height="300" viewBox="0 0 630 420">' +
         '      <defs>' +
         '        <linearGradient id="MyGrad" gradientUnits="userSpaceOnUse" x1="10" y1="0" x2="590" y2="0">' +
         '          <stop offset="0" stop-color="#ff0000"/>' +
         '          <stop offset="0.33" stop-color="#00ff00"/>' +
         '          <stop offset="0.67" stop-color="#0000ff"/>' +
         '          <stop offset="1" stop-color="#000000"/>' +
         '        </linearGradient>' +
         '        <filter id="Identity">' +
         '          <feComponentTransfer>' +
         '            <feFuncR type="identity"/>' +
         '            <feFuncG type="identity"/>' +
         '            <feFuncB type="identity"/>' +
         '            <feFuncA type="identity"/>' +
         '          </feComponentTransfer>' +
         '        </filter>' +
         '        <filter id="Table">' +
         '          <feComponentTransfer>' +
         '            <feFuncR type="table" tableValues="0 0 1 1"/>' +
         '            <feFuncG type="table" tableValues="1 1 0 0"/>' +
         '            <feFuncB type="table" tableValues="0 1 1 0"/>' +
         '          </feComponentTransfer>' +
         '        </filter>' +
         '        <filter id="Linear">' +
         '          <feComponentTransfer>' +
         '            <feFuncR type="linear" slope="0.5" intercept="0.25"/>' +
         '            <feFuncG type="linear" slope="0.5" intercept="0"/>' +
         '            <feFuncB type="linear" slope="0.5" intercept="0.5"/>' +
         '          </feComponentTransfer>' +
         '        </filter>' +
         '        <filter id="Gamma">' +
         '          <feComponentTransfer>' +
         '            <feFuncR type="gamma" amplitude="2" exponent="5" offset="0"/>' +
         '            <feFuncG type="gamma" amplitude="2" exponent="3" offset="0"/>' +
         '            <feFuncB type="gamma" amplitude="2" exponent="1" offset="0"/>' +
         '          </feComponentTransfer>' +
         '        </filter>' +
         '      </defs>' +
         '      <rect x="10" y="10" width="580" height="40" fill="url(#MyGrad)" filter="url(#Identity)"/>' +
         '      <rect x="10" y="110" width="580" height="40" fill="url(#MyGrad)" filter="url(#Table)"/>' +
         '      <rect x="10" y="210" width="580" height="40" fill="url(#MyGrad)" filter="url(#Linear)"/>' +
         '      <rect x="10" y="310" width="580" height="40" fill="url(#MyGrad)" filter="url(#Gamma)"/>' +
         '    </svg>' +
         '  </g>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(480, 360);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Inner <svg> (x=15, y=5, w=450, h=300, viewBox=630x420) scales 450/630 = 0.714
    // Rect 1 (Identity): x=10..590, y=10..50 -> screen x=22..428, y=12..40
    pIdentity := bmp.Pixel[25, 25];
    Check(RedComponent(pIdentity) > 200, 'Identity rect at left edge should render red gradient start');

    // Rect 2 (Table): y=110..150 -> screen y=83..112
    pTable := bmp.Pixel[25, 95];
    Check(AlphaComponent(pTable) > 200, 'Table rect should be rendered with valid alpha');

    // Rect 3 (Linear): y=210..250 -> screen y=155..183
    pLinear := bmp.Pixel[25, 170];
    Check(AlphaComponent(pLinear) > 200, 'Linear rect should be rendered with valid alpha');

    // Rect 4 (Gamma): y=310..350 -> screen y=226..255
    pGamma := bmp.Pixel[25, 240];
    Check(AlphaComponent(pGamma) > 200, 'Gamma rect should be rendered with valid alpha');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestImageRendering;
var
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  docNode: TSvgDocumentNode;
  xml: UTF8String;
  pPixel: TColor32;
begin
  xml := '<svg width="100" height="100">' +
         '  <image x="10" y="10" width="50" height="50" href="data:image/svg+xml;utf8,&lt;svg width=&quot;50&quot; height=&quot;50&quot;&gt;&lt;rect width=&quot;50&quot; height=&quot;50&quot; fill=&quot;red&quot;/&gt;&lt;/svg&gt;"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    pPixel := bmp.Pixel[30, 30];
    CheckEquals(clRed32, pPixel, 'Pixel inside rendered embedded SVG image should be red');
    CheckEquals(clWhite32, bmp.Pixel[5, 5], 'Pixel outside rendered embedded SVG image should be white');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestSvgSubDocumentImageScaling;
var
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  docNode: TSvgDocumentNode;
  xml: UTF8String;
  pCenter, pEdge: TColor32;
begin
  // SVG image data URI containing viewBox="0 0 50 50" with larger width/height (100x100) and a centered green circle (cx=25 cy=25 r=20)
  xml := '<svg width="200" height="200">' +
         '  <circle cx="75" cy="75" r="20" fill="red"/>' +
         '  <image x="50" y="50" width="50" height="50" href="data:image/svg+xml;utf8,&lt;svg viewBox=&quot;0 0 50 50&quot; width=&quot;100&quot; height=&quot;100&quot;&gt;&lt;circle cx=&quot;25&quot; cy=&quot;25&quot; r=&quot;20&quot; fill=&quot;lime&quot;/&gt;&lt;/svg&gt;"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Center of green circle in image space (x=50+25=75, y=50+25=75)
    pCenter := bmp.Pixel[75, 75];
    CheckEquals(clLime32, pCenter, 'Center of sub-document SVG image should render green circle and cover underlying red circle');

    // Outer area inside image viewport but outside green circle (x=55, y=55)
    pEdge := bmp.Pixel[55, 55];
    CheckEquals(clWhite32, pEdge, 'Pixel outside green circle in image viewport should remain background white');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestSvgSubDocumentImageNoViewBox;
var
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  docNode: TSvgDocumentNode;
  xml: UTF8String;
  pInside, pOutside: TColor32;
begin
  // SVG image without a viewBox, width=50 height=50 containing a top-left quarter circle path at local (5, 25) -> (25, 5) -> (25, 25) Z
  // Referencing image has viewport x=50 y=50 width=25 height=25, mapping local shape to parent (55, 75) -> (75, 55) -> (75, 75)
  xml := '<svg width="200" height="200">' +
         '  <path d="M55 75 A 20 20 0 0 1 75 55 l 0 20 Z" fill="red"/>' +
         '  <image x="50" y="50" width="25" height="25" href="data:image/svg+xml;utf8,&lt;svg width=&quot;50&quot; height=&quot;50&quot;&gt;&lt;path d=&quot;M5 25 A 20 20 0 0 1 25 5 l 0 20 Z&quot; fill=&quot;lime&quot;/&gt;&lt;/svg&gt;"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Quarter circle pixel inside the image viewport (x=65, y=65): green path from sub-document renders over red path
    pInside := bmp.Pixel[65, 65];
    CheckColor(clLime32, pInside, $00010101, 'Sub-document SVG image without viewBox should align top-left and render green shape over red background');

    // Pixel outside image viewport (x=45, y=45) should remain background white
    pOutside := bmp.Pixel[45, 45];
    CheckEquals(clWhite32, pOutside, 'Pixel outside image viewport should remain white');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestNestedSvgAndCurrentColorRendering;
var
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  docNode: TSvgDocumentNode;
  xml: UTF8String;
begin
  xml := '<svg width="100" height="100" color="green">' +
         '  <defs>' +
         '    <g id="defSymbol">' +
         '      <rect width="40" height="40" fill="currentColor"/>' +
         '    </g>' +
         '  </defs>' +
         '  <svg color="blue" viewBox="0 0 100 100">' +
         '    <use xlink:href="#defSymbol" x="10" y="10"/>' +
         '    <rect x="60" y="60" width="30" height="30" fill="currentColor"/>' +
         '  </svg>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Inner <svg color="blue"> overrides inherited green color for currentColor fills inside innerSvg
    CheckEquals(clBlue32, bmp.Pixel[20, 20], 'Pixel inside use symbol with currentColor should be blue');
    CheckEquals(clBlue32, bmp.Pixel[70, 70], 'Pixel inside rect with currentColor should be blue');
    CheckEquals(clWhite32, bmp.Pixel[5, 5], 'Background pixel should remain white');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestColorInheritRendering;
var
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  docNode: TSvgDocumentNode;
  xml: UTF8String;
begin
  // 1. Presentation attribute color="inherit" and CSS override with style="color: inherit"
  xml := '<svg width="100" height="100" color="inherit">' +
         '  <style>.r2 { color: red; }</style>' +
         '  <g color="green">' +
         '    <rect x="0" y="0" width="30" height="30" fill="currentColor" color="inherit"/>' +
         '  </g>' +
         '  <g color="blue">' +
         '    <rect class="r2" x="35" y="0" width="30" height="30" fill="currentColor" style="color: inherit"/>' +
         '  </g>' +
         '  <rect x="70" y="0" width="30" height="30" fill="currentColor"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    CheckEquals(clGreen32, bmp.Pixel[15, 15], 'color="inherit" should inherit parent green');
    CheckEquals(clBlue32, bmp.Pixel[50, 15], 'style="color: inherit" should override CSS color and inherit parent blue');
    CheckEquals(clBlack32, bmp.Pixel[85, 15], 'Root color="inherit" should fall back to default black');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestDocumentAndRendererCurrentColorRendering;
var
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  docNode: TSvgDocumentNode;
  xml: UTF8String;
begin
  xml := '<svg width="100" height="100">' +
         '  <rect x="10" y="10" width="40" height="40" fill="currentColor"/>' +
         '  <rect x="60" y="60" width="30" height="30" fill="currentColor"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(100, 100);

    // 1. Test setting CurrentColor32 on docNode directly
    docNode.CurrentColor32 := clRed32;
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clRed32, bmp.Pixel[20, 20], 'Pixel should be red from docNode.CurrentColor32');
    CheckEquals(clRed32, bmp.Pixel[70, 70], 'Pixel should be red from docNode.CurrentColor32');

    // 2. Test overriding CurrentColor32 on TSvgRenderer
    renderer.CurrentColor32 := clBlue32;
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clBlue32, bmp.Pixel[20, 20], 'Pixel should be blue from renderer.CurrentColor32');
    CheckEquals(clBlue32, bmp.Pixel[70, 70], 'Pixel should be blue from renderer.CurrentColor32');

    // 3. Clear renderer theme colors and verify it falls back to docNode.CurrentColor32
    renderer.ClearThemeColors;
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clRed32, bmp.Pixel[20, 20], 'Pixel should fall back to red after clearing renderer CurrentColor');

  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestUncoloredSvgGlyphCurrentColorRendering;
var
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  docNode: TSvgDocumentNode;
  xml: UTF8String;
begin
  // Uncolored SVG snippet (without fill or color attributes)
  xml := '<svg xmlns="http://www.w3.org/2000/svg" height="40" width="40"><path d="M 0 0 L 40 0 L 40 40 L 0 40 Z"/></svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    bmp.SetSize(40, 40);

    // 1. By default, uncolored SVG renders black
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clBlack32, bmp.Pixel[20, 20], 'Uncolored SVG should default to black fill');

    // 2. Setting docNode.CurrentColor32 recolors the uncolored SVG
    docNode.CurrentColor32 := clRed32;
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clRed32, bmp.Pixel[20, 20], 'Uncolored SVG should render red when docNode.CurrentColor32 = clRed32');

    // 3. Overriding renderer.CurrentColor32 recolors the uncolored SVG
    renderer.CurrentColor32 := clBlue32;
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);
    CheckEquals(clBlue32, bmp.Pixel[20, 20], 'Uncolored SVG should render blue when renderer.CurrentColor32 = clBlue32');

  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestFilterPrimitiveUnitsObjectBoundingBox;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  x, y: Integer;
  HasRed: Boolean;
begin
  xml :=
    '<svg width="480" height="360" viewBox="0 0 480 360" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink">' +
    '  <defs>' +
    '    <filter id="obb3" filterUnits="userSpaceOnUse" primitiveUnits="objectBoundingBox" x="-50%" y="-50%" width="200%" height="200%">' +
    '      <feOffset dx="2" dy="2"/>' +
    '    </filter>' +
    '    <polygon id="star" points="300,60 311.755,83.819 338.042,87.639 319.021,106.180 323.511,132.360 300,120 276.488,132.360 280.978,106.180 261.957,87.639 288.244,83.819 300,60 311.755,83.819"/>' +
    '  </defs>' +
    '  <g transform="translate(80 0)">' +
    '    <use xlink:href="#star" transform="translate(-150 150)" fill="red"/>' +
    '    <use xlink:href="#star" transform="translate(-302 5.1)" fill="lime" filter="url(#obb3)"/>' +
    '  </g>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    docNode.Resolve;
    bmp.SetSize(480, 360);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    // Verify that the lime star offset by primitiveUnits="objectBoundingBox" dx=2 dy=2
    // covers the underlying red star so that no red pixels remain visible.
    HasRed := False;
    for y := 0 to bmp.Height - 1 do
    begin
      for x := 0 to bmp.Width - 1 do
      begin
        if (RedComponent(bmp.Pixel[x, y]) > 200) and (GreenComponent(bmp.Pixel[x, y]) < 50) and (BlueComponent(bmp.Pixel[x, y]) < 50) then
        begin
          HasRed := True;
          Break;
        end;
      end;
      if HasRed then Break;
    end;

    Check(not HasRed, 'No red pixels should remain visible when lime star offsets over red star with primitiveUnits="objectBoundingBox"');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestTransformedFilterSmallBitmap;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  x, y: Integer;
  HasBlack: Boolean;
begin
  xml :=
    '<svg width="400" height="400" viewBox="0 0 400 400" xmlns="http://www.w3.org/2000/svg">' +
    '  <defs>' +
    '    <filter id="f1" x="-20%" y="-20%" width="140%" height="140%">' +
    '      <feGaussianBlur stdDeviation="2"/>' +
    '    </filter>' +
    '  </defs>' +
    '  <rect x="200" y="200" width="100" height="100" fill="black" filter="url(#f1)" transform="rotate(15 250 250)"/>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp := TBitmap32.Create;
  renderer := TSvgRenderer.Create;
  try
    docNode.Resolve;

    // Render onto a small target bitmap (100x100).
    // Local user coordinates (200..300) exceed target bitmap bounds (100x100),
    // but viewBox scaling scales (0..400) down to fit inside (0..100).
    bmp.SetSize(100, 100);
    bmp.Clear(clWhite32);
    renderer.RenderDocument(bmp, docNode);

    HasBlack := False;
    for y := 0 to bmp.Height - 1 do
    begin
      for x := 0 to bmp.Width - 1 do
      begin
        if RedComponent(bmp.Pixel[x, y]) < 50 then
        begin
          HasBlack := True;
          Break;
        end;
      end;
      if HasBlack then Break;
    end;

    Check(HasBlack, 'Non-axis-aligned filtered rect should be visible when rendered onto small output bitmap');
  finally
    renderer.Free;
    bmp.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestTextPathRepeatedRenderNoShift;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer1, renderer2: TSvgRenderer;
  bmp1, bmp2: TBitmap32;
  x, y: Integer;
  IsDifferent: Boolean;
begin
  xml :=
    '<svg width="740" height="660" version="1.1" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink">' +
    '  <g transform="translate(-60, -140)">' +
    '    <g id="group1" transform="matrix(3.954125, 0, 0, 3.954125, -523.0143, -2296.450)">' +
    '      <path id="path1"' +
    '        d="M 172.24629,567.04534 C 170.48282,568.99386 169.19421,571.36310 168.54883,573.91249 C 166.63401,581.47640 170.94179,589.90332 178.78126,591.69620 C 184.93079,593.10259 191.77674,589.51703 193.01227,583.07965 C 193.92037,578.34822 191.04825,573.05820 186.01160,572.40134 C 182.70732,571.97040 178.90962,574.15330 178.88598,577.78612"' +
    '        transform="matrix(0.707107, 0.707107, 0.707107, -0.707107, -356.0688, 926.3581)"' +
    '        fill="none" stroke="black" stroke-width="0.12645" />' +
    '      <text id="text1" transform="translate(-0.179946, 0.667297)" font-family="Times New Roman" font-size="23" opacity="0.083" fill="black">' +
    '        <textPath id="textpath1" xlink:href="#path1">' +
    '          <tspan id="tspan1" dx="0 0.43187 -0.57582 -0.86374 0.28791 -0.86374 -0.71978 -1.29561 0 0 -0.71978 -2.73517 -1.87143" letter-spacing="-1.5">Excellence Endures</tspan>' +
    '        </textPath>' +
    '      </text>' +
    '    </g>' +
    '  </g>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  bmp1 := TBitmap32.Create;
  bmp2 := TBitmap32.Create;
  renderer1 := TSvgRenderer.Create;
  renderer2 := TSvgRenderer.Create;
  try
    docNode.Resolve;

    // Render 1
    bmp1.SetSize(740, 660);
    bmp1.Clear(clWhite32);
    renderer1.RenderDocument(bmp1, docNode);

    // Render 2
    bmp2.SetSize(740, 660);
    bmp2.Clear(clWhite32);
    renderer2.RenderDocument(bmp2, docNode);

    IsDifferent := False;
    for y := 0 to bmp1.Height - 1 do
    begin
      for x := 0 to bmp1.Width - 1 do
      begin
        if bmp1.Pixel[x, y] <> bmp2.Pixel[x, y] then
        begin
          IsDifferent := True;
          Break;
        end;
      end;
      if IsDifferent then Break;
    end;

    Check(not IsDifferent, 'Second render should produce identical pixel output to first render without path/text shifting');
  finally
    renderer1.Free;
    renderer2.Free;
    bmp1.Free;
    bmp2.Free;
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestShapeFlatteningAtLargeCanvasScale;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  pathNode, circleNode: TSvgPathNode;
  ptsSmallScale, ptsLargeScale: TArrayOfArrayOfFloatPoint;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // SVG defined in a tiny 10x10 viewBox with bezier curves and circle
  xml := '<svg viewBox="0 0 10 10" width="10" height="10">' +
         '  <path id="curve" d="M 0 0 C 10 0 0 10 10 10" fill="none" stroke="red"/>' +
         '  <circle id="c1" cx="5" cy="5" r="4" fill="blue"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should parse');
  try
    pathNode := TSvgPathNode(docNode.FindNodeById('curve'));
    circleNode := TSvgPathNode(docNode.FindNodeById('c1'));
    Check(pathNode <> nil, 'curve node should exist');
    Check(circleNode <> nil, 'c1 node should exist');

    // Verify path commands were recorded at parse time (no string parsing at render time)
    Check(pathNode.PathCommands.Count > 0, 'Path commands should be pre-parsed at XML parse time');

    // Flatten at 1:1 scale (viewBox scale = 1.0)
    ptsSmallScale := pathNode.GetPathData(FloatRect(0, 0, 10, 10), 1.0);

    // Flatten at 100x scale (viewBox rendered onto 1000x1000 canvas)
    ptsLargeScale := pathNode.GetPathData(FloatRect(0, 0, 10, 10), 100.0);

    // At 100x scale, curve tolerance is reduced so more points are generated for smooth rendering
    Check(Length(ptsLargeScale[0]) > Length(ptsSmallScale[0]), 'Path flattened at 100x scale should contain more points for smooth rendering');

    // Similarly check circle tessellation steps at 100x scale vs 1x scale
    ptsSmallScale := circleNode.GetPathData(FloatRect(0, 0, 10, 10), 1.0);
    ptsLargeScale := circleNode.GetPathData(FloatRect(0, 0, 10, 10), 100.0);
    Check(Length(ptsLargeScale[0]) > Length(ptsSmallScale[0]), 'Circle flattened at 100x scale should contain more tessellation steps');

    // Verify rendering onto a large 1000x1000 bitmap executes without error
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(1000, 1000);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode, FloatRect(0, 0, 1000, 1000));
        Check(bmp.Pixel[500, 500] <> clWhite32, 'Rendered circle should paint pixels on target canvas');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathOpacityIgnored;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  pixelColor: TColor32;
begin
  xml := '<svg width="100" height="100" viewBox="0 0 100 100">' +
         '  <defs>' +
         '    <clipPath id="clip1">' +
         '      <rect x="0" y="0" width="100" height="100" style="opacity: 0.15; fill: #2b0000;"/>' +
         '    </clipPath>' +
         '  </defs>' +
         '  <rect x="0" y="0" width="100" height="100" clip-path="url(#clip1)" fill="#ff0000"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should parse');
  try
    docNode.Resolve;

    bmp := TBitmap32.Create;
    try
      bmp.SetSize(100, 100);
      bmp.Clear(clWhite32);

      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode, FloatRect(0, 0, 100, 100));

        pixelColor := bmp.Pixel[50, 50];
        // The clipPath child shape has opacity: 0.15, but opacity must be ignored on clipPath children
        // so the clipped red rect renders at full 100% opacity red ($FFFF0000) rather than dimmed.
        CheckEqualsHex($FFFF0000, pixelColor, 'Clipped shape should render at 100% opacity red, ignoring clipPath child opacity');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathTransform;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // Per W3C SVG 1.1 §14.3.5, the transform attribute on <clipPath> must be applied
  // to the clipping path geometry.
  xml := '<svg width="100" height="100" viewBox="0 0 100 100">' +
         '  <defs>' +
         '    <clipPath id="clip1" transform="translate(-100 -100)">' +
         '      <rect x="120" y="120" width="40" height="40"/>' +
         '    </clipPath>' +
         '  </defs>' +
         '  <g clip-path="url(#clip1)">' +
         '    <rect x="0" y="0" width="100" height="100" fill="#ff0000"/>' +
         '  </g>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should parse');
  try
    docNode.Resolve;

    bmp := TBitmap32.Create;
    try
      bmp.SetSize(100, 100);
      bmp.Clear(clWhite32);

      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode, FloatRect(0, 0, 100, 100));

        // After translate(-100, -100), clip rect is (20, 20)-(60, 60)
        CheckEqualsHex($FFFF0000, bmp.Pixel[40, 40], 'Center of transformed clipPath (40,40) must be red');
        CheckEqualsHex($FFFFFFFF, bmp.Pixel[10, 10], 'Outside transformed clipPath (10,10) must be white');
        CheckEqualsHex($FFFFFFFF, bmp.Pixel[80, 80], 'Outside transformed clipPath (80,80) must be white');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestW3CFiltersLight03;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  c1, c2, c3: TColor32;
begin
  xml :=
    '<svg width="480" height="360" viewBox="0 0 480 360" xmlns="http://www.w3.org/2000/svg">' +
    '  <defs>' +
    '    <filter id="light-primobjbbox" primitiveUnits="objectBoundingBox">' +
    '      <feSpecularLighting lighting-color="blue" surfaceScale="5" specularConstant="10" specularExponent="6">' +
    '        <fePointLight x="0.875" y="0.875" z="-0.0625"/>' +
    '      </feSpecularLighting>' +
    '      <feComposite operator="in" in2="SourceGraphic"/>' +
    '    </filter>' +
    '    <filter id="light-primusou" primitiveUnits="userSpaceOnUse">' +
    '      <feSpecularLighting lighting-color="blue" surfaceScale="5" specularConstant="10" specularExponent="6">' +
    '        <fePointLight x="30" y="30" z="-5"/>' +
    '      </feSpecularLighting>' +
    '      <feComposite operator="in" in2="SourceGraphic"/>' +
    '    </filter>' +
    '    <filter id="light-primdefault">' +
    '      <feSpecularLighting lighting-color="blue" surfaceScale="5" specularConstant="10" specularExponent="6">' +
    '        <fePointLight x="30" y="30" z="-5"/>' +
    '      </feSpecularLighting>' +
    '      <feComposite operator="in" in2="SourceGraphic"/>' +
    '    </filter>' +
    '  </defs>' +
    '  <g stroke="black" transform="translate(80 100)">' +
    '    <circle r="40" stroke-width="10" filter="url(#light-primobjbbox)" fill="black"/>' +
    '  </g>' +
    '  <g stroke="black" transform="translate(245 100)">' +
    '    <circle r="40" stroke-width="10" filter="url(#light-primusou)" fill="black"/>' +
    '  </g>' +
    '  <g stroke="black" transform="translate(400 100)">' +
    '    <circle r="40" stroke-width="10" filter="url(#light-primdefault)" fill="black"/>' +
    '  </g>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should parse');
  try
    docNode.Resolve;

    bmp := TBitmap32.Create;
    try
      bmp.SetSize(480, 360);
      bmp.Clear(clWhite32);

      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode, FloatRect(0, 0, 480, 360));

        // Sample near the highlight region of circle 1 (80+20, 100+20) = (100, 120)
        c1 := bmp.Pixel[100, 120];
        // Sample near the highlight region of circle 2 (245+20, 100+20) = (265, 120)
        c2 := bmp.Pixel[265, 120];
        // Sample near the highlight region of circle 3 (400+20, 100+20) = (420, 120)
        c3 := bmp.Pixel[420, 120];

        // All 3 circles should render blue lighting (blue > 100)
        Check(BlueComponent(c1) > 100, 'Circle 1 should render blue specular lighting');
        Check(BlueComponent(c2) > 100, 'Circle 2 should render blue specular lighting');
        Check(BlueComponent(c3) > 100, 'Circle 3 should render blue specular lighting');

        // All 3 circles should render identical specular lighting across primitiveUnits modes
        Check(Abs(Integer(BlueComponent(c1)) - Integer(BlueComponent(c2))) <= 5, 'Circle 1 and Circle 2 specular lighting should match');
        Check(Abs(Integer(BlueComponent(c2)) - Integer(BlueComponent(c3))) <= 5, 'Circle 2 and Circle 3 specular lighting should match');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestStrokeLinejoinArcsNearStraightCubicBeziers;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  x, y: Integer;
  strayBottom, strayLeft, strayTop: Integer;
begin
  // Path with near-straight cubic Beziers (very large osculating radii) and elliptical arcs
  // using stroke-linejoin:arcs. Verifies no stray spike lines are emitted.
  xml :=
    '<svg xmlns="http://www.w3.org/2000/svg" width="400" height="400" viewBox="0 0 400 400">' +
    '  <path' +
    '    style="fill:yellow; stroke:#000; stroke-width:10; stroke-linejoin:arcs; stroke-miterlimit:10"' +
    '    d="' +
    '      M107.5,280.712' +
    '      C102.675,280.712 97.825,280.712 93,280.712' +
    '      C83.3375,205.9 73.6625,131.088 64,56.275' +
    '      C65.15,45.85 66.325,35.425 67.475,25' +
    '      C71.6125,35.4875 75.75,45.9875 79.8875,56.475' +
    '      C80.7,62.325 81.5375,68.175 82.35,74.025' +
    '      C109.575,56.15 138.05,60.425 166,73' +
    '      C228,100 213.112,174.638 313.013,155.188' +
    '      A 73.43 73.43 0 0 0 354,136.113' +
    '      A 156.81 156.81 0 0 1 298,187' +
    '      C132,270 128.237,141.812 95.0375,174.213' +
    '      C99.1875,209.713 103.35,245.212 107.5,280.712z"/>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should parse');
  try
    docNode.Resolve;

    bmp := TBitmap32.Create;
    try
      bmp.SetSize(400, 400);
      bmp.Clear(clWhite32);

      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode, FloatRect(0, 0, 400, 400));

        // No stray lines below the flagpole base (y >= 295)
        strayBottom := 0;
        for y := 295 to 399 do
          for x := 0 to 399 do
            if bmp.Pixel[x, y] <> clWhite32 then
              Inc(strayBottom);

        // No stray lines to the left of the flagpole (x <= 45)
        strayLeft := 0;
        for y := 0 to 399 do
          for x := 0 to 45 do
            if bmp.Pixel[x, y] <> clWhite32 then
              Inc(strayLeft);

        // No stray lines shooting past the top edge (y <= 3)
        strayTop := 0;
        for y := 0 to 3 do
          for x := 0 to 399 do
            if bmp.Pixel[x, y] <> clWhite32 then
              Inc(strayTop);

        CheckEquals(0, strayBottom, 'No stray pixels should appear below the flagpole');
        CheckEquals(0, strayLeft, 'No stray pixels should appear to the left of the flagpole');
        CheckEquals(0, strayTop, 'No stray pixels should appear above the flagpole tip');

        // Verify the flag fill and stroke rendered properly
        CheckColor(clYellow32, bmp.Pixel[150, 140], 4, 'Flag interior should be yellow');
        CheckColor(clBlack32, bmp.Pixel[93, 281], 4, 'Flagpole bottom-left corner stroke should be black');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestVisibilityHiddenOnGroupWithVisibleChild;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // Mirrors resvg test suite/painting/visibility/hidden-on-group.svg:
  // A child with visibility="visible" inside a <g visibility="hidden"> must still render,
  // while a sibling without visibility inherits hidden and must not render.
  xml :=
    '<svg viewBox="0 0 200 200" width="200" height="200" xmlns="http://www.w3.org/2000/svg">' +
    '  <g visibility="hidden">' +
    '    <rect x="20" y="20" width="160" height="160" fill="green" visibility="visible"/>' +
    '    <rect x="20" y="20" width="160" height="160" fill="red"/>' +
    '  </g>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode, 'docNode should not be nil');
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center pixel must be green (clGreen32 = $FF008000), not white and not red
        CheckColor($FF008000, bmp.Pixel[100, 100], 4, 'Visible child inside hidden group should render green');
        CheckColor(clWhite32, bmp.Pixel[5, 5], 4, 'Outside rect should remain white');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestVisibilityInheritanceThroughUse;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // Mirrors Issues/Issue 426 - Visibility acts like Display.svg:
  // Row 1 (<use visibility="visible">) and Row 3 (<g visibility="visible"><use/></g>):
  //   rounded rect (#8888AA), red circle (inherit), yellow circle (visible) render; green circle (hidden) does not.
  // Row 2 (<use visibility="hidden">) and Row 4 (<g visibility="hidden"><use/></g>):
  //   only yellow circle (visible) renders; rect, red circle (inherit), and green circle (hidden) do not.
  xml :=
    '<svg xmlns="http://www.w3.org/2000/svg" width="400" height="600" viewBox="0 0 400 600">' +
    '  <defs>' +
    '    <g id="tricolor">' +
    '      <rect x="10" y="10" width="310" height="110" rx="30" ry="30" fill="#88a" stroke="#000" stroke-width="10"/>' +
    '      <g transform="translate(15,15)">' +
    '        <circle cx="50"  cy="50" r="50" visibility="inherit" fill="red"/>' +
    '        <circle cx="150" cy="50" r="50" visibility="visible" fill="yellow"/>' +
    '        <circle cx="250" cy="50" r="50" visibility="hidden"  fill="green"/>' +
    '      </g>' +
    '    </g>' +
    '  </defs>' +
    '  <use href="#tricolor" x="0" y="0" visibility="visible"/>' +
    '  <use href="#tricolor" x="0" y="130" visibility="hidden"/>' +
    '  <g visibility="visible"><use href="#tricolor" x="0" y="260"/></g>' +
    '  <g visibility="hidden"><use href="#tricolor" x="0" y="390"/></g>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode, 'docNode should not be nil');
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(400, 600);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Row 1 (y=0): red circle at (65,65), yellow at (165,65), rect background at (265,65) where green is hidden
        CheckColor(clRed32, bmp.Pixel[65, 65], 4, 'Row 1: red circle (inherit) should be visible');
        CheckColor(clYellow32, bmp.Pixel[165, 65], 4, 'Row 1: yellow circle (visible) should be visible');
        CheckColor($FF8888AA, bmp.Pixel[265, 65], 4, 'Row 1: green circle (hidden) should not cover rect fill');

        // Row 2 (y=130): only yellow circle at (165,195) should be visible
        CheckColor(clWhite32, bmp.Pixel[65, 195], 4, 'Row 2: red circle (inherit) should be hidden');
        CheckColor(clYellow32, bmp.Pixel[165, 195], 4, 'Row 2: yellow circle (visible) should be visible');
        CheckColor(clWhite32, bmp.Pixel[265, 195], 4, 'Row 2: rect and green circle should be hidden');

        // Row 3 (y=260): same as Row 1
        CheckColor(clRed32, bmp.Pixel[65, 325], 4, 'Row 3: red circle (inherit) should be visible');
        CheckColor(clYellow32, bmp.Pixel[165, 325], 4, 'Row 3: yellow circle (visible) should be visible');
        CheckColor($FF8888AA, bmp.Pixel[265, 325], 4, 'Row 3: green circle (hidden) should not cover rect fill');

        // Row 4 (y=390): same as Row 2
        CheckColor(clWhite32, bmp.Pixel[65, 455], 4, 'Row 4: red circle (inherit) should be hidden');
        CheckColor(clYellow32, bmp.Pixel[165, 455], 4, 'Row 4: yellow circle (visible) should be visible');
        CheckColor(clWhite32, bmp.Pixel[265, 455], 4, 'Row 4: rect and green circle should be hidden');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestMixedXmlSpaceRendering;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
  x, y, RedPixels: Integer;
  C: TColor32Entry;
begin
  // Mirrors resvg text/tspan/mixed-xml-space-1.svg:
  // text1 (red, xml:space="preserve") must be completely covered by text2 (black + green),
  // leaving zero strongly red pixels exposed.
  xml :=
    '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="24">' +
    '  <text id="text1" x="20" y="100" xml:space="preserve" fill="red">Text   Text  Text</text>' +
    '  <text id="text2" x="20" y="100">'#10 +
    '    Text  <tspan id="tspan1" fill="green" xml:space="preserve">  Text  </tspan>  Text'#10 +
    '  </text>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode, 'docNode should not be nil');
  try
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
      finally
        renderer.Free;
      end;

      RedPixels := 0;
      for y := 0 to bmp.Height - 1 do
        for x := 0 to bmp.Width - 1 do
        begin
          C.ARGB := bmp.Pixel[x, y];
          // Detect any uncovered red glyph core pixels (R >> G and R >> B)
          if (C.R > 200) and (C.G < 80) and (C.B < 80) then
            Inc(RedPixels);
        end;

      CheckEquals(0, RedPixels, 'Mixed xml:space text2 should completely cover preserved red text1');
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestKerningAndFontKerningRendering;

  function CountRedPixels(const AXml: UTF8String): Integer;
  var
    docNode: TSvgDocumentNode;
    bmp: TBitmap32;
    renderer: TSvgRenderer;
    x, y: Integer;
    C: TColor32Entry;
  begin
    Result := 0;
    docNode := ParseSvgXml(AXml);
    CheckNotNull(docNode, 'docNode should not be nil');
    try
      bmp := TBitmap32.Create;
      try
        bmp.SetSize(200, 200);
        bmp.Clear(clWhite32);
        renderer := TSvgRenderer.Create;
        try
          renderer.RenderDocument(bmp, docNode);
        finally
          renderer.Free;
        end;

        for y := 0 to bmp.Height - 1 do
          for x := 0 to bmp.Width - 1 do
          begin
            C.ARGB := bmp.Pixel[x, y];
            if (C.R > 200) and (C.G < 80) and (C.B < 80) then
              Inc(Result);
          end;
      finally
        bmp.Free;
      end;
    finally
      docNode.Free;
    end;
  end;

  function MeasureInkWidth(const AXml: UTF8String): Integer;
  var
    docNode: TSvgDocumentNode;
    bmp: TBitmap32;
    renderer: TSvgRenderer;
    x, y, MinX, MaxX: Integer;
  begin
    MinX := MaxInt;
    MaxX := -1;
    docNode := ParseSvgXml(AXml);
    CheckNotNull(docNode, 'docNode should not be nil');
    try
      bmp := TBitmap32.Create;
      try
        bmp.SetSize(300, 200);
        bmp.Clear(clWhite32);
        renderer := TSvgRenderer.Create;
        try
          renderer.RenderDocument(bmp, docNode);
        finally
          renderer.Free;
        end;

        for y := 0 to bmp.Height - 1 do
          for x := 0 to bmp.Width - 1 do
            if bmp.Pixel[x, y] <> clWhite32 then
            begin
              if x < MinX then MinX := x;
              if x > MaxX then MaxX := x;
            end;
      finally
        bmp.Free;
      end;
    finally
      docNode.Free;
    end;

    if MaxX >= MinX then
      Result := MaxX - MinX + 1
    else
      Result := 0;
  end;

var
  RedCount, WidthZero, WidthPercent: Integer;
begin
  // 1. kerning="0" disables Arial AVA font kerning, so black text2 shifts relative to red text1
  RedCount := CountRedPixels(
    '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="48">' +
    '  <text x="20" y="100" fill="red">AVA</text>' +
    '  <text x="20" y="100" kerning="0">AVA</text>' +
    '</svg>');
  CheckTrue(RedCount > 20, 'kerning="0" should disable font kerning and expose red auto-kerned AVA');

  // 2. style="font-kerning:none" also disables Arial AVA font kerning
  RedCount := CountRedPixels(
    '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="48">' +
    '  <text x="20" y="100" fill="red">AVA</text>' +
    '  <text x="20" y="100" style="font-kerning:none">AVA</text>' +
    '</svg>');
  CheckTrue(RedCount > 20, 'style="font-kerning:none" should disable font kerning and expose red auto-kerned AVA');

  // 3. font-kerning="none" as XML attribute (outside style) is ignored and covers red text1 completely
  RedCount := CountRedPixels(
    '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="48">' +
    '  <text x="20" y="100" fill="red">AVA</text>' +
    '  <text x="20" y="100" font-kerning="none">AVA</text>' +
    '</svg>');
  CheckEquals(0, RedCount, 'font-kerning XML attribute should be ignored and completely cover red text1');

  // 4. Explicit positive kerning="10%" widens "Text" significantly compared to kerning="0"
  WidthZero := MeasureInkWidth(
    '<svg viewBox="0 0 300 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="40">' +
    '  <text x="20" y="100" kerning="0">Text</text>' +
    '</svg>');
  WidthPercent := MeasureInkWidth(
    '<svg viewBox="0 0 300 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="40">' +
    '  <text x="20" y="100" kerning="10%">Text</text>' +
    '</svg>');
  CheckTrue(WidthPercent > WidthZero + 60,
    Format('kerning="10%%" (width=%d) should be at least 60px wider than kerning="0" (width=%d)', [WidthPercent, WidthZero]));
end;

procedure TTestSvgRenderer.TestImageClipProperty;
const
  // 1x1 red PNG encoded in base64 (50% alpha red -> blends over white to $FFFF8080)
  cRedPngDataUri = 'data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==';
  cRedSvgDataUri = 'data:image/svg+xml,%3Csvg%20xmlns%3D%22http%3A%2F%2Fwww.w3.org%2F2000%2Fsvg%22%20width%3D%2264%22%20height%3D%2264%22%3E%3Crect%20width%3D%2264%22%20height%3D%2264%22%20fill%3D%22red%22%2F%3E%3C%2Fsvg%3E';
{$ifdef SVG32_CSS21}
  cClipInset10 = 'rect(10,54,54,10)';
  cClipEmpty = 'rect(40,20,20,40)';
{$else}
  cClipInset10 = 'rect(10,10,10,10)';
  cClipEmpty = 'rect(40,40,40,40)';
{$endif}
var
  Bmp: TBitmap32;
  Doc: TSvgDocumentNode;
  Renderer: TSvgRenderer;

  procedure RenderXml(const AXml: UTF8String);
  begin
    Bmp.SetSize(80, 80, False);
    Bmp.Clear(clWhite32);
    Doc := ParseSvgXml(AXml);
    CheckNotNull(Doc, 'SVG document should parse');
    try
      Renderer := TSvgRenderer.Create;
      try
        Renderer.RenderDocument(Bmp, Doc);
      finally
        Renderer.Free;
      end;
    finally
      Doc.Free;
    end;
  end;

begin
  Bmp := TBitmap32.Create;
  try
    // 1. Raster <image> with 10px clip on all 4 sides of (8,8,72,72) -> (18,18,62,62)
    RenderXml(
      '<svg viewBox="0 0 80 80" width="80" height="80" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink">' +
      '  <image x="8" y="8" width="64" height="64" clip="' + cClipInset10 + '" preserveAspectRatio="none" xlink:href="' + cRedPngDataUri + '"/>' +
      '</svg>');
    CheckEquals(clWhite32, Bmp.Pixel[12, 40], 'Left clipped margin should remain white');
    CheckEquals(clWhite32, Bmp.Pixel[67, 40], 'Right clipped margin should remain white');
    CheckEquals(clWhite32, Bmp.Pixel[40, 12], 'Top clipped margin should remain white');
    CheckEquals(clWhite32, Bmp.Pixel[40, 67], 'Bottom clipped margin should remain white');
    CheckNotEquals(clWhite32, Bmp.Pixel[40, 40], 'Center inside clip rect should be painted');
    CheckNotEquals(clWhite32, Bmp.Pixel[20, 20], 'Top-left inside clip rect should be painted');
    CheckNotEquals(clWhite32, Bmp.Pixel[60, 60], 'Bottom-right inside clip rect should be painted');

    // 2. Embedded SVG <image> with 10px clip on all 4 sides
    RenderXml(
      '<svg viewBox="0 0 80 80" width="80" height="80" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink">' +
      '  <image x="8" y="8" width="64" height="64" clip="' + cClipInset10 + '" preserveAspectRatio="none" xlink:href="' + cRedSvgDataUri + '"/>' +
      '</svg>');
    CheckEquals(clWhite32, Bmp.Pixel[12, 40], 'SVG image left clipped margin should remain white');
    CheckEquals(clWhite32, Bmp.Pixel[67, 40], 'SVG image right clipped margin should remain white');
    CheckEquals(clRed32, Bmp.Pixel[40, 40], 'SVG image center inside clip rect should be red');

    // 3. overflow="visible" ignores clip per W3C SVG 1.1 §14.3.3
    RenderXml(
      '<svg viewBox="0 0 80 80" width="80" height="80" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink">' +
      '  <image x="8" y="8" width="64" height="64" overflow="visible" clip="' + cClipInset10 + '" preserveAspectRatio="none" xlink:href="' + cRedSvgDataUri + '"/>' +
      '</svg>');
    CheckEquals(clRed32, Bmp.Pixel[12, 40], 'overflow="visible" should ignore clip on left');
    CheckEquals(clRed32, Bmp.Pixel[67, 40], 'overflow="visible" should ignore clip on right');

    // 4. Partial auto values: clip="rect(10,auto,auto,10)" clips only top and left
    RenderXml(
      '<svg viewBox="0 0 80 80" width="80" height="80" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink">' +
      '  <image x="8" y="8" width="64" height="64" clip="rect(10,auto,auto,10)" preserveAspectRatio="none" xlink:href="' + cRedSvgDataUri + '"/>' +
      '</svg>');
    CheckEquals(clWhite32, Bmp.Pixel[12, 40], 'Left should be clipped');
    CheckEquals(clWhite32, Bmp.Pixel[40, 12], 'Top should be clipped');
    CheckEquals(clRed32, Bmp.Pixel[67, 40], 'Right (auto) should not be clipped');
    CheckEquals(clRed32, Bmp.Pixel[40, 67], 'Bottom (auto) should not be clipped');

    // 5. Empty clip rect renders nothing
    RenderXml(
      '<svg viewBox="0 0 80 80" width="80" height="80" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink">' +
      '  <image x="8" y="8" width="64" height="64" clip="' + cClipEmpty + '" preserveAspectRatio="none" xlink:href="' + cRedSvgDataUri + '"/>' +
      '</svg>');
    CheckEquals(clWhite32, Bmp.Pixel[40, 40], 'Empty clip rect should render nothing');

    // 6. CSS inline style="clip: rect(...)" on nested <svg>
    RenderXml(
      '<svg viewBox="0 0 80 80" width="80" height="80" xmlns="http://www.w3.org/2000/svg">' +
      '  <svg x="8" y="8" width="64" height="64" style="clip: ' + cClipInset10 + '">' +
      '    <rect x="0" y="0" width="64" height="64" fill="red"/>' +
      '  </svg>' +
      '</svg>');
    CheckEquals(clWhite32, Bmp.Pixel[12, 40], 'Nested svg left clipped margin should remain white');
    CheckEquals(clWhite32, Bmp.Pixel[67, 40], 'Nested svg right clipped margin should remain white');
    CheckEquals(clRed32, Bmp.Pixel[40, 40], 'Nested svg center should be red');
  finally
    Bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestMatrixIsSimilarity;
var
  M: TFloatMatrixHelper;
begin
  M.Matrix := IdentityMatrix;
  CheckTrue(M.IsSimilarity, 'Identity matrix should be a similarity transform');

  M.Matrix := IdentityMatrix;
  M.Translate(15, -25);
  CheckTrue(M.IsSimilarity, 'Translation should be a similarity transform');

  M.Matrix := IdentityMatrix;
  M.Scale(2.5, 2.5);
  CheckTrue(M.IsSimilarity, 'Uniform scale should be a similarity transform');

  M.Matrix := IdentityMatrix;
  M.Rotate(37);
  CheckTrue(M.IsSimilarity, 'Rotation should be a similarity transform');

  M.Matrix := IdentityMatrix;
  M.Scale(-1.5, 1.5);
  M.Rotate(25);
  CheckTrue(M.IsSimilarity, 'Reflection + uniform scale + rotation should be a similarity transform');

  M.Matrix := IdentityMatrix;
  M.Scale(2.0, 1.0);
  CheckFalse(M.IsSimilarity, 'Anisotropic scale should not be a similarity transform');

  M.Matrix := IdentityMatrix;
  M.Skew(0.3, 0);
  CheckFalse(M.IsSimilarity, 'Shear/skew should not be a similarity transform');

  M.Matrix := IdentityMatrix;
  M.Scale(0, 0);
  CheckFalse(M.IsSimilarity, 'Singular zero-scale matrix should not be a similarity transform');
end;

procedure TTestSvgRenderer.TestSimilarityTransformGaussianBlurFastPath;
var
  Bmp: TBitmap32;

  procedure RenderXml(const AXml: UTF8String);
  var
    DocNode: TSvgDocumentNode;
    Renderer: TSvgRenderer;
  begin
    DocNode := ParseSvgXml(AXml);
    Check(DocNode <> nil, 'docNode should not be nil');
    Renderer := TSvgRenderer.Create;
    try
      DocNode.Resolve;
      Bmp.Clear(clWhite32);
      Renderer.RenderDocument(Bmp, DocNode);
    finally
      Renderer.Free;
      DocNode.Free;
    end;
  end;

begin
  Bmp := TBitmap32.Create;
  try
    Bmp.SetSize(120, 120);

    // 1. Rotated 45deg rect with isotropic feGaussianBlur and generous filter region
    //    (eligible for screen-space fast path).
    RenderXml(
      '<svg width="120" height="120" viewBox="0 0 120 120" xmlns="http://www.w3.org/2000/svg">' +
      '  <defs>' +
      '    <filter id="blurGen" x="-50%" y="-50%" width="200%" height="200%">' +
      '      <feGaussianBlur stdDeviation="3"/>' +
      '    </filter>' +
      '  </defs>' +
      '  <rect x="40" y="40" width="40" height="40" fill="black" filter="url(#blurGen)" transform="rotate(45 60 60)"/>' +
      '</svg>');
    CheckTrue(RedComponent(Bmp.Pixel[60, 60]) < 20, 'Center of rotated blurred rect should be dark');
    // At 45deg, top corner of 40x40 rect centered at (60,60) is at (60, 60 - 20*sqrt(2)) ~= (60, 31.7).
    // With stdDeviation=3 blur, (60, 29) should be partially blurred (not pure white, not pure black).
    CheckTrue((RedComponent(Bmp.Pixel[60, 29]) > 30) and (RedComponent(Bmp.Pixel[60, 29]) < 245),
      'Blur halo just outside rotated corner should be soft gray');
    CheckEquals(clWhite32, Bmp.Pixel[5, 5], 'Far corner outside blur reach should remain white');

    // 2. Reflected rect (negative X scale, similarity transform with det < 0)
    RenderXml(
      '<svg width="120" height="120" viewBox="0 0 120 120" xmlns="http://www.w3.org/2000/svg">' +
      '  <defs>' +
      '    <filter id="blurRefl" x="-50%" y="-50%" width="200%" height="200%">' +
      '      <feGaussianBlur stdDeviation="2"/>' +
      '    </filter>' +
      '  </defs>' +
      '  <rect x="10" y="40" width="30" height="40" fill="black" filter="url(#blurRefl)" transform="translate(120 0) scale(-1 1)"/>' +
      '</svg>');
    // Mirrored rect maps x=[10..40] to x=[80..110]
    CheckTrue(RedComponent(Bmp.Pixel[95, 60]) < 20, 'Center of reflected blurred rect should be dark');
    CheckEquals(clWhite32, Bmp.Pixel[25, 60], 'Original un-reflected location should remain white');

    // 3. Rotated 45deg rect with TIGHT filter region (x="0" y="0" width="1" height="1")
    //    Must fall back to local-space + Transform so the rotated filter region clips at 45deg!
    RenderXml(
      '<svg width="120" height="120" viewBox="0 0 120 120" xmlns="http://www.w3.org/2000/svg">' +
      '  <defs>' +
      '    <filter id="blurTight" x="0" y="0" width="1" height="1">' +
      '      <feGaussianBlur stdDeviation="6"/>' +
      '    </filter>' +
      '  </defs>' +
      '  <rect x="40" y="40" width="40" height="40" fill="black" filter="url(#blurTight)" transform="rotate(45 60 60)"/>' +
      '</svg>');
    // (35, 35) is inside the screen-space AABB [31.7..88.3] of the rotated rect,
    // but strictly outside the rotated 40x40 square itself (distance from center along (-1,-1)/sqrt(2) is 25*sqrt(2) ~= 35.4 > 20).
    // With x=0,y=0,width=1,height=1, the rotated filter region clips it to white.
    CheckEquals(clWhite32, Bmp.Pixel[35, 35],
      'Tight rotated filter region must clip outside the rotated square (fallback to local-space)');
    CheckTrue(RedComponent(Bmp.Pixel[60, 60]) < 150, 'Center of tight-clipped blurred rect should be visibly darkened');

    // 4. Skewed rect (non-similarity transform -> fallback to local-space)
    RenderXml(
      '<svg width="120" height="120" viewBox="0 0 120 120" xmlns="http://www.w3.org/2000/svg">' +
      '  <defs>' +
      '    <filter id="blurSkew" x="-50%" y="-50%" width="200%" height="200%">' +
      '      <feGaussianBlur stdDeviation="2"/>' +
      '    </filter>' +
      '  </defs>' +
      '  <rect x="20" y="40" width="40" height="40" fill="black" filter="url(#blurSkew)" transform="skewX(30)"/>' +
      '</svg>');
    // At y=60, skewX(30) shifts x by 60 * tan(30deg) ~= +34.6, so x=[20..60] maps to [54.6..94.6]
    CheckTrue(RedComponent(Bmp.Pixel[75, 60]) < 20, 'Center of skewed blurred rect should be dark');
  finally
    Bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestBitmapPoolAgeAndLRUEviction;
var
  Pool: TSvgBitmapPool;
  SmallBmp, LargeBmp, BmpA, BmpB, BmpC, ReusedBmp, TooBigBmp: TCustomBitmap32;
  Frame: Integer;
begin
  Pool := TSvgBitmapPool.Create;
  try
    Pool.BitmapMaxOversize := 64 * 1024;
    Pool.MaxAge := 3;

    // 1. Frame-generation aging: active small bitmap survives while stale large bitmap is evicted
    SmallBmp := Pool.Acquire(32, 32, False);    // 4 KB
    LargeBmp := Pool.Acquire(512, 512, False);  // 1 MB
    Pool.Release(SmallBmp);
    Pool.Release(LargeBmp);
    CheckEquals(2, Pool.Count, 'Pool should hold both small and large bitmaps initially');

    for Frame := 1 to 4 do
    begin
      Pool.Sweep;
      // Keep reusing only the small bitmap each frame
      ReusedBmp := Pool.Acquire(32, 32, False);
      Check(ReusedBmp = SmallBmp, 'Small bitmap should be reused across frames');
      Pool.Release(ReusedBmp);
    end;

    CheckEquals(1, Pool.Count, 'Stale large bitmap should be evicted after MaxAge frames');
    CheckEquals(32 * 32 * SizeOf(TColor32), Pool.PoolSize, 'PoolSize should reflect only the remaining small bitmap');

    // 2. Sequence-counter LRU eviction on MaxSize pressure
    Pool.Clear;
    Pool.MaxAge := 0; // Disable frame aging to isolate LRU eviction
    // Budget fits exactly 2 bitmaps of 128x128 (64 KB each = 128 KB total)
    Pool.MaxSize := 2 * 128 * 128 * SizeOf(TColor32);

    BmpA := Pool.Acquire(128, 128, False);
    BmpB := Pool.Acquire(128, 128, False);
    BmpC := Pool.Acquire(128, 128, False);
    Pool.Release(BmpA); // seq 1 (oldest)
    Pool.Release(BmpB); // seq 2
    CheckEquals(2, Pool.Count, 'Pool should hold BmpA and BmpB');

    // Touch BmpA by acquiring and releasing it; note both are 128x128 so Acquire returns one,
    // and releasing it gives it seq 3, leaving the untouched one as LRU.
    ReusedBmp := Pool.Acquire(128, 128, False);
    Pool.Release(ReusedBmp); // seq 3 (most recent)

    // Releasing BmpC must evict the LRU entry and retain the other + BmpC
    Pool.Release(BmpC); // seq 4
    CheckEquals(2, Pool.Count, 'Pool should evict 1 LRU entry to stay within MaxSize');
    CheckTrue(Pool.PoolSize <= Pool.MaxSize, 'PoolSize must stay within MaxSize');

    // 3. Oversized bitmap (> MaxSize) is discarded without evicting existing entries
    TooBigBmp := Pool.Acquire(512, 512, False); // 1 MB > 128 KB MaxSize
    Pool.Release(TooBigBmp);
    CheckEquals(2, Pool.Count, 'Oversized bitmap must be freed without evicting existing entries');
  finally
    Pool.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathCircleShorthand;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // 1. Default fill-box: rect [20..180, 20..180] -> center (100,100), radius 80
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="20" y="20" width="160" height="160" fill="green" clip-path="circle()"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center (100,100) and points within r=80 (e.g. (170,100)) must be green
        CheckColor(clGreen32, bmp.Pixel[100, 100], 4, 'circle(): center must be green');
        CheckColor(clGreen32, bmp.Pixel[170, 100], 4, 'circle(): (170,100) inside r=80 must be green');
        // Corner of rect (30,30) is at distance sqrt(70^2+70^2) ~= 99 > 80 -> clipped to white
        CheckColor(clWhite32, bmp.Pixel[30, 30], 4, 'circle(): rect corner (30,30) outside r=80 must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 2. stroke-box: rect [40..160, 40..160] with stroke-width=20 -> stroke-box [30..170, 30..170], center (100,100), radius 70
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="40" y="40" width="120" height="120" fill="green" stroke="blue" stroke-width="20" clip-path="circle() stroke-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center (100,100) is green; stroke at (165,100) (dist 65 < 70) is blue
        CheckColor(clGreen32, bmp.Pixel[100, 100], 4, 'circle() stroke-box: center must be green');
        CheckColor(clBlue32, bmp.Pixel[165, 100], 4, 'circle() stroke-box: stroke at (165,100) inside r=70 must be blue');
        // Corner of stroke at (35,35) (dist ~= 91.9 > 70) must be clipped
        CheckColor(clWhite32, bmp.Pixel[35, 35], 4, 'circle() stroke-box: stroke corner (35,35) outside r=70 must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 3. view-box: rect [20..180, 20..180], viewBox [0..200, 0..200] -> center (100,100), radius 100
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="20" y="20" width="160" height="160" fill="green" clip-path="circle() view-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // (35,35) has dist ~= 91.9 < 100 -> inside view-box circle, must be green
        CheckColor(clGreen32, bmp.Pixel[35, 35], 4, 'circle() view-box: (35,35) inside r=100 must be green');
        // (25,25) has dist ~= 106.1 > 100 -> outside view-box circle, must be clipped
        CheckColor(clWhite32, bmp.Pixel[25, 25], 4, 'circle() view-box: (25,25) outside r=100 must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathCircleRadiusAndPosition;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // 1. Explicit radius & position + zero radius + group clip + transformed element
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         // Explicit 30px circle at (40, 40) within [0..100, 0..100]
         '  <rect x="0" y="0" width="100" height="100" fill="red" clip-path="circle(30px at 40px 40px)"/>' +
         // Zero radius must clip everything out
         '  <rect x="100" y="0" width="100" height="100" fill="blue" clip-path="circle(0)"/>' +
         // Group with circle() clip-path on [0..100, 100..200] -> center (50,150), r=50
         '  <g clip-path="circle()">' +
         '    <rect x="0" y="100" width="100" height="100" fill="green"/>' +
         '  </g>' +
         // Transformed rect: translate(100,100) + rect [0..100, 0..100] with circle(farthest-side at left top)
         // Center is local (0,0) -> world (100,100); farthest-side = 100
         '  <rect transform="translate(100, 100)" x="0" y="0" width="100" height="100" fill="yellow" clip-path="circle(farthest-side at left top)"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Top-left quadrant: circle(30px at 40px 40px)
        CheckColor(clRed32, bmp.Pixel[40, 40], 4, 'circle(30px at 40px 40px): center must be red');
        CheckColor(clRed32, bmp.Pixel[65, 40], 4, 'circle(30px at 40px 40px): (65,40) inside r=30 must be red');
        CheckColor(clWhite32, bmp.Pixel[80, 40], 4, 'circle(30px at 40px 40px): (80,40) outside r=30 must be white');

        // Top-right quadrant: circle(0) clips completely
        CheckColor(clWhite32, bmp.Pixel[150, 50], 4, 'circle(0): must clip entire rect');

        // Bottom-left quadrant: group with circle() centered at (50,150), r=50
        CheckColor(clGreen32, bmp.Pixel[50, 150], 4, 'group circle(): center must be green');
        CheckColor(clWhite32, bmp.Pixel[5, 105], 4, 'group circle(): corner (5,105) must be clipped');

        // Bottom-right quadrant: circle(farthest-side at left top) -> center (100,100), r=100
        // (160,160) has dist sqrt(60^2+60^2) ~= 84.9 < 100 -> yellow
        CheckColor(clYellow32, bmp.Pixel[160, 160], 4, 'transformed farthest-side: (160,160) inside r=100 must be yellow');
        // (190,190) has dist sqrt(90^2+90^2) ~= 127.3 > 100 -> clipped
        CheckColor(clWhite32, bmp.Pixel[190, 190], 4, 'transformed farthest-side: (190,190) outside r=100 must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathEllipseShorthand;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // 1. Default fill-box on non-square rect [20..180, 50..150] -> center (100,100), rx=80, ry=50
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="20" y="50" width="160" height="100" fill="green" clip-path="ellipse()"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center (100,100), horizontal extent (170,100) (dx=70 < rx=80), vertical extent (100,140) (dy=40 < ry=50)
        CheckColor(clGreen32, bmp.Pixel[100, 100], 4, 'ellipse(): center must be green');
        CheckColor(clGreen32, bmp.Pixel[170, 100], 4, 'ellipse(): (170,100) inside rx=80 must be green');
        CheckColor(clGreen32, bmp.Pixel[100, 140], 4, 'ellipse(): (100,140) inside ry=50 must be green');
        // Corner (170,140): (70/80)^2 + (40/50)^2 = 0.766 + 0.64 = 1.406 > 1 -> clipped
        CheckColor(clWhite32, bmp.Pixel[170, 140], 4, 'ellipse(): rect corner (170,140) outside ellipse must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 2. stroke-box: rect [40..160, 60..140] with stroke-width=20 -> stroke-box [30..170, 50..150], center (100,100), rx=70, ry=50
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="40" y="60" width="120" height="80" fill="green" stroke="blue" stroke-width="20" clip-path="ellipse() stroke-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center (100,100) is green; stroke at (165,100) (dx=65 < rx=70) is blue
        CheckColor(clGreen32, bmp.Pixel[100, 100], 4, 'ellipse() stroke-box: center must be green');
        CheckColor(clBlue32, bmp.Pixel[165, 100], 4, 'ellipse() stroke-box: stroke at (165,100) inside rx=70 must be blue');
        // Corner of stroke at (35,55): (65/70)^2 + (45/50)^2 = 0.862 + 0.81 = 1.672 > 1 -> clipped
        CheckColor(clWhite32, bmp.Pixel[35, 55], 4, 'ellipse() stroke-box: stroke corner (35,55) outside ellipse must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 3. view-box: viewBox [0..200, 0..100] -> center (100,50), rx=100, ry=50
  xml := '<svg viewBox="0 0 200 100" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="10" y="10" width="180" height="80" fill="green" clip-path="ellipse() view-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 100);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // (40,25): (60/100)^2 + (25/50)^2 = 0.36 + 0.25 = 0.61 < 1 -> inside view-box ellipse
        CheckColor(clGreen32, bmp.Pixel[40, 25], 4, 'ellipse() view-box: (40,25) inside must be green');
        // (15,15): (85/100)^2 + (35/50)^2 = 0.7225 + 0.49 = 1.2125 > 1 -> clipped
        CheckColor(clWhite32, bmp.Pixel[15, 15], 4, 'ellipse() view-box: (15,15) outside must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathEllipseRadiiAndPosition;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         // Top-left quadrant: explicit rx=40px, ry=20px at (50, 50) within [0..100, 0..100]
         '  <rect x="0" y="0" width="100" height="100" fill="red" clip-path="ellipse(40px 20px at 50px 50px)"/>' +
         // Top-right quadrant: percentage radii 40% 20% on [100..200, 0..100] -> rx=40, ry=20 at (150, 50)
         '  <rect x="100" y="0" width="100" height="100" fill="blue" clip-path="ellipse(40% 20%)"/>' +
         // Zero radius must clip everything out
         '  <rect x="100" y="0" width="100" height="100" fill="yellow" clip-path="ellipse(0 40px)"/>' +
         // Bottom-left quadrant: group with ellipse(closest-side farthest-side at 25% 25%) on [0..100, 100..200]
         // Center (25, 125): rx = closest-side = 25, ry = farthest-side = 75
         '  <g clip-path="ellipse(closest-side farthest-side at 25% 25%)">' +
         '    <rect x="0" y="100" width="100" height="100" fill="green"/>' +
         '  </g>' +
         // Bottom-right quadrant: transformed rect translate(100,100) + [0..100, 0..100]
         // ellipse(farthest-side 30px at left top) -> local center (0,0) -> world (100,100), rx=100, ry=30
         '  <rect transform="translate(100, 100)" x="0" y="0" width="100" height="100" fill="yellow" clip-path="ellipse(farthest-side 30px at left top)"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Top-left: ellipse(40px 20px at 50px 50px)
        CheckColor(clRed32, bmp.Pixel[50, 50], 4, 'ellipse(40px 20px at 50px 50px): center must be red');
        CheckColor(clRed32, bmp.Pixel[85, 50], 4, 'ellipse(40px 20px at 50px 50px): (85,50) inside rx=40 must be red');
        CheckColor(clWhite32, bmp.Pixel[50, 80], 4, 'ellipse(40px 20px at 50px 50px): (50,80) outside ry=20 must be white');

        // Top-right: ellipse(40% 20%) at (150,50) -> blue (and zero-rx yellow rect must not paint over it)
        CheckColor(clBlue32, bmp.Pixel[150, 50], 4, 'ellipse(40% 20%): center must be blue (and zero-rx rect clipped)');
        CheckColor(clBlue32, bmp.Pixel[185, 50], 4, 'ellipse(40% 20%): (185,50) inside rx=40 must be blue');
        CheckColor(clWhite32, bmp.Pixel[150, 80], 4, 'ellipse(40% 20%): (150,80) outside ry=20 must be white');

        // Bottom-left: group ellipse(closest-side farthest-side at 25% 25%) -> center (25,125), rx=25, ry=75
        CheckColor(clGreen32, bmp.Pixel[25, 125], 4, 'group ellipse: center must be green');
        CheckColor(clGreen32, bmp.Pixel[25, 190], 4, 'group ellipse: (25,190) inside ry=75 must be green');
        CheckColor(clWhite32, bmp.Pixel[60, 125], 4, 'group ellipse: (60,125) outside rx=25 must be white');

        // Bottom-right: transformed ellipse(farthest-side 30px at left top) -> center (100,100), rx=100, ry=30
        // (180,110): (80/100)^2 + (10/30)^2 = 0.64 + 0.111 = 0.751 < 1 -> yellow
        CheckColor(clYellow32, bmp.Pixel[180, 110], 4, 'transformed ellipse: (180,110) inside must be yellow');
        // (120,140): (20/100)^2 + (40/30)^2 = 0.04 + 1.778 > 1 -> clipped
        CheckColor(clWhite32, bmp.Pixel[120, 140], 4, 'transformed ellipse: (120,140) outside ry=30 must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathRectBasicAndGeometryBox;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // 1. Default fill-box: rect [20..180, 20..180] (160x160) with rect(20px 140px 120px 40px)
  //    Clipped box in user coords: [60..160, 40..140]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="20" y="20" width="160" height="160" fill="green" clip-path="rect(20px 140px 120px 40px)"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clGreen32, bmp.Pixel[100, 90], 4, 'rect(): interior (100,90) must be green');
        CheckColor(clGreen32, bmp.Pixel[65, 45], 4, 'rect(): inside top-left (65,45) must be green');
        CheckColor(clWhite32, bmp.Pixel[50, 90], 4, 'rect(): left of x=60 must be clipped');
        CheckColor(clWhite32, bmp.Pixel[170, 90], 4, 'rect(): right of x=160 must be clipped');
        CheckColor(clWhite32, bmp.Pixel[100, 30], 4, 'rect(): above y=40 must be clipped');
        CheckColor(clWhite32, bmp.Pixel[100, 150], 4, 'rect(): below y=140 must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 2. auto keywords + stroke-box: rect [40..160, 40..160] stroke-width=20 -> stroke-box [30..170, 30..170]
  //    rect(auto auto 50% auto) stroke-box -> [30..170, 30..100]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="40" y="40" width="120" height="120" fill="green" stroke="blue" stroke-width="20" clip-path="rect(auto auto 50% auto) stroke-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Top stroke at (100,35) and upper fill at (100,70) must remain visible
        CheckColor(clBlue32, bmp.Pixel[100, 35], 4, 'rect() stroke-box: top stroke at (100,35) must be blue');
        CheckColor(clGreen32, bmp.Pixel[100, 70], 4, 'rect() stroke-box: upper fill at (100,70) must be green');
        // Below y=100 must be clipped
        CheckColor(clWhite32, bmp.Pixel[100, 120], 4, 'rect() stroke-box: lower half (100,120) must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 3. view-box: viewBox [0..200, 0..200], rect [0..200, 0..200], clip-path="rect(25% 75% 75% 25%) view-box" -> [50..150, 50..150]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="0" y="0" width="200" height="200" fill="green" clip-path="rect(25% 75% 75% 25%) view-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clGreen32, bmp.Pixel[100, 100], 4, 'rect() view-box: center must be green');
        CheckColor(clWhite32, bmp.Pixel[40, 100], 4, 'rect() view-box: (40,100) outside must be clipped');
        CheckColor(clWhite32, bmp.Pixel[160, 100], 4, 'rect() view-box: (160,100) outside must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathRectRoundedAndEdgeCases;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         // Top-left quadrant [0..100, 0..100]: rounded rect with 30px uniform corner radius
         '  <rect x="0" y="0" width="100" height="100" fill="red" clip-path="rect(0 100px 100px 0 round 30px)"/>' +
         // Top-right quadrant [100..200, 0..100]: inverted rect (bottom < top) must clip completely
         '  <rect x="100" y="0" width="100" height="100" fill="blue" clip-path="rect(60px 90px 40px 10px)"/>' +
         // Bottom-left quadrant [0..100, 100..200]: group with per-corner radii (TL=40px, TR=0, BR=0, BL=0)
         '  <g clip-path="rect(0 100px 100px 0 round 40px 0 0 0)">' +
         '    <rect x="0" y="100" width="100" height="100" fill="green"/>' +
         '  </g>' +
         // Bottom-right quadrant: transformed rect translate(100,100) with oversized radius (clamped by overlap rule)
         // rect [0..100, 0..100] with round 100px -> scaled down to 50px (circle of radius 50 at (150,150))
         '  <rect transform="translate(100, 100)" x="0" y="0" width="100" height="100" fill="yellow" clip-path="rect(0 100px 100px 0 round 100px)"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Top-left: round 30px -> center (50,50) is red; corner (5,5) is outside r=30 arc (dist from (30,30) ~= 35.4 > 30) -> white
        CheckColor(clRed32, bmp.Pixel[50, 50], 4, 'rounded rect: center must be red');
        CheckColor(clWhite32, bmp.Pixel[5, 5], 4, 'rounded rect: TL corner (5,5) must be clipped');
        CheckColor(clWhite32, bmp.Pixel[95, 95], 4, 'rounded rect: BR corner (95,95) must be clipped');

        // Top-right: inverted rect (bottom < top) clips everything
        CheckColor(clWhite32, bmp.Pixel[150, 50], 4, 'inverted rect: must clip entire rect');

        // Bottom-left: only TL corner rounded (r=40); (5,105) is clipped, while TR (95,105) and BR (95,195) remain green
        CheckColor(clWhite32, bmp.Pixel[5, 105], 4, 'per-corner rect: rounded TL corner (5,105) must be clipped');
        CheckColor(clGreen32, bmp.Pixel[95, 105], 4, 'per-corner rect: sharp TR corner (95,105) must be green');
        CheckColor(clGreen32, bmp.Pixel[95, 195], 4, 'per-corner rect: sharp BR corner (95,195) must be green');

        // Bottom-right: oversized round 100px scales to r=50 circle centered at (150,150)
        CheckColor(clYellow32, bmp.Pixel[150, 150], 4, 'clamped rounded rect: center must be yellow');
        CheckColor(clWhite32, bmp.Pixel[105, 105], 4, 'clamped rounded rect: corner (105,105) outside r=50 must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathInsetBasicAndGeometryBox;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // 1. Default fill-box: rect [20..180, 20..180] (160x160) with inset(20px 40px 30px 10px)
  //    Clipped box: [30..140, 40..150]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="20" y="20" width="160" height="160" fill="green" clip-path="inset(20px 40px 30px 10px)"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clGreen32, bmp.Pixel[80, 95], 4, 'inset(): interior (80,95) must be green');
        CheckColor(clWhite32, bmp.Pixel[25, 95], 4, 'inset(): left inset (x=25 < 30) must be clipped');
        CheckColor(clWhite32, bmp.Pixel[150, 95], 4, 'inset(): right inset (x=150 > 140) must be clipped');
        CheckColor(clWhite32, bmp.Pixel[80, 30], 4, 'inset(): top inset (y=30 < 40) must be clipped');
        CheckColor(clWhite32, bmp.Pixel[80, 160], 4, 'inset(): bottom inset (y=160 > 150) must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 2. stroke-box: rect [40..160, 40..160] stroke-width=20 -> stroke-box [30..170, 30..170]
  //    inset(0 0 50% 0) stroke-box -> [30..170, 30..100]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="40" y="40" width="120" height="120" fill="green" stroke="blue" stroke-width="20" clip-path="inset(0 0 50% 0) stroke-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clBlue32, bmp.Pixel[100, 35], 4, 'inset() stroke-box: top stroke (100,35) must be blue');
        CheckColor(clGreen32, bmp.Pixel[100, 70], 4, 'inset() stroke-box: upper fill (100,70) must be green');
        CheckColor(clWhite32, bmp.Pixel[100, 120], 4, 'inset() stroke-box: lower half (100,120) must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 3. view-box: viewBox [0..200, 0..200], inset(25%) view-box -> [50..150, 50..150]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="0" y="0" width="200" height="200" fill="green" clip-path="inset(25%) view-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clGreen32, bmp.Pixel[100, 100], 4, 'inset() view-box: center must be green');
        CheckColor(clWhite32, bmp.Pixel[40, 100], 4, 'inset() view-box: (40,100) outside must be clipped');
        CheckColor(clWhite32, bmp.Pixel[160, 100], 4, 'inset() view-box: (160,100) outside must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathInsetRoundedAndEdgeCases;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         // Top-left quadrant [0..100, 0..100]: inset(10px round 25px) -> [10..90, 10..90] with r=25
         '  <rect x="0" y="0" width="100" height="100" fill="red" clip-path="inset(10px round 25px)"/>' +
         // Top-right quadrant [100..200, 0..100]: overlapping insets (top+bottom >= 100%) clips completely
         '  <rect x="100" y="0" width="100" height="100" fill="blue" clip-path="inset(60% 10px)"/>' +
         // Bottom-left quadrant [0..100, 100..200]: group with inset(10px 20px) -> [20..80, 110..190]
         '  <g clip-path="inset(10px 20px)">' +
         '    <rect x="0" y="100" width="100" height="100" fill="green"/>' +
         '  </g>' +
         // Bottom-right quadrant: transformed rect translate(100,100) with negative inset (keeps full rect)
         '  <rect transform="translate(100, 100)" x="0" y="0" width="100" height="100" fill="yellow" clip-path="inset(-10px)"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Top-left: inset(10px round 25px) -> center (50,50) red, outside inset (5,50) white, rounded corner (13,13) white
        CheckColor(clRed32, bmp.Pixel[50, 50], 4, 'rounded inset: center must be red');
        CheckColor(clWhite32, bmp.Pixel[5, 50], 4, 'rounded inset: outside 10px inset must be clipped');
        CheckColor(clWhite32, bmp.Pixel[13, 13], 4, 'rounded inset: rounded TL corner (13,13) must be clipped');

        // Top-right: inset(60% 10px) -> top+bottom = 120% > 100%, empty clip
        CheckColor(clWhite32, bmp.Pixel[150, 50], 4, 'overlapping inset: must clip entire rect');

        // Bottom-left: group inset(10px 20px) -> [20..80, 110..190]
        CheckColor(clGreen32, bmp.Pixel[50, 150], 4, 'group inset: center must be green');
        CheckColor(clWhite32, bmp.Pixel[10, 150], 4, 'group inset: left of x=20 must be clipped');
        CheckColor(clWhite32, bmp.Pixel[50, 105], 4, 'group inset: above y=110 must be clipped');

        // Bottom-right: negative inset(-10px) expands clip outside rect, so entire [100..200, 100..200] stays yellow
        CheckColor(clYellow32, bmp.Pixel[105, 105], 4, 'negative inset: corner (105,105) must remain yellow');
        CheckColor(clYellow32, bmp.Pixel[195, 195], 4, 'negative inset: corner (195,195) must remain yellow');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathXywhBasicAndGeometryBox;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // 1. Default fill-box: rect [20..180, 20..180] (160x160) with xywh(20px 30px 100px 80px)
  //    Clipped box: [40..140, 50..130]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="20" y="20" width="160" height="160" fill="green" clip-path="xywh(20px 30px 100px 80px)"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clGreen32, bmp.Pixel[90, 90], 4, 'xywh(): interior (90,90) must be green');
        CheckColor(clWhite32, bmp.Pixel[30, 90], 4, 'xywh(): left of x=40 must be clipped');
        CheckColor(clWhite32, bmp.Pixel[150, 90], 4, 'xywh(): right of x=140 must be clipped');
        CheckColor(clWhite32, bmp.Pixel[90, 40], 4, 'xywh(): above y=50 must be clipped');
        CheckColor(clWhite32, bmp.Pixel[90, 140], 4, 'xywh(): below y=130 must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 2. stroke-box: rect [40..160, 40..160] stroke-width=20 -> stroke-box [30..170, 30..170]
  //    xywh(0 0 100% 50%) stroke-box -> [30..170, 30..100]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="40" y="40" width="120" height="120" fill="green" stroke="blue" stroke-width="20" clip-path="xywh(0 0 100% 50%) stroke-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clBlue32, bmp.Pixel[100, 35], 4, 'xywh() stroke-box: top stroke (100,35) must be blue');
        CheckColor(clGreen32, bmp.Pixel[100, 70], 4, 'xywh() stroke-box: upper fill (100,70) must be green');
        CheckColor(clWhite32, bmp.Pixel[100, 120], 4, 'xywh() stroke-box: lower half (100,120) must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 3. view-box: viewBox [0..200, 0..200], xywh(25% 25% 50% 50%) view-box -> [50..150, 50..150]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="0" y="0" width="200" height="200" fill="green" clip-path="xywh(25% 25% 50% 50%) view-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clGreen32, bmp.Pixel[100, 100], 4, 'xywh() view-box: center must be green');
        CheckColor(clWhite32, bmp.Pixel[40, 100], 4, 'xywh() view-box: (40,100) outside must be clipped');
        CheckColor(clWhite32, bmp.Pixel[160, 100], 4, 'xywh() view-box: (160,100) outside must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathXywhRoundedAndEdgeCases;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         // Top-left quadrant [0..100, 0..100]: xywh(10px 10px 80px 80px round 25px)
         '  <rect x="0" y="0" width="100" height="100" fill="red" clip-path="xywh(10px 10px 80px 80px round 25px)"/>' +
         // Top-right quadrant [100..200, 0..100]: zero width must clip everything out
         '  <rect x="100" y="0" width="100" height="100" fill="blue" clip-path="xywh(10px 10px 0 80px)"/>' +
         // Bottom-left quadrant [0..100, 100..200]: group with xywh(20px 10px 60px 80px) -> [20..80, 110..190]
         '  <g clip-path="xywh(20px 10px 60px 80px)">' +
         '    <rect x="0" y="100" width="100" height="100" fill="green"/>' +
         '  </g>' +
         // Bottom-right quadrant: transformed rect translate(100,100) with negative x/y offset
         // xywh(-10px -10px 60px 60px) -> local [-10..50, -10..50] -> world [90..150, 90..150]
         '  <rect transform="translate(100, 100)" x="0" y="0" width="100" height="100" fill="yellow" clip-path="xywh(-10px -10px 60px 60px)"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Top-left: xywh(10px 10px 80px 80px round 25px)
        CheckColor(clRed32, bmp.Pixel[50, 50], 4, 'rounded xywh: center must be red');
        CheckColor(clWhite32, bmp.Pixel[5, 50], 4, 'rounded xywh: outside x=10 must be clipped');
        CheckColor(clWhite32, bmp.Pixel[13, 13], 4, 'rounded xywh: rounded TL corner (13,13) must be clipped');

        // Top-right: zero width clips everything
        CheckColor(clWhite32, bmp.Pixel[150, 50], 4, 'zero-width xywh: must clip entire rect');

        // Bottom-left: group xywh(20px 10px 60px 80px) -> [20..80, 110..190]
        CheckColor(clGreen32, bmp.Pixel[50, 150], 4, 'group xywh: center must be green');
        CheckColor(clWhite32, bmp.Pixel[10, 150], 4, 'group xywh: left of x=20 must be clipped');
        CheckColor(clWhite32, bmp.Pixel[50, 105], 4, 'group xywh: above y=110 must be clipped');

        // Bottom-right: transformed xywh(-10px -10px 60px 60px) -> world [100..150, 100..150] inside rect
        CheckColor(clYellow32, bmp.Pixel[125, 125], 4, 'transformed xywh: (125,125) inside must be yellow');
        CheckColor(clWhite32, bmp.Pixel[170, 170], 4, 'transformed xywh: (170,170) outside must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathGeometryBoxStandalone;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // 1. fill-box clips the outer half of a stroke extending beyond the fill bounding box
  //    Rect [40..160, 40..160] with stroke-width=20 -> stroke spans [30..170, 30..170], fill-box is [40..160, 40..160]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="40" y="40" width="120" height="120" fill="green" stroke="blue" stroke-width="20" clip-path="fill-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Center is green; inner half of stroke (45,100) is blue; outer half of stroke (35,100) is clipped to white
        CheckColor(clGreen32, bmp.Pixel[100, 100], 4, 'fill-box: center must be green');
        CheckColor(clBlue32, bmp.Pixel[45, 100], 4, 'fill-box: inner stroke at (45,100) must be blue');
        CheckColor(clWhite32, bmp.Pixel[35, 100], 4, 'fill-box: outer stroke at (35,100) must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 2. stroke-box preserves the full stroke [30..170, 30..170]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="40" y="40" width="120" height="120" fill="green" stroke="blue" stroke-width="20" clip-path="stroke-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clGreen32, bmp.Pixel[100, 100], 4, 'stroke-box: center must be green');
        CheckColor(clBlue32, bmp.Pixel[35, 100], 4, 'stroke-box: outer stroke at (35,100) must remain blue');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 3. view-box on a translated element clips to the element's local viewBox [0..200, 0..200] transformed by translate(50, 50)
  //    i.e., local rect [-40..100, -40..100] clipped to local [0..200, 0..200] -> local [0..100, 0..100] -> world [50..150, 50..150]
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect transform="translate(50, 50)" x="-40" y="-40" width="140" height="140" fill="red" clip-path="view-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clRed32, bmp.Pixel[100, 100], 4, 'view-box: (100,100) inside transformed view-box must be red');
        CheckColor(clWhite32, bmp.Pixel[30, 30], 4, 'view-box: (30,30) outside transformed view-box must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathPolygonBasicAndGeometryBox;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // 1. Default fill-box: diamond polygon on [20..180, 20..180] -> vertices (100,20), (180,100), (100,180), (20,100)
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="20" y="20" width="160" height="160" fill="green" clip-path="polygon(50% 0%, 100% 50%, 50% 100%, 0% 50%)"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clGreen32, bmp.Pixel[100, 100], 4, 'polygon(): center must be green');
        CheckColor(clGreen32, bmp.Pixel[100, 35], 4, 'polygon(): near top vertex (100,35) must be green');
        CheckColor(clWhite32, bmp.Pixel[35, 35], 4, 'polygon(): TL corner (35,35) outside diamond must be clipped');
        CheckColor(clWhite32, bmp.Pixel[165, 165], 4, 'polygon(): BR corner (165,165) outside diamond must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 2. stroke-box: rect [40..160, 40..160] stroke-width=20 -> stroke-box [30..170, 30..170]
  //    Upper-left triangle: (0 0, 100% 0, 0 100%)
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="40" y="40" width="120" height="120" fill="green" stroke="blue" stroke-width="20" clip-path="polygon(0 0, 100% 0, 0 100%) stroke-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clBlue32, bmp.Pixel[35, 35], 4, 'polygon() stroke-box: TL stroke (35,35) must be blue');
        CheckColor(clGreen32, bmp.Pixel[70, 70], 4, 'polygon() stroke-box: upper-left fill (70,70) must be green');
        CheckColor(clWhite32, bmp.Pixel[130, 130], 4, 'polygon() stroke-box: lower-right (130,130) must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 3. view-box: viewBox [0..200, 0..200], triangle (100px 0, 200px 200px, 0 200px)
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="0" y="0" width="200" height="200" fill="green" clip-path="polygon(100px 0, 200px 200px, 0 200px) view-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clGreen32, bmp.Pixel[100, 150], 4, 'polygon() view-box: (100,150) inside triangle must be green');
        CheckColor(clWhite32, bmp.Pixel[20, 20], 4, 'polygon() view-box: (20,20) outside triangle must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathPolygonFillRuleAndEdgeCases;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // 5-pointed self-intersecting star coordinates (in %)
  // Center (50%, 50%) is inside under nonzero and outside (hollow) under evenodd
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         // Top-left [0..100, 0..100]: nonzero star -> center (50,50) is red
         '  <rect x="0" y="0" width="100" height="100" fill="red" clip-path="polygon(nonzero, 50% 5%, 20% 95%, 95% 38%, 5% 38%, 80% 95%)"/>' +
         // Top-right [100..200, 0..100]: evenodd star -> center (150,50) is clipped (white), top arm (150,25) is blue
         '  <rect x="100" y="0" width="100" height="100" fill="blue" clip-path="polygon(evenodd, 50% 5%, 20% 95%, 95% 38%, 5% 38%, 80% 95%)"/>' +
         // Bottom-left [0..100, 100..200]: degenerate 2-vertex polygon clips completely
         '  <rect x="0" y="100" width="100" height="100" fill="green" clip-path="polygon(0 0, 100% 100%)"/>' +
         // Bottom-right: transformed rect translate(100,100) with group polygon clip
         '  <g transform="translate(100, 100)" clip-path="polygon(0 0, 100% 0, 100% 100%)">' +
         '    <rect x="0" y="0" width="100" height="100" fill="yellow"/>' +
         '  </g>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Top-left: nonzero star center (50,50) must be red
        CheckColor(clRed32, bmp.Pixel[50, 50], 4, 'polygon(nonzero): star center (50,50) must be red');

        // Top-right: evenodd star center (150,50) must be hollow (white), top point arm (150,25) must be blue
        CheckColor(clWhite32, bmp.Pixel[150, 50], 4, 'polygon(evenodd): star center (150,50) must be clipped');
        CheckColor(clBlue32, bmp.Pixel[150, 25], 4, 'polygon(evenodd): star top arm (150,25) must be blue');

        // Bottom-left: degenerate 2-vertex polygon clips completely
        CheckColor(clWhite32, bmp.Pixel[50, 150], 4, 'degenerate 2-vertex polygon: must clip entire rect');

        // Bottom-right: transformed upper-right triangle -> (175,125) yellow, (125,175) clipped
        CheckColor(clYellow32, bmp.Pixel[175, 125], 4, 'transformed group polygon: (175,125) inside must be yellow');
        CheckColor(clWhite32, bmp.Pixel[125, 175], 4, 'transformed group polygon: (125,175) outside must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathPathBasicAndGeometryBox;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  // 1. Default fill-box: rect [20..180, 20..180] -> RefBox origin is (20,20)
  //    Diamond path M 80 0 L 160 80 L 80 160 L 0 80 Z -> world vertices (100,20), (180,100), (100,180), (20,100)
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="20" y="20" width="160" height="160" fill="green" clip-path="path(''M 80 0 L 160 80 L 80 160 L 0 80 Z'')"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clGreen32, bmp.Pixel[100, 100], 4, 'path(): center must be green');
        CheckColor(clGreen32, bmp.Pixel[100, 35], 4, 'path(): near top vertex (100,35) must be green');
        CheckColor(clWhite32, bmp.Pixel[35, 35], 4, 'path(): TL corner (35,35) outside diamond must be clipped');
        CheckColor(clWhite32, bmp.Pixel[165, 165], 4, 'path(): BR corner (165,165) outside diamond must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 2. stroke-box: rect [40..160, 40..160] stroke-width=20 -> stroke-box [30..170, 30..170] (origin 30,30)
  //    Upper-left triangle M 0 0 L 140 0 L 0 140 Z
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="40" y="40" width="120" height="120" fill="green" stroke="blue" stroke-width="20" clip-path="path(''M 0 0 L 140 0 L 0 140 Z'') stroke-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clBlue32, bmp.Pixel[35, 35], 4, 'path() stroke-box: TL stroke (35,35) must be blue');
        CheckColor(clGreen32, bmp.Pixel[70, 70], 4, 'path() stroke-box: upper-left fill (70,70) must be green');
        CheckColor(clWhite32, bmp.Pixel[130, 130], 4, 'path() stroke-box: lower-right (130,130) must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;

  // 3. view-box: viewBox [0..200, 0..200] (origin 0,0), rect [20..180, 20..180], triangle M 100 0 L 200 200 L 0 200 Z
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <rect x="20" y="20" width="160" height="160" fill="green" clip-path="path(''M 100 0 L 200 200 L 0 200 Z'') view-box"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        CheckColor(clGreen32, bmp.Pixel[100, 150], 4, 'path() view-box: (100,150) inside triangle must be green');
        CheckColor(clWhite32, bmp.Pixel[30, 30], 4, 'path() view-box: (30,30) outside triangle must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathPathFillRuleCurvesAndEdgeCases;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  bmp: TBitmap32;
  renderer: TSvgRenderer;
begin
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         // Top-left [0..100, 0..100]: two concentric CW squares with nonzero -> center (50,50) is filled (red)
         '  <rect x="0" y="0" width="100" height="100" fill="red" clip-path="path(nonzero, ''M 10 10 H 90 V 90 H 10 Z M 30 30 H 70 V 70 H 30 Z'')"/>' +
         // Top-right [100..200, 0..100]: same concentric CW squares with evenodd -> center (150,50) is hollow (white), ring (120,50) is blue
         '  <rect x="100" y="0" width="100" height="100" fill="blue" clip-path="path(evenodd, ''M 10 10 H 90 V 90 H 10 Z M 30 30 H 70 V 70 H 30 Z'')"/>' +
         // Bottom-left [0..100, 100..200]: empty path("") clips completely
         '  <rect x="0" y="100" width="100" height="100" fill="green" clip-path="path('''')"/>' +
         // Bottom-right: transformed rect translate(100,100) with circular arc path (r=40 centered at (50,50) -> world (150,150))
         '  <rect transform="translate(100, 100)" x="0" y="0" width="100" height="100" fill="yellow" clip-path="path(''M 10 50 A 40 40 0 1 0 90 50 A 40 40 0 1 0 10 50 Z'')"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode);
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Top-left: nonzero concentric CW squares -> center (50,50) is red
        CheckColor(clRed32, bmp.Pixel[50, 50], 4, 'path(nonzero): inner square center (50,50) must be red');

        // Top-right: evenodd concentric CW squares -> center (150,50) is clipped (white), ring (120,50) is blue
        CheckColor(clWhite32, bmp.Pixel[150, 50], 4, 'path(evenodd): inner square hole (150,50) must be clipped');
        CheckColor(clBlue32, bmp.Pixel[120, 50], 4, 'path(evenodd): outer ring (120,50) must be blue');

        // Bottom-left: empty path("") clips completely
        CheckColor(clWhite32, bmp.Pixel[50, 150], 4, 'empty path(): must clip entire rect');

        // Bottom-right: transformed circular arc path centered at (150,150), r=40
        CheckColor(clYellow32, bmp.Pixel[150, 150], 4, 'transformed arc path: center (150,150) must be yellow');
        CheckColor(clWhite32, bmp.Pixel[115, 115], 4, 'transformed arc path: corner (115,115) outside r=40 must be clipped');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathOnTransformedText;
var
  xmlClipped, xmlUnclipped: UTF8String;
  docNode: TSvgDocumentNode;
  bmpClipped, bmpUnclipped: TBitmap32;
  renderer: TSvgRenderer;
  x, y, ClippedCount, UnclippedCount, LeadingClippedCount, TrailingClippedCount: Integer;
begin
  // Verify that clip-path (with clipPathUnits="objectBoundingBox") is applied
  // to transformed <text> elements using typographic character-cell bounding boxes
  // (ascent/descent, avoiding vertical over-clipping so ~53% of ink remains).
  xmlClipped :=
    '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
    '  <clipPath id="clip1" clipPathUnits="objectBoundingBox">' +
    '    <rect x="0.2" y="0.2" width="0.6" height="0.6" rx="0.1" ry="0.1"/>' +
    '  </clipPath>' +
    '  <text fill="green" clip-path="url(#clip1)"' +
    '        font-size="80" transform="translate(20 60) rotate(45)">Text</text>' +
    '</svg>';

  xmlUnclipped :=
    '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
    '  <text fill="green"' +
    '        font-size="80" transform="translate(20 60) rotate(45)">Text</text>' +
    '</svg>';

  bmpClipped := TBitmap32.Create;
  bmpUnclipped := TBitmap32.Create;
  try
    bmpClipped.SetSize(200, 200);
    bmpClipped.Clear(clWhite32);
    bmpUnclipped.SetSize(200, 200);
    bmpUnclipped.Clear(clWhite32);

    renderer := TSvgRenderer.Create;
    try
      docNode := ParseSvgXml(xmlClipped);
      CheckNotNull(docNode);
      try
        docNode.Resolve;
        renderer.RenderDocument(bmpClipped, docNode);
      finally
        docNode.Free;
      end;

      docNode := ParseSvgXml(xmlUnclipped);
      CheckNotNull(docNode);
      try
        docNode.Resolve;
        renderer.RenderDocument(bmpUnclipped, docNode);
      finally
        docNode.Free;
      end;
    finally
      renderer.Free;
    end;

    ClippedCount := 0;
    UnclippedCount := 0;
    LeadingClippedCount := 0;
    TrailingClippedCount := 0;
    for y := 0 to 199 do
      for x := 0 to 199 do
      begin
        if bmpUnclipped.Pixel[x, y] <> clWhite32 then
          Inc(UnclippedCount);
        if bmpClipped.Pixel[x, y] <> clWhite32 then
        begin
          Inc(ClippedCount);
          // Leading 'T' region (top-left of rotated text) and trailing 't' region (bottom-right)
          if (y < 55) then
            Inc(LeadingClippedCount);
          if (x > 140) and (y > 140) then
            Inc(TrailingClippedCount);
        end;
      end;

    Check(UnclippedCount > 500, Format('Unclipped text should render visible pixels (found %d)', [UnclippedCount]));
    Check(ClippedCount > 100, Format('Clipped text should still render middle glyphs (found %d)', [ClippedCount]));
    Check(ClippedCount < (UnclippedCount * 2) div 3,
      Format('Clipped text (%d px) should have significantly fewer pixels than unclipped (%d px)', [ClippedCount, UnclippedCount]));
    CheckEquals(0, LeadingClippedCount,
      Format('Leading text region (y < 55) should be completely clipped out (found %d px)', [LeadingClippedCount]));
    CheckEquals(0, TrailingClippedCount,
      Format('Trailing text region (x > 140, y > 140) should be completely clipped out (found %d px)', [TrailingClippedCount]));
  finally
    bmpUnclipped.Free;
    bmpClipped.Free;
  end;
end;

procedure TTestSvgRenderer.TestClipPathWithStyledTextChild;
var
  xmlPlain, xmlStyled: UTF8String;
  docNode: TSvgDocumentNode;
  bmpPlain, bmpStyled: TBitmap32;
  renderer: TSvgRenderer;
  x, y, PlainGreenCount, StyledGreenCount, DiffCount: Integer;
begin
  // Per W3C SVG 1.1 §14.3.5, presentation properties (stroke, stroke-width,
  // fill="none", opacity) on <text> children inside <clipPath> must be ignored;
  // only raw glyph fill geometry at 100% alpha defines the clip region.
  xmlPlain :=
    '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
    '  <clipPath id="clip1">' +
    '    <text x="30" y="110" font-size="30"><tspan>Some Text</tspan></text>' +
    '  </clipPath>' +
    '  <rect x="0" y="0" width="200" height="200" fill="green" clip-path="url(#clip1)"/>' +
    '</svg>';

  xmlStyled :=
    '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
    '  <clipPath id="clip1">' +
    '    <text x="30" y="110" font-size="30" fill="none" opacity="0.2" stroke="black" stroke-width="20">' +
    '      <tspan>Some Text</tspan>' +
    '    </text>' +
    '  </clipPath>' +
    '  <rect x="0" y="0" width="200" height="200" fill="green" clip-path="url(#clip1)"/>' +
    '</svg>';

  bmpPlain := TBitmap32.Create;
  bmpStyled := TBitmap32.Create;
  try
    bmpPlain.SetSize(200, 200);
    bmpPlain.Clear(clWhite32);
    bmpStyled.SetSize(200, 200);
    bmpStyled.Clear(clWhite32);

    renderer := TSvgRenderer.Create;
    try
      docNode := ParseSvgXml(xmlPlain);
      CheckNotNull(docNode);
      try
        docNode.Resolve;
        renderer.RenderDocument(bmpPlain, docNode);
      finally
        docNode.Free;
      end;

      docNode := ParseSvgXml(xmlStyled);
      CheckNotNull(docNode);
      try
        docNode.Resolve;
        renderer.RenderDocument(bmpStyled, docNode);
      finally
        docNode.Free;
      end;
    finally
      renderer.Free;
    end;

    PlainGreenCount := 0;
    StyledGreenCount := 0;
    DiffCount := 0;
    for y := 0 to 199 do
      for x := 0 to 199 do
      begin
        if bmpPlain.Pixel[x, y] <> clWhite32 then
          Inc(PlainGreenCount);
        if bmpStyled.Pixel[x, y] <> clWhite32 then
          Inc(StyledGreenCount);
        if bmpPlain.Pixel[x, y] <> bmpStyled.Pixel[x, y] then
          Inc(DiffCount);
      end;

    Check(PlainGreenCount > 100, Format('Plain text clipPath should render visible clipped pixels (found %d)', [PlainGreenCount]));
    CheckEquals(PlainGreenCount, StyledGreenCount,
      Format('Styled text clipPath (%d px) must match plain text clipPath (%d px)', [StyledGreenCount, PlainGreenCount]));
    CheckEquals(0, DiffCount,
      Format('Styled text inside <clipPath> must produce identical clip mask to plain text (%d differing pixels)', [DiffCount]));
  finally
    bmpStyled.Free;
    bmpPlain.Free;
  end;
end;

procedure TTestSvgRenderer.TestMaskType;

  function RenderAndSample(const AMaskAttr: UTF8String; AX, AY: Integer): TColor32;
  var
    xml: UTF8String;
    docNode: TSvgDocumentNode;
    renderer: TSvgRenderer;
    bmp: TBitmap32;
  begin
    xml :=
      '<svg width="100" height="100" xmlns="http://www.w3.org/2000/svg">' +
      '  <mask id="m1" ' + AMaskAttr + '>' +
      '    <rect x="0" y="0" width="50" height="100" fill="white" fill-opacity="0"/>' +
      '    <rect x="50" y="0" width="50" height="100" fill="black" fill-opacity="1"/>' +
      '  </mask>' +
      '  <rect x="0" y="0" width="100" height="100" fill="green" mask="url(#m1)"/>' +
      '</svg>';

    bmp := TBitmap32.Create;
    try
      bmp.SetSize(100, 100);
      bmp.Clear(clWhite32);

      docNode := ParseSvgXml(xml);
      CheckNotNull(docNode);
      try
        docNode.Resolve;
        renderer := TSvgRenderer.Create;
        try
          renderer.RenderDocument(bmp, docNode);
        finally
          renderer.Free;
        end;
      finally
        docNode.Free;
      end;

      Result := bmp.Pixel[AX, AY];
    finally
      bmp.Free;
    end;
  end;

var
  pLeft, pRight: TColor32;
begin
  // mask-type="alpha": left half (alpha=0) is masked out (white), right half (black, alpha=1) reveals green
  pLeft := RenderAndSample('mask-type="alpha"', 25, 50);
  pRight := RenderAndSample('mask-type="alpha"', 75, 50);
  CheckEquals(clWhite32, pLeft, 'mask-type="alpha": alpha=0 region must be masked out');
  CheckEquals(clGreen32, pRight, 'mask-type="alpha": opaque black region must reveal target');

  // CSS style="mask-type: alpha": same behavior as attribute
  pLeft := RenderAndSample('style="mask-type: alpha"', 25, 50);
  pRight := RenderAndSample('style="mask-type: alpha"', 75, 50);
  CheckEquals(clWhite32, pLeft, 'style="mask-type: alpha": alpha=0 region must be masked out');
  CheckEquals(clGreen32, pRight, 'style="mask-type: alpha": opaque black region must reveal target');

  // mask-type="luminance": opaque black has luminance 0, so both halves are masked out
  pLeft := RenderAndSample('mask-type="luminance"', 25, 50);
  pRight := RenderAndSample('mask-type="luminance"', 75, 50);
  CheckEquals(clWhite32, pLeft, 'mask-type="luminance": alpha=0 region must be masked out');
  CheckEquals(clWhite32, pRight, 'mask-type="luminance": opaque black region must be masked out');

  // mask-type="invalid": ignored, falls back to default luminance
  pRight := RenderAndSample('mask-type="invalid"', 75, 50);
  CheckEquals(clWhite32, pRight, 'mask-type="invalid": must fall back to luminance');
end;

procedure TTestSvgRenderer.TestMaskOnSelf;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  pInside, pOutside: TColor32;
begin
  // mask2 (white 20..180) is masked by mask1 (white 40..160), so only 40..160 should be green
  xml :=
    '<svg width="200" height="200" xmlns="http://www.w3.org/2000/svg">' +
    '  <mask id="mask1">' +
    '    <rect x="40" y="40" width="120" height="120" fill="white"/>' +
    '  </mask>' +
    '  <mask id="mask2" mask="url(#mask1)" maskUnits="userSpaceOnUse">' +
    '    <rect x="20" y="20" width="160" height="160" fill="white"/>' +
    '  </mask>' +
    '  <rect x="20" y="20" width="160" height="160" fill="green" mask="url(#mask2)"/>' +
    '</svg>';

  bmp := TBitmap32.Create;
  try
    bmp.SetSize(200, 200);
    bmp.Clear(clWhite32);

    docNode := ParseSvgXml(xml);
    CheckNotNull(docNode);
    try
      docNode.Resolve;
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    pInside := bmp.Pixel[100, 100];
    pOutside := bmp.Pixel[30, 100];
    CheckEquals(clGreen32, pInside, 'Center inside both mask1 and mask2 must be green');
    CheckEquals(clWhite32, pOutside, 'Region inside mask2 but outside mask1 must be masked out');
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestFillAndStrokeInherit;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
begin
  // 1. fill="inherit" inherits green from parent <g>
  // 2. style="fill: inherit" overrides fill="red" back to parent <g>'s green
  // 3. stroke="inherit" inherits blue from parent <g>
  xml :=
    '<svg width="150" height="50" xmlns="http://www.w3.org/2000/svg">' +
    '  <g fill="green" stroke="blue" stroke-width="10">' +
    '    <rect x="5" y="5" width="40" height="40" fill="inherit" stroke="none"/>' +
    '    <rect x="55" y="5" width="40" height="40" fill="red" style="fill: inherit" stroke="none"/>' +
    '    <rect x="105" y="5" width="40" height="40" fill="none" stroke="inherit"/>' +
    '  </g>' +
    '</svg>';

  bmp := TBitmap32.Create;
  try
    bmp.SetSize(150, 50);
    bmp.Clear(clWhite32);

    docNode := ParseSvgXml(xml);
    CheckNotNull(docNode);
    try
      docNode.Resolve;
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;

    CheckEquals(clGreen32, bmp.Pixel[25, 25], 'fill="inherit" must inherit parent green fill');
    CheckEquals(clGreen32, bmp.Pixel[75, 25], 'style="fill: inherit" must override fill="red" with parent green fill');
    CheckEquals(clBlue32, bmp.Pixel[105, 25], 'stroke="inherit" must inherit parent blue stroke');
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestMarkerDefaultClipAndOverflow;

  procedure RenderMarkerXml(const AOverflowAttr: UTF8String; ABmp: TBitmap32);
  var
    xml: UTF8String;
    docNode: TSvgDocumentNode;
    renderer: TSvgRenderer;
  begin
    xml :=
      '<svg width="100" height="100" xmlns="http://www.w3.org/2000/svg">' +
      '  <marker id="m1" refX="10" refY="10" markerWidth="20" markerHeight="20" ' + AOverflowAttr + '>' +
      '    <rect x="-40" y="-40" width="100" height="100" fill="blue"/>' +
      '  </marker>' +
      '  <path d="M 50 50 L 50 50" marker-start="url(#m1)"/>' +
      '</svg>';

    ABmp.SetSize(100, 100);
    ABmp.Clear(clWhite32);

    docNode := ParseSvgXml(xml);
    CheckNotNull(docNode);
    try
      docNode.Resolve;
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(ABmp, docNode);
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  end;

var
  bmp: TBitmap32;
begin
  bmp := TBitmap32.Create;
  try
    // Default (overflow=hidden): clipped to 20x20 around (50,50) -> [40..60]
    RenderMarkerXml('', bmp);
    CheckEquals(clBlue32, bmp.Pixel[50, 50], 'Default marker: inside viewport must be blue');
    CheckEquals(clWhite32, bmp.Pixel[20, 20], 'Default marker: outside viewport must be clipped');

    // overflow="scroll": also clipped
    RenderMarkerXml('overflow="scroll"', bmp);
    CheckEquals(clBlue32, bmp.Pixel[50, 50], 'overflow="scroll": inside viewport must be blue');
    CheckEquals(clWhite32, bmp.Pixel[20, 20], 'overflow="scroll": outside viewport must be clipped');

    // overflow="visible": not clipped
    RenderMarkerXml('overflow="visible"', bmp);
    CheckEquals(clBlue32, bmp.Pixel[50, 50], 'overflow="visible": inside viewport must be blue');
    CheckEquals(clBlue32, bmp.Pixel[20, 20], 'overflow="visible": outside viewport must remain visible');
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestTextDecorationRendering;

  function CountColorInRect(ABmp: TBitmap32; ALeft, ATop, ARight, ABottom: Integer;
    ATargetColor: TColor32; ATolerance: Integer = 24): Integer;
  var
    x, y: Integer;
    c: TColor32;
  begin
    Result := 0;
    for y := Max(0, ATop) to Min(ABmp.Height - 1, ABottom) do
      for x := Max(0, ALeft) to Min(ABmp.Width - 1, ARight) do
      begin
        c := ABmp.Pixel[x, y];
        if (Abs(Integer(RedComponent(c)) - Integer(RedComponent(ATargetColor))) <= ATolerance) and
           (Abs(Integer(GreenComponent(c)) - Integer(GreenComponent(ATargetColor))) <= ATolerance) and
           (Abs(Integer(BlueComponent(c)) - Integer(BlueComponent(ATargetColor))) <= ATolerance) then
          Inc(Result);
      end;
  end;

  procedure RenderXml(const AXml: UTF8String; ABmp: TBitmap32);
  var
    docNode: TSvgDocumentNode;
    renderer: TSvgRenderer;
  begin
    docNode := ParseSvgXml(AXml);
    CheckNotNull(docNode);
    try
      docNode.Resolve;
      ABmp.SetSize(200, 200);
      ABmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(ABmp, docNode);
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  end;

var
  bmp: TBitmap32;
  RedCount, LimeCount, BlueCount: Integer;
begin
  bmp := TBitmap32.Create;
  try
    // 1. Style resolving: <g> outside <text> -> decoration uses <text>'s fill (lime),
    //    not <g>'s fill (red) and not <tspan>'s fill (blue).
    RenderXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="48">' +
      '  <g fill="#ff0000" text-decoration="underline">' +
      '    <text x="40" y="100" fill="#00ff00">' +
      '      <tspan fill="#0000ff">Text</tspan>' +
      '    </text>' +
      '  </g>' +
      '</svg>', bmp);
    LimeCount := CountColorInRect(bmp, 40, 101, 160, 118, clLime32);
    RedCount := CountColorInRect(bmp, 40, 101, 160, 118, clRed32);
    Check(LimeCount > 50, Format('Underline should be lime (from <text>), found %d pixels', [LimeCount]));
    CheckEquals(0, RedCount, 'Underline must not use <g> fill color');

    // 2. Paint order: line-through (red) from <text> must paint ON TOP of blue <tspan> glyphs.
    RenderXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="48">' +
      '  <text x="40" y="100" fill="#ff0000" text-decoration="line-through">' +
      '    <tspan fill="#0000ff">IIII</tspan>' +
      '  </text>' +
      '</svg>', bmp);
    RedCount := CountColorInRect(bmp, 40, 70, 150, 96, clRed32);
    BlueCount := CountColorInRect(bmp, 40, 55, 150, 102, clBlue32);
    Check(RedCount > 40, Format('Line-through should render red pixels over glyphs, found %d', [RedCount]));
    Check(BlueCount > 40, Format('Glyphs should render blue pixels, found %d', [BlueCount]));

    // 3. Nested accumulation: underline (g1) + overline (g2) + line-through (text)
    //    Use lime on <text> and blue on <tspan> so all three decorations are lime
    //    and clearly distinguishable from the blue glyphs regardless of font ascent.
    RenderXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="48">' +
      '  <g text-decoration="underline">' +
      '    <g text-decoration="overline">' +
      '      <text x="40" y="100" fill="#00ff00" text-decoration="line-through">' +
      '        <tspan fill="#0000ff">Text</tspan>' +
      '      </text>' +
      '    </g>' +
      '  </g>' +
      '</svg>', bmp);
    Check(CountColorInRect(bmp, 40, 101, 160, 118, clLime32) > 50, 'Nested underline must be rendered below baseline');
    Check(CountColorInRect(bmp, 40, 45, 160, 74, clLime32) > 50, 'Nested overline must be rendered near ascent');
    Check(CountColorInRect(bmp, 40, 75, 160, 96, clLime32) > 50, 'Nested line-through must be rendered across glyphs');

    // 4. Invalid comma-separated text-decoration must render no underline
    RenderXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="48">' +
      '  <text x="40" y="100" fill="#000000" text-decoration="underline,overline">Text</text>' +
      '</svg>', bmp);
    CheckEquals(0, CountColorInRect(bmp, 40, 102, 160, 118, clBlack32), 'Comma-separated text-decoration must not render underline');
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestShapedGlyphTextRendering;

  procedure MeasureInkBounds(const AXml: UTF8String; out MinX, MinY, MaxX, MaxY, InkCount: Integer);
  var
    docNode: TSvgDocumentNode;
    bmp: TBitmap32;
    renderer: TSvgRenderer;
    x, y: Integer;
  begin
    MinX := MaxInt;
    MinY := MaxInt;
    MaxX := -1;
    MaxY := -1;
    InkCount := 0;

    docNode := ParseSvgXml(AXml);
    CheckNotNull(docNode, 'docNode should not be nil');
    try
      docNode.Resolve;
      bmp := TBitmap32.Create;
      try
        bmp.SetSize(300, 160);
        bmp.Clear(clWhite32);
        renderer := TSvgRenderer.Create;
        try
          renderer.RenderDocument(bmp, docNode);
        finally
          renderer.Free;
        end;

        for y := 0 to bmp.Height - 1 do
          for x := 0 to bmp.Width - 1 do
            if bmp.Pixel[x, y] <> clWhite32 then
            begin
              Inc(InkCount);
              if x < MinX then MinX := x;
              if y < MinY then MinY := y;
              if x > MaxX then MaxX := x;
              if y > MaxY then MaxY := y;
            end;
      finally
        bmp.Free;
      end;
    finally
      docNode.Free;
    end;
  end;

var
  MinX1, MinY1, MaxX1, MaxY1, Count1: Integer;
  MinX2, MinY2, MaxX2, MaxY2, Count2: Integer;
  WidthKernOn, WidthKernOff: Integer;
  BaseWidth, MarkWidth: Integer;
  CombUTF8: UTF8String;
begin
  // 1. GPOS-only kerning in Segoe UI ("AVA"): auto kerning must be tighter than font-kerning:none
  MeasureInkBounds(
    '<svg viewBox="0 0 300 160" xmlns="http://www.w3.org/2000/svg" font-family="Segoe UI" font-size="64">' +
    '  <text x="20" y="110" fill="#000000">AVA</text>' +
    '</svg>', MinX1, MinY1, MaxX1, MaxY1, Count1);
  MeasureInkBounds(
    '<svg viewBox="0 0 300 160" xmlns="http://www.w3.org/2000/svg" font-family="Segoe UI" font-size="64">' +
    '  <text x="20" y="110" fill="#000000" style="font-kerning:none">AVA</text>' +
    '</svg>', MinX2, MinY2, MaxX2, MaxY2, Count2);
  WidthKernOn := MaxX1 - MinX1 + 1;
  WidthKernOff := MaxX2 - MinX2 + 1;
  CheckTrue(Count1 > 100, 'Segoe UI AVA should render visible ink');
  CheckTrue(WidthKernOn < WidthKernOff,
    Format('Segoe UI GPOS kerning should tighten AVA (kernOn=%d, kernOff=%d)', [WidthKernOn, WidthKernOff]));

  // 2. Cross-tspan GPOS boundary kerning in Segoe UI ("A" + "V")
  MeasureInkBounds(
    '<svg viewBox="0 0 300 160" xmlns="http://www.w3.org/2000/svg" font-family="Segoe UI" font-size="64">' +
    '  <text x="20" y="110" fill="#000000"><tspan>A</tspan><tspan>V</tspan></text>' +
    '</svg>', MinX1, MinY1, MaxX1, MaxY1, Count1);
  MeasureInkBounds(
    '<svg viewBox="0 0 300 160" xmlns="http://www.w3.org/2000/svg" font-family="Segoe UI" font-size="64">' +
    '  <text x="20" y="110" fill="#000000" style="font-kerning:none"><tspan>A</tspan><tspan>V</tspan></text>' +
    '</svg>', MinX2, MinY2, MaxX2, MaxY2, Count2);
  WidthKernOn := MaxX1 - MinX1 + 1;
  WidthKernOff := MaxX2 - MinX2 + 1;
  CheckTrue(WidthKernOn < WidthKernOff,
    Format('Cross-tspan GPOS boundary kerning should tighten <tspan>A</tspan><tspan>V</tspan> (kernOn=%d, kernOff=%d)', [WidthKernOn, WidthKernOff]));

  // 3. Combining diacritics ('q' + U+0308 + U+0304 in Segoe UI): marks stack vertically above 'q'
  //    without advancing horizontally as separate spacing characters.
  CombUTF8 := UTF8Encode('q' + #$0308 + #$0304);
  MeasureInkBounds(
    '<svg viewBox="0 0 300 160" xmlns="http://www.w3.org/2000/svg" font-family="Segoe UI" font-size="64">' +
    '  <text x="20" y="120" fill="#000000">q</text>' +
    '</svg>', MinX1, MinY1, MaxX1, MaxY1, Count1);
  MeasureInkBounds(
    '<svg viewBox="0 0 300 160" xmlns="http://www.w3.org/2000/svg" font-family="Segoe UI" font-size="64">' +
    '  <text x="20" y="120" fill="#000000">' + CombUTF8 + '</text>' +
    '</svg>', MinX2, MinY2, MaxX2, MaxY2, Count2);
  BaseWidth := MaxX1 - MinX1 + 1;
  MarkWidth := MaxX2 - MinX2 + 1;
  CheckTrue(Count2 > Count1, 'Combining marks should add ink above base glyph');
  CheckTrue(MinY2 < MinY1 - 4,
    Format('Stacked combining marks should extend above base glyph (baseTop=%d, markTop=%d)', [MinY1, MinY2]));
  CheckTrue(MarkWidth <= BaseWidth + 8,
    Format('Combining marks should attach over base glyph rather than advancing horizontally (baseW=%d, markW=%d)', [BaseWidth, MarkWidth]));

  // 4. Combining diacritics on <textPath> render cleanly as a single cluster
  MeasureInkBounds(
    '<svg viewBox="0 0 300 160" xmlns="http://www.w3.org/2000/svg" font-family="Segoe UI" font-size="48">' +
    '  <defs><path id="tp" d="M 20 110 L 280 110"/></defs>' +
    '  <text fill="#000000"><textPath href="#tp">' + CombUTF8 + '</textPath></text>' +
    '</svg>', MinX1, MinY1, MaxX1, MaxY1, Count1);
  CheckTrue(Count1 > 80, Format('Combining marks on <textPath> should render visible ink (found %d)', [Count1]));
end;

procedure TTestSvgRenderer.TestGroupNoFillZeroStrokeWidthNotCulled;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
begin
  // Issue 434: A parent <g> with fill="none" and stroke-width="0" (or near zero)
  // must not be culled, because child elements may override fill and stroke-width.
  xml := '<svg xmlns="http://www.w3.org/2000/svg" width="270" height="160" viewBox="0 0 270 160">' +
         '  <g fill="none" stroke-width="0">' +
         '    <rect x="10" y="20" width="50" height="50" fill="red" stroke-width="4" stroke="black"/>' +
         '    <rect x="10" y="80" width="50" height="50" fill="lime"/>' +
         '  </g>' +
         '  <g fill="none" stroke-width="0.05">' +
         '    <rect x="70" y="20" width="50" height="50" fill="yellow" stroke-width="4" stroke="black"/>' +
         '    <rect x="70" y="80" width="50" height="50" fill="cyan"/>' +
         '  </g>' +
         '  <g fill="none" stroke-width="0.1">' +
         '    <rect x="130" y="20" width="50" height="50" fill="fuchsia" stroke-width="4" stroke="black"/>' +
         '    <rect x="130" y="80" width="50" height="50" fill="green"/>' +
         '  </g>' +
         '  <g fill="blue" stroke-width="0">' +
         '    <rect x="190" y="20" width="50" height="50" fill="blue" stroke-width="4" stroke="black"/>' +
         '    <rect x="190" y="80" width="50" height="50" fill="gold"/>' +
         '  </g>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should parse');
  try
    docNode.Resolve;
    bmp := TBitmap32.Create;
    try
      bmp.SetSize(270, 160);
      bmp.Clear(clWhite32);

      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(bmp, docNode);

        // Column 1 (parent fill="none" stroke-width="0")
        CheckEquals(clRed32, bmp.Pixel[35, 45], 'Column 1 top rect should render red');
        CheckEquals(clLime32, bmp.Pixel[35, 105], 'Column 1 bottom rect should render lime');

        // Column 2 (parent fill="none" stroke-width="0.05")
        CheckEquals(clYellow32, bmp.Pixel[95, 45], 'Column 2 top rect should render yellow');
        CheckEquals(clAqua32, bmp.Pixel[95, 105], 'Column 2 bottom rect should render cyan');

        // Column 3 (parent fill="none" stroke-width="0.1")
        CheckEquals(clFuchsia32, bmp.Pixel[155, 45], 'Column 3 top rect should render fuchsia');
        CheckEquals(clGreen32, bmp.Pixel[155, 105], 'Column 3 bottom rect should render green');

        // Column 4 (parent fill="blue" stroke-width="0")
        CheckEquals(clBlue32, bmp.Pixel[215, 45], 'Column 4 top rect should render blue');
        CheckEquals(Color32($FF, $D7, $00), bmp.Pixel[215, 105], 'Column 4 bottom rect should render gold');
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestGroupWithNestedTspanNotCulledOnPan;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  bmp: TBitmap32;
  NonWhiteCount, x, y: Integer;
begin
  // A <g> containing a <text> with nested <tspan> elements must not be culled
  // when panning right/down (even when the origin (0,0) scrolls off-screen).
  xml := '<svg id="svg1" viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="48">' +
         '  <g id="g1" text-decoration="line-through">' +
         '    <text id="text1" x="50" y="100" fill="blue" stroke="yellow">' +
         '      <tspan id="tspan1" fill="green" text-decoration="underline">' +
         '        <tspan id="tspan2" fill="pink" stroke="brown">Te</tspan>' +
         '        <tspan id="tspan3" fill="pink" stroke="brown" text-decoration="underline">xt</tspan>' +
         '      </tspan>' +
         '    </text>' +
         '  </g>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should parse');
  try
    docNode.Resolve;

    // Verify CanCull propagates False from <text> to parent <g>
    CheckFalse(docNode.Children[0].CanCull, '<g> containing <text> must return CanCull = False');

    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 200);
      bmp.Clear(clWhite32);

      renderer := TSvgRenderer.Create;
      try
        // Pan right and down by 60px so (0, 0) is well outside the viewport,
        // while the text around (50..150, 60..110) is shifted to (-10..90, 0..50) inside the viewport.
        renderer.Transformation.Translate(-60, -60);
        renderer.RenderDocument(bmp, docNode);

        NonWhiteCount := 0;
        for y := 0 to bmp.Height - 1 do
          for x := 0 to bmp.Width - 1 do
            if bmp.Pixel[x, y] <> clWhite32 then
              Inc(NonWhiteCount);

        Check(NonWhiteCount > 100, Format('Text inside <g> must still render when panned right/down (rendered %d pixels)', [NonWhiteCount]));
      finally
        renderer.Free;
      end;
    finally
      bmp.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgRenderer.TestTextAnchorMultiTspanChunk;

  procedure RenderToBitmap(const AXml: UTF8String; ABmp: TBitmap32; AWidth, AHeight: Integer);
  var
    docNode: TSvgDocumentNode;
    renderer: TSvgRenderer;
  begin
    docNode := ParseSvgXml(AXml);
    CheckNotNull(docNode, 'docNode should not be nil');
    try
      docNode.Resolve;
      ABmp.SetSize(AWidth, AHeight);
      ABmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(ABmp, docNode);
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  end;

  procedure ScanColors(ABmp: TBitmap32; YStart, YEnd: Integer;
    out BlackCount, BlackMinX, BlackMaxX: Integer;
    out RedCount, RedMinX, RedMaxX: Integer);
  var
    x, y: Integer;
    C: TColor32;
    R, G, B: Byte;
  begin
    BlackCount := 0;
    BlackMinX := MaxInt;
    BlackMaxX := -1;
    RedCount := 0;
    RedMinX := MaxInt;
    RedMaxX := -1;

    for y := YStart to YEnd do
      for x := 0 to ABmp.Width - 1 do
      begin
        C := ABmp.Pixel[x, y];
        if C = clWhite32 then
          Continue;
        R := RedComponent(C);
        G := GreenComponent(C);
        B := BlueComponent(C);
        if (R > 180) and (G < 80) and (B < 80) then
        begin
          Inc(RedCount);
          if x < RedMinX then RedMinX := x;
          if x > RedMaxX then RedMaxX := x;
        end else
        if (R < 64) and (G < 64) and (B < 64) then
        begin
          Inc(BlackCount);
          if x < BlackMinX then BlackMinX := x;
          if x > BlackMaxX then BlackMaxX := x;
        end;
      end;
  end;

var
  bmp: TBitmap32;
  BlackCount, BlackMinX, BlackMaxX: Integer;
  RedCount, RedMinX, RedMaxX: Integer;
  BlackLeftOfRed, BlackRightOfRed: Boolean;
  x, y, OverallMaxX: Integer;
  C: TColor32;
  R, G, B: Byte;
begin
  bmp := TBitmap32.Create;
  try
    // 1. text-anchor="end" with <tspan> children: spans must lay out sequentially
    //    without overlapping, and the combined chunk must end at x = 240.
    RenderToBitmap(
      '<svg xmlns="http://www.w3.org/2000/svg" width="300" height="160" viewBox="0 0 300 160">' +
      '  <text x="240" y="100" font-family="Arial" font-size="24" text-anchor="end" fill="#000000">' +
      '    Hello <tspan fill="#ff0000">world</tspan>!' +
      '  </text>' +
      '</svg>', bmp, 300, 160);
    ScanColors(bmp, 0, bmp.Height - 1, BlackCount, BlackMinX, BlackMaxX, RedCount, RedMinX, RedMaxX);
    CheckTrue(RedCount > 20, Format('Case 1: red tspan ink expected (found %d)', [RedCount]));
    CheckTrue(BlackCount > 20, Format('Case 1: black text ink expected (found %d)', [BlackCount]));

    BlackLeftOfRed := False;
    BlackRightOfRed := False;
    for y := 0 to bmp.Height - 1 do
      for x := 0 to bmp.Width - 1 do
      begin
        C := bmp.Pixel[x, y];
        R := RedComponent(C);
        G := GreenComponent(C);
        B := BlueComponent(C);
        if (R < 64) and (G < 64) and (B < 64) then
        begin
          if x < RedMinX then BlackLeftOfRed := True;
          if x > RedMaxX then BlackRightOfRed := True;
        end;
      end;
    CheckTrue(BlackLeftOfRed, 'Case 1: black ink ("Hello ") should appear strictly left of red "world"');
    CheckTrue(BlackRightOfRed, 'Case 1: black ink ("!") should appear strictly right of red "world"');
    OverallMaxX := Max(BlackMaxX, RedMaxX);
    CheckTrue(Abs(OverallMaxX - 240) <= 6,
      Format('Case 1: combined chunk right edge should be near x=240 (got %d)', [OverallMaxX]));

    // 2. text-anchor="middle" split across <tspan>s (mirrors resvg inheritance-3.svg):
    //    black split text must completely cover red single-string reference centered at x = 150.
    RenderToBitmap(
      '<svg xmlns="http://www.w3.org/2000/svg" width="300" height="160" viewBox="0 0 300 160">' +
      '  <text x="150" y="100" font-family="Arial" font-size="48" text-anchor="middle" fill="#ff0000">Text</text>' +
      '  <text x="150" y="100" font-family="Arial" font-size="48" text-anchor="middle" fill="#000000">' +
      '    T<tspan>e</tspan><tspan>x</tspan><tspan>t</tspan>' +
      '  </text>' +
      '</svg>', bmp, 300, 160);
    ScanColors(bmp, 0, bmp.Height - 1, BlackCount, BlackMinX, BlackMaxX, RedCount, RedMinX, RedMaxX);
    CheckTrue(BlackCount > 200, Format('Case 2: black text ink expected (found %d)', [BlackCount]));
    CheckEquals(0, RedCount, Format('Case 2: split tspan text should fully cover red reference (leftover red=%d)', [RedCount]));
    CheckTrue(Abs(((BlackMinX + BlackMaxX) div 2) - 150) <= 6,
      Format('Case 2: black chunk should be centered near x=150 (min=%d, max=%d)', [BlackMinX, BlackMaxX]));

    // 3. text-anchor on a non-chunk <tspan> must be ignored (mirrors resvg on-the-first-tspan.svg)
    RenderToBitmap(
      '<svg xmlns="http://www.w3.org/2000/svg" width="300" height="160" viewBox="0 0 300 160">' +
      '  <text x="120" y="100" font-family="Arial" font-size="24" fill="#000000">' +
      '    <tspan text-anchor="end">Some</tspan> text' +
      '  </text>' +
      '</svg>', bmp, 300, 160);
    ScanColors(bmp, 0, bmp.Height - 1, BlackCount, BlackMinX, BlackMaxX, RedCount, RedMinX, RedMaxX);
    CheckTrue(BlackCount > 50, Format('Case 3: black text ink expected (found %d)', [BlackCount]));
    CheckTrue(BlackMinX >= 115,
      Format('Case 3: non-chunk tspan text-anchor="end" must be ignored; text should start >= 115 (got minX=%d)', [BlackMinX]));

    // 4. Multi-chunk with sibling continuation after a chunk-starting <tspan>
    RenderToBitmap(
      '<svg xmlns="http://www.w3.org/2000/svg" width="300" height="160" viewBox="0 0 300 160">' +
      '  <text x="240" y="50" font-family="Arial" font-size="24" text-anchor="end" fill="#000000">' +
      '    Top<tspan x="240" y="110" text-anchor="end" fill="#ff0000">Bot</tspan>tom' +
      '  </text>' +
      '</svg>', bmp, 300, 160);
    ScanColors(bmp, 80, bmp.Height - 1, BlackCount, BlackMinX, BlackMaxX, RedCount, RedMinX, RedMaxX);
    CheckTrue(RedCount > 20, Format('Case 4: red "Bot" ink expected on lower line (found %d)', [RedCount]));
    CheckTrue(BlackCount > 20, Format('Case 4: black "tom" ink expected on lower line (found %d)', [BlackCount]));
    CheckTrue(RedMaxX < BlackMinX,
      Format('Case 4: red "Bot" (maxX=%d) should sit strictly left of black "tom" (minX=%d)', [RedMaxX, BlackMinX]));
    CheckTrue(Abs(BlackMaxX - 240) <= 6,
      Format('Case 4: lower chunk right edge ("tom") should be near x=240 (got %d)', [BlackMaxX]));
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestTspanObjectBoundingBoxGradient;

  procedure RenderToBitmap(const AXml: UTF8String; ABmp: TBitmap32; AWidth, AHeight: Integer);
  var
    docNode: TSvgDocumentNode;
    renderer: TSvgRenderer;
  begin
    docNode := ParseSvgXml(AXml);
    CheckNotNull(docNode, 'docNode should not be nil');
    try
      docNode.Resolve;
      ABmp.SetSize(AWidth, AHeight);
      ABmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(ABmp, docNode);
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  end;

  procedure FindGreenSpan(ABmp: TBitmap32; out MinX, MaxX: Integer);
  var
    x, y: Integer;
    C: TColor32;
  begin
    MinX := MaxInt;
    MaxX := -1;
    for y := 0 to ABmp.Height - 1 do
      for x := 0 to ABmp.Width - 1 do
      begin
        C := ABmp.Pixel[x, y];
        if (C <> clWhite32) and (GreenComponent(C) > RedComponent(C)) then
        begin
          if x < MinX then MinX := x;
          if x > MaxX then MaxX := x;
        end;
      end;
  end;

  function FindDarkestGreenInColumns(ABmp: TBitmap32; XStart, XEnd: Integer): TColor32;
  var
    x, y: Integer;
    C: TColor32;
    BestR: Integer;
  begin
    Result := clWhite32;
    BestR := 256;
    for y := 0 to ABmp.Height - 1 do
      for x := XStart to XEnd do
      begin
        C := ABmp.Pixel[x, y];
        if (C <> clWhite32) and (GreenComponent(C) >= RedComponent(C)) then
        begin
          if RedComponent(C) < BestR then
          begin
            BestR := RedComponent(C);
            Result := C;
          end;
        end;
      end;
  end;

var
  bmpTspan, bmpFull, bmpA, bmpB: TBitmap32;
  MinX, MaxX, x, y, DiffPixels, GreenPixels, RedPixels, QuarterWidth: Integer;
  LeftCount, RightCount: Integer;
  LeftRSum, RightRSum: Int64;
  C, CRef, LeftColor, RightColor: TColor32;
begin
  bmpTspan := TBitmap32.Create;
  bmpFull := TBitmap32.Create;
  bmpA := TBitmap32.Create;
  bmpB := TBitmap32.Create;
  try
    // 1. <tspan> inherits enclosing <text> objectBoundingBox (tspan-bbox-1 case)
    RenderToBitmap(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="24">' +
      '  <linearGradient id="lg1">' +
      '    <stop offset="0" stop-color="white"/>' +
      '    <stop offset="1" stop-color="green"/>' +
      '  </linearGradient>' +
      '  <text x="20" y="100">Some <tspan fill="url(#lg1)">long</tspan> text</text>' +
      '</svg>', bmpTspan, 200, 200);

    RenderToBitmap(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="24">' +
      '  <linearGradient id="lg1">' +
      '    <stop offset="0" stop-color="white"/>' +
      '    <stop offset="1" stop-color="green"/>' +
      '  </linearGradient>' +
      '  <text x="20" y="100" fill="url(#lg1)">Some long text</text>' +
      '</svg>', bmpFull, 200, 200);

    FindGreenSpan(bmpTspan, MinX, MaxX);
    CheckTrue((MaxX > MinX) and (MinX < bmpTspan.Width),
      Format('Case 1: expected green-tinted tspan ink (minX=%d, maxX=%d)', [MinX, MaxX]));

    LeftColor := FindDarkestGreenInColumns(bmpTspan, MinX, Min(MaxX, MinX + 3));
    RightColor := FindDarkestGreenInColumns(bmpTspan, Max(MinX, MaxX - 3), MaxX);
    CheckTrue((GreenComponent(LeftColor) > RedComponent(LeftColor) + 15) and (RedComponent(LeftColor) < 220),
      Format('Case 1: leftmost "l" should be light-green, not white (got R=%d G=%d B=%d)',
        [RedComponent(LeftColor), GreenComponent(LeftColor), BlueComponent(LeftColor)]));
    CheckTrue(RedComponent(RightColor) > 15,
      Format('Case 1: rightmost "g" should be medium-green, not full green (got R=%d G=%d B=%d)',
        [RedComponent(RightColor), GreenComponent(RightColor), BlueComponent(RightColor)]));

    DiffPixels := 0;
    GreenPixels := 0;
    for y := 0 to bmpTspan.Height - 1 do
      for x := MinX to MaxX do
      begin
        C := bmpTspan.Pixel[x, y];
        if (C <> clWhite32) and (GreenComponent(C) > RedComponent(C)) then
        begin
          Inc(GreenPixels);
          CRef := bmpFull.Pixel[x, y];
          if (Abs(Integer(RedComponent(C)) - Integer(RedComponent(CRef))) > 4) or
             (Abs(Integer(GreenComponent(C)) - Integer(GreenComponent(CRef))) > 4) or
             (Abs(Integer(BlueComponent(C)) - Integer(BlueComponent(CRef))) > 4) then
            Inc(DiffPixels);
        end;
      end;
    CheckTrue(GreenPixels > 50, Format('Case 1: expected >50 green ink pixels (got %d)', [GreenPixels]));
    CheckEquals(0, DiffPixels,
      Format('Case 1: tspan gradient pixels should match full <text> gradient (diff=%d of %d)', [DiffPixels, GreenPixels]));

    // 2. Leading preserved spaces are included in <text> objectBoundingBox (tspan-bbox-2 case)
    RenderToBitmap(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="24">' +
      '  <linearGradient id="lg1">' +
      '    <stop offset="0" stop-color="red"/>' +
      '    <stop offset="0.5" stop-color="green"/>' +
      '  </linearGradient>' +
      '  <text x="20" y="100"><tspan fill="url(#lg1)" xml:space="preserve">         Text</tspan></text>' +
      '</svg>', bmpTspan, 200, 200);

    GreenPixels := 0;
    RedPixels := 0;
    for y := 0 to bmpTspan.Height - 1 do
      for x := 0 to bmpTspan.Width - 1 do
      begin
        C := bmpTspan.Pixel[x, y];
        if C = clWhite32 then
          Continue;
        if (GreenComponent(C) > RedComponent(C) + 30) and (GreenComponent(C) > BlueComponent(C) + 30) then
          Inc(GreenPixels)
        else
        if (RedComponent(C) > 180) and (GreenComponent(C) < 80) then
          Inc(RedPixels);
      end;
    CheckTrue(GreenPixels > 50, Format('Case 2: expected green ink after leading spaces (got %d)', [GreenPixels]));
    CheckEquals(0, RedPixels, Format('Case 2: leading spaces should push "Text" past red stop (red=%d)', [RedPixels]));

    // 3. Vertical gradient uses typographic ascent/descent regardless of hidden descender
    RenderToBitmap(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <linearGradient id="lg1" x1="0" y1="0" x2="0" y2="1">' +
      '    <stop offset="0" stop-color="red"/>' +
      '    <stop offset="1" stop-color="blue"/>' +
      '  </linearGradient>' +
      '  <text x="20" y="100" font-family="Arial" font-size="48" fill="url(#lg1)">Text</text>' +
      '</svg>', bmpA, 200, 200);

    RenderToBitmap(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <linearGradient id="lg1" x1="0" y1="0" x2="0" y2="1">' +
      '    <stop offset="0" stop-color="red"/>' +
      '    <stop offset="1" stop-color="blue"/>' +
      '  </linearGradient>' +
      '  <text x="20" y="100" font-family="Arial" font-size="48" fill="url(#lg1)">Text<tspan visibility="hidden">g</tspan></text>' +
      '</svg>', bmpB, 200, 200);

    DiffPixels := 0;
    for y := 0 to bmpA.Height - 1 do
      for x := 0 to bmpA.Width - 1 do
        if bmpA.Pixel[x, y] <> bmpB.Pixel[x, y] then
          Inc(DiffPixels);
    CheckEquals(0, DiffPixels,
      Format('Case 3: hidden descender must not change typographic vertical gradient bounds (diff=%d)', [DiffPixels]));

    // 4. Rotated glyphs share one <text> objectBoundingBox
    RenderToBitmap(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <linearGradient id="lg1">' +
      '    <stop offset="0" stop-color="white"/>' +
      '    <stop offset="1" stop-color="green"/>' +
      '  </linearGradient>' +
      '  <text x="30" y="100" font-family="Arial" font-size="48" rotate="15" fill="url(#lg1)">TTTT</text>' +
      '</svg>', bmpTspan, 200, 200);

    FindGreenSpan(bmpTspan, MinX, MaxX);
    CheckTrue(MaxX > MinX + 40, Format('Case 4: expected wide rotated text span (minX=%d, maxX=%d)', [MinX, MaxX]));
    QuarterWidth := (MaxX - MinX + 1) div 4;
    LeftRSum := 0;
    LeftCount := 0;
    RightRSum := 0;
    RightCount := 0;
    for y := 0 to bmpTspan.Height - 1 do
    begin
      for x := MinX to MinX + QuarterWidth do
      begin
        C := bmpTspan.Pixel[x, y];
        if (C <> clWhite32) and (GreenComponent(C) > RedComponent(C)) then
        begin
          Inc(LeftRSum, RedComponent(C));
          Inc(LeftCount);
        end;
      end;
      for x := MaxX - QuarterWidth to MaxX do
      begin
        C := bmpTspan.Pixel[x, y];
        if (C <> clWhite32) and (GreenComponent(C) > RedComponent(C)) then
        begin
          Inc(RightRSum, RedComponent(C));
          Inc(RightCount);
        end;
      end;
    end;
    CheckTrue((LeftCount > 20) and (RightCount > 20),
      Format('Case 4: expected ink in both left and right quarters (left=%d, right=%d)', [LeftCount, RightCount]));
    CheckTrue((LeftRSum / LeftCount) > (RightRSum / RightCount) + 40,
      Format('Case 4: gradient should span all rotated glyphs (left avg R=%.1f, right avg R=%.1f)',
        [LeftRSum / LeftCount, RightRSum / RightCount]));

    // 5. Offscreen <text opacity="0.5"> with <tspan fill="url(#lg1)">
    RenderToBitmap(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="24">' +
      '  <linearGradient id="lg1">' +
      '    <stop offset="0" stop-color="white"/>' +
      '    <stop offset="1" stop-color="green"/>' +
      '  </linearGradient>' +
      '  <text x="20" y="100" opacity="0.5">Some <tspan fill="url(#lg1)">long</tspan> text</text>' +
      '</svg>', bmpTspan, 200, 200);

    FindGreenSpan(bmpTspan, MinX, MaxX);
    CheckTrue((MaxX > MinX) and (MinX < bmpTspan.Width),
      Format('Case 5: expected green-tinted tspan ink with opacity (minX=%d, maxX=%d)', [MinX, MaxX]));
    LeftColor := FindDarkestGreenInColumns(bmpTspan, MinX, Min(MaxX, MinX + 3));
    CheckTrue((GreenComponent(LeftColor) > RedComponent(LeftColor) + 10) and (RedComponent(LeftColor) < 235),
      Format('Case 5: leftmost "l" with opacity="0.5" should still be tinted green (got R=%d G=%d B=%d)',
        [RedComponent(LeftColor), GreenComponent(LeftColor), BlueComponent(LeftColor)]));
  finally
    bmpB.Free;
    bmpA.Free;
    bmpFull.Free;
    bmpTspan.Free;
  end;
end;

procedure TTestSvgRenderer.TestStrokePaintServerUsesUnstrokedObjectBounds;

  procedure RenderToBitmap(const AXml: UTF8String; ABmp: TBitmap32; AWidth, AHeight: Integer);
  var
    docNode: TSvgDocumentNode;
    renderer: TSvgRenderer;
  begin
    docNode := ParseSvgXml(AXml);
    CheckNotNull(docNode, 'docNode should not be nil');
    try
      docNode.Resolve;
      ABmp.SetSize(AWidth, AHeight);
      ABmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(ABmp, docNode);
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  end;

var
  bmp: TBitmap32;
  x: Integer;
  C: TColor32;
begin
  bmp := TBitmap32.Create;
  try
    // 1. Linear gradient on a stroked <rect> must map [0..1] to the unstroked rect
    //    bounds (x=50..150), NOT the stroke-expanded bounds (x=30..170).
    //    With default spreadMethod="pad", the outer half of the left stroke (x=35..45)
    //    must clamp to pure red (stop 0) and the outer half of the right stroke
    //    (x=155..165) must clamp to pure green (stop 1).
    RenderToBitmap(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <linearGradient id="lg1">' +
      '    <stop offset="0" stop-color="red"/>' +
      '    <stop offset="1" stop-color="green"/>' +
      '  </linearGradient>' +
      '  <rect x="50" y="50" width="100" height="100" fill="none" stroke="url(#lg1)" stroke-width="40"/>' +
      '</svg>', bmp, 200, 200);

    for x := 35 to 45 do
    begin
      C := bmp.Pixel[x, 100];
      CheckTrue((RedComponent(C) >= 250) and (GreenComponent(C) <= 5) and (BlueComponent(C) <= 5),
        Format('Case 1: left outer stroke pixel at (%d,100) should clamp to red (got R=%d G=%d B=%d)',
          [x, RedComponent(C), GreenComponent(C), BlueComponent(C)]));
    end;

    for x := 155 to 165 do
    begin
      C := bmp.Pixel[x, 100];
      CheckTrue((RedComponent(C) <= 5) and (GreenComponent(C) >= 123) and (GreenComponent(C) <= 133) and (BlueComponent(C) <= 5),
        Format('Case 1: right outer stroke pixel at (%d,100) should clamp to green (got R=%d G=%d B=%d)',
          [x, RedComponent(C), GreenComponent(C), BlueComponent(C)]));
    end;

    // 2. Radial gradient on a stroked <rect> (mirrors painting/stroke/radial-gradient.svg).
    //    Unstroked bounds are (30,30)-(170,170), so center=(100,100) and r=1.0 -> radius=140.
    //    At (22,22), distance = sqrt(78^2 + 78^2) ~= 110.3 -> t ~= 0.788 -> gray ~= 54
    //    (old stroke-inflated bounds gave radius=160 -> gray ~= 79).
    //    At (100,30), distance = 70 -> t = 0.5 -> gray ~= 128.
    RenderToBitmap(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <radialGradient id="rg1" r="1">' +
      '    <stop offset="0" stop-color="white"/>' +
      '    <stop offset="1" stop-color="black"/>' +
      '  </radialGradient>' +
      '  <rect x="30" y="30" width="140" height="140" fill="none" stroke="url(#rg1)" stroke-width="20"/>' +
      '</svg>', bmp, 200, 200);

    C := bmp.Pixel[22, 22];
    CheckTrue((RedComponent(C) >= 44) and (RedComponent(C) <= 62),
      Format('Case 2: outer stroke corner (22,22) should use unstroked radius=140 (~54 gray, got R=%d G=%d B=%d)',
        [RedComponent(C), GreenComponent(C), BlueComponent(C)]));

    C := bmp.Pixel[100, 30];
    CheckTrue(Abs(Integer(RedComponent(C)) - 128) <= 8,
      Format('Case 2: top-center stroke (100,30) should be ~128 gray (got R=%d G=%d B=%d)',
        [RedComponent(C), GreenComponent(C), BlueComponent(C)]));
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestFilterObjectBoundingBoxOnText;

  procedure RenderToBitmap(const AXml: UTF8String; ABmp: TBitmap32; AWidth, AHeight: Integer);
  var
    docNode: TSvgDocumentNode;
    renderer: TSvgRenderer;
  begin
    docNode := ParseSvgXml(AXml);
    CheckNotNull(docNode, 'docNode should not be nil');
    try
      docNode.Resolve;
      ABmp.SetSize(AWidth, AHeight);
      ABmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(ABmp, docNode);
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  end;

  procedure ScanGreenAndRedBounds(ABmp: TBitmap32;
    out GreenCount, GreenMinX, GreenMaxX, GreenMinY, GreenMaxY: Integer;
    out RedCount, RedMinX, RedMaxX, RedMinY, RedMaxY: Integer);
  var
    x, y: Integer;
    C: TColor32;
  begin
    GreenCount := 0;
    GreenMinX := MaxInt; GreenMaxX := -1;
    GreenMinY := MaxInt; GreenMaxY := -1;
    RedCount := 0;
    RedMinX := MaxInt; RedMaxX := -1;
    RedMinY := MaxInt; RedMaxY := -1;

    for y := 0 to ABmp.Height - 1 do
      for x := 0 to ABmp.Width - 1 do
      begin
        C := ABmp.Pixel[x, y];
        if C = clWhite32 then
          Continue;
        if (GreenComponent(C) > RedComponent(C) + 30) and (GreenComponent(C) > BlueComponent(C) + 30) then
        begin
          Inc(GreenCount);
          if x < GreenMinX then GreenMinX := x;
          if x > GreenMaxX then GreenMaxX := x;
          if y < GreenMinY then GreenMinY := y;
          if y > GreenMaxY then GreenMaxY := y;
        end else
        if (RedComponent(C) > GreenComponent(C) + 30) and (RedComponent(C) > BlueComponent(C) + 30) then
        begin
          Inc(RedCount);
          if x < RedMinX then RedMinX := x;
          if x > RedMaxX then RedMaxX := x;
          if y < RedMinY then RedMinY := y;
          if y > RedMaxY then RedMaxY := y;
        end;
      end;
  end;

var
  bmp: TBitmap32;
  GreenCount, GreenMinX, GreenMaxX, GreenMinY, GreenMaxY: Integer;
  RedCount, RedMinX, RedMaxX, RedMinY, RedMaxY: Integer;
begin
  bmp := TBitmap32.Create;
  try
    // 1. Centered <text> filter region (mirrors text/text/filter-bbox.svg):
    //    The green feFlood rectangle must use the measured typographic <text>
    //    bounding box rather than the parser's heuristic width/height estimate.
    RenderToBitmap(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <filter id="filter1" x="0" y="0" width="1" height="1">' +
      '    <feFlood flood-color="green"/>' +
      '  </filter>' +
      '  <text x="100" y="100" font-family="Arial" font-size="64" text-anchor="middle" filter="url(#filter1)">Text</text>' +
      '  <text x="100" y="100" font-family="Arial" font-size="64" text-anchor="middle" fill="red">Text</text>' +
      '</svg>', bmp, 200, 200);

    ScanGreenAndRedBounds(bmp, GreenCount, GreenMinX, GreenMaxX, GreenMinY, GreenMaxY,
      RedCount, RedMinX, RedMaxX, RedMinY, RedMaxY);
    CheckTrue((GreenCount > 500) and (RedCount > 200),
      Format('Case 1: expected green flood and red text (green=%d, red=%d)', [GreenCount, RedCount]));
    CheckTrue(Abs(((GreenMinX + GreenMaxX) div 2) - 100) <= 3,
      Format('Case 1: filter bbox should be centered near x=100 (got %d..%d)', [GreenMinX, GreenMaxX]));
    CheckTrue((GreenMaxY > 103) and (GreenMinY <= RedMinY),
      Format('Case 1: filter bbox should cover full ascent and descent (greenY=%d..%d, redY=%d..%d)',
        [GreenMinY, GreenMaxY, RedMinY, RedMaxY]));
    CheckTrue((GreenMinX <= RedMinX) and (GreenMaxX >= RedMaxX),
      Format('Case 1: filter bbox should fully cover red text horizontally (greenX=%d..%d, redX=%d..%d)',
        [GreenMinX, GreenMaxX, RedMinX, RedMaxX]));
    CheckTrue((GreenMaxX - GreenMinX) - (RedMaxX - RedMinX) <= 16,
      Format('Case 1: filter bbox horizontal fit should be tight (greenW=%d, redW=%d)',
        [GreenMaxX - GreenMinX, RedMaxX - RedMinX]));

    // 2. Spaced <text letter-spacing="30"> (mirrors text/letter-spacing/filter-bbox.svg):
    //    Filter bbox must span all spaced glyphs and must NOT add trailing spacing after "t".
    RenderToBitmap(
      '<svg viewBox="0 0 240 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <filter id="filter1" x="0" y="0" width="1" height="1">' +
      '    <feFlood flood-color="green"/>' +
      '  </filter>' +
      '  <text x="20" y="100" font-family="Arial" font-size="32" letter-spacing="30" filter="url(#filter1)">Text</text>' +
      '  <text x="20" y="100" font-family="Arial" font-size="32" letter-spacing="30" fill="red">Text</text>' +
      '</svg>', bmp, 240, 200);

    ScanGreenAndRedBounds(bmp, GreenCount, GreenMinX, GreenMaxX, GreenMinY, GreenMaxY,
      RedCount, RedMinX, RedMaxX, RedMinY, RedMaxY);
    CheckTrue((GreenCount > 500) and (RedCount > 100),
      Format('Case 2: expected green flood and red spaced text (green=%d, red=%d)', [GreenCount, RedCount]));
    CheckTrue(Abs(GreenMinX - 20) <= 3,
      Format('Case 2: filter bbox should start near x=20 (got minX=%d)', [GreenMinX]));
    CheckTrue((GreenMinX <= RedMinX) and (GreenMaxX >= RedMaxX),
      Format('Case 2: filter bbox should cover all spaced glyphs (greenX=%d..%d, redX=%d..%d)',
        [GreenMinX, GreenMaxX, RedMinX, RedMaxX]));
    CheckTrue((GreenMaxX - GreenMinX) > 120,
      Format('Case 2: filter bbox width should reflect letter-spacing (got %d)', [GreenMaxX - GreenMinX]));
    CheckTrue((GreenMaxX - RedMaxX) <= 10,
      Format('Case 2: filter bbox must not include trailing letter-spacing after "t" (greenMaxX=%d, redMaxX=%d)',
        [GreenMaxX, RedMaxX]));

    // 3. Filter on a <g> wrapping spaced <text> must also use measured <text> bounds.
    RenderToBitmap(
      '<svg viewBox="0 0 240 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <filter id="filter1" x="0" y="0" width="1" height="1">' +
      '    <feFlood flood-color="green"/>' +
      '  </filter>' +
      '  <g filter="url(#filter1)">' +
      '    <text x="20" y="100" font-family="Arial" font-size="32" letter-spacing="30">Text</text>' +
      '  </g>' +
      '  <text x="20" y="100" font-family="Arial" font-size="32" letter-spacing="30" fill="red">Text</text>' +
      '</svg>', bmp, 240, 200);

    ScanGreenAndRedBounds(bmp, GreenCount, GreenMinX, GreenMaxX, GreenMinY, GreenMaxY,
      RedCount, RedMinX, RedMaxX, RedMinY, RedMaxY);
    CheckTrue((GreenCount > 500) and (RedCount > 100),
      Format('Case 3: expected green flood and red text inside <g> (green=%d, red=%d)', [GreenCount, RedCount]));
    CheckTrue((GreenMaxX >= RedMaxX) and ((GreenMaxX - RedMaxX) <= 10),
      Format('Case 3: <g> filter bbox should tightly fit spaced <text> (greenMaxX=%d, redMaxX=%d)',
        [GreenMaxX, RedMaxX]));
  finally
    bmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestTspanAndTextPathTransformIgnored;

  procedure RenderXml(const AXml: UTF8String; ABmp: TBitmap32; AWidth, AHeight: Integer);
  var
    docNode: TSvgDocumentNode;
    renderer: TSvgRenderer;
  begin
    docNode := ParseSvgXml(AXml);
    CheckNotNull(docNode, 'docNode should not be nil');
    try
      docNode.Resolve;
      ABmp.SetSize(AWidth, AHeight);
      ABmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(ABmp, docNode);
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  end;

  function CountNonWhitePixels(ABmp: TBitmap32): Integer;
  var
    i: Integer;
  begin
    Result := 0;
    for i := 0 to ABmp.Width * ABmp.Height - 1 do
      if ABmp.Bits[i] <> clWhite32 then
        Inc(Result);
  end;

  procedure CheckBitmapsEqual(Expected, Actual: TBitmap32; const Msg: string);
  var
    i, DiffCount: Integer;
  begin
    CheckEquals(Expected.Width, Actual.Width, Msg + ' (width mismatch)');
    CheckEquals(Expected.Height, Actual.Height, Msg + ' (height mismatch)');
    DiffCount := 0;
    for i := 0 to Expected.Width * Expected.Height - 1 do
      if Expected.Bits[i] <> Actual.Bits[i] then
        Inc(DiffCount);
    CheckEquals(0, DiffCount, Format('%s (%d differing pixels)', [Msg, DiffCount]));
  end;

var
  RefBmp, TestBmp: TBitmap32;
  docNode: TSvgDocumentNode;
  renderer: TSvgRenderer;
  tspanNode: TSvgNode;
  NonWhite: Integer;
begin
  RefBmp := TBitmap32.Create;
  TestBmp := TBitmap32.Create;
  try
    // 1. <tspan> transform must produce output identical to untransformed <tspan>
    RenderXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="64">' +
      '  <text x="33" y="100"><tspan>Text</tspan></text>' +
      '</svg>', RefBmp, 200, 200);
    NonWhite := CountNonWhitePixels(RefBmp);
    CheckTrue(NonWhite > 50, Format('Reference <tspan> should render visible pixels (found %d)', [NonWhite]));

    RenderXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="64">' +
      '  <text x="33" y="100"><tspan transform="skewX(30)">Text</tspan></text>' +
      '</svg>', TestBmp, 200, 200);
    CheckBitmapsEqual(RefBmp, TestBmp, '<tspan transform="skewX(30)"> should match untransformed <tspan>');

    RenderXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="64">' +
      '  <text x="33" y="100"><tspan style="transform: skewX(30)">Text</tspan></text>' +
      '</svg>', TestBmp, 200, 200);
    CheckBitmapsEqual(RefBmp, TestBmp, '<tspan style="transform: skewX(30)"> should match untransformed <tspan>');

    // Also verify programmatically assigned Transform on TSvgTSpanNode is ignored by the renderer
    docNode := ParseSvgXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="64">' +
      '  <text x="33" y="100"><tspan id="ts1">Text</tspan></text>' +
      '</svg>');
    CheckNotNull(docNode, 'docNode should not be nil');
    try
      docNode.Resolve;
      tspanNode := docNode.FindNodeById('ts1');
      CheckNotNull(tspanNode, 'ts1 should exist');
      tspanNode.Transform := ParseSvgTransform('skewX(30)');
      TestBmp.SetSize(200, 200);
      TestBmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(TestBmp, docNode);
      finally
        renderer.Free;
      end;
      CheckBitmapsEqual(RefBmp, TestBmp, 'Programmatic TSvgTSpanNode.Transform should be ignored');
    finally
      docNode.Free;
    end;

    // 2. <textPath> transform must produce output identical to untransformed <textPath>
    RenderXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="32">' +
      '  <defs><path id="p1" d="M 20 100 L 180 100"/></defs>' +
      '  <text><textPath href="#p1">Text</textPath></text>' +
      '</svg>', RefBmp, 200, 200);
    NonWhite := CountNonWhitePixels(RefBmp);
    CheckTrue(NonWhite > 50, Format('Reference <textPath> should render visible pixels (found %d)', [NonWhite]));

    RenderXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg" font-family="Arial" font-size="32">' +
      '  <defs><path id="p1" d="M 20 100 L 180 100"/></defs>' +
      '  <text><textPath href="#p1" transform="skewX(30)">Text</textPath></text>' +
      '</svg>', TestBmp, 200, 200);
    CheckBitmapsEqual(RefBmp, TestBmp, '<textPath transform="skewX(30)"> should match untransformed <textPath>');
  finally
    TestBmp.Free;
    RefBmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestFilterTransformIgnoredAndBlurSigma;

  procedure RenderXml(const AXml: UTF8String; ABmp: TBitmap32; AWidth, AHeight: Integer);
  var
    docNode: TSvgDocumentNode;
    renderer: TSvgRenderer;
  begin
    docNode := ParseSvgXml(AXml);
    CheckNotNull(docNode, 'docNode should not be nil');
    try
      docNode.Resolve;
      ABmp.SetSize(AWidth, AHeight);
      ABmp.Clear(clWhite32);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(ABmp, docNode);
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  end;

var
  RefBmp, TestBmp: TBitmap32;
  i, DiffCount, EdgeRed: Integer;
  CenterPx: TColor32;
begin
  RefBmp := TBitmap32.Create;
  TestBmp := TBitmap32.Create;
  try
    RenderXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <filter id="f1"><feGaussianBlur stdDeviation="4"/></filter>' +
      '  <rect x="20" y="20" width="160" height="160" fill="seagreen" filter="url(#f1)"/>' +
      '</svg>', RefBmp, 200, 200);

    RenderXml(
      '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <filter id="f1" transform="translate(10 10)"><feGaussianBlur stdDeviation="4"/></filter>' +
      '  <rect x="20" y="20" width="160" height="160" fill="seagreen" filter="url(#f1)"/>' +
      '</svg>', TestBmp, 200, 200);

    // 1. transform on <filter> must produce pixel-identical output
    DiffCount := 0;
    for i := 0 to RefBmp.Width * RefBmp.Height - 1 do
      if RefBmp.Bits[i] <> TestBmp.Bits[i] then
        Inc(DiffCount);
    CheckEquals(0, DiffCount, Format('<filter transform="translate(10 10)"> should match untransformed <filter> (%d differing pixels)', [DiffCount]));

    // 2. Center of rect should remain opaque seagreen (46, 139, 87)
    CenterPx := RefBmp.Pixel[100, 100];
    CheckEquals(46, RedComponent(CenterPx), 'Center red channel should be seagreen');
    CheckEquals(139, GreenComponent(CenterPx), 'Center green channel should be seagreen');
    CheckEquals(87, BlueComponent(CenterPx), 'Center blue channel should be seagreen');

    // 3. At 1*sigma (4px) outside the left edge x=20, Phi(-1) ≈ 0.159 gives R ≈ 255 - (255-46)*0.159 ≈ 222
    //    (with the previous sigma/sqrt(2) bug, Phi(-1.414) ≈ 0.079 gave ~239)
    EdgeRed := RedComponent(RefBmp.Pixel[16, 100]);
    CheckTrue((EdgeRed >= 212) and (EdgeRed <= 232),
      Format('Expected blurred edge red at (16,100) in [212..232] for sigma=4, got %d', [EdgeRed]));
  finally
    TestBmp.Free;
    RefBmp.Free;
  end;
end;

procedure TTestSvgRenderer.TestSvgBackgroundColor;

  procedure RenderXml(const AXml: UTF8String; ABmp: TBitmap32; AWidth, AHeight: Integer; AClearColor: TColor32);
  var
    docNode: TSvgDocumentNode;
    renderer: TSvgRenderer;
  begin
    docNode := ParseSvgXml(AXml);
    CheckNotNull(docNode, 'SVG should parse');
    try
      docNode.Resolve;
      ABmp.SetSize(AWidth, AHeight);
      ABmp.Clear(AClearColor);
      renderer := TSvgRenderer.Create;
      try
        renderer.RenderDocument(ABmp, docNode);
      finally
        renderer.Free;
      end;
    finally
      docNode.Free;
    end;
  end;

var
  Bmp1, Bmp2: TBitmap32;
  i, DiffCount: Integer;
  BgPx, RectPx: TColor32;
begin
  Bmp1 := TBitmap32.Create;
  Bmp2 := TBitmap32.Create;
  try
    // 1. Simple case: viewBox="0 0 200 200" with semi-transparent background-color: #0000ff80
    RenderXml(
      '<svg id="svg1" style="background-color: #0000ff80;" viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <rect id="rect1" x="20" y="20" width="160" height="160" fill="green"/>' +
      '  <rect id="frame" x="1" y="1" width="198" height="198" fill="none" stroke="black"/>' +
      '</svg>', Bmp1, 200, 200, clNone32);

    BgPx := Bmp1.Pixel[10, 10];
    CheckColor(Color32(0, 0, 255, $80), BgPx, 1, 'Background pixel should be #0000ff80 on transparent canvas');
    RectPx := Bmp1.Pixel[100, 100];
    CheckColor(Color32(0, 128, 0, 255), RectPx, 1, 'Center rect should be opaque green');

    // 2. Negative viewBox origin: viewBox="-100 -100 200 200" must render identically to case 1
    RenderXml(
      '<svg id="svg1" style="background-color: #0000ff80;" viewBox="-100 -100 200 200" xmlns="http://www.w3.org/2000/svg">' +
      '  <rect id="rect1" x="-80" y="-80" width="160" height="160" fill="green"/>' +
      '  <rect id="frame" x="-99" y="-99" width="198" height="198" fill="none" stroke="black"/>' +
      '</svg>', Bmp2, 200, 200, clNone32);

    DiffCount := 0;
    for i := 0 to Bmp1.Width * Bmp1.Height - 1 do
      if Bmp1.Bits[i] <> Bmp2.Bits[i] then
        Inc(DiffCount);
    CheckEquals(0, DiffCount, Format('Negative viewBox background-color should match (0,0) viewBox (%d differing pixels)', [DiffCount]));

    // 3. CSS stylesheet rule on opaque white canvas blends #0000ff80 over white -> ~(127, 127, 255, 255)
    RenderXml(
      '<svg viewBox="0 0 100 100" xmlns="http://www.w3.org/2000/svg">' +
      '  <style>svg { background-color: #0000ff80; }</style>' +
      '</svg>', Bmp1, 100, 100, clWhite32);
    CheckColor(Color32(127, 127, 255, 255), Bmp1.Pixel[50, 50], 2, 'Stylesheet background-color should blend over white');

    // 4. Nested <svg> with negative viewBox and background-color: currentColor
    RenderXml(
      '<svg viewBox="0 0 100 100" xmlns="http://www.w3.org/2000/svg">' +
      '  <svg x="20" y="20" width="60" height="60" viewBox="-50 -50 100 100" color="red" style="background-color: currentColor;"/>' +
      '</svg>', Bmp1, 100, 100, clNone32);
    CheckColor(clNone32, Bmp1.Pixel[10, 10], 0, 'Outside nested svg should remain transparent');
    CheckColor(clRed32, Bmp1.Pixel[50, 50], 1, 'Inside nested svg should be red via currentColor');

    // 5. XML presentation attribute background-color (not CSS) must be ignored
    RenderXml(
      '<svg background-color="red" viewBox="0 0 100 100" xmlns="http://www.w3.org/2000/svg"/>',
      Bmp1, 100, 100, clNone32);
    CheckColor(clNone32, Bmp1.Pixel[50, 50], 0, 'XML presentation attribute background-color should be ignored');
  finally
    Bmp2.Free;
    Bmp1.Free;
  end;
end;

initialization
{$IFDEF FPC}
  RegisterTest('', TTestSvgRenderer.Suite);
{$ELSE}
  RegisterTest(TTestSvgRenderer.Suite);
{$ENDIF}

end.
