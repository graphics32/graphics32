unit GR32.Tests.SVG.Types;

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
 * Portions created by the Initial Developer are Copyright (C) 2008-2024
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
  SysUtils, Classes, Math,
  GR32, GR32_Transforms, GR32.SVG.Types;

type
  TTestSvgTypes = class(TTestCase)
  published
    procedure TestSvgLengthParseAndToPixels;
    procedure TestSvgColorParse;
    procedure TestSvgPreserveAspectRatioParse;
    procedure TestSvgViewBoxParseAndTransform;
    procedure TestFloatMatrixHelper;
    procedure TestHslToRgb;
    procedure TestSvgKeywordDictionary;
    procedure TestSvgClipRectParse;
    procedure TestSvgClipShapeParse;
    procedure TestSvgTextDecorationParse;
  end;

implementation

uses
  Types,
  GR32.SVG.Utf8;

{ TTestSvgTypes }

procedure TTestSvgTypes.TestSvgLengthParseAndToPixels;
var
  len: TSvgLength;
  str: TValuePUtf8Char;
begin
  len := TSvgLength.Parse('100px');
  CheckEquals(100.0, len.Value, 1E-4);
  CheckEquals(Ord(suPx), Ord(len.UnitType));
  CheckEquals(100.0, len.ToPixels, 1E-4);

  len := TSvgLength.Parse('2in');
  CheckEquals(2.0, len.Value, 1E-4);
  CheckEquals(Ord(suIn), Ord(len.UnitType));
  CheckEquals(192.0, len.ToPixels(0), 1E-4);

  len := TSvgLength.Parse('50%');
  CheckEquals(50.0, len.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(len.UnitType));
  CheckEquals(250.0, len.ToPixels(500.0), 1E-4);

  len := TSvgLength.Parse('1.5em');
  CheckEquals(1.5, len.Value, 1E-4);
  CheckEquals(Ord(suEm), Ord(len.UnitType));
  CheckEquals(24.0, len.ToPixels(0, 16.0), 1E-4);

  len := TSvgLength.Parse('10ex');
  CheckEquals(10.0, len.Value, 1E-4);
  CheckEquals(Ord(suEx), Ord(len.UnitType));
  CheckEquals(80.0, len.ToPixels(0, 16.0), 1E-4);

  len := TSvgLength.Parse('1.5e2px');
  CheckEquals(150.0, len.Value, 1E-4);
  CheckEquals(Ord(suPx), Ord(len.UnitType));
  CheckEquals(150.0, len.ToPixels, 1E-4);

  // Condensed length string where next token starts with negative sign
  str := TValuePUtf8Char.FromString('270-225');
  len := TSvgLength.ParseAndSkip(str);
  CheckEquals(270.0, len.Value, 1E-4);
  CheckEquals('-225', str.ToString);
end;

procedure TTestSvgTypes.TestSvgColorParse;
var
  c: TSvgColor;
begin
  c := TSvgColor.Parse('none');
  Check(c.IsNone);

  c := TSvgColor.Parse('currentColor');
  Check(c.IsCurrentColor);

  c := TSvgColor.Parse('#ff0000');
  CheckEquals(clRed32, c.Color);

  c := TSvgColor.Parse('#0f0');
  CheckEquals(clLime32, c.Color);

  c := TSvgColor.Parse('rgb(0, 0, 255)');
  CheckEquals(clBlue32, c.Color);

  c := TSvgColor.Parse('rgba(255, 255, 0, 0.5)');
  CheckEquals($80FFFF00, c.Color);

  c := TSvgColor.Parse('red');
  CheckEquals(clRed32, c.Color);

  c := TSvgColor.Parse('cyan');
  CheckEquals(clAqua32, c.Color);

  c := TSvgColor.Parse('fuchsia');
  CheckEquals(clFuchsia32, c.Color);

  c := TSvgColor.Parse('forestgreen');
  CheckEquals(clForestGreen32, c.Color);

  c := TSvgColor.Parse('pink');
  CheckEquals(clPink32, c.Color);

  c := TSvgColor.Parse('orange');
  CheckEquals(clOrange32, c.Color);

  c := TSvgColor.Parse('coral');
  CheckEquals(clCoral32, c.Color);

  c := TSvgColor.Parse('gold');
  CheckEquals(clGold32, c.Color);

  c := TSvgColor.Parse('transparent');
  CheckEquals(clNone32, c.Color);

  c := TSvgColor.Parse('cornflowerblue');
  CheckEquals(clCornFlowerBlue32, c.Color);

  c := TSvgColor.Parse('aliceblue');
  CheckEquals(clAliceBlue32, c.Color);

  c := TSvgColor.Parse('lightgoldenrodyellow');
  CheckEquals(clLightGoldenRodYellow32, c.Color);

  c := TSvgColor.Parse('mediumspringgreen');
  CheckEquals(clMediumSpringGreen32, c.Color);

  c := TSvgColor.Parse('  red  ');
  CheckEquals(clRed32, c.Color);

  c := TSvgColor.Parse(' #0f0 ');
  CheckEquals(clLime32, c.Color);

  // TryParse must reject empty and invalid color strings
  CheckFalse(TSvgColor.TryParse('', c));
  CheckFalse(TSvgColor.TryParse('   ', c));
  CheckFalse(TSvgColor.TryParse('notacolor', c));
  CheckFalse(TSvgColor.TryParse('#12', c));
  CheckFalse(TSvgColor.TryParse('#zzzzzz', c));
  CheckTrue(TSvgColor.TryParse('none', c));
  Check(c.IsNone);
  CheckTrue(TSvgColor.TryParse('red', c));
  CheckEquals(clRed32, c.Color);
end;

procedure TTestSvgTypes.TestSvgPreserveAspectRatioParse;
var
  ar: TSvgPreserveAspectRatio;
begin
  ar := TSvgPreserveAspectRatio.Parse(TValuePUtf8Char.FromString('xMidYMid meet'));
  CheckEquals(Ord(saXMidYMid), Ord(ar.Align));
  CheckEquals(Ord(msMeet), Ord(ar.MeetOrSlice));

  ar := TSvgPreserveAspectRatio.Parse(TValuePUtf8Char.FromString('xMinYMax slice'));
  CheckEquals(Ord(saXMinYMax), Ord(ar.Align));
  CheckEquals(Ord(msSlice), Ord(ar.MeetOrSlice));

  ar := TSvgPreserveAspectRatio.Parse(TValuePUtf8Char.FromString('none'));
  CheckEquals(Ord(saNone), Ord(ar.Align));
end;

procedure TTestSvgTypes.TestSvgViewBoxParseAndTransform;
var
  vb: TSvgViewBox;
  targetRect: TFloatRect;
  aspect: TSvgPreserveAspectRatio;
  m: TFloatMatrix;
  helper: TFloatMatrixHelper;
  pIn, pOut: TFloatPoint;
begin
  vb := TSvgViewBox.Parse(TValuePUtf8Char.FromString( '0 0 100 200'));
  Check(vb.IsValid);
  CheckEquals(0.0, vb.X, 1E-4);
  CheckEquals(0.0, vb.Y, 1E-4);
  CheckEquals(100.0, vb.Width, 1E-4);
  CheckEquals(200.0, vb.Height, 1E-4);

  targetRect := FloatRect(0, 0, 200, 400);
  aspect := TSvgPreserveAspectRatio.Parse(TValuePUtf8Char.FromString('none'));
  m := vb.GetTransform(targetRect, aspect);

  pIn := FloatPoint(50, 50);
  helper.Matrix := m;
  pOut := helper.TransformPoint(pIn);
  CheckEquals(100.0, pOut.X, 1E-4);
  CheckEquals(100.0, pOut.Y, 1E-4);
end;

procedure TTestSvgTypes.TestFloatMatrixHelper;
var
  helper: TFloatMatrixHelper;
  pIn, pOut: TFloatPoint;
begin
  helper.Matrix := IdentityMatrix;
  helper.Translate(10, 20);
  pIn := FloatPoint(5, 5);
  pOut := helper.TransformPoint(pIn);
  CheckEquals(15.0, pOut.X, 1E-4);
  CheckEquals(25.0, pOut.Y, 1E-4);

  helper.Matrix := IdentityMatrix;
  helper.Scale(2, 3);
  pOut := helper.TransformPoint(pIn);
  CheckEquals(10.0, pOut.X, 1E-4);
  CheckEquals(15.0, pOut.Y, 1E-4);
end;

procedure TTestSvgTypes.TestHslToRgb;
var
  color: TColor32;
begin
  color := GR32.SVG.Types.HSLtoRGB(0.0, 1.0, 0.5, 1.0);
  CheckEquals(clRed32, color);
end;

procedure TTestSvgTypes.TestSvgKeywordDictionary;
var
  Dict: TSvgKeywordDictionary<Integer>;
  Val: Integer;
begin
  // Add keywords out of alphabetical order
  Dict.Add('orange', 1);
  Dict.Add('banana', 2);
  Dict.Add('apple', 3);
  Dict.Add('cherry', 4);
  Dict.Add('grape', 5);

  // Check lookup (exact and case-insensitive)
  Check(Dict.Lookup(TValuePUtf8Char.FromString('apple'), Val));
  CheckEquals(3, Val);

  Check(Dict.Lookup(TValuePUtf8Char.FromString('APPLE'), Val));
  CheckEquals(3, Val);

  Check(Dict.Lookup(TValuePUtf8Char.FromString('Banana'), Val));
  CheckEquals(2, Val);

  Check(Dict.Lookup(TValuePUtf8Char.FromString('CHERRY'), Val));
  CheckEquals(4, Val);

  Check(Dict.Lookup(TValuePUtf8Char.FromString('grape'), Val));
  CheckEquals(5, Val);

  Check(Dict.Lookup(TValuePUtf8Char.FromString('Orange'), Val));
  CheckEquals(1, Val);

  // Check missing keyword of same length
  Check(not Dict.Lookup(TValuePUtf8Char.FromString('lemon'), Val));

  // Check missing keyword of different length
  Check(not Dict.Lookup(TValuePUtf8Char.FromString('kiwi'), Val));

  // Overwrite existing keyword
  Dict.Add('apple', 10);
  Check(Dict.Lookup(TValuePUtf8Char.FromString('Apple'), Val));
  CheckEquals(10, Val);
end;

procedure TTestSvgTypes.TestSvgClipRectParse;
var
  Clip: TSvgClipRect;
begin
  // auto and empty
  Clip := TSvgClipRect.Parse('auto');
  CheckTrue(Clip.IsAuto, 'auto should produce IsAuto=True');

  Clip := TSvgClipRect.Parse('');
  CheckTrue(Clip.IsAuto, 'empty string should produce IsAuto=True');

  // Comma-separated rect(...)
  Clip := TSvgClipRect.Parse('rect(10,20,30,40)');
  CheckFalse(Clip.IsAuto, 'rect(10,20,30,40) should not be auto');
  CheckEquals(10.0, Clip.Top.Value, 1E-4);
  CheckEquals(20.0, Clip.Right.Value, 1E-4);
  CheckEquals(30.0, Clip.Bottom.Value, 1E-4);
  CheckEquals(40.0, Clip.Left.Value, 1E-4);

  // Whitespace-separated rect(...) with units, auto, and negative values
  Clip := TSvgClipRect.Parse('RECT( 10px auto -5 2.5em )');
  CheckFalse(Clip.IsAuto, 'whitespace-separated rect should parse');
  CheckEquals(10.0, Clip.Top.Value, 1E-4);
  CheckEquals(Ord(suPx), Ord(Clip.Top.UnitType));
  CheckTrue(Clip.Right.IsAuto, 'Right should be auto');
  CheckEquals(-5.0, Clip.Bottom.Value, 1E-4);
  CheckEquals(2.5, Clip.Left.Value, 1E-4);
  CheckEquals(Ord(suEm), Ord(Clip.Left.UnitType));

  // Invalid inputs should fall back to auto
  CheckTrue(TSvgClipRect.Parse('rect(10, 20, 30)').IsAuto, '3 arguments should be invalid');
  CheckTrue(TSvgClipRect.Parse('rect(10, 20, 30, 40, 50)').IsAuto, '5 arguments should be invalid');
  CheckTrue(TSvgClipRect.Parse('rect(10,,20,30)').IsAuto, 'double comma should be invalid');
  CheckTrue(TSvgClipRect.Parse('rect(foo, 10, 10, 10)').IsAuto, 'non-numeric token should be invalid');
  CheckTrue(TSvgClipRect.Parse('circle(10, 10, 10, 10)').IsAuto, 'non-rect function should be invalid');
end;

procedure TTestSvgTypes.TestSvgClipShapeParse;
var
  Shape: TSvgClipShape;
begin
  // Default shorthand: circle()
  CheckTrue(TSvgClipShape.TryParse('circle()', Shape), 'circle() should parse');
  CheckFalse(Shape.IsNone);
  CheckEquals(Ord(cskCircle), Ord(Shape.Kind));
  CheckEquals(Ord(cgbDefault), Ord(Shape.GeometryBox));
  CheckEquals(Ord(crkClosestSide), Ord(Shape.Circle.Radius.Kind));
  CheckEquals(Ord(cpeStart), Ord(Shape.Circle.CenterX.Edge));
  CheckEquals(50.0, Shape.Circle.CenterX.Offset.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Circle.CenterX.Offset.UnitType));
  CheckEquals(Ord(cpeStart), Ord(Shape.Circle.CenterY.Edge));
  CheckEquals(50.0, Shape.Circle.CenterY.Offset.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Circle.CenterY.Offset.UnitType));

  // Geometry box after and before circle()
  CheckTrue(TSvgClipShape.TryParse('circle() stroke-box', Shape), 'circle() stroke-box should parse');
  CheckEquals(Ord(cgbStrokeBox), Ord(Shape.GeometryBox));

  CheckTrue(TSvgClipShape.TryParse('view-box circle()', Shape), 'view-box circle() should parse');
  CheckEquals(Ord(cgbViewBox), Ord(Shape.GeometryBox));

  CheckTrue(TSvgClipShape.TryParse('CIRCLE( 50px ) FILL-BOX', Shape), 'case-insensitive circle + fill-box should parse');
  CheckEquals(Ord(cgbFillBox), Ord(Shape.GeometryBox));
  CheckEquals(Ord(crkLength), Ord(Shape.Circle.Radius.Kind));
  CheckEquals(50.0, Shape.Circle.Radius.Value.Value, 1E-4);
  CheckEquals(Ord(suPx), Ord(Shape.Circle.Radius.Value.UnitType));

  // Percentage radius and keyword radii
  CheckTrue(TSvgClipShape.TryParse('circle(40%)', Shape));
  CheckEquals(Ord(crkLength), Ord(Shape.Circle.Radius.Kind));
  CheckEquals(40.0, Shape.Circle.Radius.Value.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Circle.Radius.Value.UnitType));

  CheckTrue(TSvgClipShape.TryParse('circle(farthest-side)', Shape));
  CheckEquals(Ord(crkFarthestSide), Ord(Shape.Circle.Radius.Kind));

  CheckTrue(TSvgClipShape.TryParse('circle(closest-side)', Shape));
  CheckEquals(Ord(crkClosestSide), Ord(Shape.Circle.Radius.Kind));

  // Zero radius is valid
  CheckTrue(TSvgClipShape.TryParse('circle(0)', Shape));
  CheckEquals(Ord(crkLength), Ord(Shape.Circle.Radius.Kind));
  CheckEquals(0.0, Shape.Circle.Radius.Value.Value, 1E-4);

  // Position: 1-value forms
  CheckTrue(TSvgClipShape.TryParse('circle(at left)', Shape));
  CheckEquals(Ord(crkClosestSide), Ord(Shape.Circle.Radius.Kind));
  CheckEquals(Ord(cpeStart), Ord(Shape.Circle.CenterX.Edge));
  CheckEquals(0.0, Shape.Circle.CenterX.Offset.Value, 1E-4);
  CheckEquals(50.0, Shape.Circle.CenterY.Offset.Value, 1E-4);

  CheckTrue(TSvgClipShape.TryParse('circle(at bottom)', Shape));
  CheckEquals(50.0, Shape.Circle.CenterX.Offset.Value, 1E-4);
  CheckEquals(Ord(cpeEnd), Ord(Shape.Circle.CenterY.Edge));
  CheckEquals(0.0, Shape.Circle.CenterY.Offset.Value, 1E-4);

  CheckTrue(TSvgClipShape.TryParse('circle(20px at 30px)', Shape));
  CheckEquals(20.0, Shape.Circle.Radius.Value.Value, 1E-4);
  CheckEquals(30.0, Shape.Circle.CenterX.Offset.Value, 1E-4);
  CheckEquals(Ord(suPx), Ord(Shape.Circle.CenterX.Offset.UnitType));
  CheckEquals(50.0, Shape.Circle.CenterY.Offset.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Circle.CenterY.Offset.UnitType));

  // Position: 2-value forms (including reversed keyword order)
  CheckTrue(TSvgClipShape.TryParse('circle(50% at top right)', Shape));
  CheckEquals(Ord(cpeEnd), Ord(Shape.Circle.CenterX.Edge));
  CheckEquals(0.0, Shape.Circle.CenterX.Offset.Value, 1E-4);
  CheckEquals(Ord(cpeStart), Ord(Shape.Circle.CenterY.Edge));
  CheckEquals(0.0, Shape.Circle.CenterY.Offset.Value, 1E-4);

  CheckTrue(TSvgClipShape.TryParse('circle(30px at -10px 25%)', Shape));
  CheckEquals(Ord(cpeStart), Ord(Shape.Circle.CenterX.Edge));
  CheckEquals(-10.0, Shape.Circle.CenterX.Offset.Value, 1E-4);
  CheckEquals(Ord(cpeStart), Ord(Shape.Circle.CenterY.Edge));
  CheckEquals(25.0, Shape.Circle.CenterY.Offset.Value, 1E-4);

  // Position: 3-value and 4-value edge-offset forms
  CheckTrue(TSvgClipShape.TryParse('circle(at right 10px center)', Shape));
  CheckEquals(Ord(cpeEnd), Ord(Shape.Circle.CenterX.Edge));
  CheckEquals(10.0, Shape.Circle.CenterX.Offset.Value, 1E-4);
  CheckEquals(Ord(cpeStart), Ord(Shape.Circle.CenterY.Edge));
  CheckEquals(50.0, Shape.Circle.CenterY.Offset.Value, 1E-4);

  CheckTrue(TSvgClipShape.TryParse('circle(farthest-side at right 10px bottom 20%) border-box', Shape));
  CheckEquals(Ord(cgbBorderBox), Ord(Shape.GeometryBox));
  CheckEquals(Ord(crkFarthestSide), Ord(Shape.Circle.Radius.Kind));
  CheckEquals(Ord(cpeEnd), Ord(Shape.Circle.CenterX.Edge));
  CheckEquals(10.0, Shape.Circle.CenterX.Offset.Value, 1E-4);
  CheckEquals(Ord(cpeEnd), Ord(Shape.Circle.CenterY.Edge));
  CheckEquals(20.0, Shape.Circle.CenterY.Offset.Value, 1E-4);

  // Invalid inputs must fail
  CheckFalse(TSvgClipShape.TryParse('', Shape), 'empty string should fail');
  CheckFalse(TSvgClipShape.TryParse('none', Shape), 'none should fail');
  CheckFalse(TSvgClipShape.TryParse('url(#clip1)', Shape), 'url() should fail');
  CheckFalse(TSvgClipShape.TryParse('circle(-10px)', Shape), 'negative radius should fail');
  CheckFalse(TSvgClipShape.TryParse('circle(-5%)', Shape), 'negative percentage radius should fail');
  CheckFalse(TSvgClipShape.TryParse('circle(50px at)', Shape), 'missing position after at should fail');
  CheckFalse(TSvgClipShape.TryParse('circle(50px 50px)', Shape), 'position without at keyword should fail');
  CheckFalse(TSvgClipShape.TryParse('circle(at top 10px)', Shape), 'invalid 2-value vertical keyword + length should fail');
  CheckFalse(TSvgClipShape.TryParse('fill-box circle() stroke-box', Shape), 'duplicate geometry-box should fail');
  CheckFalse(TSvgClipShape.TryParse('circle() invalid-box', Shape), 'unknown geometry-box should fail');
  CheckFalse(TSvgClipShape.TryParse('circle(50px', Shape), 'unclosed paren should fail');

  // --- ellipse() ---

  // Default shorthand: ellipse()
  CheckTrue(TSvgClipShape.TryParse('ellipse()', Shape), 'ellipse() should parse');
  CheckFalse(Shape.IsNone);
  CheckEquals(Ord(cskEllipse), Ord(Shape.Kind));
  CheckEquals(Ord(cgbDefault), Ord(Shape.GeometryBox));
  CheckEquals(Ord(crkClosestSide), Ord(Shape.Ellipse.RadiusX.Kind));
  CheckEquals(Ord(crkClosestSide), Ord(Shape.Ellipse.RadiusY.Kind));
  CheckEquals(Ord(cpeStart), Ord(Shape.Ellipse.CenterX.Edge));
  CheckEquals(50.0, Shape.Ellipse.CenterX.Offset.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Ellipse.CenterX.Offset.UnitType));
  CheckEquals(Ord(cpeStart), Ord(Shape.Ellipse.CenterY.Edge));
  CheckEquals(50.0, Shape.Ellipse.CenterY.Offset.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Ellipse.CenterY.Offset.UnitType));

  // Geometry box after and before ellipse()
  CheckTrue(TSvgClipShape.TryParse('ellipse() stroke-box', Shape), 'ellipse() stroke-box should parse');
  CheckEquals(Ord(cskEllipse), Ord(Shape.Kind));
  CheckEquals(Ord(cgbStrokeBox), Ord(Shape.GeometryBox));

  CheckTrue(TSvgClipShape.TryParse('view-box ellipse()', Shape), 'view-box ellipse() should parse');
  CheckEquals(Ord(cskEllipse), Ord(Shape.Kind));
  CheckEquals(Ord(cgbViewBox), Ord(Shape.GeometryBox));

  // Case-insensitive + explicit lengths + geometry-box
  CheckTrue(TSvgClipShape.TryParse('ELLIPSE( 50px 25px ) FILL-BOX', Shape), 'case-insensitive ellipse + fill-box should parse');
  CheckEquals(Ord(cskEllipse), Ord(Shape.Kind));
  CheckEquals(Ord(cgbFillBox), Ord(Shape.GeometryBox));
  CheckEquals(Ord(crkLength), Ord(Shape.Ellipse.RadiusX.Kind));
  CheckEquals(50.0, Shape.Ellipse.RadiusX.Value.Value, 1E-4);
  CheckEquals(Ord(suPx), Ord(Shape.Ellipse.RadiusX.Value.UnitType));
  CheckEquals(Ord(crkLength), Ord(Shape.Ellipse.RadiusY.Kind));
  CheckEquals(25.0, Shape.Ellipse.RadiusY.Value.Value, 1E-4);
  CheckEquals(Ord(suPx), Ord(Shape.Ellipse.RadiusY.Value.UnitType));

  // Percentage and keyword radii (mixed)
  CheckTrue(TSvgClipShape.TryParse('ellipse(40% 20%)', Shape));
  CheckEquals(Ord(crkLength), Ord(Shape.Ellipse.RadiusX.Kind));
  CheckEquals(40.0, Shape.Ellipse.RadiusX.Value.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Ellipse.RadiusX.Value.UnitType));
  CheckEquals(Ord(crkLength), Ord(Shape.Ellipse.RadiusY.Kind));
  CheckEquals(20.0, Shape.Ellipse.RadiusY.Value.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Ellipse.RadiusY.Value.UnitType));

  CheckTrue(TSvgClipShape.TryParse('ellipse(closest-side farthest-side)', Shape));
  CheckEquals(Ord(crkClosestSide), Ord(Shape.Ellipse.RadiusX.Kind));
  CheckEquals(Ord(crkFarthestSide), Ord(Shape.Ellipse.RadiusY.Kind));

  CheckTrue(TSvgClipShape.TryParse('ellipse(farthest-side 30px)', Shape));
  CheckEquals(Ord(crkFarthestSide), Ord(Shape.Ellipse.RadiusX.Kind));
  CheckEquals(Ord(crkLength), Ord(Shape.Ellipse.RadiusY.Kind));
  CheckEquals(30.0, Shape.Ellipse.RadiusY.Value.Value, 1E-4);

  // Zero radii are valid
  CheckTrue(TSvgClipShape.TryParse('ellipse(0 25px)', Shape));
  CheckEquals(Ord(crkLength), Ord(Shape.Ellipse.RadiusX.Kind));
  CheckEquals(0.0, Shape.Ellipse.RadiusX.Value.Value, 1E-4);
  CheckEquals(25.0, Shape.Ellipse.RadiusY.Value.Value, 1E-4);

  // Position only (omitted radii)
  CheckTrue(TSvgClipShape.TryParse('ellipse(at left bottom)', Shape));
  CheckEquals(Ord(crkClosestSide), Ord(Shape.Ellipse.RadiusX.Kind));
  CheckEquals(Ord(crkClosestSide), Ord(Shape.Ellipse.RadiusY.Kind));
  CheckEquals(Ord(cpeStart), Ord(Shape.Ellipse.CenterX.Edge));
  CheckEquals(0.0, Shape.Ellipse.CenterX.Offset.Value, 1E-4);
  CheckEquals(Ord(cpeEnd), Ord(Shape.Ellipse.CenterY.Edge));
  CheckEquals(0.0, Shape.Ellipse.CenterY.Offset.Value, 1E-4);

  // 2 radii + 4-value edge-offset position + trailing geometry-box (7 inner tokens)
  CheckTrue(TSvgClipShape.TryParse('ellipse(40px farthest-side at right 10px bottom 20%) border-box', Shape));
  CheckEquals(Ord(cskEllipse), Ord(Shape.Kind));
  CheckEquals(Ord(cgbBorderBox), Ord(Shape.GeometryBox));
  CheckEquals(Ord(crkLength), Ord(Shape.Ellipse.RadiusX.Kind));
  CheckEquals(40.0, Shape.Ellipse.RadiusX.Value.Value, 1E-4);
  CheckEquals(Ord(crkFarthestSide), Ord(Shape.Ellipse.RadiusY.Kind));
  CheckEquals(Ord(cpeEnd), Ord(Shape.Ellipse.CenterX.Edge));
  CheckEquals(10.0, Shape.Ellipse.CenterX.Offset.Value, 1E-4);
  CheckEquals(Ord(cpeEnd), Ord(Shape.Ellipse.CenterY.Edge));
  CheckEquals(20.0, Shape.Ellipse.CenterY.Offset.Value, 1E-4);

  // Invalid ellipse() inputs must fail
  CheckFalse(TSvgClipShape.TryParse('ellipse(50px)', Shape), 'single radius should fail for ellipse()');
  CheckFalse(TSvgClipShape.TryParse('ellipse(50px at center)', Shape), 'single radius before at should fail for ellipse()');
  CheckFalse(TSvgClipShape.TryParse('ellipse(-10px 20px)', Shape), 'negative rx should fail');
  CheckFalse(TSvgClipShape.TryParse('ellipse(10px -20%)', Shape), 'negative ry should fail');
  CheckFalse(TSvgClipShape.TryParse('ellipse(10px 20px 30px)', Shape), 'three radii without at should fail');
  CheckFalse(TSvgClipShape.TryParse('ellipse(10px 20px at)', Shape), 'missing position after at should fail');
  CheckFalse(TSvgClipShape.TryParse('fill-box ellipse() stroke-box', Shape), 'duplicate geometry-box should fail');
  CheckFalse(TSvgClipShape.TryParse('ellipse() invalid-box', Shape), 'unknown geometry-box should fail');
  CheckFalse(TSvgClipShape.TryParse('ellipse(50px 25px', Shape), 'unclosed paren should fail');

  // --- rect() ---

  // Basic 4-edge rect with lengths and percentages
  CheckTrue(TSvgClipShape.TryParse('rect(10px 90% 80px 20%)', Shape), 'rect() with 4 edges should parse');
  CheckFalse(Shape.IsNone);
  CheckEquals(Ord(cskRect), Ord(Shape.Kind));
  CheckEquals(Ord(cgbDefault), Ord(Shape.GeometryBox));
  CheckEquals(10.0, Shape.Rect.Top.Value, 1E-4);
  CheckEquals(Ord(suPx), Ord(Shape.Rect.Top.UnitType));
  CheckEquals(90.0, Shape.Rect.Right.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Rect.Right.UnitType));
  CheckEquals(80.0, Shape.Rect.Bottom.Value, 1E-4);
  CheckEquals(Ord(suPx), Ord(Shape.Rect.Bottom.UnitType));
  CheckEquals(20.0, Shape.Rect.Left.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Rect.Left.UnitType));
  CheckFalse(Shape.Rect.BorderRadius.HasRadius);

  // auto keywords and negative offsets
  CheckTrue(TSvgClipShape.TryParse('rect(auto auto -5px -10%)', Shape), 'rect() with auto and negative offsets should parse');
  CheckTrue(Shape.Rect.Top.IsAuto);
  CheckTrue(Shape.Rect.Right.IsAuto);
  CheckEquals(-5.0, Shape.Rect.Bottom.Value, 1E-4);
  CheckEquals(-10.0, Shape.Rect.Left.Value, 1E-4);

  // Geometry box before and after rect()
  CheckTrue(TSvgClipShape.TryParse('rect(0 100px 100px 0) stroke-box', Shape));
  CheckEquals(Ord(cskRect), Ord(Shape.Kind));
  CheckEquals(Ord(cgbStrokeBox), Ord(Shape.GeometryBox));

  CheckTrue(TSvgClipShape.TryParse('view-box RECT( 5px 95px 85px 15px )', Shape));
  CheckEquals(Ord(cskRect), Ord(Shape.Kind));
  CheckEquals(Ord(cgbViewBox), Ord(Shape.GeometryBox));
  CheckEquals(5.0, Shape.Rect.Top.Value, 1E-4);
  CheckEquals(95.0, Shape.Rect.Right.Value, 1E-4);

  // round <border-radius>: 1-value, 2-value, 3-value, 4-value forms
  CheckTrue(TSvgClipShape.TryParse('rect(10px 90px 80px 20px round 15px)', Shape));
  CheckTrue(Shape.Rect.BorderRadius.HasRadius);
  CheckEquals(15.0, Shape.Rect.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
  CheckEquals(15.0, Shape.Rect.BorderRadius.RadiusX[ccTopRight].Value, 1E-4);
  CheckEquals(15.0, Shape.Rect.BorderRadius.RadiusX[ccBottomRight].Value, 1E-4);
  CheckEquals(15.0, Shape.Rect.BorderRadius.RadiusX[ccBottomLeft].Value, 1E-4);
  CheckEquals(15.0, Shape.Rect.BorderRadius.RadiusY[ccTopLeft].Value, 1E-4);

  CheckTrue(TSvgClipShape.TryParse('rect(0 100px 100px 0 round 10px 20px)', Shape));
  CheckEquals(10.0, Shape.Rect.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
  CheckEquals(20.0, Shape.Rect.BorderRadius.RadiusX[ccTopRight].Value, 1E-4);
  CheckEquals(10.0, Shape.Rect.BorderRadius.RadiusX[ccBottomRight].Value, 1E-4);
  CheckEquals(20.0, Shape.Rect.BorderRadius.RadiusX[ccBottomLeft].Value, 1E-4);

  CheckTrue(TSvgClipShape.TryParse('rect(0 100px 100px 0 round 5px 10px 15px)', Shape));
  CheckEquals(5.0, Shape.Rect.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
  CheckEquals(10.0, Shape.Rect.BorderRadius.RadiusX[ccTopRight].Value, 1E-4);
  CheckEquals(15.0, Shape.Rect.BorderRadius.RadiusX[ccBottomRight].Value, 1E-4);
  CheckEquals(10.0, Shape.Rect.BorderRadius.RadiusX[ccBottomLeft].Value, 1E-4);

  // Elliptical border-radius with '/' (with and without spaces)
  CheckTrue(TSvgClipShape.TryParse('rect(0 100px 100px 0 round 10px/20px)', Shape));
  CheckEquals(10.0, Shape.Rect.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
  CheckEquals(20.0, Shape.Rect.BorderRadius.RadiusY[ccTopLeft].Value, 1E-4);

  CheckTrue(TSvgClipShape.TryParse('rect(10px 90px 80px 20px round 1px 2px 3px 4px / 5% 6% 7% 8%) fill-box', Shape));
  CheckEquals(Ord(cgbFillBox), Ord(Shape.GeometryBox));
  CheckEquals(1.0, Shape.Rect.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
  CheckEquals(2.0, Shape.Rect.BorderRadius.RadiusX[ccTopRight].Value, 1E-4);
  CheckEquals(3.0, Shape.Rect.BorderRadius.RadiusX[ccBottomRight].Value, 1E-4);
  CheckEquals(4.0, Shape.Rect.BorderRadius.RadiusX[ccBottomLeft].Value, 1E-4);
  CheckEquals(5.0, Shape.Rect.BorderRadius.RadiusY[ccTopLeft].Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Rect.BorderRadius.RadiusY[ccTopLeft].UnitType));
  CheckEquals(6.0, Shape.Rect.BorderRadius.RadiusY[ccTopRight].Value, 1E-4);
  CheckEquals(7.0, Shape.Rect.BorderRadius.RadiusY[ccBottomRight].Value, 1E-4);
  CheckEquals(8.0, Shape.Rect.BorderRadius.RadiusY[ccBottomLeft].Value, 1E-4);

  // Invalid rect() inputs must fail
  CheckFalse(TSvgClipShape.TryParse('rect()', Shape), 'empty rect() should fail');
  CheckFalse(TSvgClipShape.TryParse('rect(10px 20px 30px)', Shape), '3 edges should fail');
  CheckFalse(TSvgClipShape.TryParse('rect(10px, 90px, 80px, 20px)', Shape), 'comma-separated rect() should fail');
  CheckFalse(TSvgClipShape.TryParse('rect(10px 90px 80px 20px 5px)', Shape), '5th token without round should fail');
  CheckFalse(TSvgClipShape.TryParse('rect(10px 90px 80px 20px round)', Shape), 'round without radius should fail');
  CheckFalse(TSvgClipShape.TryParse('rect(10px 90px 80px 20px round -5px)', Shape), 'negative border-radius should fail');
  CheckFalse(TSvgClipShape.TryParse('rect(10px 90px 80px 20px round 10px /)', Shape), 'trailing slash without vertical radius should fail');
  CheckFalse(TSvgClipShape.TryParse('rect(10px 90px 80px 20px round / 10px)', Shape), 'leading slash without horizontal radius should fail');
  CheckFalse(TSvgClipShape.TryParse('rect(10px 90px 80px 20px round 1px 2px 3px 4px 5px)', Shape), '5 radii before slash should fail');
  CheckFalse(TSvgClipShape.TryParse('rect(10px 90px 80px 20px', Shape), 'unclosed paren should fail');

  // --- inset() ---

  // 1-value shorthand
  CheckTrue(TSvgClipShape.TryParse('inset(15px)', Shape), '1-value inset() should parse');
  CheckFalse(Shape.IsNone);
  CheckEquals(Ord(cskInset), Ord(Shape.Kind));
  CheckEquals(Ord(cgbDefault), Ord(Shape.GeometryBox));
  CheckEquals(15.0, Shape.Inset.Top.Value, 1E-4);
  CheckEquals(15.0, Shape.Inset.Right.Value, 1E-4);
  CheckEquals(15.0, Shape.Inset.Bottom.Value, 1E-4);
  CheckEquals(15.0, Shape.Inset.Left.Value, 1E-4);
  CheckFalse(Shape.Inset.BorderRadius.HasRadius);

  // 2-value shorthand (vertical horizontal)
  CheckTrue(TSvgClipShape.TryParse('inset(10px 20%)', Shape), '2-value inset() should parse');
  CheckEquals(10.0, Shape.Inset.Top.Value, 1E-4);
  CheckEquals(20.0, Shape.Inset.Right.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Inset.Right.UnitType));
  CheckEquals(10.0, Shape.Inset.Bottom.Value, 1E-4);
  CheckEquals(20.0, Shape.Inset.Left.Value, 1E-4);

  // 3-value shorthand (top horizontal bottom)
  CheckTrue(TSvgClipShape.TryParse('inset(5px 10px 15px)', Shape), '3-value inset() should parse');
  CheckEquals(5.0, Shape.Inset.Top.Value, 1E-4);
  CheckEquals(10.0, Shape.Inset.Right.Value, 1E-4);
  CheckEquals(15.0, Shape.Inset.Bottom.Value, 1E-4);
  CheckEquals(10.0, Shape.Inset.Left.Value, 1E-4);

  // 4-value form with negative offset + geometry box
  CheckTrue(TSvgClipShape.TryParse('stroke-box INSET( 1px 2px 3px -4px )', Shape), '4-value inset() with negative value and geometry box should parse');
  CheckEquals(Ord(cskInset), Ord(Shape.Kind));
  CheckEquals(Ord(cgbStrokeBox), Ord(Shape.GeometryBox));
  CheckEquals(1.0, Shape.Inset.Top.Value, 1E-4);
  CheckEquals(2.0, Shape.Inset.Right.Value, 1E-4);
  CheckEquals(3.0, Shape.Inset.Bottom.Value, 1E-4);
  CheckEquals(-4.0, Shape.Inset.Left.Value, 1E-4);

  // inset() with round <border-radius> and trailing geometry box
  CheckTrue(TSvgClipShape.TryParse('inset(10% 20% round 12px / 6px) view-box', Shape));
  CheckEquals(Ord(cskInset), Ord(Shape.Kind));
  CheckEquals(Ord(cgbViewBox), Ord(Shape.GeometryBox));
  CheckTrue(Shape.Inset.BorderRadius.HasRadius);
  CheckEquals(12.0, Shape.Inset.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
  CheckEquals(6.0, Shape.Inset.BorderRadius.RadiusY[ccTopLeft].Value, 1E-4);

  // Invalid inset() inputs must fail
  CheckFalse(TSvgClipShape.TryParse('inset()', Shape), 'empty inset() should fail');
  CheckFalse(TSvgClipShape.TryParse('inset(auto)', Shape), 'auto is invalid in inset()');
  CheckFalse(TSvgClipShape.TryParse('inset(round 10px)', Shape), 'inset() without offsets should fail');
  CheckFalse(TSvgClipShape.TryParse('inset(1px 2px 3px 4px 5px)', Shape), '5 inset values should fail');
  CheckFalse(TSvgClipShape.TryParse('inset(10px round)', Shape), 'round without radius should fail');
  CheckFalse(TSvgClipShape.TryParse('inset(10px round -5px)', Shape), 'negative border-radius should fail');
  CheckFalse(TSvgClipShape.TryParse('inset(10px', Shape), 'unclosed paren should fail');

  // --- xywh() ---

  // Basic xywh with lengths and percentages (including negative x/y and zero w/h)
  CheckTrue(TSvgClipShape.TryParse('xywh(10px 20% 80px 50%)', Shape), 'basic xywh() should parse');
  CheckFalse(Shape.IsNone);
  CheckEquals(Ord(cskXywh), Ord(Shape.Kind));
  CheckEquals(Ord(cgbDefault), Ord(Shape.GeometryBox));
  CheckEquals(10.0, Shape.Xywh.X.Value, 1E-4);
  CheckEquals(Ord(suPx), Ord(Shape.Xywh.X.UnitType));
  CheckEquals(20.0, Shape.Xywh.Y.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Xywh.Y.UnitType));
  CheckEquals(80.0, Shape.Xywh.Width.Value, 1E-4);
  CheckEquals(Ord(suPx), Ord(Shape.Xywh.Width.UnitType));
  CheckEquals(50.0, Shape.Xywh.Height.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.Xywh.Height.UnitType));
  CheckFalse(Shape.Xywh.BorderRadius.HasRadius);

  CheckTrue(TSvgClipShape.TryParse('stroke-box XYWH( -5px -10% 0 40px )', Shape), 'negative x/y and zero width should parse');
  CheckEquals(Ord(cskXywh), Ord(Shape.Kind));
  CheckEquals(Ord(cgbStrokeBox), Ord(Shape.GeometryBox));
  CheckEquals(-5.0, Shape.Xywh.X.Value, 1E-4);
  CheckEquals(-10.0, Shape.Xywh.Y.Value, 1E-4);
  CheckEquals(0.0, Shape.Xywh.Width.Value, 1E-4);
  CheckEquals(40.0, Shape.Xywh.Height.Value, 1E-4);

  // xywh() with round <border-radius> and trailing geometry box
  CheckTrue(TSvgClipShape.TryParse('xywh(10px 20px 100px 60px round 15px / 8px) view-box', Shape));
  CheckEquals(Ord(cskXywh), Ord(Shape.Kind));
  CheckEquals(Ord(cgbViewBox), Ord(Shape.GeometryBox));
  CheckTrue(Shape.Xywh.BorderRadius.HasRadius);
  CheckEquals(15.0, Shape.Xywh.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
  CheckEquals(8.0, Shape.Xywh.BorderRadius.RadiusY[ccTopLeft].Value, 1E-4);

  // Invalid xywh() inputs must fail
  CheckFalse(TSvgClipShape.TryParse('xywh()', Shape), 'empty xywh() should fail');
  CheckFalse(TSvgClipShape.TryParse('xywh(10px 20px 30px)', Shape), '3 arguments should fail');
  CheckFalse(TSvgClipShape.TryParse('xywh(auto 20px 80px 50px)', Shape), 'auto is invalid in xywh()');
  CheckFalse(TSvgClipShape.TryParse('xywh(10px 20px -80px 50px)', Shape), 'negative width should fail');
  CheckFalse(TSvgClipShape.TryParse('xywh(10px 20px 80px -50%)', Shape), 'negative height should fail');
  CheckFalse(TSvgClipShape.TryParse('xywh(10px 20px 80px 50px 10px)', Shape), '5th token without round should fail');
  CheckFalse(TSvgClipShape.TryParse('xywh(10px 20px 80px 50px round -5px)', Shape), 'negative border-radius should fail');
  CheckFalse(TSvgClipShape.TryParse('xywh(10px 20px 80px 50px', Shape), 'unclosed paren should fail');

  // --- standalone <geometry-box> ---

  CheckTrue(TSvgClipShape.TryParse('fill-box', Shape), 'standalone fill-box should parse');
  CheckFalse(Shape.IsNone);
  CheckEquals(Ord(cskGeometryBox), Ord(Shape.Kind));
  CheckEquals(Ord(cgbFillBox), Ord(Shape.GeometryBox));

  CheckTrue(TSvgClipShape.TryParse('  STROKE-BOX  ', Shape), 'case-insensitive stroke-box with whitespace should parse');
  CheckEquals(Ord(cskGeometryBox), Ord(Shape.Kind));
  CheckEquals(Ord(cgbStrokeBox), Ord(Shape.GeometryBox));

  CheckTrue(TSvgClipShape.TryParse('view-box', Shape));
  CheckEquals(Ord(cskGeometryBox), Ord(Shape.Kind));
  CheckEquals(Ord(cgbViewBox), Ord(Shape.GeometryBox));

  CheckTrue(TSvgClipShape.TryParse('margin-box', Shape));
  CheckEquals(Ord(cgbMarginBox), Ord(Shape.GeometryBox));

  CheckTrue(TSvgClipShape.TryParse('border-box', Shape));
  CheckEquals(Ord(cgbBorderBox), Ord(Shape.GeometryBox));

  CheckTrue(TSvgClipShape.TryParse('padding-box', Shape));
  CheckEquals(Ord(cgbPaddingBox), Ord(Shape.GeometryBox));

  CheckTrue(TSvgClipShape.TryParse('content-box', Shape));
  CheckEquals(Ord(cgbContentBox), Ord(Shape.GeometryBox));

  // Invalid standalone <geometry-box> inputs must fail
  CheckFalse(TSvgClipShape.TryParse('fill-box stroke-box', Shape), 'two geometry-boxes without shape should fail');
  CheckFalse(TSvgClipShape.TryParse('unknown-box', Shape), 'unknown geometry-box should fail');

  // --- polygon() ---

  // Basic polygon without fill-rule (defaults to nonzero)
  CheckTrue(TSvgClipShape.TryParse('polygon(0 0, 100% 0, 50% 100%)', Shape), 'basic polygon() should parse');
  CheckFalse(Shape.IsNone);
  CheckEquals(Ord(cskPolygon), Ord(Shape.Kind));
  CheckEquals(Ord(cgbDefault), Ord(Shape.GeometryBox));
  CheckEquals(Ord(cfrNonZero), Ord(Shape.FillRule));
  CheckEquals(3, Length(Shape.PolygonPoints));
  CheckEquals(0.0, Shape.PolygonPoints[0].X.Value, 1E-4);
  CheckEquals(0.0, Shape.PolygonPoints[0].Y.Value, 1E-4);
  CheckEquals(100.0, Shape.PolygonPoints[1].X.Value, 1E-4);
  CheckEquals(Ord(suPercent), Ord(Shape.PolygonPoints[1].X.UnitType));
  CheckEquals(50.0, Shape.PolygonPoints[2].X.Value, 1E-4);
  CheckEquals(100.0, Shape.PolygonPoints[2].Y.Value, 1E-4);

  // polygon() with explicit evenodd fill-rule, negative coords, and trailing geometry-box
  CheckTrue(TSvgClipShape.TryParse('POLYGON( evenodd , -10px 20px , 80px 20px , 40px 90px ) stroke-box', Shape));
  CheckEquals(Ord(cskPolygon), Ord(Shape.Kind));
  CheckEquals(Ord(cgbStrokeBox), Ord(Shape.GeometryBox));
  CheckEquals(Ord(cfrEvenOdd), Ord(Shape.FillRule));
  CheckEquals(3, Length(Shape.PolygonPoints));
  CheckEquals(-10.0, Shape.PolygonPoints[0].X.Value, 1E-4);
  CheckEquals(20.0, Shape.PolygonPoints[0].Y.Value, 1E-4);

  // Leading geometry-box + nonzero fill-rule
  CheckTrue(TSvgClipShape.TryParse('view-box polygon(nonzero, 10% 10%, 90% 10%, 90% 90%, 10% 90%)', Shape));
  CheckEquals(Ord(cskPolygon), Ord(Shape.Kind));
  CheckEquals(Ord(cgbViewBox), Ord(Shape.GeometryBox));
  CheckEquals(Ord(cfrNonZero), Ord(Shape.FillRule));
  CheckEquals(4, Length(Shape.PolygonPoints));

  // Invalid polygon() inputs must fail
  CheckFalse(TSvgClipShape.TryParse('polygon()', Shape), 'empty polygon() should fail');
  CheckFalse(TSvgClipShape.TryParse('polygon(evenodd)', Shape), 'fill-rule without vertices should fail');
  CheckFalse(TSvgClipShape.TryParse('polygon(evenodd, )', Shape), 'fill-rule with trailing empty vertex should fail');
  CheckFalse(TSvgClipShape.TryParse('polygon(invalid, 0 0, 10px 10px)', Shape), 'unknown fill-rule should fail');
  CheckFalse(TSvgClipShape.TryParse('polygon(0 0, 10px)', Shape), 'missing Y coordinate should fail');
  CheckFalse(TSvgClipShape.TryParse('polygon(0 0 10px, 20px 20px)', Shape), 'extra coordinate in pair should fail');
  CheckFalse(TSvgClipShape.TryParse('polygon(0 0, , 10px 10px)', Shape), 'empty vertex between commas should fail');
  CheckFalse(TSvgClipShape.TryParse('polygon(0 0, 10px 10px,)', Shape), 'trailing comma should fail');
  CheckFalse(TSvgClipShape.TryParse('polygon(, 0 0, 10px 10px)', Shape), 'leading comma should fail');
  CheckFalse(TSvgClipShape.TryParse('polygon(auto 0, 10px 10px)', Shape), 'auto coordinate should fail');
  CheckFalse(TSvgClipShape.TryParse('polygon(0 0, 10px 10px', Shape), 'unclosed paren should fail');

  // --- path() ---

  // Basic single-quoted and double-quoted path() (defaults to nonzero)
  CheckTrue(TSvgClipShape.TryParse('path(''M 10 10 L 90 10 L 50 90 Z'')', Shape), 'single-quoted path() should parse');
  CheckFalse(Shape.IsNone);
  CheckEquals(Ord(cskPath), Ord(Shape.Kind));
  CheckEquals(Ord(cgbDefault), Ord(Shape.GeometryBox));
  CheckEquals(Ord(cfrNonZero), Ord(Shape.FillRule));
  CheckEquals('M 10 10 L 90 10 L 50 90 Z', string(Shape.PathData));

  CheckTrue(TSvgClipShape.TryParse('PATH( evenodd , "M 0 0 H 100 V 100 H 0 Z" ) stroke-box', Shape), 'double-quoted evenodd path() + stroke-box should parse');
  CheckEquals(Ord(cskPath), Ord(Shape.Kind));
  CheckEquals(Ord(cgbStrokeBox), Ord(Shape.GeometryBox));
  CheckEquals(Ord(cfrEvenOdd), Ord(Shape.FillRule));
  CheckEquals('M 0 0 H 100 V 100 H 0 Z', string(Shape.PathData));

  // Leading geometry-box + nonzero fill-rule
  CheckTrue(TSvgClipShape.TryParse('view-box path(nonzero, ''M 0 0 L 50 50 Z'')', Shape));
  CheckEquals(Ord(cskPath), Ord(Shape.Kind));
  CheckEquals(Ord(cgbViewBox), Ord(Shape.GeometryBox));
  CheckEquals(Ord(cfrNonZero), Ord(Shape.FillRule));
  CheckEquals('M 0 0 L 50 50 Z', string(Shape.PathData));

  // Empty path string is syntactically valid
  CheckTrue(TSvgClipShape.TryParse('path("")', Shape), 'empty quoted path string should parse');
  CheckEquals(Ord(cskPath), Ord(Shape.Kind));
  CheckEquals('', string(Shape.PathData));

  // Invalid path() inputs must fail
  CheckFalse(TSvgClipShape.TryParse('path()', Shape), 'empty path() without string should fail');
  CheckFalse(TSvgClipShape.TryParse('path(evenodd)', Shape), 'fill-rule without string should fail');
  CheckFalse(TSvgClipShape.TryParse('path(evenodd,)', Shape), 'fill-rule with empty string arg should fail');
  CheckFalse(TSvgClipShape.TryParse('path(M 0 0 L 10 10)', Shape), 'unquoted path data should fail');
  CheckFalse(TSvgClipShape.TryParse('path(''M 0 0")', Shape), 'mismatched quotes should fail');
  CheckFalse(TSvgClipShape.TryParse('path(invalid, ''M 0 0'')', Shape), 'unknown fill-rule should fail');
  CheckFalse(TSvgClipShape.TryParse('path(''M 0 0'' ''M 1 1'')', Shape), 'multiple strings should fail');
  CheckFalse(TSvgClipShape.TryParse('path(''M 0 0''', Shape), 'unclosed paren should fail');
end;

procedure TTestSvgTypes.TestSvgTextDecorationParse;
var
  Deco: TSvgTextDecorations;
begin
  // Single values
  CheckTrue(TryParseSvgTextDecoration('none', Deco));
  CheckTrue(Deco = []);

  CheckTrue(TryParseSvgTextDecoration('underline', Deco));
  CheckTrue(Deco = [tdUnderline]);

  CheckTrue(TryParseSvgTextDecoration('overline', Deco));
  CheckTrue(Deco = [tdOverline]);

  CheckTrue(TryParseSvgTextDecoration('line-through', Deco));
  CheckTrue(Deco = [tdLineThrough]);

  CheckTrue(TryParseSvgTextDecoration('blink', Deco));
  CheckTrue(Deco = []);

  // Multiple space-separated values (and case-insensitivity / extra whitespace)
  CheckTrue(TryParseSvgTextDecoration('  underline   overline  line-through  ', Deco));
  CheckTrue(Deco = [tdUnderline, tdOverline, tdLineThrough]);

  CheckTrue(TryParseSvgTextDecoration('UNDERLINE blink', Deco));
  CheckTrue(Deco = [tdUnderline]);

  // Invalid values: comma-separated, concatenated, empty, mixed with none, unknown
  CheckFalse(TryParseSvgTextDecoration('', Deco), 'empty string should fail');
  CheckFalse(TryParseSvgTextDecoration('   ', Deco), 'whitespace-only should fail');
  CheckFalse(TryParseSvgTextDecoration('underline,overline,line-through', Deco), 'comma-separated list must fail');
  CheckFalse(TryParseSvgTextDecoration('underlineoverlineline-through', Deco), 'no spaces must fail');
  CheckFalse(TryParseSvgTextDecoration('none underline', Deco), 'none combined with line value must fail');
  CheckFalse(TryParseSvgTextDecoration('underline invalid', Deco), 'unknown token must fail');

  // ParseSvgTextDecoration falls back to [] on invalid input
  CheckTrue(ParseSvgTextDecoration('underline,overline') = []);
  CheckTrue(ParseSvgTextDecoration('underline overline') = [tdUnderline, tdOverline]);
end;

initialization
{$IFDEF FPC}
  RegisterTest('', TTestSvgTypes.Suite);
{$ELSE}
  RegisterTest(TTestSvgTypes.Suite);
{$ENDIF}

end.
