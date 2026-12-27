unit GR32.Tests.SVG.Tree;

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

{$WARN IMPLICIT_STRING_CAST OFF}

uses
{$IFDEF FPC}
  fpcunit, testregistry,
{$ELSE}
  TestFramework,
{$ENDIF}
  SysUtils, Classes,
  GR32, GR32_Transforms, GR32_Polygons,
  GR32.SVG.Types, GR32.SVG.Tree;

type
  TTestSvgTree = class(TTestCase)
  published
    procedure TestNodeHierarchy;
    procedure TestPrimitiveShapeConverters;
    procedure TestTransformParsing;
    procedure TestXmlParsingContainer;
    procedure TestFillAndStrokeParsing;
    procedure TestNonSelfClosingElements;
    procedure TestCyclicUseProtection;
    procedure TestPatternParsingAndInheritance;
    procedure TestDocTypeParsing;
    procedure TestUseNodeStyleInheritance;
    procedure TestStrokeDashArrayAndOffsetParsing;
    procedure TestMarkerParsingAndTreeStructure;
    procedure TestGetObjectBoundingBox;
    procedure TestVisibilityVsDisplayBoundingBox;
    procedure TestResolvedReferencesInTree;
    procedure TestMixBlendModeAndIsolationParsing;
    procedure TestSymbolParsingAndUseResolution;
    procedure TestFilterASTAndReferenceResolution;
    procedure TestFeDropShadowParsingAndResolution;
    procedure TestFeTurbulenceParsingAndResolution;
    procedure TestFeMorphologyParsingAndResolution;
    procedure TestFeDisplacementMapParsingAndResolution;
    procedure TestFeConvolveMatrixParsingAndResolution;
    procedure TestFeImageParsingAndResolution;
    procedure TestPrimitiveShapePercentageUnits;
    procedure TestTextAndTSpanParsing;
    procedure TestTextAreaParsing;
    procedure TestTextRotationParsing;
    procedure TestTextPathParsingAndResolution;
    procedure TestImageNodeParsingAndAttributes;
    procedure TestSwitchNodeAndConditionalProcessing;
    procedure TestContainerFontInheritance;
    procedure TestDefSingularTagParsing;
    procedure TestFontShorthandParsing;
    procedure TestNamespacedSvgParsing;
    procedure TestNestedSvgIdResolutionAndCurrentColor;
    procedure TestDocumentCurrentColorProperty;
    procedure TestTextLineBreaksAndLeadingSpaces;
    procedure TestMarkerAttributeShorthandIgnored;
    procedure TestDisplayNoneOnMarkerAndAncestor;
    procedure TestPathEmLengthInheritedFontSize;
    procedure TestSmallRadiusCirclePolygonization;
    procedure TestVisibilityInheritanceAndCss;
    procedure TestWhiteSpaceParsingAndInheritance;
    procedure TestXmlSpaceAndMixedTSpanWhitespace;
    procedure TestTextAreaWhiteSpaceModes;
    procedure TestKerningAndFontKerningParsingAndInheritance;
    procedure TestClipPathCircleParsing;
    procedure TestClipPathEllipseParsing;
    procedure TestClipPathRectParsing;
    procedure TestClipPathInsetParsing;
    procedure TestClipPathXywhParsing;
    procedure TestClipPathGeometryBoxParsing;
    procedure TestClipPathPolygonParsing;
    procedure TestClipPathPathParsing;
    procedure TestTextDecorationParsingAndResolution;
    procedure TestTextChildTransformIgnored;
    procedure TestFilterAndMaskTransformIgnored;
  end;

implementation

uses
  Types,
  GR32.SVG.Utf8,
  GR32.SVG.Path;

{ TTestSvgTree }

procedure TTestSvgTree.TestNodeHierarchy;
var
  docNode: TSvgDocumentNode;
  groupNode: TSvgGroupNode;
  pathNode: TSvgPathNode;
begin
  docNode := TSvgDocumentNode.Create(nil);
  try
    Check(docNode.Visible, 'Document node should be visible by default');
    CheckEquals(0, docNode.Children.Count);

    groupNode := TSvgGroupNode.Create(docNode);
    groupNode.ID := 'g1';
    docNode.AddChild(groupNode);

    CheckEquals(1, docNode.Children.Count);
    Check(groupNode.Parent = docNode, 'Group node parent should be docNode');

    pathNode := TSvgPathNode.Create(groupNode);
    pathNode.ID := 'p1';
    groupNode.AddChild(pathNode);

    CheckEquals(1, groupNode.Children.Count);
    Check(pathNode.Parent = groupNode, 'Path node parent should be groupNode');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestSmallRadiusCirclePolygonization;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  circleNode: TSvgPathNode;
  pts: TArrayOfArrayOfFloatPoint;
begin
  xml := '<svg viewBox="0 0 80 20">' +
         '  <symbol id="myDot" width="10" height="10" viewBox="0 0 2 2">' +
         '    <circle id="c1" cx="1" cy="1" r="1" />' +
         '  </symbol>' +
         '  <use href="#myDot" x="5" y="5" />' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    circleNode := TSvgPathNode(docNode.FindNodeById('c1'));
    Check(circleNode <> nil, 'c1 circle node should exist');
    pts := circleNode.GetPathData;
    Check(Length(pts) > 0, 'pts should not be empty');
    Check(Length(pts[0]) >= 6, Format('Circle with local radius=1.0 must generate at least 6 vertices (found %d)', [Length(pts[0])]));
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestPathEmLengthInheritedFontSize;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  rectNode: TSvgPathNode;
  pts: TArrayOfArrayOfFloatPoint;
begin
  xml := '<svg width="480" height="360">' +
         '  <g font-size="10px">' +
         '    <rect id="r1" x="20" y="60" width="20em" height="1"/>' +
         '  </g>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    rectNode := TSvgPathNode(docNode.FindNodeById('r1'));
    Check(rectNode <> nil, 'rectNode r1 should exist');
    CheckEquals(10.0, rectNode.GetFontSizePx, 1E-4, 'Rect node should inherit font-size 10px from parent <g>');

    pts := rectNode.GetPathData(FloatRect(0, 0, 480.0, 360.0));
    Check(Length(pts) > 0, 'pts should not be empty');
    CheckEquals(20.0, pts[0][0].X, 1E-4, 'Rect left edge X');
    CheckEquals(220.0, pts[0][1].X, 1E-4, 'Rect right edge (X + width) should be 20 + 200 = 220');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestTextAreaParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  textAreaNode: TSvgTextAreaNode;
  bbox: TFloatRect;
begin
  xml := '<svg width="200" height="200">' +
         '  <textArea id="ta1" x="10" y="20" width="100" height="80" font-family="Arial" font-size="14px" text-align="center" fill="black">' +
         '    First line<tbreak/>Second line' +
         '  </textArea>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    textAreaNode := TSvgTextAreaNode(docNode.FindNodeById('ta1'));
    Check(textAreaNode <> nil, 'textAreaNode ta1 should exist');
    CheckEquals('textarea', textAreaNode.ElementTag);
    CheckEquals(10.0, textAreaNode.X.Value, 1E-4);
    CheckEquals(20.0, textAreaNode.Y.Value, 1E-4);
    CheckEquals(100.0, textAreaNode.Width.Value, 1E-4);
    CheckEquals(80.0, textAreaNode.Height.Value, 1E-4);
    CheckEquals('Arial', textAreaNode.FontFamily);
    CheckEquals(14.0, textAreaNode.FontSize.Value, 1E-4);
    CheckEquals(Ord(taHorCenter), Ord(textAreaNode.TextAlign));
    CheckEquals('First line' + #10 + 'Second line', textAreaNode.TextContent);

    bbox := textAreaNode.GetObjectBoundingBox;
    CheckEquals(10.0, bbox.Left, 1E-4);
    CheckEquals(20.0, bbox.Top, 1E-4);
    CheckEquals(110.0, bbox.Right, 1E-4);
    CheckEquals(100.0, bbox.Bottom, 1E-4);
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestFeImageParsingAndResolution;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  filterNode: TSvgFilterNode;
  feImgNode, feImgClone: TSvgFeImageNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <filter id="f_img">' +
         '      <feImage href="#source_rect" preserveAspectRatio="xMidYMid meet" result="img1"/>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect id="source_rect" x="10" y="10" width="40" height="40" fill="red"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    docNode.Resolve;
    filterNode := TSvgFilterNode(docNode.FindNodeById('f_img'));
    Check(filterNode <> nil, 'f_img filter should exist');
    CheckEquals(1, filterNode.Children.Count);
    Check(filterNode.Children[0] is TSvgFeImageNode, 'Child should be TSvgFeImageNode');

    feImgNode := TSvgFeImageNode(filterNode.Children[0]);
    CheckEquals('#source_rect', feImgNode.Href, 'Href should match #source_rect');
    CheckEquals('img1', feImgNode.ResultName, 'ResultName should be img1');
    Check(feImgNode.PreserveAspectRatio.Align = saXMidYMid, 'Align should be saXMidYMid');
    Check(feImgNode.ResolvedTargetNode <> nil, 'ResolvedTargetNode should be resolved');
    CheckEquals('source_rect', feImgNode.ResolvedTargetNode.Id, 'ResolvedTargetNode Id should be source_rect');

    feImgClone := TSvgFeImageNode(feImgNode.Clone(nil));
    try
      CheckEquals('#source_rect', feImgClone.Href, 'Cloned Href should match');
      CheckEquals('img1', feImgClone.ResultName, 'Cloned ResultName should match');
    finally
      feImgClone.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestFeConvolveMatrixParsingAndResolution;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  filterDefault, filterExplicit: TSvgFilterNode;
  convDefault, convExplicit, convClone: TSvgFeConvolveMatrixNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <filter id="f_default">' +
         '      <feConvolveMatrix/>' +
         '    </filter>' +
         '    <filter id="f_explicit">' +
         '      <feConvolveMatrix order="3 3" kernelMatrix="0 -1 0 -1 5 -1 0 -1 0" divisor="1" bias="0.1" targetX="1" targetY="1" edgeMode="wrap" kernelUnitLength="2 2" preserveAlpha="true" result="conv1"/>' +
         '    </filter>' +
         '  </defs>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    filterDefault := TSvgFilterNode(docNode.FindNodeById('f_default'));
    Check(filterDefault <> nil, 'f_default filter should exist');
    CheckEquals(1, filterDefault.Children.Count);
    Check(filterDefault.Children[0] is TSvgFeConvolveMatrixNode);

    convDefault := TSvgFeConvolveMatrixNode(filterDefault.Children[0]);
    CheckEquals(3, convDefault.OrderX, 'Default orderX should be 3');
    CheckEquals(3, convDefault.OrderY, 'Default orderY should be 3');
    CheckEquals(1, convDefault.EffectiveTargetX, 'Default targetX should be 1');
    CheckEquals(1, convDefault.EffectiveTargetY, 'Default targetY should be 1');
    Check(convDefault.EdgeMode = emDuplicate, 'Default edgeMode should be emDuplicate');
    CheckFalse(convDefault.PreserveAlpha, 'Default preserveAlpha should be false');

    filterExplicit := TSvgFilterNode(docNode.FindNodeById('f_explicit'));
    Check(filterExplicit <> nil, 'f_explicit filter should exist');
    CheckEquals(1, filterExplicit.Children.Count);

    convExplicit := TSvgFeConvolveMatrixNode(filterExplicit.Children[0]);
    CheckEquals(3, convExplicit.OrderX, 'OrderX should be 3');
    CheckEquals(3, convExplicit.OrderY, 'OrderY should be 3');
    CheckEquals(9, Length(convExplicit.KernelMatrix), 'KernelMatrix length should be 9');
    CheckEquals(5.0, convExplicit.KernelMatrix[4], 1E-4, 'KernelMatrix center should be 5.0');
    CheckEquals(1.0, convExplicit.Divisor, 1E-4, 'Divisor should be 1.0');
    CheckEquals(0.1, convExplicit.Bias, 1E-4, 'Bias should be 0.1');
    CheckEquals(1, convExplicit.EffectiveTargetX, 'TargetX should be 1');
    CheckEquals(1, convExplicit.EffectiveTargetY, 'TargetY should be 1');
    Check(convExplicit.EdgeMode = emWrap, 'EdgeMode should be emWrap');
    CheckEquals(2.0, convExplicit.KernelUnitLengthX, 1E-4, 'KernelUnitLengthX should be 2.0');
    CheckEquals(2.0, convExplicit.KernelUnitLengthY, 1E-4, 'KernelUnitLengthY should be 2.0');
    CheckTrue(convExplicit.PreserveAlpha, 'PreserveAlpha should be true');
    CheckEquals('conv1', convExplicit.ResultName);

    convClone := TSvgFeConvolveMatrixNode(convExplicit.Clone(nil));
    try
      CheckEquals(3, convClone.OrderX, 'Cloned OrderX should be 3');
      CheckEquals(9, Length(convClone.KernelMatrix), 'Cloned KernelMatrix length should be 9');
      CheckEquals(0.1, convClone.Bias, 1E-4, 'Cloned Bias should be 0.1');
      Check(convClone.EdgeMode = emWrap, 'Cloned EdgeMode should be emWrap');
      CheckTrue(convClone.PreserveAlpha, 'Cloned PreserveAlpha should be true');
    finally
      convClone.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestFeDisplacementMapParsingAndResolution;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  filterDefault, filterExplicit: TSvgFilterNode;
  dispDefault, dispExplicit, dispClone: TSvgFeDisplacementMapNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <filter id="f_default">' +
         '      <feDisplacementMap/>' +
         '    </filter>' +
         '    <filter id="f_explicit">' +
         '      <feDisplacementMap in="SourceGraphic" in2="turb" scale="25.5" xChannelSelector="R" yChannelSelector="G" result="disp1"/>' +
         '    </filter>' +
         '  </defs>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    filterDefault := TSvgFilterNode(docNode.FindNodeById('f_default'));
    Check(filterDefault <> nil, 'f_default filter should exist');
    CheckEquals(1, filterDefault.Children.Count);
    Check(filterDefault.Children[0] is TSvgFeDisplacementMapNode);

    dispDefault := TSvgFeDisplacementMapNode(filterDefault.Children[0]);
    CheckEquals(0.0, dispDefault.Scale, 1E-4, 'Default scale should be 0.0');
    Check(dispDefault.XChannelSelector = csA, 'Default xChannelSelector should be csA');
    Check(dispDefault.YChannelSelector = csA, 'Default yChannelSelector should be csA');

    filterExplicit := TSvgFilterNode(docNode.FindNodeById('f_explicit'));
    Check(filterExplicit <> nil, 'f_explicit filter should exist');
    CheckEquals(1, filterExplicit.Children.Count);

    dispExplicit := TSvgFeDisplacementMapNode(filterExplicit.Children[0]);
    CheckEquals(25.5, dispExplicit.Scale, 1E-4, 'Scale should be 25.5');
    Check(dispExplicit.XChannelSelector = csR, 'xChannelSelector should be csR');
    Check(dispExplicit.YChannelSelector = csG, 'yChannelSelector should be csG');
    CheckEquals('disp1', dispExplicit.ResultName);

    dispClone := TSvgFeDisplacementMapNode(dispExplicit.Clone(nil));
    try
      CheckEquals(25.5, dispClone.Scale, 1E-4, 'Cloned scale should be 25.5');
      Check(dispClone.XChannelSelector = csR, 'Cloned xChannelSelector should be csR');
      Check(dispClone.YChannelSelector = csG, 'Cloned yChannelSelector should be csG');
    finally
      dispClone.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestFeMorphologyParsingAndResolution;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  filterDefault, filterExplicit: TSvgFilterNode;
  mDefault, mExplicit, mClone: TSvgFeMorphologyNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <filter id="f_default">' +
         '      <feMorphology/>' +
         '    </filter>' +
         '    <filter id="f_explicit">' +
         '      <feMorphology operator="dilate" radius="5 10"/>' +
         '    </filter>' +
         '  </defs>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    filterDefault := TSvgFilterNode(docNode.FindNodeById('f_default'));
    Check(filterDefault <> nil, 'f_default filter should exist');
    CheckEquals(1, filterDefault.Children.Count);
    Check(filterDefault.Children[0] is TSvgFeMorphologyNode);

    mDefault := TSvgFeMorphologyNode(filterDefault.Children[0]);
    Check(mDefault.MorphologyOperator = moErode, 'Default operator should be moErode');
    CheckEquals(0.0, mDefault.RadiusX, 1E-4, 'Default radiusX should be 0');
    CheckEquals(0.0, mDefault.RadiusY, 1E-4, 'Default radiusY should be 0');

    filterExplicit := TSvgFilterNode(docNode.FindNodeById('f_explicit'));
    Check(filterExplicit <> nil, 'f_explicit filter should exist');
    CheckEquals(1, filterExplicit.Children.Count);

    mExplicit := TSvgFeMorphologyNode(filterExplicit.Children[0]);
    Check(mExplicit.MorphologyOperator = moDilate, 'Explicit operator should be moDilate');
    CheckEquals(5.0, mExplicit.RadiusX, 1E-4, 'RadiusX should be 5');
    CheckEquals(10.0, mExplicit.RadiusY, 1E-4, 'RadiusY should be 10');

    mClone := TSvgFeMorphologyNode(mExplicit.Clone(nil));
    try
      Check(mClone.MorphologyOperator = moDilate, 'Cloned operator should be moDilate');
      CheckEquals(5.0, mClone.RadiusX, 1E-4, 'Cloned radiusX should be 5');
      CheckEquals(10.0, mClone.RadiusY, 1E-4, 'Cloned radiusY should be 10');
    finally
      mClone.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestDefSingularTagParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  defsNode: TSvgNode;
  useNode1, useNode2: TSvgUseNode;
begin
  xml := '<svg viewBox="0 0 32 16">' +
         '  <def>' +
         '    <circle id="circ" cx="8" cy="8" r="5" fill="none"/>' +
         '  </def>' +
         '  <use id="u1" href="#circ" stroke="green" stroke-width="0.25"/>' +
         '  <use id="u2" href="#circ" transform="translate(16)" stroke="green" stroke-width="1.0"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    defsNode := docNode.FindNodeById('circ');
    Check(defsNode <> nil, 'Circle element inside singular <def> tag should be registered in ID table');

    useNode1 := TSvgUseNode(docNode.FindNodeById('u1'));
    Check(useNode1 <> nil, 'u1 should exist');
    CheckEquals(1, useNode1.Children.Count, 'u1 should expand child referenced from <def>');

    useNode2 := TSvgUseNode(docNode.FindNodeById('u2'));
    Check(useNode2 <> nil, 'u2 should exist');
    CheckEquals(1, useNode2.Children.Count, 'u2 should expand child referenced from <def>');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestNamespacedSvgParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  groupNode: TSvgGroupNode;
  pathNode: TSvgPathNode;
begin
  xml := '<svg:svg width="681" height="779" xmlns:svg="http://www.w3.org/2000/svg">' +
         '  <svg:defs id="defs26"/>' +
         '  <svg:g id="Layer_1">' +
         '    <svg:path id="path7" d="M 510.167 144.833 C 470.417 120.083 432.917 110.333 395.417 85.583 Z" fill="#00598e"/>' +
         '  </svg:g>' +
         '</svg:svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil when parsing namespaced SVG XML');
  try
    CheckEquals(681.0, docNode.Width.Value, 1E-4);
    CheckEquals(779.0, docNode.Height.Value, 1E-4);
    CheckEquals(2, docNode.Children.Count, 'docNode should contain defs and g children');

    groupNode := TSvgGroupNode(docNode.FindNodeById('Layer_1'));
    Check(groupNode <> nil, 'Layer_1 group node should exist');
    CheckEquals(1, groupNode.Children.Count, 'Layer_1 group should contain path child');

    pathNode := TSvgPathNode(docNode.FindNodeById('path7'));
    Check(pathNode <> nil, 'path7 node should exist');
    Check(pathNode.PathCommands.Count > 0, 'path7 node should have non-empty PathCommands');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestFontShorthandParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  text1, text2, text3: TSvgTextNode;
begin
  xml := '<svg width="200" height="100">' +
         '  <text id="t1" x="10" y="20" font="italic bold 20px/1.2 &quot;Courier New&quot;, monospace">Inline Font</text>' +
         '  <text id="t2" x="10" y="40" style="font: small-caps 700 24px Arial;">Style Font</text>' +
         '  <text id="t3" x="10" y="60" font="small Times New Roman">Keyword Size</text>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    text1 := TSvgTextNode(docNode.FindNodeById('t1'));
    Check(text1 <> nil, 'textNode t1 should exist');
    // According to W3C SVG 1.1 Specification Section 6.2:
    // "Shorthand properties cannot be used as presentation attributes."
    CheckNotEquals('italic', text1.FontStyle);
    CheckNotEquals('bold', text1.FontWeight);
    CheckNotEquals(20.0, text1.FontSize.Value, 1E-4);
    CheckNotEquals('"Courier New", monospace', text1.FontFamily);

    text2 := TSvgTextNode(docNode.FindNodeById('t2'));
    Check(text2 <> nil, 'textNode t2 should exist');
    CheckEquals('700.0', text2.FontWeight);
    CheckEquals(24.0, text2.FontSize.Value, 1E-4);

    // According to W3C SVG 1.1 Specification Section 6.2:
    // "Shorthand properties cannot be used as presentation attributes."
    text3 := TSvgTextNode(docNode.FindNodeById('t3'));
    Check(text3 <> nil, 'textNode t3 should exist');
    CheckNotEquals(13.0, text3.FontSize.Value, 1E-4);
    CheckNotEquals('Times New Roman', text3.FontFamily);
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestFeTurbulenceParsingAndResolution;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  filterNode: TSvgFilterNode;
  turbNode1, turbNode2: TSvgFeTurbulenceNode;
  clonedNode: TSvgFeTurbulenceNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <filter id="f1">' +
         '      <feTurbulence id="t1" type="turbulence" baseFrequency="0.05 0.1" numOctaves="3" seed="5" stitchTiles="stitch" result="turb1"/>' +
         '      <feTurbulence id="t2" type="fractalNoise" baseFrequency="0.02" numOctaves="1" seed="0" stitchTiles="noStitch"/>' +
         '    </filter>' +
         '  </defs>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    filterNode := TSvgFilterNode(docNode.FindNodeById('f1'));
    Check(filterNode <> nil, 'filterNode "f1" should exist');
    CheckEquals(2, filterNode.Children.Count, 'Filter should contain 2 child nodes');

    turbNode1 := TSvgFeTurbulenceNode(docNode.FindNodeById('t1'));
    Check(turbNode1 <> nil, 'turbNode1 should exist');
    CheckEquals(Ord(ttTurbulence), Ord(turbNode1.TurbulenceType), 'turbNode1 type should be turbulence');
    CheckEquals(0.05, turbNode1.BaseFrequencyX, 1E-4);
    CheckEquals(0.1, turbNode1.BaseFrequencyY, 1E-4);
    CheckEquals(3, turbNode1.NumOctaves);
    CheckEquals(5.0, turbNode1.Seed, 1E-4);
    CheckEquals(Ord(stStitch), Ord(turbNode1.StitchTiles), 'turbNode1 stitchTiles should be stitch');
    CheckEquals('turb1', turbNode1.ResultName);

    turbNode2 := TSvgFeTurbulenceNode(docNode.FindNodeById('t2'));
    Check(turbNode2 <> nil, 'turbNode2 should exist');
    CheckEquals(Ord(ttFractalNoise), Ord(turbNode2.TurbulenceType), 'turbNode2 type should be fractalNoise');
    CheckEquals(0.02, turbNode2.BaseFrequencyX, 1E-4);
    CheckEquals(0.02, turbNode2.BaseFrequencyY, 1E-4);
    CheckEquals(1, turbNode2.NumOctaves);
    CheckEquals(0.0, turbNode2.Seed, 1E-4);
    CheckEquals(Ord(stNoStitch), Ord(turbNode2.StitchTiles), 'turbNode2 stitchTiles should be noStitch');

    clonedNode := TSvgFeTurbulenceNode(turbNode1.Clone(nil));
    try
      CheckEquals(Ord(ttTurbulence), Ord(clonedNode.TurbulenceType));
      CheckEquals(0.05, clonedNode.BaseFrequencyX, 1E-4);
      CheckEquals(0.1, clonedNode.BaseFrequencyY, 1E-4);
      CheckEquals(3, clonedNode.NumOctaves);
      CheckEquals(5.0, clonedNode.Seed, 1E-4);
      CheckEquals(Ord(stStitch), Ord(clonedNode.StitchTiles));
    finally
      clonedNode.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestFeDropShadowParsingAndResolution;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  filterNode1, filterNode2: TSvgFilterNode;
  dsNodeDefault, dsNodeExplicit: TSvgFeDropShadowNode;
  rectNode: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <filter id="f_default">' +
         '      <feDropShadow/>' +
         '    </filter>' +
         '    <filter id="f_explicit">' +
         '      <feDropShadow dx="3" dy="5" stdDeviation="4.5" flood-color="red" flood-opacity="0.6" result="ds_res"/>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect id="r1" x="10" y="10" width="50" height="50" filter="url(#f_explicit)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    filterNode1 := TSvgFilterNode(docNode.FindNodeById('f_default'));
    Check(filterNode1 <> nil, 'filterNode f_default should exist');
    CheckEquals(1, filterNode1.Children.Count, 'Filter should contain 1 child node');
    Check(filterNode1.Children[0] is TSvgFeDropShadowNode, 'Child should be TSvgFeDropShadowNode');

    dsNodeDefault := TSvgFeDropShadowNode(filterNode1.Children[0]);
    CheckEquals(2.0, dsNodeDefault.Dx, 1E-4, 'Default dx should be 2');
    CheckEquals(2.0, dsNodeDefault.Dy, 1E-4, 'Default dy should be 2');
    CheckEquals(2.0, dsNodeDefault.StdDeviationX, 1E-4, 'Default stdDeviationX should be 2');
    CheckEquals(2.0, dsNodeDefault.StdDeviationY, 1E-4, 'Default stdDeviationY should be 2');
    CheckEquals(clBlack32, dsNodeDefault.FloodColor.Color, 'Default flood-color should be black');
    CheckEquals(1.0, dsNodeDefault.FloodOpacity, 1E-4, 'Default flood-opacity should be 1');

    filterNode2 := TSvgFilterNode(docNode.FindNodeById('f_explicit'));
    Check(filterNode2 <> nil, 'filterNode f_explicit should exist');
    Check(filterNode2.Children[0] is TSvgFeDropShadowNode, 'Child should be TSvgFeDropShadowNode');

    dsNodeExplicit := TSvgFeDropShadowNode(filterNode2.Children[0]);
    CheckEquals(3.0, dsNodeExplicit.Dx, 1E-4, 'Explicit dx should be 3');
    CheckEquals(5.0, dsNodeExplicit.Dy, 1E-4, 'Explicit dy should be 5');
    CheckEquals(4.5, dsNodeExplicit.StdDeviationX, 1E-4, 'Explicit stdDeviationX should be 4.5');
    CheckEquals(4.5, dsNodeExplicit.StdDeviationY, 1E-4, 'Explicit stdDeviationY should be 4.5');
    CheckEquals(clRed32, dsNodeExplicit.FloodColor.Color, 'Explicit flood-color should be red');
    CheckEquals(0.6, dsNodeExplicit.FloodOpacity, 1E-4, 'Explicit flood-opacity should be 0.6');
    CheckEquals('ds_res', dsNodeExplicit.ResultName, 'Explicit result should be ds_res');

    rectNode := docNode.FindNodeById('r1');
    Check(rectNode <> nil, 'rectNode r1 should exist');
    Check(rectNode.ResolvedFilter <> nil, 'ResolvedFilter on rectNode should be resolved');
    CheckEquals('f_explicit', rectNode.ResolvedFilter.ID);
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestTextRotationParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  textNode: TSvgTextNode;
  tspanNode: TSvgTSpanNode;
begin
  xml := '<svg width="200" height="100">' +
         '  <text id="t1" x="10" y="20" rotate="-45">' +
         '    Hello' +
         '    <tspan id="ts1" rotate="-10 -20 30">World</tspan>' +
         '  </text>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    textNode := TSvgTextNode(docNode.FindNodeById('t1'));
    Check(textNode <> nil, 'textNode t1 should exist');
    CheckEquals(1, Length(textNode.Rotate));
    CheckEquals(-45.0, textNode.Rotate[0], 1E-4);

    tspanNode := TSvgTSpanNode(docNode.FindNodeById('ts1'));
    Check(tspanNode <> nil, 'tspanNode ts1 should exist');
    CheckEquals(3, Length(tspanNode.Rotate));
    CheckEquals(-10.0, tspanNode.Rotate[0], 1E-4);
    CheckEquals(-20.0, tspanNode.Rotate[1], 1E-4);
    CheckEquals(30.0, tspanNode.Rotate[2], 1E-4);
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestTextPathParsingAndResolution;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  textPathNode, textPathNode2: TSvgTextPathNode;
begin
  xml := '<svg width="200" height="100">' +
         '  <defs>' +
         '    <path id="path1" d="M 10 50 Q 50 10 90 50"/>' +
         '  </defs>' +
         '  <text>' +
         '    <textPath id="tp1" href="#path1" startOffset="10px" textLength="150px" lengthAdjust="spacingAndGlyphs">Text on path</textPath>' +
         '    <textPath id="tp2" href="#path1" textLength="80px" lengthAdjust="spacing">Text 2</textPath>' +
         '  </text>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    textPathNode := TSvgTextPathNode(docNode.FindNodeById('tp1'));
    Check(textPathNode <> nil, 'textPathNode tp1 should exist');
    CheckEquals('#path1', textPathNode.Href);
    CheckEquals(10.0, textPathNode.StartOffset.Value, 1E-4);
    Check(textPathNode.HasTextLength, 'tp1 should have textLength');
    CheckEquals(150.0, textPathNode.TextLength.Value, 1E-4);
    Check(textPathNode.LengthAdjust = laSpacingAndGlyphs, 'tp1 lengthAdjust should be spacingAndGlyphs');
    CheckEquals('Text on path', textPathNode.TextContent);
    Check(textPathNode.ResolvedPathNode <> nil, 'ResolvedPathNode should be resolved');
    CheckEquals('path1', textPathNode.ResolvedPathNode.ID);

    textPathNode2 := TSvgTextPathNode(docNode.FindNodeById('tp2'));
    Check(textPathNode2 <> nil, 'textPathNode tp2 should exist');
    Check(textPathNode2.HasTextLength, 'tp2 should have textLength');
    CheckEquals(80.0, textPathNode2.TextLength.Value, 1E-4);
    Check(textPathNode2.LengthAdjust = laSpacing, 'tp2 lengthAdjust should be spacing');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestContainerFontInheritance;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  textNode: TSvgTextNode;
begin
  xml := '<svg width="200" height="100" font-family="Noto Sans" font-size="64px">' +
         '  <text id="t1" x="10" y="20">Inherited Font</text>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    textNode := TSvgTextNode(docNode.FindNodeById('t1'));
    Check(textNode <> nil, 'textNode t1 should exist');
    CheckEquals('Noto Sans', textNode.FontFamily, 'Text node should inherit font-family from root <svg>');
    CheckEquals(64.0, textNode.FontSize.Value, 1E-4, 'Text node should inherit font-size from root <svg>');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestTextAndTSpanParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  textNode: TSvgTextNode;
  tspanNode: TSvgTSpanNode;
begin
  xml := '<svg width="200" height="100">' +
         '  <text id="t1" x="10" y="20" dx="2" dy="4" font-family="Arial" font-size="16px" font-weight="bold" font-style="italic" text-anchor="middle" fill="black">' +
         '    Hello'#10 +
         '    <tspan id="ts1" dx="5" fill="red" text-anchor="end">World</tspan>' +
         '  </text>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    textNode := TSvgTextNode(docNode.FindNodeById('t1'));
    Check(textNode <> nil, 'textNode t1 should exist');
    CheckEquals(10.0, textNode.X.Value, 1E-4);
    CheckEquals(20.0, textNode.Y.Value, 1E-4);
    CheckEquals(2.0, textNode.Dx.Value, 1E-4);
    CheckEquals(4.0, textNode.Dy.Value, 1E-4);
    CheckEquals('Arial', textNode.FontFamily);
    CheckEquals(16.0, textNode.FontSize.Value, 1E-4);
    CheckEquals('bold', textNode.FontWeight);
    CheckEquals('italic', textNode.FontStyle);
    CheckEquals(Ord(taMiddle), Ord(textNode.TextAnchor));
    CheckEquals('Hello ', textNode.TextContent);
    CheckEquals(1, textNode.Children.Count, 'textNode should contain 1 tspan child');

    tspanNode := TSvgTSpanNode(textNode.Children[0]);
    Check(tspanNode <> nil, 'tspanNode ts1 should exist');
    CheckEquals('ts1', tspanNode.ID);
    CheckEquals(5.0, tspanNode.Dx.Value, 1E-4);
    CheckEquals('World', tspanNode.TextContent);
    CheckEquals(clRed32, tspanNode.Fill.Color.Color);
    CheckEquals(Ord(taEnd), Ord(tspanNode.TextAnchor));
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestSwitchNodeAndConditionalProcessing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  switchNode: TSvgSwitchNode;
begin
  // 1. Feature keyword dictionary tests
  Check(IsSupportedSvgFeature('http://www.w3.org/TR/SVG11/feature#SVG'), 'Standard SVG feature URI should be supported');
  Check(IsSupportedSvgFeature('http://www.w3.org/TR/SVG11/feature#Shape'), 'Shape feature URI should be supported');
  Check(IsSupportedSvgFeature('org.w3c.svg.static'), 'Static feature URI should be supported');
  Check(not IsSupportedSvgFeature('http://www.w3.org/TR/SVG11/feature#Animation'), 'Animation feature URI should evaluate to unsupported');
  Check(not IsSupportedSvgFeature('http://invalid.feature/uri'), 'Unknown feature URI should evaluate to unsupported');

  // 2. Language matching tests
  Check(MatchLanguageTag('en-US', 'en'), 'Language range "en" should match system tag "en-US"');
  Check(MatchLanguageTag('en-US', 'en-US'), 'Language range "en-US" should match system tag "en-US"');
  Check(not MatchLanguageTag('en-US', 'fr'), 'Language range "fr" should not match system tag "en-US"');

  // 3. Switch node AST parsing and selection test
  xml := '<svg width="200" height="200">' +
         '  <switch id="sw1">' +
         '    <rect id="r_lang_fr" x="0" y="0" width="10" height="10" fill="blue" systemLanguage="fr"/>' +
         '    <rect id="r_feat_invalid" x="0" y="0" width="10" height="10" fill="yellow" requiredFeatures="http://invalid.feature"/>' +
         '    <rect id="r_lang_en" x="0" y="0" width="10" height="10" fill="green" systemLanguage="en"/>' +
         '    <rect id="r_default" x="0" y="0" width="10" height="10" fill="red"/>' +
         '  </switch>' +
         '</svg>';

  // System language is default 'en' -> Stage 2 normalization selects r_lang_en while retaining all children in FChildren
  SetSystemLanguage('en');
  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    switchNode := TSvgSwitchNode(docNode.FindNodeById('sw1'));
    Check(switchNode <> nil, 'switchNode sw1 should exist');
    Check(switchNode is TSvgSwitchNode, 'sw1 should be a TSvgSwitchNode instance');
    CheckEquals(4, switchNode.Children.Count, 'All children should be retained in FChildren');
    Check(switchNode.SelectedChild <> nil, 'SelectedChild should be assigned');
    CheckEquals('r_lang_en', switchNode.SelectedChild.ID, 'Selected child pointer should be r_lang_en');
  finally
    docNode.Free;
  end;

  // System language is 'fr' -> Stage 2 normalization selects r_lang_fr while retaining all children in FChildren
  SetSystemLanguage('fr');
  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    switchNode := TSvgSwitchNode(docNode.FindNodeById('sw1'));
    Check(switchNode <> nil, 'switchNode sw1 should exist');
    CheckEquals(4, switchNode.Children.Count, 'All children should be retained in FChildren');
    Check(switchNode.SelectedChild <> nil, 'SelectedChild should be assigned');
    CheckEquals('r_lang_fr', switchNode.SelectedChild.ID, 'Selected child pointer should be r_lang_fr');
  finally
    docNode.Free;
  end;

  // System language is 'de' -> Stage 2 normalization falls back to r_default while retaining all children in FChildren
  SetSystemLanguage('de');
  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    switchNode := TSvgSwitchNode(docNode.FindNodeById('sw1'));
    Check(switchNode <> nil, 'switchNode sw1 should exist');
    CheckEquals(4, switchNode.Children.Count, 'All children should be retained in FChildren');
    Check(switchNode.SelectedChild <> nil, 'SelectedChild should be assigned');
    CheckEquals('r_default', switchNode.SelectedChild.ID, 'Selected child pointer should be r_default');
  finally
    SetSystemLanguage('en');
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestFilterASTAndReferenceResolution;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  filterNode: TSvgFilterNode;
  blurNode: TSvgFeGaussianBlurNode;
  cmNode: TSvgFeColorMatrixNode;
  offsetNode: TSvgFeOffsetNode;
  floodNode: TSvgFeFloodNode;
  tileNode: TSvgFeTileNode;
  rectNode: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <filter id="f1" x="-20%" y="-20%" width="140%" height="140%">' +
         '      <feGaussianBlur in="SourceGraphic" stdDeviation="3.5" result="blurRes"/>' +
         '      <feColorMatrix in="blurRes" type="saturate" values="2" result="cmRes"/>' +
         '      <feOffset in="cmRes" dx="5" dy="10" result="offRes"/>' +
         '      <feFlood flood-color="red" flood-opacity="0.8" result="floodRes"/>' +
         '      <feTile in="offRes" result="tileRes"/>' +
         '      <feMerge>' +
         '        <feMergeNode in="tileRes"/>' +
         '        <feMergeNode in="SourceGraphic"/>' +
         '      </feMerge>' +
         '    </filter>' +
         '  </defs>' +
         '  <rect id="r1" x="10" y="10" width="80" height="80" filter="url(#f1)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    filterNode := TSvgFilterNode(docNode.FindNodeById('f1'));
    Check(filterNode <> nil, 'filterNode "f1" should exist');
    Check(not filterNode.IsRenderable, 'Filter container node should not be renderable directly');
    CheckEquals(6, filterNode.Children.Count, 'Filter should contain 6 primitive child nodes');

    tileNode := TSvgFeTileNode(filterNode.Children[4]);
    Check(tileNode <> nil, 'tileNode should be instantiated as TSvgFeTileNode');
    CheckEquals('offRes', tileNode.In1);
    CheckEquals('tileRes', tileNode.ResultName);

    blurNode := TSvgFeGaussianBlurNode(filterNode.Children[0]);
    CheckEquals('SourceGraphic', blurNode.In1);
    CheckEquals(3.5, blurNode.StdDeviationX, 1E-4);
    CheckEquals(3.5, blurNode.StdDeviationY, 1E-4);
    CheckEquals('blurRes', blurNode.ResultName);

    cmNode := TSvgFeColorMatrixNode(filterNode.Children[1]);
    CheckEquals(Ord(cmSaturate), Ord(cmNode.MatrixType));
    CheckEquals(1, Length(cmNode.Values));
    CheckEquals(2.0, cmNode.Values[0], 1E-4);

    offsetNode := TSvgFeOffsetNode(filterNode.Children[2]);
    CheckEquals(5.0, offsetNode.Dx, 1E-4);
    CheckEquals(10.0, offsetNode.Dy, 1E-4);

    floodNode := TSvgFeFloodNode(filterNode.Children[3]);
    CheckEquals(clRed32, floodNode.FloodColor.Color);
    CheckEquals(0.8, floodNode.FloodOpacity, 1E-4);

    rectNode := docNode.FindNodeById('r1');
    Check(rectNode <> nil, 'rectNode "r1" should exist');
    CheckEquals('url(#f1)', rectNode.FilterID);
    Check(rectNode.ResolvedFilter <> nil, 'ResolvedFilter on rectNode should not be nil');
    CheckEquals('f1', rectNode.ResolvedFilter.ID);
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestUseNodeStyleInheritance;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  useNode: TSvgUseNode;
  clonedPath: TSvgNode;
begin
  xml := '<svg width="150" height="100">' +
         '  <g fill="grey">' +
         '    <path id="heart" d="M 10,30 A 20,20 0,0,1 50,30 A 20,20 0,0,1 90,30 Q 90,60 50,90 Q 10,60 10,30 z"/>' +
         '  </g>' +
         '  <use id="heart_use" href="#heart" fill="none" stroke="red"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    useNode := TSvgUseNode(docNode.FindNodeById('heart_use'));
    Check(useNode <> nil, 'heart_use node should exist');
    CheckEquals(1, useNode.Children.Count, 'useNode should contain 1 cloned child');

    clonedPath := useNode.Children[0];
    Check(clonedPath.Fill.Color.IsNone, 'Cloned path should inherit fill="none" from <use>');
    Check(not clonedPath.Stroke.Color.IsNone, 'Cloned path should inherit stroke="red" from <use>');
    CheckEquals(clRed32, clonedPath.Stroke.Color.Color, 'Cloned path stroke should be red');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestDocTypeParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
begin
  xml := '<?xml version="1.0" encoding="UTF-8"?>' +
         '<!DOCTYPE svg PUBLIC "-//W3C//DTD SVG 1.1//EN" "http://www.w3.org/Graphics/SVG/1.1/DTD/svg11.dtd">' +
         '<svg width="100" height="100">' +
         '  <rect x="0" y="0" width="10" height="10"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'ParseSvgXml should return a non-nil TSvgDocumentNode when input contains DOCTYPE');
  try
    CheckEquals(100.0, docNode.Width.Value, 1E-4);
    CheckEquals(100.0, docNode.Height.Value, 1E-4);
    CheckEquals(1, docNode.Children.Count, 'Document should parse root svg children successfully past DOCTYPE');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestPrimitiveShapeConverters;
var
  pts: TArrayOfArrayOfFloatPoint;
begin
  // Rect
  pts := CreateRectPath(10, 20, 100, 50, 0, 0);
  Check(Length(pts) > 0, 'Rect path should produce points');
  Check(Length(pts[0]) >= 4, 'Rect path should have at least 4 vertices');

  // Rounded Rect
  pts := CreateRectPath(10, 20, 100, 50, 5, 5);
  Check(Length(pts) > 0, 'Rounded rect path should produce points');

  // Circle
  pts := CreateCirclePath(50, 50, 25);
  Check(Length(pts) > 0, 'Circle path should produce points');

  // Ellipse
  pts := CreateEllipsePath(50, 50, 30, 20);
  Check(Length(pts) > 0, 'Ellipse path should produce points');

  // Line
  pts := CreateLinePath(0, 0, 100, 100);
  Check(Length(pts) > 0, 'Line path should produce points');
  CheckEquals(2, Length(pts[0]));

  // Polyline
  pts := ParsePolylinePath('10,10 20,20 30,10', False);
  Check(Length(pts) > 0, 'Polyline path should produce points');
  CheckEquals(3, Length(pts[0]));

  // Polygon
  pts := ParsePolylinePath('10,10 20,20 30,10', True);
  Check(Length(pts) > 0, 'Polygon path should produce points');
  CheckEquals(4, Length(pts[0])); // Closing path adds start point

  // Condensed Polyline (negative coordinates without spaces/commas)
  pts := ParsePolylinePath('270-225 300-245 320-225 340-245 280-280 390-280 420-240 280-185', False);
  Check(Length(pts) > 0, 'Condensed polyline path should produce points');
  CheckEquals(8, Length(pts[0]));
  CheckEquals(270.0, pts[0][0].X, 1E-4);
  CheckEquals(-225.0, pts[0][0].Y, 1E-4);
  CheckEquals(300.0, pts[0][1].X, 1E-4);
  CheckEquals(-245.0, pts[0][1].Y, 1E-4);

  // Condensed Polygon (negative coordinates with commas)
  pts := ParsePolylinePath('179-185,218-203,228-245,202-279,159-280,131-247,139-205', True);
  Check(Length(pts) > 0, 'Condensed polygon path should produce points');
  CheckEquals(8, Length(pts[0])); // 7 points + 1 closing point
  CheckEquals(179.0, pts[0][0].X, 1E-4);
  CheckEquals(-185.0, pts[0][0].Y, 1E-4);
  CheckEquals(218.0, pts[0][1].X, 1E-4);
  CheckEquals(-203.0, pts[0][1].Y, 1E-4);
end;

procedure TTestSvgTree.TestTransformParsing;
var
  mat: TFloatMatrix;
  pt, resPt: TFloatPoint;
  helper: TFloatMatrixHelper;
begin
  mat := ParseSvgTransform('translate(10, 20) scale(2, 3)');
  helper.Matrix := mat;

  pt := FloatPoint(5, 5);
  resPt := helper.TransformPoint(pt);

  // SVG transform list 'translate(10, 20) scale(2, 3)' applies scale first, then translate:
  // (5 * 2) + 10 = 20, (5 * 3) + 20 = 35
  CheckEquals(20.0, resPt.X, 1E-4);
  CheckEquals(35.0, resPt.Y, 1E-4);

  // Test complex multi-transform list: 'rotate(-10 50 100) translate(-36 45.5) skewX(40) scale(1 0.5)'
  mat := ParseSvgTransform('rotate(-10 50 100) translate(-36 45.5) skewX(40deg) scale(1 0.5)');
  helper.Matrix := mat;
  pt := FloatPoint(10, 30);
  resPt := helper.TransformPoint(pt);

  // Evaluate step by step right-to-left:
  // 1. scale(1, 0.5): (10, 30) -> (10, 15)
  // 2. skewX(40): tan(40deg) ≈ 0.8390996, x' = 10 + 15 * 0.8390996 = 22.586494, y' = 15
  // 3. translate(-36, 45.5): x' = 22.586494 - 36 = -13.413506, y' = 15 + 45.5 = 60.5
  // 4. rotate(-10deg, 50, 100):
  //    dx = -13.413506 - 50 = -63.413506, dy = 60.5 - 100 = -39.5
  //    rad = -10deg, cos(-10deg) ≈ 0.98480775, sin(-10deg) ≈ -0.17364818
  //    x'' = -63.413506 * cos - -39.5 * sin + 50 = -62.450125 - 6.859103 + 50 = -19.309228
  //    y'' = -63.413506 * sin + -39.5 * cos + 100 = 11.011642 - 38.899906 + 100 = 72.111736
  CheckEquals(-19.309228, resPt.X, 1E-3);
  CheckEquals(72.111736, resPt.Y, 1E-3);
end;

procedure TTestSvgTree.TestXmlParsingContainer;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  groupNode: TSvgGroupNode;
  rectNode, circleNode: TSvgPathNode;
begin
  xml := '<svg width="200" height="100" viewBox="0 0 200 100">' +
         '  <g id="main_group" opacity="0.75">' +
         '    <rect x="10" y="20" width="50" height="30"/>' +
         '    <circle cx="100" cy="50" r="25"/>' +
         '  </g>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'ParseSvgXml should return a non-nil TSvgDocumentNode');
  try
    CheckEquals(200.0, docNode.Width.Value, 1E-4);
    CheckEquals(100.0, docNode.Height.Value, 1E-4);
    Check(docNode.ViewBox.IsDefined, 'ViewBox should be defined');
    CheckEquals(200.0, docNode.ViewBox.Width, 1E-4);

    CheckEquals(1, docNode.Children.Count);
    Check(docNode.Children[0] is TSvgGroupNode, 'Child should be TSvgGroupNode');

    groupNode := TSvgGroupNode(docNode.Children[0]);
    CheckEquals('main_group', groupNode.ID);
    CheckEquals(0.75, groupNode.Opacity, 1E-4);
    CheckEquals(2, groupNode.Children.Count);

    Check(groupNode.Children[0] is TSvgPathNode, 'First child should be TSvgPathNode');
    rectNode := TSvgPathNode(groupNode.Children[0]);
    Check(Length(rectNode.GetPathData) > 0, 'Rect node should have generated PathData');

    Check(groupNode.Children[1] is TSvgPathNode, 'Second child should be TSvgPathNode');
    circleNode := TSvgPathNode(groupNode.Children[1]);
    Check(Length(circleNode.GetPathData) > 0, 'Circle node should have generated PathData');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestFillAndStrokeParsing;
var
  node: TSvgPathNode;
begin
  node := TSvgPathNode.Create(nil);
  try
    node.ParseAttribute('fill', '#FF0000');
    node.ParseAttribute('fill-opacity', '0.5');
    node.ParseAttribute('fill-rule', 'evenodd');
    node.ParseAttribute('stroke', 'blue');
    node.ParseAttribute('stroke-width', '2.5px');
    node.ParseAttribute('stroke-linecap', 'round');

    CheckEquals(clRed32, node.Fill.Color.Color);
    CheckEquals(0.5, node.Fill.Opacity, 1E-4);
    CheckEquals(Ord(pfAlternate), Ord(node.Fill.FillRule));

    CheckEquals(clBlue32, node.Stroke.Color.Color);
    CheckEquals(2.5, node.Stroke.Width.Value, 1E-4);
    CheckEquals(Ord(esRound), Ord(node.Stroke.EndStyle));
  finally
    node.Free;
  end;
end;

procedure TTestSvgTree.TestNonSelfClosingElements;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  groupNode: TSvgGroupNode;
begin
  xml := '<svg width="200" height="100">' +
         '  <g id="test_group">' +
         '    <path d="M0 0 L10 10"></path>' +
         '    <rect x="0" y="0" width="10" height="10"/>' +
         '  </g>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'ParseSvgXml should return a non-nil TSvgDocumentNode');
  try
    CheckEquals(1, docNode.Children.Count, 'Document should have 1 child group');
    Check(docNode.Children[0] is TSvgGroupNode, 'Child should be TSvgGroupNode');

    groupNode := TSvgGroupNode(docNode.Children[0]);
    CheckEquals(2, groupNode.Children.Count, 'Group should contain both path and rect children');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestPatternParsingAndInheritance;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  p1, p2: TSvgPatternNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <pattern id="basePat" width="20" height="20" patternUnits="userSpaceOnUse">' +
         '      <rect width="10" height="10" fill="red"/>' +
         '    </pattern>' +
         '    <pattern id="derivedPat" href="#basePat" x="5" y="5"/>' +
         '  </defs>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    p1 := TSvgPatternNode(docNode.FindNodeById('basePat'));
    p2 := TSvgPatternNode(docNode.FindNodeById('derivedPat'));

    Check(p1 <> nil, 'basePat should exist');
    Check(p2 <> nil, 'derivedPat should exist');

    CheckEquals(20.0, p1.Width.Value, 1E-4);
    CheckEquals(20.0, p1.Height.Value, 1E-4);
    CheckEquals(1, p1.Children.Count, 'basePat should contain 1 child node');

    // Test pattern inheritance via href
    CheckEquals(20.0, p2.Width.Value, 1E-4, 'derivedPat should inherit Width');
    CheckEquals(20.0, p2.Height.Value, 1E-4, 'derivedPat should inherit Height');
    CheckEquals(5.0, p2.X.Value, 1E-4);
    CheckEquals(5.0, p2.Y.Value, 1E-4);
    CheckEquals(1, p2.Children.Count, 'derivedPat should inherit children from basePat');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestCyclicUseProtection;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  u1, u2: TSvgUseNode;
begin
  // 1. Test direct self-referencing <use> element (<use id="u1" href="#u1"/>)
  xml := '<svg width="100" height="100">' +
         '  <use id="u1" href="#u1"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'ParseSvgXml should process direct self-referencing <use> without throwing stack overflow');
  try
    CheckEquals(1, docNode.Children.Count);
    Check(docNode.Children[0] is TSvgUseNode);
    // The self-referencing use node should not clone itself continuously
    CheckEquals(0, TSvgUseNode(docNode.Children[0]).Children.Count, 'Self-referencing <use> should not expand children');
  finally
    docNode.Free;
  end;

  // 2. Test mutual circular reference between groups (<g id="A"><use href="#B"/></g>, <g id="B"><use href="#A"/></g>)
  xml := '<svg width="100" height="100">' +
         '  <g id="groupA">' +
         '    <use href="#groupB"/>' +
         '  </g>' +
         '  <g id="groupB">' +
         '    <use href="#groupA"/>' +
         '  </g>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'ParseSvgXml should process mutual group circular references safely');
  try
    CheckEquals(2, docNode.Children.Count);
  finally
    docNode.Free;
  end;

  // 3. Test multi-node chain cycle (<use id="u1" href="#u2"/>, <use id="u2" href="#u3"/>, <use id="u3" href="#u1"/>)
  xml := '<svg width="100" height="100">' +
         '  <use id="u1" href="#u2"/>' +
         '  <use id="u2" href="#u3"/>' +
         '  <use id="u3" href="#u1"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'ParseSvgXml should process multi-node chain cycles safely');
  try
    CheckEquals(3, docNode.Children.Count);
  finally
    docNode.Free;
  end;

  // 4. Verify valid non-cyclic <use> elements expand correctly
  xml := '<svg width="100" height="100">' +
         '  <g id="box">' +
         '    <rect x="0" y="0" width="10" height="10"/>' +
         '  </g>' +
         '  <use id="u1" href="#box" x="10"/>' +
         '  <use id="u2" href="#box" x="20"/>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'ParseSvgXml should process valid non-cyclic <use> elements');
  try
    CheckEquals(3, docNode.Children.Count);
    u1 := TSvgUseNode(docNode.FindNodeById('u1'));
    u2 := TSvgUseNode(docNode.FindNodeById('u2'));
    Check(u1 <> nil, 'u1 should exist');
    Check(u2 <> nil, 'u2 should exist');
    CheckEquals(1, u1.Children.Count, 'u1 should expand cloned <g id="box"> child');
    CheckEquals(1, u2.Children.Count, 'u2 should expand cloned <g id="box"> child');
  finally
    docNode.Free;
  end;

  // 5. Test cyclic group pair referenced from inside an independent container group
  xml := '<svg width="100" height="100">' +
         '  <g id="main">' +
         '    <use href="#groupA"/>' +
         '  </g>' +
         '  <g id="groupA">' +
         '    <use href="#groupB"/>' +
         '  </g>' +
         '  <g id="groupB">' +
         '    <use href="#groupA"/>' +
         '  </g>' +
         '</svg>';
  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'ParseSvgXml should process cyclic groups referenced from an outer container group safely');
  try
    CheckEquals(3, docNode.Children.Count);
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestMarkerParsingAndTreeStructure;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  markerNode: TSvgMarkerNode;
  path1, path2: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <marker id="arrow" refX="2" refY="3" markerWidth="6" markerHeight="6" orient="auto" markerUnits="strokeWidth">' +
         '      <path d="M 0 0 L 10 5 L 0 10 z" fill="red"/>' +
         '    </marker>' +
         '    <marker id="dot" refX="5" refY="5" markerWidth="10" markerHeight="10" orient="90" markerUnits="userSpaceOnUse">' +
         '      <circle cx="5" cy="5" r="5" fill="blue"/>' +
         '    </marker>' +
         '  </defs>' +
         '  <path id="p1" d="M 10 10 L 50 10 L 50 50" marker-start="url(#arrow)" marker-mid="url(#dot)" marker-end="url(#arrow)"/>' +
         '  <path id="p2" d="M 0 0 L 100 100" style="marker: url(#arrow)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    markerNode := TSvgMarkerNode(docNode.FindNodeById('arrow'));
    Check(markerNode <> nil, 'markerNode "arrow" should exist');
    Check(not markerNode.IsRenderable, 'Marker node should not be renderable directly');
    CheckEquals(2.0, markerNode.RefX.Value, 1E-4);
    CheckEquals(3.0, markerNode.RefY.Value, 1E-4);
    CheckEquals(6.0, markerNode.MarkerWidth.Value, 1E-4);
    CheckEquals(6.0, markerNode.MarkerHeight.Value, 1E-4);
    CheckEquals(Ord(moAuto), Ord(markerNode.Orient));
    CheckEquals(Ord(muStrokeWidth), Ord(markerNode.MarkerUnits));
    CheckEquals(1, markerNode.Children.Count, 'arrow marker should have 1 child');

    markerNode := TSvgMarkerNode(docNode.FindNodeById('dot'));
    Check(markerNode <> nil, 'markerNode "dot" should exist');
    CheckEquals(5.0, markerNode.RefX.Value, 1E-4);
    CheckEquals(5.0, markerNode.RefY.Value, 1E-4);
    CheckEquals(Ord(moAngle), Ord(markerNode.Orient));
    CheckEquals(90.0, markerNode.OrientAngle, 1E-4);
    CheckEquals(Ord(muUserSpaceOnUse), Ord(markerNode.MarkerUnits));

    path1 := docNode.FindNodeById('p1');
    Check(path1 <> nil, 'path p1 should exist');
    CheckEquals('url(#arrow)', path1.MarkerStart);
    CheckEquals('url(#dot)', path1.MarkerMid);
    CheckEquals('url(#arrow)', path1.MarkerEnd);
    Check(path1.ResolvedMarkerStart <> nil, 'ResolvedMarkerStart on p1 should not be nil');
    Check(path1.ResolvedMarkerMid <> nil, 'ResolvedMarkerMid on p1 should not be nil');
    Check(path1.ResolvedMarkerEnd <> nil, 'ResolvedMarkerEnd on p1 should not be nil');
    CheckEquals('arrow', path1.ResolvedMarkerStart.ID);
    CheckEquals('dot', path1.ResolvedMarkerMid.ID);

    path2 := docNode.FindNodeById('p2');
    Check(path2 <> nil, 'path p2 should exist');
    CheckEquals('url(#arrow)', path2.MarkerStart);
    CheckEquals('url(#arrow)', path2.MarkerMid);
    CheckEquals('url(#arrow)', path2.MarkerEnd);
    Check(path2.ResolvedMarkerStart <> nil, 'ResolvedMarkerStart on p2 should not be nil');
    Check(path2.ResolvedMarkerMid <> nil, 'ResolvedMarkerMid on p2 should not be nil');
    Check(path2.ResolvedMarkerEnd <> nil, 'ResolvedMarkerEnd on p2 should not be nil');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestResolvedReferencesInTree;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  groupNode: TSvgGroupNode;
  rectNode: TSvgPathNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <linearGradient id="g1"><stop offset="0" stop-color="red"/></linearGradient>' +
         '    <clipPath id="c1"><rect width="10" height="10"/></clipPath>' +
         '    <mask id="m1"><rect width="10" height="10" fill="white"/></mask>' +
         '  </defs>' +
         '  <g id="g_test" clip-path="url(#c1)" mask="url(#m1)">' +
         '    <rect id="r_test" width="50" height="50" fill="url(#g1)" stroke="url(#g1)"/>' +
         '  </g>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    groupNode := TSvgGroupNode(docNode.FindNodeById('g_test'));
    Check(groupNode <> nil, 'g_test should exist');
    Check(groupNode.ResolvedClipPath <> nil, 'ResolvedClipPath on groupNode should not be nil');
    CheckEquals('c1', groupNode.ResolvedClipPath.ID);
    Check(groupNode.ResolvedMask <> nil, 'ResolvedMask on groupNode should not be nil');
    CheckEquals('m1', groupNode.ResolvedMask.ID);

    rectNode := TSvgPathNode(docNode.FindNodeById('r_test'));
    Check(rectNode <> nil, 'r_test should exist');
    Check(rectNode.Fill.ResolvedPaintServer <> nil, 'ResolvedPaintServer on fill should not be nil');
    Check(rectNode.Stroke.ResolvedPaintServer <> nil, 'ResolvedPaintServer on stroke should not be nil');
    CheckEquals('g1', TSvgNode(rectNode.Fill.ResolvedPaintServer).ID);
    CheckEquals('g1', TSvgNode(rectNode.Stroke.ResolvedPaintServer).ID);
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestStrokeDashArrayAndOffsetParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  p1, p2, p3: TSvgNode;
begin
  xml := '<svg width="600" height="240">' +
         '  <path id="p1" stroke="blue" stroke-dasharray="0.15, 0.025" stroke-dashoffset="0.01"/>' +
         '  <path id="p2" stroke="red" stroke-dasharray="1 2 3" stroke-dashoffset="5px"/>' +
         '  <path id="p3" stroke="green" style="stroke-dasharray: none; stroke-dashoffset: 0;"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    p1 := docNode.FindNodeById('p1');
    Check(p1 <> nil, 'p1 should exist');
    CheckEquals(2, Length(p1.Stroke.DashArray), 'p1 dash array length should be 2');
    CheckEquals(0.15, p1.Stroke.DashArray[0].ToPixels, 1E-4);
    CheckEquals(0.025, p1.Stroke.DashArray[1].ToPixels, 1E-4);
    CheckEquals(0.01, p1.Stroke.DashOffset.ToPixels, 1E-4);

    p2 := docNode.FindNodeById('p2');
    Check(p2 <> nil, 'p2 should exist');
    // Odd number of values (3) in stroke-dasharray should double array length to 6 per SVG spec
    CheckEquals(6, Length(p2.Stroke.DashArray), 'p2 dash array should double length from 3 to 6 for odd-count input');
    CheckEquals(1.0, p2.Stroke.DashArray[0].ToPixels, 1E-4);
    CheckEquals(2.0, p2.Stroke.DashArray[1].ToPixels, 1E-4);
    CheckEquals(3.0, p2.Stroke.DashArray[2].ToPixels, 1E-4);
    CheckEquals(1.0, p2.Stroke.DashArray[3].ToPixels, 1E-4);
    CheckEquals(2.0, p2.Stroke.DashArray[4].ToPixels, 1E-4);
    CheckEquals(3.0, p2.Stroke.DashArray[5].ToPixels, 1E-4);
    CheckEquals(5.0, p2.Stroke.DashOffset.ToPixels, 1E-4);

    p3 := docNode.FindNodeById('p3');
    Check(p3 <> nil, 'p3 should exist');
    CheckEquals(0, Length(p3.Stroke.DashArray), 'p3 dash array should be empty for "none"');
    CheckEquals(0.0, p3.Stroke.DashOffset.ToPixels, 1E-4);
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestGetObjectBoundingBox;
var
  xmlStr: string;
  docNode: TSvgDocumentNode;
  rectNode, circleNode, groupNode: TSvgNode;
  box: TFloatRect;
begin
  xmlStr :=
    '<svg width="500" height="500">' +
    '  <rect id="r1" x="10" y="20" width="100" height="50"/>' +
    '  <circle id="c1" cx="200" cy="200" r="30"/>' +
    '  <g id="g1" transform="translate(50, 50)">' +
    '    <rect id="r2" x="0" y="0" width="40" height="30"/>' +
    '  </g>' +
    '</svg>';

  docNode := ParseSvgXml(UTF8String(xmlStr));
  CheckNotNull(docNode, 'Document node should be parsed');
  try
    rectNode := docNode.FindNodeById('r1');
    CheckNotNull(rectNode, 'r1 rect node should exist');
    box := rectNode.GetObjectBoundingBox;
    CheckEquals(10.0, box.Left, 1E-4, 'r1 Left');
    CheckEquals(20.0, box.Top, 1E-4, 'r1 Top');
    CheckEquals(110.0, box.Right, 1E-4, 'r1 Right');
    CheckEquals(70.0, box.Bottom, 1E-4, 'r1 Bottom');

    circleNode := docNode.FindNodeById('c1');
    CheckNotNull(circleNode, 'c1 circle node should exist');
    box := circleNode.GetObjectBoundingBox;
    CheckEquals(170.0, box.Left, 1E-4, 'c1 Left');
    CheckEquals(170.0, box.Top, 1E-4, 'c1 Top');
    CheckEquals(230.0, box.Right, 1E-4, 'c1 Right');
    CheckEquals(230.0, box.Bottom, 1E-4, 'c1 Bottom');

    groupNode := docNode.FindNodeById('g1');
    CheckNotNull(groupNode, 'g1 group node should exist');
    box := groupNode.GetObjectBoundingBox;
    // g1's local bounding box before g1's own transform is applied
    CheckEquals(0.0, box.Left, 1E-4, 'g1 Left');
    CheckEquals(0.0, box.Top, 1E-4, 'g1 Top');
    CheckEquals(40.0, box.Right, 1E-4, 'g1 Right');
    CheckEquals(30.0, box.Bottom, 1E-4, 'g1 Bottom');

    // docNode unites r1(10,20,110,70), c1(170,170,230,230), and g1 transformed(50,50,90,80)
    box := docNode.GetObjectBoundingBox;
    CheckEquals(10.0, box.Left, 1E-4, 'docNode Left');
    CheckEquals(20.0, box.Top, 1E-4, 'docNode Top');
    CheckEquals(230.0, box.Right, 1E-4, 'docNode Right');
    CheckEquals(230.0, box.Bottom, 1E-4, 'docNode Bottom');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestVisibilityVsDisplayBoundingBox;
var
  xmlStr: UTF8String;
  docNode: TSvgDocumentNode;
  gHidden, gDisplayNone: TSvgNode;
  boxHidden, boxDisplayNone: TFloatRect;
begin
  xmlStr :=
    '<svg width="200" height="200">' +
    '  <g id="gHidden">' +
    '    <rect id="rHidden" x="20" y="20" width="160" height="160" visibility="hidden"/>' +
    '    <rect id="rVisible" x="40" y="40" width="120" height="120"/>' +
    '  </g>' +
    '  <g id="gDisplayNone">' +
    '    <rect id="rDisplayNone" x="20" y="20" width="160" height="160" display="none"/>' +
    '    <rect id="rVisible2" x="40" y="40" width="120" height="120"/>' +
    '  </g>' +
    '</svg>';

  docNode := ParseSvgXml(xmlStr);
  CheckNotNull(docNode, 'Document node should be parsed');
  try
    gHidden := docNode.FindNodeById('gHidden');
    CheckNotNull(gHidden, 'gHidden node should exist');
    boxHidden := gHidden.GetObjectBoundingBox;
    // visibility="hidden" element rHidden (20..180) MUST contribute to gHidden bounding box
    CheckEquals(20.0, boxHidden.Left, 1E-4, 'gHidden Left');
    CheckEquals(20.0, boxHidden.Top, 1E-4, 'gHidden Top');
    CheckEquals(180.0, boxHidden.Right, 1E-4, 'gHidden Right');
    CheckEquals(180.0, boxHidden.Bottom, 1E-4, 'gHidden Bottom');

    gDisplayNone := docNode.FindNodeById('gDisplayNone');
    CheckNotNull(gDisplayNone, 'gDisplayNone node should exist');
    boxDisplayNone := gDisplayNone.GetObjectBoundingBox;
    // display="none" element rDisplayNone (20..180) MUST NOT contribute to gDisplayNone bounding box
    CheckEquals(40.0, boxDisplayNone.Left, 1E-4, 'gDisplayNone Left');
    CheckEquals(40.0, boxDisplayNone.Top, 1E-4, 'gDisplayNone Top');
    CheckEquals(160.0, boxDisplayNone.Right, 1E-4, 'gDisplayNone Right');
    CheckEquals(160.0, boxDisplayNone.Bottom, 1E-4, 'gDisplayNone Bottom');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestMixBlendModeAndIsolationParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  g1, g2, p1, p2, p3: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <style>' +
         '    .multiply-style { mix-blend-mode: multiply; }' +
         '    .isolate-style { isolation: isolate; }' +
         '  </style>' +
         '  <g id="g1" mix-blend-mode="screen" isolation="isolate">' +
         '    <rect id="p1" width="10" height="10" mix-blend-mode="color-dodge"/>' +
         '    <rect id="p2" class="multiply-style" width="10" height="10"/>' +
         '  </g>' +
         '  <g id="g2" class="isolate-style">' +
         '    <rect id="p3" width="10" height="10" style="mix-blend-mode: hard-light; isolation: isolate;"/>' +
         '  </g>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    g1 := docNode.FindNodeById('g1');
    Check(g1 <> nil, 'g1 should exist');
    CheckEquals(Ord(bmScreen), Ord(g1.MixBlendMode), 'g1 mix-blend-mode should be screen');
    CheckEquals(Ord(isoIsolate), Ord(g1.Isolation), 'g1 isolation should be isolate');

    p1 := docNode.FindNodeById('p1');
    Check(p1 <> nil, 'p1 should exist');
    CheckEquals(Ord(bmColorDodge), Ord(p1.MixBlendMode), 'p1 mix-blend-mode should be color-dodge');

    p2 := docNode.FindNodeById('p2');
    Check(p2 <> nil, 'p2 should exist');
    CheckEquals(Ord(bmMultiply), Ord(p2.MixBlendMode), 'p2 mix-blend-mode should be multiply from CSS stylesheet');

    g2 := docNode.FindNodeById('g2');
    Check(g2 <> nil, 'g2 should exist');
    CheckEquals(Ord(isoIsolate), Ord(g2.Isolation), 'g2 isolation should be isolate from CSS stylesheet');

    p3 := docNode.FindNodeById('p3');
    Check(p3 <> nil, 'p3 should exist');
    CheckEquals(Ord(bmHardLight), Ord(p3.MixBlendMode), 'p3 mix-blend-mode should be hard-light from inline style');
    CheckEquals(Ord(isoIsolate), Ord(p3.Isolation), 'p3 isolation should be isolate from inline style');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestSymbolParsingAndUseResolution;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  symNode: TSvgSymbolNode;
  useNode: TSvgUseNode;
  clonedInstance: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <symbol id="mySymbol" viewBox="0 0 20 20" width="20" height="20">' +
         '      <circle id="symCircle" cx="10" cy="10" r="10" fill="red"/>' +
         '    </symbol>' +
         '  </defs>' +
         '  <use id="symUse" href="#mySymbol" x="50" y="50" width="40" height="40"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    symNode := TSvgSymbolNode(docNode.FindNodeById('mySymbol'));
    Check(symNode <> nil, 'mySymbol node should exist');
    Check(not symNode.IsRenderable, 'Symbol template should not be renderable directly');
    Check(symNode.ViewBox.IsValid, 'Symbol viewBox should be valid');
    CheckEquals(20.0, symNode.ViewBox.Width, 1E-4);
    CheckEquals(20.0, symNode.ViewBox.Height, 1E-4);

    useNode := TSvgUseNode(docNode.FindNodeById('symUse'));
    Check(useNode <> nil, 'symUse node should exist');
    CheckEquals(1, useNode.Children.Count, 'useNode should contain 1 expanded symbol instance child');

    clonedInstance := useNode.Children[0];
    Check(clonedInstance.IsRenderable, 'Symbol instance child inside <use> should be renderable');
    Check(clonedInstance is TSvgCustomGroupNode, 'Symbol instance should be a TSvgGroupNode container');
    CheckEquals(1, TSvgCustomGroupNode(clonedInstance).Children.Count, 'Symbol instance should contain circle child');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestPrimitiveShapePercentageUnits;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  rectNode, circleNode, lineNode, ellipseNode: TSvgPathNode;
  pts: TArrayOfArrayOfFloatPoint;
begin
  xml := '<svg width="200" height="200">' +
         '  <rect id="r1" x="0%" y="0%" width="100%" height="100%"/>' +
         '  <circle id="c1" cx="50%" cy="50%" r="25%"/>' +
         '  <line id="l1" x1="0%" y1="0%" x2="100%" y2="100%"/>' +
         '  <ellipse id="e1" cx="50%" cy="50%" rx="50%" ry="25%"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    rectNode := TSvgPathNode(docNode.FindNodeById('r1'));
    Check(rectNode <> nil, 'rectNode r1 should exist');
    Check(Length(rectNode.GetPathData(800.0, 600.0)) > 0, 'rectNode r1 with percentage width/height should have non-empty PathData');
    pts := rectNode.GetPathData(800.0, 600.0);
    Check(Length(pts) > 0, 'rectNode GetPathData(800,600) should produce points');
    // For 800x600 viewport, 100% width = 800, 100% height = 600
    CheckEquals(800.0, pts[0][1].X, 1E-4, 'rectNode 100% width should evaluate dynamically to 800');
    CheckEquals(600.0, pts[0][2].Y, 1E-4, 'rectNode 100% height should evaluate dynamically to 600');

    // Test caching on identical viewport dimensions
    pts := rectNode.GetPathData(800.0, 600.0);
    CheckEquals(800.0, pts[0][1].X, 1E-4, 'rectNode cached 800x600 width');
    CheckEquals(600.0, pts[0][2].Y, 1E-4, 'rectNode cached 800x600 height');

    // Test viewport change invalidates cache and recomputes for 400x300
    pts := rectNode.GetPathData(400.0, 300.0);
    CheckEquals(400.0, pts[0][1].X, 1E-4, 'rectNode recomputed 400x300 width');
    CheckEquals(300.0, pts[0][2].Y, 1E-4, 'rectNode recomputed 400x300 height');

    circleNode := TSvgPathNode(docNode.FindNodeById('c1'));
    Check(circleNode <> nil, 'circleNode c1 should exist');
    Check(Length(circleNode.GetPathData(800.0, 600.0)) > 0, 'circleNode c1 with percentage radius should have non-empty PathData');

    lineNode := TSvgPathNode(docNode.FindNodeById('l1'));
    Check(lineNode <> nil, 'lineNode l1 should exist');
    Check(Length(lineNode.GetPathData(800.0, 600.0)) > 0, 'lineNode l1 with percentage coordinates should have non-empty PathData');
    pts := lineNode.GetPathData(800.0, 600.0);
    CheckEquals(800.0, pts[0][1].X, 1E-4, 'lineNode x2=100% should evaluate to 800');
    CheckEquals(600.0, pts[0][1].Y, 1E-4, 'lineNode y2=100% should evaluate to 600');

    ellipseNode := TSvgPathNode(docNode.FindNodeById('e1'));
    Check(ellipseNode <> nil, 'ellipseNode e1 should exist');
    Check(Length(ellipseNode.GetPathData(800.0, 600.0)) > 0, 'ellipseNode e1 with percentage radii should have non-empty PathData');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestImageNodeParsingAndAttributes;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  imgNode: TSvgImageNode;
  cloned: TSvgNode;
  bbox: TFloatRect;
begin
  xml := '<svg width="200" height="200">' +
         '  <image id="img1" x="10" y="20" width="100" height="80" href="data:image/png;base64,ABC" preserveAspectRatio="none"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'DocNode should not be nil');
  try
    CheckEquals(1, docNode.Children.Count, 'Should have 1 child node');
    Check(docNode.Children[0] is TSvgImageNode, 'Child should be TSvgImageNode');

    imgNode := TSvgImageNode(docNode.Children[0]);
    CheckEquals('img1', imgNode.ID);
    CheckEquals(10.0, imgNode.X.ToPixels);
    CheckEquals(20.0, imgNode.Y.ToPixels);
    CheckEquals(100.0, imgNode.Width.ToPixels);
    CheckEquals(80.0, imgNode.Height.ToPixels);
    CheckEquals('data:image/png;base64,ABC', imgNode.Href);
    Check(imgNode.PreserveAspectRatio.Align = saNone, 'PreserveAspectRatio.Align should be saNone');

    bbox := imgNode.GetObjectBoundingBox;
    CheckEquals(10.0, bbox.Left);
    CheckEquals(20.0, bbox.Top);
    CheckEquals(110.0, bbox.Right);
    CheckEquals(100.0, bbox.Bottom);

    cloned := imgNode.Clone(docNode);
    try
      Check(cloned is TSvgImageNode, 'Clone should be TSvgImageNode');
      CheckEquals(100.0, TSvgImageNode(cloned).Width.ToPixels);
      CheckEquals('data:image/png;base64,ABC', TSvgImageNode(cloned).Href);
    finally
      cloned.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestTextLineBreaksAndLeadingSpaces;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  textNode1, textNode2, textNode3: TSvgTextNode;
  textAreaNode, textAreaMulti: TSvgTextAreaNode;
  expectedText: string;
begin
  xml := '<svg width="200" height="200">' +
         '  <text id="t1">' +
         '    Line 1' +
         '    Line 2' +
         '  </text>' +
         '  <text id="t2">' +
         '    First Line<tbreak/>Second Line' +
         '  </text>' +
         '  <text id="t3">' +
         '    Word1 <tspan>Word2</tspan> Word3' +
         '  </text>' +
         '  <textArea id="ta1">' +
         '    First Line<tbreak/>' +
         '    Second Line' +
         '  </textArea>' +
         '  <textArea id="ta_multi">' +
         '    Line 1<tbreak/>' +
         '    Line 2<tbreak/>' +
         '    Line 3<tbreak/>' +
         '    Line 4' +
         '  </textArea>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    textNode1 := TSvgTextNode(docNode.FindNodeById('t1'));
    Check(textNode1 <> nil, 't1 should exist');
    CheckEquals('Line 1 Line 2', textNode1.TextContent, 'Multi-line standard <text> should collapse newlines and spaces into single space per SVG spec');

    textNode2 := TSvgTextNode(docNode.FindNodeById('t2'));
    Check(textNode2 <> nil, 't2 should exist');
    CheckEquals('First Line' + #10 + 'Second Line', textNode2.TextContent, '<tbreak/> should insert line break without extra spaces');

    textNode3 := TSvgTextNode(docNode.FindNodeById('t3'));
    Check(textNode3 <> nil, 't3 should exist');
    CheckEquals('Word1 ', textNode3.TextContent);
    CheckEquals(2, textNode3.Children.Count, 't3 should contain 2 tspan children (1 explicit, 1 anonymous for trailing text)');
    CheckEquals('Word2', TSvgTextNode(textNode3.Children[0]).TextContent);
    CheckEquals(' Word3', TSvgTextNode(textNode3.Children[1]).TextContent);

    textAreaNode := TSvgTextAreaNode(docNode.FindNodeById('ta1'));
    Check(textAreaNode <> nil, 'ta1 should exist');
    CheckEquals('First Line' + #10 + 'Second Line', textAreaNode.TextContent, '<textArea> <tbreak/> followed by indentation line break should not introduce double line break or extra space');

    textAreaMulti := TSvgTextAreaNode(docNode.FindNodeById('ta_multi'));
    Check(textAreaMulti <> nil, 'ta_multi should exist');
    expectedText := 'Line 1' + #10 + 'Line 2' + #10 + 'Line 3' + #10 + 'Line 4';
    CheckEquals(expectedText, string(textAreaMulti.TextContent), 'All lines after multiple <tbreak/> tags should be correctly preserved');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestNestedSvgIdResolutionAndCurrentColor;
var
  xml: UTF8String;
  docNode, innerDoc: TSvgDocumentNode;
  defNode, foundNode: TSvgNode;
  useNode: TSvgUseNode;
  pathNode: TSvgPathNode;
begin
  xml := '<svg width="200" height="200" color="red">' +
         '  <defs>' +
         '    <g id="defSymbol">' +
         '      <rect width="10" height="10"/>' +
         '    </g>' +
         '  </defs>' +
         '  <svg id="innerSvg" color="blue" viewBox="0 0 100 100">' +
         '    <use id="u1" xlink:href="#defSymbol"/>' +
         '    <path id="p1" d="M0 0 L10 10" stroke="currentColor"/>' +
         '  </svg>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    CheckEquals(clRed32, docNode.Color.Color, 'Outer doc color should be red');

    defNode := docNode.FindNodeById('defSymbol');
    Check(defNode <> nil, 'defSymbol should be found on outer docNode');

    innerDoc := TSvgDocumentNode(docNode.FindNodeById('innerSvg'));
    Check(innerDoc <> nil, 'innerSvg should be found');
    CheckEquals(clBlue32, innerDoc.Color.Color, 'innerSvg color should be blue');

    // Test cross-boundary ID resolution from inner document to outer document
    foundNode := innerDoc.FindNodeById('defSymbol');
    Check(foundNode <> nil, 'innerDoc.FindNodeById("defSymbol") should resolve to defSymbol from outer doc');
    Check(foundNode = defNode, 'foundNode should equal defNode');

    useNode := TSvgUseNode(innerDoc.FindNodeById('u1'));
    Check(useNode <> nil, 'u1 should be found');
    CheckEquals(1, useNode.Children.Count, 'useNode should have 1 cloned child resolved');

    pathNode := TSvgPathNode(innerDoc.FindNodeById('p1'));
    Check(pathNode <> nil, 'p1 should be found');
    CheckEquals(clBlue32, pathNode.Color.Color, 'p1 should inherit color="blue" from innerSvg');
    Check(pathNode.Stroke.Color.IsCurrentColor, 'p1 stroke color should have IsCurrentColor = True');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestDocumentCurrentColorProperty;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  gNode, r1Node: TSvgNode;
begin
  xml := '<svg width="100" height="100">' +
         '  <g id="g1">' +
         '    <path id="r1" d="M0 0 L10 10" fill="currentColor"/>' +
         '  </g>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    r1Node := docNode.FindNodeById('r1');
    Check(r1Node <> nil, 'r1 should be found');
    CheckEquals(clBlack32, r1Node.Color32, 'Default r1 Color32 should be black');

    docNode.CurrentColor32 := clRed32;
    CheckEquals(clRed32, docNode.Color32, 'docNode Color32 should be red');
    CheckEquals(clRed32, r1Node.Color32, 'r1Node should dynamically inherit red Color32 from docNode');

    gNode := docNode.FindNodeById('g1');
    Check(gNode <> nil, 'g1 should be found');
    gNode.Color := TSvgColor.Create(clGreen32);
    CheckEquals(clGreen32, r1Node.Color32, 'r1Node should inherit green Color32 from gNode override');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestMarkerAttributeShorthandIgnored;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  g1, g2, p1: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <marker id="m1" refX="5" refY="5" markerWidth="10" markerHeight="10"/>' +
         '  </defs>' +
         '  <g id="g1" marker="url(#m1)" font="italic bold 16px Arial">' +
         '    <path id="p1" d="M10 10 L50 50"/>' +
         '  </g>' +
         '  <g id="g2" style="marker: url(#m1); font: italic bold 16px Arial;"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    g1 := docNode.FindNodeById('g1');
    Check(g1 <> nil, 'g1 should exist');
    CheckEquals('', g1.MarkerStart, 'XML presentation attribute marker="..." on g1 MUST be ignored per SVG 1.1 spec');
    CheckEquals('', g1.MarkerMid, 'XML presentation attribute marker="..." on g1 MUST be ignored per SVG 1.1 spec');
    CheckEquals('', g1.MarkerEnd, 'XML presentation attribute marker="..." on g1 MUST be ignored per SVG 1.1 spec');

    p1 := docNode.FindNodeById('p1');
    Check(p1 <> nil, 'p1 should exist');
    CheckEquals('', p1.MarkerStart, 'p1 should not inherit marker from g1 because XML presentation attribute marker="..." was ignored');

    g2 := docNode.FindNodeById('g2');
    Check(g2 <> nil, 'g2 should exist');
    CheckEquals('url(#m1)', g2.MarkerStart, 'CSS inline style="marker: url(#m1)" on g2 MUST set MarkerStart');
    CheckEquals('url(#m1)', g2.MarkerMid, 'CSS inline style="marker: url(#m1)" on g2 MUST set MarkerMid');
    CheckEquals('url(#m1)', g2.MarkerEnd, 'CSS inline style="marker: url(#m1)" on g2 MUST set MarkerEnd');
    CheckEquals('italic', TSvgGroupNode(g2).FontStyle, 'CSS inline style="font: ..." on g2 MUST parse FontStyle');
    CheckEquals('bold', TSvgGroupNode(g2).FontWeight, 'CSS inline style="font: ..." on g2 MUST parse FontWeight');
    CheckEquals(16.0, TSvgGroupNode(g2).FontSize.Value, 1E-4, 'CSS inline style="font: ..." on g2 MUST parse FontSize');
    CheckEquals('Arial', TSvgGroupNode(g2).FontFamily, 'CSS inline style="font: ..." on g2 MUST parse FontFamily');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestDisplayNoneOnMarkerAndAncestor;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  marker1, marker2: TSvgMarkerNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <defs>' +
         '    <marker id="m_direct" display="none" refX="5" refY="5" markerWidth="10" markerHeight="10">' +
         '      <rect width="10" height="10" fill="red"/>' +
         '    </marker>' +
         '    <g display="none">' +
         '      <marker id="m_parent_none" refX="5" refY="5" markerWidth="10" markerHeight="10">' +
         '        <rect width="10" height="10" fill="blue"/>' +
         '      </marker>' +
         '    </g>' +
         '  </defs>' +
         '  <path id="p1" d="M 10 10 L 50 50" marker-start="url(#m_direct)" marker-end="url(#m_parent_none)"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    marker1 := TSvgMarkerNode(docNode.FindNodeById('m_direct'));
    Check(marker1 <> nil, 'm_direct marker should exist');
    Check(not marker1.IsDisplayNone, 'm_direct marker with display="none" should return IsDisplayNone = False because it is non-renderable');

    marker2 := TSvgMarkerNode(docNode.FindNodeById('m_parent_none'));
    Check(marker2 <> nil, 'm_parent_none marker should exist');
    Check(not marker2.IsDisplayNone, 'm_parent_none marker whose parent container has display="none" should return IsDisplayNone = False because it is non-renderable');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestVisibilityInheritanceAndCss;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  gCss, rInherited, rVisible, rReset: TSvgNode;
  useHidden, clonedGroup, clonedInnerG: TSvgCustomGroupNode;
begin
  xml :=
    '<svg width="200" height="200">' +
    '  <style>' +
    '    .hide { visibility: hidden; }' +
    '    .show { visibility: visible; }' +
    '    .reset { visibility: inherit; }' +
    '  </style>' +
    '  <defs>' +
    '    <g id="tpl">' +
    '      <rect width="10" height="10"/>' +
    '      <g>' +
    '        <circle r="5" visibility="inherit"/>' +
    '        <circle r="5" visibility="visible"/>' +
    '        <circle r="5" visibility="hidden"/>' +
    '      </g>' +
    '    </g>' +
    '  </defs>' +
    '  <g id="gCss" class="hide">' +
    '    <rect id="rInherited" width="10" height="10"/>' +
    '    <rect id="rVisible" class="show" width="10" height="10"/>' +
    '    <rect id="rReset" visibility="visible" class="reset" width="10" height="10"/>' +
    '  </g>' +
    '  <use id="uHidden" href="#tpl" visibility="hidden"/>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode, 'Document node should be parsed');
  try
    docNode.Resolve;

    gCss := docNode.FindNodeById('gCss');
    rInherited := docNode.FindNodeById('rInherited');
    rVisible := docNode.FindNodeById('rVisible');
    rReset := docNode.FindNodeById('rReset');
    CheckFalse(gCss.Visible, 'CSS .hide should make gCss hidden');
    CheckFalse(rInherited.Visible, 'Child without visibility should inherit hidden from CSS parent');
    CheckTrue(rVisible.Visible, 'Child with CSS .show should override parent hidden');
    CheckFalse(rReset.Visible, 'Child with CSS visibility:inherit should revert to inheriting parent hidden');

    useHidden := TSvgCustomGroupNode(docNode.FindNodeById('uHidden'));
    CheckNotNull(useHidden, 'uHidden should exist');
    CheckFalse(useHidden.Visible, 'uHidden should be hidden');
    CheckEquals(1, useHidden.Children.Count, 'uHidden should have cloned #tpl');

    clonedGroup := TSvgCustomGroupNode(useHidden.Children[0]);
    CheckFalse(clonedGroup.Visible, 'Cloned #tpl group should inherit hidden from <use>');
    CheckFalse(clonedGroup.Children[0].Visible, 'Cloned <rect> should inherit hidden from <use>');

    clonedInnerG := TSvgCustomGroupNode(clonedGroup.Children[1]);
    CheckFalse(clonedInnerG.Visible, 'Cloned inner <g> should inherit hidden from <use>');
    CheckFalse(clonedInnerG.Children[0].Visible, 'Cloned circle with visibility="inherit" should inherit hidden');
    CheckTrue(clonedInnerG.Children[1].Visible, 'Cloned circle with visibility="visible" should stay visible');
    CheckFalse(clonedInnerG.Children[2].Visible, 'Cloned circle with visibility="hidden" should stay hidden');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestWhiteSpaceParsingAndInheritance;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  tDefault, tPre, tCss, tInline, tInherit, tPrecedence1, tPrecedence2, tPreLine, tChildOverride: TSvgTextNode;
  ws: TSvgWhiteSpace;
begin
  // Direct type parser tests
  CheckTrue(TryParseSvgWhiteSpace(TValuePUtf8Char.FromString('normal'), ws));
  CheckEquals(Ord(wsNormal), Ord(ws));
  CheckTrue(TryParseSvgWhiteSpace(TValuePUtf8Char.FromString(' nowrap '), ws));
  CheckEquals(Ord(wsNoWrap), Ord(ws));
  CheckTrue(TryParseSvgWhiteSpace(TValuePUtf8Char.FromString('PRE'), ws));
  CheckEquals(Ord(wsPre), Ord(ws));
  CheckTrue(TryParseSvgWhiteSpace(TValuePUtf8Char.FromString('pre-wrap'), ws));
  CheckEquals(Ord(wsPreWrap), Ord(ws));
  CheckTrue(TryParseSvgWhiteSpace(TValuePUtf8Char.FromString('pre-line'), ws));
  CheckEquals(Ord(wsPreLine), Ord(ws));
  CheckTrue(TryParseSvgWhiteSpace(TValuePUtf8Char.FromString('break-spaces'), ws));
  CheckEquals(Ord(wsBreakSpaces), Ord(ws));
  CheckFalse(TryParseSvgWhiteSpace(TValuePUtf8Char.FromString('invalid'), ws));

  CheckEquals('normal', SvgWhiteSpaceToString(wsNormal));
  CheckEquals('nowrap', SvgWhiteSpaceToString(wsNoWrap));
  CheckEquals('pre', SvgWhiteSpaceToString(wsPre));
  CheckEquals('pre-wrap', SvgWhiteSpaceToString(wsPreWrap));
  CheckEquals('pre-line', SvgWhiteSpaceToString(wsPreLine));
  CheckEquals('break-spaces', SvgWhiteSpaceToString(wsBreakSpaces));

  xml :=
    '<svg width="300" height="100" xmlns="http://www.w3.org/2000/svg">' +
    '  <style>' +
    '    .ws-pre { white-space: pre; }' +
    '  </style>' +
    '  <text id="tDefault">   A   B   </text>' +
    '  <text id="tPre" white-space="pre">   A   B   </text>' +
    '  <text id="tCss" class="ws-pre">  A   B  </text>' +
    '  <text id="tInline" class="ws-pre" style="white-space: normal">  A   B  </text>' +
    '  <g white-space="pre-wrap">' +
    '    <text id="tInherit">  Inherited   spaces  </text>' +
    '    <text id="tChildOverride" xml:space="default">  Overridden   spaces  </text>' +
    '  </g>' +
    '  <text id="tPrecedence1" white-space="normal" xml:space="preserve">  A   B  </text>' +
    '  <text id="tPrecedence2" xml:space="preserve" white-space="normal">  A   B  </text>' +
    '  <text id="tPreLine" x="150" y="30" white-space="pre-line" text-anchor="middle">' +
    'This multi-line text is<tspan x="150" y="55">anchored to the middle.</tspan></text>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode, 'Document node should be parsed');
  try
    tDefault := TSvgTextNode(docNode.FindNodeById('tDefault'));
    CheckEquals(Ord(wsNormal), Ord(tDefault.WhiteSpace));
    CheckEquals('A B', tDefault.TextContent);

    tPre := TSvgTextNode(docNode.FindNodeById('tPre'));
    CheckEquals(Ord(wsPre), Ord(tPre.WhiteSpace));
    CheckEquals('   A   B   ', tPre.TextContent);

    tCss := TSvgTextNode(docNode.FindNodeById('tCss'));
    CheckEquals(Ord(wsPre), Ord(tCss.WhiteSpace));
    CheckEquals('  A   B  ', tCss.TextContent);

    tInline := TSvgTextNode(docNode.FindNodeById('tInline'));
    CheckEquals(Ord(wsNormal), Ord(tInline.WhiteSpace));
    CheckEquals('A B', tInline.TextContent);

    tInherit := TSvgTextNode(docNode.FindNodeById('tInherit'));
    CheckEquals(Ord(wsPreWrap), Ord(tInherit.WhiteSpace));
    CheckEquals('  Inherited   spaces  ', tInherit.TextContent);

    tChildOverride := TSvgTextNode(docNode.FindNodeById('tChildOverride'));
    CheckEquals(Ord(wsNormal), Ord(tChildOverride.WhiteSpace));
    CheckEquals('Overridden spaces', tChildOverride.TextContent);

    // Explicit white-space must win over xml:space regardless of attribute order
    tPrecedence1 := TSvgTextNode(docNode.FindNodeById('tPrecedence1'));
    CheckEquals(Ord(wsNormal), Ord(tPrecedence1.WhiteSpace));
    CheckEquals('A B', tPrecedence1.TextContent);

    tPrecedence2 := TSvgTextNode(docNode.FindNodeById('tPrecedence2'));
    CheckEquals(Ord(wsNormal), Ord(tPrecedence2.WhiteSpace));
    CheckEquals('A B', tPrecedence2.TextContent);

    // SVGWG text-anchor-middle.svg pattern
    tPreLine := TSvgTextNode(docNode.FindNodeById('tPreLine'));
    CheckEquals(Ord(wsPreLine), Ord(tPreLine.WhiteSpace));
    CheckEquals('This multi-line text is', tPreLine.TextContent);
    CheckEquals(1, tPreLine.Children.Count);
    CheckEquals('anchored to the middle.', TSvgTSpanNode(tPreLine.Children[0]).TextContent);
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestXmlSpaceAndMixedTSpanWhitespace;

  function FlattenText(ANode: TSvgTextPositioningNode): UnicodeString;
  var
    Child: TSvgNode;
  begin
    Result := ANode.TextContent;
    for Child in ANode.Children do
      if Child is TSvgTextPositioningNode then
        Result := Result + FlattenText(TSvgTextPositioningNode(Child));
  end;

var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  tPreserve, tMix1, tMix2, tMix3, tNested, tAdjacent, tChunks: TSvgTextNode;
begin
  xml :=
    '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
    // resvg text/text/xml-space.svg
    '  <text id="tPreserve" xml:space="preserve">A   lot     of'#10#10#10'        spaces</text>' +
    // resvg text/tspan/mixed-xml-space-1.svg
    '  <text id="tMix1">'#10 +
    '    Text  <tspan xml:space="preserve">  Text  </tspan>  Text'#10 +
    '  </text>' +
    // resvg text/tspan/mixed-xml-space-2.svg
    '  <text id="tMix2" xml:space="preserve">  Text  <tspan xml:space="default">  Text  </tspan>  Text  </text>' +
    // resvg text/tspan/mixed-xml-space-3.svg
    '  <text id="tMix3" xml:space="preserve">'#10 +
    '    <tspan xml:space="default">'#10 +
    '      Text'#10 +
    '      <tspan xml:space="preserve">'#10 +
    '        Text'#10 +
    '      </tspan>'#10 +
    '    </tspan>'#10 +
    '  </text>' +
    // resvg text/tspan/nested-whitespaces.svg
    '  <text id="tNested">'#10 +
    '    <tspan>'#10 +
    '      <tspan>'#10 +
    '        <tspan>'#10 +
    '          Text'#10 +
    '        </tspan>'#10 +
    '      </tspan>'#10 +
    '    </tspan>'#10 +
    '  </text>' +
    // Space between adjacent tspans (requires xpoKeepWhiteSpace)
    '  <text id="tAdjacent"><tspan>Hello</tspan> <tspan>World</tspan></text>' +
    // Multiple text chunks (pseudo-multi-line.svg)
    '  <text id="tChunks">'#10 +
    '    <tspan x="40" y="60">'#10'      Line 1'#10'    </tspan>'#10 +
    '    <tspan x="40" y="100">'#10'      Line 2'#10'    </tspan>'#10 +
    '  </text>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode, 'Document node should be parsed');
  try
    tPreserve := TSvgTextNode(docNode.FindNodeById('tPreserve'));
    CheckEquals('A   lot     of           spaces', tPreserve.TextContent,
      'xml:space="preserve" should preserve spaces and convert each newline to a space');

    tMix1 := TSvgTextNode(docNode.FindNodeById('tMix1'));
    CheckEquals('Text   Text  Text', FlattenText(tMix1),
      'mixed-xml-space-1 should resolve to 3 spaces then 2 spaces');

    tMix2 := TSvgTextNode(docNode.FindNodeById('tMix2'));
    CheckEquals('  Text  Text   Text  ', FlattenText(tMix2),
      'mixed-xml-space-2 should resolve to 2 leading, 2, 3, 2 trailing spaces');

    tMix3 := TSvgTextNode(docNode.FindNodeById('tMix3'));
    // 5 leading spaces (1 newline + 4 spaces) + "Text " + 9 spaces (1 newline + 8 spaces) + "Text" + 7 spaces + 3 trailing spaces
    CheckEquals('     Text          Text          ', FlattenText(tMix3),
      'mixed-xml-space-3 should preserve outer and inner spaces while collapsing middle default tspan');

    tNested := TSvgTextNode(docNode.FindNodeById('tNested'));
    CheckEquals('Text', FlattenText(tNested),
      'nested-whitespaces should resolve to "Text" with no leading or trailing spaces');

    tAdjacent := TSvgTextNode(docNode.FindNodeById('tAdjacent'));
    CheckEquals('Hello World', FlattenText(tAdjacent),
      'Whitespace-only text between adjacent tspans should be preserved as a single space');

    tChunks := TSvgTextNode(docNode.FindNodeById('tChunks'));
    CheckEquals(2, tChunks.Children.Count, 'Empty anonymous spans between chunks should be pruned');
    CheckEquals('Line 1', TSvgTSpanNode(tChunks.Children[0]).TextContent);
    CheckEquals('Line 2', TSvgTSpanNode(tChunks.Children[1]).TextContent);
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestTextAreaWhiteSpaceModes;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  taNormal, taPre, taPreLine: TSvgTextAreaNode;
begin
  xml :=
    '<svg width="200" height="200" xmlns="http://www.w3.org/2000/svg">' +
    '  <textArea id="taNormal" x="0" y="0" width="100" height="100">'#10 +
    '    Hello   world'#10 +
    '    next   line'#10 +
    '  </textArea>' +
    '  <textArea id="taPre" x="0" y="0" width="100" height="100" white-space="pre">  A   B'#10'  C  </textArea>' +
    '  <textArea id="taPreLine" x="0" y="0" width="100" height="100" white-space="pre-line">  A   B  '#10'  C   D  </textArea>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode, 'Document node should be parsed');
  try
    taNormal := TSvgTextAreaNode(docNode.FindNodeById('taNormal'));
    CheckEquals('Hello world next line', taNormal.TextContent,
      'textArea with white-space="normal" should collapse spaces and source newlines');

    taPre := TSvgTextAreaNode(docNode.FindNodeById('taPre'));
    CheckEquals('  A   B'#10'  C  ', taPre.TextContent,
      'textArea with white-space="pre" should preserve both spaces and newlines');

    taPreLine := TSvgTextAreaNode(docNode.FindNodeById('taPreLine'));
    CheckEquals('A B'#10'C D', taPreLine.TextContent,
      'textArea with white-space="pre-line" should preserve newlines while collapsing spaces');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestKerningAndFontKerningParsingAndInheritance;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  tDefault, tZero, tPercent, tAuto, tInvalid, tInherit, tCssNone, tAttrIgnored, tCssInherit: TSvgTextNode;
  ClonedNode: TSvgNode;
  fk: TSvgFontKerning;
begin
  // Direct type parser tests
  CheckTrue(TryParseSvgFontKerning(TValuePUtf8Char.FromString('auto'), fk));
  CheckEquals(Ord(kernAuto), Ord(fk));
  CheckTrue(TryParseSvgFontKerning(TValuePUtf8Char.FromString(' normal '), fk));
  CheckEquals(Ord(kernNormal), Ord(fk));
  CheckTrue(TryParseSvgFontKerning(TValuePUtf8Char.FromString('NONE'), fk));
  CheckEquals(Ord(kernNone), Ord(fk));
  CheckFalse(TryParseSvgFontKerning(TValuePUtf8Char.FromString('invalid'), fk));

  CheckEquals('auto', SvgFontKerningToString(kernAuto));
  CheckEquals('normal', SvgFontKerningToString(kernNormal));
  CheckEquals('none', SvgFontKerningToString(kernNone));

  xml :=
    '<svg width="200" height="200" xmlns="http://www.w3.org/2000/svg">' +
    '  <style>' +
    '    .fk-none { font-kerning: none; }' +
    '  </style>' +
    '  <text id="tDefault">AVA</text>' +
    '  <text id="tZero" kerning="0">AVA</text>' +
    '  <text id="tPercent" kerning="10%">Text</text>' +
    '  <g kerning="4px" style="font-kerning: none">' +
    '    <text id="tInherit">AVA</text>' +
    '    <text id="tAuto" kerning="auto" style="font-kerning: normal">AVA</text>' +
    '    <text id="tInvalid" kerning="bogus">AVA</text>' +
    '  </g>' +
    '  <text id="tCssNone" class="fk-none">AVA</text>' +
    '  <text id="tAttrIgnored" font-kerning="none">AVA</text>' +
    '  <g class="fk-none">' +
    '    <text id="tCssInherit" style="font-kerning: inherit">AVA</text>' +
    '  </g>' +
    '</svg>';

  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode, 'Document node should be parsed');
  try
    tDefault := TSvgTextNode(docNode.FindNodeById('tDefault'));
    CheckTrue(tDefault.Kerning.IsAuto, 'Default kerning should be auto');
    CheckEquals(0.0, tDefault.GetKerningPx(200.0), 0.001);
    CheckEquals(Ord(kernAuto), Ord(tDefault.FontKerning));

    tZero := TSvgTextNode(docNode.FindNodeById('tZero'));
    CheckFalse(tZero.Kerning.IsAuto, 'kerning="0" should not be auto');
    CheckEquals(0.0, tZero.GetKerningPx(200.0), 0.001);

    tPercent := TSvgTextNode(docNode.FindNodeById('tPercent'));
    CheckFalse(tPercent.Kerning.IsAuto, 'kerning="10%" should not be auto');
    CheckEquals(Ord(suPercent), Ord(tPercent.Kerning.UnitType));
    CheckEquals(20.0, tPercent.GetKerningPx(200.0), 0.001);

    tInherit := TSvgTextNode(docNode.FindNodeById('tInherit'));
    CheckFalse(tInherit.Kerning.IsAuto);
    CheckEquals(4.0, tInherit.GetKerningPx(200.0), 0.001);
    CheckEquals(Ord(kernNone), Ord(tInherit.FontKerning));

    tAuto := TSvgTextNode(docNode.FindNodeById('tAuto'));
    CheckTrue(tAuto.Kerning.IsAuto, 'kerning="auto" should override inherited length');
    CheckEquals(Ord(kernNormal), Ord(tAuto.FontKerning));

    tInvalid := TSvgTextNode(docNode.FindNodeById('tInvalid'));
    CheckFalse(tInvalid.Kerning.IsAuto, 'Invalid kerning value should preserve inherited kerning');
    CheckEquals(4.0, tInvalid.GetKerningPx(200.0), 0.001);

    tCssNone := TSvgTextNode(docNode.FindNodeById('tCssNone'));
    CheckEquals(Ord(kernNone), Ord(tCssNone.FontKerning));

    tAttrIgnored := TSvgTextNode(docNode.FindNodeById('tAttrIgnored'));
    CheckEquals(Ord(kernAuto), Ord(tAttrIgnored.FontKerning),
      'font-kerning XML attribute (outside style/CSS) should be ignored');

    tCssInherit := TSvgTextNode(docNode.FindNodeById('tCssInherit'));
    CheckEquals(Ord(kernNone), Ord(tCssInherit.FontKerning));

    // Verify Clone preserves Kerning and FontKerning
    ClonedNode := tInherit.Clone;
    try
      CheckFalse(ClonedNode.Kerning.IsAuto);
      CheckEquals(4.0, ClonedNode.GetKerningPx(200.0), 0.001);
      CheckEquals(Ord(kernNone), Ord(ClonedNode.FontKerning));
    finally
      ClonedNode.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestClipPathCircleParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  rDefault, rStroke, rView, rCss, rInline, rOverrideNone, rInvalid: TSvgNode;
  ClonedNode: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <style>.css-clip { clip-path: circle(35px at 25% 75%) view-box; }</style>' +
         '  <defs><clipPath id="c1"><rect width="10" height="10"/></clipPath></defs>' +
         '  <rect id="rDefault" x="20" y="20" width="160" height="160" clip-path="circle()"/>' +
         '  <rect id="rStroke" x="40" y="40" width="120" height="120" clip-path="circle() stroke-box"/>' +
         '  <rect id="rView" x="20" y="20" width="160" height="160" clip-path="view-box circle(farthest-side at left 10px top 20px)"/>' +
         '  <rect id="rCss" class="css-clip" width="100" height="100"/>' +
         '  <rect id="rInline" style="clip-path: circle(40% at center);" width="100" height="100"/>' +
         '  <rect id="rOverrideNone" clip-path="circle()" style="clip-path: none;" width="100" height="100"/>' +
         '  <rect id="rInvalid" clip-path="circle(-10px)" width="100" height="100"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    rDefault := docNode.FindNodeById('rDefault');
    Check(rDefault <> nil);
    CheckTrue(rDefault.HasClipPath, 'rDefault should have clip-path');
    CheckEquals('', string(rDefault.ClipPathID));
    CheckEquals(Ord(cskCircle), Ord(rDefault.ClipPathShape.Kind));
    CheckEquals(Ord(cgbDefault), Ord(rDefault.ClipPathShape.GeometryBox));
    CheckEquals(Ord(crkClosestSide), Ord(rDefault.ClipPathShape.Circle.Radius.Kind));

    rStroke := docNode.FindNodeById('rStroke');
    Check(rStroke <> nil);
    CheckTrue(rStroke.HasClipPath);
    CheckEquals(Ord(cskCircle), Ord(rStroke.ClipPathShape.Kind));
    CheckEquals(Ord(cgbStrokeBox), Ord(rStroke.ClipPathShape.GeometryBox));

    rView := docNode.FindNodeById('rView');
    Check(rView <> nil);
    CheckTrue(rView.HasClipPath);
    CheckEquals(Ord(cgbViewBox), Ord(rView.ClipPathShape.GeometryBox));
    CheckEquals(Ord(crkFarthestSide), Ord(rView.ClipPathShape.Circle.Radius.Kind));
    CheckEquals(10.0, rView.ClipPathShape.Circle.CenterX.Offset.Value, 1E-4);
    CheckEquals(20.0, rView.ClipPathShape.Circle.CenterY.Offset.Value, 1E-4);

    rCss := docNode.FindNodeById('rCss');
    Check(rCss <> nil);
    CheckTrue(rCss.HasClipPath);
    CheckEquals(Ord(cskCircle), Ord(rCss.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rCss.ClipPathShape.GeometryBox));
    CheckEquals(35.0, rCss.ClipPathShape.Circle.Radius.Value.Value, 1E-4);
    CheckEquals(25.0, rCss.ClipPathShape.Circle.CenterX.Offset.Value, 1E-4);
    CheckEquals(75.0, rCss.ClipPathShape.Circle.CenterY.Offset.Value, 1E-4);

    rInline := docNode.FindNodeById('rInline');
    Check(rInline <> nil);
    CheckTrue(rInline.HasClipPath);
    CheckEquals(40.0, rInline.ClipPathShape.Circle.Radius.Value.Value, 1E-4);
    CheckEquals(Ord(suPercent), Ord(rInline.ClipPathShape.Circle.Radius.Value.UnitType));

    rOverrideNone := docNode.FindNodeById('rOverrideNone');
    Check(rOverrideNone <> nil);
    CheckFalse(rOverrideNone.HasClipPath, 'style clip-path: none should clear presentation attribute clip-path');
    CheckTrue(rOverrideNone.ClipPathShape.IsNone);

    rInvalid := docNode.FindNodeById('rInvalid');
    Check(rInvalid <> nil);
    CheckFalse(rInvalid.HasClipPath, 'invalid negative circle radius should be ignored');

    // Verify Clone preserves ClipPathShape
    ClonedNode := rView.Clone;
    try
      CheckTrue(ClonedNode.HasClipPath);
      CheckEquals(Ord(cskCircle), Ord(ClonedNode.ClipPathShape.Kind));
      CheckEquals(Ord(cgbViewBox), Ord(ClonedNode.ClipPathShape.GeometryBox));
      CheckEquals(Ord(crkFarthestSide), Ord(ClonedNode.ClipPathShape.Circle.Radius.Kind));
      CheckEquals(10.0, ClonedNode.ClipPathShape.Circle.CenterX.Offset.Value, 1E-4);
    finally
      ClonedNode.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestClipPathEllipseParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  rDefault, rStroke, rView, rCss, rInline, rOverrideNone, rInvalidSingle, rInvalidNeg: TSvgNode;
  ClonedNode: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <style>.css-clip { clip-path: ellipse(45px 25px at 25% 75%) view-box; }</style>' +
         '  <rect id="rDefault" x="20" y="20" width="160" height="160" clip-path="ellipse()"/>' +
         '  <rect id="rStroke" x="40" y="40" width="120" height="120" clip-path="ellipse() stroke-box"/>' +
         '  <rect id="rView" x="20" y="20" width="160" height="160" clip-path="view-box ellipse(closest-side farthest-side at left 10px top 20px)"/>' +
         '  <rect id="rCss" class="css-clip" width="100" height="100"/>' +
         '  <rect id="rInline" style="clip-path: ellipse(40% 20% at center);" width="100" height="100"/>' +
         '  <rect id="rOverrideNone" clip-path="ellipse()" style="clip-path: none;" width="100" height="100"/>' +
         '  <rect id="rInvalidSingle" clip-path="ellipse(40px)" width="100" height="100"/>' +
         '  <rect id="rInvalidNeg" clip-path="ellipse(40px -10px)" width="100" height="100"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    rDefault := docNode.FindNodeById('rDefault');
    Check(rDefault <> nil);
    CheckTrue(rDefault.HasClipPath, 'rDefault should have clip-path');
    CheckEquals('', string(rDefault.ClipPathID));
    CheckEquals(Ord(cskEllipse), Ord(rDefault.ClipPathShape.Kind));
    CheckEquals(Ord(cgbDefault), Ord(rDefault.ClipPathShape.GeometryBox));
    CheckEquals(Ord(crkClosestSide), Ord(rDefault.ClipPathShape.Ellipse.RadiusX.Kind));
    CheckEquals(Ord(crkClosestSide), Ord(rDefault.ClipPathShape.Ellipse.RadiusY.Kind));

    rStroke := docNode.FindNodeById('rStroke');
    Check(rStroke <> nil);
    CheckTrue(rStroke.HasClipPath);
    CheckEquals(Ord(cskEllipse), Ord(rStroke.ClipPathShape.Kind));
    CheckEquals(Ord(cgbStrokeBox), Ord(rStroke.ClipPathShape.GeometryBox));

    rView := docNode.FindNodeById('rView');
    Check(rView <> nil);
    CheckTrue(rView.HasClipPath);
    CheckEquals(Ord(cskEllipse), Ord(rView.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rView.ClipPathShape.GeometryBox));
    CheckEquals(Ord(crkClosestSide), Ord(rView.ClipPathShape.Ellipse.RadiusX.Kind));
    CheckEquals(Ord(crkFarthestSide), Ord(rView.ClipPathShape.Ellipse.RadiusY.Kind));
    CheckEquals(10.0, rView.ClipPathShape.Ellipse.CenterX.Offset.Value, 1E-4);
    CheckEquals(20.0, rView.ClipPathShape.Ellipse.CenterY.Offset.Value, 1E-4);

    rCss := docNode.FindNodeById('rCss');
    Check(rCss <> nil);
    CheckTrue(rCss.HasClipPath);
    CheckEquals(Ord(cskEllipse), Ord(rCss.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rCss.ClipPathShape.GeometryBox));
    CheckEquals(45.0, rCss.ClipPathShape.Ellipse.RadiusX.Value.Value, 1E-4);
    CheckEquals(25.0, rCss.ClipPathShape.Ellipse.RadiusY.Value.Value, 1E-4);
    CheckEquals(25.0, rCss.ClipPathShape.Ellipse.CenterX.Offset.Value, 1E-4);
    CheckEquals(75.0, rCss.ClipPathShape.Ellipse.CenterY.Offset.Value, 1E-4);

    rInline := docNode.FindNodeById('rInline');
    Check(rInline <> nil);
    CheckTrue(rInline.HasClipPath);
    CheckEquals(Ord(cskEllipse), Ord(rInline.ClipPathShape.Kind));
    CheckEquals(40.0, rInline.ClipPathShape.Ellipse.RadiusX.Value.Value, 1E-4);
    CheckEquals(Ord(suPercent), Ord(rInline.ClipPathShape.Ellipse.RadiusX.Value.UnitType));
    CheckEquals(20.0, rInline.ClipPathShape.Ellipse.RadiusY.Value.Value, 1E-4);
    CheckEquals(Ord(suPercent), Ord(rInline.ClipPathShape.Ellipse.RadiusY.Value.UnitType));

    rOverrideNone := docNode.FindNodeById('rOverrideNone');
    Check(rOverrideNone <> nil);
    CheckFalse(rOverrideNone.HasClipPath, 'style clip-path: none should clear presentation attribute clip-path');
    CheckTrue(rOverrideNone.ClipPathShape.IsNone);

    rInvalidSingle := docNode.FindNodeById('rInvalidSingle');
    Check(rInvalidSingle <> nil);
    CheckFalse(rInvalidSingle.HasClipPath, 'invalid single-radius ellipse should be ignored');

    rInvalidNeg := docNode.FindNodeById('rInvalidNeg');
    Check(rInvalidNeg <> nil);
    CheckFalse(rInvalidNeg.HasClipPath, 'invalid negative ellipse radius should be ignored');

    // Verify Clone preserves ClipPathShape
    ClonedNode := rView.Clone;
    try
      CheckTrue(ClonedNode.HasClipPath);
      CheckEquals(Ord(cskEllipse), Ord(ClonedNode.ClipPathShape.Kind));
      CheckEquals(Ord(cgbViewBox), Ord(ClonedNode.ClipPathShape.GeometryBox));
      CheckEquals(Ord(crkClosestSide), Ord(ClonedNode.ClipPathShape.Ellipse.RadiusX.Kind));
      CheckEquals(Ord(crkFarthestSide), Ord(ClonedNode.ClipPathShape.Ellipse.RadiusY.Kind));
      CheckEquals(10.0, ClonedNode.ClipPathShape.Ellipse.CenterX.Offset.Value, 1E-4);
      CheckEquals(20.0, ClonedNode.ClipPathShape.Ellipse.CenterY.Offset.Value, 1E-4);
    finally
      ClonedNode.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestClipPathRectParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  rBasic, rStroke, rView, rCss, rInline, rOverrideNone, rInvalid: TSvgNode;
  ClonedNode: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <style>.css-clip { clip-path: rect(10px 180px 160px 20px round 15px 10px) view-box; }</style>' +
         '  <rect id="rBasic" x="20" y="20" width="160" height="160" clip-path="rect(10px 90% 80% auto)"/>' +
         '  <rect id="rStroke" x="40" y="40" width="120" height="120" clip-path="rect(auto auto auto auto) stroke-box"/>' +
         '  <rect id="rView" x="20" y="20" width="160" height="160" clip-path="view-box rect(5px 195px 195px 5px round 20px / 10px)"/>' +
         '  <rect id="rCss" class="css-clip" width="100" height="100"/>' +
         '  <rect id="rInline" style="clip-path: rect(0 50% 50% 0 round 8px);" width="100" height="100"/>' +
         '  <rect id="rOverrideNone" clip-path="rect(0 100px 100px 0)" style="clip-path: none;" width="100" height="100"/>' +
         '  <rect id="rInvalid" clip-path="rect(10px, 90px, 80px, 20px)" width="100" height="100"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    rBasic := docNode.FindNodeById('rBasic');
    Check(rBasic <> nil);
    CheckTrue(rBasic.HasClipPath);
    CheckEquals('', string(rBasic.ClipPathID));
    CheckEquals(Ord(cskRect), Ord(rBasic.ClipPathShape.Kind));
    CheckEquals(Ord(cgbDefault), Ord(rBasic.ClipPathShape.GeometryBox));
    CheckEquals(10.0, rBasic.ClipPathShape.Rect.Top.Value, 1E-4);
    CheckEquals(90.0, rBasic.ClipPathShape.Rect.Right.Value, 1E-4);
    CheckEquals(80.0, rBasic.ClipPathShape.Rect.Bottom.Value, 1E-4);
    CheckTrue(rBasic.ClipPathShape.Rect.Left.IsAuto);
    CheckFalse(rBasic.ClipPathShape.Rect.BorderRadius.HasRadius);

    rStroke := docNode.FindNodeById('rStroke');
    Check(rStroke <> nil);
    CheckTrue(rStroke.HasClipPath);
    CheckEquals(Ord(cskRect), Ord(rStroke.ClipPathShape.Kind));
    CheckEquals(Ord(cgbStrokeBox), Ord(rStroke.ClipPathShape.GeometryBox));

    rView := docNode.FindNodeById('rView');
    Check(rView <> nil);
    CheckTrue(rView.HasClipPath);
    CheckEquals(Ord(cskRect), Ord(rView.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rView.ClipPathShape.GeometryBox));
    CheckTrue(rView.ClipPathShape.Rect.BorderRadius.HasRadius);
    CheckEquals(20.0, rView.ClipPathShape.Rect.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
    CheckEquals(10.0, rView.ClipPathShape.Rect.BorderRadius.RadiusY[ccTopLeft].Value, 1E-4);

    rCss := docNode.FindNodeById('rCss');
    Check(rCss <> nil);
    CheckTrue(rCss.HasClipPath);
    CheckEquals(Ord(cskRect), Ord(rCss.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rCss.ClipPathShape.GeometryBox));
    CheckEquals(15.0, rCss.ClipPathShape.Rect.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
    CheckEquals(10.0, rCss.ClipPathShape.Rect.BorderRadius.RadiusX[ccTopRight].Value, 1E-4);

    rInline := docNode.FindNodeById('rInline');
    Check(rInline <> nil);
    CheckTrue(rInline.HasClipPath);
    CheckEquals(Ord(cskRect), Ord(rInline.ClipPathShape.Kind));
    CheckEquals(8.0, rInline.ClipPathShape.Rect.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);

    rOverrideNone := docNode.FindNodeById('rOverrideNone');
    Check(rOverrideNone <> nil);
    CheckFalse(rOverrideNone.HasClipPath);
    CheckTrue(rOverrideNone.ClipPathShape.IsNone);

    rInvalid := docNode.FindNodeById('rInvalid');
    Check(rInvalid <> nil);
    CheckFalse(rInvalid.HasClipPath, 'comma-separated rect() should be ignored');

    // Verify Clone preserves ClipPathShape
    ClonedNode := rView.Clone;
    try
      CheckTrue(ClonedNode.HasClipPath);
      CheckEquals(Ord(cskRect), Ord(ClonedNode.ClipPathShape.Kind));
      CheckEquals(Ord(cgbViewBox), Ord(ClonedNode.ClipPathShape.GeometryBox));
      CheckEquals(5.0, ClonedNode.ClipPathShape.Rect.Top.Value, 1E-4);
      CheckEquals(20.0, ClonedNode.ClipPathShape.Rect.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
      CheckEquals(10.0, ClonedNode.ClipPathShape.Rect.BorderRadius.RadiusY[ccTopLeft].Value, 1E-4);
    finally
      ClonedNode.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestClipPathInsetParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  rBasic, rStroke, rView, rCss, rInline, rOverrideNone, rInvalid: TSvgNode;
  ClonedNode: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <style>.css-clip { clip-path: inset(10px 20px round 15px 5px) view-box; }</style>' +
         '  <rect id="rBasic" x="20" y="20" width="160" height="160" clip-path="inset(10px 20% 30px)"/>' +
         '  <rect id="rStroke" x="40" y="40" width="120" height="120" clip-path="inset(10px) stroke-box"/>' +
         '  <rect id="rView" x="20" y="20" width="160" height="160" clip-path="view-box inset(5px 10px 15px 20px round 20px / 10px)"/>' +
         '  <rect id="rCss" class="css-clip" width="100" height="100"/>' +
         '  <rect id="rInline" style="clip-path: inset(25% round 8px);" width="100" height="100"/>' +
         '  <rect id="rOverrideNone" clip-path="inset(10px)" style="clip-path: none;" width="100" height="100"/>' +
         '  <rect id="rInvalid" clip-path="inset()" width="100" height="100"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    rBasic := docNode.FindNodeById('rBasic');
    Check(rBasic <> nil);
    CheckTrue(rBasic.HasClipPath);
    CheckEquals('', string(rBasic.ClipPathID));
    CheckEquals(Ord(cskInset), Ord(rBasic.ClipPathShape.Kind));
    CheckEquals(Ord(cgbDefault), Ord(rBasic.ClipPathShape.GeometryBox));
    CheckEquals(10.0, rBasic.ClipPathShape.Inset.Top.Value, 1E-4);
    CheckEquals(20.0, rBasic.ClipPathShape.Inset.Right.Value, 1E-4);
    CheckEquals(30.0, rBasic.ClipPathShape.Inset.Bottom.Value, 1E-4);
    CheckEquals(20.0, rBasic.ClipPathShape.Inset.Left.Value, 1E-4);
    CheckFalse(rBasic.ClipPathShape.Inset.BorderRadius.HasRadius);

    rStroke := docNode.FindNodeById('rStroke');
    Check(rStroke <> nil);
    CheckTrue(rStroke.HasClipPath);
    CheckEquals(Ord(cskInset), Ord(rStroke.ClipPathShape.Kind));
    CheckEquals(Ord(cgbStrokeBox), Ord(rStroke.ClipPathShape.GeometryBox));

    rView := docNode.FindNodeById('rView');
    Check(rView <> nil);
    CheckTrue(rView.HasClipPath);
    CheckEquals(Ord(cskInset), Ord(rView.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rView.ClipPathShape.GeometryBox));
    CheckTrue(rView.ClipPathShape.Inset.BorderRadius.HasRadius);
    CheckEquals(20.0, rView.ClipPathShape.Inset.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
    CheckEquals(10.0, rView.ClipPathShape.Inset.BorderRadius.RadiusY[ccTopLeft].Value, 1E-4);

    rCss := docNode.FindNodeById('rCss');
    Check(rCss <> nil);
    CheckTrue(rCss.HasClipPath);
    CheckEquals(Ord(cskInset), Ord(rCss.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rCss.ClipPathShape.GeometryBox));
    CheckEquals(15.0, rCss.ClipPathShape.Inset.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
    CheckEquals(5.0, rCss.ClipPathShape.Inset.BorderRadius.RadiusX[ccTopRight].Value, 1E-4);

    rInline := docNode.FindNodeById('rInline');
    Check(rInline <> nil);
    CheckTrue(rInline.HasClipPath);
    CheckEquals(Ord(cskInset), Ord(rInline.ClipPathShape.Kind));
    CheckEquals(25.0, rInline.ClipPathShape.Inset.Top.Value, 1E-4);
    CheckEquals(Ord(suPercent), Ord(rInline.ClipPathShape.Inset.Top.UnitType));

    rOverrideNone := docNode.FindNodeById('rOverrideNone');
    Check(rOverrideNone <> nil);
    CheckFalse(rOverrideNone.HasClipPath);
    CheckTrue(rOverrideNone.ClipPathShape.IsNone);

    rInvalid := docNode.FindNodeById('rInvalid');
    Check(rInvalid <> nil);
    CheckFalse(rInvalid.HasClipPath, 'empty inset() should be ignored');

    // Verify Clone preserves ClipPathShape
    ClonedNode := rView.Clone;
    try
      CheckTrue(ClonedNode.HasClipPath);
      CheckEquals(Ord(cskInset), Ord(ClonedNode.ClipPathShape.Kind));
      CheckEquals(Ord(cgbViewBox), Ord(ClonedNode.ClipPathShape.GeometryBox));
      CheckEquals(5.0, ClonedNode.ClipPathShape.Inset.Top.Value, 1E-4);
      CheckEquals(20.0, ClonedNode.ClipPathShape.Inset.Left.Value, 1E-4);
      CheckEquals(20.0, ClonedNode.ClipPathShape.Inset.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
      CheckEquals(10.0, ClonedNode.ClipPathShape.Inset.BorderRadius.RadiusY[ccTopLeft].Value, 1E-4);
    finally
      ClonedNode.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestClipPathXywhParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  rBasic, rStroke, rView, rCss, rInline, rOverrideNone, rInvalid: TSvgNode;
  ClonedNode: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <style>.css-clip { clip-path: xywh(10px 20px 120px 80px round 15px 5px) view-box; }</style>' +
         '  <rect id="rBasic" x="20" y="20" width="160" height="160" clip-path="xywh(10px 20% 80% 60px)"/>' +
         '  <rect id="rStroke" x="40" y="40" width="120" height="120" clip-path="xywh(0 0 100% 50%) stroke-box"/>' +
         '  <rect id="rView" x="20" y="20" width="160" height="160" clip-path="view-box xywh(5px 10px 180px 160px round 20px / 10px)"/>' +
         '  <rect id="rCss" class="css-clip" width="100" height="100"/>' +
         '  <rect id="rInline" style="clip-path: xywh(25% 25% 50% 50% round 8px);" width="100" height="100"/>' +
         '  <rect id="rOverrideNone" clip-path="xywh(0 0 100px 100px)" style="clip-path: none;" width="100" height="100"/>' +
         '  <rect id="rInvalid" clip-path="xywh(0 0 -10px 50px)" width="100" height="100"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    rBasic := docNode.FindNodeById('rBasic');
    Check(rBasic <> nil);
    CheckTrue(rBasic.HasClipPath);
    CheckEquals('', string(rBasic.ClipPathID));
    CheckEquals(Ord(cskXywh), Ord(rBasic.ClipPathShape.Kind));
    CheckEquals(Ord(cgbDefault), Ord(rBasic.ClipPathShape.GeometryBox));
    CheckEquals(10.0, rBasic.ClipPathShape.Xywh.X.Value, 1E-4);
    CheckEquals(20.0, rBasic.ClipPathShape.Xywh.Y.Value, 1E-4);
    CheckEquals(80.0, rBasic.ClipPathShape.Xywh.Width.Value, 1E-4);
    CheckEquals(60.0, rBasic.ClipPathShape.Xywh.Height.Value, 1E-4);
    CheckFalse(rBasic.ClipPathShape.Xywh.BorderRadius.HasRadius);

    rStroke := docNode.FindNodeById('rStroke');
    Check(rStroke <> nil);
    CheckTrue(rStroke.HasClipPath);
    CheckEquals(Ord(cskXywh), Ord(rStroke.ClipPathShape.Kind));
    CheckEquals(Ord(cgbStrokeBox), Ord(rStroke.ClipPathShape.GeometryBox));

    rView := docNode.FindNodeById('rView');
    Check(rView <> nil);
    CheckTrue(rView.HasClipPath);
    CheckEquals(Ord(cskXywh), Ord(rView.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rView.ClipPathShape.GeometryBox));
    CheckTrue(rView.ClipPathShape.Xywh.BorderRadius.HasRadius);
    CheckEquals(20.0, rView.ClipPathShape.Xywh.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
    CheckEquals(10.0, rView.ClipPathShape.Xywh.BorderRadius.RadiusY[ccTopLeft].Value, 1E-4);

    rCss := docNode.FindNodeById('rCss');
    Check(rCss <> nil);
    CheckTrue(rCss.HasClipPath);
    CheckEquals(Ord(cskXywh), Ord(rCss.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rCss.ClipPathShape.GeometryBox));
    CheckEquals(15.0, rCss.ClipPathShape.Xywh.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
    CheckEquals(5.0, rCss.ClipPathShape.Xywh.BorderRadius.RadiusX[ccTopRight].Value, 1E-4);

    rInline := docNode.FindNodeById('rInline');
    Check(rInline <> nil);
    CheckTrue(rInline.HasClipPath);
    CheckEquals(Ord(cskXywh), Ord(rInline.ClipPathShape.Kind));
    CheckEquals(50.0, rInline.ClipPathShape.Xywh.Width.Value, 1E-4);
    CheckEquals(Ord(suPercent), Ord(rInline.ClipPathShape.Xywh.Width.UnitType));

    rOverrideNone := docNode.FindNodeById('rOverrideNone');
    Check(rOverrideNone <> nil);
    CheckFalse(rOverrideNone.HasClipPath);
    CheckTrue(rOverrideNone.ClipPathShape.IsNone);

    rInvalid := docNode.FindNodeById('rInvalid');
    Check(rInvalid <> nil);
    CheckFalse(rInvalid.HasClipPath, 'negative width xywh() should be ignored');

    // Verify Clone preserves ClipPathShape
    ClonedNode := rView.Clone;
    try
      CheckTrue(ClonedNode.HasClipPath);
      CheckEquals(Ord(cskXywh), Ord(ClonedNode.ClipPathShape.Kind));
      CheckEquals(Ord(cgbViewBox), Ord(ClonedNode.ClipPathShape.GeometryBox));
      CheckEquals(5.0, ClonedNode.ClipPathShape.Xywh.X.Value, 1E-4);
      CheckEquals(180.0, ClonedNode.ClipPathShape.Xywh.Width.Value, 1E-4);
      CheckEquals(20.0, ClonedNode.ClipPathShape.Xywh.BorderRadius.RadiusX[ccTopLeft].Value, 1E-4);
      CheckEquals(10.0, ClonedNode.ClipPathShape.Xywh.BorderRadius.RadiusY[ccTopLeft].Value, 1E-4);
    finally
      ClonedNode.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestClipPathGeometryBoxParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  rFill, rStroke, rView, rCss, rInline, rOverrideNone, rInvalid: TSvgNode;
  ClonedNode: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <style>.css-clip { clip-path: view-box; }</style>' +
         '  <rect id="rFill" x="20" y="20" width="160" height="160" clip-path="fill-box"/>' +
         '  <rect id="rStroke" x="40" y="40" width="120" height="120" clip-path="stroke-box"/>' +
         '  <rect id="rView" x="20" y="20" width="160" height="160" clip-path="border-box"/>' +
         '  <rect id="rCss" class="css-clip" width="100" height="100"/>' +
         '  <rect id="rInline" style="clip-path: padding-box;" width="100" height="100"/>' +
         '  <rect id="rOverrideNone" clip-path="fill-box" style="clip-path: none;" width="100" height="100"/>' +
         '  <rect id="rInvalid" clip-path="fill-box stroke-box" width="100" height="100"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    rFill := docNode.FindNodeById('rFill');
    Check(rFill <> nil);
    CheckTrue(rFill.HasClipPath);
    CheckEquals('', string(rFill.ClipPathID));
    CheckEquals(Ord(cskGeometryBox), Ord(rFill.ClipPathShape.Kind));
    CheckEquals(Ord(cgbFillBox), Ord(rFill.ClipPathShape.GeometryBox));

    rStroke := docNode.FindNodeById('rStroke');
    Check(rStroke <> nil);
    CheckTrue(rStroke.HasClipPath);
    CheckEquals(Ord(cskGeometryBox), Ord(rStroke.ClipPathShape.Kind));
    CheckEquals(Ord(cgbStrokeBox), Ord(rStroke.ClipPathShape.GeometryBox));

    rView := docNode.FindNodeById('rView');
    Check(rView <> nil);
    CheckTrue(rView.HasClipPath);
    CheckEquals(Ord(cskGeometryBox), Ord(rView.ClipPathShape.Kind));
    CheckEquals(Ord(cgbBorderBox), Ord(rView.ClipPathShape.GeometryBox));

    rCss := docNode.FindNodeById('rCss');
    Check(rCss <> nil);
    CheckTrue(rCss.HasClipPath);
    CheckEquals(Ord(cskGeometryBox), Ord(rCss.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rCss.ClipPathShape.GeometryBox));

    rInline := docNode.FindNodeById('rInline');
    Check(rInline <> nil);
    CheckTrue(rInline.HasClipPath);
    CheckEquals(Ord(cskGeometryBox), Ord(rInline.ClipPathShape.Kind));
    CheckEquals(Ord(cgbPaddingBox), Ord(rInline.ClipPathShape.GeometryBox));

    rOverrideNone := docNode.FindNodeById('rOverrideNone');
    Check(rOverrideNone <> nil);
    CheckFalse(rOverrideNone.HasClipPath);
    CheckTrue(rOverrideNone.ClipPathShape.IsNone);

    rInvalid := docNode.FindNodeById('rInvalid');
    Check(rInvalid <> nil);
    CheckFalse(rInvalid.HasClipPath, 'duplicate geometry-box should be ignored');

    // Verify Clone preserves ClipPathShape
    ClonedNode := rStroke.Clone;
    try
      CheckTrue(ClonedNode.HasClipPath);
      CheckEquals(Ord(cskGeometryBox), Ord(ClonedNode.ClipPathShape.Kind));
      CheckEquals(Ord(cgbStrokeBox), Ord(ClonedNode.ClipPathShape.GeometryBox));
    finally
      ClonedNode.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestClipPathPolygonParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  rBasic, rEvenOdd, rCss, rInline, rOverrideNone, rInvalid: TSvgNode;
  ClonedNode: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <style>.css-clip { clip-path: polygon(evenodd, 0 0, 100% 0, 50% 100%) view-box; }</style>' +
         '  <rect id="rBasic" x="20" y="20" width="160" height="160" clip-path="polygon(50% 0%, 100% 50%, 50% 100%, 0% 50%)"/>' +
         '  <rect id="rEvenOdd" x="40" y="40" width="120" height="120" clip-path="stroke-box polygon(evenodd, 0 0, 100px 0, 100px 100px)"/>' +
         '  <rect id="rCss" class="css-clip" width="100" height="100"/>' +
         '  <rect id="rInline" style="clip-path: polygon(10px 10px, 90px 10px, 50px 90px);" width="100" height="100"/>' +
         '  <rect id="rOverrideNone" clip-path="polygon(0 0, 100% 0, 50% 100%)" style="clip-path: none;" width="100" height="100"/>' +
         '  <rect id="rInvalid" clip-path="polygon(evenodd)" width="100" height="100"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    rBasic := docNode.FindNodeById('rBasic');
    Check(rBasic <> nil);
    CheckTrue(rBasic.HasClipPath);
    CheckEquals('', string(rBasic.ClipPathID));
    CheckEquals(Ord(cskPolygon), Ord(rBasic.ClipPathShape.Kind));
    CheckEquals(Ord(cgbDefault), Ord(rBasic.ClipPathShape.GeometryBox));
    CheckEquals(Ord(cfrNonZero), Ord(rBasic.ClipPathShape.FillRule));
    CheckEquals(4, Length(rBasic.ClipPathShape.PolygonPoints));
    CheckEquals(50.0, rBasic.ClipPathShape.PolygonPoints[0].X.Value, 1E-4);

    rEvenOdd := docNode.FindNodeById('rEvenOdd');
    Check(rEvenOdd <> nil);
    CheckTrue(rEvenOdd.HasClipPath);
    CheckEquals(Ord(cskPolygon), Ord(rEvenOdd.ClipPathShape.Kind));
    CheckEquals(Ord(cgbStrokeBox), Ord(rEvenOdd.ClipPathShape.GeometryBox));
    CheckEquals(Ord(cfrEvenOdd), Ord(rEvenOdd.ClipPathShape.FillRule));
    CheckEquals(3, Length(rEvenOdd.ClipPathShape.PolygonPoints));

    rCss := docNode.FindNodeById('rCss');
    Check(rCss <> nil);
    CheckTrue(rCss.HasClipPath);
    CheckEquals(Ord(cskPolygon), Ord(rCss.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rCss.ClipPathShape.GeometryBox));
    CheckEquals(Ord(cfrEvenOdd), Ord(rCss.ClipPathShape.FillRule));

    rInline := docNode.FindNodeById('rInline');
    Check(rInline <> nil);
    CheckTrue(rInline.HasClipPath);
    CheckEquals(Ord(cskPolygon), Ord(rInline.ClipPathShape.Kind));
    CheckEquals(3, Length(rInline.ClipPathShape.PolygonPoints));

    rOverrideNone := docNode.FindNodeById('rOverrideNone');
    Check(rOverrideNone <> nil);
    CheckFalse(rOverrideNone.HasClipPath);
    CheckTrue(rOverrideNone.ClipPathShape.IsNone);

    rInvalid := docNode.FindNodeById('rInvalid');
    Check(rInvalid <> nil);
    CheckFalse(rInvalid.HasClipPath, 'polygon without vertices should be ignored');

    // Verify Clone preserves ClipPathShape (including managed PolygonPoints array)
    ClonedNode := rEvenOdd.Clone;
    try
      CheckTrue(ClonedNode.HasClipPath);
      CheckEquals(Ord(cskPolygon), Ord(ClonedNode.ClipPathShape.Kind));
      CheckEquals(Ord(cgbStrokeBox), Ord(ClonedNode.ClipPathShape.GeometryBox));
      CheckEquals(Ord(cfrEvenOdd), Ord(ClonedNode.ClipPathShape.FillRule));
      CheckEquals(3, Length(ClonedNode.ClipPathShape.PolygonPoints));
      CheckEquals(100.0, ClonedNode.ClipPathShape.PolygonPoints[1].X.Value, 1E-4);
    finally
      ClonedNode.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestClipPathPathParsing;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  rBasic, rEvenOdd, rCss, rInline, rOverrideNone, rInvalid: TSvgNode;
  ClonedNode: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <style>.css-clip { clip-path: path(evenodd, "M 0 0 H 100 V 100 H 0 Z") view-box; }</style>' +
         '  <rect id="rBasic" x="20" y="20" width="160" height="160" clip-path="path(''M 0 0 L 160 0 L 80 160 Z'')"/>' +
         '  <rect id="rEvenOdd" x="40" y="40" width="120" height="120" clip-path="stroke-box path(evenodd, ''M 0 0 H 140 V 140 H 0 Z'')"/>' +
         '  <rect id="rCss" class="css-clip" width="100" height="100"/>' +
         '  <rect id="rInline" style="clip-path: path(''M 10 10 L 90 10 L 50 90 Z'');" width="100" height="100"/>' +
         '  <rect id="rOverrideNone" clip-path="path(''M 0 0 L 100 0 L 50 100 Z'')" style="clip-path: none;" width="100" height="100"/>' +
         '  <rect id="rInvalid" clip-path="path(M 0 0 L 10 10)" width="100" height="100"/>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    rBasic := docNode.FindNodeById('rBasic');
    Check(rBasic <> nil);
    CheckTrue(rBasic.HasClipPath);
    CheckEquals('', string(rBasic.ClipPathID));
    CheckEquals(Ord(cskPath), Ord(rBasic.ClipPathShape.Kind));
    CheckEquals(Ord(cgbDefault), Ord(rBasic.ClipPathShape.GeometryBox));
    CheckEquals(Ord(cfrNonZero), Ord(rBasic.ClipPathShape.FillRule));
    CheckEquals('M 0 0 L 160 0 L 80 160 Z', string(rBasic.ClipPathShape.PathData));

    rEvenOdd := docNode.FindNodeById('rEvenOdd');
    Check(rEvenOdd <> nil);
    CheckTrue(rEvenOdd.HasClipPath);
    CheckEquals(Ord(cskPath), Ord(rEvenOdd.ClipPathShape.Kind));
    CheckEquals(Ord(cgbStrokeBox), Ord(rEvenOdd.ClipPathShape.GeometryBox));
    CheckEquals(Ord(cfrEvenOdd), Ord(rEvenOdd.ClipPathShape.FillRule));
    CheckEquals('M 0 0 H 140 V 140 H 0 Z', string(rEvenOdd.ClipPathShape.PathData));

    rCss := docNode.FindNodeById('rCss');
    Check(rCss <> nil);
    CheckTrue(rCss.HasClipPath);
    CheckEquals(Ord(cskPath), Ord(rCss.ClipPathShape.Kind));
    CheckEquals(Ord(cgbViewBox), Ord(rCss.ClipPathShape.GeometryBox));
    CheckEquals(Ord(cfrEvenOdd), Ord(rCss.ClipPathShape.FillRule));
    CheckEquals('M 0 0 H 100 V 100 H 0 Z', string(rCss.ClipPathShape.PathData));

    rInline := docNode.FindNodeById('rInline');
    Check(rInline <> nil);
    CheckTrue(rInline.HasClipPath);
    CheckEquals(Ord(cskPath), Ord(rInline.ClipPathShape.Kind));
    CheckEquals('M 10 10 L 90 10 L 50 90 Z', string(rInline.ClipPathShape.PathData));

    rOverrideNone := docNode.FindNodeById('rOverrideNone');
    Check(rOverrideNone <> nil);
    CheckFalse(rOverrideNone.HasClipPath);
    CheckTrue(rOverrideNone.ClipPathShape.IsNone);

    rInvalid := docNode.FindNodeById('rInvalid');
    Check(rInvalid <> nil);
    CheckFalse(rInvalid.HasClipPath, 'unquoted path() should be ignored');

    // Verify Clone preserves ClipPathShape (including managed PathData string)
    ClonedNode := rEvenOdd.Clone;
    try
      CheckTrue(ClonedNode.HasClipPath);
      CheckEquals(Ord(cskPath), Ord(ClonedNode.ClipPathShape.Kind));
      CheckEquals(Ord(cgbStrokeBox), Ord(ClonedNode.ClipPathShape.GeometryBox));
      CheckEquals(Ord(cfrEvenOdd), Ord(ClonedNode.ClipPathShape.FillRule));
      CheckEquals('M 0 0 H 140 V 140 H 0 Z', string(ClonedNode.ClipPathShape.PathData));
    finally
      ClonedNode.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestTextDecorationParsingAndResolution;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  g1, g2, text1, text2, tspan1, tspan2, tspan3, tspanInherit, textInvalid: TSvgNode;
  ClonedNode: TSvgNode;
begin
  xml := '<svg width="200" height="200">' +
         '  <g id="g1" text-decoration="underline">' +
         '    <g id="g2" text-decoration="overline">' +
         '      <text id="text1" x="10" y="50" text-decoration="line-through">Text</text>' +
         '    </g>' +
         '    <text id="text2" x="10" y="100" fill="blue">' +
         '      <tspan id="tspan1" fill="green" text-decoration="overline">' +
         '        <tspan id="tspan2" fill="pink">Te</tspan>' +
         '        <tspan id="tspan3" fill="red" text-decoration="overline">xt</tspan>' +
         '        <tspan id="tspanInherit" fill="yellow" text-decoration="inherit">!</tspan>' +
         '      </tspan>' +
         '    </text>' +
         '  </g>' +
         '  <text id="textInvalid" x="10" y="150" text-decoration="underline,overline">Bad</text>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  Check(docNode <> nil, 'docNode should not be nil');
  try
    g1 := docNode.FindNodeById('g1');
    g2 := docNode.FindNodeById('g2');
    text1 := docNode.FindNodeById('text1');
    text2 := docNode.FindNodeById('text2');
    tspan1 := docNode.FindNodeById('tspan1');
    tspan2 := docNode.FindNodeById('tspan2');
    tspan3 := docNode.FindNodeById('tspan3');
    tspanInherit := docNode.FindNodeById('tspanInherit');
    textInvalid := docNode.FindNodeById('textInvalid');

    Check(g1 <> nil);
    Check(g2 <> nil);
    Check(text1 <> nil);
    Check(text2 <> nil);
    Check(tspan1 <> nil);
    Check(tspan2 <> nil);
    Check(tspan3 <> nil);
    Check(tspanInherit <> nil);
    Check(textInvalid <> nil);

    // Own declared TextDecoration values (not inherited)
    CheckTrue(g1.TextDecoration = [tdUnderline]);
    CheckTrue(g2.TextDecoration = [tdOverline]);
    CheckTrue(text1.TextDecoration = [tdLineThrough]);
    CheckTrue(text2.TextDecoration = []);
    CheckTrue(tspan1.TextDecoration = [tdOverline]);
    CheckTrue(tspan2.TextDecoration = []);
    CheckTrue(tspan3.TextDecoration = [tdOverline]);
    CheckTrue(tspanInherit.TextDecoration = [tdOverline], 'text-decoration="inherit" should copy parent''s own decoration');
    CheckTrue(textInvalid.TextDecoration = [], 'comma-separated text-decoration must be ignored');

    // Accumulated effective decorations
    CheckTrue(text1.GetEffectiveTextDecorations = [tdUnderline, tdOverline, tdLineThrough]);
    CheckTrue(tspan2.GetEffectiveTextDecorations = [tdUnderline, tdOverline]);

    // Styler resolution: decorations outside <text> are styled by <text>
    Check(text1.GetTextDecorationStyler(tdUnderline) = text1);
    Check(text1.GetTextDecorationStyler(tdOverline) = text1);
    Check(text1.GetTextDecorationStyler(tdLineThrough) = text1);

    // Styler resolution inside <text>: innermost declaring <tspan> wins, outside-<text> uses <text>
    Check(tspan2.GetTextDecorationStyler(tdUnderline) = text2, 'underline from <g> should be styled by <text>');
    Check(tspan2.GetTextDecorationStyler(tdOverline) = tspan1, 'overline from <tspan1> should be styled by <tspan1>');
    Check(tspan2.GetTextDecorationStyler(tdLineThrough) = nil);

    Check(tspan3.GetTextDecorationStyler(tdUnderline) = text2);
    Check(tspan3.GetTextDecorationStyler(tdOverline) = tspan3, 'redeclared overline on <tspan3> should be styled by <tspan3>');

    Check(tspanInherit.GetTextDecorationStyler(tdOverline) = tspanInherit, 'inherited overline on <tspanInherit> should be styled by <tspanInherit>');

    // Verify Clone preserves own TextDecoration
    ClonedNode := text1.Clone;
    try
      CheckTrue(ClonedNode.TextDecoration = [tdLineThrough]);
    finally
      ClonedNode.Free;
    end;
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestTextChildTransformIgnored;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  t1, tsAttr, tsStyle, tsCss, tp1, ta1: TSvgNode;
begin
  // Per SVG 1.1 §10.5/§10.13 and CSS Transforms 1 §2, transform has no effect on
  // <tspan> or <textPath> (via XML attribute, inline style, or stylesheet rule),
  // while root text elements (<text>, <textArea>) remain transformable.
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <style>tspan.cssSkew { transform: skewX(30); }</style>' +
         '  <defs><path id="p1" d="M 0 50 L 100 50"/></defs>' +
         '  <text id="t1" transform="translate(10, 20)">' +
         '    <tspan id="tsAttr" transform="skewX(30)">A</tspan>' +
         '    <tspan id="tsStyle" style="transform: skewX(30)">B</tspan>' +
         '    <tspan id="tsCss" class="cssSkew">C</tspan>' +
         '    <textPath id="tp1" href="#p1" transform="skewX(30)">D</textPath>' +
         '  </text>' +
         '  <textArea id="ta1" x="0" y="0" width="100" height="50" transform="translate(5, 6)">E</textArea>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode, 'docNode should not be nil');
  try
    docNode.Resolve;

    t1 := docNode.FindNodeById('t1');
    tsAttr := docNode.FindNodeById('tsAttr');
    tsStyle := docNode.FindNodeById('tsStyle');
    tsCss := docNode.FindNodeById('tsCss');
    tp1 := docNode.FindNodeById('tp1');
    ta1 := docNode.FindNodeById('ta1');

    CheckNotNull(t1, 't1 should exist');
    CheckNotNull(tsAttr, 'tsAttr should exist');
    CheckNotNull(tsStyle, 'tsStyle should exist');
    CheckNotNull(tsCss, 'tsCss should exist');
    CheckNotNull(tp1, 'tp1 should exist');
    CheckNotNull(ta1, 'ta1 should exist');

    CheckFalse(IsIdentityMatrix(t1.Transform), '<text> should retain transform');
    CheckFalse(IsIdentityMatrix(ta1.Transform), '<textArea> should retain transform');

    CheckTrue(IsIdentityMatrix(tsAttr.Transform), '<tspan transform="..."> must be ignored');
    CheckTrue(IsIdentityMatrix(tsStyle.Transform), '<tspan style="transform: ..."> must be ignored');
    CheckTrue(IsIdentityMatrix(tsCss.Transform), '<tspan> CSS transform rule must be ignored');
    CheckTrue(IsIdentityMatrix(tp1.Transform), '<textPath transform="..."> must be ignored');
  finally
    docNode.Free;
  end;
end;

procedure TTestSvgTree.TestFilterAndMaskTransformIgnored;
var
  xml: UTF8String;
  docNode: TSvgDocumentNode;
  f1, f2, m1: TSvgNode;
begin
  // Per SVG 1.1 §14.4/§15.3 and CSS Transforms 1 §2, <filter> and <mask> are
  // not transformable elements; transform attributes and CSS properties must be ignored.
  xml := '<svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">' +
         '  <filter id="f1" transform="translate(10 10)"><feGaussianBlur stdDeviation="4"/></filter>' +
         '  <filter id="f2" style="transform: skewX(30)"><feGaussianBlur stdDeviation="4"/></filter>' +
         '  <mask id="m1" transform="skewX(30)"><rect x="0" y="0" width="100" height="100" fill="white"/></mask>' +
         '</svg>';

  docNode := ParseSvgXml(xml);
  CheckNotNull(docNode, 'docNode should not be nil');
  try
    docNode.Resolve;

    f1 := docNode.FindNodeById('f1');
    f2 := docNode.FindNodeById('f2');
    m1 := docNode.FindNodeById('m1');

    CheckNotNull(f1, 'f1 should exist');
    CheckNotNull(f2, 'f2 should exist');
    CheckNotNull(m1, 'm1 should exist');

    CheckTrue(IsIdentityMatrix(f1.Transform), '<filter transform="..."> must be ignored');
    CheckTrue(IsIdentityMatrix(f2.Transform), '<filter style="transform: ..."> must be ignored');
    CheckTrue(IsIdentityMatrix(m1.Transform), '<mask transform="..."> must be ignored');
  finally
    docNode.Free;
  end;
end;

initialization
{$IFDEF FPC}
  RegisterTest('', TTestSvgTree.Suite);
{$ELSE}
  RegisterTest(TTestSvgTree.Suite);
{$ENDIF}

end.
