unit GR32.SVG.Types;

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
 * The Original Code is SVG Image Format support for Graphics32
 *
 * The Initial Developer of the Original Code is
 * Anders Melander <anders@melander.dk>
 *
 * Portions created by the Initial Developer are Copyright (C) 2025-2026
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

uses
  SysUtils, Classes, Math,
  GR32,
  GR32_Transforms,
  GR32_Math,
  GR32_LowLevel,
  GR32.SVG.Utf8;


//------------------------------------------------------------------------------
//
//      Color space stuff
//
//------------------------------------------------------------------------------

// HSLtoRGB overload for float Alpha in the range [0.0..1.0]
function HSLtoRGB(H, S, L, A: Single): TColor32;


//------------------------------------------------------------------------------
//
//      SvgColorNameToColor
//
//------------------------------------------------------------------------------
// SVG color name -> TColor32
//------------------------------------------------------------------------------
function SvgColorNameToColor(const AName: TValuePUtf8Char; ADefault: TColor32): TColor32;


//------------------------------------------------------------------------------
//
//      Common enums
//
//------------------------------------------------------------------------------
type
  TSvgBlendMode = (
    bmNormal,
    bmMultiply,
    bmScreen,
    bmOverlay,
    bmDarken,
    bmLighten,
    bmColorDodge,
    bmColorBurn,
    bmHardLight,
    bmSoftLight,
    bmDifference,
    bmExclusion,
    bmHue,
    bmSaturation,
    bmColor,
    bmLuminosity
  );

  TSvgIsolation = (
    isoAuto,
    isoIsolate
  );

  TSvgCompositeOperator = (
    coOver,
    coIn,
    coOut,
    coAtop,
    coXor,
    coArithmetic,
    coLighter
  );

  TSvgFeColorMatrixType = (
    cmMatrix,
    cmSaturate,
    cmHueRotate,
    cmLuminanceToAlpha
  );

  TSvgComponentTransferType = (
    ctIdentity,
    ctTable,
    ctDiscrete,
    ctLinear,
    ctGamma
  );

  TSvgMorphologyOperator = (
    moErode,
    moDilate
  );

  { TSvgStitchTiles defines tile stitching options for feTurbulence }
  TSvgStitchTiles = (
    stNoStitch,
    stStitch
  );

  { TSvgTurbulenceType defines turbulence or fractal noise algorithm for feTurbulence }
  TSvgTurbulenceType = (
    ttTurbulence,
    ttFractalNoise
  );

  { TSvgChannelSelector defines RGBA channel selection for feDisplacementMap }
  TSvgChannelSelector = (
    csR,
    csG,
    csB,
    csA
  );

  { TSvgEdgeMode defines edge handling mode for feConvolveMatrix }
  TSvgEdgeMode = (
    emDuplicate,
    emWrap,
    emNone
  );

  { TSvgFeatureKeyword defines SVG 1.1/1.2 feature URIs for conditional processing evaluation }
  TSvgFeatureKeyword = (
    fkNone,
    fkSvg,                     // http://www.w3.org/TR/SVG11/feature#SVG
    fkSvgStatic,               // http://www.w3.org/TR/SVG11/feature#SVG-static
    fkCoreAttribute,           // http://www.w3.org/TR/SVG11/feature#CoreAttribute
    fkStructure,               // http://www.w3.org/TR/SVG11/feature#Structure
    fkBasicStructure,          // http://www.w3.org/TR/SVG11/feature#BasicStructure
    fkContainerAttribute,      // http://www.w3.org/TR/SVG11/feature#ContainerAttribute
    fkConditionalProcessing,   // http://www.w3.org/TR/SVG11/feature#ConditionalProcessing
    fkImage,                   // http://www.w3.org/TR/SVG11/feature#Image
    fkStyle,                   // http://www.w3.org/TR/SVG11/feature#Style
    fkViewportAttribute,       // http://www.w3.org/TR/SVG11/feature#ViewportAttribute
    fkShape,                   // http://www.w3.org/TR/SVG11/feature#Shape
    fkGradient,                // http://www.w3.org/TR/SVG11/feature#Gradient
    fkPattern,                 // http://www.w3.org/TR/SVG11/feature#Pattern
    fkClip,                    // http://www.w3.org/TR/SVG11/feature#Clip
    fkMask,                    // http://www.w3.org/TR/SVG11/feature#Mask
    fkFilter,                  // http://www.w3.org/TR/SVG11/feature#Filter
    fkBasicFilter,             // http://www.w3.org/TR/SVG11/feature#BasicFilter
    fkMarker,                  // http://www.w3.org/TR/SVG11/feature#Marker
    fkExtensibility,           // http://www.w3.org/TR/SVG11/feature#Extensibility
    fkOrgW3cSvgStatic,         // org.w3c.svg.static
    fkSvg12Static              // http://www.w3.org/Graphics/SVG/feature/1.2/#SVG-static
  );
  

//------------------------------------------------------------------------------
//
//      TSvgJoinStyle
//
//------------------------------------------------------------------------------
// stroke-linejoin styles
//------------------------------------------------------------------------------
type
  TSvgJoinStyle = (
    sjsMiter,
    sjsBevel,
    sjsRound,
    sjsArcs
  );


//------------------------------------------------------------------------------
//
//      TSvgTextAnchor
//
//------------------------------------------------------------------------------
type
  TSvgTextAnchor = (
    taStart,
    taMiddle,
    taEnd
  );


//------------------------------------------------------------------------------
//
//      TSvgOverflow
//
//------------------------------------------------------------------------------
type
  TSvgOverflow = (
    ofVisible,
    ofHidden,
    ofScroll,
    ofAuto
  );


//------------------------------------------------------------------------------
//
//      TSvgEnableBackground
//
//------------------------------------------------------------------------------
// W3C SVG 1.1 Specification §15.2.1 ('enable-background' property)
//------------------------------------------------------------------------------
type
  TSvgEnableBackground = (
    ebAccumulate,
    ebNew
  );


//------------------------------------------------------------------------------
//
//      TSvgLengthAdjust
//
//------------------------------------------------------------------------------
// TSvgLengthAdjust defines text length adjustment modes for SVG <text>,
// <tspan>, and <textPath> elements:
//
// - laSpacing:                 Adjust advance spacing between glyphs only.
//
// - laSpacingAndGlyphs:        Scale both advance spacing and horizontal glyph
//                              geometry width.
//------------------------------------------------------------------------------
type
  TSvgLengthAdjust = (laSpacing, laSpacingAndGlyphs);


//------------------------------------------------------------------------------
//
//      TSvgWhiteSpace
//
//------------------------------------------------------------------------------
// TSvgWhiteSpace defines CSS Text Level 3 / SVG 2 white-space handling modes:
//
// - wsNormal:      Collapse whitespace sequences and source newlines; wrap text.
// - wsNoWrap:      Collapse whitespace sequences and source newlines; do not wrap.
// - wsPre:         Preserve whitespace and line breaks; do not wrap.
// - wsPreWrap:     Preserve whitespace and line breaks; wrap text.
// - wsPreLine:     Collapse spaces/tabs, preserve line breaks; wrap text.
// - wsBreakSpaces: Preserve whitespace and line breaks; wrap text.
//------------------------------------------------------------------------------
type
  TSvgWhiteSpace = (
    wsNormal,
    wsNoWrap,
    wsPre,
    wsPreWrap,
    wsPreLine,
    wsBreakSpaces
  );


//------------------------------------------------------------------------------
//
//      TSvgFontKerning
//
//------------------------------------------------------------------------------
// TSvgFontKerning defines CSS Fonts Level 3 / SVG 2 font-kerning modes:
//
// - kernAuto:   User agent decides whether font kerning is applied (enabled by default).
// - kernNormal: Font kerning is applied.
// - kernNone:   Font kerning is disabled.
//------------------------------------------------------------------------------
type
  TSvgFontKerning = (
    kernAuto,
    kernNormal,
    kernNone
  );


//------------------------------------------------------------------------------
//
//      TSvgTextAlignmentHorizontal
//
//------------------------------------------------------------------------------
type
  TSvgTextAlignmentHorizontal = (
    taHorNone,
    taHorLeft,
    taHorCenter,
    taHorRight,
    taHorJustify
  );

  TSvgMeshType = (
    smtBilinear,
    smtBicubic
  );


//------------------------------------------------------------------------------
//
//      TSvgPaintOrder
//
//------------------------------------------------------------------------------
// TSvgPaintOrderElement defines the components of the SVG paint-order attribute
// (fill, stroke, markers).
//------------------------------------------------------------------------------
type
  TSvgPaintOrderElement = (poFill, poStroke, poMarkers);
  TSvgPaintOrder = array[0..2] of TSvgPaintOrderElement;

const
  cDefaultPaintOrder: TSvgPaintOrder = (poFill, poStroke, poMarkers);


//------------------------------------------------------------------------------
//
//      TSvgTextDecorations
//
//------------------------------------------------------------------------------
// TSvgTextDecoration defines the text decoration lines for SVG text elements.
//------------------------------------------------------------------------------
type
  TSvgTextDecoration = (
    tdUnderline,
    tdOverline,
    tdLineThrough
  );
  TSvgTextDecorations = set of TSvgTextDecoration;

const
  cDefaultTextDecorations: TSvgTextDecorations = [];


//------------------------------------------------------------------------------
//
//      TSvgColorInterpolation
//
//------------------------------------------------------------------------------
// W3C SVG 1.1 Specification §11.7.1 / §11.7.2 ('color-interpolation' and
// 'color-interpolation-filters' properties) and W3C Filter Effects Module
// Level 1 §2.2.
//------------------------------------------------------------------------------
type
  TSvgColorInterpolation = (
    ciAuto,
    ciSRGB,
    ciLinearRGB
  );


//------------------------------------------------------------------------------
//
//      TSvgVectorEffect
//
//------------------------------------------------------------------------------
// TSvgVectorEffect defines stroke transformation behavior.
//------------------------------------------------------------------------------
type
  TSvgVectorEffect = (
    veNone,
    veNonScalingStroke
  );

//------------------------------------------------------------------------------
//
//      String to enum value
//
//------------------------------------------------------------------------------
function ParseSvgOverflow(const AName: TValuePUtf8Char): TSvgOverflow; overload;
function ParseSvgEnableBackground(const AName: TValuePUtf8Char): TSvgEnableBackground; overload;
function ParseSvgBlendMode(const AName: TValuePUtf8Char): TSvgBlendMode; overload;
function ParseSvgBlendMode(const AName: UTF8String): TSvgBlendMode; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgIsolation(const AName: TValuePUtf8Char): TSvgIsolation; overload;
function ParseSvgIsolation(const AName: UTF8String): TSvgIsolation; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgCompositeOperator(const AName: TValuePUtf8Char): TSvgCompositeOperator; overload;
function ParseSvgCompositeOperator(const AName: UTF8String): TSvgCompositeOperator; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgFeColorMatrixType(const AName: TValuePUtf8Char): TSvgFeColorMatrixType; overload;
function ParseSvgFeColorMatrixType(const AName: UTF8String): TSvgFeColorMatrixType; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgComponentTransferType(const AName: TValuePUtf8Char): TSvgComponentTransferType; overload;
function ParseSvgComponentTransferType(const AName: UTF8String): TSvgComponentTransferType; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgMorphologyOperator(const AName: TValuePUtf8Char): TSvgMorphologyOperator; overload;
function ParseSvgMorphologyOperator(const AName: UTF8String): TSvgMorphologyOperator; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgStitchTiles(const AName: TValuePUtf8Char): TSvgStitchTiles; overload;
function ParseSvgStitchTiles(const AName: UTF8String): TSvgStitchTiles; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgTurbulenceType(const AName: TValuePUtf8Char): TSvgTurbulenceType; overload;
function ParseSvgTurbulenceType(const AName: UTF8String): TSvgTurbulenceType; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgChannelSelector(const AName: TValuePUtf8Char): TSvgChannelSelector; overload;
function ParseSvgChannelSelector(const AName: UTF8String): TSvgChannelSelector; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgEdgeMode(const AName: TValuePUtf8Char): TSvgEdgeMode; overload;
function ParseSvgEdgeMode(const AName: UTF8String): TSvgEdgeMode; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgTextAnchor(const AName: TValuePUtf8Char): TSvgTextAnchor; overload;
function ParseSvgTextAnchor(const AName: UTF8String): TSvgTextAnchor; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgLengthAdjust(const AName: TValuePUtf8Char): TSvgLengthAdjust; overload;
function ParseSvgLengthAdjust(const AName: UTF8String): TSvgLengthAdjust; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgMeshType(const AName: TValuePUtf8Char): TSvgMeshType; overload;
function ParseSvgMeshType(const AName: UTF8String): TSvgMeshType; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function ParseSvgPaintOrder(const AValue: TValuePUtf8Char): TSvgPaintOrder; overload;
function ParseSvgPaintOrder(const AValue: UTF8String): TSvgPaintOrder; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function TryParseSvgTextDecoration(const AValue: TValuePUtf8Char; out ADecorations: TSvgTextDecorations): Boolean;
function ParseSvgTextDecoration(const AValue: TValuePUtf8Char): TSvgTextDecorations; overload;
function ParseSvgTextDecoration(const AValue: UTF8String): TSvgTextDecorations; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function TryParseSvgColorInterpolation(const AName: TValuePUtf8Char; out AValue: TSvgColorInterpolation): Boolean;
function ParseSvgColorInterpolation(const AName: TValuePUtf8Char; ADefault: TSvgColorInterpolation = ciLinearRGB): TSvgColorInterpolation;
function ParseSvgVectorEffect(const AName: TValuePUtf8Char): TSvgVectorEffect;
function TryParseSvgWhiteSpace(const AName: TValuePUtf8Char; out AValue: TSvgWhiteSpace): Boolean;
function ParseSvgWhiteSpace(const AName: TValuePUtf8Char; ADefault: TSvgWhiteSpace = wsNormal): TSvgWhiteSpace; overload;
function ParseSvgWhiteSpace(const AName: UTF8String; ADefault: TSvgWhiteSpace = wsNormal): TSvgWhiteSpace; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}
function TryParseSvgFontKerning(const AName: TValuePUtf8Char; out AValue: TSvgFontKerning): Boolean;
function ParseSvgFontKerning(const AName: TValuePUtf8Char; ADefault: TSvgFontKerning = kernAuto): TSvgFontKerning; overload;
function ParseSvgFontKerning(const AName: UTF8String; ADefault: TSvgFontKerning = kernAuto): TSvgFontKerning; overload; {$if not defined(UNIT_TEST)} deprecated;{$ifend}

//------------------------------------------------------------------------------
//
//      Enum value to string (for debug)
//
//------------------------------------------------------------------------------
function SvgBlendModeToString(AMode: TSvgBlendMode): string;
function SvgIsolationToString(AIsolation: TSvgIsolation): string;
function SvgCompositeOperatorToString(AOp: TSvgCompositeOperator): string;
function FeColorMatrixTypeToString(AType: TSvgFeColorMatrixType): string;
function ComponentTransferTypeToString(AType: TSvgComponentTransferType): string;
function MorphologyOperatorToString(AOp: TSvgMorphologyOperator): string;
function StitchTilesToString(AStitch: TSvgStitchTiles): string;
function TurbulenceTypeToString(AType: TSvgTurbulenceType): string;
function ChannelSelectorToString(ASelector: TSvgChannelSelector): string;
function EdgeModeToString(AEdgeMode: TSvgEdgeMode): string;
function SvgTextAnchorToString(AAnchor: TSvgTextAnchor): string;
function SvgLengthAdjustToString(ALengthAdjust: TSvgLengthAdjust): string;
function SvgMeshTypeToString(AMeshType: TSvgMeshType): string;
function SvgPaintOrderToString(const AOrder: TSvgPaintOrder): string;
function SvgTextDecorationToString(ADecorations: TSvgTextDecorations): string;
function SvgColorInterpolationToString(AValue: TSvgColorInterpolation): string;
function SvgVectorEffectToString(AEffect: TSvgVectorEffect): string;
function SvgWhiteSpaceToString(AWhiteSpace: TSvgWhiteSpace): string;
function SvgFontKerningToString(AFontKerning: TSvgFontKerning): string;


//------------------------------------------------------------------------------
//
//      Conditional Processing Helpers
//
//------------------------------------------------------------------------------
// IsSupportedSvgFeature tests whether a feature URI is supported using
// TSvgKeywordDictionary.
//------------------------------------------------------------------------------
function IsSupportedSvgFeature(const AFeatureURI: TValuePUtf8Char): Boolean; overload;
{$if defined(UNIT_TEST)}
function IsSupportedSvgFeature(const AFeatureURI: UTF8String): Boolean; overload;
{$ifend}

// System language tag management and RFC 3066 / BCP 47 language matching
function GetSystemLanguage: UTF8String;
procedure SetSystemLanguage(const ALang: UTF8String);
function MatchLanguageTag(ASystemLang, ALangRange: TValuePUtf8Char): Boolean; overload;
{$if defined(UNIT_TEST)}
function MatchLanguageTag(const ASystemLang, ALangRange: UTF8String): Boolean; overload;
{$ifend}

var
  // GlobalSystemLanguage: Current system language.
  // Tested again the 'systemlanguage' switch condition.
  GlobalSystemLanguage: UTF8String = 'en';


//------------------------------------------------------------------------------
//
//      Misc. globals
//
//------------------------------------------------------------------------------
var
  // FormatSettings with '.' decimal separator
  SvgFormatSettings: TFormatSettings;

const
  sWhiteSpaceSeparators = [' ', #9, #10, #13];
  sListSeparators = [' ', ',', #9, #10, #13];


//------------------------------------------------------------------------------
//
//      TSvgLength
//
//------------------------------------------------------------------------------
// SVG length unit type
//------------------------------------------------------------------------------
type
  TSvgUnitType = (
    suAuto,
    suPx,
    suPt,
    suMm,
    suCm,
    suIn,
    suPc,
    suPercent,
    suEm,
    suEx
  );

  TSvgLength = record
  strict private const
    DefaultValue = 100.0; // An arbitrary number that just happens to be 100...
  public const
    NoDefault = 100.0; // ditto
  public class var
    DPI: Single;
  private
    FValue: Single;
    function GetIsAuto: boolean;
    function GetValue: Single;
  public
    UnitType: TSvgUnitType;
    function ToPixels(const ARefSize: Single = DefaultValue; const AFontSize: Single = 16.0): Single;
    class function Create(AUnit: TSvgUnitType): TSvgLength; overload; static;
    class function Create(AValue: Single; AUnit: TSvgUnitType = suPx): TSvgLength; overload; static;
    class function Parse(const AStr: TValuePUtf8Char): TSvgLength; overload; static;
{$if defined(UNIT_TEST)}
    class function Parse(const AStr: UTF8String): TSvgLength; overload; static;
{$ifend}
    class function ParseAndSkip(var AStr: TValuePUtf8Char): TSvgLength; overload; static;
    class function Parse(AStr: TValuePointer): TSvgLength; overload; static;

    property Value: Single read GetValue write FValue;
    property IsAuto: boolean read GetIsAuto;
  end;

  TArrayOfSvgLength = TArray<TSvgLength>;

//------------------------------------------------------------------------------
//
//      TSvgClipRect
//
//------------------------------------------------------------------------------
// W3C SVG 1.1 Specification §14.3.3 ('clip' property)
// Represents 'auto' or 'rect(<top>, <right>, <bottom>, <left>)' where each
// component is an offset inward from the corresponding viewport edge (or 'auto'
// meaning zero offset).
//------------------------------------------------------------------------------
type
  TSvgClipRect = record
  public
    IsAuto: Boolean;
    Top: TSvgLength;
    Right: TSvgLength;
    Bottom: TSvgLength;
    Left: TSvgLength;
    class function Auto: TSvgClipRect; static;
    class function Parse(const AStr: TValuePUtf8Char): TSvgClipRect; overload; static;
{$if defined(UNIT_TEST)}
    class function Parse(const AStr: UTF8String): TSvgClipRect; overload; static;
{$ifend}
  end;

//------------------------------------------------------------------------------
//
//      TSvgClipShape
//
//------------------------------------------------------------------------------
// CSS Masking Module Level 1 §5.1 ('clip-path' property) and
// CSS Shapes Module Level 1 §2.2 (Basic Shapes):
//   clip-path = [ <basic-shape> || <geometry-box> ]
//   circle( <shape-radius>? [ at <position> ]? )
//   ellipse( [ <shape-radius>{2} ]? [ at <position> ]? )
//   rect( <top> <right> <bottom> <left> [ round <border-radius> ]? )
//   inset( <length-percentage>{1,4} [ round <border-radius> ]? )
//   xywh( <length-percentage>{2} <length-percentage [0,inf]>{2} [ round <border-radius> ]? )
//   polygon( <fill-rule>? , [ <length-percentage> <length-percentage> ]# )
//   path( [ <fill-rule>, ]? <string> )
//   <geometry-box> (standalone)
//------------------------------------------------------------------------------
type
  TSvgClipGeometryBox = (
    cgbDefault,
    cgbFillBox,
    cgbStrokeBox,
    cgbViewBox,
    cgbMarginBox,
    cgbBorderBox,
    cgbPaddingBox,
    cgbContentBox
  );

  TSvgClipShapeKind = (
    cskNone,
    cskCircle,
    cskEllipse,
    cskRect,
    cskInset,
    cskXywh,
    cskGeometryBox,
    cskPolygon,
    cskPath
  );

  TSvgClipFillRule = (
    cfrNonZero, // nonzero (default) -> pfWinding
    cfrEvenOdd  // evenodd -> pfAlternate
  );

  TSvgClipRadiusKind = (
    crkClosestSide,
    crkFarthestSide,
    crkLength
  );

  TSvgClipRadius = record
    Kind: TSvgClipRadiusKind;
    Value: TSvgLength;
  end;

  TSvgClipPositionEdge = (
    cpeStart, // Offset inward from Left (X) or Top (Y)
    cpeEnd    // Offset inward from Right (X) or Bottom (Y)
  );

  TSvgClipPositionCoord = record
    Edge: TSvgClipPositionEdge;
    Offset: TSvgLength;
  end;

  // Corner order per CSS Backgrounds and Borders Level 3 §4.5
  TSvgClipCorner = (
    ccTopLeft,
    ccTopRight,
    ccBottomRight,
    ccBottomLeft
  );

  TSvgClipCornerRadii = array[TSvgClipCorner] of TSvgLength;

  TSvgClipBorderRadius = record
    RadiusX: TSvgClipCornerRadii;
    RadiusY: TSvgClipCornerRadii;
    HasRadius: Boolean;
  end;

  TSvgClipPolygonPoint = record
    X: TSvgLength;
    Y: TSvgLength;
  end;

  TSvgClipPolygonPoints = TArray<TSvgClipPolygonPoint>;


  TSvgClipShape = record
  private type
    TSvgClipCircle = record
      Radius: TSvgClipRadius;
      CenterX: TSvgClipPositionCoord;
      CenterY: TSvgClipPositionCoord;
    end;

    TSvgClipEllipse = record
      RadiusX: TSvgClipRadius;
      RadiusY: TSvgClipRadius;
      CenterX: TSvgClipPositionCoord;
      CenterY: TSvgClipPositionCoord;
    end;

    TSvgClipRectShape = record
      Top: TSvgLength;    // auto -> 0 (from top edge)
      Right: TSvgLength;  // auto -> 100% (from left edge)
      Bottom: TSvgLength; // auto -> 100% (from top edge)
      Left: TSvgLength;   // auto -> 0 (from left edge)
      BorderRadius: TSvgClipBorderRadius;
    end;

    TSvgClipXywhShape = record
      X: TSvgLength;
      Y: TSvgLength;
      Width: TSvgLength;
      Height: TSvgLength;
      BorderRadius: TSvgClipBorderRadius;
    end;
  public
    function IsNone: Boolean; inline;
    class function None: TSvgClipShape; static;
    class function TryParse(const AStr: TValuePUtf8Char; out AShape: TSvgClipShape): Boolean; overload; static;
{$if defined(UNIT_TEST)}
    class function TryParse(const AStr: UTF8String; out AShape: TSvgClipShape): Boolean; overload; static;
{$ifend}
  public
    Kind: TSvgClipShapeKind;
    GeometryBox: TSvgClipGeometryBox;

    // Managed fields reside outside (before)
    // the variant part below.
    PolygonPoints: TSvgClipPolygonPoints;
    PathData: UTF8String;

    case TSvgClipShapeKind of
      cskNone, cskGeometryBox: ();
      cskCircle: (Circle: TSvgClipCircle);
      cskEllipse: (Ellipse: TSvgClipEllipse);
      cskRect: (Rect: TSvgClipRectShape);
      cskInset: (Inset: TSvgClipRectShape);
      cskXywh: (Xywh: TSvgClipXywhShape);
      cskPolygon, cskPath: (FillRule: TSvgClipFillRule);
  end;

//------------------------------------------------------------------------------
//
//      TSvgColor
//
//------------------------------------------------------------------------------
// SVG color
//------------------------------------------------------------------------------
type
  TSvgColor = record
  public type
    TColorKind = (ckUnspecified, ckNone, ckColor, ckCurrentColor);
  private
    FColor: TColor32;
    FKind: TColorKind;
  private
    function GetIsSet: Boolean; inline;
    function GetIsNone: Boolean; inline;
    function GetIsCurrentColor: Boolean; inline;
    procedure SetColor(const Value: TColor32); inline;
    function GetIsColor: Boolean; inline;
    function GetIsVisible: Boolean; inline;
  public
    // Constructors
    class function Create(AColor: TColor32): TSvgColor; static;
    class function None: TSvgColor; static;
    class function CurrentColor: TSvgColor; static;
    class function Unset: TSvgColor; static;


    class function TryParse(AColorStr: TValuePUtf8Char; out AColor: TSvgColor): Boolean; overload; static;
    class function Parse(AColorStr: TValuePUtf8Char): TSvgColor; overload; static;
{$if defined(UNIT_TEST)}
    class function TryParse(const AStr: UTF8String; out AColor: TSvgColor): Boolean; overload; static;
    class function Parse(const AStr: UTF8String): TSvgColor; overload; static;
{$ifend}

    function ToColor32: TColor32;

    property Color: TColor32 read FColor write SetColor;
    property Kind: TColorKind read FKind;

    property IsSet: Boolean read GetIsSet;
    property IsColor: Boolean read GetIsColor;
    property IsNone: Boolean read GetIsNone;
    property IsVisible: Boolean read GetIsVisible;
    property IsCurrentColor: Boolean read GetIsCurrentColor;
  end;


//------------------------------------------------------------------------------
//
//      TSvgAlign
//
//------------------------------------------------------------------------------
// SVG alignment
//------------------------------------------------------------------------------
type
  TSvgAlign = (
    saNone,
    saXMinYMin,
    saXMidYMin,
    saXMaxYMin,
    saXMinYMid,
    saXMidYMid,
    saXMaxYMid,
    saXMinYMax,
    saXMidYMax,
    saXMaxYMax
  );

  TSvgMeetOrSlice = (
    msMeet,
    msSlice
  );

  TSvgFontWeightType = (
    fwNormal,
    fwBold,
    fwBolder,
    fwLighter,
    fwAbsolute
  );

//------------------------------------------------------------------------------
//
//      TSvgFontWeight
//
//------------------------------------------------------------------------------
// SVG font weight
//------------------------------------------------------------------------------
type
  TSvgFontWeight = record
  public
    Kind: TSvgFontWeightType;
    Value: Single;
    class function Default: TSvgFontWeight; static; inline;
    class function Create(AKind: TSvgFontWeightType; AValue: Single = 400.0): TSvgFontWeight; static; inline;
    class function Parse(const AStr: TValuePUtf8Char): TSvgFontWeight; overload; static;
    class function Parse(const AStr: TValuePUtf8Char; var AFontWeight: TSvgFontWeight): boolean; overload; static;
    class function Parse(const AStr: UTF8String): TSvgFontWeight; overload; static;
    function ToString: string; inline;
    function ToUtf8: UTF8String;
    class operator Implicit(const AWeight: TSvgFontWeight): UTF8String; inline;
    class operator Implicit(const AWeight: TSvgFontWeight): string; inline;
    class operator Equal(const Left: TSvgFontWeight; const Right: TSvgFontWeight): Boolean;
    class operator Equal(const Left: TSvgFontWeight; const Right: UTF8String): Boolean;
    class operator Equal(const Left: UTF8String; const Right: TSvgFontWeight): Boolean;
    class operator NotEqual(const Left: TSvgFontWeight; const Right: TSvgFontWeight): Boolean;
    class operator NotEqual(const Left: TSvgFontWeight; const Right: UTF8String): Boolean;
    class operator NotEqual(const Left: UTF8String; const Right: TSvgFontWeight): Boolean;
  end;


//------------------------------------------------------------------------------
//
//      TSvgPreserveAspectRatio
//
//------------------------------------------------------------------------------
// SVG aspect ratio
//------------------------------------------------------------------------------
type
  TSvgPreserveAspectRatio = record
    Align: TSvgAlign;
    MeetOrSlice: TSvgMeetOrSlice;
    class function Default: TSvgPreserveAspectRatio; static;
    class function Parse(AValue: TValuePUtf8Char): TSvgPreserveAspectRatio; static;
  end;


//------------------------------------------------------------------------------
//
//      TSvgViewBox
//
//------------------------------------------------------------------------------
// SVG view box
//------------------------------------------------------------------------------
type
  TSvgViewBox = record
    X: Single;
    Y: Single;
    Width: Single;
    Height: Single;
    IsDefined: Boolean;
    function IsValid: Boolean;
    class function Create(AX, AY, AWidth, AHeight: Single): TSvgViewBox; static;
    class function Parse(AValue: TValuePUtf8Char): TSvgViewBox; static;
    function GetTransform(const ATargetRect: TFloatRect; const AAspect: TSvgPreserveAspectRatio): TFloatMatrix;
    class operator implicit(const ViewBox: TSvgViewBox): TFloatRect;
  end;


//------------------------------------------------------------------------------
//
//      TSvgKeywordDictionary<T>
//
//------------------------------------------------------------------------------
// Generic Keywork to Value dictionary
//------------------------------------------------------------------------------
type
  TSvgKeywordDictionary<T> = record
  private type
    TKeyword = record
      Keyword: UTF8String;
      Value: T;
    end;
  private
    FLengths: TArray<integer>;          // Array of Keywords[] indices, indexed
                                        // by keyword length-1.
                                        // 0 means no keywords for that length.

    FKeywords: TArray<TArray<TKeyword>>;// Sparse array of keyword arrays.
                                        // All keywords within a keyword array
                                        // has the same length and are sorted
                                        // alphabetically, case insensitive.

  private
    class function CompareKeywordPointers(P1, P2: PUtf8Char; Len: Integer): Integer; static;
  public
    // Add a keyword to the dictionary
    procedure Add(const AKeyword: UTF8String; AValue: T);
    // Lookup a keyword in the dictionary. Return Value if found, Default(T) otherwise.
    function Lookup(const AKeyword: TValuePUtf8Char; var AValue: T): boolean; overload;
    function Lookup(const AKeyword: TValuePUtf8Char): T; overload;
  end;


//------------------------------------------------------------------------------
//
//      TFloatMatrixHelper
//
//------------------------------------------------------------------------------
//  Note that while TFloatMatrixHelper CAN be used independently:
//
//    var Helper: TFloatMatrixHelper;
//    Helper.Matrix := IdentityMatrix;
//    Helper.Scale(a, b);
//    ...
//
//  it is actually meant to be used as a type cast helper for TFloatMatrix:
//
//    var MatrixA: TFloatMatrix;
//    var MatrixB: TFloatMatrix;
//    ...
//    TFloatMatrixHelper(MatrixA).Scale(a, b);
//    MatrixB := MatrixB * TFloatMatrixHelper(MatrixA);
//    ...
//------------------------------------------------------------------------------
type
  TFloatMatrixHelper = record
    // Beware that Matrix is Row-Major!
    Matrix: TFloatMatrix;

    // Note: operator Multiply(Left, Right) internally calls Mult(Right, Left) so
    // the result matches normal algebraic expectations: matRes := matA x matB
    class operator Multiply(const Left, Right: TFloatMatrixHelper): TFloatMatrixHelper; overload; {$IF DEFINED(StaticOperators)}static;{$IFEND}
    class operator Multiply(const Left: TFloatMatrixHelper; const Right: TFloatMatrix): TFloatMatrixHelper; overload; {$IF DEFINED(StaticOperators)}static;{$IFEND}
    class operator Multiply(const Left: TFloatMatrix; const Right: TFloatMatrixHelper): TFloatMatrix; overload; {$IF DEFINED(StaticOperators)}static;{$IFEND}

    procedure Translate(Dx, Dy: TFloat);
    procedure Rotate(Alpha: TFloat); overload;
    procedure RotateRad(Alpha: TFloat); overload;
    procedure Rotate(Cx, Cy, Alpha: TFloat); overload;
    procedure RotateRad(Cx, Cy, Alpha: TFloat); overload;
    procedure Skew(Fx, Fy: TFloat);
    procedure Scale(Sx, Sy: TFloat); overload;
    procedure Scale(Value: TFloat); overload;
    procedure Invert;
    function TransformPoint(const P: TFloatPoint): TFloatPoint;
    function TransformRect(const r: TFloatRect): TFloatRect;
    function IsIdentity: boolean;
    function IsAxisAligned: boolean;
    function IsSimilarity(const Epsilon: Single = 1e-3): boolean;
    function Determinant: TFloat;
    function GetScale: Single;
    function GetScaleSqr: Single; // Square scale; Avoids a Sqrt
    function GetScaleX: Single; // Axis aligned X scale
    function GetScaleY: Single; // Axis aligned Y scale
    function GetScaleXY: Single; // Axis aligned XY scale (e.g. radius)
    function GetScaleXYSqr: Single; // Squared
  end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  Types;

//------------------------------------------------------------------------------
//
//      Blend modes
//
//------------------------------------------------------------------------------
type
  TBlendModeName = record
    Name: UTF8String;
    Value: TSvgBlendMode;
  end;

var
  SvgBlendModeDictionary: TSvgKeywordDictionary<TSvgBlendMode>;

const
  sBlendModes: array[0..15] of TBlendModeName = (
    (Name: ''; Value: bmNormal),
    (Name: 'multiply'; Value: bmMultiply),
    (Name: 'screen'; Value: bmScreen),
    (Name: 'overlay'; Value: bmOverlay),
    (Name: 'darken'; Value: bmDarken),
    (Name: 'lighten'; Value: bmLighten),
    (Name: 'color-dodge'; Value: bmColorDodge),
    (Name: 'color-burn'; Value: bmColorBurn),
    (Name: 'hard-light'; Value: bmHardLight),
    (Name: 'soft-light'; Value: bmSoftLight),
    (Name: 'difference'; Value: bmDifference),
    (Name: 'exclusion'; Value: bmExclusion),
    (Name: 'hue'; Value: bmHue),
    (Name: 'saturation'; Value: bmSaturation),
    (Name: 'color'; Value: bmColor),
    (Name: 'luminosity'; Value: bmLuminosity)
  );

function ParseSvgBlendMode(const AName: UTF8String): TSvgBlendMode;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgBlendMode(Name);
end;

function ParseSvgOverflow(const AName: TValuePUtf8Char): TSvgOverflow;
begin
  if AName.CompareText('hidden') then
    Result := ofHidden
  else
  if AName.CompareText('visible') then
    Result := ofVisible
  else
  if AName.CompareText('scroll') then
    Result := ofScroll
  else
  if AName.CompareText('auto') then
    Result := ofAuto
  else
    Result := ofVisible;
end;

function ParseSvgEnableBackground(const AName: TValuePUtf8Char): TSvgEnableBackground;
begin
  // Per W3C SVG 1.1 §15.2.1, 'new [ <x> <y> <width> <height> ]' establishes a new background canvas
  if AName.StartsText('new', True) then
    Result := ebNew
  else
    Result := ebAccumulate;
end;

function ParseSvgBlendMode(const AName: TValuePUtf8Char): TSvgBlendMode;
begin
  if (not SvgBlendModeDictionary.Lookup(AName, Result)) then
    Result := bmNormal;
end;

function SvgBlendModeToString(AMode: TSvgBlendMode): string;
begin
  case AMode of
    bmMultiply: Result := 'multiply';
    bmScreen: Result := 'screen';
    bmOverlay: Result := 'overlay';
    bmDarken: Result := 'darken';
    bmLighten: Result := 'lighten';
    bmColorDodge: Result := 'color-dodge';
    bmColorBurn: Result := 'color-burn';
    bmHardLight: Result := 'hard-light';
    bmSoftLight: Result := 'soft-light';
    bmDifference: Result := 'difference';
    bmExclusion: Result := 'exclusion';
    bmHue: Result := 'hue';
    bmSaturation: Result := 'saturation';
    bmColor: Result := 'color';
    bmLuminosity: Result := 'luminosity';
  else
    Result := 'normal';
  end;
end;

//------------------------------------------------------------------------------
//
//      TSvgFontWeight
//
//------------------------------------------------------------------------------
class function TSvgFontWeight.Default: TSvgFontWeight;
begin
  Result.Kind := fwNormal;
  Result.Value := 400.0;
end;

class function TSvgFontWeight.Create(AKind: TSvgFontWeightType; AValue: Single): TSvgFontWeight;
begin
  Result.Kind := AKind;

  case AKind of
    fwLighter:
      AValue := 100;

    fwNormal:
      AValue := 400;

    fwBold:
      AValue := 700;

    fwBolder:
      AValue := 900;

  else
    if (AValue < 1.0) then
      AValue := 1.0
    else
    if (AValue > 1000.0) then
      AValue := 1000.0;
  end;

  Result.Value := AValue;
end;

class function TSvgFontWeight.Parse(const AStr: UTF8String): TSvgFontWeight;
begin
  Result := Parse(TValuePUtf8Char.FromString(AStr));
end;

class function TSvgFontWeight.Parse(const AStr: TValuePUtf8Char): TSvgFontWeight;
begin
  if (not Parse(AStr, Result)) then
    Result := Default;
end;

class function TSvgFontWeight.Parse(const AStr: TValuePUtf8Char; var AFontWeight: TSvgFontWeight): boolean;
var
  Val: TValuePUtf8Char;
  Weight: SIngle;
begin
  Result := True;

  Val := AStr;
  Val.Trim;
  Val.TrimEnd;

  case Val.Len of
    0: Exit(False);

    4:
      if Val.CompareText('bold') then
      begin
        AFontWeight := Create(fwBold);
        exit;
      end;

    6:
      if Val.CompareText('normal') then
      begin
        AFontWeight := Create(fwNormal);
        exit;
      end else
      if Val.CompareText('bolder') then
      begin
        AFontWeight := Create(fwBolder);
        exit;
      end;

    7:
      if Val.CompareText('lighter') then
      begin
        AFontWeight := Create(fwLighter);
        exit;
      end;
  end;

  if (Val.IsDigit) then
  begin
    Weight := Val.ToSingle;
    Val.SkipDigits;
    if (Val.Len > 0) then
      Exit(False); // There's more; Likely 'px' - i.e. a font size, not a weight
    AFontWeight := Create(fwAbsolute, Weight);
    exit;
  end;

  Result := False;
end;

function TSvgFontWeight.ToString: string;
begin
  Result := string(ToUtf8);
end;

function TSvgFontWeight.ToUtf8: UTF8String;
begin
  case Kind of
    fwNormal:   Result := 'normal';
    fwBold:     Result := 'bold';
    fwBolder:   Result := 'bolder';
    fwLighter:  Result := 'lighter';
    fwAbsolute: Result := UTF8String(Format('%.1n', [Value], SvgFormatSettings));
  else
    Result := 'normal';
  end;
end;

class operator TSvgFontWeight.Implicit(const AWeight: TSvgFontWeight): UTF8String;
begin
  Result := AWeight.ToUtf8;
end;

class operator TSvgFontWeight.Implicit(const AWeight: TSvgFontWeight): string;
begin
  Result := string(AWeight.ToUtf8);
end;

class operator TSvgFontWeight.Equal(const Left: TSvgFontWeight; const Right: TSvgFontWeight): Boolean;
begin
  if (Left.Kind = Right.Kind) then
  begin
    if (Left.Kind = fwAbsolute) then
      Result := (Left.Value = Right.Value)
    else
      Result := True;
  end else
    Result := False;
end;

class operator TSvgFontWeight.Equal(const Left: TSvgFontWeight; const Right: UTF8String): Boolean;
begin
  Result := (Left.ToUtf8 = Right);
end;

class operator TSvgFontWeight.Equal(const Left: UTF8String; const Right: TSvgFontWeight): Boolean;
begin
  Result := (Left = Right.ToUtf8);
end;

class operator TSvgFontWeight.NotEqual(const Left: TSvgFontWeight; const Right: TSvgFontWeight): Boolean;
begin
  Result := not (Left = Right);
end;

class operator TSvgFontWeight.NotEqual(const Left: TSvgFontWeight; const Right: UTF8String): Boolean;
begin
  Result := not (Left = Right);
end;

class operator TSvgFontWeight.NotEqual(const Left: UTF8String; const Right: TSvgFontWeight): Boolean;
begin
  Result := not (Left = Right);
end;


//------------------------------------------------------------------------------
//
//      TSvgPaintOrder
//
//------------------------------------------------------------------------------
function ParseSvgPaintOrder(const AValue: UTF8String): TSvgPaintOrder;
var
  Val: TValuePUtf8Char;
begin
  Val.Text := pointer(AValue);
  Val.Len := Length(AValue);
  Result := ParseSvgPaintOrder(Val);
end;

function ParseSvgPaintOrder(const AValue: TValuePUtf8Char): TSvgPaintOrder;
var
  Parser, Token: TValuePUtf8Char;
  HasElement: array[TSvgPaintOrderElement] of Boolean;
  Elem: TSvgPaintOrderElement;
  Count: Integer;
begin
  Result := cDefaultPaintOrder;

  Parser := AValue;
  Parser.Trim(sListSeparators);
  if Parser.Len = 0 then
    Exit;

  if Parser.CompareText('normal') then
    Exit;

  HasElement[poFill] := False;
  HasElement[poStroke] := False;
  HasElement[poMarkers] := False;
  Count := 0;

  while Parser.Len > 0 do
  begin
    Token := Parser.Split(sListSeparators, True);
    Token.Trim(sListSeparators);
    if Token.Len = 0 then
    begin
      Parser.Trim(sListSeparators);
      Continue;
    end;

    if Token.CompareText('fill') then
      Elem := poFill
    else
    if Token.CompareText('stroke') then
      Elem := poStroke
    else
    if Token.CompareText('markers') then
      Elem := poMarkers
    else
    begin
      // Invalid keyword or syntax error: standard SVG/CSS rejects invalid value
      Result := cDefaultPaintOrder;
      Exit;
    end;

    // Duplicates are disallowed in paint-order syntax [ fill || stroke || markers ]
    if HasElement[Elem] then
    begin
      Result := cDefaultPaintOrder;
      Exit;
    end;

    HasElement[Elem] := True;
    Result[Count] := Elem;
    Inc(Count);

    Parser.Trim(sListSeparators);
  end;

  // Append omitted components in their default relative order: fill, stroke, markers
  for Elem := Low(TSvgPaintOrderElement) to High(TSvgPaintOrderElement) do
  begin
    if not HasElement[Elem] then
    begin
      Result[Count] := Elem;
      Inc(Count);
    end;
  end;
end;

function SvgPaintOrderToString(const AOrder: TSvgPaintOrder): string;
var
  i: Integer;
  S: string;
begin
  Result := '';
  for i := 0 to 2 do
  begin
    case AOrder[i] of
      poFill: S := 'fill';
      poStroke: S := 'stroke';
      poMarkers: S := 'markers';
    end;
    if Result = '' then
      Result := S
    else
      Result := Result + ' ' + S;
  end;
end;

//------------------------------------------------------------------------------
//
//      TSvgTextDecorations
//
//------------------------------------------------------------------------------
function TryParseSvgTextDecoration(const AValue: TValuePUtf8Char; out ADecorations: TSvgTextDecorations): Boolean;
var
  Parser, Token: TValuePUtf8Char;
  Decorations: TSvgTextDecorations;
  TokenCount: Integer;
begin
  Result := False;
  ADecorations := cDefaultTextDecorations;

  Parser := AValue;
  Parser.Trim(sWhiteSpaceSeparators);
  if Parser.Len = 0 then
    Exit;

  if Parser.CompareText('none') then
  begin
    ADecorations := [];
    Exit(True);
  end;

  Decorations := [];
  TokenCount := 0;
  while Parser.Len > 0 do
  begin
    Token := Parser.Split(sWhiteSpaceSeparators, True);
    Token.Trim(sWhiteSpaceSeparators);
    if Token.Len = 0 then
    begin
      Parser.Trim(sWhiteSpaceSeparators);
      Continue;
    end;

    Inc(TokenCount);
    if Token.CompareText('underline') then
      Include(Decorations, tdUnderline)
    else
    if Token.CompareText('overline') then
      Include(Decorations, tdOverline)
    else
    if Token.CompareText('line-through') then
      Include(Decorations, tdLineThrough)
    else
    if Token.CompareText('blink') then
      // Valid SVG 1.1 / CSS 2.1 keyword; no line decoration to render
    else
      Exit(False);

    Parser.Trim(sWhiteSpaceSeparators);
  end;

  if TokenCount > 0 then
  begin
    ADecorations := Decorations;
    Result := True;
  end;
end;

function ParseSvgTextDecoration(const AValue: UTF8String): TSvgTextDecorations;
var
  Val: TValuePUtf8Char;
begin
  Val.Text := pointer(AValue);
  Val.Len := Length(AValue);
  Result := ParseSvgTextDecoration(Val);
end;

function ParseSvgTextDecoration(const AValue: TValuePUtf8Char): TSvgTextDecorations;
begin
  if not TryParseSvgTextDecoration(AValue, Result) then
    Result := cDefaultTextDecorations;
end;

function SvgTextDecorationToString(ADecorations: TSvgTextDecorations): string;
begin
  Result := '';
  if ADecorations = [] then
    Exit('none');

  if tdUnderline in ADecorations then
    Result := 'underline';

  if tdOverline in ADecorations then
  begin
    if Result = '' then
      Result := 'overline'
    else
      Result := Result + ' overline';
  end;

  if tdLineThrough in ADecorations then
  begin
    if Result = '' then
      Result := 'line-through'
    else
      Result := Result + ' line-through';
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgColorInterpolation
//
//------------------------------------------------------------------------------
function TryParseSvgColorInterpolation(const AName: TValuePUtf8Char; out AValue: TSvgColorInterpolation): Boolean;
var
  Val: TValuePUtf8Char;
begin
  Val := AName;
  Val.Trim;
  Val.TrimEnd;
  if Val.CompareText('auto') then
  begin
    AValue := ciAuto;
    Result := True;
  end else
  if Val.CompareText('srgb') then
  begin
    AValue := ciSRGB;
    Result := True;
  end else
  if Val.CompareText('linearrgb') then
  begin
    AValue := ciLinearRGB;
    Result := True;
  end else
    Result := False;
end;

function ParseSvgColorInterpolation(const AName: TValuePUtf8Char; ADefault: TSvgColorInterpolation): TSvgColorInterpolation;
begin
  if not TryParseSvgColorInterpolation(AName, Result) then
    Result := ADefault;
end;

function SvgColorInterpolationToString(AValue: TSvgColorInterpolation): string;
begin
  case AValue of
    ciAuto:
      Result := 'auto';
    ciSRGB:
      Result := 'sRGB';
    ciLinearRGB:
      Result := 'linearRGB';
  else
    Result := 'linearRGB';
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgVectorEffect
//
//------------------------------------------------------------------------------
function ParseSvgVectorEffect(const AName: TValuePUtf8Char): TSvgVectorEffect;
var
  Val: TValuePUtf8Char;
begin
  Val := AName;
  Val.Trim;
  Val.TrimEnd;
  if Val.CompareText('non-scaling-stroke') then
    Result := veNonScalingStroke
  else
    Result := veNone;
end;

function SvgVectorEffectToString(AEffect: TSvgVectorEffect): string;
begin
  if (AEffect = veNonScalingStroke) then
    Result := 'non-scaling-stroke'
  else
    Result := 'none';
end;


//------------------------------------------------------------------------------
//
//      Composite operators
//
//------------------------------------------------------------------------------
type
  TCompositeOperatorName = record
    Name: UTF8String;
    Value: TSvgCompositeOperator;
  end;

var
  SvgCompositeOperatorDictionary: TSvgKeywordDictionary<TSvgCompositeOperator>;

const
  sCompositeOperators: array[0..6] of TCompositeOperatorName = (
    (Name: 'over'; Value: coOver),
    (Name: 'in'; Value: coIn),
    (Name: 'out'; Value: coOut),
    (Name: 'atop'; Value: coAtop),
    (Name: 'xor'; Value: coXor),
    (Name: 'arithmetic'; Value: coArithmetic),
    (Name: 'lighter'; Value: coLighter)
  );

function ParseSvgCompositeOperator(const AName: UTF8String): TSvgCompositeOperator;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgCompositeOperator(Name);
end;

function ParseSvgCompositeOperator(const AName: TValuePUtf8Char): TSvgCompositeOperator;
begin
  if (not SvgCompositeOperatorDictionary.Lookup(AName, Result)) then
    Result := coOver;
end;

function SvgCompositeOperatorToString(AOp: TSvgCompositeOperator): string;
begin
  case AOp of
    coIn: Result := 'in';
    coOut: Result := 'out';
    coAtop: Result := 'atop';
    coXor: Result := 'xor';
    coArithmetic: Result := 'arithmetic';
    coLighter: Result := 'lighter';
  else
    Result := 'over';
  end;
end;


//------------------------------------------------------------------------------
//
//      Isolation
//
//------------------------------------------------------------------------------
function ParseSvgIsolation(const AName: UTF8String): TSvgIsolation;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgIsolation(Name);
end;

function ParseSvgIsolation(const AName: TValuePUtf8Char): TSvgIsolation;
var
  Name: TValuePUtf8Char;
begin
  Name := AName;
  Name.Trim;
  if (Name.StartsText('isolate')) then
    Result := isoIsolate
  else
    Result := isoAuto;
end;

function SvgIsolationToString(AIsolation: TSvgIsolation): string;
begin
  case AIsolation of
    isoIsolate: Result := 'isolate';
  else
    Result := 'auto';
  end;
end;


//------------------------------------------------------------------------------
//
//      feColorMatrix
//
//------------------------------------------------------------------------------
function ParseSvgFeColorMatrixType(const AName: UTF8String): TSvgFeColorMatrixType;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgFeColorMatrixType(Name);
end;

function ParseSvgFeColorMatrixType(const AName: TValuePUtf8Char): TSvgFeColorMatrixType;
begin
  Result := cmMatrix;
  case AName.Len of
    8:
      if AName.CompareText('saturate') then
        Result := cmSaturate;

    9:
      if AName.CompareText('huerotate') then
        Result := cmHueRotate;

    16:
      if AName.CompareText('luminancetoalpha') then
        Result := cmLuminanceToAlpha;
  end;
end;

function FeColorMatrixTypeToString(AType: TSvgFeColorMatrixType): string;
begin
  case AType of
    cmSaturate: Result := 'saturate';
    cmHueRotate: Result := 'hueRotate';
    cmLuminanceToAlpha: Result := 'luminanceToAlpha';
  else
    Result := 'matrix';
  end;
end;


//------------------------------------------------------------------------------
//
//      feMorphology
//
//------------------------------------------------------------------------------
function ParseSvgMorphologyOperator(const AName: UTF8String): TSvgMorphologyOperator;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgMorphologyOperator(Name);
end;

function ParseSvgMorphologyOperator(const AName: TValuePUtf8Char): TSvgMorphologyOperator;
begin
  Result := moErode;
  if AName.CompareText('dilate') then
    Result := moDilate;
end;

function MorphologyOperatorToString(AOp: TSvgMorphologyOperator): string;
begin
  case AOp of
    moDilate: Result := 'dilate';
  else
    Result := 'erode';
  end;
end;


//------------------------------------------------------------------------------
//
//      feTurbulence
//
//------------------------------------------------------------------------------
function ParseSvgStitchTiles(const AName: UTF8String): TSvgStitchTiles;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgStitchTiles(Name);
end;

function ParseSvgStitchTiles(const AName: TValuePUtf8Char): TSvgStitchTiles;
begin
  Result := stNoStitch;
  if AName.CompareText('stitch') then
    Result := stStitch;
end;

function StitchTilesToString(AStitch: TSvgStitchTiles): string;
begin
  case AStitch of
    stStitch: Result := 'stitch';
  else
    Result := 'noStitch';
  end;
end;

function ParseSvgTurbulenceType(const AName: UTF8String): TSvgTurbulenceType;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgTurbulenceType(Name);
end;

function ParseSvgTurbulenceType(const AName: TValuePUtf8Char): TSvgTurbulenceType;
begin
  Result := ttTurbulence;
  if AName.CompareText('fractalNoise') then
    Result := ttFractalNoise;
end;

function TurbulenceTypeToString(AType: TSvgTurbulenceType): string;
begin
  case AType of
    ttFractalNoise: Result := 'fractalNoise';
  else
    Result := 'turbulence';
  end;
end;


//------------------------------------------------------------------------------
//
//      feComponentTransfer
//
//------------------------------------------------------------------------------
function ParseSvgComponentTransferType(const AName: UTF8String): TSvgComponentTransferType;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgComponentTransferType(Name);
end;

function ParseSvgComponentTransferType(const AName: TValuePUtf8Char): TSvgComponentTransferType;
begin
  Result := ctIdentity;
  case AName.Len of
    5:
      if AName.CompareText('table') then
        Result := ctTable
      else
      if AName.CompareText('gamma') then
        Result := ctGamma;

    6:
      if AName.CompareText('linear') then
        Result := ctLinear;

    8:
      if AName.CompareText('discrete') then
        Result := ctDiscrete
      else
      if AName.CompareText('identity') then
        Result := ctIdentity;
  end;
end;

function ComponentTransferTypeToString(AType: TSvgComponentTransferType): string;
begin
  case AType of
    ctTable: Result := 'table';
    ctDiscrete: Result := 'discrete';
    ctLinear: Result := 'linear';
    ctGamma: Result := 'gamma';
  else
    Result := 'identity';
  end;
end;


//------------------------------------------------------------------------------
//
//      feDisplacementMap
//
//------------------------------------------------------------------------------
function ParseSvgChannelSelector(const AName: UTF8String): TSvgChannelSelector;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgChannelSelector(Name);
end;

function ParseSvgChannelSelector(const AName: TValuePUtf8Char): TSvgChannelSelector;
begin
  // SVG spec default for xChannelSelector and yChannelSelector is 'A'
  Result := csA;
  if (AName.Len <> 1) then
    exit;
  case AName.Text^ of
    'R', 'r': Result := csR;
    'G', 'g': Result := csG;
    'B', 'b': Result := csB;
    'A', 'a': Result := csA;
  end;
end;

function ChannelSelectorToString(ASelector: TSvgChannelSelector): string;
begin
  case ASelector of
    csR: Result := 'R';
    csG: Result := 'G';
    csB: Result := 'B';
  else
    Result := 'A';
  end;
end;

function ParseSvgEdgeMode(const AName: UTF8String): TSvgEdgeMode;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgEdgeMode(Name);
end;

function ParseSvgEdgeMode(const AName: TValuePUtf8Char): TSvgEdgeMode;
begin
  // SVG spec default for edgeMode is 'duplicate'
  Result := emDuplicate;
  case AName.Len of
    4:
      if AName.CompareText('wrap') then
        Result := emWrap
      else
      if AName.CompareText('none') then
        Result := emNone;

    9:
      if AName.CompareText('duplicate') then
        Result := emDuplicate;
  end;
end;

function EdgeModeToString(AEdgeMode: TSvgEdgeMode): string;
begin
  case AEdgeMode of
    emWrap: Result := 'wrap';
    emNone: Result := 'none';
  else
    Result := 'duplicate';
  end;
end;

function ParseSvgMeshType(const AName: UTF8String): TSvgMeshType;
begin
  Result := ParseSvgMeshType(TValuePUtf8Char.FromString(AName));
end;

function ParseSvgMeshType(const AName: TValuePUtf8Char): TSvgMeshType;
begin
  if AName.CompareText('bicubic') then
    Result := smtBicubic
  else
    Result := smtBilinear;
end;

function SvgMeshTypeToString(AMeshType: TSvgMeshType): string;
begin
  if AMeshType = smtBicubic then
    Result := 'bicubic'
  else
    Result := 'bilinear';
end;


//------------------------------------------------------------------------------
//
//      Feature Dictionary & Conditional Processing
//
//------------------------------------------------------------------------------
type
  TFeatureKeywordName = record
    Name: UTF8String;
    Value: TSvgFeatureKeyword;
  end;

var
  SvgFeatureKeywordDictionary: TSvgKeywordDictionary<TSvgFeatureKeyword>;

const
  sFeatureKeywords: array[0..20] of TFeatureKeywordName = (
    (Name: 'http://www.w3.org/TR/SVG11/feature#SVG'; Value: fkSvg),
    (Name: 'http://www.w3.org/TR/SVG11/feature#SVG-static'; Value: fkSvgStatic),
    (Name: 'http://www.w3.org/TR/SVG11/feature#CoreAttribute'; Value: fkCoreAttribute),
    (Name: 'http://www.w3.org/TR/SVG11/feature#Structure'; Value: fkStructure),
    (Name: 'http://www.w3.org/TR/SVG11/feature#BasicStructure'; Value: fkBasicStructure),
    (Name: 'http://www.w3.org/TR/SVG11/feature#ContainerAttribute'; Value: fkContainerAttribute),
    (Name: 'http://www.w3.org/TR/SVG11/feature#ConditionalProcessing'; Value: fkConditionalProcessing),
    (Name: 'http://www.w3.org/TR/SVG11/feature#Image'; Value: fkImage),
    (Name: 'http://www.w3.org/TR/SVG11/feature#Style'; Value: fkStyle),
    (Name: 'http://www.w3.org/TR/SVG11/feature#ViewportAttribute'; Value: fkViewportAttribute),
    (Name: 'http://www.w3.org/TR/SVG11/feature#Shape'; Value: fkShape),
    (Name: 'http://www.w3.org/TR/SVG11/feature#Gradient'; Value: fkGradient),
    (Name: 'http://www.w3.org/TR/SVG11/feature#Pattern'; Value: fkPattern),
    (Name: 'http://www.w3.org/TR/SVG11/feature#Clip'; Value: fkClip),
    (Name: 'http://www.w3.org/TR/SVG11/feature#Mask'; Value: fkMask),
    (Name: 'http://www.w3.org/TR/SVG11/feature#Filter'; Value: fkFilter),
    (Name: 'http://www.w3.org/TR/SVG11/feature#BasicFilter'; Value: fkBasicFilter),
    (Name: 'http://www.w3.org/TR/SVG11/feature#Marker'; Value: fkMarker),
    (Name: 'http://www.w3.org/TR/SVG11/feature#Extensibility'; Value: fkExtensibility),
    (Name: 'org.w3c.svg.static'; Value: fkOrgW3cSvgStatic),
    (Name: 'http://www.w3.org/Graphics/SVG/feature/1.2/#SVG-static'; Value: fkSvg12Static)
  );

function IsSupportedSvgFeature(const AFeatureURI: TValuePUtf8Char): Boolean;
var
  Val: TSvgFeatureKeyword;
begin
  if SvgFeatureKeywordDictionary.Lookup(AFeatureURI, Val) then
    Result := (Val <> fkNone)
  else
    Result := False;
end;

{$if defined(UNIT_TEST)}
function IsSupportedSvgFeature(const AFeatureURI: UTF8String): Boolean;
begin
  Result := IsSupportedSvgFeature(TValuePUtf8Char.FromString(AFeatureURI));
end;
{$ifend}

function GetSystemLanguage: UTF8String;
begin
  Result := GlobalSystemLanguage;
end;

procedure SetSystemLanguage(const ALang: UTF8String);
begin
  GlobalSystemLanguage := ALang;
end;

function MatchLanguageTag(ASystemLang, ALangRange: TValuePUtf8Char): Boolean;
begin
  ASystemLang.Trim;
  ALangRange.Trim;

  if (ALangRange.Len = 0) or (ASystemLang.Len = 0) or (ALangRange.Text^ = '*') or (ALangRange.CompareText(ASystemLang)) then
    Exit(True);

  // Range 'en' matches system tag 'en-US' (prefix check followed by '-')
  if (ASystemLang.Len > ALangRange.Len) and (ASystemLang.StartsText(ALangRange)) and
     (ASystemLang.Text[ALangRange.Len] = '-') then
    Exit(True);

  // Range 'en-US' matches system tag 'en' (system tag is prefix of range)
  if (ALangRange.Len > ASystemLang.Len) and (ALangRange.StartsText(ASystemLang)) and
     (ALangRange.Text[ASystemLang.Len] = '-') then
    Exit(True);

  Result := False;
end;

{$if defined(UNIT_TEST)}
function MatchLanguageTag(const ASystemLang, ALangRange: UTF8String): Boolean;
begin
  Result := MatchLanguageTag(TValuePUtf8Char.FromString(ASystemLang), TValuePUtf8Char.FromString(ALangRange));
end;
{$ifend}

//------------------------------------------------------------------------------
//
//      text-anchor
//
//------------------------------------------------------------------------------
function ParseSvgTextAnchor(const AName: UTF8String): TSvgTextAnchor;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgTextAnchor(Name);
end;

function ParseSvgTextAnchor(const AName: TValuePUtf8Char): TSvgTextAnchor;
begin
  if AName.CompareText('middle') then
    Result := taMiddle
  else
  if AName.CompareText('end') then
    Result := taEnd
  else
    Result := taStart;
end;

function SvgTextAnchorToString(AAnchor: TSvgTextAnchor): string;
begin
  case AAnchor of
    taMiddle: Result := 'middle';
    taEnd: Result := 'end';
  else
    Result := 'start';
  end;
end;

function ParseSvgLengthAdjust(const AName: UTF8String): TSvgLengthAdjust;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgLengthAdjust(Name);
end;

function ParseSvgLengthAdjust(const AName: TValuePUtf8Char): TSvgLengthAdjust;
begin
  if AName.CompareText('spacingandglyphs') then
    Result := laSpacingAndGlyphs
  else
    Result := laSpacing;
end;

function SvgLengthAdjustToString(ALengthAdjust: TSvgLengthAdjust): string;
begin
  case ALengthAdjust of
    laSpacingAndGlyphs: Result := 'spacingAndGlyphs';
  else
    Result := 'spacing';
  end;
end;

function TryParseSvgWhiteSpace(const AName: TValuePUtf8Char; out AValue: TSvgWhiteSpace): Boolean;
var
  Val: TValuePUtf8Char;
begin
  Val := AName;
  Val.Trim;
  Val.TrimEnd;
  Result := True;
  if Val.CompareText('normal') then
    AValue := wsNormal
  else
  if Val.CompareText('nowrap') then
    AValue := wsNoWrap
  else
  if Val.CompareText('pre') then
    AValue := wsPre
  else
  if Val.CompareText('pre-wrap') then
    AValue := wsPreWrap
  else
  if Val.CompareText('pre-line') then
    AValue := wsPreLine
  else
  if Val.CompareText('break-spaces') then
    AValue := wsBreakSpaces
  else
    Result := False;
end;

function ParseSvgWhiteSpace(const AName: TValuePUtf8Char; ADefault: TSvgWhiteSpace): TSvgWhiteSpace;
begin
  if not TryParseSvgWhiteSpace(AName, Result) then
    Result := ADefault;
end;

function ParseSvgWhiteSpace(const AName: UTF8String; ADefault: TSvgWhiteSpace): TSvgWhiteSpace;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgWhiteSpace(Name, ADefault);
end;

function SvgWhiteSpaceToString(AWhiteSpace: TSvgWhiteSpace): string;
begin
  case AWhiteSpace of
    wsNoWrap:      Result := 'nowrap';
    wsPre:         Result := 'pre';
    wsPreWrap:     Result := 'pre-wrap';
    wsPreLine:     Result := 'pre-line';
    wsBreakSpaces: Result := 'break-spaces';
  else
    Result := 'normal';
  end;
end;

function TryParseSvgFontKerning(const AName: TValuePUtf8Char; out AValue: TSvgFontKerning): Boolean;
var
  Val: TValuePUtf8Char;
begin
  Val := AName;
  Val.Trim;
  Val.TrimEnd;
  Result := True;
  if Val.CompareText('auto') then
    AValue := kernAuto
  else
  if Val.CompareText('normal') then
    AValue := kernNormal
  else
  if Val.CompareText('none') then
    AValue := kernNone
  else
    Result := False;
end;

function ParseSvgFontKerning(const AName: TValuePUtf8Char; ADefault: TSvgFontKerning): TSvgFontKerning;
begin
  if not TryParseSvgFontKerning(AName, Result) then
    Result := ADefault;
end;

function ParseSvgFontKerning(const AName: UTF8String; ADefault: TSvgFontKerning): TSvgFontKerning;
var
  Name: TValuePUtf8Char;
begin
  Name.Text := pointer(AName);
  Name.Len := Length(AName);
  Result := ParseSvgFontKerning(Name, ADefault);
end;

function SvgFontKerningToString(AFontKerning: TSvgFontKerning): string;
begin
  case AFontKerning of
    kernNormal: Result := 'normal';
    kernNone:   Result := 'none';
  else
    Result := 'auto';
  end;
end;


//------------------------------------------------------------------------------
//
//      HSL color space
//
//------------------------------------------------------------------------------
function HSLtoRGB(H, S, L, A: Single): TColor32;
begin
  Result := GR32.HSLtoRGB(
    EnsureRange(H, 0.0, 1.0),
    EnsureRange(S, 0.0, 1.0),
    EnsureRange(L, 0.0, 1.0),
    Clamp(Round(A * 255.0))
  );
end;


//------------------------------------------------------------------------------
//
//      TSvgKeywordDictionary<T>
//
//------------------------------------------------------------------------------

// CompareKeywordPointers performs a case-insensitive UTF-8 comparison of two
// equal-length string buffers.
class function TSvgKeywordDictionary<T>.CompareKeywordPointers(P1, P2: PUtf8Char; Len: Integer): Integer;
var
  i: Integer;
  c1, c2: Byte;
begin
  for i := 0 to Len - 1 do
  begin
    c1 := Byte(P1[i]);
    c2 := Byte(P2[i]);
    if (c1 <> c2) then
    begin
      if (c1 in [65..90]) <> (c2 in [65..90]) then
        c1 := c1 xor $20;
      if (c1 <> c2) then
        Exit(Integer(c1) - Integer(c2));
    end;
  end;
  Result := 0;
end;

procedure TSvgKeywordDictionary<T>.Add(const AKeyword: UTF8String; AValue: T);
var
  Len: integer;
  Index: integer;
  L, H, Mid: integer;
  Cmp: integer;
  NewItem: TKeyword;
begin
  Len := Length(AKeyword);
  if (Len = 0) then
    exit;

  // Make room in length index.
  // Remember that the first entry in the index is for Length=1!
  if (Len > Length(FLengths)) then
  begin
    if (Len < 16) then
      SetLength(FLengths, 16)
    else
      SetLength(FLengths, Len * 2);
  end;

  // Get the keyword list for this length
  Index := FLengths[Len-1];

  // Do we have a list allocated for this length?
  if (Index = 0) then
  begin
    // Allocate a new keyword list
    Index := Length(FKeywords)+1; // 0=no entry, so first index is 1
    SetLength(FKeywords, Index);
    // Update the index
    FLengths[Len-1] := Index;
  end;

  Dec(Index); // Normalize index

  NewItem.Keyword := AKeyword;
  NewItem.Value := AValue;

  // Find insertion position using binary search to keep keywords sorted alphabetically
  L := 0;
  H := High(FKeywords[Index]);
  while (L <= H) do
  begin
    Mid := L + (H - L) div 2;
    Cmp := CompareKeywordPointers(PUtf8Char(AKeyword), PUtf8Char(FKeywords[Index, Mid].Keyword), Len);
    if (Cmp = 0) then
    begin
      FKeywords[Index, Mid].Value := AValue;
      exit;
    end;
    if (Cmp < 0) then
      H := Mid - 1
    else
      L := Mid + 1;
  end;

  // Insert the new keyword at sorted index L
  Insert(NewItem, FKeywords[Index], L);
end;

function TSvgKeywordDictionary<T>.Lookup(const AKeyword: TValuePUtf8Char): T;
begin
  if (not Lookup(AKeyword, Result)) then
    Result := Default(T);
end;

function TSvgKeywordDictionary<T>.Lookup(const AKeyword: TValuePUtf8Char; var AValue: T): boolean;
var
  Index: integer;
  L, H, Mid: integer;
  Cmp: integer;
begin
  Result := False;
  if (AKeyword.Len = 0) then
    exit;

  if (AKeyword.Len > Length(FLengths)) then
    exit;

  // Get the keyword list for this length
  Index := FLengths[AKeyword.Len-1];

  // Do we have a list allocated for this length?
  if (Index = 0) then
    exit;

  Dec(Index); // Normalize index

  // Find the keyword using binary search in the sorted keyword list
  L := 0;
  H := High(FKeywords[Index]);
  while (L <= H) do
  begin
    Mid := L + (H - L) div 2;
    Cmp := CompareKeywordPointers(AKeyword.Text, PUtf8Char(FKeywords[Index, Mid].Keyword), AKeyword.Len);
    if (Cmp = 0) then
    begin
      AValue := FKeywords[Index, Mid].Value;
      Exit(True);
    end else
    if (Cmp < 0) then
      H := Mid - 1
    else
      L := Mid + 1;
  end;
end;


//------------------------------------------------------------------------------
//
//      SvgColorNameToColor
//
//------------------------------------------------------------------------------
type
  TColorName = record
    Name: UTF8String;
    Value: TColor32;
  end;

var
  SvgColorNameDictionary: TSvgKeywordDictionary<TColor32>;

const
  sColorNames: array[0..147] of TColorName = (
    (Name: 'red'; Value: clRed32),
    (Name: 'tan'; Value: clTan32),
    (Name: 'aqua'; Value: clAqua32),
    (Name: 'blue'; Value: clBlue32),
    (Name: 'cyan'; Value: clAqua32),
    (Name: 'gold'; Value: clGold32),
    (Name: 'gray'; Value: clGray32),
    (Name: 'grey'; Value: clGrey32),
    (Name: 'lime'; Value: clLime32),
    (Name: 'navy'; Value: clNavy32),
    (Name: 'peru'; Value: clPeru32),
    (Name: 'pink'; Value: clPink32),
    (Name: 'plum'; Value: clPlum32),
    (Name: 'snow'; Value: clSnow32),
    (Name: 'teal'; Value: clTeal32),
    (Name: 'azure'; Value: clAzure32),
    (Name: 'beige'; Value: clBeige32),
    (Name: 'black'; Value: clBlack32),
    (Name: 'brown'; Value: clBrown32),
    (Name: 'coral'; Value: clCoral32),
    (Name: 'green'; Value: clGreen32),
    (Name: 'ivory'; Value: clIvory32),
    (Name: 'khaki'; Value: clKhaki32),
    (Name: 'linen'; Value: clLinen32),
    (Name: 'olive'; Value: clOlive32),
    (Name: 'wheat'; Value: clWheat32),
    (Name: 'white'; Value: clWhite32),
    (Name: 'bisque'; Value: clBisque32),
    (Name: 'indigo'; Value: clIndigo32),
    (Name: 'maroon'; Value: clMaroon32),
    (Name: 'orange'; Value: clOrange32),
    (Name: 'orchid'; Value: clOrchid32),
    (Name: 'purple'; Value: clPurple32),
    (Name: 'salmon'; Value: clSalmon32),
    (Name: 'sienna'; Value: clSienna32),
    (Name: 'silver'; Value: clSilver32),
    (Name: 'tomato'; Value: clTomato32),
    (Name: 'violet'; Value: clViolet32),
    (Name: 'yellow'; Value: clYellow32),
    (Name: 'crimson'; Value: clCrimson32),
    (Name: 'darkred'; Value: clDarkRed32),
    (Name: 'dimgray'; Value: clDimGray32),
    (Name: 'dimgrey'; Value: clDimGray32),
    (Name: 'fuchsia'; Value: clFuchsia32),
    (Name: 'hotpink'; Value: clHotPink32),
    (Name: 'magenta'; Value: clFuchsia32),
    (Name: 'oldlace'; Value: clOldLace32),
    (Name: 'skyblue'; Value: clSkyblue32),
    (Name: 'thistle'; Value: clThistle32),
    (Name: 'cornsilk'; Value: clCornSilk32),
    (Name: 'darkblue'; Value: clDarkBlue32),
    (Name: 'darkcyan'; Value: clDarkCyan32),
    (Name: 'darkgray'; Value: clDarkGray32),
    (Name: 'darkgrey'; Value: clDarkGrey32),
    (Name: 'deeppink'; Value: clDeepPink32),
    (Name: 'honeydew'; Value: clHoneyDew32),
    (Name: 'lavender'; Value: clLavender32),
    (Name: 'moccasin'; Value: clMoccasin32),
    (Name: 'seagreen'; Value: clSeaGreen32),
    (Name: 'seashell'; Value: clSeaShell32),
    (Name: 'aliceblue'; Value: clAliceBlue32),
    (Name: 'burlywood'; Value: clBurlyWood32),
    (Name: 'cadetblue'; Value: clCadetblue32),
    (Name: 'chocolate'; Value: clChocolate32),
    (Name: 'darkgreen'; Value: clDarkGreen32),
    (Name: 'darkkhaki'; Value: clDarkKhaki32),
    (Name: 'firebrick'; Value: clFireBrick32),
    (Name: 'gainsboro'; Value: clGainsBoro32),
    (Name: 'goldenrod'; Value: clGoldenRod32),
    (Name: 'indianred'; Value: clIndianRed32),
    (Name: 'lawngreen'; Value: clLawnGreen32),
    (Name: 'lightblue'; Value: clLightBlue32),
    (Name: 'lightcyan'; Value: clLightCyan32),
    (Name: 'lightgray'; Value: clLightGray32),
    (Name: 'lightgrey'; Value: clLightGrey32),
    (Name: 'lightpink'; Value: clLightPink32),
    (Name: 'limegreen'; Value: clLimeGreen32),
    (Name: 'mintcream'; Value: clMintCream32),
    (Name: 'mistyrose'; Value: clMistyRose32),
    (Name: 'olivedrab'; Value: clOliveDrab32),
    (Name: 'orangered'; Value: clOrangeRed32),
    (Name: 'palegreen'; Value: clPaleGreen32),
    (Name: 'peachpuff'; Value: clPeachPuff32),
    (Name: 'rosybrown'; Value: clRosyBrown32),
    (Name: 'royalblue'; Value: clRoyalBlue32),
    (Name: 'slateblue'; Value: clSlateBlue32),
    (Name: 'slategray'; Value: clSlateGray32),
    (Name: 'slategrey'; Value: clSlateGrey32),
    (Name: 'steelblue'; Value: clSteelblue32),
    (Name: 'turquoise'; Value: clTurquoise32),
    (Name: 'aquamarine'; Value: clAquamarine32),
    (Name: 'blueviolet'; Value: clBlueViolet32),
    (Name: 'chartreuse'; Value: clChartReuse32),
    (Name: 'darkorange'; Value: clDarkOrange32),
    (Name: 'darkorchid'; Value: clDarkOrchid32),
    (Name: 'darksalmon'; Value: clDarkSalmon32),
    (Name: 'darkviolet'; Value: clDarkViolet32),
    (Name: 'dodgerblue'; Value: clDodgerBlue32),
    (Name: 'ghostwhite'; Value: clGhostWhite32),
    (Name: 'lightcoral'; Value: clLightCoral32),
    (Name: 'lightgreen'; Value: clLightGreen32),
    (Name: 'mediumblue'; Value: clMediumBlue32),
    (Name: 'papayawhip'; Value: clPapayaWhip32),
    (Name: 'powderblue'; Value: clPowderBlue32),
    (Name: 'sandybrown'; Value: clSandyBrown32),
    (Name: 'whitesmoke'; Value: clWhitesmoke32),
    (Name: 'darkmagenta'; Value: clDarkMagenta32),
    (Name: 'deepskyblue'; Value: clDeepSkyBlue32),
    (Name: 'floralwhite'; Value: clFloralWhite32),
    (Name: 'forestgreen'; Value: clForestGreen32),
    (Name: 'greenyellow'; Value: clGreenYellow32),
    (Name: 'lightsalmon'; Value: clLightSalmon32),
    (Name: 'lightyellow'; Value: clLightYellow32),
    (Name: 'navajowhite'; Value: clNavajoWhite32),
    (Name: 'saddlebrown'; Value: clSaddleBrown32),
    (Name: 'springgreen'; Value: clSpringgreen32),
    (Name: 'transparent'; Value: clNone32),
    (Name: 'yellowgreen'; Value: clYellowgreen32),
    (Name: 'antiquewhite'; Value: clAntiqueWhite32),
    (Name: 'darkseagreen'; Value: clDarkSeaGreen32),
    (Name: 'lemonchiffon'; Value: clLemonChiffon32),
    (Name: 'lightskyblue'; Value: clLightSkyblue32),
    (Name: 'mediumorchid'; Value: clMediumOrchid32),
    (Name: 'mediumpurple'; Value: clMediumPurple32),
    (Name: 'midnightblue'; Value: clMidnightBlue32),
    (Name: 'darkgoldenrod'; Value: clDarkGoldenRod32),
    (Name: 'darkslateblue'; Value: clDarkSlateBlue32),
    (Name: 'darkslategray'; Value: clDarkSlateGray32),
    (Name: 'darkslategrey'; Value: clDarkSlateGrey32),
    (Name: 'darkturquoise'; Value: clDarkTurquoise32),
    (Name: 'lavenderblush'; Value: clLavenderBlush32),
    (Name: 'lightseagreen'; Value: clLightSeagreen32),
    (Name: 'palegoldenrod'; Value: clPaleGoldenRod32),
    (Name: 'paleturquoise'; Value: clPaleTurquoise32),
    (Name: 'palevioletred'; Value: clPaleVioletred32),
    (Name: 'blanchedalmond'; Value: clBlancheDalmond32),
    (Name: 'cornflowerblue'; Value: clCornFlowerBlue32),
    (Name: 'darkolivegreen'; Value: clDarkOliveGreen32),
    (Name: 'lightslategray'; Value: clLightSlategray32),
    (Name: 'lightslategrey'; Value: clLightSlategrey32),
    (Name: 'lightsteelblue'; Value: clLightSteelblue32),
    (Name: 'mediumseagreen'; Value: clMediumSeaGreen32),
    (Name: 'mediumslateblue'; Value: clMediumSlateBlue32),
    (Name: 'mediumturquoise'; Value: clMediumTurquoise32),
    (Name: 'mediumvioletred'; Value: clMediumVioletRed32),
    (Name: 'mediumaquamarine'; Value: clMediumAquamarine32),
    (Name: 'mediumspringgreen'; Value: clMediumSpringGreen32),
    (Name: 'lightgoldenrodyellow'; Value: clLightGoldenRodYellow32)
  );

function SvgColorNameToColor(const AName: TValuePUtf8Char; ADefault: TColor32): TColor32;
begin
  if (not SvgColorNameDictionary.Lookup(AName, Result)) then
    Result := ADefault;
end;


//------------------------------------------------------------------------------
//
//      TSvgLength
//
//------------------------------------------------------------------------------
class function TSvgLength.Create(AUnit: TSvgUnitType): TSvgLength;
begin
  Result.UnitType := AUnit;
  Result.Value := 0.0;
end;

class function TSvgLength.Create(AValue: Single; AUnit: TSvgUnitType): TSvgLength;
begin
  Result.Value := AValue;
  Result.UnitType := AUnit;
end;

function TSvgLength.ToPixels(const ARefSize, AFontSize: Single): Single;
begin
  case UnitType of
    suAuto: Result := DefaultValue;
    suPx: Result := Value;
    suPt: Result := Value * (DPI / 72.0);
    suMm: Result := Value * (DPI / 25.4);
    suCm: Result := Value * (DPI / 2.54);
    suIn: Result := Value * DPI;
    suPc: Result := Value * (DPI / 6.0);
    suPercent: Result := Value * 0.01 * ARefSize;
    suEm: Result := Value * AFontSize;
    suEx: Result := Value * AFontSize * 0.5;
  else
    Result := Value;
  end;
end;

function TSvgLength.GetIsAuto: boolean;
begin
  Result := (UnitType = suAuto);
end;

function TSvgLength.GetValue: Single;
begin
  if (UnitType = suAuto) then
    Result := 0.0
  else
    Result := FValue;
end;

class function TSvgLength.Parse(AStr: TValuePointer): TSvgLength;
begin
  Result := Parse(TValuePUtf8Char(AStr));
end;

class function TSvgLength.ParseAndSkip(var AStr: TValuePUtf8Char): TSvgLength;
var
  Value: Double;
  pRes: PUtf8Char;
begin
  Result.UnitType := suPx;
  Result.Value := 0;

  // Skip leading spaces
  AStr.Trim;
  if (AStr.Len = 0) then
    exit;

  pRes := GetExtended(AStr.Text, Value, AStr.Text + AStr.Len);
  if (pRes = nil) or (pRes = AStr.Text) then
  begin
    if (AStr.CompareText('auto')) then
    begin
      Result.UnitType := suAuto;
      AStr.Skip(4);
    end;

    exit;
  end;

  Result.Value := Value;
  AStr.Skip(pRes - AStr.Text);

  // Skip leading spaces
  AStr.Trim;

  if (AStr.Len > 0) then
  begin
    case AStr.Text^ of
      '%': begin Result.UnitType := suPercent; AStr.Skip; end;

      'c', 'C':
        if (AStr.Len >= 2) and (AStr.Text[1] in ['m', 'M']) then
        begin
          Result.UnitType := suCm;
          AStr.Skip(2);
        end;

      'e', 'E':
        if (AStr.Len >= 2) then
          case AStr.Text[1] of
            'm', 'M': begin Result.UnitType := suEm; AStr.Skip(2); end;
            'x', 'X': begin Result.UnitType := suEx; AStr.Skip(2); end;
          end;

      'm', 'M':
        if (AStr.Len >= 2) and (AStr.Text[1] in ['m', 'M']) then
        begin
          Result.UnitType := suMm;
          AStr.Skip(2);
        end;

      'i', 'I':
        if (AStr.Len >= 2) and (AStr.Text[1] in ['n', 'N']) then
        begin
          Result.UnitType := suIn;
          AStr.Skip(2);
        end;

      'p', 'P':
        if (AStr.Len >= 2) then
          case AStr.Text[1] of
            'x', 'X': begin Result.UnitType := suPx; AStr.Skip(2); end;
            't', 'T': begin Result.UnitType := suPt; AStr.Skip(2); end;
            'c', 'C': begin Result.UnitType := suPc; AStr.Skip(2); end;
          end;
    end;
  end;

  // Skip trailing spaces
  AStr.Trim;
end;

class function TSvgLength.Parse(const AStr: TValuePUtf8Char): TSvgLength;
var
  Temp: TValuePUtf8Char;
begin
  Temp := AStr;
  Result := ParseAndSkip(Temp);
end;

{$if defined(UNIT_TEST)}
class function TSvgLength.Parse(const AStr: UTF8String): TSvgLength;
begin
  Result := Parse(TValuePUtf8Char.FromString(AStr));
end;
{$ifend}


//------------------------------------------------------------------------------
//
//      TSvgClipRect
//
//------------------------------------------------------------------------------
class function TSvgClipRect.Auto: TSvgClipRect;
begin
  Result.IsAuto := True;
  Result.Top := TSvgLength.Create(suAuto);
  Result.Right := TSvgLength.Create(suAuto);
  Result.Bottom := TSvgLength.Create(suAuto);
  Result.Left := TSvgLength.Create(suAuto);
end;

class function TSvgClipRect.Parse(const AStr: TValuePUtf8Char): TSvgClipRect;

  function TryParseClipLength(const AToken: TValuePUtf8Char; out ALength: TSvgLength): Boolean;
  var
    Temp: TValuePUtf8Char;
  begin
    Temp := AToken;
    Temp.Trim;
    Temp.TrimEnd;
    if (Temp.Len = 0) then
      Exit(False);

    if Temp.CompareText('auto') then
    begin
      ALength := TSvgLength.Create(suAuto);
      Exit(True);
    end;

    ALength := TSvgLength.ParseAndSkip(Temp);
    // Valid only if the entire token was consumed as a length
    Result := (Temp.Len = 0);
  end;

var
  s, Token: TValuePUtf8Char;
  Values: array[0..3] of TSvgLength;
  i: Integer;
begin
  Result := TSvgClipRect.Auto;

  s := AStr;
  s.Trim;
  s.TrimEnd;
  if (s.Len = 0) or s.CompareText('auto') then
    Exit;

  // Expect rect(<top>, <right>, <bottom>, <left>) or whitespace-separated rect(<top> <right> <bottom> <left>)
  if not s.StartsText('rect', True) then
    Exit;

  s.Trim;
  if (s.Len < 2) or (s.Text^ <> '(') or (s.LastChar <> ')') then
    Exit;

  // Strip outer '(' and ')'
  s.Skip(1);
  Dec(s.Len);
  s.Trim;
  s.TrimEnd;

  for i := 0 to 3 do
  begin
    s.Trim;
    if (s.Len = 0) then
      Exit;

    Token := s.Split(sListSeparators, False);
    if not TryParseClipLength(Token, Values[i]) then
      Exit;
    s.Skip(Token.Len);

    // Skip optional whitespace and at most one comma separator between values
    if (i < 3) then
    begin
      s.Trim;
      if (s.Len > 0) and (s.Text^ = ',') then
        s.Skip(1);
    end;
  end;

  // Reject trailing tokens after the 4th value
  s.Trim;
  if (s.Len <> 0) then
    Exit;

  Result.IsAuto := False;
  Result.Top := Values[0];
  Result.Right := Values[1];
  Result.Bottom := Values[2];
  Result.Left := Values[3];
end;

{$if defined(UNIT_TEST)}
class function TSvgClipRect.Parse(const AStr: UTF8String): TSvgClipRect;
begin
  Result := Parse(TValuePUtf8Char.FromString(AStr));
end;
{$ifend}


//------------------------------------------------------------------------------
//
//      TSvgClipShape
//
//------------------------------------------------------------------------------
function TSvgClipShape.IsNone: Boolean;
begin
  Result := (Kind = cskNone);
end;

class function TSvgClipShape.None: TSvgClipShape;
begin
  Result := Default(TSvgClipShape);
  Result.Kind := cskNone;
  Result.GeometryBox := cgbDefault;
end;

class function TSvgClipShape.TryParse(const AStr: TValuePUtf8Char; out AShape: TSvgClipShape): Boolean;
type
  TPosTokenKind = (pkInvalid, pkLength, pkCenter, pkLeft, pkRight, pkTop, pkBottom);

  function TryParseGeometryBox(const AToken: TValuePUtf8Char; out ABox: TSvgClipGeometryBox): Boolean;
  begin
    ABox := cgbDefault;
    case AToken.Len of
      8:
        if AToken.CompareText('fill-box') then
          ABox := cgbFillBox
        else
        if AToken.CompareText('view-box') then
          ABox := cgbViewBox;

      10:
        if AToken.CompareText('stroke-box') then
          ABox := cgbStrokeBox
        else
        if AToken.CompareText('margin-box') then
          ABox := cgbMarginBox
        else
        if AToken.CompareText('border-box') then
          ABox := cgbBorderBox;

      11:
        if AToken.CompareText('padding-box') then
          ABox := cgbPaddingBox
        else
        if AToken.CompareText('content-box') then
          ABox := cgbContentBox;
    end;
    Result := (ABox <> cgbDefault);
  end;

  function TryParseLengthToken(const AToken: TValuePUtf8Char; out ALength: TSvgLength): Boolean;
  var
    Temp: TValuePUtf8Char;
  begin
    Temp := AToken;
    Temp.Trim;
    Temp.TrimEnd;
    if (Temp.Len = 0) then
      Exit(False);

    ALength := TSvgLength.ParseAndSkip(Temp);
    // Reject 'auto' and any unconsumed trailing characters
    Result := (Temp.Len = 0) and (not ALength.IsAuto);
  end;

  function ClassifyPosToken(const AToken: TValuePUtf8Char; out ALength: TSvgLength): TPosTokenKind;
  begin
    Result := pkInvalid;
    case AToken.Len of
      3:
        if AToken.CompareText('top') then
          Result := pkTop;

      4:
        if AToken.CompareText('left') then
          Result := pkLeft;

      5:
        if AToken.CompareText('right') then
          Result := pkRight;

      6:
        if AToken.CompareText('center') then
          Result := pkCenter
        else
        if AToken.CompareText('bottom') then
          Result := pkBottom;
    end;

    if (Result = pkInvalid) and TryParseLengthToken(AToken, ALength) then
      Result := pkLength
    else
      ALength := TSvgLength.Create(0, suPx);
  end;

  function CoordFromKeyword(AKind: TPosTokenKind): TSvgClipPositionCoord;
  begin
    case AKind of
      pkLeft, pkTop:
        begin
          Result.Edge := cpeStart;
          Result.Offset := TSvgLength.Create(0, suPercent);
        end;

      pkRight, pkBottom:
        begin
          Result.Edge := cpeEnd;
          Result.Offset := TSvgLength.Create(0, suPercent);
        end;
    else // pkCenter
      Result.Edge := cpeStart;
      Result.Offset := TSvgLength.Create(50, suPercent);
    end;
  end;

  function CoordFromEdgeOffset(AKind: TPosTokenKind; const AOffset: TSvgLength): TSvgClipPositionCoord;
  begin
    if AKind in [pkRight, pkBottom] then
      Result.Edge := cpeEnd
    else
      Result.Edge := cpeStart;
    Result.Offset := AOffset;
  end;

  function TryParsePosition(const ATokens: array of TValuePUtf8Char; AStartIdx, ACount: integer;
    out ACenterX, ACenterY: TSvgClipPositionCoord): Boolean;
  var
    Kinds: array[0..3] of TPosTokenKind;
    Lengths: array[0..3] of TSvgLength;
    TmpKind: TPosTokenKind;
    i: integer;
  begin
    Result := False;
    if (ACount < 1) or (ACount > 4) then
      Exit;

    for i := 0 to ACount - 1 do
    begin
      Kinds[i] := ClassifyPosToken(ATokens[AStartIdx + i], Lengths[i]);
      if (Kinds[i] = pkInvalid) then
        Exit;
    end;

    // Default to center (50% 50%)
    ACenterX := CoordFromKeyword(pkCenter);
    ACenterY := CoordFromKeyword(pkCenter);

    case ACount of
      1:
        begin
          case Kinds[0] of
            pkLeft, pkRight, pkCenter:
              ACenterX := CoordFromKeyword(Kinds[0]);

            pkTop, pkBottom:
              ACenterY := CoordFromKeyword(Kinds[0]);

            pkLength:
              begin
                ACenterX.Edge := cpeStart;
                ACenterX.Offset := Lengths[0];
              end;
          else
            Exit;
          end;
          Result := True;
        end;

      2:
        begin
          if (Kinds[0] <> pkLength) and (Kinds[1] <> pkLength) then
          begin
            // Two keywords may appear in either order (e.g. 'top left' or 'left top')
            if (Kinds[0] in [pkTop, pkBottom]) or (Kinds[1] in [pkLeft, pkRight]) then
            begin
              TmpKind := Kinds[0];
              Kinds[0] := Kinds[1];
              Kinds[1] := TmpKind;
            end;
            if (not (Kinds[0] in [pkLeft, pkCenter, pkRight])) or
               (not (Kinds[1] in [pkTop, pkCenter, pkBottom])) then
              Exit;
            ACenterX := CoordFromKeyword(Kinds[0]);
            ACenterY := CoordFromKeyword(Kinds[1]);
            Result := True;
          end else
          begin
            // When at least one value is a length/percentage, horizontal must be first and vertical second
            if (not (Kinds[0] in [pkLeft, pkCenter, pkRight, pkLength])) or
               (not (Kinds[1] in [pkTop, pkCenter, pkBottom, pkLength])) then
              Exit;

            if (Kinds[0] = pkLength) then
            begin
              ACenterX.Edge := cpeStart;
              ACenterX.Offset := Lengths[0];
            end else
              ACenterX := CoordFromKeyword(Kinds[0]);

            if (Kinds[1] = pkLength) then
            begin
              ACenterY.Edge := cpeStart;
              ACenterY.Offset := Lengths[1];
            end else
              ACenterY := CoordFromKeyword(Kinds[1]);

            Result := True;
          end;
        end;

      3:
        begin
          // 3-value syntax: (<edge> <offset> <keyword>) or (<keyword> <edge> <offset>)
          if (Kinds[1] = pkLength) then
          begin
            if (Kinds[0] in [pkLeft, pkRight]) and (Kinds[2] in [pkTop, pkBottom, pkCenter]) then
            begin
              ACenterX := CoordFromEdgeOffset(Kinds[0], Lengths[1]);
              ACenterY := CoordFromKeyword(Kinds[2]);
              Result := True;
            end else
            if (Kinds[0] in [pkTop, pkBottom]) and (Kinds[2] in [pkLeft, pkRight, pkCenter]) then
            begin
              ACenterY := CoordFromEdgeOffset(Kinds[0], Lengths[1]);
              ACenterX := CoordFromKeyword(Kinds[2]);
              Result := True;
            end;
          end else
          if (Kinds[2] = pkLength) then
          begin
            if (Kinds[1] in [pkLeft, pkRight]) and (Kinds[0] in [pkTop, pkBottom, pkCenter]) then
            begin
              ACenterX := CoordFromEdgeOffset(Kinds[1], Lengths[2]);
              ACenterY := CoordFromKeyword(Kinds[0]);
              Result := True;
            end else
            if (Kinds[1] in [pkTop, pkBottom]) and (Kinds[0] in [pkLeft, pkRight, pkCenter]) then
            begin
              ACenterY := CoordFromEdgeOffset(Kinds[1], Lengths[2]);
              ACenterX := CoordFromKeyword(Kinds[0]);
              Result := True;
            end;
          end;
        end;

      4:
        begin
          // 4-value syntax: (<edge1> <offset1> <edge2> <offset2>)
          if (Kinds[1] <> pkLength) or (Kinds[3] <> pkLength) then
            Exit;

          if (Kinds[0] in [pkLeft, pkRight]) and (Kinds[2] in [pkTop, pkBottom]) then
          begin
            ACenterX := CoordFromEdgeOffset(Kinds[0], Lengths[1]);
            ACenterY := CoordFromEdgeOffset(Kinds[2], Lengths[3]);
            Result := True;
          end else
          if (Kinds[0] in [pkTop, pkBottom]) and (Kinds[2] in [pkLeft, pkRight]) then
          begin
            ACenterY := CoordFromEdgeOffset(Kinds[0], Lengths[1]);
            ACenterX := CoordFromEdgeOffset(Kinds[2], Lengths[3]);
            Result := True;
          end;
        end;
    end;
  end;

  function TryParseShapeRadius(const AToken: TValuePUtf8Char; out ARadius: TSvgClipRadius): Boolean;
  var
    RadiusLen: TSvgLength;
  begin
    Result := False;
    ARadius.Kind := crkClosestSide;
    ARadius.Value := TSvgLength.Create(0, suPx);

    // <shape-radius> = closest-side | farthest-side | <length-percentage [0,inf]>
    if AToken.CompareText('closest-side') then
    begin
      ARadius.Kind := crkClosestSide;
      Result := True;
    end else
    if AToken.CompareText('farthest-side') then
    begin
      ARadius.Kind := crkFarthestSide;
      Result := True;
    end else
    if TryParseLengthToken(AToken, RadiusLen) and (RadiusLen.Value >= 0) then
    begin
      ARadius.Kind := crkLength;
      ARadius.Value := RadiusLen;
      Result := True;
    end;
  end;

  function TryParseRectEdge(const AToken: TValuePUtf8Char; out ALength: TSvgLength): Boolean;
  begin
    if AToken.CompareText('auto') then
    begin
      ALength := TSvgLength.Create(suAuto);
      Result := True;
    end else
      Result := TryParseLengthToken(AToken, ALength);
  end;

  function TryParseBorderRadius(const ATokens: array of TValuePUtf8Char; AStartIdx, ACount: integer;
    out ABorderRadius: TSvgClipBorderRadius): Boolean;
  var
    RxVals, RyVals: array[0..3] of TSvgLength;
    RxCount, RyCount: integer;
    SeenSlash: Boolean;
    i: integer;
    Tok, BeforeSlash, AfterSlash: TValuePUtf8Char;
    SlashPtr: PUtf8Char;
    LenVal: TSvgLength;

    function AppendRadius(const APart: TValuePUtf8Char; AIsVertical: Boolean): Boolean;
    begin
      Result := False;
      if (not TryParseLengthToken(APart, LenVal)) or (LenVal.Value < 0) then
        Exit;

      if AIsVertical then
      begin
        if (RyCount >= 4) then
          Exit;
        RyVals[RyCount] := LenVal;
        Inc(RyCount);
      end else
      begin
        if (RxCount >= 4) then
          Exit;
        RxVals[RxCount] := LenVal;
        Inc(RxCount);
      end;
      Result := True;
    end;

    procedure ExpandFour(const AVals: array of TSvgLength; AValCount: integer;
      out ADest: TSvgClipCornerRadii);
    begin
      case AValCount of
        1:
          begin
            ADest[ccTopLeft] :=     AVals[0];
            ADest[ccTopRight] :=    AVals[0];
            ADest[ccBottomRight] := AVals[0];
            ADest[ccBottomLeft] :=  AVals[0];
          end;

        2:
          begin
            ADest[ccTopLeft] :=     AVals[0];
            ADest[ccTopRight] :=    AVals[1];
            ADest[ccBottomRight] := AVals[0];
            ADest[ccBottomLeft] :=  AVals[1];
          end;

        3:
          begin
            ADest[ccTopLeft] :=     AVals[0];
            ADest[ccTopRight] :=    AVals[1];
            ADest[ccBottomRight] := AVals[2];
            ADest[ccBottomLeft] :=  AVals[1];
          end;

        4:
          begin
            ADest[ccTopLeft] :=     AVals[0];
            ADest[ccTopRight] :=    AVals[1];
            ADest[ccBottomRight] := AVals[2];
            ADest[ccBottomLeft] :=  AVals[3];
          end;
      end;
    end;

  begin
    ABorderRadius := Default(TSvgClipBorderRadius);
    Result := False;
    if (ACount < 1) then
      Exit;

    RxCount := 0;
    RyCount := 0;
    SeenSlash := False;

    for i := 0 to ACount - 1 do
    begin
      Tok := ATokens[AStartIdx + i];
      SlashPtr := Tok.Pos('/');
      if (SlashPtr <> nil) then
      begin

        if SeenSlash then
          Exit; // Multiple '/' separators

        BeforeSlash.Text := Tok.Text;
        BeforeSlash.Len := SlashPtr - Tok.Text;
        if (BeforeSlash.Len > 0) then
          if not AppendRadius(BeforeSlash, False) then
            Exit;

        SeenSlash := True;

        AfterSlash.Text := SlashPtr + 1;
        AfterSlash.Len := Tok.Len - (SlashPtr - Tok.Text) - 1;
        if (AfterSlash.Len > 0) then
        begin
          if (AfterSlash.Pos('/') <> nil) then
            Exit; // Multiple '/' in same token
          if not AppendRadius(AfterSlash, True) then
            Exit;
        end;

      end else
      begin
        if not AppendRadius(Tok, SeenSlash) then
          Exit;
      end;
    end;

    if (RxCount < 1) then
      Exit;
    if SeenSlash and (RyCount < 1) then
      Exit;

    ExpandFour(RxVals, RxCount, ABorderRadius.RadiusX);
    if SeenSlash then
      ExpandFour(RyVals, RyCount, ABorderRadius.RadiusY)
    else
      ABorderRadius.RadiusY := ABorderRadius.RadiusX;

    ABorderRadius.HasRadius := True;
    Result := True;
  end;

  function TryParsePolygon(AInner: TValuePUtf8Char; out AFillRule: TSvgClipFillRule;
    out APoints: TSvgClipPolygonPoints): Boolean;
  var
    Rem, Seg, TokX, TokY: TValuePUtf8Char;
    CommaPtr: PUtf8Char;
    IsFirst, HasMore: Boolean;
    Count: integer;
    Pt: TSvgClipPolygonPoint;
  begin
    AFillRule := cfrNonZero;
    APoints := nil;
    Result := False;

    Rem := AInner;
    Rem.Trim;
    Rem.TrimEnd;
    if (Rem.Len = 0) then
      Exit;

    Count := 0;
    IsFirst := True;
    HasMore := True;

    while HasMore do
    begin
      CommaPtr := Rem.Pos(',');
      if (CommaPtr <> nil) then
      begin
        Seg.Text := Rem.Text;
        Seg.Len := CommaPtr - Rem.Text;
        Rem.Skip((CommaPtr - Rem.Text) + 1);
      end else
      begin
        Seg := Rem;
        HasMore := False;
      end;

      Seg.Trim;
      Seg.TrimEnd;
      if (Seg.Len = 0) then
        Exit; // Leading, trailing, or consecutive comma

      if IsFirst then
      begin
        IsFirst := False;
        if Seg.CompareText('nonzero') then
        begin
          if not HasMore then
            Exit; // Missing vertices after fill-rule
          AFillRule := cfrNonZero;
          continue;
        end else
        if Seg.CompareText('evenodd') then
        begin
          if not HasMore then
            Exit; // Missing vertices after fill-rule
          AFillRule := cfrEvenOdd;
          continue;
        end;
      end;

      TokX := Seg.Split(sWhiteSpaceSeparators, True);
      Seg.Trim;
      if (Seg.Len = 0) then
        Exit; // Missing Y coordinate

      TokY := Seg.Split(sWhiteSpaceSeparators, True);
      Seg.Trim;
      if (Seg.Len > 0) then
        Exit; // Extra token in coordinate pair

      if not TryParseLengthToken(TokX, Pt.X) then
        Exit;
      if not TryParseLengthToken(TokY, Pt.Y) then
        Exit;

      if (Count >= Length(APoints)) then
        SetLength(APoints, Max(8, Length(APoints) * 2));
      APoints[Count] := Pt;
      Inc(Count);
    end;

    if (Count < 1) then
      Exit;

    SetLength(APoints, Count);
    Result := True;
  end;

  function FindClosingParen(const AText: TValuePUtf8Char): PUtf8Char;
  var
    p, EndPtr: PUtf8Char;
    QuoteChar: Utf8Char;
  begin
    Result := nil;
    p := AText.Text;
    EndPtr := AText.Text + AText.Len;
    QuoteChar := #0;

    while (p < EndPtr) do
    begin
      if (QuoteChar = #0) then
      begin
        if (p^ = '''') or (p^ = '"') then
          QuoteChar := p^
        else
        if (p^ = ')') then
          Exit(p);
      end else
      begin
        if (p^ = '\') then
          Inc(p) // Skip escaped character inside string
        else
        if (p^ = QuoteChar) then
          QuoteChar := #0;
      end;
      Inc(p);
    end;
  end;

  function TryParsePath(AInner: TValuePUtf8Char; out AFillRule: TSvgClipFillRule;
    out APathData: UTF8String): Boolean;
  var
    Rem, RuleTok: TValuePUtf8Char;
    CommaPtr: PUtf8Char;
    QuoteChar: Utf8Char;
    i: integer;
  begin
    AFillRule := cfrNonZero;
    APathData := '';
    Result := False;

    Rem := AInner;
    Rem.Trim;
    Rem.TrimEnd;
    if (Rem.Len = 0) then
      Exit;

    // Optional <fill-rule>, before quoted <string>
    if (Rem.Text^ <> '''') and (Rem.Text^ <> '"') then
    begin
      CommaPtr := Rem.Pos(',');
      if (CommaPtr = nil) then
        Exit;

      RuleTok.Text := Rem.Text;
      RuleTok.Len := CommaPtr - Rem.Text;
      RuleTok.Trim;
      RuleTok.TrimEnd;

      if RuleTok.CompareText('nonzero') then
        AFillRule := cfrNonZero
      else
      if RuleTok.CompareText('evenodd') then
        AFillRule := cfrEvenOdd
      else
        Exit;

      Rem.Skip((CommaPtr - Rem.Text) + 1);
      Rem.Trim;
      if (Rem.Len = 0) or ((Rem.Text^ <> '''') and (Rem.Text^ <> '"')) then
        Exit;
    end;

    QuoteChar := Rem.Text^;
    if (Rem.Len < 2) or (Rem.Text[Rem.Len - 1] <> QuoteChar) then
      Exit;

    // Ensure no unescaped closing quote appears before the final character
    i := 1;
    while (i < Rem.Len - 1) do
    begin
      if (Rem.Text[i] = '\') and (i + 1 < Rem.Len - 1) then
        Inc(i)
      else
      if (Rem.Text[i] = QuoteChar) then
        Exit;
      Inc(i);
    end;

    SetString(APathData, Rem.Text + 1, Rem.Len - 2);
    Result := True;
  end;

  function TryMatchShapePrefix(var AText: TValuePUtf8Char; out AKind: TSvgClipShapeKind): Boolean;
  begin
    AKind := cskNone;
    if AText.StartsText('circle(', True) then
      AKind := cskCircle
    else
    if AText.StartsText('ellipse(', True) then
      AKind := cskEllipse
    else
    if AText.StartsText('rect(', True) then
      AKind := cskRect
    else
    if AText.StartsText('inset(', True) then
      AKind := cskInset
    else
    if AText.StartsText('xywh(', True) then
      AKind := cskXywh
    else
    if AText.StartsText('polygon(', True) then
      AKind := cskPolygon
    else
    if AText.StartsText('path(', True) then
      AKind := cskPath;
    Result := (AKind <> cskNone);
  end;

var
  s, Token, Inner: TValuePUtf8Char;
  ClosePtr: PUtf8Char;
  ShapeKind: TSvgClipShapeKind;
  GeomBox: TSvgClipGeometryBox;
  HasGeomBox: Boolean;
  Tokens: array[0..13] of TValuePUtf8Char; // Up to 4 edges/insets/xywh + 'round' + 4 rx + '/' + 4 ry = 14 tokens
  TokenCount, Idx, InsetCount: integer;
  Radius, RadiusX, RadiusY: TSvgClipRadius;
  CenterX, CenterY: TSvgClipPositionCoord;
  RectShape: TSvgClipRectShape;
  XywhShape: TSvgClipXywhShape;
  InsetVals: array[0..3] of TSvgLength;
  PolyFillRule: TSvgClipFillRule;
  PolyPoints: TSvgClipPolygonPoints;
  PathStr: UTF8String;
begin
  AShape := TSvgClipShape.None;
  Result := False;

  s := AStr;
  s.Trim;
  s.TrimEnd;
  if (s.Len = 0) then
    Exit;

  GeomBox := cgbDefault;
  HasGeomBox := False;

  // Optional leading <geometry-box> before <basic-shape>(...), or standalone <geometry-box>
  if not TryMatchShapePrefix(s, ShapeKind) then
  begin
    Token := s.Split(sWhiteSpaceSeparators, True);
    if not TryParseGeometryBox(Token, GeomBox) then
      Exit;
    HasGeomBox := True;
    s.Trim;
    if (s.Len = 0) then
    begin
      AShape.Kind := cskGeometryBox;
      AShape.GeometryBox := GeomBox;
      Exit(True);
    end;
    if not TryMatchShapePrefix(s, ShapeKind) then
      Exit;
  end;

  // Find closing ')' of <basic-shape>(...) (respecting quoted strings for path(...))
  ClosePtr := FindClosingParen(s);
  if (ClosePtr = nil) then
    Exit;

  Inner.Text := s.Text;
  Inner.Len := ClosePtr - s.Text;

  // Advance past ')' and parse optional trailing <geometry-box>
  s.Skip((ClosePtr - s.Text) + 1);
  s.Trim;
  s.TrimEnd;
  if (s.Len > 0) then
  begin
    if HasGeomBox then
      Exit; // Duplicate <geometry-box>
    if not TryParseGeometryBox(s, GeomBox) then
      Exit;
  end;

  // Handle polygon(...) directly since it is comma-separated with arbitrary vertex count
  if (ShapeKind = cskPolygon) then
  begin
    if not TryParsePolygon(Inner, PolyFillRule, PolyPoints) then
      Exit;

    AShape.Kind := cskPolygon;
    AShape.GeometryBox := GeomBox;
    AShape.FillRule := PolyFillRule;
    AShape.PolygonPoints := PolyPoints;
    Exit(True);
  end;

  // Handle path(...) directly since it contains a quoted SVG path data string
  if (ShapeKind = cskPath) then
  begin
    if not TryParsePath(Inner, PolyFillRule, PathStr) then
      Exit;

    AShape.Kind := cskPath;
    AShape.GeometryBox := GeomBox;
    AShape.FillRule := PolyFillRule;
    AShape.PathData := PathStr;
    Exit(True);
  end;

  // Initialize common defaults per CSS Shapes 1 §2.2:
  //   circle( closest-side at 50% 50% )
  //   ellipse( closest-side closest-side at 50% 50% )
  Radius.Kind := crkClosestSide;
  Radius.Value := TSvgLength.Create(0, suPx);
  RadiusX := Radius;
  RadiusY := Radius;
  CenterX.Edge := cpeStart;
  CenterX.Offset := TSvgLength.Create(50, suPercent);
  CenterY.Edge := cpeStart;
  CenterY.Offset := TSvgLength.Create(50, suPercent);
  RectShape := Default(TSvgClipRectShape);
  XywhShape := Default(TSvgClipXywhShape);

  // Tokenize inner arguments of <basic-shape>(...)
  Inner.Trim;
  Inner.TrimEnd;
  TokenCount := 0;
  while (Inner.Len > 0) do
  begin
    if (TokenCount > High(Tokens)) then
      Exit; // Too many tokens
    Token := Inner.Split(sWhiteSpaceSeparators, True);
    if (Token.Len > 0) then
    begin
      Tokens[TokenCount] := Token;
      Inc(TokenCount);
    end;
    Inner.Trim;
  end;

  Idx := 0;
  case ShapeKind of
    cskCircle:
      begin
        if (Idx < TokenCount) and (not Tokens[Idx].CompareText('at')) then
        begin
          if not TryParseShapeRadius(Tokens[Idx], Radius) then
            Exit; // Invalid radius (e.g., negative length or unknown keyword)
          Inc(Idx);
        end;

        if (Idx < TokenCount) then
        begin
          if not Tokens[Idx].CompareText('at') then
            Exit;
          Inc(Idx);

          if not TryParsePosition(Tokens, Idx, TokenCount - Idx, CenterX, CenterY) then
            Exit;
        end;
      end;

    cskEllipse:
      begin
        // Per CSS Shapes 1 §2.2: ellipse( [ <shape-radius>{2} ]? [ at <position> ]? )
        // Either 0 radii (both default to closest-side) or 2 radii (rx ry) must be supplied.
        if (Idx < TokenCount) and (not Tokens[Idx].CompareText('at')) then
        begin
          if (Idx + 1 >= TokenCount) then
            Exit; // Missing second radius
          if not TryParseShapeRadius(Tokens[Idx], RadiusX) then
            Exit;
          Inc(Idx);
          if Tokens[Idx].CompareText('at') then
            Exit; // Only 1 radius supplied before 'at'
          if not TryParseShapeRadius(Tokens[Idx], RadiusY) then
            Exit;
          Inc(Idx);
        end;

        if (Idx < TokenCount) then
        begin
          if not Tokens[Idx].CompareText('at') then
            Exit;
          Inc(Idx);

          if not TryParsePosition(Tokens, Idx, TokenCount - Idx, CenterX, CenterY) then
            Exit;
        end;
      end;

    cskRect:
      begin
        // Per CSS Shapes 1 §2.2: rect( <top> <right> <bottom> <left> [ round <border-radius> ]? )
        if (TokenCount < 4) then
          Exit;

        if not TryParseRectEdge(Tokens[0], RectShape.Top) then
          Exit;
        if not TryParseRectEdge(Tokens[1], RectShape.Right) then
          Exit;
        if not TryParseRectEdge(Tokens[2], RectShape.Bottom) then
          Exit;
        if not TryParseRectEdge(Tokens[3], RectShape.Left) then
          Exit;

        Idx := 4;
        if (Idx < TokenCount) then
        begin
          if not Tokens[Idx].CompareText('round') then
            Exit;
          Inc(Idx);

          if not TryParseBorderRadius(Tokens, Idx, TokenCount - Idx, RectShape.BorderRadius) then
            Exit;
        end;
      end;

    cskInset:
      begin
        // Per CSS Shapes 1 §2.2: inset( <length-percentage>{1,4} [ round <border-radius> ]? )
        InsetCount := 0;
        while (Idx < TokenCount) and (not Tokens[Idx].CompareText('round')) do
        begin
          if (InsetCount >= 4) then
            Exit; // Too many inset values (max 4)
          if not TryParseLengthToken(Tokens[Idx], InsetVals[InsetCount]) then
            Exit;
          Inc(InsetCount);
          Inc(Idx);
        end;

        if (InsetCount < 1) then
          Exit; // At least 1 inset value is required

        // Expand 1..4 values per CSS margin/padding shorthand rules
        case InsetCount of
          1:
            begin
              RectShape.Top :=    InsetVals[0];
              RectShape.Right :=  InsetVals[0];
              RectShape.Bottom := InsetVals[0];
              RectShape.Left :=   InsetVals[0];
            end;
          2:
            begin
              RectShape.Top :=    InsetVals[0];
              RectShape.Right :=  InsetVals[1];
              RectShape.Bottom := InsetVals[0];
              RectShape.Left :=   InsetVals[1];
            end;
          3:
            begin
              RectShape.Top :=    InsetVals[0];
              RectShape.Right :=  InsetVals[1];
              RectShape.Bottom := InsetVals[2];
              RectShape.Left :=   InsetVals[1];
            end;
          4:
            begin
              RectShape.Top :=    InsetVals[0];
              RectShape.Right :=  InsetVals[1];
              RectShape.Bottom := InsetVals[2];
              RectShape.Left :=   InsetVals[3];
            end;
        end;

        if (Idx < TokenCount) then
        begin
          if not Tokens[Idx].CompareText('round') then
            Exit;
          Inc(Idx);

          if not TryParseBorderRadius(Tokens, Idx, TokenCount - Idx, RectShape.BorderRadius) then
            Exit;
        end;
      end;

    cskXywh:
      begin
        // Per CSS Shapes 1 §2.2: xywh( <length-percentage>{2} <length-percentage [0,inf]>{2} [ round <border-radius> ]? )
        if (TokenCount < 4) then
          Exit;

        if not TryParseLengthToken(Tokens[0], XywhShape.X) then
          Exit;
        if not TryParseLengthToken(Tokens[1], XywhShape.Y) then
          Exit;
        if (not TryParseLengthToken(Tokens[2], XywhShape.Width)) or (XywhShape.Width.Value < 0) then
          Exit;
        if (not TryParseLengthToken(Tokens[3], XywhShape.Height)) or (XywhShape.Height.Value < 0) then
          Exit;

        Idx := 4;
        if (Idx < TokenCount) then
        begin
          if not Tokens[Idx].CompareText('round') then
            Exit;
          Inc(Idx);

          if not TryParseBorderRadius(Tokens, Idx, TokenCount - Idx, XywhShape.BorderRadius) then
            Exit;
        end;
      end;
  else
    Exit;
  end;

  AShape.Kind := ShapeKind;
  AShape.GeometryBox := GeomBox;
  case ShapeKind of
    cskCircle:
      begin
        AShape.Circle.Radius := Radius;
        AShape.Circle.CenterX := CenterX;
        AShape.Circle.CenterY := CenterY;
      end;

    cskEllipse:
      begin
        AShape.Ellipse.RadiusX := RadiusX;
        AShape.Ellipse.RadiusY := RadiusY;
        AShape.Ellipse.CenterX := CenterX;
        AShape.Ellipse.CenterY := CenterY;
      end;

    cskRect:
      AShape.Rect := RectShape;

    cskInset:
      AShape.Inset := RectShape;

    cskXywh:
      AShape.Xywh := XywhShape;
  end;
  Result := True;
end;

{$if defined(UNIT_TEST)}
class function TSvgClipShape.TryParse(const AStr: UTF8String; out AShape: TSvgClipShape): Boolean;
begin
  Result := TryParse(TValuePUtf8Char.FromString(AStr), AShape);
end;
{$ifend}


//------------------------------------------------------------------------------
//
//      TSvgColor
//
//------------------------------------------------------------------------------
class function TSvgColor.Create(AColor: TColor32): TSvgColor;
begin
  Result.FColor := AColor;
  Result.FKind := ckColor;
end;

class function TSvgColor.None: TSvgColor;
begin
  Result.FColor := clNone32;
  Result.FKind := ckNone;
end;


class function TSvgColor.CurrentColor: TSvgColor;
begin
  Result.FColor := clBlack32;
  Result.FKind := ckCurrentColor;
end;

class function TSvgColor.Unset: TSvgColor;
begin
  Result.FColor := clNone32;
  Result.FKind := ckUnspecified;
end;

function TSvgColor.GetIsColor: Boolean;
begin
  Result := (Kind = ckColor);
end;

function TSvgColor.GetIsCurrentColor: Boolean;
begin
  Result := (Kind = ckCurrentColor);
end;

function TSvgColor.GetIsNone: Boolean;
begin
  Result := (Kind = ckNone);
end;

function TSvgColor.GetIsSet: Boolean;
begin
  Result := (Kind <> ckUnspecified);
end;

function TSvgColor.GetIsVisible: Boolean;
begin
  Result := (Kind = ckCurrentColor) or ((Kind = ckColor) and (TColor32Entry(FColor).A <> 0));
end;

class function TSvgColor.TryParse(AColorStr: TValuePUtf8Char; out AColor: TSvgColor): Boolean;

  function TryParseHexByte(out AValue: Byte; Twins: boolean = False): Boolean;
  var
    Lo: Byte;
  begin
    // First digit
    case AColorStr.Text^ of
      '0'..'9': AValue := Ord(AColorStr.Text^) - Ord('0');
      'a'..'f': AValue := Ord(AColorStr.Text^) - Ord('a') + 10;
      'A'..'F': AValue := Ord(AColorStr.Text^) - Ord('A') + 10;
    else
      AValue := 0;
      Exit(False);
    end;
    AColorStr.Skip;

    if Twins then
    begin
      AValue := AValue shl 4 + AValue;
      Exit(True);
    end;

    if (AColorStr.Len = 0) then
      Exit(False);

    // Second digit
    case AColorStr.Text^ of
      '0'..'9': Lo := Ord(AColorStr.Text^) - Ord('0');
      'a'..'f': Lo := Ord(AColorStr.Text^) - Ord('a') + 10;
      'A'..'F': Lo := Ord(AColorStr.Text^) - Ord('A') + 10;
    else
      Exit(False);
    end;
    AValue := AValue shl 4 + Lo;
    AColorStr.Skip;
    Result := True;
  end;

type
  TColorRGB = record
    r, g, b, a: Byte;
  end;

  TColorHSL = record
    h, s, l, a: Single;
  end;
var
  Value: TValuePUtf8Char;
  HasComponentColor: boolean;
  HasComponentAlpha: boolean;
  n: Single;
  ColorRGB: TColorRGB;
  ColorHSL: TColorHSL;
  NamedColor: TColor32;
begin
  AColor := Unset;

  // Trim
  AColorStr.Trim;
  AColorStr.TrimEnd;

  if (AColorStr.Len = 0) then
    Exit(False);

  if (AColorStr.CompareText('none')) then
  begin
    AColor := None;
    Exit(True);
  end;

  if (AColorStr.CompareText('currentcolor')) then
  begin
    AColor := CurrentColor;
    Exit(True);
  end;

  if (AColorStr.Text^ = '#') then
  begin
    AColorStr.Skip;

    case AColorStr.Len of
      3: // RGB -> RRGGBB
        if TryParseHexByte(ColorRGB.r, True) and
           TryParseHexByte(ColorRGB.g, True) and
           TryParseHexByte(ColorRGB.b, True) then
        begin
          AColor := Create(Color32(ColorRGB.r, ColorRGB.g, ColorRGB.b, 255));
          Exit(True);
        end;

      4: // RGBA -> RRGGBBAA
        if TryParseHexByte(ColorRGB.r, True) and
           TryParseHexByte(ColorRGB.g, True) and
           TryParseHexByte(ColorRGB.b, True) and
           TryParseHexByte(ColorRGB.a, True) then
        begin
          AColor := Create(Color32(ColorRGB.r, ColorRGB.g, ColorRGB.b, ColorRGB.a));
          Exit(True);
        end;

      6: // RRGGBB
        if TryParseHexByte(ColorRGB.r) and
           TryParseHexByte(ColorRGB.g) and
           TryParseHexByte(ColorRGB.b) then
        begin
          AColor := Create(Color32(ColorRGB.r, ColorRGB.g, ColorRGB.b, 255));
          Exit(True);
        end;

      8: // RRGGBBAA
        if TryParseHexByte(ColorRGB.r) and
           TryParseHexByte(ColorRGB.g) and
           TryParseHexByte(ColorRGB.b) and
           TryParseHexByte(ColorRGB.a) then
        begin
          AColor := Create(Color32(ColorRGB.r, ColorRGB.g, ColorRGB.b, ColorRGB.a));
          Exit(True);
        end;
    end;
    Exit(False); // Invalid
  end;

  // Smallest possible 'rgb' string is rgb(0,0,0) -> length=10
  // Must be rgb(...) or rgba(...)
  if (AColorStr.Len >= 10) then
  begin
    ColorRGB.a := 255;

    (*
    ** RGB
    *)
    if (AColorStr.StartsText('rgb', True)) then
    begin
      HasComponentAlpha := AColorStr.StartsText('a(', True);
      HasComponentColor := HasComponentAlpha or AColorStr.StartsText('(', True);

      if (HasComponentColor) then
      begin
        ColorRGB.r := 0;
        ColorRGB.g := 0;
        ColorRGB.b := 0;
        ColorRGB.a := 255;
        // R
        Value := AColorStr.Split([' ', ','], True);
        Value.Trim;
        if (not Value.TryToPercentOf(n, 255, True)) then
          Exit(False);
        ColorRGB.r := Clamp(Round(n));

        // G
        Value := AColorStr.Split([' ', ','], True);
        Value.Trim;
        if (not Value.TryToPercentOf(n, 255, True)) then
          Exit(False);
        ColorRGB.g := Clamp(Round(n));

        // B
        Value := AColorStr.Split([' ', ','], True);
        Value.Trim;
        if (not Value.TryToPercentOf(n, 255, True)) then
          Exit(False);
        ColorRGB.b := Clamp(Round(n));

        // A
        Value := AColorStr.Split([' ', ',', '/'], True);
        Value.Trim;
        if (Value.Len > 0) and (Value.TryToPercent(n)) then
          ColorRGB.a := Clamp(Round(n * 255));

        AColor := Create(Color32(ColorRGB.r, ColorRGB.g, ColorRGB.b, ColorRGB.a));
        Exit(True);
      end;

    end else
    (*
    ** HSL
    *)
    if (AColorStr.StartsText('hsl', True)) then
    begin
      HasComponentAlpha := AColorStr.StartsText('a(', True);
      HasComponentColor := HasComponentAlpha or AColorStr.StartsText('(', True);

      if (HasComponentColor) then
      begin
        ColorHSL.h := 0;
        ColorHSL.s := 1;
        ColorHSL.l := 1;
        ColorHSL.a := 1;
        // H
        Value := AColorStr.Split([' ', ','], True);
        Value.Trim;
        if (Value.TryToFloat(ColorHSL.h, True)) then
        begin
          Value.Trim;
          case Value.Len of
            3:
              if (Value.CompareText('rad')) then
                ColorHSL.h := RadToDeg(ColorHSL.h) / 360
              else
                ColorHSL.h := ColorHSL.h / 360; // Default is degrees

            4:
              if (Value.CompareText('grad')) then
                ColorHSL.h := ColorHSL.h / 400
              else
              if (Value.CompareText('turn')) then
                ColorHSL.h := ColorHSL.h
              else
                ColorHSL.h := ColorHSL.h / 360; // Default is degrees
          else
            ColorHSL.h := ColorHSL.h / 360; // Default is degrees
          end;
        end else
          Exit(False);

        // S
        Value := AColorStr.Split([' ', ','], True);
        Value.Trim;
        if (not Value.TryToFloat(ColorHSL.s)) then
          Exit(False);
        ColorHSL.s := ColorHSL.s * 0.01; // Value is always percent (0..100) but '%' is optional

        // L
        Value := AColorStr.Split([' ', ','], True);
        Value.Trim;
        if (not Value.TryToFloat(ColorHSL.l)) then
          Exit(False);
        ColorHSL.l := ColorHSL.l * 0.01;

        // A
        Value := AColorStr.Split([' ', ',', '/'], True);
        Value.Trim;
        if (Value.TryToPercent(n)) then
          ColorHSL.a := n;

        AColor := Create(HSLtoRGB(ColorHSL.h, ColorHSL.s, ColorHSL.l, ColorHSL.a));
        Exit(True);
      end;

    end;
  end;

  if SvgColorNameDictionary.Lookup(AColorStr, NamedColor) then
  begin
    AColor := Create(NamedColor);
    Exit(True);
  end;

  Result := False;
end;

class function TSvgColor.Parse(AColorStr: TValuePUtf8Char): TSvgColor;
begin
  if not TryParse(AColorStr, Result) then
    Result := None;
end;

procedure TSvgColor.SetColor(const Value: TColor32);
begin
  FColor := Value;
end;

function TSvgColor.ToColor32: TColor32;
begin
  if (IsNone) then
    Result := clNone32
  else
    Result := FColor;
end;

{$if defined(UNIT_TEST)}
class function TSvgColor.TryParse(const AStr: UTF8String; out AColor: TSvgColor): Boolean;
begin
  Result := TryParse(TValuePUtf8Char.FromString(AStr), AColor);
end;

class function TSvgColor.Parse(const AStr: UTF8String): TSvgColor;
begin
  Result := Parse(TValuePUtf8Char.FromString(AStr));
end;
{$ifend}


//------------------------------------------------------------------------------
//
//      TSvgPreserveAspectRatio
//
//------------------------------------------------------------------------------
class function TSvgPreserveAspectRatio.Default: TSvgPreserveAspectRatio;
begin
  Result.Align := saXMidYMid;
  Result.MeetOrSlice := msMeet;
end;

class function TSvgPreserveAspectRatio.Parse(AValue: TValuePUtf8Char): TSvgPreserveAspectRatio;
var
  Align: TValuePUtf8Char;
begin
  Result := Default;

  AValue.Trim;
  if (AValue.Len = 0) then
    exit;

  Align := AValue.Split(' ', True);

  case Align.Text^ of
    'n', 'N':
      if Align.CompareText('none') then
        Result.Align := saNone;

    'x', 'X':
      if (Align.Len = 8) then
      begin
        case Align.Text[2] of
          'i': // xmi*
            case Align.Text[7] of
              'd', 'D':
                if Align.CompareText('xminymid') then
                  Result.Align := saXMinYMid
                else
                if Align.CompareText('xmidymid') then
                  Result.Align := saXMidYMid;
              'n', 'N':
                if Align.CompareText('xminymin') then
                  Result.Align := saXMinYMin
                else
                if Align.CompareText('xmidymin') then
                  Result.Align := saXMidYMin;
              'x', 'X':
                if Align.CompareText('xminymax') then
                  Result.Align := saXMinYMax
                else
                if Align.CompareText('xmidymax') then
                  Result.Align := saXMidYMax;
            end;
          'a': //xmaxym??
            case Align.Text[7] of
              'd', 'D':
                if Align.CompareText('xmaxymid') then
                  Result.Align := saXMaxYMid;
              'n', 'N':
                if Align.CompareText('xmaxymin') then
                  Result.Align := saXMaxYMin;
              'x', 'X':
                if Align.CompareText('xmaxymax') then
                  Result.Align := saXMaxYMax;
            end;
        end;

      end;
  end;

  if AValue.CompareText('slice') then
    Result.MeetOrSlice := msSlice
  else
  if AValue.CompareText('meet') then
    Result.MeetOrSlice := msMeet;
end;

{ TFloatMatrixHelper }

class operator TFloatMatrixHelper.Multiply(const Left, Right: TFloatMatrixHelper): TFloatMatrixHelper;
begin
  Result.Matrix := Mult(Right.Matrix, Left.Matrix);
end;

class operator TFloatMatrixHelper.Multiply(const Left: TFloatMatrixHelper; const Right: TFloatMatrix): TFloatMatrixHelper;
begin
  Result.Matrix := Mult(Right, Left.Matrix);
end;

function TFloatMatrixHelper.Determinant: TFloat;
begin
  Result := GR32_Transforms.Determinant(Matrix);
end;

function TFloatMatrixHelper.GetScale: Single;
var
  Det: Single;
begin
  Det := Matrix[0, 0] * Matrix[1, 1] - Matrix[0, 1] * Matrix[1, 0];
  Result := FastSqrtBab1(Abs(Det));
end;

function TFloatMatrixHelper.GetScaleSqr: Single;
var
  Det: Single;
begin
  Det := Matrix[0, 0] * Matrix[1, 1] - Matrix[0, 1] * Matrix[1, 0];
  Result := Abs(Det);
end;

function TFloatMatrixHelper.GetScaleX: Single;
begin
  Result := Matrix[0, 0];
end;

function TFloatMatrixHelper.GetScaleXY: Single;
begin
  Result := FastSqrtBab1(Matrix[0, 0] * Matrix[0, 0] + Matrix[1, 1] * Matrix[1, 1]);
end;

function TFloatMatrixHelper.GetScaleXYSqr: Single;
begin
  Result := Matrix[0, 0] * Matrix[0, 0] + Matrix[1, 1] * Matrix[1, 1];
end;

function TFloatMatrixHelper.GetScaleY: Single;
begin
  Result := Matrix[1, 1];
end;

procedure TFloatMatrixHelper.Invert;
begin
  GR32_Transforms.Invert(Matrix);
end;

function TFloatMatrixHelper.IsAxisAligned: boolean;
begin
  Result := (Abs(Matrix[0, 1]) < 1e-5) and
            (Abs(Matrix[1, 0]) < 1e-5) and
            (Matrix[0, 0] > 0) and
            (Matrix[1, 1] > 0);
end;

function TFloatMatrixHelper.IsIdentity: boolean;
begin
  Result := IsIdentityMatrix(Matrix);
end;

function TFloatMatrixHelper.IsSimilarity(const Epsilon: Single): boolean;
var
  Col0Sq, Col1Sq, MaxSq, Dot: Single;
begin
  // A 2D affine matrix is a similarity transform (uniform scale + rotation/reflection
  // + translation, with zero shear and zero anisotropic scale) iff its two column
  // vectors have equal non-zero length and are orthogonal.
  Col0Sq := Matrix[0, 0] * Matrix[0, 0] + Matrix[0, 1] * Matrix[0, 1];
  if (Col0Sq <= 1e-6) then
  begin
    Result := False;
    Exit;
  end;

  Col1Sq := Matrix[1, 0] * Matrix[1, 0] + Matrix[1, 1] * Matrix[1, 1];
  if (Col0Sq >= Col1Sq) then
    MaxSq := Col0Sq
  else
    MaxSq := Col1Sq;

  if (Abs(Col0Sq - Col1Sq) > Epsilon * MaxSq) then
  begin
    Result := False;
    Exit;
  end;

  Dot := Matrix[0, 0] * Matrix[1, 0] + Matrix[0, 1] * Matrix[1, 1];
  Result := (Abs(Dot) <= Epsilon * Col0Sq);
end;

class operator TFloatMatrixHelper.Multiply(const Left: TFloatMatrix; const Right: TFloatMatrixHelper): TFloatMatrix;
begin
  Result := Mult(Right.Matrix, Left);
end;

procedure TFloatMatrixHelper.Rotate(Alpha: TFloat);
begin
  RotateRad(DegToRad(Alpha));
end;

procedure TFloatMatrixHelper.RotateRad(Alpha: TFloat);
var
  S, C: TFloat;
  M: TFloatMatrix;
begin
  GR32_Math.SinCos(Alpha, S, C);

  M := IdentityMatrix;
  M[0, 0] := C;   M[1, 0] := -S;
  M[0, 1] := S;   M[1, 1] := C;
  Matrix := Mult(M, Matrix);
end;

procedure TFloatMatrixHelper.Rotate(Cx, Cy, Alpha: TFloat);
begin
  RotateRad(Cx, Cy, DegToRad(Alpha));
end;

procedure TFloatMatrixHelper.RotateRad(Cx, Cy, Alpha: TFloat);
var
  S, C: TFloat;
  M: TFloatMatrix;
begin
  if (Cx <> 0) or (Cy <> 0) then
    Translate(-Cx, -Cy);

  GR32_Math.SinCos(Alpha, S, C);

  M := IdentityMatrix;
  M[0, 0] := C;   M[1, 0] := -S;
  M[0, 1] := S;   M[1, 1] := C;
  Matrix := Mult(M, Matrix);

  if (Cx <> 0) or (Cy <> 0) then
    Translate(Cx, Cy);
end;

procedure TFloatMatrixHelper.Scale(Sx, Sy: TFloat);
var
  M: TFloatMatrix;
begin
  M := IdentityMatrix;
  M[0, 0] := Sx;
  M[1, 1] := Sy;
  Matrix := Mult(M, Matrix);
end;

procedure TFloatMatrixHelper.Scale(Value: TFloat);
var
  M: TFloatMatrix;
begin
  M := IdentityMatrix;
  M[0, 0] := Value;
  M[1, 1] := Value;
  Matrix := Mult(M, Matrix);
end;

procedure TFloatMatrixHelper.Skew(Fx, Fy: TFloat);
var
  M: TFloatMatrix;
begin
  M := IdentityMatrix;
  M[1, 0] := Fx;
  M[0, 1] := Fy;
  Matrix := Mult(M, Matrix);
end;

procedure TFloatMatrixHelper.Translate(Dx, Dy: TFloat);
var
  M: TFloatMatrix;
begin
  M := IdentityMatrix;
  M[2, 0] := Dx;
  M[2, 1] := Dy;
  Matrix := Mult(M, Matrix);
end;

function TFloatMatrixHelper.TransformPoint(const P: TFloatPoint): TFloatPoint;
begin
  Result.X := Matrix[0,0] * P.X + Matrix[1,0] * P.Y + Matrix[2,0];
  Result.Y := Matrix[0,1] * P.X + Matrix[1,1] * P.Y + Matrix[2,1];
end;

function TFloatMatrixHelper.TransformRect(const r: TFloatRect): TFloatRect;

  function DoTransform(X, Y: Single): TFloatPoint;
  begin
    Result.X := Matrix[0,0] * X + Matrix[1,0] * Y + Matrix[2,0];
    Result.Y := Matrix[0,1] * X + Matrix[1,1] * Y + Matrix[2,1];
  end;

var
  Pts: array[0..3] of TFloatPoint;
  i: integer;
begin
  Pts[0] := DoTransform(r.Left, r.Top);
  Pts[1] := DoTransform(r.Right, r.Top);
  Pts[2] := DoTransform(r.Right, r.Bottom);
  Pts[3] := DoTransform(r.Left, r.Bottom);

  Result := FloatRect(Pts[0].X, Pts[0].Y, Pts[0].X, Pts[0].Y);
  for i := 1 to 3 do
  begin
    if Pts[i].X < Result.Left then Result.Left := Pts[i].X;
    if Pts[i].X > Result.Right then Result.Right := Pts[i].X;
    if Pts[i].Y < Result.Top then Result.Top := Pts[i].Y;
    if Pts[i].Y > Result.Bottom then Result.Bottom := Pts[i].Y;
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgViewBox
//
//------------------------------------------------------------------------------
class function TSvgViewBox.Create(AX, AY, AWidth, AHeight: Single): TSvgViewBox;
begin
  Result.X := AX;
  Result.Y := AY;
  Result.Width := AWidth;
  Result.Height := AHeight;
  Result.IsDefined := True;
end;

function TSvgViewBox.IsValid: Boolean;
begin
  Result := IsDefined and (Width > 0) and (Height > 0);
end;

class function TSvgViewBox.Parse(AValue: TValuePUtf8Char): TSvgViewBox;
type
  TValues = array[0..3] of Single;
var
  Value: TValuePUtf8Char;
  Values: TValues;
  i: Integer;
begin
  Result.IsDefined := False;
  Values := Default(TValues);
  AValue.Trim;
  i := 0;
  while (AValue.Len > 0) and (i <= High(Values)) do
  begin
    Value := AValue.Split([' ', ','], True);
    if (Value.Len = 0) then
      exit;
    if (not Value.TryToFloat(Values[i], True)) then
      exit;
    Inc(i);
  end;
  Result := Create(Values[0], Values[1], Values[2], Values[3]);
end;

function TSvgViewBox.GetTransform(const ATargetRect: TFloatRect; const AAspect: TSvgPreserveAspectRatio): TFloatMatrix;
var
  targetW, targetH: Single;
  sx, sy, scale: Single;
  tx, ty: Single;
  helper: TFloatMatrixHelper;
begin
  if not IsValid then
    Exit(IdentityMatrix);

  targetW := ATargetRect.Right - ATargetRect.Left;
  targetH := ATargetRect.Bottom - ATargetRect.Top;

  if (targetW <= 0) or (targetH <= 0) then
    Exit(IdentityMatrix);

  sx := targetW / Width;
  sy := targetH / Height;

  if AAspect.Align = saNone then
  begin
    helper.Matrix := IdentityMatrix;
    helper.Translate(-X, -Y);
    helper.Scale(sx, sy);
    helper.Translate(ATargetRect.Left, ATargetRect.Top);
    Exit(helper.Matrix);
  end;

  if AAspect.MeetOrSlice = msMeet then
    scale := Min(sx, sy)
  else
    scale := Max(sx, sy);

  tx := ATargetRect.Left - X * scale;
  ty := ATargetRect.Top - Y * scale;

  case AAspect.Align of
    saXMidYMin, saXMidYMid, saXMidYMax:
      tx := tx + (targetW - Width * scale) * 0.5;
    saXMaxYMin, saXMaxYMid, saXMaxYMax:
      tx := tx + (targetW - Width * scale);
  end;

  case AAspect.Align of
    saXMinYMid, saXMidYMid, saXMaxYMid:
      ty := ty + (targetH - Height * scale) * 0.5;
    saXMinYMax, saXMidYMax, saXMaxYMax:
      ty := ty + (targetH - Height * scale);
  end;

  helper.Matrix := IdentityMatrix;
  helper.Scale(scale, scale);
  helper.Translate(tx, ty);
  Result := helper.Matrix;
end;

class operator TSvgViewBox.implicit(const ViewBox: TSvgViewBox): TFloatRect;
begin
  Result.Left := ViewBox.X;
  Result.Top := ViewBox.Y;
  Result.Right := ViewBox.X + ViewBox.Width;
  Result.Bottom := ViewBox.Y + ViewBox.Height;
end;

procedure InitializeKeywordDictionaries;
var
  i: integer;
begin
  for i := 0 to High(sColorNames) do
    SvgColorNameDictionary.Add(sColorNames[i].Name, sColorNames[i].Value);

  for i := 0 to High(sBlendModes) do
    SvgBlendModeDictionary.Add(sBlendModes[i].Name, sBlendModes[i].Value);

  for i := 0 to High(sCompositeOperators) do
    SvgCompositeOperatorDictionary.Add(sCompositeOperators[i].Name, sCompositeOperators[i].Value);

  for i := 0 to High(sFeatureKeywords) do
    SvgFeatureKeywordDictionary.Add(sFeatureKeywords[i].Name, sFeatureKeywords[i].Value);
end;

initialization
{$IFDEF FPC}
  SvgFormatSettings := DefaultFormatSettings;
{$ELSE}
  SvgFormatSettings := FormatSettings;
{$ENDIF}
  SvgFormatSettings.DecimalSeparator := '.';

  TSvgLength.DPI := 96.0;

  InitializeKeywordDictionaries;
end.
