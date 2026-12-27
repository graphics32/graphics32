unit GR32.SVG.Tree;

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

// if BENCHMARK_FLATTEN is defined, we count (in SvgVertexCount) how many
// vertices are produced when flattening/rendering a svg document.
// This can be used to tune the flattening/vertex culling algorithms.
{-$define BENCHMARK_FLATTEN}

// Define SVG32_STRICT to strictly enforce SVG1.1 and SVG2 parsing rules.
// If SVG32_STRICT is not defined, we try to be as tolerant as possible when
// parsing the svg.
// Note that SVG32_STRICT was introduced very late, so it mostly isn't
// enforced.
{-$define SVG32_STRICT}

// Define SVG32_CSS21 to interpret the 'clip' property's rect(top, right, bottom, left)
// using CSS 2.1 / modern browser semantics (right measured from left edge, bottom
// measured from top edge). When not defined, SVG 1.1 / CSS 2.0 semantics are used
// (all four values are inward offsets from their respective viewport edges).
{-$define SVG32_CSS21}

uses
  SysUtils, Classes, Generics.Collections,
  GR32, GR32_Transforms, GR32_Polygons, GR32_VectorUtils,
  GR32.SVG.Types,
  GR32.SVG.Path,
  GR32.SVG.Utf8;

type
  TSvgDisplay = (dsInline, dsNone);
  TSvgSpreadMethod = (smPad, smReflect, smRepeat);
  TSvgGradientUnits = (guObjectBoundingBox, guUserSpaceOnUse);

//------------------------------------------------------------------------------
//
//      TSvgMaskType
//
//------------------------------------------------------------------------------
// TSvgMaskType defines how an SVG <mask> element's content is interpreted
// (SVG 2 / CSS Masking Level 1 'mask-type' property):
//
// - mtLuminance:  Mask values are computed from luminance * alpha (default).
// - mtAlpha:      Mask values are taken directly from the alpha channel.
//------------------------------------------------------------------------------
  TSvgMaskType = (mtLuminance, mtAlpha);

//------------------------------------------------------------------------------
//
//      TSvgMarkerUnits
//
//------------------------------------------------------------------------------
// TSvgMarkerUnits defines coordinate scaling modes for SVG <marker> elements:
//
// - muStrokeWidth:     Marker coordinates and dimensions scale with
//                      stroke-width (default).
//
// - muUserSpaceOnUse:  Marker coordinates evaluate directly in user coordinate
//                      space.
//------------------------------------------------------------------------------
type
  TSvgMarkerUnits = (muStrokeWidth, muUserSpaceOnUse);


//------------------------------------------------------------------------------
//
//      TSvgMarkerOrient
//
//------------------------------------------------------------------------------
// TSvgMarkerOrient defines orientation modes for SVG <marker> elements:
//
//  - moAuto:                   Marker automatically rotates to align with path
//                              segment direction vector.
//
//  - moAutoStartReverse:       Start vertex marker rotates 180 degrees relative
//                              to start segment.
//
//  - moAngle:                  Marker rotates by an explicit fixed angle in
//                              degrees (OrientAngle).
//------------------------------------------------------------------------------
type
  TSvgMarkerOrient = (moAuto, moAutoStartReverse, moAngle);


//------------------------------------------------------------------------------
//
//      TSvgFilterInputKind and TSvgFilterInput
//
//------------------------------------------------------------------------------
// TSvgFilterInputKind defines the source kind of an SVG filter primitive input
// surface:
//
//  - fikSourceGraphic:         The input graphic element as rendered prior to
//                              filter execution.
//
//  - fikSourceAlpha:           The alpha channel derived from the input
//                              graphic element.
//
//  - fikBackgroundImage:       The background image canvas under the filtered
//                              element.
//
//  - fikBackgroundAlpha:       The alpha channel derived from the background
//                              image.
//
//  - fikFillPaint:             The paint server or solid fill color of the
//                              target shape.
//
//  - fikStrokePaint:           The paint server or solid stroke color of the
//                              target shape.
//
//  - fikPreviousResult:        The output surface resulting from the
//                              immediately preceding filter primitive.
//
//  - fikNamedResult:           An intermediate surface generated by a prior
//                              named primitive (referencing ResultName).
//------------------------------------------------------------------------------
type
  TSvgFilterInputKind = (fikSourceGraphic, fikSourceAlpha, fikBackgroundImage, fikBackgroundAlpha, fikFillPaint, fikStrokePaint,
    fikPreviousResult, fikNamedResult);

  TSvgFilterInput = record
    Kind: TSvgFilterInputKind;
    Index: Integer; // Direct surface array index when Kind = fikNamedResult
  end;


//------------------------------------------------------------------------------
//
//      TSvgGradientStop
//
//------------------------------------------------------------------------------
// Gradient stop properties
//------------------------------------------------------------------------------
type
  TSvgGradientStop = record
    Offset: Single;
    Color: TSvgColor;
    Opacity: Single;
    class function Create(AOffset: Single; AColor: TSvgColor; AOpacity: Single = 1.0): TSvgGradientStop; static;
  end;

// Gradient stop lookup; Needs to be public because css uses the lookup.
type
  TSvgStopTagKeyword = (stopTagNone, stopTagOffset, stopTagStopColor, stopTagStopOpacity, stopTagStyle, stopTagPath,
    stopTagColor, stopTagId, stopTagClass, stopTagClassName);

function SvgStopTagLookup(const AKeyword: TValuePUtf8Char; var AValue: TSvgStopTagKeyword): boolean;


//------------------------------------------------------------------------------
//
//      TSvgFill
//
//------------------------------------------------------------------------------
// Gradient fill properties
//------------------------------------------------------------------------------
type
  TSvgPaintServerNode = class;

  TSvgFill = record
  public type
    TSvgFillProperties = set of (fpColor, fpOpacity, fpFillRule, fpContextFill, fpContextStroke);
  private
    FSpecified: TSvgFillProperties;
    FColor: TSvgColor;
    FOpacity: Single;
    FFillRule: TPolyFillMode;
    FUrl: UTF8String;
    FResolvedPaintServer: TSvgPaintServerNode; // Pointer to resolved TSvgGradientNode or TSvgPatternNode
    procedure SetColor(const Value: TSvgColor);
    procedure SetFillRule(const Value: TPolyFillMode);
    procedure SetOpacity(const Value: Single);
    procedure SetUrl(const Value: UTF8String);
    function GetContextFill: Boolean; inline;
    function GetContextStroke: Boolean; inline;
    procedure SetContextFill(Value: boolean);
    procedure SetContextStroke(Value: boolean);
  public
    procedure ApplySpecified(var ADest: TSvgFill);
    procedure InheritPaint(const ASource: TSvgFill);

    property Color: TSvgColor read FColor write SetColor;
    property Opacity: Single read FOpacity write SetOpacity;
    property FillRule: TPolyFillMode read FFillRule write SetFillRule;
    property Url: UTF8String read FUrl write SetUrl;
    property ResolvedPaintServer: TSvgPaintServerNode read FResolvedPaintServer write FResolvedPaintServer;
    property ContextFill: Boolean read GetContextFill write SetContextFill;
    property ContextStroke: Boolean read GetContextStroke write SetContextStroke;
    property Specified: TSvgFillProperties read FSpecified;

    class function Default: TSvgFill; static;
  end;


//------------------------------------------------------------------------------
//
//      TSvgStroke
//
//------------------------------------------------------------------------------
// Stroke properties
//------------------------------------------------------------------------------
  TSvgStroke = record
  public type
    TSvgStrokeProperties = set of (spColor, spWidth, spOpacity, spJoinStyle, spEndStyle, spMiterLimit, spDashArray, spDashOffset,
      spContextFill, spContextStroke);
  private
    FSpecified: TSvgStrokeProperties;
    FColor: TSvgColor;
    FWidth: TSvgLength;
    FOpacity: Single;
    FJoinStyle: TSvgJoinStyle;
    FEndStyle: TEndStyle;
    FMiterLimit: Single;
    FDashArray: TArrayOfSvgLength;
    FResolvedDashArray: TArrayOfFloat;
    FResolvedFontSize: Single;
    FDashOffset: TSvgLength;
    FUrl: UTF8String;
    FResolvedPaintServer: TSvgPaintServerNode; // Pointer to resolved TSvgGradientNode or TSvgPatternNode
  private
    procedure SetColor(const Value: TSvgColor);
    procedure SetDashArray(const Value: TArrayOfSvgLength);
    procedure SetDashOffset(const Value: TSvgLength);
    procedure SetEndStyle(const Value: TEndStyle);
    procedure SetJoinStyle(const Value: TSvgJoinStyle);
    procedure SetMiterLimit(const Value: Single);
    procedure SetOpacity(const Value: Single);
    procedure SetUrl(const Value: UTF8String);
    procedure SetWidth(const Value: TSvgLength);
    function GetContextFill: Boolean; inline;
    function GetContextStroke: Boolean; inline;
    procedure SetContextFill(Value: boolean);
    procedure SetContextStroke(Value: boolean);
  public
    procedure ApplySpecified(var ADest: TSvgStroke);
    procedure InheritPaint(const ASource: TSvgStroke);
    function ResolveDashArray(AFontSize: Single; const AViewport: TFloatRect): TArrayOfFloat;

    property Color: TSvgColor read FColor write SetColor;
    property Width: TSvgLength read FWidth write SetWidth;
    property Opacity: Single read FOpacity write SetOpacity;
    property JoinStyle: TSvgJoinStyle read FJoinStyle write SetJoinStyle;
    property EndStyle: TEndStyle read FEndStyle write SetEndStyle;
    property MiterLimit: Single read FMiterLimit write SetMiterLimit;
    property DashArray: TArrayOfSvgLength read FDashArray write SetDashArray;
    property DashOffset: TSvgLength read FDashOffset write SetDashOffset;
    property Url: UTF8String read FUrl write SetUrl;
    property ResolvedPaintServer: TSvgPaintServerNode read FResolvedPaintServer write FResolvedPaintServer;
    property ContextFill: Boolean read GetContextFill write SetContextFill;
    property ContextStroke: Boolean read GetContextStroke write SetContextStroke;
    property Specified: TSvgStrokeProperties read FSpecified;

    class function Default: TSvgStroke; static;
  end;


//------------------------------------------------------------------------------
//
//      Attribute keywords (that we support)
//
//------------------------------------------------------------------------------
// Parsed by ParseSvgXml and passed on to TSvgNode.ParseAttribute
//------------------------------------------------------------------------------
  TSvgAttributeKeyword = (
    attrNone,
    attrId,
    attrClass,
    attrClassName,
    attrTransform,
    attrDisplay,
    attrVisibility,
    attrOverflow,
    attrColor,
    attrBackgroundColor,
    attrFill,
    attrFillOpacity,
    attrFillRule,
    attrClipRule,
    attrStroke,
    attrStrokeOpacity,
    attrStrokeWidth,
    attrStrokeLineCap,
    attrStrokeLineJoin,
    attrStrokeMiterLimit,
    attrStrokeDashArray,
    attrStrokeDashOffset,
    attrMarkerStart,
    attrMarkerMid,
    attrMarkerEnd,
    attrMarker,
    attrPaintOrder,
    attrMixBlendMode,
    attrIsolation,
    attrFilter,
    attrEnableBackground,
    attrRequiredFeatures,
    attrRequiredExtensions,
    attrSystemLanguage,
    attrStyle,
    attrOpacity,
    attrClip,
    attrClipPath,
    attrMask,
    attrFont,
    attrFontFamily,
    attrFontSize,
    attrFontWeight,
    attrFontStyle,
    attrTextAnchor,
    attrTextAlign,
    attrTextDecoration,
    attrX,
    attrY,
    attrZ,
    attrDx,
    attrDy,
    attrRotate,
    attrHref,
    attrXLinkHref,
    attrStartOffset,
    attrTextLength,
    attrLengthAdjust,
    attrSpreadMethod,
    attrGradientUnits,
    attrGradientTransform,
    attrX1,
    attrY1,
    attrX2,
    attrY2,
    attrCx,
    attrCy,
    attrR,
    attrFx,
    attrFy,
    attrClipPathUnits,
    attrMaskUnits,
    attrMaskContentUnits,
    attrMaskType,
    attrPatternUnits,
    attrPatternContentUnits,
    attrPatternTransform,
    attrViewBox,
    attrPreserveAspectRatio,
    attrIn,
    attrIn2,
    attrResult,
    attrStdDeviation,
    attrType,
    attrValues,
    attrMode,
    attrOperator,
    attrK1,
    attrK2,
    attrK3,
    attrK4,
    attrFloodColor,
    attrFloodOpacity,
    attrFilterUnits,
    attrPrimitiveUnits,
    attrRefX,
    attrRefY,
    attrMarkerWidth,
    attrMarkerHeight,
    attrMarkerUnits,
    attrAngle,
    attrStartAngle,
    attrEndAngle,
    attrOrient,
    attrWidth,
    attrHeight,
    attrSrc,
    attrD,
    attrRx,
    attrRy,
    attrPoints,
    attrLetterSpacing,
    attrTableValues,
    attrSlope,
    attrIntercept,
    attrAmplitude,
    attrExponent,
    attrOffset,
    attrRadius,
    attrBaseFrequency,
    attrNumOctaves,
    attrSeed,
    attrStitchTiles,
    attrScale,
    attrXChannelSelector,
    attrYChannelSelector,
    attrOrder,
    attrKernelMatrix,
    attrDivisor,
    attrBias,
    attrTargetX,
    attrTargetY,
    attrEdgeMode,
    attrKernelUnitLength,
    attrPreserveAlpha,
    attrSurfaceScale,
    attrDiffuseConstant,
    attrSpecularConstant,
    attrSpecularExponent,
    attrLightingColor,
    attrAzimuth,
    attrElevation,
    attrPointsAtX,
    attrPointsAtY,
    attrPointsAtZ,
    attrLimitingConeAngle,
    attrPath,
    attrPathLength,
    attrVectorEffect,
    attrColorInterpolationFilters,
    attrWhiteSpace,
    attrXmlSpace,
    attrKerning,
    attrFontKerning,
    attrStopColor
  );

//------------------------------------------------------------------------------
//
//      TSvgNode
//
//------------------------------------------------------------------------------
// SVG node base class
//------------------------------------------------------------------------------
  TSvgMarkerNode = class;
  TSvgFilterNode = class;
  TSvgClipPathNode = class;
  TSvgMaskNode = class;

  TSvgNode = class abstract(TObject)
  private type
    TSvgNodeProperties = set of (npFontSize, npColorInterpolationFilters, npVisibility, npWhiteSpace, npStopColorInherit);
    TSvgNodeState = set of (nsResolving, nsRendering);
  private
    FSpecified: TSvgNodeProperties;
    FID: UTF8String;
    FCssClassName: UTF8String;
    FStyleAttr: UTF8String; // Stores raw inline style="..." string for deferred cascade evaluation
    FTransform: TFloatMatrix;
    FDisplay: TSvgDisplay;
    FVisible: Boolean;
    FOverflow: TSvgOverflow;
    FClip: TSvgClipRect;
    FOpacity: Single;
    FClipPathID: UTF8String;
    FClipPathShape: TSvgClipShape;
    FMaskID: UTF8String;
    FResolvedClipPath: TSvgClipPathNode;
    FResolvedMask: TSvgMaskNode;
    FMixBlendMode: TSvgBlendMode;
    FIsolation: TSvgIsolation;
    FEnableBackground: TSvgEnableBackground;
    FFilterID: UTF8String;
    FResolvedFilter: TSvgFilterNode;
    FParent: TSvgNode;
    FColor: TSvgColor;
    FStopColor: TSvgColor;
    FFill: TSvgFill;
    FStroke: TSvgStroke;
    FMarkerStart: UTF8String;
    FMarkerMid: UTF8String;
    FMarkerEnd: UTF8String;
    FResolvedMarkerStart: TSvgMarkerNode;
    FResolvedMarkerMid: TSvgMarkerNode;
    FResolvedMarkerEnd: TSvgMarkerNode;
    FPaintOrder: TSvgPaintOrder;
    FState: TSvgNodeState;
    FRequiredFeatures: UTF8String;
    FRequiredExtensions: UTF8String;
    FSystemLanguage: UTF8String;
    FFontFamily: UTF8String;
    FFontSize: TSvgLength;
    FFontWeight: TSvgFontWeight;
    FFontStyle: UTF8String;
    FTextAnchor: TSvgTextAnchor;
    FTextAlign: TSvgTextAlignmentHorizontal;
    FTextDecoration: TSvgTextDecorations;
    FLetterSpacing: TSvgLength;
    FKerning: TSvgLength;
    FFontKerning: TSvgFontKerning;
    FVectorEffect: TSvgVectorEffect;
    FColorInterpolationFilters: TSvgColorInterpolation;
    FWhiteSpace: TSvgWhiteSpace;
    function GetFontSize: TSvgLength;
    procedure SetFontSize(const Value: TSvgLength);
    function GetColorInterpolationFilters: TSvgColorInterpolation;
    procedure SetColorInterpolationFilters(const Value: TSvgColorInterpolation);
    function GetVisible: Boolean;
    procedure SetVisible(const Value: Boolean);
    function GetIsRendering: boolean;
    function GetHasClipPath: Boolean;
  protected
    function GetIsDisplayNone: Boolean;
    function GetIsRenderable: Boolean; virtual;
    function GetElementTag: UTF8String; virtual;
    function GetColor: TSvgColor;
    procedure SetColor(const Value: TSvgColor);
    function GetColor32: TColor32;
    function GetStopColor: TSvgColor;
    procedure SetStopColor(const Value: TSvgColor);
    procedure ResolveNode; virtual;
    function DumpNode(Indent: Integer = 0): string; virtual;
    function DumpChildren(Indent: Integer = 0): string; virtual;
    procedure SetParent(const Value: TSvgNode);
    procedure SetID(const Value: UTF8String);
    procedure SetRequiredFeatures(const Value: UTF8String);
    procedure NodeAdded(ANode: TSvgNode); virtual;
    procedure NodeRemoved(ANode: TSvgNode); virtual;
    procedure ParseFontProperty(const AValue: TValuePUtf8Char);
  public
    constructor Create(AParent: TSvgNode = nil); virtual;
    destructor Destroy; override;

    // Tree->Renderer dispatch via VMT patching
    class procedure RegisterRenderClass(RenderClass: TClass); virtual; final;
    class function GetRenderClass: TClass; virtual; final;

    function Clone(AParent: TSvgNode = nil): TSvgNode; virtual;
    function FindNodeByID(AID: TValuePUtf8Char): TSvgNode; virtual;
    function GetDocumentNode: TSvgNode; // Guaranteed to be a TSvgDocumentNode or nil
    function GetViewportRect: TFloatRect; // Viewport of document node or null. Will likely be removed as we more likely need the render-time viewport
    // GetObjectBoundingBox: Calculates the tight axis-aligned bounding box of the node in local untransformed coordinates.
    function GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect; overload; virtual;
    // GetStrokeBoundingBox: Calculates the tight bounding box including stroke width (for CSS stroke-box).
    function GetStrokeBoundingBox(const AViewport: TFloatRect): TFloatRect; virtual;
    // GetVisualBoundingBox: Calculates visual bounding box including filter region expansions for offscreen surface allocation.
    function GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect; virtual;
    function CanCull: boolean; virtual; // Is it safe to perform frustum culling on the node?
    // HandlesOwnOffscreen: Returns True when the node's specialized renderer
    // (e.g. RenderPathNode, RenderTextNode) computes exact geometry-derived ROI
    // and objectBoundingBox bounds and performs its own offscreen compositing
    // (clip-path, mask, opacity, blend mode). When False, TSvgRenderer.RenderNode
    // handles offscreen surface allocation and compositing generically using
    // GetVisualBoundingBox / GetObjectBoundingBox.
    // Dependency: Subclasses returning True MUST invoke TSvgRenderer's offscreen
    // compositing pipeline themselves; RenderNode bypasses its generic offscreen
    // path whenever HandlesOwnOffscreen returns True.
    function HandlesOwnOffscreen: Boolean; virtual;
    // NeedsOffscreenIsolation: Returns True when the node requires an isolated
    // offscreen compositing surface due to container-level properties such as
    // isolation="isolate" or enable-background="new" on non-root containers
    // (W3C SVG 1.1 §15.2.1).
    // Dependency: Evaluated by TSvgRenderer.NeedsOffscreenSurface when not
    // rendering inside a <clipPath>.
    function NeedsOffscreenIsolation(ADocumentRoot: TSvgNode): Boolean; virtual;
    // InheritsBlendMode: Returns True for graphics elements (shapes, images,
    // text) that inherit an ancestor container's mix-blend-mode via
    // GetEffectiveMixBlendMode and require an offscreen surface whenever the
    // effective blend mode is non-normal. Container groups return False so a
    // non-isolated <g mix-blend-mode="..."> passes blending down to its children
    // without allocating a redundant group offscreen surface.
    // Dependency: Evaluated by TSvgRenderer.NeedsOffscreenSurface.
    function InheritsBlendMode: Boolean; virtual;
{$if defined(UNIT_TEST)}
    function GetObjectBoundingBox: TFloatRect; overload;
{$ifend}
    function GetFontSizePx: Single;
    function GetSizePx(const ALength: TSvgLength; AValue: Single): Single; overload;
    function GetSizePx(const ALength: TSvgLength; const AViewport: TFloatRect): Single; overload; // AViewport = The nearest viewport
    function GetRadiiPx(const ARxLength, ARyLength: TSvgLength; AViewportWidth, AViewportHeight: Single; out Rx, Ry: Single): boolean; overload;
    function GetRadiiPx(const ARxLength, ARyLength: TSvgLength; const AViewport: TFloatRect; out Rx, Ry: Single): boolean; overload; // AViewport = The nearest viewport
    function GetLetterSpacingPx(const ARefSize: Single = 100.0): Single;
    function GetKerningPx(const ARefSize: Single = 100.0): Single;
    // GetEffectiveTextDecorations: Returns the union of 'text-decoration' values
    // declared on this node and all ancestor elements (SVG 1.1 §10.10).
    function GetEffectiveTextDecorations: TSvgTextDecorations;
    // GetTextDecorationStyler: Resolves the element whose paint and style
    // properties govern rendering of ADecoration for this text node.
    // Returns nil if ADecoration is not active on this node or its ancestors.
    // Decorations declared on ancestors outside the root <text>/<textArea>
    // element are styled by the root text element itself.
    function GetTextDecorationStyler(ADecoration: TSvgTextDecoration; ATextRoot: TSvgNode = nil): TSvgNode;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; virtual;
    procedure ParseAttribute(const AName, AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload;
{$if defined(UNIT_TEST)}
    procedure ParseAttribute(const AName, AValue: UTF8String; AFromCss: Boolean = False); overload;
{$ifend}
    function KeywordLookup(const AName: TValuePUtf8Char): TSvgAttributeKeyword;
    procedure ParseStyleAttribute(AStyleStr: TValuePUtf8Char); overload;
    procedure ParseStyleAttribute(const AStyleStr: UTF8String); overload;
    function CheckRequiredFeatures: Boolean; virtual;
    function CheckRequiredExtensions: Boolean; virtual;
    function CheckSystemLanguage: Boolean; virtual;
    function PassesConditionalProcessing: Boolean; virtual;
    function Dump(Indent: Integer = 0): string;

    // GetClipRect: Applies the SVG 1.1 'clip' property (rect(top, right, bottom, left))
    // to a viewport rectangle in user coordinates. Returns AViewport unchanged when Clip.IsAuto.
    function GetClipRect(const AViewport: TFloatRect): TFloatRect;

    procedure BeginRender; // TODO : This breaks the node immutability after parse and prevents multithreaded rendering
    procedure EndRender;

    // IsRendering: Recursion prevention
    property IsRendering: boolean read GetIsRendering;

    property ID: UTF8String read FID write SetID;
    property CssClassName: UTF8String read FCssClassName write FCssClassName;
    property StyleAttr: UTF8String read FStyleAttr write FStyleAttr;
    property Transform: TFloatMatrix read FTransform write FTransform;
    property Display: TSvgDisplay read FDisplay write FDisplay;
    property IsDisplayNone: Boolean read GetIsDisplayNone;
    property Visible: Boolean read GetVisible write SetVisible;
    property Overflow: TSvgOverflow read FOverflow write FOverflow default ofHidden;
    property Clip: TSvgClipRect read FClip write FClip;
    property Opacity: Single read FOpacity write FOpacity;
    property ClipPathID: UTF8String read FClipPathID write FClipPathID;
    property ClipPathShape: TSvgClipShape read FClipPathShape write FClipPathShape;
    property HasClipPath: Boolean read GetHasClipPath;
    property MaskID: UTF8String read FMaskID write FMaskID;
    property ResolvedClipPath: TSvgClipPathNode read FResolvedClipPath write FResolvedClipPath;
    property ResolvedMask: TSvgMaskNode read FResolvedMask write FResolvedMask;
    property MixBlendMode: TSvgBlendMode read FMixBlendMode write FMixBlendMode;
    property Isolation: TSvgIsolation read FIsolation write FIsolation;
    property EnableBackground: TSvgEnableBackground read FEnableBackground write FEnableBackground default ebAccumulate;
    property FilterID: UTF8String read FFilterID write FFilterID;
    property ResolvedFilter: TSvgFilterNode read FResolvedFilter write FResolvedFilter;
    property Parent: TSvgNode read FParent write SetParent;
    property Color: TSvgColor read GetColor write SetColor;
    property Color32: TColor32 read GetColor32;
    property StopColor: TSvgColor read GetStopColor write SetStopColor;
    property Fill: TSvgFill read FFill write FFill;
    property Stroke: TSvgStroke read FStroke write FStroke;
    property MarkerStart: UTF8String read FMarkerStart write FMarkerStart;
    property MarkerMid: UTF8String read FMarkerMid write FMarkerMid;
    property MarkerEnd: UTF8String read FMarkerEnd write FMarkerEnd;
    property ResolvedMarkerStart: TSvgMarkerNode read FResolvedMarkerStart write FResolvedMarkerStart;
    property ResolvedMarkerMid: TSvgMarkerNode read FResolvedMarkerMid write FResolvedMarkerMid;
    property ResolvedMarkerEnd: TSvgMarkerNode read FResolvedMarkerEnd write FResolvedMarkerEnd;
    property PaintOrder: TSvgPaintOrder read FPaintOrder write FPaintOrder;
    property RequiredFeatures: UTF8String read FRequiredFeatures write SetRequiredFeatures;
    property RequiredExtensions: UTF8String read FRequiredExtensions write FRequiredExtensions;
    property SystemLanguage: UTF8String read FSystemLanguage write FSystemLanguage;
    property FontFamily: UTF8String read FFontFamily write FFontFamily;
    property FontSize: TSvgLength read GetFontSize write SetFontSize;
    property FontWeight: TSvgFontWeight read FFontWeight write FFontWeight;
    property FontStyle: UTF8String read FFontStyle write FFontStyle;
    property TextAnchor: TSvgTextAnchor read FTextAnchor write FTextAnchor;
    property TextAlign: TSvgTextAlignmentHorizontal read FTextAlign write FTextAlign;
    property TextDecoration: TSvgTextDecorations read FTextDecoration write FTextDecoration;
    property LetterSpacing: TSvgLength read FLetterSpacing write FLetterSpacing;
    property Kerning: TSvgLength read FKerning write FKerning;
    property FontKerning: TSvgFontKerning read FFontKerning write FFontKerning;
    property VectorEffect: TSvgVectorEffect read FVectorEffect write FVectorEffect;
    property ColorInterpolationFilters: TSvgColorInterpolation read GetColorInterpolationFilters write SetColorInterpolationFilters;
    property WhiteSpace: TSvgWhiteSpace read FWhiteSpace write FWhiteSpace;
    property IsRenderable: Boolean read GetIsRenderable;
    property ElementTag: UTF8String read GetElementTag;
  end;

  TSvgNodeClass = class of TSvgNode;


//------------------------------------------------------------------------------
//
//      TSvgGenericNode
//
//------------------------------------------------------------------------------
// Placeholder for unknown node types.
//------------------------------------------------------------------------------
  TSvgGenericNode = class sealed(TSvgNode);


//------------------------------------------------------------------------------
//
//      TSvgCustomGroupNode
//
//------------------------------------------------------------------------------
// Abstract base class for node groups.
//------------------------------------------------------------------------------
  TSvgCustomGroupNode = class abstract(TSvgNode)
  private
    FChildren: TObjectList<TSvgNode>;
    FCachedViewport: TFloatRect; // The Viewport that was used to calculate the cached ObjectBoundingBox
    FCachedObjectBoundingBox: TFloatRect;
    FCachedVisualViewport: TFloatRect;
    FCachedVisualBoundingBox: TFloatRect;
    FCanCullState: ShortInt; // CanCull cache; 3-state boolean: -1=undefined, 0=False, 1=True
  protected
    function DumpNode(Indent: Integer = 0): string; override;
    function DumpChildren(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    destructor Destroy; override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    function GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    function GetStrokeBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    function GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    function CanCull: boolean; override;
    function NeedsOffscreenIsolation(ADocumentRoot: TSvgNode): Boolean; override;
    function InheritsBlendMode: Boolean; override;
    procedure AddChild(AChild: TSvgNode);
    property Children: TObjectList<TSvgNode> read FChildren;
  end;

//------------------------------------------------------------------------------
//
//      TSvgGroupNode
//
//------------------------------------------------------------------------------
// Represents a <g> node.
//------------------------------------------------------------------------------
  TSvgGroupNode = class(TSvgCustomGroupNode)
  protected
    function GetElementTag: UTF8String; override;
  end;


//------------------------------------------------------------------------------
//
//      TSvgPaintServerNode
//
//------------------------------------------------------------------------------
// Abstract base class for Paint Server nodes
//------------------------------------------------------------------------------
  TSvgPaintServerNode = class abstract(TSvgCustomGroupNode)
  public
    // ShouldApply: Determines if the paintserver should be applied, given the specified
    // bounding box. This is used to enforce W3C SVG 1.1 Specification §13.2.2 & §13.2.3:
    // If gradientUnits="objectBoundingBox" and the bounding box of the target element
    // has zero width or zero height (such as horizontal or vertical lines), the gradient
    // is invalid and CreateFiller returns nil so rendering falls back to solid paint.
    function ShouldApply(const AObjectBounds: TFloatRect): boolean; virtual;
  end;


//------------------------------------------------------------------------------
//
//      TSvgSwitchNode
//
//------------------------------------------------------------------------------
// TSvgSwitchNode represents an SVG <switch> container element that evaluates
// conditional processing attributes (requiredFeatures, requiredExtensions,
// systemLanguage) on its direct child elements in document order and renders
// only the first direct child element for which all conditions evaluate to true.
//------------------------------------------------------------------------------
  TSvgSwitchNode = class(TSvgCustomGroupNode)
  private
    FSelectedChild: TSvgNode;
  protected
    function GetElementTag: UTF8String; override;
  public
    function GetSelectedChild: TSvgNode;
    function GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    function GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    property SelectedChild: TSvgNode read FSelectedChild write FSelectedChild;
  end;


//------------------------------------------------------------------------------
//
//      TSvgGradientNode
//
//------------------------------------------------------------------------------
// Abstract base class for gradient paint server nodes
//------------------------------------------------------------------------------
  TSvgGradientNode = class abstract(TSvgPaintServerNode)
  private type
    TSvgGradientProperties = set of (gpSpreadMethod, gpGradientUnits, gpGradientTransform);

    TCachedLUT = record
      LUT: TObject;
      Opacity: Single;
      CurrentColor: TColor32;
      StopCount: Integer;
    end;
  private
    FSpecified: TSvgGradientProperties;
    FStops: TList<TSvgGradientStop>;
    FSpreadMethod: TSvgSpreadMethod;
    FGradientUnits: TSvgGradientUnits;
    FHref: UTF8String;
    FCachedLUT: TCachedLUT;
  protected
    function GetIsRenderable: Boolean; override;
    function DumpNode(Indent: Integer = 0): string; override;
    function DumpChildren(Indent: Integer = 0): string; override;
  public var
  public
    constructor Create(AParent: TSvgNode = nil); override;
    destructor Destroy; override;

    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure AddStop(const AStop: TSvgGradientStop); overload;
    function AddStop(AOffset: Single; AColor: TSvgColor; AOpacity: Single): TSvgGradientStop; overload;
    procedure InheritFrom(ParentGradient: TSvgGradientNode); virtual;
    function CanFill: boolean; virtual;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    function ShouldApply(const AObjectBounds: TFloatRect): boolean; override;

    function GetCachedLUT(AStopCount: integer; AOpacity: Single; ACurrentColor: TColor32; var LUT: TObject): boolean;
    procedure SetCachedLUT(AStopCount: integer; AOpacity: Single; ACurrentColor: TColor32; LUT: TObject);

    property Stops: TList<TSvgGradientStop> read FStops;
    property SpreadMethod: TSvgSpreadMethod read FSpreadMethod write FSpreadMethod;
    property GradientUnits: TSvgGradientUnits read FGradientUnits write FGradientUnits;
    property Href: UTF8String read FHref write FHref;
  end;


//------------------------------------------------------------------------------
//
//      TSvgLinearGradientNode
//
//------------------------------------------------------------------------------
// Linear gradient paint server node
//------------------------------------------------------------------------------
  TSvgLinearGradientNode = class(TSvgGradientNode)
  private type
    TSvgLinearGradientProperties = set of (lgpX1, lgpY1, lgpX2, lgpY2);
  private
    FLinearSpecified: TSvgLinearGradientProperties;
    FX1: TSvgLength;
    FY1: TSvgLength;
    FX2: TSvgLength;
    FY2: TSvgLength;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure InheritFrom(ParentGradient: TSvgGradientNode); override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property X1: TSvgLength read FX1 write FX1;
    property Y1: TSvgLength read FY1 write FY1;
    property X2: TSvgLength read FX2 write FX2;
    property Y2: TSvgLength read FY2 write FY2;
  end;


//------------------------------------------------------------------------------
//
//      TSvgRadialGradientNode
//
//------------------------------------------------------------------------------
// Radial gradient paint server node
//------------------------------------------------------------------------------
  TSvgRadialGradientNode = class(TSvgGradientNode)
  private type
    TSvgRadialGradientProperties = set of (rgpCx, rgpCy, rgpR, rgpFx, rgpFy);
  private
    FRadialSpecified: TSvgRadialGradientProperties;
    FCx: TSvgLength;
    FCy: TSvgLength;
    FR: TSvgLength;
    FFx: TSvgLength;
    FFy: TSvgLength;
    function GetFx: TSvgLength;
    function GetFy: TSvgLength;
    procedure SetFx(const Value: TSvgLength);
    procedure SetFy(const Value: TSvgLength);
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;

    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure InheritFrom(ParentGradient: TSvgGradientNode); override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;

    property Cx: TSvgLength read FCx write FCx;
    property Cy: TSvgLength read FCy write FCy;
    property R: TSvgLength read FR write FR;
    // Focal point; Falls back to Center if not specified
    property Fx: TSvgLength read GetFx write SetFx;
    property Fy: TSvgLength read GetFy write SetFy;
  end;


//------------------------------------------------------------------------------
//
//      TSvgConicalGradientNode
//
//------------------------------------------------------------------------------
// Conical gradient paint server node
//------------------------------------------------------------------------------
  TSvgConicalGradientNode = class(TSvgGradientNode)
  private type
    TSvgConicalGradientProperties = set of (cgpCx, cgpCy, cgpAngle, cgpStartAngle, cgpEndAngle);
  private
    FConicalSpecified: TSvgConicalGradientProperties;
    FCx: TSvgLength;
    FCy: TSvgLength;
    FAngle: Single;       // in degrees
    FStartAngle: Single;  // in degrees
    FEndAngle: Single;    // in degrees
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;

    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure InheritFrom(ParentGradient: TSvgGradientNode); override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;

    property Cx: TSvgLength read FCx write FCx;
    property Cy: TSvgLength read FCy write FCy;
    property Angle: Single read FAngle write FAngle;
    property StartAngle: Single read FStartAngle write FStartAngle;
    property EndAngle: Single read FEndAngle write FEndAngle;
  end;

  TSvgConicGradientNode = TSvgConicalGradientNode;


//------------------------------------------------------------------------------
//
//      TSvgMeshPatchNode
//      TSvgMeshRowNode
//      TSvgMeshGradientNode
//
//------------------------------------------------------------------------------
// SVG 2 Mesh Gradient AST Nodes
// This is mostly a proof of concept. It works for simple cases but it's
// completely unoptimized - and Mesh Gradients were dropped from the SVG 2
// proposal a long time ago and today only InkScape supports them.
// As a consequence, the mesh gradient svg syntax has never been finalized so
// this implementation will work for some test cases and fail (gracefully) for
// others. You've been warned.
//------------------------------------------------------------------------------
  TSvgMeshPatchNode = class(TSvgGroupNode)
  public type
    TControlPoints = array[0..3, 0..3] of TFloatPoint;
  private type
    TStop = record
      Commands: TSvgPathCommands;
      Color: TSvgColor;
      Opacity: Single;
    end;
  private
    FStops: array[0..3] of TStop;
    FCornerColors: array[0..3] of TSvgColor;
    FCornerOpacities: array[0..3] of Single;
    FControlPoints: TControlPoints;
    FStopCount: integer;
  private
    procedure ResolveControlPoints(APath: TValuePUtf8Char);
    function GetCornerColor(Index: integer): TSvgColor;
    function GetCornerOpacity(Index: integer): Single;
    function GetStopPathCommands(Index: Integer): TSvgPathCommands;
    procedure SetCornerColor(AIndex: Integer; AColor: TSvgColor);
    procedure SetCornerOpacity(AIndex: integer; const Value: Single);
  protected
    function GetIsRenderable: Boolean; override;
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    destructor Destroy; override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); override;
    procedure AddStop(AColor: TSvgColor; AOpacity: Single = 1.0); overload;
    procedure AddStop(AColor: TSvgColor; AOpacity: Single; const APath: TValuePUtf8Char); overload;

    property ControlPoints: TControlPoints read FControlPoints;
    property CornerColors[Index: integer]: TSvgColor read GetCornerColor write SetCornerColor;
    property CornerOpacities[Index: integer]: Single read GetCornerOpacity write SetCornerOpacity;
    property StopColors[Index: integer]: TSvgColor read GetCornerColor write SetCornerColor;
    property StopOpacities[Index: integer]: Single read GetCornerOpacity write SetCornerOpacity;
    property StopPathCommands[Index: Integer]: TSvgPathCommands read GetStopPathCommands;
  end;

  TSvgMeshRowNode = class(TSvgGroupNode)
  protected
    function GetIsRenderable: Boolean; override;
    function GetElementTag: UTF8String; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
  end;

  TSvgMeshGradientNode = class(TSvgGradientNode)
  private
    FMeshType: TSvgMeshType;
    FX: TSvgLength;
    FY: TSvgLength;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
    procedure ResolveNode; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    function CanFill: boolean; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); override;
    procedure ResolveMesh;

    property MeshType: TSvgMeshType read FMeshType write FMeshType;
    property X: TSvgLength read FX write FX;
    property Y: TSvgLength read FY write FY;
  end;


//------------------------------------------------------------------------------
//
//      TSvgClipPathNode
//
//------------------------------------------------------------------------------
// Represents a <clippath> node.
//------------------------------------------------------------------------------
  TSvgClipPathNode = class(TSvgCustomGroupNode)
  private
    FClipPathUnits: TSvgGradientUnits;
  protected
    function GetIsRenderable: Boolean; override;
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property ClipPathUnits: TSvgGradientUnits read FClipPathUnits write FClipPathUnits;
  end;


//------------------------------------------------------------------------------
//
//      TSvgMaskNode
//
//------------------------------------------------------------------------------
// Represents a <mask> node.
//------------------------------------------------------------------------------
  TSvgMaskNode = class(TSvgCustomGroupNode)
  public type
    TSvgMaskProperties = set of (mpX, mpY, mpWidth, mpHeight);
  private
    FSpecified: TSvgMaskProperties;
    FX: TSvgLength;
    FY: TSvgLength;
    FWidth: TSvgLength;
    FHeight: TSvgLength;
    FMaskUnits: TSvgGradientUnits;
    FMaskContentUnits: TSvgGradientUnits;
    FMaskType: TSvgMaskType;
  protected
    function GetIsRenderable: Boolean; override;
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property X: TSvgLength read FX write FX;
    property Y: TSvgLength read FY write FY;
    property Width: TSvgLength read FWidth write FWidth;
    property Height: TSvgLength read FHeight write FHeight;
    property MaskUnits: TSvgGradientUnits read FMaskUnits write FMaskUnits;
    property MaskContentUnits: TSvgGradientUnits read FMaskContentUnits write FMaskContentUnits;
    property MaskType: TSvgMaskType read FMaskType write FMaskType;
    property Specified: TSvgMaskProperties read FSpecified write FSpecified;
  end;


//------------------------------------------------------------------------------
//
//      TSvgPatternNode
//
//------------------------------------------------------------------------------
// Represents a <pattern> paint server node.
//------------------------------------------------------------------------------
  TSvgPatternNode = class(TSvgPaintServerNode)
  private type
    TSvgPatternProperties = set of (ppX, ppY, ppWidth, ppHeight, ppPatternUnits, ppPatternContentUnits, ppPatternTransform, ppViewBox, ppPreserveAspectRatio);
  private
    FSpecified: TSvgPatternProperties;
    FX: TSvgLength;
    FY: TSvgLength;
    FWidth: TSvgLength;
    FHeight: TSvgLength;
    FPatternUnits: TSvgGradientUnits;
    FPatternContentUnits: TSvgGradientUnits;
    FPatternTransform: TFloatMatrix;
    FViewBox: TSvgViewBox;
    FPreserveAspectRatio: TSvgPreserveAspectRatio;
    FHref: UTF8String;
  protected
    function GetIsRenderable: Boolean; override;
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure InheritFrom(ParentPattern: TSvgPatternNode); virtual;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property X: TSvgLength read FX write FX;
    property Y: TSvgLength read FY write FY;
    property Width: TSvgLength read FWidth write FWidth;
    property Height: TSvgLength read FHeight write FHeight;
    property PatternUnits: TSvgGradientUnits read FPatternUnits write FPatternUnits;
    property PatternContentUnits: TSvgGradientUnits read FPatternContentUnits write FPatternContentUnits;
    property PatternTransform: TFloatMatrix read FPatternTransform write FPatternTransform;
    property ViewBox: TSvgViewBox read FViewBox write FViewBox;
    property PreserveAspectRatio: TSvgPreserveAspectRatio read FPreserveAspectRatio write FPreserveAspectRatio;
    property Href: UTF8String read FHref write FHref;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFilterPrimitiveNode
//
//------------------------------------------------------------------------------
// Abstract base class for filter nodes
//------------------------------------------------------------------------------
  TSvgFilterPrimitiveNode = class abstract(TSvgCustomGroupNode)
  public type
    TSvgFilterPrimitiveProperties = set of (fppX, fppY, fppWidth, fppHeight);
  protected type
    TNamedResult = record
      Name: UTF8String;
      Index: integer; // Sequential index
    end;

    TNamedResults = class(TList<TNamedResult>)
{$if defined(FPC)}
    private type
      TNamedResultArray = array of TNamedResult;
    protected
      property List: TNamedResultArray read FItems;
{$ifend}
    public
      // Case-insensitive!
      function FindIndex(Value: TValuePUtf8Char): integer;
      function GetInsertIndex(const Value: UTF8String): integer;
      function ResolveFilterInput(const AName: UTF8String; ADefault: TSvgFilterInputKind = fikSourceGraphic): TSvgFilterInput;
    end;

  private
    FSpecified: TSvgFilterPrimitiveProperties;
    FIn1: UTF8String;
    FIn2: UTF8String;
    FResult: UTF8String;
    FResolvedIn1: TSvgFilterInput;
    FResolvedIn2: TSvgFilterInput;
    FX: TSvgLength;
    FY: TSvgLength;
    FWidth: TSvgLength;
    FHeight: TSvgLength;
    function GetHasHeight: Boolean;
    function GetHasWidth: Boolean;
    function GetHasX: Boolean;
    function GetHasY: Boolean;
    function GetIsReferenceTarget: boolean;
  protected
    function GetIsRenderable: Boolean; override;
    function DumpNode(Indent: Integer = 0): string; override;
    procedure ResolveFilterNode(NamedResults: TNamedResults; ADefault: TSvgFilterInputKind); virtual;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;

    property Specified: TSvgFilterPrimitiveProperties read FSpecified write FSpecified;
    property In1: UTF8String read FIn1 write FIn1;
    property In2: UTF8String read FIn2 write FIn2;
    property ResultName: UTF8String read FResult write FResult;
    property ResolvedIn1: TSvgFilterInput read FResolvedIn1 write FResolvedIn1;
    property ResolvedIn2: TSvgFilterInput read FResolvedIn2 write FResolvedIn2;
    property IsReferenceTarget: boolean read GetIsReferenceTarget;
    property X: TSvgLength read FX write FX;
    property Y: TSvgLength read FY write FY;
    property Width: TSvgLength read FWidth write FWidth;
    property Height: TSvgLength read FHeight write FHeight;
    property HasX: Boolean read GetHasX;
    property HasY: Boolean read GetHasY;
    property HasWidth: Boolean read GetHasWidth;
    property HasHeight: Boolean read GetHasHeight;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeGaussianBlurNode
//
//------------------------------------------------------------------------------
// Filter: feGaussianBlur
//------------------------------------------------------------------------------
  TSvgFeGaussianBlurNode = class(TSvgFilterPrimitiveNode)
  private
    FStdDeviationX: Single;
    FStdDeviationY: Single;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property StdDeviationX: Single read FStdDeviationX write FStdDeviationX;
    property StdDeviationY: Single read FStdDeviationY write FStdDeviationY;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeColorMatrixNode
//
//------------------------------------------------------------------------------
// Filter: feColorMatrix
//------------------------------------------------------------------------------
  TSvgFeColorMatrixNode = class(TSvgFilterPrimitiveNode)
  private
    FMatrixType: TSvgFeColorMatrixType;
    FValues: TArrayOfFloat;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property MatrixType: TSvgFeColorMatrixType read FMatrixType write FMatrixType;
    property Values: TArrayOfFloat read FValues write FValues;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeBlendNode
//
//------------------------------------------------------------------------------
// Filter: feBlend
//------------------------------------------------------------------------------
  TSvgFeBlendNode = class(TSvgFilterPrimitiveNode)
  private
    FMode: TSvgBlendMode;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property Mode: TSvgBlendMode read FMode write FMode;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeCompositeNode
//
//------------------------------------------------------------------------------
// Filter: feComposite
//------------------------------------------------------------------------------
  TSvgFeCompositeNode = class(TSvgFilterPrimitiveNode)
  private
    FOperator: TSvgCompositeOperator;
    FK1: Single;
    FK2: Single;
    FK3: Single;
    FK4: Single;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property CompositeOperator: TSvgCompositeOperator read FOperator write FOperator;
    property K1: Single read FK1 write FK1;
    property K2: Single read FK2 write FK2;
    property K3: Single read FK3 write FK3;
    property K4: Single read FK4 write FK4;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeMergeNodeChild
//
//------------------------------------------------------------------------------
// Filter: feMerge child node
//------------------------------------------------------------------------------
  TSvgFeMergeNodeChild = class(TSvgNode)
  private
    FIn1: UTF8String;
    FResolvedIn1: TSvgFilterInput;
  protected
    function GetIsRenderable: Boolean; override;
  public
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property In1: UTF8String read FIn1 write FIn1;
    property ResolvedIn1: TSvgFilterInput read FResolvedIn1 write FResolvedIn1;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeMergeNode
//
//------------------------------------------------------------------------------
// Filter: feMerge
//------------------------------------------------------------------------------
  TSvgFeMergeNode = class(TSvgFilterPrimitiveNode)
  protected
    procedure ResolveFilterNode(NamedResults: TSvgFilterPrimitiveNode.TNamedResults; ADefault: TSvgFilterInputKind); override;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeOffsetNode
//
//------------------------------------------------------------------------------
// Filter: feOffset
//------------------------------------------------------------------------------
  TSvgFeOffsetNode = class(TSvgFilterPrimitiveNode)
  private
    FDx: Single;
    FDy: Single;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property Dx: Single read FDx write FDx;
    property Dy: Single read FDy write FDy;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeFloodNode
//
//------------------------------------------------------------------------------
// Filter: feFlood
//------------------------------------------------------------------------------
  TSvgFeFloodNode = class(TSvgFilterPrimitiveNode)
  private
    FFloodColor: TSvgColor;
    FFloodOpacity: Single;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property FloodColor: TSvgColor read FFloodColor write FFloodColor;
    property FloodOpacity: Single read FFloodOpacity write FFloodOpacity;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeFuncNode
//
//------------------------------------------------------------------------------
// Filter: feFuncR, feFuncG, feFuncB, feFuncA transfer function base node
//------------------------------------------------------------------------------
  TSvgFeFuncNode = class(TSvgNode)
  private
    FFuncType: TSvgComponentTransferType;
    FTableValues: TArrayOfFloat;
    FSlope: Single;
    FIntercept: Single;
    FAmplitude: Single;
    FExponent: Single;
    FOffset: Single;
  protected
    function GetIsRenderable: Boolean; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property FuncType: TSvgComponentTransferType read FFuncType write FFuncType;
    property TableValues: TArrayOfFloat read FTableValues write FTableValues;
    property Slope: Single read FSlope write FSlope;
    property Intercept: Single read FIntercept write FIntercept;
    property Amplitude: Single read FAmplitude write FAmplitude;
    property Exponent: Single read FExponent write FExponent;
    property Offset: Single read FOffset write FOffset;
  end;

  TSvgFeFuncRNode = class(TSvgFeFuncNode);
  TSvgFeFuncGNode = class(TSvgFeFuncNode);
  TSvgFeFuncBNode = class(TSvgFeFuncNode);
  TSvgFeFuncANode = class(TSvgFeFuncNode);


//------------------------------------------------------------------------------
//
//      TSvgFeComponentTransferNode
//
//------------------------------------------------------------------------------
// Filter: feComponentTransfer
//------------------------------------------------------------------------------
  TSvgFeComponentTransferNode = class(TSvgFilterPrimitiveNode)
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeDropShadowNode
//
//------------------------------------------------------------------------------
// Filter: feDropShadow
//------------------------------------------------------------------------------
  TSvgFeDropShadowNode = class(TSvgFilterPrimitiveNode)
  private
    FDx: Single;
    FDy: Single;
    FStdDeviationX: Single;
    FStdDeviationY: Single;
    FFloodColor: TSvgColor;
    FFloodOpacity: Single;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property Dx: Single read FDx write FDx;
    property Dy: Single read FDy write FDy;
    property StdDeviationX: Single read FStdDeviationX write FStdDeviationX;
    property StdDeviationY: Single read FStdDeviationY write FStdDeviationY;
    property FloodColor: TSvgColor read FFloodColor write FFloodColor;
    property FloodOpacity: Single read FFloodOpacity write FFloodOpacity;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeMorphologyNode
//
//------------------------------------------------------------------------------
// Filter: feMorphology
//------------------------------------------------------------------------------
  TSvgFeMorphologyNode = class(TSvgFilterPrimitiveNode)
  private
    FOperator: TSvgMorphologyOperator;
    FRadiusX: Single;
    FRadiusY: Single;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property MorphologyOperator: TSvgMorphologyOperator read FOperator write FOperator;
    property RadiusX: Single read FRadiusX write FRadiusX;
    property RadiusY: Single read FRadiusY write FRadiusY;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeTurbulenceNode
//
//------------------------------------------------------------------------------
// Filter: feTurbulence
//------------------------------------------------------------------------------
  TSvgFeTurbulenceNode = class(TSvgFilterPrimitiveNode)
  private
    FBaseFrequencyX: Single;
    FBaseFrequencyY: Single;
    FNumOctaves: Integer;
    FSeed: Single;
    FStitchTiles: TSvgStitchTiles;
    FTurbulenceType: TSvgTurbulenceType;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
    function GetElementTag: UTF8String; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property BaseFrequencyX: Single read FBaseFrequencyX write FBaseFrequencyX;
    property BaseFrequencyY: Single read FBaseFrequencyY write FBaseFrequencyY;
    property NumOctaves: Integer read FNumOctaves write FNumOctaves;
    property Seed: Single read FSeed write FSeed;
    property StitchTiles: TSvgStitchTiles read FStitchTiles write FStitchTiles;
    property TurbulenceType: TSvgTurbulenceType read FTurbulenceType write FTurbulenceType;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFilterNode
//
//------------------------------------------------------------------------------
// <filter>
//------------------------------------------------------------------------------
  TSvgFilterNode = class(TSvgCustomGroupNode)
  private
    FX: TSvgLength;
    FY: TSvgLength;
    FWidth: TSvgLength;
    FHeight: TSvgLength;
    FFilterUnits: TSvgGradientUnits;
    FPrimitiveUnits: TSvgGradientUnits;
  protected
    function GetIsRenderable: Boolean; override;
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
    procedure ResolveFilterNodeInputs;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property X: TSvgLength read FX write FX;
    property Y: TSvgLength read FY write FY;
    property Width: TSvgLength read FWidth write FWidth;
    property Height: TSvgLength read FHeight write FHeight;
    property FilterUnits: TSvgGradientUnits read FFilterUnits write FFilterUnits;
    property PrimitiveUnits: TSvgGradientUnits read FPrimitiveUnits write FPrimitiveUnits;
  end;


//------------------------------------------------------------------------------
//
//      TSvgMarkerNode
//
//------------------------------------------------------------------------------
// TSvgMarkerNode represents an SVG <marker> container element used for rendering
// vertex markers (arrowheads, dots, icons) along path contours. Markers are
// non-renderable definition nodes checked via GetIsRenderable returning False.
//------------------------------------------------------------------------------
  TSvgMarkerNode = class(TSvgCustomGroupNode)
  private
    FRefX: TSvgLength;
    FRefY: TSvgLength;
    FMarkerWidth: TSvgLength;
    FMarkerHeight: TSvgLength;
    FMarkerUnits: TSvgMarkerUnits;
    FOrient: TSvgMarkerOrient;
    FOrientAngle: Single;
    FViewBox: TSvgViewBox;
    FPreserveAspectRatio: TSvgPreserveAspectRatio;
  protected
    function GetIsRenderable: Boolean; override;
    function GetElementTag: UTF8String; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    { X-coordinate reference origin inside marker coordinate system }
    property RefX: TSvgLength read FRefX write FRefX;
    { Y-coordinate reference origin inside marker coordinate system }
    property RefY: TSvgLength read FRefY write FRefY;
    { Marker viewport width }
    property MarkerWidth: TSvgLength read FMarkerWidth write FMarkerWidth;
    { Marker viewport height }
    property MarkerHeight: TSvgLength read FMarkerHeight write FMarkerHeight;
    { Marker coordinate units scaling mode (strokeWidth vs userSpaceOnUse) }
    property MarkerUnits: TSvgMarkerUnits read FMarkerUnits write FMarkerUnits;
    { Orientation angle mode (auto, auto-start-reverse, or explicit angle) }
    property Orient: TSvgMarkerOrient read FOrient write FOrient;
    { Explicit orientation angle in degrees when Orient is moAngle }
    property OrientAngle: Single read FOrientAngle write FOrientAngle;
    { Optional viewBox for marker contents }
    property ViewBox: TSvgViewBox read FViewBox write FViewBox;
    { Aspect ratio preservation settings for marker viewBox }
    property PreserveAspectRatio: TSvgPreserveAspectRatio read FPreserveAspectRatio write FPreserveAspectRatio;
  end;


//------------------------------------------------------------------------------
//
//      TSvgDocumentNode
//
//------------------------------------------------------------------------------
// Represents a <svg> document node.
//------------------------------------------------------------------------------
  TSvgDocumentNode = class(TSvgCustomGroupNode)
  private type
    // Warning!
    // TSvgNodeDictionary contains raw pointers to string data.
    // All hell will break loose if those strings are not kept stable and alive
    // while the dictionary contains pointers to them.
    TSvgNodeDictionary = TDictionary<TValuePUtf8Char, TSvgNode>;
  private
    FX: TSvgLength;
    FY: TSvgLength;
    FWidth: TSvgLength;
    FHeight: TSvgLength;
    FViewBox: TSvgViewBox;
    FPreserveAspectRatio: TSvgPreserveAspectRatio;
    FBackgroundColor: TSvgColor;
    FNodes: TSvgNodeDictionary;
    FTitle: string;
    function GetNestedDocumentBounds(const AViewport: TFloatRect; AVisual: Boolean): TFloatRect;
    procedure SetColor32(const Value: TColor32);
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
    procedure NodeAdded(ANode: TSvgNode); override;
    procedure NodeRemoved(ANode: TSvgNode); override;

    procedure ResolveUseNodes;
    procedure ResolveGradients;
    procedure ResolvePatterns;
    procedure ResolveMarkers;
    procedure ResolveClipPathsAndMasks;
    procedure ResolvePaintServers;
    procedure ResolveFilters;
    procedure ResolveTextPaths;
    procedure ResolveSwitchNodes;
    procedure ResolveImageNodes(AStyleSheet: TObject = nil);
  public
    constructor Create(AParent: TSvgNode = nil); override;
    destructor Destroy; override;

    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    function CanCull: boolean; override;
    function HasVisibleBackground: Boolean;
    function GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    function GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    function FindNodeByID(AID: TValuePUtf8Char): TSvgNode; override;
    procedure Resolve(AStyleSheet: TObject = nil);
    property X: TSvgLength read FX write FX;
    property Y: TSvgLength read FY write FY;
    property Width: TSvgLength read FWidth write FWidth;
    property Height: TSvgLength read FHeight write FHeight;
    property ViewBox: TSvgViewBox read FViewBox write FViewBox;
    property PreserveAspectRatio: TSvgPreserveAspectRatio read FPreserveAspectRatio write FPreserveAspectRatio;
    property BackgroundColor: TSvgColor read FBackgroundColor write FBackgroundColor;
    property Title: string read FTitle write FTitle;
    property CurrentColor: TSvgColor read GetColor write SetColor;
    property CurrentColor32: TColor32 read GetColor32 write SetColor32;
  end;


//------------------------------------------------------------------------------
//
//      TSvgPathNode
//
//------------------------------------------------------------------------------
// Represents the following path nodes:
//   <path>
//   <rect>
//   <circle>
//   <ellipse>
//   <line>
//   <polyline>
//   <polygon>
//------------------------------------------------------------------------------

  TSvgShapeKind = (skPath, skRect, skCircle, skEllipse, skLine, skPolyline, skPolygon);

  TSvgPathNode = class(TSvgNode)
  public type
    TMarkerVertex = record
      Position: TFloatPoint;
      InAngle: Single;   // Radians, NaN if none
      OutAngle: Single;  // Radians, NaN if none
      SubpathStartIdx: Integer;
      IsSubpathStart: Boolean;
      IsSubpathEnd: Boolean;
      IsClosed: Boolean;
    end;
    PMarkerVertex = ^TMarkerVertex;
    TMarkerVertices = TArray<TMarkerVertex>;

  private type
    TPathNodeProperties = record
      Kind: TSvgShapeKind;
      case TSvgShapeKind of
        skRect: (rect: record
          X: TSvgLength;
          Y: TSvgLength;
          Width: TSvgLength;
          Height: TSvgLength;
          Rx: TSvgLength;
          Ry: TSvgLength;
        end);

        skCircle: (circle: record
          Cx: TSvgLength;
          Cy: TSvgLength;
          R: TSvgLength;
        end);

        skEllipse: (ellipse: record
          Cx: TSvgLength;
          Cy: TSvgLength;
          Rx: TSvgLength;
          Ry: TSvgLength;
        end);

        skLine: (line: record
          X1: TSvgLength;
          Y1: TSvgLength;
          X2: TSvgLength;
          Y2: TSvgLength;
        end);
    end;

    TCacheKey = record
      ViewportWidth: Single;
      ViewportHeight: Single;
      Matrix: TFloatMatrix;
    end;
    TCacheData = record
      PathData: TArrayOfArrayOfFloatPoint;
      PolyClosed: TPolyClosedState;
      Key: TCacheKey;
    end;
  private
    FWidth: TSvgLength;
    FHeight: TSvgLength;
    FProperties: TPathNodeProperties;
    FPathCommands: TSvgPathCommands;
    FPolyPoints: TArrayOfFloatPoint;
    FCache: TCacheData;
    FPathLength: Single;
    FHasPathLength: Boolean;
    FCachedViewport: TFloatRect; // The Viewport that was used to calculate the cached ObjectBoundingBox
    FCachedObjectBoundingBox: TFloatRect;
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    destructor Destroy; override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    function HandlesOwnOffscreen: Boolean; override;
    function GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect; overload; override;
    // Note: The array returned by GetPathData is cached. It (or it's elements) must be considered
    // immutable. Do not perform in-place modifications on it.
    function GetPathData(const AViewport: TFloatRect; ATransformation: TAffineTransformation; var APolyClosed: TPolyClosedState): TArrayOfArrayOfFloatPoint; overload;
{$if defined(UNIT_TEST)}
    function GetPathData(const AViewport: TFloatRect; const AScale: Single = 1.0): TArrayOfArrayOfFloatPoint; overload;
    function GetPathData(AViewportWidth, AViewportHeight: Single): TArrayOfArrayOfFloatPoint; overload;
    function GetPathData: TArrayOfArrayOfFloatPoint; overload;
{$ifend}
    function GetControlPoints(const AViewport: TFloatRect): TArrayOfArrayOfFloatPoint; deprecated 'Unused and now incomplete';
    function GetMarkerVertices(const AViewport: TFloatRect): TMarkerVertices;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); override;
    property ShapeKind: TSvgShapeKind read FProperties.Kind write FProperties.Kind;
    property PathCommands: TSvgPathCommands read FPathCommands;
    property PathLength: Single read FPathLength write FPathLength;
    property HasPathLength: Boolean read FHasPathLength;
  end;


//------------------------------------------------------------------------------
//
//      TSvgDefsNode
//
//------------------------------------------------------------------------------
// Represents a <defs> node.
//------------------------------------------------------------------------------
  TSvgDefsNode = class(TSvgCustomGroupNode)
  protected
    function GetElementTag: UTF8String; override;
    function GetIsRenderable: Boolean; override;
  end;


//------------------------------------------------------------------------------
//
//      TSvgSymbolNode
//
//------------------------------------------------------------------------------
// Represents a <symbol> node.
//------------------------------------------------------------------------------
  TSvgSymbolNode = class(TSvgCustomGroupNode)
  private
    FX: TSvgLength;
    FY: TSvgLength;
    FWidth: TSvgLength;
    FHeight: TSvgLength;
    FViewBox: TSvgViewBox;
    FPreserveAspectRatio: TSvgPreserveAspectRatio;
  protected
    function GetElementTag: UTF8String; override;
    function GetIsRenderable: Boolean; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property X: TSvgLength read FX write FX;
    property Y: TSvgLength read FY write FY;
    property Width: TSvgLength read FWidth write FWidth;
    property Height: TSvgLength read FHeight write FHeight;
    property ViewBox: TSvgViewBox read FViewBox write FViewBox;
    property PreserveAspectRatio: TSvgPreserveAspectRatio read FPreserveAspectRatio write FPreserveAspectRatio;
  end;


//------------------------------------------------------------------------------
//
//      TSvgSymbolInstanceNode
//
//------------------------------------------------------------------------------
// Represents an expanded <symbol> instance created when resolving a <use>.
// Viewport sizing and viewBox-to-target mapping are deferred to render/bounds
// time via ComputeViewport so percentage lengths on <use> and <symbol> resolve
// against the active parent viewport rather than at parse time.
//------------------------------------------------------------------------------
  TSvgUseNode = class;

  TSvgSymbolInstanceNode = class(TSvgCustomGroupNode)
  private
    FUseNode: TSvgUseNode;
    FSymbolNode: TSvgSymbolNode;
(*
    FViewBox: TSvgViewBox;
    FPreserveAspectRatio: TSvgPreserveAspectRatio;
    FUseWidth: TSvgLength;
    FUseHeight: TSvgLength;
    FSymbolX: TSvgLength;
    FSymbolY: TSvgLength;
    FSymbolWidth: TSvgLength;
    FSymbolHeight: TSvgLength;
*)
    FOverflowHidden: Boolean;
  protected
    function GetIsRenderable: Boolean; override;

  public

    function Clone(AParent: TSvgNode = nil): TSvgNode; override;

    // Resolves the symbol's viewport against AParentViewport and outputs:
    //   AViewMat        - viewBox-to-target transform (identity if no viewBox)
    //   ASymbolViewport - Internal coordinate space for child percentage lengths
    //   ATargetRect     - Viewport clip rect in the symbol's coordinate space (before AViewMat)
    //   AHasViewport    - False when no viewBox and no effective size exist (behaves like <g>)
    procedure ComputeViewport(const AParentViewport: TFloatRect;
      out AViewMat: TFloatMatrix;
      out ASymbolViewport: TFloatRect;
      out ATargetRect: TFloatRect;
      out AHasViewport: Boolean);
    function GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    function GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect; override;

    // True if overflow is hidden (default for <symbol>) and the renderer
    // should clip children to the viewport target rect.
    property OverflowHidden: Boolean read FOverflowHidden write FOverflowHidden;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeDisplacementMapNode
//
//------------------------------------------------------------------------------
// Filter: feDisplacementMap
//------------------------------------------------------------------------------
  TSvgFeDisplacementMapNode = class(TSvgFilterPrimitiveNode)
  private
    FScale: Single;
    FXChannelSelector: TSvgChannelSelector;
    FYChannelSelector: TSvgChannelSelector;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
    function GetElementTag: UTF8String; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property Scale: Single read FScale write FScale;
    property XChannelSelector: TSvgChannelSelector read FXChannelSelector write FXChannelSelector;
    property YChannelSelector: TSvgChannelSelector read FYChannelSelector write FYChannelSelector;
  end;

//------------------------------------------------------------------------------
//
//      TSvgFeTileNode
//
//------------------------------------------------------------------------------
// Filter: feTile
//------------------------------------------------------------------------------
  TSvgFeTileNode = class(TSvgFilterPrimitiveNode)
  protected
    function GetElementTag: UTF8String; override;
  public
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeConvolveMatrixNode
//
//------------------------------------------------------------------------------
// Filter: feConvolveMatrix
//------------------------------------------------------------------------------
  TSvgFeConvolveMatrixNode = class(TSvgFilterPrimitiveNode)
  private
    FOrderX: Integer;
    FOrderY: Integer;
    FKernelMatrix: TArrayOfFloat;
    FDivisor: Single;
    FHasDivisor: Boolean;
    FBias: Single;
    FTargetX: Integer;
    FHasTargetX: Boolean;
    FTargetY: Integer;
    FHasTargetY: Boolean;
    FEdgeMode: TSvgEdgeMode;
    FKernelUnitLengthX: Single;
    FKernelUnitLengthY: Single;
    FPreserveAlpha: Boolean;
    function GetEffectiveTargetX: Integer;
    function GetEffectiveTargetY: Integer;
    function GetEffectiveDivisor: Single;
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;

    property OrderX: Integer read FOrderX write FOrderX;
    property OrderY: Integer read FOrderY write FOrderY;
    property KernelMatrix: TArrayOfFloat read FKernelMatrix write FKernelMatrix;
    property Divisor: Single read FDivisor write FDivisor;
    property HasDivisor: Boolean read FHasDivisor write FHasDivisor;
    property EffectiveDivisor: Single read GetEffectiveDivisor;
    property Bias: Single read FBias write FBias;
    property TargetX: Integer read FTargetX write FTargetX;
    property HasTargetX: Boolean read FHasTargetX write FHasTargetX;
    property EffectiveTargetX: Integer read GetEffectiveTargetX;
    property TargetY: Integer read FTargetY write FTargetY;
    property HasTargetY: Boolean read FHasTargetY write FHasTargetY;
    property EffectiveTargetY: Integer read GetEffectiveTargetY;
    property EdgeMode: TSvgEdgeMode read FEdgeMode write FEdgeMode;
    property KernelUnitLengthX: Single read FKernelUnitLengthX write FKernelUnitLengthX;
    property KernelUnitLengthY: Single read FKernelUnitLengthY write FKernelUnitLengthY;
    property PreserveAlpha: Boolean read FPreserveAlpha write FPreserveAlpha;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeImageNode
//
//------------------------------------------------------------------------------
// Filter: feImage
//------------------------------------------------------------------------------
  TSvgFeImageNode = class(TSvgFilterPrimitiveNode)
  private
    FHref: UTF8String;
    FPreserveAspectRatio: TSvgPreserveAspectRatio;
    FResolvedTargetNode: TSvgNode;
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
    procedure ResolveFilterNode(NamedResults: TSvgFilterPrimitiveNode.TNamedResults; ADefault: TSvgFilterInputKind); override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;

    property Href: UTF8String read FHref write FHref;
    property PreserveAspectRatio: TSvgPreserveAspectRatio read FPreserveAspectRatio write FPreserveAspectRatio;
    property ResolvedTargetNode: TSvgNode read FResolvedTargetNode write FResolvedTargetNode;
  end;


//------------------------------------------------------------------------------
//
//      TSvgFeDiffuseLightingNode
//      TSvgFeSpecularLightingNode
//
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// Light Source Nodes (feDistantLight, fePointLight, feSpotLight)
//------------------------------------------------------------------------------
  TSvgLightNode = class abstract(TSvgNode)
  protected
    function GetIsRenderable: Boolean; override;
  end;

  TSvgFeDistantLightNode = class(TSvgLightNode)
  private
    FAzimuth: Single;
    FElevation: Single;
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;

    property Azimuth: Single read FAzimuth write FAzimuth;
    property Elevation: Single read FElevation write FElevation;
  end;

  TSvgFePointLightNode = class(TSvgLightNode)
  private
    FX: Single;
    FY: Single;
    FZ: Single;
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;

    property X: Single read FX write FX;
    property Y: Single read FY write FY;
    property Z: Single read FZ write FZ;
  end;

  TSvgFeSpotLightNode = class(TSvgLightNode)
  private
    FX: Single;
    FY: Single;
    FZ: Single;
    FPointsAtX: Single;
    FPointsAtY: Single;
    FPointsAtZ: Single;
    FSpecularExponent: Single;
    FLimitingConeAngle: Single;
    FHasLimitingConeAngle: Boolean;
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;

    property X: Single read FX write FX;
    property Y: Single read FY write FY;
    property Z: Single read FZ write FZ;
    property PointsAtX: Single read FPointsAtX write FPointsAtX;
    property PointsAtY: Single read FPointsAtY write FPointsAtY;
    property PointsAtZ: Single read FPointsAtZ write FPointsAtZ;
    property SpecularExponent: Single read FSpecularExponent write FSpecularExponent;
    property LimitingConeAngle: Single read FLimitingConeAngle write FLimitingConeAngle;
    property HasLimitingConeAngle: Boolean read FHasLimitingConeAngle write FHasLimitingConeAngle;
  end;


//------------------------------------------------------------------------------
// Lighting Filter Primitive Base & Nodes (feDiffuseLighting, feSpecularLighting)
//------------------------------------------------------------------------------
  TSvgLightingFilterNode = class abstract(TSvgFilterPrimitiveNode)
  private
    FSurfaceScale: Single;
    FLightingColor: TSvgColor;
    FKernelUnitLengthX: Single;
    FKernelUnitLengthY: Single;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    function GetLightNode: TSvgLightNode;

    property SurfaceScale: Single read FSurfaceScale write FSurfaceScale;
    property LightingColor: TSvgColor read FLightingColor write FLightingColor;
    property KernelUnitLengthX: Single read FKernelUnitLengthX write FKernelUnitLengthX;
    property KernelUnitLengthY: Single read FKernelUnitLengthY write FKernelUnitLengthY;
  end;

  TSvgFeDiffuseLightingNode = class(TSvgLightingFilterNode)
  private
    FDiffuseConstant: Single;
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;

    property DiffuseConstant: Single read FDiffuseConstant write FDiffuseConstant;
  end;

  TSvgFeSpecularLightingNode = class(TSvgLightingFilterNode)
  private
    FSpecularConstant: Single;
    FSpecularExponent: Single;
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;

    property SpecularConstant: Single read FSpecularConstant write FSpecularConstant;
    property SpecularExponent: Single read FSpecularExponent write FSpecularExponent;
  end;


//------------------------------------------------------------------------------
//
//      TSvgUseNode
//
//------------------------------------------------------------------------------
// Represents a <use> node.
//------------------------------------------------------------------------------
  TSvgUseNode = class(TSvgCustomGroupNode)
  private
    FHref: UTF8String;
    FX: TSvgLength;
    FY: TSvgLength;
    FWidth: TSvgLength;
    FHeight: TSvgLength;
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    function CanCull: boolean; override;
    function GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    function GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property Href: UTF8String read FHref write FHref;
    property X: TSvgLength read FX write FX;
    property Y: TSvgLength read FY write FY;
    property Width: TSvgLength read FWidth write FWidth;
    property Height: TSvgLength read FHeight write FHeight;
  end;


//------------------------------------------------------------------------------
//
//      TSvgImageNode
//
//------------------------------------------------------------------------------
// TSvgImageNode represents an SVG <image> element used for embedding raster
// images (PNG, JPEG, BMP) or nested vector graphics via URL references or
// base64 data URIs.
//------------------------------------------------------------------------------
  TSvgImageNode = class(TSvgNode)
  private
    FX: TSvgLength;
    FY: TSvgLength;
    FWidth: TSvgLength;
    FHeight: TSvgLength;
    FHref: UTF8String;
    FFragmentId: UTF8String;
    FPreserveAspectRatio: TSvgPreserveAspectRatio;
    FResolvedTargetNode: TSvgNode;
    procedure SetResolvedTargetNode(const Value: TSvgNode);
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    destructor Destroy; override;

    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    function GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    property X: TSvgLength read FX write FX;
    property Y: TSvgLength read FY write FY;
    property Width: TSvgLength read FWidth write FWidth;
    property Height: TSvgLength read FHeight write FHeight;
    property Href: UTF8String read FHref write FHref;
    property FragmentId: UTF8String read FFragmentId write FFragmentId;
    property PreserveAspectRatio: TSvgPreserveAspectRatio read FPreserveAspectRatio write FPreserveAspectRatio;
    property ResolvedTargetNode: TSvgNode read FResolvedTargetNode write SetResolvedTargetNode;
  end;


//------------------------------------------------------------------------------
//
//      TSvgTextPositioningNode
//
//------------------------------------------------------------------------------
// TSvgTextPositioningNode is the base AST node class for SVG text positioning
// elements (<text> and <tspan>). It maintains absolute/relative coordinate
// offsets (x, y, dx, dy) and raw string content.
//------------------------------------------------------------------------------

  TSvgTextPositioningNode = class(TSvgCustomGroupNode)
  private type
    TSvgTextProperties = set of (tpTextLength, tpAnonymous);
  private
    FSpecified: TSvgTextProperties;
  private
    FXArray: TArrayOfSvgLength;
    FYArray: TArrayOfSvgLength;
    FDxArray: TArrayOfSvgLength;
    FDyArray: TArrayOfSvgLength;
    FRotate: TArrayOfFloat;
    FTextContent: UnicodeString;
    FTextLength: TSvgLength;
    FLengthAdjust: TSvgLengthAdjust;
    function GetDx: TSvgLength;
    function GetDy: TSvgLength;
    function GetX: TSvgLength;
    function GetY: TSvgLength;
    function GetHasDx: Boolean;
    function GetHasDy: Boolean;
    function GetHasX: Boolean;
    function GetHasY: Boolean;
    function GetHasTextLength: Boolean;
  protected
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    function GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    function GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    function CanCull: boolean; override;
    function NeedsOffscreenIsolation(ADocumentRoot: TSvgNode): Boolean; override;
    function InheritsBlendMode: Boolean; override;
    // IsTextRoot: Returns True for root text elements (<text>, <textArea>) whose
    // element-level opacity, clip-path, and mask are composited at the element
    // level (by RenderNode, RenderTextNode, or RenderFilter), and False for
    // inline child spans (<tspan>, <textPath>) rendered within a parent text root.
    // Dependency: TSvgRenderer.RenderTextPathData (GetAccumulatedTextOpacity)
    // stops accumulating opacity at any node where IsTextRoot returns True so
    // root text opacity is not applied twice.
    function IsTextRoot: Boolean; virtual;
    property X: TSvgLength read GetX;
    property Y: TSvgLength read GetY;
    property Dx: TSvgLength read GetDx;
    property Dy: TSvgLength read GetDy;
    property XArray: TArrayOfSvgLength read FXArray write FXArray;
    property YArray: TArrayOfSvgLength read FYArray write FYArray;
    property DxArray: TArrayOfSvgLength read FDxArray write FDxArray;
    property DyArray: TArrayOfSvgLength read FDyArray write FDyArray;
    property Rotate: TArrayOfFloat read FRotate write FRotate;
    property HasX: Boolean read GetHasX;
    property HasY: Boolean read GetHasY;
    property HasDx: Boolean read GetHasDx;
    property HasDy: Boolean read GetHasDy;
    property TextContent: UnicodeString read FTextContent write FTextContent;
    property TextLength: TSvgLength read FTextLength write FTextLength;
    property HasTextLength: Boolean read GetHasTextLength;
    property LengthAdjust: TSvgLengthAdjust read FLengthAdjust write FLengthAdjust;
  end;


//------------------------------------------------------------------------------
//
//      TSvgTextNode
//
//------------------------------------------------------------------------------
// TSvgTextNode represents the SVG <text> root text container element.
//------------------------------------------------------------------------------
  TSvgTextNode = class(TSvgTextPositioningNode)
  protected
    function GetElementTag: UTF8String; override;
  public
    function HandlesOwnOffscreen: Boolean; override;
    function IsTextRoot: Boolean; override;
  end;


//------------------------------------------------------------------------------
//
//      TSvgTSpanNode
//
//------------------------------------------------------------------------------
// TSvgTSpanNode represents the SVG <tspan> sub-string positioning element.
//------------------------------------------------------------------------------
  TSvgTSpanNode = class(TSvgTextPositioningNode)
  protected
    function GetElementTag: UTF8String; override;
  end;


//------------------------------------------------------------------------------
//
//      TSvgTextPathNode
//
//------------------------------------------------------------------------------
// TSvgTextPathNode represents the SVG <textPath> sub-element used to render text
// aligned along vector path contours referenced via Href.
//------------------------------------------------------------------------------
  TSvgTextPathNode = class(TSvgTextPositioningNode)
  private
    FHref: UTF8String;
    FStartOffset: TSvgLength;
    FResolvedPathNode: TSvgPathNode;
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    function GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    property Href: UTF8String read FHref write FHref;
    property StartOffset: TSvgLength read FStartOffset write FStartOffset;
    property ResolvedPathNode: TSvgPathNode read FResolvedPathNode write FResolvedPathNode;
  end;


//------------------------------------------------------------------------------
//
//      TSvgTextAreaNode
//
//------------------------------------------------------------------------------
// TSvgTextAreaNode represents the SVG <textArea> multiline wrapped text block
// element.
//------------------------------------------------------------------------------
  TSvgTextAreaNode = class(TSvgTextPositioningNode)
  private
    FWidth: TSvgLength;
    FHeight: TSvgLength;
  protected
    function GetElementTag: UTF8String; override;
    function DumpNode(Indent: Integer = 0): string; override;
  public
    constructor Create(AParent: TSvgNode = nil); override;
    function Clone(AParent: TSvgNode = nil): TSvgNode; override;
    procedure ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean = False); overload; override;
    function GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect; override;
    function IsTextRoot: Boolean; override;
    property Width: TSvgLength read FWidth write FWidth;
    property Height: TSvgLength read FHeight write FHeight;
  end;


//------------------------------------------------------------------------------
//
//      Misc. vector parsers
//
//------------------------------------------------------------------------------
function ParseFloatArray(Values: TValuePUtf8Char): TArrayOfFloat;
function ParseLengthArray(Values: TValuePUtf8Char): TArrayOfSvgLength;
function ParseStrokeDashArray(Values: TValuePUtf8Char): TArrayOfSvgLength;

function ParsePolylinePath(AValues: TValuePUtf8Char; AClosed: Boolean): TArrayOfFloatPoint; overload;
{$if defined(UNIT_TEST)}
function ParsePolylinePath(const AValues: string; AClosed: Boolean): TArrayOfArrayOfFloatPoint; overload;
{$ifend}


//------------------------------------------------------------------------------
//
//      Angle Value Parser
//
//------------------------------------------------------------------------------
function TryParseSvgAngle(var AValue: TValuePUtf8Char; out Value: Single; Skip: boolean): boolean;
function ParseSvgAngle(const AValue: TValuePUtf8Char): Single;


//------------------------------------------------------------------------------
//
//      Transform Parser
//
//------------------------------------------------------------------------------
function ParseSvgTransform(AValue: TValuePUtf8Char): TFloatMatrix; overload;
{$if defined(UNIT_TEST)}
function ParseSvgTransform(const AValue: UTF8String): TFloatMatrix; overload;
{$ifend}


//------------------------------------------------------------------------------
//
//      XML Parsing
//
//------------------------------------------------------------------------------
function ParseSvgXml(AText: TValuePUtf8Char): TSvgDocumentNode; overload;
function ParseSvgXml(AText: TValuePUtf8Char; var AErrorMessage: string): TSvgDocumentNode; overload;
function ParseSvgXml(AText: PAnsiChar; TextLen: NativeInt): TSvgDocumentNode; overload;
function ParseSvgXml(AText: PAnsiChar; TextLen: NativeInt; var AErrorMessage: string): TSvgDocumentNode; overload;
function ParseSvgXml(const AText: UTF8String): TSvgDocumentNode; overload;
function ParseSvgXml(const AText: UTF8String; var AErrorMessage: string): TSvgDocumentNode; overload;

const
  sWhiteSpaceSeparators = [' ', #9, #10, #13];
  sListSeparators = [' ', ',', #9, #10, #13];

//------------------------------------------------------------------------------

{$if defined(BENCHMARK_FLATTEN)}
var SvgVertexCount: Int64 = 0;
{$ifend}

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
{$if defined(MSWINDOWS)}
  Windows,
{$elseif defined(POSIX)}
  Posix.SysMman,
  Posix.Unistd;
{$ifend}
  Generics.Defaults,
  Types,
  Math,
{$ifndef FPC}
  System.Hash,
{$endif}
  GR32_Math,
  GR32_Paths,
  GR32.SVG.Xml,
  GR32.SVG.Css;

//------------------------------------------------------------------------------

{$if defined(MSWINDOWS)}
function PatchPointer(const Address, Value: Pointer): Boolean;
var
  OldProtect: DWORD;
begin
  Result := VirtualProtect(Address, SizeOf(Pointer), PAGE_READWRITE, OldProtect);

  if (Result) then
  begin
    PPointer(Address)^ := Value;

    VirtualProtect(Address, SizeOf(Pointer), OldProtect, OldProtect);
  end;
end;
{$elseif defined(POSIX)}
var
  PosixPageSize: Integer = 0;

function PatchPointer(const Address, Value: Pointer): Boolean;
var
  AlignedAddress: UIntPtr;
begin
  AlignedAddress := UIntPtr(Address) and (not (PosixPageSize - 1));

  Result := (mprotect(Pointer(AlignedAddress), PosixPageSize, PROT_READ or PROT_WRITE) = 0);

  if (Result) then
    PPointer(Address)^ := Value;
end;
{$else}
function PatchPointer(const Address, Value: Pointer): Boolean;
begin
  Result := False;
end;
{$ifend}

//------------------------------------------------------------------------------

// TryValueToUtf8 unescapes XML entity references (&lt;, &gt;, &amp;, &quot;, &apos;, and numeric entities)
function IsUtf8(AParser: TXmlParser): boolean;
var
  p: PAnsiChar;
  Len: PtrInt;
begin
  p := AParser.Value.Buffer;
  Len := AParser.Value.Len;
  while (Len > 0) do
    if (p^ = '&') then
      Exit(True)
    else
    begin
      Inc(p);
      Dec(Len);
    end;

  Result := False;
end;

function TryValueToUtf8(AParser: TXmlParser; out AUtf8: RawUtf8): boolean;
var
  SaveKind: TXmlToken;
begin
  SaveKind := AParser.Kind;
  Result := AParser.ValueToUtf8(AUtf8);
  if (not Result) then
    // ValueToUtf8 sets an error state if it can't unescape
    AParser.Kind := SaveKind;
end;

//------------------------------------------------------------------------------

procedure NormalizeLinebreaksInline(var Text: UnicodeString);
const
  // In Little-Endian UTF-16:
  // #$000D (#13 / CR) is $000D
  // #$000A (#10 / LF) is $000A
  // Combined as 32-bit Cardinal: (LF shl 16) or CR = $000A000D
  cCRLF = Cardinal($000A000D);
var
  Len, Index: Integer;
  Replacements: integer;
  pRead: PCardinal;
  pWrite: PChar;
begin
  Len := Length(Text);
  if Len < 2 then
    Exit;

  pRead := PCardinal(Text);
  pWrite := PChar(pRead);
  Replacements := 0;
  Index := 1;

  // Process 2 characters (4 bytes) at a time using PCardinal lookahead
  while Index < Len do
    if (pRead^ = cCRLF) then
    begin
      // Replace CRLF pair with a single LF character (#10)
      pWrite^ := #10;
      Inc(pWrite);
      Inc(pRead); // Advance 2 chars = 4 bytes
      Inc(Index, 2);
      Inc(Replacements);
    end else
    begin
      // No need to write unless we have made replacements
      if (Replacements > 0) then
        pWrite^ := PChar(pRead)^;
      // Advance by one character
      Inc(pWrite);
      Inc(PChar(pRead));
      Inc(Index);
    end;

  // Copy remaining single tail character if present
  if (Replacements > 0) then
  begin
    if (Index = Len) then
      pWrite^ := PChar(pRead)^;

    // Truncate string to actual written length if replacements occurred
    SetLength(Text, Len - Replacements);
  end;
end;

//------------------------------------------------------------------------------
//
//      NormalizeTextWhitespace
//
//------------------------------------------------------------------------------
// Performs tree-order (document-order) SVG/CSS whitespace normalization across
// a root text positioning subtree (<text>, <textArea>, etc.) after all raw
// text fragments and child <tspan>/<textPath> nodes have been parsed.
//
// Handles mixed white-space / xml:space modes across parent and child nodes,
// collapsing across element boundaries, trimming leading/trailing collapsible
// spaces per text chunk, and pruning empty parser-synthesized anonymous spans.
//------------------------------------------------------------------------------
procedure NormalizeTextWhitespace(ARoot: TSvgTextPositioningNode);
var
  IsTextArea: Boolean;
  PrevWasSpace: Boolean;
  LastNode: TSvgTextPositioningNode;
  LastWasCollapsibleSpace: Boolean;

  procedure TrimTrailingCollapsibleSpace;
  var
    S: UnicodeString;
  begin
    if LastWasCollapsibleSpace and (LastNode <> nil) then
    begin
      S := LastNode.FTextContent;
      if (Length(S) > 0) and (S[Length(S)] = ' ') then
      begin
        SetLength(S, Length(S) - 1);
        LastNode.FTextContent := S;
      end;
      LastWasCollapsibleSpace := False;
    end;
  end;

  procedure ProcessNode(ANode: TSvgTextPositioningNode);
  var
    Src, Dst: UnicodeString;
    i, OutLen: Integer;
    Ch: Char;
    Mode: TSvgWhiteSpace;
    Child: TSvgNode;
  begin
    if (ANode <> ARoot) and ANode.IsDisplayNone then
      Exit;

    // A child positioning node with explicit x or y starts a new text chunk.
    // Trim any trailing collapsible space from the previous chunk and reset collapsing state.
    if (not IsTextArea) and (ANode <> ARoot) and (ANode.HasX or ANode.HasY) then
    begin
      TrimTrailingCollapsibleSpace;
      PrevWasSpace := True;
      LastNode := nil;
      LastWasCollapsibleSpace := False;
    end;

    Src := ANode.FTextContent;
    if (Src <> '') then
    begin
      Mode := ANode.WhiteSpace;
      SetLength(Dst, Length(Src));
      OutLen := 0;

      case Mode of
        wsPre, wsPreWrap, wsBreakSpaces:
          begin
            for i := 1 to Length(Src) do
            begin
              Ch := Src[i];
              if IsTextArea then
              begin
                case Ch of
                  #10, #11, #13:
                    begin
                      Inc(OutLen);
                      Dst[OutLen] := #10;
                      PrevWasSpace := False;
                      LastWasCollapsibleSpace := False;
                    end;

                  #9, ' ':
                    begin
                      Inc(OutLen);
                      Dst[OutLen] := ' ';
                      PrevWasSpace := True;
                      LastWasCollapsibleSpace := False;
                    end;
                else
                  Inc(OutLen);
                  Dst[OutLen] := Ch;
                  PrevWasSpace := False;
                  LastWasCollapsibleSpace := False;
                end;
              end else
              begin
                // In SVG <text>/<tspan>/<textPath>, preserved newlines and tabs map to single spaces,
                // while explicit <tbreak/> (#11) always emits a line break (#10).
                if (Ch = #11) then
                begin
                  Inc(OutLen);
                  Dst[OutLen] := #10;
                  PrevWasSpace := False;
                  LastWasCollapsibleSpace := False;
                end else
                if (Ord(Ch) <= 32) and (Byte(Ord(Ch)) in [9, 10, 13, 32]) then
                begin
                  Inc(OutLen);
                  Dst[OutLen] := ' ';
                  PrevWasSpace := True;
                  LastWasCollapsibleSpace := False;
                end else
                begin
                  Inc(OutLen);
                  Dst[OutLen] := Ch;
                  PrevWasSpace := False;
                  LastWasCollapsibleSpace := False;
                end;
              end;
            end;
          end;

        wsPreLine:
          begin
            if IsTextArea then
            begin
              for i := 1 to Length(Src) do
              begin
                Ch := Src[i];
                if (Ch = #10) or (Ch = #11) or (Ch = #13) then
                begin
                  // Trim any collapsible space immediately preceding a preserved line break
                  if LastWasCollapsibleSpace then
                  begin
                    if (OutLen > 0) and (Dst[OutLen] = ' ') then
                    begin
                      Dec(OutLen);
                      LastWasCollapsibleSpace := False;
                    end else
                      TrimTrailingCollapsibleSpace;
                  end;
                  Inc(OutLen);
                  Dst[OutLen] := #10;
                  PrevWasSpace := True;
                  LastWasCollapsibleSpace := False;
                end else
                if (Ch = ' ') or (Ch = #9) then
                begin
                  if not PrevWasSpace then
                  begin
                    Inc(OutLen);
                    Dst[OutLen] := ' ';
                    PrevWasSpace := True;
                    LastWasCollapsibleSpace := True;
                  end;
                end else
                begin
                  Inc(OutLen);
                  Dst[OutLen] := Ch;
                  PrevWasSpace := False;
                  LastWasCollapsibleSpace := False;
                end;
              end;
            end else
            begin
              // In SVG <text>/<tspan>/<textPath>, pre-line collapses whitespace sequences;
              // explicit <tbreak/> (#11) always produces a line break (#10).
              for i := 1 to Length(Src) do
              begin
                Ch := Src[i];
                if (Ch = #11) then
                begin
                  if LastWasCollapsibleSpace then
                  begin
                    if (OutLen > 0) and (Dst[OutLen] = ' ') then
                    begin
                      Dec(OutLen);
                      LastWasCollapsibleSpace := False;
                    end else
                      TrimTrailingCollapsibleSpace;
                  end;
                  Inc(OutLen);
                  Dst[OutLen] := #10;
                  PrevWasSpace := True;
                  LastWasCollapsibleSpace := False;
                end else
                if (Ord(Ch) <= 32) and (Byte(Ord(Ch)) in [9, 10, 13, 32]) then
                begin
                  if not PrevWasSpace then
                  begin
                    Inc(OutLen);
                    Dst[OutLen] := ' ';
                    PrevWasSpace := True;
                    LastWasCollapsibleSpace := True;
                  end;
                end else
                begin
                  Inc(OutLen);
                  Dst[OutLen] := Ch;
                  PrevWasSpace := False;
                  LastWasCollapsibleSpace := False;
                end;
              end;
            end;
          end;

      else // wsNormal, wsNoWrap

        for i := 1 to Length(Src) do
        begin
          Ch := Src[i];

          if (Ch = #11) then
          begin
            // Explicit <tbreak/> always produces a line break (#10)
            if LastWasCollapsibleSpace then
            begin
              if (OutLen > 0) and (Dst[OutLen] = ' ') then
              begin
                Dec(OutLen);
                LastWasCollapsibleSpace := False;
              end else
                TrimTrailingCollapsibleSpace;
            end;
            Inc(OutLen);
            Dst[OutLen] := #10;
            PrevWasSpace := True;
            LastWasCollapsibleSpace := False;
          end else
          if (Ord(Ch) <= 32) and (Byte(Ord(Ch)) in [9, 10, 13, 32]) then
          begin
            if not PrevWasSpace then
            begin
              Inc(OutLen);
              Dst[OutLen] := ' ';
              PrevWasSpace := True;
              LastWasCollapsibleSpace := True;
            end;
          end else
          begin
            Inc(OutLen);
            Dst[OutLen] := Ch;
            PrevWasSpace := False;
            LastWasCollapsibleSpace := False;
          end;
        end;

      end;

      SetLength(Dst, OutLen);
      ANode.FTextContent := Dst;
      if (OutLen > 0) then
        LastNode := ANode;
    end;

    for Child in ANode.Children do
      if Child is TSvgTextPositioningNode then
        ProcessNode(TSvgTextPositioningNode(Child));
  end;

  procedure PruneEmptyAnonymousSpans(ANode: TSvgTextPositioningNode);
  var
    i: Integer;
    Child: TSvgNode;
  begin
    for i := ANode.Children.Count - 1 downto 0 do
    begin
      Child := ANode.Children[i];

      if (Child is TSvgTextPositioningNode) then
      begin
        PruneEmptyAnonymousSpans(TSvgTextPositioningNode(Child));
        if (Child is TSvgTSpanNode) and
           (tpAnonymous in TSvgTSpanNode(Child).FSpecified) and
           (TSvgTSpanNode(Child).FTextContent = '') and
           (TSvgTSpanNode(Child).Children.Count = 0) then
          ANode.Children.Delete(i);
      end;
    end;
  end;

begin
  IsTextArea := (ARoot is TSvgTextAreaNode);
  PrevWasSpace := True;
  LastNode := nil;
  LastWasCollapsibleSpace := False;

  ProcessNode(ARoot);
  TrimTrailingCollapsibleSpace;
  PruneEmptyAnonymousSpans(ARoot);
end;

//------------------------------------------------------------------------------
//
//      SvgKeywordDictionary
//
//------------------------------------------------------------------------------
type
  TSvgTagKeyword = (tagNone, tagSvg, tagG, tagUse, tagDefs, tagStop, tagMask, tagPath, tagRect, tagLine, tagStyle, tagCircle,
    tagLineargradient, tagRadialgradient, tagConicgradient, tagClippath, tagPattern, tagMarker, tagEllipse, tagPolyline, tagPolygon, tagSymbol,
    tagFilter, tagFegaussianblur, tagFecolormatrix, tagFeblend, tagFecomposite, tagFemerge, tagFemergenode, tagFeoffset, tagFeflood,
    tagFedropshadow, tagFemorphology, tagFecomponenttransfer, tagFefuncR, tagFefuncG, tagFefuncB, tagFefuncA, tagFeturbulence,
    tagFedisplacementmap, tagFetile, tagFeconvolvematrix, tagFeimage, tagFediffuselighting, tagFespecularlighting,
    tagFedistantlight, tagFepointlight, tagFespotlight, tagImage, tagSwitch, tagText, tagTspan, tagTextpath, tagTextarea, tagTbreak,
    tagMeshgradient, tagMeshrow, tagMeshpatch, tagTitle);

const
  sSvgTagKeywords: array[TSvgTagKeyword] of UTF8String = (
    '', 'svg', 'g', 'use', 'defs', 'stop', 'mask', 'path', 'rect', 'line', 'style', 'circle',
    'linearGradient', 'radialgradient', 'conicGradient', 'clipPath', 'pattern', 'marker', 'ellipse', 'polyline', 'polygon', 'symbol',
    'filter', 'feGaussianblur', 'feColormatrix', 'feBlend', 'feComposite', 'feMerge', 'feMergenode', 'feOffset', 'feFlood',
    'feDropShadow', 'feMorphology', 'feComponentTransfer', 'feFuncR', 'feFuncG', 'feFuncB', 'feFuncA', 'feTurbulence',
    'feDisplacementMap', 'feTile', 'feConvolveMatrix', 'feImage', 'feDiffuseLighting', 'feSpecularLighting', 'feDistantLight',
    'fePointLight', 'feSpotLight', 'image', 'switch', 'text', 'tspan', 'textPath', 'textArea', 'tbreak',
    'meshGradient', 'meshRow', 'meshPatch', 'title'
  );

var
  SvgKeywordDictionary: TSvgKeywordDictionary<TSvgTagKeyword>;


//------------------------------------------------------------------------------
//
//      SvgStopTagDictionary
//
//------------------------------------------------------------------------------
const
  sSvgStopTagKeywords: array[TSvgStopTagKeyword] of UTF8String = ('', 'offset', 'stop-color', 'stop-opacity', 'style', 'path',
    'color', 'id', 'class', 'classname');

var
  SvgStopTagDictionary: TSvgKeywordDictionary<TSvgStopTagKeyword>;

function SvgStopTagLookup(const AKeyword: TValuePUtf8Char; var AValue: TSvgStopTagKeyword): boolean;
begin
  Result := SvgStopTagDictionary.Lookup(AKeyword, AValue);
end;

//------------------------------------------------------------------------------
//
//      SvgAttributeKeywordDictionary
//
//------------------------------------------------------------------------------
const
  sSvgAttributeKeywords: array[TSvgAttributeKeyword] of UTF8String = (
    '',
    'id',
    'class',
    'classname',
    'transform',
    'display',
    'visibility',
    'overflow',
    'color',
    'background-color',
    'fill',
    'fill-opacity',
    'fill-rule',
    'clip-rule',
    'stroke',
    'stroke-opacity',
    'stroke-width',
    'stroke-linecap',
    'stroke-linejoin',
    'stroke-miterlimit',
    'stroke-dasharray',
    'stroke-dashoffset',
    'marker-start',
    'marker-mid',
    'marker-end',
    'marker',
    'paint-order',
    'mix-blend-mode',
    'isolation',
    'filter',
    'enable-background',
    'requiredFeatures',
    'requiredExtensions',
    'systemLanguage',
    'style',
    'opacity',
    'clip',
    'clip-path',
    'mask',
    'font',
    'font-family',
    'font-size',
    'font-weight',
    'font-style',
    'text-anchor',
    'text-align',
    'text-decoration',
    'x',
    'y',
    'z',
    'dx',
    'dy',
    'rotate',
    'href',
    'xlink:href',
    'startOffset',
    'textLength',
    'lengthAdjust',
    'spreadMethod',
    'gradientUnits',
    'gradientTransform',
    'x1',
    'y1',
    'x2',
    'y2',
    'cx',
    'cy',
    'r',
    'fx',
    'fy',
    'clipPathUnits',
    'maskUnits',
    'maskContentUnits',
    'mask-type',
    'patternUnits',
    'patternContentUnits',
    'patternTransform',
    'viewBox',
    'preserveAspectRatio',
    'in',
    'in2',
    'result',
    'stdDeviation',
    'type',
    'values',
    'mode',
    'operator',
    'k1',
    'k2',
    'k3',
    'k4',
    'flood-color',
    'flood-opacity',
    'filterUnits',
    'primitiveUnits',
    'refX',
    'refY',
    'markerWidth',
    'markerHeight',
    'markerUnits',
    'angle',
    'startAngle',
    'endAngle',
    'orient',
    'width',
    'height',
    'src',
    'd',
    'rx',
    'ry',
    'points',
    'letter-spacing',
    'tableValues',
    'slope',
    'intercept',
    'amplitude',
    'exponent',
    'offset',
    'radius',
    'baseFrequency',
    'numOctaves',
    'seed',
    'stitchTiles',
    'scale',
    'xChannelSelector',
    'yChannelSelector',
    'order',
    'kernelMatrix',
    'divisor',
    'bias',
    'targetX',
    'targetY',
    'edgeMode',
    'kernelUnitLength',
    'preserveAlpha',
    'surfaceScale',
    'diffuseConstant',
    'specularConstant',
    'specularExponent',
    'lighting-color',
    'azimuth',
    'elevation',
    'pointsAtX',
    'pointsAtY',
    'pointsAtZ',
    'limitingConeAngle',
    'path',
    'pathLength',
    'vector-effect',
    'color-interpolation-filters',
    'white-space',
    'xml:space',
    'kerning',
    'font-kerning',
    'stop-color'
  );

var
  SvgAttributeKeywordDictionary: TSvgKeywordDictionary<TSvgAttributeKeyword>;




//------------------------------------------------------------------------------
//
//      FloatToString
//
//------------------------------------------------------------------------------
// Formats float with up to 3 decimals. Trailing zeroes are trimmed.
//------------------------------------------------------------------------------
function FloatToString(Value: Single; const PostFix: string = ''): string;
begin
  Result := Format('%.3f', [Value], SvgFormatSettings);
  while (Result[Length(Result)] = '0') do
    SetLength(Result, Length(Result)-1);
  if (Result[Length(Result)] = '.') then
    SetLength(Result, Length(Result)-1);
  if (PostFix <> '') then
    Result := Result + PostFix;
end;


//------------------------------------------------------------------------------
//
//      Debug stuff
//
//------------------------------------------------------------------------------
function SvgLengthToString(const L: TSvgLength): string;
begin
  case L.UnitType of
    suAuto: Result := 'auto';
    suPercent: Result := FloatToString(L.Value, '%');
    suPt: Result := FloatToString(L.Value, 'pt');
    suMm: Result := FloatToString(L.Value, 'mm');
    suCm: Result := FloatToString(L.Value, 'cm');
    suIn: Result := FloatToString(L.Value, 'in');
    suPc: Result := FloatToString(L.Value, 'pc');
    suEm: Result := FloatToString(L.Value, 'em');
    suEx: Result := FloatToString(L.Value, 'ex');
  else
    Result := FloatToString(L.Value, 'px');
  end;
end;

function SvgColorToString(const C: TSvgColor): string;
begin
  if C.IsNone then
    Result := 'none'
  else
  if C.IsCurrentColor then
    Result := 'currentColor'
  else
    Result := '#' + IntToHex(C.Color, 8);
end;


//------------------------------------------------------------------------------
//
//      TSvgGradientStop
//
//------------------------------------------------------------------------------
class function TSvgGradientStop.Create(AOffset: Single; AColor: TSvgColor; AOpacity: Single): TSvgGradientStop;
begin
  Result.Offset := EnsureRange(AOffset, 0.0, 1.0);
  Result.Color := AColor;
  Result.Opacity := EnsureRange(AOpacity, 0.0, 1.0);
end;


//------------------------------------------------------------------------------
//
//      TSvgFill
//
//------------------------------------------------------------------------------
procedure TSvgFill.ApplySpecified(var ADest: TSvgFill);
begin
  if fpColor in FSpecified then
  begin
    ADest.Color := FColor;
    ADest.Url := FUrl;
    ADest.ResolvedPaintServer := FResolvedPaintServer;
  end else
  if (fpContextFill in FSpecified) then
    ADest.ContextFill := True
  else
  if (fpContextStroke in FSpecified) then
    ADest.ContextStroke := True;

  if (fpOpacity in FSpecified) then
    ADest.Opacity := FOpacity;

  if (fpFillRule in FSpecified) then
    ADest.FillRule := FFillRule;
end;

procedure TSvgFill.InheritPaint(const ASource: TSvgFill);
begin
  FColor := ASource.FColor;
  FUrl := ASource.FUrl;
  FResolvedPaintServer := ASource.FResolvedPaintServer;
  FSpecified := FSpecified - [fpColor, fpContextFill, fpContextStroke] + (ASource.FSpecified * [fpContextFill, fpContextStroke]);
end;

class function TSvgFill.Default: TSvgFill;
begin
  Result := System.Default(TSvgFill);
  Result.FColor := TSvgColor.CurrentColor;
  Result.FOpacity := 1.0;
  Result.FFillRule := pfWinding;
  Result.FUrl := '';
  Result.FSpecified := [];
end;

function TSvgFill.GetContextFill: Boolean;
begin
  Result := (fpContextFill in FSpecified);
end;

function TSvgFill.GetContextStroke: Boolean;
begin
  Result := (fpContextStroke in FSpecified);
end;

procedure TSvgFill.SetColor(const Value: TSvgColor);
begin
  FColor := Value;
  FSpecified := FSpecified + [fpColor] - [fpContextFill, fpContextStroke];
end;

procedure TSvgFill.SetContextFill(Value: boolean);
begin
  if (Value) then
  begin
    FColor := TSvgColor.None;
    FUrl := '';
    FResolvedPaintServer := nil;
    FSpecified := FSpecified + [fpContextFill] - [fpColor, fpContextStroke];
  end else
    Exclude(FSpecified, fpContextFill)
end;

procedure TSvgFill.SetContextStroke(Value: boolean);
begin
  if (Value) then
  begin
    FColor := TSvgColor.None;
    FUrl := '';
    FResolvedPaintServer := nil;
    FSpecified := FSpecified + [fpContextStroke] - [fpColor, fpContextFill];
  end else
    Exclude(FSpecified, fpContextStroke)
end;

procedure TSvgFill.SetFillRule(const Value: TPolyFillMode);
begin
  FFillRule := Value;
  Include(FSpecified, fpFillRule);
end;

procedure TSvgFill.SetOpacity(const Value: Single);
begin
  FOpacity := Value;
  Include(FSpecified, fpOpacity);
end;

procedure TSvgFill.SetUrl(const Value: UTF8String);
begin
  FUrl := Value;
  FSpecified := FSpecified + [fpColor] - [fpContextFill, fpContextStroke];
end;


//------------------------------------------------------------------------------
//
//      TSvgStroke
//
//------------------------------------------------------------------------------
procedure TSvgStroke.ApplySpecified(var ADest: TSvgStroke);
begin
  if (spColor in FSpecified) then
  begin
    ADest.Color := FColor;
    ADest.Url := FUrl;
    ADest.ResolvedPaintServer := FResolvedPaintServer;
  end else
  if (spContextFill in FSpecified) then
    ADest.ContextFill := True
  else
  if (spContextStroke in FSpecified) then
    ADest.ContextStroke := True;

  if (spWidth in FSpecified) then
    ADest.Width := FWidth;

  if (spOpacity in FSpecified) then
    ADest.Opacity := FOpacity;

  if (spJoinStyle in FSpecified) then
    ADest.JoinStyle := FJoinStyle;

  if (spEndStyle in FSpecified) then
    ADest.EndStyle := FEndStyle;

  if (spMiterLimit in FSpecified) then
    ADest.MiterLimit := FMiterLimit;

  if (spDashArray in FSpecified) then
    ADest.DashArray := FDashArray;

  if (spDashOffset in FSpecified) then
    ADest.DashOffset := FDashOffset;
end;

procedure TSvgStroke.InheritPaint(const ASource: TSvgStroke);
begin
  FColor := ASource.FColor;
  FUrl := ASource.FUrl;
  FResolvedPaintServer := ASource.FResolvedPaintServer;
  FSpecified := FSpecified - [spColor, spContextFill, spContextStroke] + (ASource.FSpecified * [spContextFill, spContextStroke]);
end;

class function TSvgStroke.Default: TSvgStroke;
begin
  Result := System.Default(TSvgStroke);
  Result.FColor := TSvgColor.None;
  Result.FWidth := TSvgLength.Create(1.0, suPx);
  Result.FOpacity := 1.0;
  Result.FJoinStyle := sjsMiter;
  Result.FEndStyle := esButt;
  Result.FMiterLimit := 4.0;
  Result.FDashArray := nil;
  Result.FDashOffset := TSvgLength.Create(0.0);
  Result.FUrl := '';
  Result.FSpecified := [];
end;

function TSvgStroke.GetContextFill: Boolean;
begin
  Result := (spContextFill in FSpecified);
end;

function TSvgStroke.GetContextStroke: Boolean;
begin
  Result := (spContextStroke in FSpecified);
end;

function TSvgStroke.ResolveDashArray(AFontSize: Single; const AViewport: TFloatRect): TArrayOfFloat;
var
  i: integer;
  Pixels: Single;
  RMS: Single;
const
  SqrtHalf: Single = 0.7071067811865; // Sqrt(0.5);
begin
  if ((FResolvedDashArray = nil) or (FResolvedFontSize <> AFontSize)) and (FDashArray <> nil) then
  begin
    RMS := NaN; // NaN = Not yet calculated
    SetLength(FResolvedDashArray, Length(FDashArray));
    for i := 0 to High(FDashArray) do
    begin
      // https://www.w3.org/TR/SVG11/painting.html#StrokeDasharrayProperty
      // A percentage represents a distance as a percentage of the current viewport.
      if (FDashArray[i].UnitType = suPercent) and IsNaN(RMS) then
        RMS := GR32_Math.Hypot(AViewport.Width, AViewport.Height) * SqrtHalf;

      Pixels := FDashArray[i].ToPixels(RMS, AFontSize);

      if (Pixels < 0.0) then
        Pixels := 0.0;

      FResolvedDashArray[i] := Pixels;
    end;
    FResolvedFontSize := AFontSize;
  end;
  Result := FResolvedDashArray;
end;

procedure TSvgStroke.SetColor(const Value: TSvgColor);
begin
  FColor := Value;
  FSpecified := FSpecified + [spColor] - [spContextFill, spContextStroke];
end;

procedure TSvgStroke.SetContextFill(Value: boolean);
begin
  if (Value) then
  begin
    FColor := TSvgColor.None;
    FUrl := '';
    FResolvedPaintServer := nil;
    FSpecified := FSpecified + [spContextFill] - [spColor, spContextStroke];
  end else
    Exclude(FSpecified, spContextFill)
end;

procedure TSvgStroke.SetContextStroke(Value: boolean);
begin
  if (Value) then
  begin
    FColor := TSvgColor.None;
    FUrl := '';
    FResolvedPaintServer := nil;
    FSpecified := FSpecified + [spContextStroke] - [spColor, spContextFill];
  end else
    Exclude(FSpecified, spContextStroke)
end;

procedure TSvgStroke.SetDashArray(const Value: TArrayOfSvgLength);
begin
  FDashArray := Value;
  FResolvedDashArray := nil;
  Include(FSpecified, spDashArray);
end;

procedure TSvgStroke.SetDashOffset(const Value: TSvgLength);
begin
  FDashOffset := Value;
  Include(FSpecified, spDashOffset);
end;

procedure TSvgStroke.SetEndStyle(const Value: TEndStyle);
begin
  FEndStyle := Value;
  Include(FSpecified, spEndStyle);
end;

procedure TSvgStroke.SetJoinStyle(const Value: TSvgJoinStyle);
begin
  FJoinStyle := Value;
  Include(FSpecified, spJoinStyle);
end;

procedure TSvgStroke.SetMiterLimit(const Value: Single);
begin
  FMiterLimit := Value;
  Include(FSpecified, spMiterLimit);
end;

procedure TSvgStroke.SetOpacity(const Value: Single);
begin
  FOpacity := Value;
  Include(FSpecified, spOpacity);
end;

procedure TSvgStroke.SetUrl(const Value: UTF8String);
begin
  FUrl := Value;
  FSpecified := FSpecified + [spColor] - [spContextFill, spContextStroke];
end;

procedure TSvgStroke.SetWidth(const Value: TSvgLength);
begin
  FWidth := Value;
  Include(FSpecified, spWidth);
end;


//------------------------------------------------------------------------------
//
//      TSvgNode
//
//------------------------------------------------------------------------------
constructor TSvgNode.Create(AParent: TSvgNode);
begin
  inherited Create;
  FParent := AParent;
  FState := [];
  FSpecified := [];
  FTransform := IdentityMatrix;
  FDisplay := dsInline;
  FVisible := True;
  FClip := TSvgClipRect.Auto;
  FOpacity := 1.0;
  FClipPathID := '';
  FClipPathShape := TSvgClipShape.None;
  FMaskID := '';
  FResolvedClipPath := nil;
  FResolvedMask := nil;
  FMixBlendMode := bmNormal;
  FIsolation := isoAuto;
  FCssClassName := '';
  FColor := TSvgColor.Unset;
  FStopColor := TSvgColor.Unset;
  FVectorEffect := veNone;
  FColorInterpolationFilters := ciLinearRGB;
  if (FParent <> nil) then
  begin
    FFill := FParent.Fill;
    FStroke := FParent.Stroke;
    FMarkerStart := FParent.MarkerStart;
    FMarkerMid := FParent.MarkerMid;
    FMarkerEnd := FParent.MarkerEnd;
    FPaintOrder := FParent.PaintOrder;
    FFontFamily := FParent.FontFamily;
    FFontWeight := FParent.FontWeight;
    FFontStyle := FParent.FontStyle;
    FTextAnchor := FParent.TextAnchor;
    FTextAlign := FParent.TextAlign;
    // Per SVG 1.1 §10.10 / CSS 2.1 §16.3.1, 'text-decoration' is not an
    // inherited property; ancestor decorations propagate visually while
    // retaining the declaring element's paint style.
    FTextDecoration := cDefaultTextDecorations;
    FLetterSpacing := FParent.LetterSpacing;
    FKerning := FParent.Kerning;
    FFontKerning := FParent.FontKerning;
    FWhiteSpace := FParent.WhiteSpace;
    FFill.FSpecified := [];
    FStroke.FSpecified := [];

    FParent.NodeAdded(Self);
  end else
  begin
    FFill := TSvgFill.Default;
    FStroke := TSvgStroke.Default;
    FMarkerStart := '';
    FMarkerMid := '';
    FMarkerEnd := '';
    FPaintOrder := cDefaultPaintOrder;
    FFontFamily := 'sans-serif';
    FFontSize := TSvgLength.Create(16.0, suPx);
    Include(FSpecified, npFontSize); // TODO : It's a bit strange to set this when the property hasn't been set yet
    FFontWeight := TSvgFontWeight.Default;
    FFontStyle := 'normal';
    FTextAnchor := taStart;
    FTextAlign := taHorNone;
    FTextDecoration := cDefaultTextDecorations;
    FLetterSpacing := TSvgLength.Create(0.0, suPx);
    FKerning := TSvgLength.Create(suAuto);
    FFontKerning := kernAuto;
    FWhiteSpace := wsNormal;
  end;
end;

destructor TSvgNode.Destroy;
begin
  inherited Destroy;
end;

//------------------------------------------------------------------------------

// Note: We use the vmtAutoTable VMT slot to store a pointer to the
// filter renderer associated with the class.
// This allows us to maintain the separation between the AST and the Renderer
// layer and to avoid making the AST dependent on a specific renderer
// implementation.
// The vmtAutoTable slot is only used by the obsolete Delphi 2 "automated"
// keyword and should be completely safe to hijack for this purpose.
class procedure TSvgNode.RegisterRenderClass(RenderClass: TClass);
begin
  PatchPointer(@PByte(Self)[vmtAutoTable], RenderClass);
end;

class function TSvgNode.GetRenderClass: TClass;
begin
  Result := TClass(PPointer(@PByte(Self)[vmtAutoTable])^);
end;

//------------------------------------------------------------------------------

procedure TSvgNode.ResolveNode;
begin
end;

//------------------------------------------------------------------------------

function TSvgNode.DumpNode(Indent: Integer): string;
begin
  Result := StringOfChar(' ', Indent * 2) + ClassName;
  if (FID <> '') then
    Result := Result + Format(' (id="%s")', [FID]);
  if (FMixBlendMode <> bmNormal) then
    Result := Result + Format(' (mix-blend-mode=%s)', [SvgBlendModeToString(FMixBlendMode)]);
  if (FIsolation <> isoAuto) then
    Result := Result + Format(' (isolation=%s)', [SvgIsolationToString(FIsolation)]);
  if (npColorInterpolationFilters in FSpecified) then
    Result := Result + Format(' (color-interpolation-filters=%s)', [SvgColorInterpolationToString(FColorInterpolationFilters)]);
end;

function TSvgNode.Dump(Indent: Integer): string;
begin
  Result := DumpNode(Indent);
  Result := Result + DumpChildren(Indent);
end;

function TSvgNode.DumpChildren(Indent: Integer): string;
begin
end;


function TSvgNode.GetIsRenderable: Boolean;
begin
  Result := True;
end;

function TSvgNode.GetIsRendering: boolean;
begin
  Result := (nsRendering in FState);
end;

function TSvgNode.GetHasClipPath: Boolean;
begin
  Result := (FResolvedClipPath <> nil) or (not FClipPathShape.IsNone);
end;

procedure TSvgNode.BeginRender;
begin
  Include(FState, nsRendering);
end;

procedure TSvgNode.EndRender;
begin
  Exclude(FState, nsRendering);
end;

function TSvgNode.GetFontSize: TSvgLength;
begin
  if (npFontSize in FSpecified) then
    Result := FFontSize
  else
  if (FParent <> nil) then
    Result := FParent.FontSize
  else
    Result := TSvgLength.Create(16.0, suPx);
end;

procedure TSvgNode.SetFontSize(const Value: TSvgLength);
begin
  FFontSize := Value;
  Include(FSpecified, npFontSize);
end;

function TSvgNode.GetColorInterpolationFilters: TSvgColorInterpolation;
begin
  if (npColorInterpolationFilters in FSpecified) then
    Result := FColorInterpolationFilters
  else
  if (FParent <> nil) then
    Result := FParent.ColorInterpolationFilters
  else
    // W3C SVG 1.1 §11.7.2 / Filter Effects Module Level 1 §2.2:
    // Initial value of 'color-interpolation-filters' is 'linearRGB'.
    Result := ciLinearRGB;
end;

procedure TSvgNode.SetColorInterpolationFilters(const Value: TSvgColorInterpolation);
begin
  FColorInterpolationFilters := Value;
  Include(FSpecified, npColorInterpolationFilters);
end;

function TSvgNode.GetVisible: Boolean;
begin
  if (npVisibility in FSpecified) then
    Result := FVisible
  else
  if (FParent <> nil) then
    Result := FParent.Visible
  else
    Result := True;
end;

procedure TSvgNode.SetVisible(const Value: Boolean);
begin
  FVisible := Value;
  Include(FSpecified, npVisibility);
end;

function TSvgNode.Clone(AParent: TSvgNode): TSvgNode;
begin
  Result := TSvgNodeClass(ClassType).Create(AParent);
  Result.FSpecified := FSpecified;
  Result.FCssClassName := FCssClassName;
  Result.FStyleAttr := FStyleAttr;
  Result.FTransform := FTransform;
  Result.FDisplay := FDisplay;
  Result.FVisible := FVisible;
  Result.FOverflow := FOverflow;
  Result.FClip := FClip;
  Result.FOpacity := FOpacity;
  Result.FClipPathID := FClipPathID;
  Result.FClipPathShape := FClipPathShape;
  Result.FMaskID := FMaskID;
  Result.FResolvedClipPath := FResolvedClipPath;
  Result.FResolvedMask := FResolvedMask;
  Result.FMixBlendMode := FMixBlendMode;
  Result.FIsolation := FIsolation;
  Result.FEnableBackground := FEnableBackground;
  Result.FFilterID := FFilterID;
  Result.FResolvedFilter := FResolvedFilter;
  Result.FColor := FColor;
  Result.FStopColor := FStopColor;
  Result.FRequiredFeatures := FRequiredFeatures;
  Result.FRequiredExtensions := FRequiredExtensions;
  Result.FSystemLanguage := FSystemLanguage;
  Result.FFontFamily := FFontFamily;
  Result.FFontSize := FFontSize;
  Result.FFontWeight := FFontWeight;
  Result.FFontStyle := FFontStyle;
  Result.FTextAnchor := FTextAnchor;
  Result.FTextAlign := FTextAlign;
  Result.FTextDecoration := FTextDecoration;
  Result.FLetterSpacing := FLetterSpacing;
  Result.FKerning := FKerning;
  Result.FFontKerning := FFontKerning;
  Result.FWhiteSpace := FWhiteSpace;

  FFill.ApplySpecified(Result.FFill);
  FStroke.ApplySpecified(Result.FStroke);
  Result.FMarkerStart := FMarkerStart;
  Result.FMarkerMid := FMarkerMid;
  Result.FMarkerEnd := FMarkerEnd;
  Result.FPaintOrder := FPaintOrder;
  Result.FVectorEffect := FVectorEffect;
  Result.FColorInterpolationFilters := FColorInterpolationFilters;
end;

function TSvgNode.GetClipRect(const AViewport: TFloatRect): TFloatRect;
begin
  Result := AViewport;
  if FClip.IsAuto then
    Exit;

{$ifdef SVG32_CSS21}
  // Per CSS 2.1 §11.1.2, rect(top, right, bottom, left) specifies offsets from
  // the top (for top/bottom) and left (for left/right) edges of the viewport;
  // 'auto' leaves that edge unclipped.
  if not FClip.Left.IsAuto then
    Result.Left := AViewport.Left + GetSizePx(FClip.Left, AViewport.Width);

  if not FClip.Top.IsAuto then
    Result.Top := AViewport.Top + GetSizePx(FClip.Top, AViewport.Height);

  if not FClip.Right.IsAuto then
    Result.Right := AViewport.Left + GetSizePx(FClip.Right, AViewport.Width);

  if not FClip.Bottom.IsAuto then
    Result.Bottom := AViewport.Top + GetSizePx(FClip.Bottom, AViewport.Height);
{$else}
  // Per W3C SVG 1.1 §14.3.3 (CSS 2.0), rect(top, right, bottom, left) specifies
  // inward offsets from each respective side of the viewport; 'auto' means zero offset.
  if not FClip.Left.IsAuto then
    Result.Left := AViewport.Left + GetSizePx(FClip.Left, AViewport.Width);

  if not FClip.Top.IsAuto then
    Result.Top := AViewport.Top + GetSizePx(FClip.Top, AViewport.Height);

  if not FClip.Right.IsAuto then
    Result.Right := AViewport.Right - GetSizePx(FClip.Right, AViewport.Width);

  if not FClip.Bottom.IsAuto then
    Result.Bottom := AViewport.Bottom - GetSizePx(FClip.Bottom, AViewport.Height);
{$endif}
end;

function TSvgNode.GetColor: TSvgColor;
begin
  if FColor.IsSet and (not FColor.IsCurrentColor) then
    Result := FColor
  else
  if FParent <> nil then
    Result := FParent.Color
  else
  if FColor.IsSet then
    Result := FColor
  else
    Result := TSvgColor.Create(clBlack32);
end;

procedure TSvgNode.SetColor(const Value: TSvgColor);
begin
  FColor := Value;
end;

function TSvgNode.GetColor32: TColor32;
begin
  Result := GetColor.ToColor32;
end;

function TSvgNode.GetStopColor: TSvgColor;
begin
  // stop-color is a non-inherited SVG property whose initial value is black.
  // It only inherits from FParent when explicitly specified as 'inherit'.
  if (npStopColorInherit in FSpecified) then
  begin
    if (FParent <> nil) then
      Result := FParent.StopColor
    else
      Result := TSvgColor.Create(clBlack32);
  end else
  if FStopColor.IsSet then
    Result := FStopColor
  else
    Result := TSvgColor.Create(clBlack32);
end;

procedure TSvgNode.SetStopColor(const Value: TSvgColor);
begin
  Exclude(FSpecified, npStopColorInherit);
  FStopColor := Value;
end;

function TSvgNode.GetIsDisplayNone: Boolean;
begin
  if not IsRenderable then
    Exit(False);

  if (FDisplay = dsNone) then
    Result := True
  else
  if (FParent <> nil) then
    Result := FParent.IsDisplayNone
  else
    Result := False;
end;

function TSvgNode.GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect;
begin
  Result := FloatRect(0, 0, 0, 0);
end;

function TSvgNode.GetStrokeBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  HalfStroke: Single;
begin
  // Per W3C SVG 2 §3.12 / CSS Masking 1 §5.1 ('stroke-box'):
  // Returns the fill bounding box expanded by half the stroke width in local user coordinates.
  Result := GetObjectBoundingBox(AViewport);

  // Same stroke expansion critera as we use in GetVisualBoundingBox, minus the miter-limit.
  // Caveat: Inflating by HalfStroke is exact for rects, circles, ellipses, and round/bevel
  // joins, but is an approximation for arbitrary <path>/<polygon>/<polyline> elements with
  // acute mitered corners or angled square caps.
  // Per the specs, the fully exact stroke-box for general paths requires measuring the
  // actual stroked geometry in local user space, so this is an approximation. In practice
  // it shouldn't become a problem.

  if (Result.Right >= Result.Left) and (Result.Bottom >= Result.Top) then
  begin

    if (FStroke.EndStyle in [esRound, esSquare]) or (Result.Right > Result.Left) or (Result.Bottom > Result.Top) then
      if ((not FStroke.Color.IsNone) or FStroke.ContextFill or FStroke.ContextStroke) and (FStroke.Width.Value > 0) then
      begin
        HalfStroke := GetSizePx(FStroke.Width, AViewport) * 0.5;
        GR32.InflateRect(Result, HalfStroke, HalfStroke);
      end;

  end;
end;

function TSvgNode.GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect;

  function GetMarkerReach(AMarker: TSvgMarkerNode): Single;
  var
    Width, Height, rx, ry, Scale: Single;
  begin
    if (AMarker = nil) then
      Exit(0.0);

    Width := AMarker.GetSizePx(AMarker.MarkerWidth, AViewport.Width);
    Height := AMarker.GetSizePx(AMarker.MarkerHeight, AViewport.Height);
    if (Width <= 0) or (Height <= 0) then
      Exit(0.0);

    if AMarker.ViewBox.IsValid then
    begin
      rx := Abs(AMarker.GetSizePx(AMarker.RefX, AMarker.ViewBox.Width)) * (Width / AMarker.ViewBox.Width);
      ry := Abs(AMarker.GetSizePx(AMarker.RefY, AMarker.ViewBox.Height)) * (Height / AMarker.ViewBox.Height);
    end else
    begin
      rx := Abs(AMarker.GetSizePx(AMarker.RefX, Width));
      ry := Abs(AMarker.GetSizePx(AMarker.RefY, Height));
    end;

    // Account for arbitrary rotation (orient="auto" / orient="angle") around (refX, refY)
    Result := GR32_Math.Hypot(Width + rx, Height + ry);

    // This matches the rule in RenderMarker
    if (AMarker.MarkerUnits = muStrokeWidth) then
    begin
      Scale := GetSizePx(FStroke.Width, AViewport);
      if (Scale <= 0) then
        Scale := 1.0;
      Result := Result * Scale;
    end;
  end;

var
  BBoxWidth, BBoxHeight, HalfStroke, MarkerReach: Single;
begin
  // Calculates the visual bounding box of the node in local untransformed coordinates.
  // Unlike GetObjectBoundingBox (which returns raw fill geometry bounds),
  // GetVisualBoundingBox expands the node's bounding box to account for stroke width
  // and filter region expansions (per W3C SVG 1.1 §15.5).
  Result := GetObjectBoundingBox(AViewport);

  // Don't use Result.IsEmpty here! We need to apply stroke to
  // horizontal/vertical lines and even to points.
  // EndStyle = esRound or esSquare, with a point and a stroke, produces a circle/square.
  if (Result.Right >= Result.Left) and (Result.Bottom >= Result.Top) then
  begin
    // 1. Stroke expansion
    if (FStroke.EndStyle in [esRound, esSquare]) or (Result.Right > Result.Left) or (Result.Bottom > Result.Top) then
    begin
      if ((not FStroke.Color.IsNone) or FStroke.ContextFill or FStroke.ContextStroke) and (FStroke.Width.Value > 0) then
      begin
        HalfStroke := GetSizePx(FStroke.Width, AViewport) * 0.5;
        if (FStroke.JoinStyle in [sjsMiter, sjsArcs]) then
          HalfStroke := HalfStroke * Max(1.0, FStroke.MiterLimit);
        GR32.InflateRect(Result, HalfStroke, HalfStroke);
      end;
    end;

    // 2. Marker expansion
    if (FResolvedMarkerStart <> nil) or (FResolvedMarkerMid <> nil) or (FResolvedMarkerEnd <> nil) then
    begin
      MarkerReach := Max(GetMarkerReach(FResolvedMarkerStart),
                     Max(GetMarkerReach(FResolvedMarkerMid),
                         GetMarkerReach(FResolvedMarkerEnd)));
      if (MarkerReach > 0) then
        GR32.InflateRect(Result, MarkerReach, MarkerReach);
    end;
  end;

  if (ResolvedFilter = nil) then
    exit;

  if (Result.IsEmpty) then
    Result := AViewport;

  BBoxWidth := Result.Width;
  BBoxHeight := Result.Height;
  if BBoxWidth <= 0 then BBoxWidth := 1.0;
  if BBoxHeight <= 0 then BBoxHeight := 1.0;

  // Evaluates filter region boundaries based on filterUnits (objectBoundingBox or userSpaceOnUse)
  if (ResolvedFilter.FilterUnits = guObjectBoundingBox) then
  begin
    Result.Left := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.X, 1.0) * BBoxWidth;
    Result.Top := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Y, 1.0) * BBoxHeight;
    Result.Right := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.Width, 1.0) * BBoxWidth;
    Result.Bottom := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Height, 1.0) * BBoxHeight;
  end else
  begin
    Result.Left := ResolvedFilter.GetSizePx(ResolvedFilter.X, AViewport.Width);
    Result.Top := ResolvedFilter.GetSizePx(ResolvedFilter.Y, AViewport.Height);
    Result.Right := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.Width, AViewport.Width);
    Result.Bottom := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Height, AViewport.Height);
  end;
end;

{$if defined(UNIT_TEST)}
function TSvgNode.GetObjectBoundingBox: TFloatRect;
begin
  Result := GetObjectBoundingBox(FloatRect(0, 0, 0, 0));
end;
{$ifend}

function TSvgNode.GetDocumentNode: TSvgNode;
begin
  Result := Self;
  while (Result <> nil) do
  begin
    if (Result is TSvgDocumentNode) then
      exit;
    Result := Result.Parent;
  end;
end;

function TSvgNode.GetViewportRect: TFloatRect;
var
  DocNode: TSvgDocumentNode;
  W, H: Single;
begin
  DocNode := TSvgDocumentNode(GetDocumentNode);

  if (DocNode <> nil) then
  begin
    if DocNode.ViewBox.IsValid then
      Exit(DocNode.ViewBox);

    W := DocNode.GetSizePx(DocNode.Width, TSvgLength.NoDefault);
    H := DocNode.GetSizePx(DocNode.Height, TSvgLength.NoDefault);
    Result := FloatRect(0, 0, W, H);
  end else
    // Fallback default viewport if unattached
    Result := FloatRect(0, 0, 100, 100);
end;

function TSvgNode.GetSizePx(const ALength: TSvgLength; const AViewport: TFloatRect): Single;
const
  SqrtHalf: Single = 0.7071067811865; // Sqrt(0.5);
var
  Diag: Single;
begin
  // Per W3C SVG 1.1 (§7.2) and SVG 2 (§8.2), a new SVG viewport is established
  // whenever any of the following container elements occur in the document tree:
  //
  // - Nested <svg> elements:
  //   A nested <svg> element (e.g. <svg x="10" y="10" width="200" height="100">
  //   inside an outer <svg>) establishes a new viewport for all of its children.
  //
  // - <symbol> elements:
  //   When referenced by <use>, <symbol> establishes a new viewport based on its
  //   viewBox and specified/inherited width and height.
  //
  // - <pattern> elements:
  //   Pattern tile contents evaluate inside a pattern viewport established by
  //   width and height on <pattern>.
  //
  // - <marker> elements:
  //   Marker contents evaluate inside a marker viewport established by
  //   markerWidth, markerHeight, and viewBox.
  //
  // - <foreignObject> elements:
  //   Establishes a new rectangular viewport for embedded non-SVG content.
  //
  // Note: Regular <g> container groups do NOT establish a new viewport; they
  // inherit their parent container's viewport).

  case ALength.UnitType of
    suAuto:
      Result := 0.0; // Auto should be handled explicitly. Otherwise it just means "unspecified", hence we return 0.

    suEm, suEx:
      Result := ALength.ToPixels(TSvgLength.NoDefault, GetFontSizePx);

    suPercent:
      begin
        // Per W3C SVG 1.1 §11.4, percentages for stroke properties evaluate
        // against the normalized diagonal of the SVG viewport: Sqrt((W^2 + H^2)/2)
        Diag := GR32_Math.Hypot(AViewport.Width, AViewport.Height) * SqrtHalf;
        Result := ALength.ToPixels(Diag);
      end;
  else
    Result := ALength.ToPixels;
  end;
end;

function TSvgNode.GetSizePx(const ALength: TSvgLength; AValue: Single): Single;
begin
  case ALength.UnitType of
    suAuto:
      Result := 0.0; // Auto should be handled explicitly. Otherwise it just means "unspecified", hence we return 0.

    suEm, suEx:
      Result := ALength.ToPixels(TSvgLength.NoDefault, GetFontSizePx);

    suPercent:
      Result := ALength.ToPixels(AValue);
  else
    Result := ALength.ToPixels;
  end;
end;

function TSvgNode.GetRadiiPx(const ARxLength, ARyLength: TSvgLength; AViewportWidth, AViewportHeight: Single; out Rx, Ry: Single): boolean;
begin
  Result := True;
  if (ARxLength.IsAuto or (ARxLength.Value < 0)) and (ARyLength.IsAuto or (ARyLength.Value < 0)) then
  begin
    Rx := 0.0;
    Ry := 0.0;
    Result := False;
  end else
  if (ARxLength.IsAuto or (ARxLength.Value < 0)) then
  begin
    Ry := GetSizePx(ARyLength, AViewportHeight);
    Rx := Ry;
  end else
  if (ARyLength.IsAuto or (ARyLength.Value < 0)) then
  begin
    Rx := GetSizePx(ARxLength, AViewportWidth);
    Ry := Rx;
  end else
  begin
    Rx := GetSizePx(ARxLength, AViewportWidth);
    Ry := GetSizePx(ARyLength, AViewportHeight);
  end;
end;

function TSvgNode.GetRadiiPx(const ARxLength, ARyLength: TSvgLength; const AViewport: TFloatRect; out Rx, Ry: Single): boolean;
begin
  Result := GetRadiiPx(ARxLength, ARyLength, AViewport.Width, AViewport.Height, Rx, Ry);
end;

function TSvgNode.GetFontSizePx: Single;

  function BaseFontSizePx: Single;
  begin
    if (FParent <> nil) then
      Result := FParent.GetFontSizePx
    else
      Result := 16.0;
  end;

begin
  if not (npFontSize in FSpecified) then
    Exit(BaseFontSizePx);

  case FFontSize.UnitType of
    suEm, suEx:
      Result := FFontSize.ToPixels(TSvgLength.NoDefault, BaseFontSizePx);

    suPercent:
      Result := FFontSize.ToPixels(BaseFontSizePx);
  else
    Result := FFontSize.ToPixels;
  end;
end;

function TSvgNode.GetLetterSpacingPx(const ARefSize: Single): Single;
begin
  case FLetterSpacing.UnitType of
    suEm, suEx:
      Result := FLetterSpacing.ToPixels(TSvgLength.NoDefault, GetFontSizePx);

    suPercent:
      Result := FLetterSpacing.ToPixels(ARefSize);
  else
    Result := FLetterSpacing.ToPixels;
  end;
end;

function TSvgNode.GetKerningPx(const ARefSize: Single): Single;
begin
  if FKerning.IsAuto then
    Exit(0.0);

  case FKerning.UnitType of
    suEm, suEx:
      Result := FKerning.ToPixels(TSvgLength.NoDefault, GetFontSizePx);

    suPercent:
      Result := FKerning.ToPixels(ARefSize);
  else
    Result := FKerning.ToPixels;
  end;
end;

function TSvgNode.GetEffectiveTextDecorations: TSvgTextDecorations;
var
  Node: TSvgNode;
begin
  Result := [];
  Node := Self;
  while Node <> nil do
  begin
    Result := Result + Node.FTextDecoration;
    Node := Node.FParent;
  end;
end;

function TSvgNode.GetTextDecorationStyler(ADecoration: TSvgTextDecoration; ATextRoot: TSvgNode): TSvgNode;
var
  Node, RootNode: TSvgNode;
begin
  Result := nil;
  RootNode := nil;
  Node := Self;

  // Walk up to the root text element (<text> or <textArea>).
  // The innermost text element that declares ADecoration styles it.
  while Node <> nil do
  begin
    if ADecoration in Node.FTextDecoration then
      Exit(Node);

    if (Node = ATextRoot) or
       ((ATextRoot = nil) and
        (((Node is TSvgTextPositioningNode) and TSvgTextPositioningNode(Node).IsTextRoot) or
         (Node is TSvgTextAreaNode))) then
    begin
      RootNode := Node;
      Break;
    end;

    Node := Node.FParent;
  end;

  // If an ancestor outside the root text element declares ADecoration,
  // SVG 1.1 §10.10 requires the root text element's paint/style to be used.
  if RootNode <> nil then
  begin
    Node := RootNode.FParent;
    while Node <> nil do
    begin
      if ADecoration in Node.FTextDecoration then
        Exit(RootNode);
      Node := Node.FParent;
    end;
  end;
end;

function TSvgNode.KeywordLookup(const AName: TValuePUtf8Char): TSvgAttributeKeyword;
begin
  if not SvgAttributeKeywordDictionary.Lookup(AName, Result) then
    Result := attrNone;
end;

procedure TSvgNode.NodeAdded(ANode: TSvgNode);
begin
  if (FParent <> nil) then
    FParent.NodeAdded(ANode);
end;

procedure TSvgNode.NodeRemoved(ANode: TSvgNode);
begin
  if (FParent <> nil) then
    FParent.NodeRemoved(ANode);
end;

function TSvgNode.FindNodeByID(AID: TValuePUtf8Char): TSvgNode;
begin
  if (Parent <> nil) then
    Result := Parent.FindNodeByID(AID)
  else
    Result := nil;
end;

procedure TSvgNode.SetID(const Value: UTF8String);
begin
  if (FID = Value) then
    exit;

  if (FID <> '') then
    NodeRemoved(Self);

  FID := Value;

  if (FID <> '') then
    NodeAdded(Self);
end;

procedure TSvgNode.SetParent(const Value: TSvgNode);
begin
  if (FParent = Value) then
    exit;

  if (FParent <> nil) then
    FParent.NodeRemoved(Self);

  FParent := Value;

  if (FParent <> nil) then
    FParent.NodeAdded(Self);
end;

procedure TSvgNode.SetRequiredFeatures(const Value: UTF8String);
begin
  if (Value <> '') then
    FRequiredFeatures := UTF8Tools.Trim(Value)
  else
    FRequiredFeatures := #0; // Signal that RequiredFeatures has been set, but to an empty value
end;

{$if defined(UNIT_TEST)}
procedure TSvgNode.ParseAttribute(const AName, AValue: UTF8String; AFromCss: Boolean);
begin
  ParseAttribute(TValuePUtf8Char.FromString(AName), TValuePUtf8Char.FromString(AValue), AFromCss);
end;
{$ifend}

procedure TSvgNode.ParseAttribute(const AName, AValue: TValuePUtf8Char; AFromCss: Boolean);
var
  Keyword: TSvgAttributeKeyword;
begin
  Keyword := KeywordLookup(AName);

  if (Keyword <> attrNone) then
    ParseAttribute(Keyword, AValue, AFromCss);
end;

// Parses CSS font shorthand values (e.g. "italic bold 13px/1.2 'Times New Roman', serif")
procedure TSvgNode.ParseFontProperty(const AValue: TValuePUtf8Char);

  function GetFontWeight(const Token: TValuePUtf8Char): boolean;
  begin
    (*
    ** font-weight
    *)
    Result := TSvgFontWeight.Parse(Token, FFontWeight);
  end;

  function GetFontStyle(const Token: TValuePUtf8Char): boolean;
  begin
    (*
    ** font-style
    *)
    // Check for font-style
    case Token.Len of
      6:
        if (Token.CompareText('italic')) then
        begin
          FFontStyle := 'italic';
          Exit(True);
        end;

      7:
        if (Token.CompareText('oblique')) then
        begin
          FFontStyle := 'oblique';
          Exit(True);
        end;
    end;

    // Skip font-variant / font-stretch / normal
    if (Token.CompareText('normal')) or (Token.CompareText('small-caps')) then
      Exit(True);

    Result := False;
  end;

  function GetFontSize(var Token, Next: TValuePUtf8Char): boolean;
  var
    AbsoluteSize: Single;
    SizeToken: TValuePUtf8Char;
    SlashPos: PUtf8Char;
  begin
    (*
    ** font-size
    *)
    AbsoluteSize := 0.0;

    // Handle slash for line-height (e.g. 13px/1.2 or 13px/120%).
    // It's invalid in svg but let's try to survive it anyway:
    // If the token contains a slash, grab whatever is before (the font-size)
    // and discard the next token after it (the line-height).
    SlashPos := Token.Pos('/');
    if (SlashPos <> nil) then
    begin
      SizeToken.Text := Token.Text;
      SizeToken.Len := SlashPos - Token.Text;
      // Skip font-size and slash
      Token.Skip(SizeToken.Len+1);
      Token.Trim;
      // If there's anything left in the token then line-height was included
      // and we can just ignore it, otherwise it must be the next token: Skip
      // that so it isn't confused as the font-family
      if (Token.Len = 0) then
        Next.Split(sWhiteSpaceSeparators, True);
    end else
      SizeToken := Token;

    SizeToken.TrimEnd;

    if (SizeToken.Len = 0) then
      Exit(True); // Token will likely also be empty

    case SizeToken.Len of
      5:
        case SizeToken.Text^ of
          's': if SizeToken.CompareText('small') then AbsoluteSize := 13.0;
          'l': if SizeToken.CompareText('large') then AbsoluteSize := 18.0;
        end;

      6:
        case SizeToken.Text^ of
          'm': if SizeToken.CompareText('medium') then AbsoluteSize := 16.0;
        end;

      7:
        case SizeToken.Text[2] of
          'l': if SizeToken.CompareText('x-large') then AbsoluteSize := 24.0;
          's': if SizeToken.CompareText('x-small') then AbsoluteSize := 10.0;
        end;

      8:
        case SizeToken.Text[3] of
          'l': if SizeToken.CompareText('xx-large') then AbsoluteSize := 32.0;
          's': if SizeToken.CompareText('xx-small') then AbsoluteSize := 8.0;
        end;
    end;

    if (AbsoluteSize <> 0) then
      FFontSize := TSvgLength.Create(AbsoluteSize, suPx)
    else
      FFontSize := TSvgLength.Parse(SizeToken);
    Include(FSpecified, npFontSize);

    Result := True;
  end;

type
  TFontProp = (fpWeight, fpStyle, fpSize);
  TFontProps = set of TFontProp;
var
  Next, Token: TValuePUtf8Char;
  Prop: TFontProp;
  NeedProps: TFontProps;
begin
  Next := AValue;
  Next.Trim;
  if (Next.Len = 0) then
    Exit;

  // Initial defaults for CSS font shorthand specification
  FFontStyle := 'normal';
  FFontWeight := TSvgFontWeight.Default;
  FFontSize := TSvgLength.Create(12.0, suPx);
  Include(FSpecified, npFontSize);
  FFontFamily := 'sans-serif';

  NeedProps := [fpWeight, fpStyle, fpSize];

  while (Next.Len > 0) and (NeedProps <> []) do
  begin
    Token := Next.Split(sWhiteSpaceSeparators, True);
    Token.Trim;
    Next.Trim;

    if (Token.Len = 0) then
      Continue;

    for Prop in NeedProps do
    begin
      case Prop of
        fpWeight:
          if GetFontWeight(Token) then
          begin
            Exclude(NeedProps, Prop);
            break;
          end;

        fpStyle:
          if GetFontStyle(Token) then
          begin
            Exclude(NeedProps, Prop);
            break;
          end;

        fpSize:
          if GetFontSize(Token, Next) then
          begin
            NeedProps := [];
            break;
          end;
      end;
    end;
  end;

  // Remaining string after font-size is font-family
  if (Next.Len > 0) then
    FFontFamily := Next.ToUtf8;
end;

procedure TSvgNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);

  function ParseColor(AValue: TValuePUtf8Char; var Color: TSvgColor; var URL: UTF8String): boolean;
  var
    Value: TValuePUtf8Char;
  begin
    URL := '';
    Result := False;

    if AValue.CompareText('none') then
    begin
      Color := TSvgColor.None;
      Result := True;
    end else
    // fill:url(#linearGradient67376)
    if AValue.StartsText('url(', True) then
    begin
      Value := AValue.Split(')', True);
      Value.Trim;
      // fill:url("#someURL")
      if (Value.Len > 1) and (Value.Text^ in ['"', '''']) and (Value.LastChar in ['"', '''']) then
      begin
        Value.Skip;
        Dec(Value.Len);
      end;
      URL := Value.ToUtf8;

      AValue.Trim;
      // fill:url(...) rgb(0, 0, 0)
      if (AValue.Len > 0) then
      begin
        Color := TSvgColor.Parse(AValue); // Fallback color
        Result := True;
      end;
    end else
    begin
      Color := TSvgColor.Parse(AValue);
      Result := True;
    end;
  end;

var
  ValueFloat: Single;
  Color: TSvgColor;
  s: UTF8String;
  Val: TValuePUtf8Char;
  WhiteSpaceValue: TSvgWhiteSpace;
  FontKerningValue: TSvgFontKerning;
  TextDecorationValue: TSvgTextDecorations;
  ClipShape: TSvgClipShape;
begin
  case AKeyword of
    attrId:
      ID := AValue.ToUtf8;

    attrClass, attrClassName:
      FCssClassName := AValue.ToUtf8;

    attrTransform:
      FTransform := ParseSvgTransform(AValue);

    attrDisplay:
      begin
        if AValue.CompareText('none') then
          FDisplay := dsNone
        else
          FDisplay := dsInline;
      end;

    attrVisibility:
      begin
        if AValue.CompareText('hidden') or AValue.CompareText('collapse') then
          SetVisible(False)
        else
        if AValue.CompareText('visible') then
          SetVisible(True)
        else
        if AValue.CompareText('inherit') then
          Exclude(FSpecified, npVisibility);
      end;

    attrOverflow:
      FOverflow := ParseSvgOverflow(AValue);

    attrColor:
      begin
        Val := AValue;
        Val.Trim;
        Val.TrimEnd;
        if Val.CompareText('inherit') then
          SetColor(TSvgColor.Unset)
        else
        if ParseColor(Val, Color, s) then
          SetColor(Color);
      end;

    attrFill:
      begin
        Val := AValue;
        Val.Trim;
        Val.TrimEnd;
        if Val.CompareText('inherit') then
        begin
          if (FParent <> nil) then
            FFill.InheritPaint(FParent.Fill)
          else
            FFill.InheritPaint(TSvgFill.Default);
        end else
        if Val.CompareText('context-fill') then
          FFill.ContextFill := True
        else
        if Val.CompareText('context-stroke') then
          FFill.ContextStroke := True
        else
        begin
          if (ParseColor(Val, Color, s)) then
            FFill.Color := Color;
          if (s <> '') then
            FFill.Url := s;
        end;
      end;

    attrFillOpacity:
      begin
        if AValue.TryToPercent(ValueFloat) then
          FFill.Opacity := EnsureRange(ValueFloat, 0.0, 1.0);
      end;

    attrClipRule, attrFillRule:
      begin
        if AValue.CompareText('evenodd') then
          FFill.FillRule := pfAlternate
        else
          FFill.FillRule := pfWinding;
      end;

    attrStroke:
      begin
        Val := AValue;
        Val.Trim;
        Val.TrimEnd;
        if Val.CompareText('inherit') then
        begin
          if (FParent <> nil) then
            FStroke.InheritPaint(FParent.Stroke)
          else
            FStroke.InheritPaint(TSvgStroke.Default);
        end else
        if Val.CompareText('context-fill') then
          FStroke.ContextFill := True
        else
        if Val.CompareText('context-stroke') then
          FStroke.ContextStroke := True
        else
        begin
          if (ParseColor(Val, Color, s)) then
            FStroke.Color := Color;
          if (s <> '') then
            FStroke.Url := s;
        end;
      end;

    attrStrokeOpacity:
      begin
        if AValue.TryToPercent(ValueFloat) then
          FStroke.Opacity := EnsureRange(ValueFloat, 0.0, 1.0);
      end;

    attrStrokeWidth:
      FStroke.Width := TSvgLength.Parse(AValue);

    attrStrokeLineCap:
      begin
        if AValue.CompareText('round') then
          FStroke.EndStyle := esRound
        else
        if AValue.CompareText('square') then
          FStroke.EndStyle := esSquare
        else
          FStroke.EndStyle := esButt;
      end;

    attrStrokeLineJoin:
      begin
        if AValue.CompareText('round') then
          FStroke.JoinStyle := sjsRound
        else
        if AValue.CompareText('bevel') then
          FStroke.JoinStyle := sjsBevel
        else
        if AValue.CompareText('arcs') then
          FStroke.JoinStyle := sjsArcs
        else
          FStroke.JoinStyle := sjsMiter;
      end;

    attrStrokeMiterLimit:
      begin
        if AValue.TryToFloat(ValueFloat) then
          FStroke.MiterLimit := ValueFloat;
      end;

    attrStrokeDashArray:
      if (not AValue.CompareText('inherit')) then
        FStroke.DashArray := ParseStrokeDashArray(AValue);

    attrStrokeDashOffset:
      FStroke.DashOffset := TSvgLength.Parse(AValue);

    attrMarkerStart:
      if (not AValue.CompareText('none')) then
        FMarkerStart := AValue.ToUtf8;

    attrMarkerMid:
      if (not AValue.CompareText('none')) then
        FMarkerMid := AValue.ToUtf8;

    attrMarkerEnd:
      if (not AValue.CompareText('none')) then
        FMarkerEnd := AValue.ToUtf8;

    attrMarker:
      // According to W3C SVG 1.1 Specification Section 6.2:
      // "Shorthand properties cannot be used as presentation attributes."
      if AFromCss and (not AValue.CompareText('none')) then
      begin
        FMarkerStart := AValue.ToUtf8;
        FMarkerMid := FMarkerStart;
        FMarkerEnd := FMarkerStart;
      end;

    attrPaintOrder:
      FPaintOrder := ParseSvgPaintOrder(AValue);

    attrOpacity:
      if AValue.TryToPercent(ValueFloat) then
        FOpacity := EnsureRange(ValueFloat, 0.0, 1.0);

    attrClip:
      if AValue.CompareText('inherit') then
      begin
        if (FParent <> nil) then
          FClip := FParent.Clip;
      end else
        FClip := TSvgClipRect.Parse(AValue);

    attrClipPath:
      begin
        Val := AValue;
        Val.Trim;
        Val.TrimEnd;
        if Val.CompareText('none') then
        begin
          FClipPathID := '';
          FClipPathShape := TSvgClipShape.None;
        end else
        if Val.CompareText('inherit') then
        begin
          if (FParent <> nil) then
          begin
            FClipPathID := FParent.ClipPathID;
            FClipPathShape := FParent.ClipPathShape;
          end;
        end else
        if Val.StartsText('url(', False) then
        begin
          FClipPathID := Val.ToUtf8;
          FClipPathShape := TSvgClipShape.None;
        end else
        if TSvgClipShape.TryParse(Val, ClipShape) then
        begin
          FClipPathShape := ClipShape;
          FClipPathID := '';
        end;
      end;

    attrMask:
      FMaskID := AValue.ToUtf8;

    attrMixBlendMode:
      FMixBlendMode := ParseSvgBlendMode(AValue);

    attrIsolation:
      FIsolation := ParseSvgIsolation(AValue);

    attrFilter:
      FFilterID := AValue.ToUtf8;

    attrEnableBackground:
      // W3C SVG 1.1 Specification §15.2.1 ('enable-background' property).
      // 'new' establishes a new background image canvas initialized to transparent black.
      FEnableBackground := ParseSvgEnableBackground(AValue);

    attrRequiredFeatures:
      SetRequiredFeatures(AValue.ToUtf8);

    attrRequiredExtensions:
      FRequiredExtensions := AValue.ToUtf8;

    attrSystemLanguage:
      FSystemLanguage := AValue.ToUtf8;

    attrFont:
      // According to W3C SVG 1.1 Specification Section 6.2:
      // "Shorthand properties cannot be used as presentation attributes."
      if AFromCss then
        ParseFontProperty(AValue);

    attrFontFamily:
      FFontFamily := AValue.ToUtf8;

    attrFontSize:
      begin
        FFontSize := TSvgLength.Parse(AValue);
        Include(FSpecified, npFontSize);
      end;

    attrFontWeight:
      FFontWeight := TSvgFontWeight.Parse(AValue);

    attrFontStyle:
      FFontStyle := AValue.ToUtf8;

    attrTextAnchor:
      FTextAnchor := ParseSvgTextAnchor(AValue);

    attrTextDecoration:
      begin
        Val := AValue;
        Val.Trim(sWhiteSpaceSeparators);
        if Val.CompareText('inherit') then
        begin
          if FParent <> nil then
            FTextDecoration := FParent.TextDecoration
          else
            FTextDecoration := cDefaultTextDecorations;
        end else
        if TryParseSvgTextDecoration(Val, TextDecorationValue) then
          FTextDecoration := TextDecorationValue;
      end;

    attrTextAlign:
      begin
        FTextAlign := taHorNone;
        case AValue.Len of
          3:
            if AValue.CompareText('end') then
              FTextAlign := taHorRight;

          4:
            if AValue.CompareText('left') then
              FTextAlign := taHorLeft;

          5:
            if AValue.CompareText('right') then
              FTextAlign := taHorRight;

          6:
            if AValue.CompareText('center') or AValue.CompareText('middle') then
              FTextAlign := taHorCenter;

          7:
            if AValue.CompareText('justify') then
              FTextAlign := taHorJustify;
        end;
      end;

    attrLetterSpacing:
      FLetterSpacing := TSvgLength.Parse(AValue);

    attrKerning:
      begin
        Val := AValue;
        Val.Trim;
        Val.TrimEnd;
        if Val.CompareText('inherit') then
        begin
          if FParent <> nil then
            FKerning := FParent.Kerning
          else
            FKerning := TSvgLength.Create(suAuto);
        end else
        if Val.CompareText('auto') then
          FKerning := TSvgLength.Create(suAuto)
        else
        if (Val.Len > 0) and (Val.Text^ in ['0'..'9', '+', '-', '.']) then
          FKerning := TSvgLength.Parse(Val);
      end;

    attrFontKerning:
      // CSS Fonts Level 3 / SVG 2 font-kerning is a CSS property (not an SVG presentation attribute).
      if AFromCss then
      begin
        Val := AValue;
        Val.Trim;
        Val.TrimEnd;
        if Val.CompareText('inherit') then
        begin
          if FParent <> nil then
            FFontKerning := FParent.FontKerning
          else
            FFontKerning := kernAuto;
        end else
        if TryParseSvgFontKerning(Val, FontKerningValue) then
          FFontKerning := FontKerningValue;
      end;

    attrWhiteSpace:
      begin
        Val := AValue;
        Val.Trim;
        Val.TrimEnd;
        if Val.CompareText('inherit') then
        begin
          if FParent <> nil then
            FWhiteSpace := FParent.WhiteSpace
          else
            FWhiteSpace := wsNormal;
          Include(FSpecified, npWhiteSpace);
        end else
        if TryParseSvgWhiteSpace(Val, WhiteSpaceValue) then
        begin
          FWhiteSpace := WhiteSpaceValue;
          Include(FSpecified, npWhiteSpace);
        end;
      end;

    attrXmlSpace:
      // XML 1.0 / SVG 1.1 xml:space attribute (not a CSS property).
      // Per SVG 2 §11.5, explicit white-space on the same element takes precedence over xml:space.
      if (not AFromCss) and (not (npWhiteSpace in FSpecified)) then
      begin
        Val := AValue;
        Val.Trim;
        Val.TrimEnd;
        if Val.CompareText('preserve') then
          FWhiteSpace := wsPre
        else
        if Val.CompareText('default') then
          FWhiteSpace := wsNormal;
      end;

    attrStyle:
      // Defer inline style parsing so stylesheet rules (classes/IDs) apply first during cascade evaluation
      FStyleAttr := AValue.ToUtf8;

    attrVectorEffect:
      FVectorEffect := ParseSvgVectorEffect(AValue);

    attrColorInterpolationFilters:
      begin
        Val := AValue;
        Val.Trim;
        Val.TrimEnd;
        if Val.CompareText('inherit') then
          Exclude(FSpecified, npColorInterpolationFilters)
        else
        if TryParseSvgColorInterpolation(Val, FColorInterpolationFilters) then
          Include(FSpecified, npColorInterpolationFilters)
      end;

    attrStopColor:
      begin
        Val := AValue;
        Val.Trim;
        Val.TrimEnd;
        if Val.CompareText('inherit') then
        begin
          FStopColor := TSvgColor.Unset;
          Include(FSpecified, npStopColorInherit);
        end else
          SetStopColor(TSvgColor.Parse(Val));
      end;
  end;
end;

function TSvgNode.CheckRequiredFeatures: Boolean;
var
  Value: TValuePUtf8Char;
  OneFeature: TValuePUtf8Char;
begin
  // - If the attribute is not present, then its implicit evaluated value is true.
  // - If a null string or empty string value is given to attribute
  //   requiredFeatures, the attribute is evaluate to false.
  if (Length(FRequiredFeatures) = 0) then
    Exit(True);

  if (Length(FRequiredFeatures) = 1) and (FRequiredFeatures[1] = #0) then
    Exit(False);

  Value := TValuePUtf8Char.FromString(FRequiredFeatures);

  Value.Trim;

  if (Value.Len = 0) then
    Exit(False);

  while (Value.Len > 0) do
  begin
    OneFeature := Value.Split(sWhiteSpaceSeparators, True);

    if (OneFeature.Len = 0) then
      break; // Guard against zero advance -> endless loop. Likely not necessary

    if not IsSupportedSvgFeature(OneFeature) then
      Exit(False);
  end;

  Result := True;
end;

function TSvgNode.GetElementTag: UTF8String;
begin
  Result := '';
end;

function TSvgNode.CanCull: boolean;
begin
  Result := True;
end;

function TSvgNode.HandlesOwnOffscreen: Boolean;
begin
  Result := False;
end;

function TSvgNode.NeedsOffscreenIsolation(ADocumentRoot: TSvgNode): Boolean;
begin
  Result := False;
end;

function TSvgNode.InheritsBlendMode: Boolean;
begin
  Result := True;
end;

function TSvgNode.CheckRequiredExtensions: Boolean;
var
  Value: TValuePUtf8Char;
begin
  if (FRequiredExtensions = '') then
    Exit(True);

  Value := TValuePUtf8Char.FromString(FRequiredExtensions);
  Value.Trim;
  // If non-empty, since Graphics32 does not support third-party SVG extensions, return False
  Result := (Value.Len = 0);
end;

function TSvgNode.CheckSystemLanguage: Boolean;
var
  LocalSysLang: TValuePUtf8Char;
  GlobalSysLang: TValuePUtf8Char;
  OneLang: TValuePUtf8Char;
begin
  if (FSystemLanguage = '') then
    Exit(True);

  LocalSysLang := TValuePUtf8Char.FromString(FSystemLanguage);
  LocalSysLang.Trim;
  if (LocalSysLang.Len = 0) then
    Exit(True);

  GlobalSysLang := TValuePUtf8Char.FromString(GlobalSystemLanguage);

  while (LocalSysLang.Len > 0) do
  begin
    OneLang := LocalSysLang.Split(sListSeparators, True);

    if (OneLang.Len > 0) and MatchLanguageTag(GlobalSysLang, OneLang) then
      Exit(True);
  end;
  Result := False;
end;

function TSvgNode.PassesConditionalProcessing: Boolean;
begin
  Result := CheckRequiredFeatures and CheckRequiredExtensions and CheckSystemLanguage;
end;

function ExtractUrlID(const AURL: TValuePUtf8Char): TValuePUtf8Char; overload;
begin
  Result := AURL;
  Result.Trim;
  Result.TrimEnd;

  // Resolve url() function
  // https://www.w3.org/TR/css3-values/#url-value
  if (Result.StartsText('url(', True)) then
  begin
    if (Result.LastChar = ')') then
      Dec(Result.Len);
    Result.Trim;
    Result.TrimEnd;

    // TODO : Handle backslash escaping

    while (Result.TrimQuotes) do
      ; // Loop to handle double quotes
  end;

  // Remove a leading # fragment char if there is one
  // https://www.w3.org/TR/SVG/linking.html#TermURLReferenceWithFragmentIdentifier
  Result.Trim(['#']);
end;

function ExtractUrlID(const AUrlStr: UTF8String): TValuePUtf8Char; overload;
begin
  Result := ExtractUrlID(TValuePUtf8Char.FromString(AUrlStr));
end;

procedure TSvgNode.ParseStyleAttribute(AStyleStr: TValuePUtf8Char);
var
  CleanStyle: UTF8String;
  StyleVal: TValuePUtf8Char;
  decl, k, v: TValuePUtf8Char;
  Keyword: TSvgAttributeKeyword;
begin
  if (AStyleStr.Len <= 0) then
    Exit;

  if StripCssComments(AStyleStr, CleanStyle) then
    StyleVal := TValuePUtf8Char.FromString(CleanStyle)
  else
    StyleVal := AStyleStr;

  StyleVal.Trim;
  while StyleVal.Len > 0 do
  begin
    decl := StyleVal.Split(';', True);
    decl.Trim;
    decl.TrimEnd;
    if decl.Len > 0 then
    begin
      k := decl.Split(':', True);
      k.Trim;
      k.TrimEnd;
      v := decl;
      v.Trim;
      v.TrimEnd;
      if (k.Len > 0) and (v.Len > 0) then
      begin
        Keyword := KeywordLookup(k);
        if (Keyword <> attrNone) then
          ParseAttribute(Keyword, v, True);
      end;
    end;
  end;
end;

procedure TSvgNode.ParseStyleAttribute(const AStyleStr: UTF8String);
var
  Str: TValuePUtf8Char;
begin
  Str := TValuePUtf8Char.FromString(AStyleStr);
  ParseStyleAttribute(Str);
end;


//------------------------------------------------------------------------------
//
//      TSvgCustomGroupNode
//
//------------------------------------------------------------------------------
function TSvgCustomGroupNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  if FOpacity < 1.0 then
    Result := Result + Format(' (opacity=%s)', [FloatToString(FOpacity)]);
end;

function TSvgCustomGroupNode.DumpChildren(Indent: Integer): string;
var
  i: Integer;
begin
  Result := Result + inherited DumpChildren(Indent);
  for i := 0 to FChildren.Count - 1 do
    Result := Result + sLineBreak + FChildren[i].Dump(Indent + 1);
end;

constructor TSvgCustomGroupNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FChildren := TObjectList<TSvgNode>.Create(True);
  FCachedViewport := FloatRect(NaN, Nan, Nan, Nan);
  FCachedVisualViewport := FloatRect(NaN, Nan, Nan, Nan);
  FCanCullState := -1;
end;

destructor TSvgCustomGroupNode.Destroy;
begin
  FChildren.Free;
  inherited Destroy;
end;

function TSvgCustomGroupNode.Clone(AParent: TSvgNode): TSvgNode;
var
  groupRes: TSvgCustomGroupNode;
  i: Integer;
begin
  groupRes := TSvgCustomGroupNode(inherited Clone(AParent));
  for i := 0 to FChildren.Count - 1 do
    groupRes.AddChild(FChildren[i].Clone(groupRes));
  groupRes.FCachedViewport := FloatRect(NaN, Nan, Nan, Nan);
  groupRes.FCachedVisualViewport := FloatRect(NaN, Nan, Nan, Nan);
  Result := groupRes;
end;

function TSvgCustomGroupNode.GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  i: Integer;
  Child: TSvgNode;
  ChildBox: TFloatRect;
  First: Boolean;
begin
  // Calculates the object bounding box for a group node by uniting the bounding boxes
  // of all renderable child nodes. Per W3C SVG 1.1 §5.12, the object bounding box is
  // calculated strictly on fill geometry without stroke, clipping, markers, or filter effects.
  // Child node transformations are applied to transform child bounds into parent group coordinate space.

  if (not IsNan(FCachedViewport.Left)) and (FCachedViewport = AViewport) then
    Exit(FCachedObjectBoundingBox);

  First := True;
  Result := FloatRect(0, 0, 0, 0);

  for i := 0 to FChildren.Count - 1 do
  begin
    Child := FChildren[i];

    if (not Child.IsRenderable) or (Child.IsDisplayNone) then
      continue;

    ChildBox := Child.GetObjectBoundingBox(AViewport);

    if (ChildBox.Right <= ChildBox.Left) and (ChildBox.Bottom <= ChildBox.Top) then
      continue;

    if not IsIdentityMatrix(Child.Transform) then
      ChildBox := TFloatMatrixHelper(Child.Transform).TransformRect(ChildBox);

    if First then
      Result := ChildBox
    else
      GR32.UnionRect(Result, Result, ChildBox);

    First := False;
  end;

  // Cache the result
  FCachedViewport := AViewPort;
  FCachedObjectBoundingBox := Result;
end;

function TSvgCustomGroupNode.GetStrokeBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  i: Integer;
  Child: TSvgNode;
  ChildBox: TFloatRect;
  First: Boolean;
begin
  First := True;
  Result := FloatRect(0, 0, 0, 0);

  for i := 0 to FChildren.Count - 1 do
  begin
    Child := FChildren[i];

    if (not Child.IsRenderable) or (Child.IsDisplayNone) then
      continue;

    ChildBox := Child.GetStrokeBoundingBox(AViewport);

    if (ChildBox.Right <= ChildBox.Left) and (ChildBox.Bottom <= ChildBox.Top) then
      continue;

    if not IsIdentityMatrix(Child.Transform) then
      ChildBox := TFloatMatrixHelper(Child.Transform).TransformRect(ChildBox);

    if First then
      Result := ChildBox
    else
      GR32.UnionRect(Result, Result, ChildBox);

    First := False;
  end;
end;

function TSvgCustomGroupNode.GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  i: Integer;
  Child: TSvgNode;
  ChildBox: TFloatRect;
  First: Boolean;
  BBoxWidth, BBoxHeight, HalfStroke: Single;
begin
  // Calculates the visual bounding box for a group node by uniting the visual bounding boxes
  // of all renderable child nodes (including stroke and child filter expansions), ensuring container
  // group bounding boxes (GroupBounds) and offscreen surface allocations (GroupRoi) in
  // TSvgRenderer.RenderGroupNode encompass child filter region expansions and strokes.

  if (not IsNan(FCachedVisualViewport.Left)) and (FCachedVisualViewport = AViewport) then
    Exit(FCachedVisualBoundingBox);

  First := True;
  Result := FloatRect(0, 0, 0, 0);

  for i := 0 to FChildren.Count - 1 do
  begin
    Child := FChildren[i];

    if (not Child.IsRenderable) or (Child.IsDisplayNone) then
      Continue;

    ChildBox := Child.GetVisualBoundingBox(AViewport);

    if (ChildBox.Right <= ChildBox.Left) and (ChildBox.Bottom <= ChildBox.Top) then
      continue;

    if not IsIdentityMatrix(Child.Transform) then
      ChildBox := TFloatMatrixHelper(Child.Transform).TransformRect(ChildBox);

    if First then
      Result := ChildBox
    else
      GR32.UnionRect(Result, Result, ChildBox);
    First := False;
  end;

  // Apply group's own stroke if any
  if (Result.Right >= Result.Left) and (Result.Bottom >= Result.Top) and
     ((Result.Right > Result.Left) or (Result.Bottom > Result.Top)) then
  begin
    if (not FStroke.Color.IsNone) and (FStroke.Width.Value > 0) then
    begin
      HalfStroke := GetSizePx(FStroke.Width, AViewport) * 0.5;
      if (FStroke.JoinStyle in [sjsMiter, sjsArcs]) then
        HalfStroke := HalfStroke * Max(1.0, FStroke.MiterLimit);
      GR32.InflateRect(Result, HalfStroke, HalfStroke);
    end;
  end;

  // Apply group's own filter if any
  if (ResolvedFilter <> nil) then
  begin

    if (Result.IsEmpty) then
      Result := AViewport;

    BBoxWidth := Result.Width;
    BBoxHeight := Result.Height;
    if BBoxWidth <= 0 then BBoxWidth := 1.0;
    if BBoxHeight <= 0 then BBoxHeight := 1.0;

    if (ResolvedFilter.FilterUnits = guObjectBoundingBox) then
    begin
      Result.Left := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.X, 1.0) * BBoxWidth;
      Result.Top := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Y, 1.0) * BBoxHeight;
      Result.Right := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.Width, 1.0) * BBoxWidth;
      Result.Bottom := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Height, 1.0) * BBoxHeight;
    end else
    begin
      Result.Left := ResolvedFilter.GetSizePx(ResolvedFilter.X, AViewport.Width);
      Result.Top := ResolvedFilter.GetSizePx(ResolvedFilter.Y, AViewport.Height);
      Result.Right := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.Width, AViewport.Width);
      Result.Bottom := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Height, AViewport.Height);
    end;

  end;

  // Cache the result
  FCachedVisualViewport := AViewPort;
  FCachedVisualBoundingBox := Result;
end;

procedure TSvgCustomGroupNode.AddChild(AChild: TSvgNode);
var
  Ancestor: TSvgNode;
begin
  if (AChild = nil) then
    exit;

  AChild.Parent := Self;
  FChildren.Add(AChild);

  // Invalidate CanCull cache on all ancestors
  Ancestor := Self;
  while (Ancestor <> nil) do
  begin
    if (Ancestor is TSvgCustomGroupNode) then
      TSvgCustomGroupNode(Ancestor).FCanCullState := -1;
    Ancestor := Ancestor.Parent;
  end;
end;

function TSvgCustomGroupNode.CanCull: boolean;
var
  i: Integer;
  Child: TSvgNode;
begin
  if (FCanCullState >= 0) then
    Exit(FCanCullState <> 0);

  Result := True;
  for i := 0 to FChildren.Count - 1 do
  begin
    Child := FChildren[i];
    if Child.IsRenderable and (not Child.IsDisplayNone) and (not Child.CanCull) then
    begin
      Result := False;
      Break;
    end;
  end;

  // Cache result so we can avoid the traversal
  if Result then
    FCanCullState := 1
  else
    FCanCullState := 0;
end;

function TSvgCustomGroupNode.NeedsOffscreenIsolation(ADocumentRoot: TSvgNode): Boolean;
begin
  // Note: For the root document node (ADocumentRoot), the render target is already
  // the background canvas per W3C SVG 1.1 §15.2.1; isolating ADocumentRoot into
  // an offscreen buffer causes scale distortion and position shift under zoom/pan
  // with clamped filters (see TestEnableBackgroundRootZoomPan).
  Result := (FIsolation = isoIsolate) or
    ((Self <> ADocumentRoot) and (FEnableBackground = ebNew));
end;

function TSvgCustomGroupNode.InheritsBlendMode: Boolean;
begin
  Result := False;
end;


//------------------------------------------------------------------------------
//
//      TSvgGroupNode
//
//------------------------------------------------------------------------------
function TSvgGroupNode.GetElementTag: UTF8String;
begin
  Result := 'g';
end;


//------------------------------------------------------------------------------
//
//      TSvgSwitchNode
//
//------------------------------------------------------------------------------
function TSvgSwitchNode.GetElementTag: UTF8String;
begin
  Result := 'switch';
end;

function TSvgSwitchNode.GetSelectedChild: TSvgNode;
var
  Child: TSvgNode;
begin
  for Child in Children do
    if (Child <> nil) and (not Child.IsDisplayNone) and Child.PassesConditionalProcessing then
      Exit(Child);

  Result := nil;
end;

function TSvgSwitchNode.GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect;
begin
  // Returns bounding box of the active selected child set during Stage 2 tree normalization
  if (FSelectedChild <> nil) then
    Result := FSelectedChild.GetObjectBoundingBox(AViewport)
  else
    Result := inherited GetObjectBoundingBox(AViewport);
end;

function TSvgSwitchNode.GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect;
begin
  if (FSelectedChild <> nil) then
    Result := FSelectedChild.GetVisualBoundingBox(AViewport)
  else
    Result := inherited GetVisualBoundingBox(AViewport);
end;


//------------------------------------------------------------------------------
//
//      TSvgTextPositioningNode
//
//------------------------------------------------------------------------------
constructor TSvgTextPositioningNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FTextLength := TSvgLength.Create(0.0, suPx);
  FLengthAdjust := laSpacing;
end;

function TSvgTextPositioningNode.CanCull: boolean;
begin
  Result := False; // It's possible but not worth the effort
end;

function TSvgTextPositioningNode.NeedsOffscreenIsolation(ADocumentRoot: TSvgNode): Boolean;
begin
  // TSvgTextPositioningNode inherits from TSvgCustomGroupNode only to store
  // child text spans (<tspan>, <textPath>), not as a container group.
  Result := False;
end;

function TSvgTextPositioningNode.InheritsBlendMode: Boolean;
begin
  // Text elements are graphics elements and inherit ancestor mix-blend-mode.
  Result := True;
end;

function TSvgTextPositioningNode.IsTextRoot: Boolean;
begin
  Result := False;
end;

function TSvgTextPositioningNode.Clone(AParent: TSvgNode): TSvgNode;
var
  textRes: TSvgTextPositioningNode;
begin
  textRes := TSvgTextPositioningNode(inherited Clone(AParent));
  textRes.FXArray := Copy(FXArray);
  textRes.FYArray := Copy(FYArray);
  textRes.FDxArray := Copy(FDxArray);
  textRes.FDyArray := Copy(FDyArray);
  textRes.FRotate := Copy(FRotate);
  textRes.FTextContent := FTextContent;
  textRes.FTextLength := FTextLength;
  textRes.FSpecified := FSpecified;
  textRes.FLengthAdjust := FLengthAdjust;
  Result := textRes;
end;

function TSvgTextPositioningNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  Result := Result + Format(' (x=%s, y=%s)', [SvgLengthToString(X), SvgLengthToString(Y)]);
  if Length(FRotate) > 0 then
    Result := Result + Format(' (rotate="%s")', [FloatToString(FRotate[0])]);
  if HasTextLength then
    Result := Result + Format(' (textLength=%s)', [SvgLengthToString(FTextLength)]);
  if FLengthAdjust <> laSpacing then
    Result := Result + Format(' (lengthAdjust="%s")', [SvgLengthAdjustToString(FLengthAdjust)]);
  if FTextContent <> '' then
    Result := Result + Format(' (text="%s")', [FTextContent]);
end;

function TSvgTextPositioningNode.GetDx: TSvgLength;
begin
  if (FDxArray <> nil) then
    Result := FDxArray[0]
  else
    Result := TSvgLength.Create(0.0, suPx);
end;

function TSvgTextPositioningNode.GetDy: TSvgLength;
begin
  if (FDyArray <> nil) then
    Result := FDyArray[0]
  else
    Result := TSvgLength.Create(0.0, suPx);
end;

function TSvgTextPositioningNode.GetHasDx: Boolean;
begin
  Result := (FDxArray <> nil);
end;

function TSvgTextPositioningNode.GetHasDy: Boolean;
begin
  Result := (FDyArray <> nil);
end;

function TSvgTextPositioningNode.GetHasTextLength: Boolean;
begin
  Result := (tpTextLength in FSpecified);
end;

function TSvgTextPositioningNode.GetHasX: Boolean;
begin
  Result := (FXArray <> nil);
end;

function TSvgTextPositioningNode.GetHasY: Boolean;
begin
  Result := (FYArray <> nil);
end;

function TSvgTextPositioningNode.GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  ChildBox: TFloatRect;
  TextWidth, TextHeight, FontSizePx, XPx, YPx: Single;
  PosNode: TSvgTextPositioningNode;
begin
  // Since the parser doesn't have access to the actual font, we have to
  // calculate the bounding box for text positioning nodes (<text>, <tspan>,
  // <textPath>) by *estimating* text content extent and uniting with child
  // node bounding boxes.

  ChildBox := inherited GetObjectBoundingBox(AViewport);

  if (FTextContent <> '') then
  begin
    FontSizePx := GetFontSizePx;
    if FontSizePx <= 0 then
      FontSizePx := 12.0;

    TextWidth := Length(FTextContent) * (FontSizePx * 0.6);
    TextHeight := FontSizePx;

    // Inherit X/Y from nearest ancestor TSvgTextPositioningNode when not specified on this span
    PosNode := Self;
    while (not PosNode.HasX) and (PosNode.Parent is TSvgTextPositioningNode) do
      PosNode := TSvgTextPositioningNode(PosNode.Parent);
    XPx := PosNode.GetSizePx(PosNode.X, AViewport.Width) + GetSizePx(Dx, AViewport.Width);

    PosNode := Self;
    while (not PosNode.HasY) and (PosNode.Parent is TSvgTextPositioningNode) do
      PosNode := TSvgTextPositioningNode(PosNode.Parent);
    YPx := PosNode.GetSizePx(PosNode.Y, AViewport.Height) + GetSizePx(Dy, AViewport.Height);

    case FTextAnchor of
      taMiddle: XPx := XPx - TextWidth * 0.5;
      taEnd:    XPx := XPx - TextWidth;
    end;

    Result := FloatRect(XPx, YPx - TextHeight * 0.8, XPx + TextWidth, YPx + TextHeight * 0.2);

    if (ChildBox.Right > ChildBox.Left) and (ChildBox.Bottom > ChildBox.Top) then
    begin
      // Union
      if ChildBox.Left < Result.Left then Result.Left := ChildBox.Left;
      if ChildBox.Right > Result.Right then Result.Right := ChildBox.Right;
      if ChildBox.Top < Result.Top then Result.Top := ChildBox.Top;
      if ChildBox.Bottom > Result.Bottom then Result.Bottom := ChildBox.Bottom;
    end;
  end else
    Result := ChildBox;
end;

function TSvgTextPositioningNode.GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  BBoxWidth, BBoxHeight, HalfStroke: Single;
begin
  // Calculates the visual bounding box for text positioning nodes (<text>, <tspan>, <textArea>).
  // Because TSvgTextPositioningNode inherits from TSvgCustomGroupNode but stores direct text
  // in FTextContent rather than as child nodes, visual bounds calculation must start with its own
  // GetObjectBoundingBox (which evaluates FTextContent and descendant text positioning spans)
  // before applying stroke expansion and filter region adjustments.
  Result := GetObjectBoundingBox(AViewport);

  if (Result.Right >= Result.Left) and (Result.Bottom >= Result.Top) and
     ((Result.Right > Result.Left) or (Result.Bottom > Result.Top)) then
  begin
    if (not FStroke.Color.IsNone) and (FStroke.Width.Value > 0) then
    begin
      HalfStroke := GetSizePx(FStroke.Width, AViewport) * 0.5;
      if (FStroke.JoinStyle in [sjsMiter, sjsArcs]) then
        HalfStroke := HalfStroke * Max(1.0, FStroke.MiterLimit);
      GR32.InflateRect(Result, HalfStroke, HalfStroke);
    end;
  end;

  if (ResolvedFilter = nil) then
    exit;

  if (Result.IsEmpty) then
    Result := AViewport;

  BBoxWidth := Result.Width;
  BBoxHeight := Result.Height;
  if BBoxWidth <= 0 then BBoxWidth := 1.0;
  if BBoxHeight <= 0 then BBoxHeight := 1.0;

  if (ResolvedFilter.FilterUnits = guObjectBoundingBox) then
  begin
    Result.Left := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.X, 1.0) * BBoxWidth;
    Result.Top := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Y, 1.0) * BBoxHeight;
    Result.Right := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.Width, 1.0) * BBoxWidth;
    Result.Bottom := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Height, 1.0) * BBoxHeight;
  end else
  begin
    Result.Left := ResolvedFilter.GetSizePx(ResolvedFilter.X, AViewport.Width);
    Result.Top := ResolvedFilter.GetSizePx(ResolvedFilter.Y, AViewport.Height);
    Result.Right := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.Width, AViewport.Width);
    Result.Bottom := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Height, AViewport.Height);
  end;
end;

function TSvgTextPositioningNode.GetX: TSvgLength;
begin
  if (FXArray <> nil) then
    Result := FXArray[0]
  else
    Result := TSvgLength.Create(0.0, suPx);
end;

function TSvgTextPositioningNode.GetY: TSvgLength;
begin
  if (FYArray <> nil) then
    Result := FYArray[0]
  else
    Result := TSvgLength.Create(0.0, suPx);
end;

procedure TSvgTextPositioningNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrTransform:
      // Per SVG 1.1 §10.5/§10.13 and CSS Transforms 1 §2, descendant elements
      // of text content elements (<tspan>, <textPath>) are not transformable.
      if IsTextRoot then
        inherited;

    attrX:
      FXArray := ParseLengthArray(AValue);

    attrY:
      FYArray := ParseLengthArray(AValue);

    attrDx:
      FDxArray := ParseLengthArray(AValue);

    attrDy:
      FDyArray := ParseLengthArray(AValue);

    attrRotate:
      FRotate := ParseFloatArray(AValue);

    attrTextLength:
      begin
        FTextLength := TSvgLength.Parse(AValue);
        Include(FSpecified, tpTextLength);
      end;

    attrLengthAdjust:
      FLengthAdjust := ParseSvgLengthAdjust(AValue);
  else
    inherited;
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgTextPathNode
//
//------------------------------------------------------------------------------
constructor TSvgTextPathNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FHref := '';
  FStartOffset := TSvgLength.Create(0.0, suPx);
  FResolvedPathNode := nil;
end;

function TSvgTextPathNode.Clone(AParent: TSvgNode): TSvgNode;
var
  tpRes: TSvgTextPathNode;
begin
  tpRes := TSvgTextPathNode(inherited Clone(AParent));
  tpRes.FHref := FHref;
  tpRes.FStartOffset := FStartOffset;
  tpRes.FResolvedPathNode := FResolvedPathNode;
  Result := tpRes;
end;

function TSvgTextPathNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  if FHref <> '' then
    Result := Result + Format(' (href="%s")', [FHref]);
  if FStartOffset.Value <> 0 then
    Result := Result + Format(' (startOffset=%s)', [SvgLengthToString(FStartOffset)]);
end;

procedure TSvgTextPathNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrHref, attrXLinkHref:
      FHref := AValue.ToUtf8;

    attrStartOffset:
      FStartOffset := TSvgLength.Parse(AValue);
  else
    inherited;
  end;
end;

function TSvgTextPathNode.GetElementTag: UTF8String;
begin
  Result := 'textpath';
end;

function TSvgTextPathNode.GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  FontSizePx: Single;
begin
  // Since <textPath> does not have absolute X/Y attributes, its bounding box
  // must be calculated from the referenced vector path contour (FResolvedPathNode),
  // inflated by font-size to encompass glyph baselines and ascenders/descenders.
  if FResolvedPathNode <> nil then
  begin
    Result := FResolvedPathNode.GetObjectBoundingBox(AViewport);
    FontSizePx := GetFontSizePx;
    if FontSizePx <= 0 then
      FontSizePx := 12.0;
    GR32.InflateRect(Result, FontSizePx, FontSizePx);
  end else
    Result := inherited GetObjectBoundingBox(AViewport);
end;


//------------------------------------------------------------------------------
//
//      TSvgPaintServerNode
//
//------------------------------------------------------------------------------
function TSvgPaintServerNode.ShouldApply(const AObjectBounds: TFloatRect): boolean;
begin
  Result := True;
end;


//------------------------------------------------------------------------------
//
//      TSvgGradientNode
//
//------------------------------------------------------------------------------
function TSvgGradientNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

constructor TSvgGradientNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FStops := TList<TSvgGradientStop>.Create;
  FSpreadMethod := smPad;
  FGradientUnits := guObjectBoundingBox;
  FHref := '';
  FSpecified := [];
end;

destructor TSvgGradientNode.Destroy;
begin
  FCachedLUT.LUT.Free;
  FStops.Free;
  inherited Destroy;
end;

function TSvgGradientNode.CanFill: boolean;
begin
  Result := (Stops.Count > 0);
end;

function TSvgGradientNode.Clone(AParent: TSvgNode): TSvgNode;
var
  gradRes: TSvgGradientNode;
  i: Integer;
begin
  gradRes := TSvgGradientNode(inherited Clone(AParent));
  gradRes.FSpreadMethod := FSpreadMethod;
  gradRes.FGradientUnits := FGradientUnits;
  gradRes.FHref := FHref;
  gradRes.FSpecified := FSpecified;
  for i := 0 to FStops.Count - 1 do
    gradRes.AddStop(FStops[i]);
  Result := gradRes;
end;

function TSvgGradientNode.DumpChildren(Indent: Integer): string;
var
  indentStr: string;
  i: Integer;
  stop: TSvgGradientStop;
begin
  indentStr := StringOfChar(' ', (Indent + 1) * 2);
  for i := 0 to FStops.Count - 1 do
  begin
    stop := FStops[i];
    Result := Result + sLineBreak + indentStr +
      Format('TSvgGradientStop (offset=%s, color=%s, opacity=%s)',
        [FloatToString(stop.Offset), SvgColorToString(stop.Color), FloatToString(stop.Opacity)]);
  end;
end;

function TSvgGradientNode.DumpNode(Indent: Integer): string;
var
  spreadStr, unitsStr: string;
begin
  Result := inherited DumpNode(Indent);
  case FSpreadMethod of
    smReflect: spreadStr := 'smReflect';
    smRepeat: spreadStr := 'smRepeat';
  else
    spreadStr := 'smPad';
  end;
  case FGradientUnits of
    guUserSpaceOnUse: unitsStr := 'guUserSpaceOnUse';
  else
    unitsStr := 'guObjectBoundingBox';
  end;
  Result := Result + Format(' (spreadMethod=%s, units=%s)', [spreadStr, unitsStr]);
end;

procedure TSvgGradientNode.AddStop(const AStop: TSvgGradientStop);
begin
  FStops.Add(AStop);
end;

function TSvgGradientNode.AddStop(AOffset: Single; AColor: TSvgColor; AOpacity: Single): TSvgGradientStop;
begin
  Result := TSvgGradientStop.Create(AOffset, AColor, AOpacity);
  AddStop(Result);
end;

procedure TSvgGradientNode.InheritFrom(ParentGradient: TSvgGradientNode);
var
  i: Integer;
begin
  if ParentGradient = nil then
    Exit;

  if FStops.Count = 0 then
  begin
    for i := 0 to ParentGradient.FStops.Count - 1 do
      FStops.Add(ParentGradient.FStops[i]);
  end;

  if not (gpGradientTransform in FSpecified) then
  begin
    FTransform := ParentGradient.FTransform;
    if gpGradientTransform in ParentGradient.FSpecified then
      Include(FSpecified, gpGradientTransform);
  end;

  if not (gpSpreadMethod in FSpecified) then
  begin
    FSpreadMethod := ParentGradient.FSpreadMethod;
    if gpSpreadMethod in ParentGradient.FSpecified then
      Include(FSpecified, gpSpreadMethod);
  end;

  if not (gpGradientUnits in FSpecified) then
  begin
    FGradientUnits := ParentGradient.FGradientUnits;
    if gpGradientUnits in ParentGradient.FSpecified then
      Include(FSpecified, gpGradientUnits);
  end;
end;

procedure TSvgGradientNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrHref, attrXLinkHref:
      FHref := AValue.ToUtf8;

    attrSpreadMethod:
      begin
        if AValue.CompareText('reflect') then
          FSpreadMethod := smReflect
        else
        if AValue.CompareText('repeat') then
          FSpreadMethod := smRepeat
        else
          FSpreadMethod := smPad;
        Include(FSpecified, gpSpreadMethod);
      end;

    attrGradientUnits:
      begin
        if AValue.CompareText('userspaceonuse') then
          FGradientUnits := guUserSpaceOnUse
        else
          FGradientUnits := guObjectBoundingBox;
        Include(FSpecified, gpGradientUnits);
      end;

    attrGradientTransform, attrTransform:
      begin
        FTransform := ParseSvgTransform(AValue);
        Include(FSpecified, gpGradientTransform);
      end;
  else
    inherited;
  end;
end;

function TSvgGradientNode.ShouldApply(const AObjectBounds: TFloatRect): boolean;
begin
  // Per W3C SVG 1.1 Specification §13.2.2 & §13.2.3:
  // If gradientUnits="objectBoundingBox" and the bounding box of the target element
  // has zero width or zero height (such as horizontal or vertical lines), the gradient
  // is invalid and CreateFiller returns nil so rendering falls back to solid paint.
  if (GradientUnits = guObjectBoundingBox) and (AObjectBounds.IsEmpty) then
    Result := False
  else
    Result := inherited;
end;

function TSvgGradientNode.GetCachedLUT(AStopCount: integer; AOpacity: Single; ACurrentColor: TColor32; var LUT: TObject): boolean;
begin
  LUT := FCachedLUT.LUT;
  Result := (FCachedLUT.LUT <> nil) and (FCachedLUT.StopCount = AStopCount) and (FCachedLUT.Opacity = AOpacity) and (FCachedLUT.CurrentColor = ACurrentColor);
end;

procedure TSvgGradientNode.SetCachedLUT(AStopCount: integer; AOpacity: Single; ACurrentColor: TColor32; LUT: TObject);
begin
  if (FCachedLUT.LUT <> LUT) then
    FCachedLUT.LUT.Free;
  FCachedLUT.LUT := LUT;
  FCachedLUT.StopCount := AStopCount;
  FCachedLUT.Opacity := AOpacity;
  FCachedLUT.CurrentColor := ACurrentColor;
end;


//------------------------------------------------------------------------------
//
//      TSvgLinearGradientNode
//
//------------------------------------------------------------------------------
constructor TSvgLinearGradientNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  // TODO : Gradients support chained template inheritance via 'href'. Defaults should only be applied to anything unset after 'href' chain has been applied.
  FX1 := TSvgLength.Create(0.0, suPercent);
  FY1 := TSvgLength.Create(0.0, suPercent);
  FX2 := TSvgLength.Create(100.0, suPercent);
  FY2 := TSvgLength.Create(0.0, suPercent);
  FLinearSpecified := [];
end;

function TSvgLinearGradientNode.Clone(AParent: TSvgNode): TSvgNode;
var
  LinearGradientNode: TSvgLinearGradientNode;
begin
  LinearGradientNode := TSvgLinearGradientNode(inherited Clone(AParent));
  LinearGradientNode.FX1 := FX1;
  LinearGradientNode.FY1 := FY1;
  LinearGradientNode.FX2 := FX2;
  LinearGradientNode.FY2 := FY2;
  LinearGradientNode.FLinearSpecified := FLinearSpecified;
  Result := LinearGradientNode;
end;

function TSvgLinearGradientNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  Result := Result + Format(' (x1=%s, y1=%s, x2=%s, y2=%s)',
    [SvgLengthToString(FX1), SvgLengthToString(FY1), SvgLengthToString(FX2), SvgLengthToString(FY2)]);
end;

procedure TSvgLinearGradientNode.InheritFrom(ParentGradient: TSvgGradientNode);
var
  ParentNode: TSvgLinearGradientNode;
begin
  inherited InheritFrom(ParentGradient);
  if ParentGradient is TSvgLinearGradientNode then
  begin
    ParentNode := TSvgLinearGradientNode(ParentGradient);
    if not (lgpX1 in FLinearSpecified) then
    begin
      FX1 := ParentNode.FX1;
      if lgpX1 in ParentNode.FLinearSpecified then
        Include(FLinearSpecified, lgpX1);
    end;
    if not (lgpY1 in FLinearSpecified) then
    begin
      FY1 := ParentNode.FY1;
      if lgpY1 in ParentNode.FLinearSpecified then
        Include(FLinearSpecified, lgpY1);
    end;
    if not (lgpX2 in FLinearSpecified) then
    begin
      FX2 := ParentNode.FX2;
      if lgpX2 in ParentNode.FLinearSpecified then
        Include(FLinearSpecified, lgpX2);
    end;
    if not (lgpY2 in FLinearSpecified) then
    begin
      FY2 := ParentNode.FY2;
      if lgpY2 in ParentNode.FLinearSpecified then
        Include(FLinearSpecified, lgpY2);
    end;
  end;
end;

procedure TSvgLinearGradientNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrX1:
      begin
        FX1 := TSvgLength.Parse(AValue);
        Include(FLinearSpecified, lgpX1);
      end;

    attrY1:
      begin
        FY1 := TSvgLength.Parse(AValue);
        Include(FLinearSpecified, lgpY1);
      end;

    attrX2:
      begin
        FX2 := TSvgLength.Parse(AValue);
        Include(FLinearSpecified, lgpX2);
      end;

    attrY2:
      begin
        FY2 := TSvgLength.Parse(AValue);
        Include(FLinearSpecified, lgpY2);
      end;
  else
    inherited;
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgRadialGradientNode
//
//------------------------------------------------------------------------------
constructor TSvgRadialGradientNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  // TODO : Gradients support chained template inheritance via 'href'. Defaults should only be applied to anything unset after 'href' chain has been applied.
  FCx := TSvgLength.Create(50.0, suPercent);
  FCy := TSvgLength.Create(50.0, suPercent);
  FR := TSvgLength.Create(50.0, suPercent);
  FFx := TSvgLength.Create(50.0, suPercent);
  FFy := TSvgLength.Create(50.0, suPercent);
  FRadialSpecified := [];
end;

function TSvgRadialGradientNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  Result := Result + Format(' (cx=%s, cy=%s, r=%s, fx=%s, fy=%s)',
    [SvgLengthToString(FCx), SvgLengthToString(FCy), SvgLengthToString(FR), SvgLengthToString(Fx), SvgLengthToString(Fy)]);
end;

function TSvgRadialGradientNode.GetFx: TSvgLength;
begin
  if (rgpFx in FRadialSpecified) then
    Result := FFx
  else
    Result := FCx;
end;

function TSvgRadialGradientNode.GetFy: TSvgLength;
begin
  if (rgpFy in FRadialSpecified) then
    Result := FFy
  else
    Result := FCy;
end;

function TSvgRadialGradientNode.Clone(AParent: TSvgNode): TSvgNode;
var
  RadialGradientNode: TSvgRadialGradientNode;
begin
  RadialGradientNode := TSvgRadialGradientNode(inherited Clone(AParent));
  RadialGradientNode.FCx := FCx;
  RadialGradientNode.FCy := FCy;
  RadialGradientNode.FR := FR;
  RadialGradientNode.FFx := FFx;
  RadialGradientNode.FFy := FFy;
  RadialGradientNode.FRadialSpecified := FRadialSpecified;
  Result := RadialGradientNode;
end;

procedure TSvgRadialGradientNode.InheritFrom(ParentGradient: TSvgGradientNode);
var
  ParentNode: TSvgRadialGradientNode;
begin
  inherited InheritFrom(ParentGradient);
  if ParentGradient is TSvgRadialGradientNode then
  begin
    ParentNode := TSvgRadialGradientNode(ParentGradient);
    if not (rgpCx in FRadialSpecified) then
    begin
      FCx := ParentNode.FCx;
      if rgpCx in ParentNode.FRadialSpecified then
        Include(FRadialSpecified, rgpCx);
    end;
    if not (rgpCy in FRadialSpecified) then
    begin
      FCy := ParentNode.FCy;
      if rgpCy in ParentNode.FRadialSpecified then
        Include(FRadialSpecified, rgpCy);
    end;
    if not (rgpR in FRadialSpecified) then
    begin
      FR := ParentNode.FR;
      if rgpR in ParentNode.FRadialSpecified then
        Include(FRadialSpecified, rgpR);
    end;
    if not (rgpFx in FRadialSpecified) then
    begin
      FFx := ParentNode.FFx;
      if rgpFx in ParentNode.FRadialSpecified then
        Include(FRadialSpecified, rgpFx);
    end;
    if not (rgpFy in FRadialSpecified) then
    begin
      FFy := ParentNode.FFy;
      if rgpFy in ParentNode.FRadialSpecified then
        Include(FRadialSpecified, rgpFy);
    end;
  end;
end;

procedure TSvgRadialGradientNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrCx:
      begin
        FCx := TSvgLength.Parse(AValue);
        Include(FRadialSpecified, rgpCx);
      end;

    attrCy:
      begin
        FCy := TSvgLength.Parse(AValue);
        Include(FRadialSpecified, rgpCy);
      end;

    attrR:
      begin
        FR := TSvgLength.Parse(AValue);
        Include(FRadialSpecified, rgpR);
      end;

    attrFx:
      begin
        FFx := TSvgLength.Parse(AValue);
        Include(FRadialSpecified, rgpFx);
      end;

    attrFy:
      begin
        FFy := TSvgLength.Parse(AValue);
        Include(FRadialSpecified, rgpFy);
      end;
  else
    inherited;
  end;
end;

procedure TSvgRadialGradientNode.SetFx(const Value: TSvgLength);
begin
  FFx := Value;
  Include(FRadialSpecified, rgpFx);
end;

procedure TSvgRadialGradientNode.SetFy(const Value: TSvgLength);
begin
  FFy := Value;
  Include(FRadialSpecified, rgpFy);
end;


//------------------------------------------------------------------------------
//
//      TSvgConicalGradientNode
//
//------------------------------------------------------------------------------
constructor TSvgConicalGradientNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  // TODO : Gradients support chained template inheritance via 'href'. Defaults should only be applied to anything unset after 'href' chain has been applied.
  FCx := TSvgLength.Create(0.5, suPercent);
  FCy := TSvgLength.Create(0.5, suPercent);
  FAngle := 0.0;
  FStartAngle := 0.0;
  FEndAngle := 360.0;
end;

function TSvgConicalGradientNode.Clone(AParent: TSvgNode): TSvgNode;
var
  ConicalGradientNode: TSvgConicalGradientNode;
begin
  ConicalGradientNode := TSvgConicalGradientNode(inherited Clone(AParent));
  ConicalGradientNode.FCx := FCx;
  ConicalGradientNode.FCy := FCy;
  ConicalGradientNode.FAngle := FAngle;
  ConicalGradientNode.FStartAngle := FStartAngle;
  ConicalGradientNode.FEndAngle := FEndAngle;
  ConicalGradientNode.FConicalSpecified := FConicalSpecified;
  Result := ConicalGradientNode;
end;

function TSvgConicalGradientNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (cx=%s, cy=%s, angle=%s, startAngle=%s, endAngle=%s)',
    [SvgLengthToString(FCx), SvgLengthToString(FCy), FloatToString(FAngle), FloatToString(FStartAngle), FloatToString(FEndAngle)]);
end;

procedure TSvgConicalGradientNode.InheritFrom(ParentGradient: TSvgGradientNode);
var
  ParentNode: TSvgConicalGradientNode;
begin
  inherited InheritFrom(ParentGradient);
  if ParentGradient is TSvgConicalGradientNode then
  begin
    ParentNode := TSvgConicalGradientNode(ParentGradient);

    if not (cgpCx in FConicalSpecified) then
      FCx := ParentNode.FCx;

    if not (cgpCy in FConicalSpecified) then
      FCy := ParentNode.FCy;

    if not (cgpAngle in FConicalSpecified) then
      FAngle := ParentNode.FAngle;

    if not (cgpStartAngle in FConicalSpecified) then
      FStartAngle := ParentNode.FStartAngle;

    if not (cgpEndAngle in FConicalSpecified) then
      FEndAngle := ParentNode.FEndAngle;
  end;
end;

procedure TSvgConicalGradientNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrCx:
      begin
        FCx := TSvgLength.Parse(AValue);
        Include(FConicalSpecified, cgpCx);
      end;

    attrCy:
      begin
        FCy := TSvgLength.Parse(AValue);
        Include(FConicalSpecified, cgpCy);
      end;

    attrAngle:
      begin
        FAngle := ParseSvgAngle(AValue);
        Include(FConicalSpecified, cgpAngle);
      end;

    attrStartAngle:
      begin
        FStartAngle := ParseSvgAngle(AValue);
        Include(FConicalSpecified, cgpStartAngle);
      end;

    attrEndAngle:
      begin
        FEndAngle := ParseSvgAngle(AValue);
        Include(FConicalSpecified, cgpEndAngle);
      end;
  else
    inherited;
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgMeshPatchNode
//
//------------------------------------------------------------------------------
constructor TSvgMeshPatchNode.Create(AParent: TSvgNode);
var
  i: Integer;
begin
  inherited Create(AParent);

  for i := 0 to High(FStops) do
  begin
    FStops[i].Color := TSvgColor.Unset;
    FStops[i].Opacity := 1.0;
    FStops[i].Commands := TSvgPathCommands.Create;
    FCornerColors[i] := TSvgColor.Create(clBlack32);
    FCornerOpacities[i] := 1.0;
  end;

  // Default unit square patch [0..100]
  FControlPoints[0, 0] := FloatPoint(0, 0);
  FControlPoints[3, 0] := FloatPoint(100, 0);
  FControlPoints[3, 3] := FloatPoint(100, 100);
  FControlPoints[0, 3] := FloatPoint(0, 100);

  ResolveControlPoints(Default(TValuePUtf8Char));
end;

destructor TSvgMeshPatchNode.Destroy;
var
  i: Integer;
begin
  for i := 0 to High(FStops) do
    FStops[i].Commands.Free;
  inherited Destroy;
end;

(* http://tavmjong.free.fr/SVG/MESH/Mesh.html

- Each 'c' path consists of three points, using the last node of the previous
  path as the first node of the current path.

- The color is assigned to the corner at the start of the path.
  This follows the Cairo conventions (which follows the PDF convention).

- If a <meshPatch> is defined with less than the normal number of <stop>s it
  will be as if the first missing <stop> has an offset-path that consists of a
  line to the nominal end-point of the last missing <stop> and the other
  missing <stop>s have offset-paths that consist of zero-length lines.

- If a <stop> is missing an offset-path, it is as if the offset-path consists
  of a zero-length line unless the <stop> is the nominal last <stop> in a
  <messPatch> in which case it is as if the offset-path is a line to its
  nominal end-point.

- If a <stop> is missing a stop-color, it is as if the stop-color is the same
  as the previous <stop>.
  Note that only the first <meshPatch> in the first row defines a color on the
  first <stop>.

- Only 'c', 'C', 'l', and 'L' are allowed in "path".
  As patches are automatically completed, no 'z' or 'Z' is needed and the
  meaning of 'z' and 'Z' to close a path is a bit different than what is done
  for patches.

<meshGradient x="100" y="100" id="example"> <!-- x, y used for initial moveto. -->
 <meshRow> <!-- No attributes, used only to define begin/end of row. -->
   <meshPatch>
     <stop path="c  25,-25  75, 25  100,0" stop-color="blue" />
     <stop path="c  25, 25 -25, 75  0,100" stop-color="green" />
     <stop path="c -25, 25 -75,-25 -100,0" stop-color="orange" />
     <stop path="c -25,-25, 25,-75"        stop-color="red" /> <!-- Last point not needed (closed path). -->
   </meshPatch>
   <meshPatch>
     <stop path="c  25,-25  75, 25  100,0" /> <!-- stop-color from previous patch. -->
     <stop path="c  25, 25 -25, 75  0,100" stop-color="green" />
     <stop path="c -25, 25 -75,-25"        stop-color="orange" /> <!-- Last point not needed (closed path). -->
     <!-- Last path (left side) taken from right side of previous path (with points reversed). -->
   </meshPatch>
   ...
 </meshRow>
 <meshRow> <!-- New row. -->
   <meshPatch>
     <!-- First path (top side) taken from bottom path of patch above. -->
     <stop path="c  25, 25 -25, 75  0,100" /> <!-- stop-color from patch above. -->
     <stop path="c -25, 25 -75,-25 -100,0" stop-color="orange" />
     <stop path="c -25,-25, 25,-75"        stop-color="red" /> <!-- Last point not needed (closed path). -->
   </meshPatch>
   <meshPatch>
     <!-- First path (top side) taken from bottom path of patch above (with points reversed). -->
     <stop path="c  25, 25 -25, 75  0,100" /> <!-- stop-color from patch above. -->
     <stop path="c -25, 25 -75,-25"        stop-color="orange" /> <!-- Last point not needed (closed path). -->
     <!-- Last path (left side) taken from right side of previous path (with points reversed). -->
   </meshPatch>
   ...
 </meshRow>
 ...
</meshGradient>

*)
procedure TSvgMeshPatchNode.ResolveControlPoints(APath: TValuePUtf8Char);
var
  Cmd: Utf8Char;
  Val: Single;
  CurrPt, EndPt, C1, C2: TFloatPoint;
  EdgeIdx, i, j: Integer;
  u, v, BilinearX, BilinearY: Single;
begin
  APath.Trim;

  EdgeIdx := 0;

  if (APath.Len = 0) then
  begin
    FControlPoints[0, 0] := FloatPoint(0, 0);
    FControlPoints[3, 0] := FloatPoint(100, 0);
    FControlPoints[3, 3] := FloatPoint(100, 100);
    FControlPoints[0, 3] := FloatPoint(0, 100);
  end else
  begin
    CurrPt := FloatPoint(0, 0);
    Cmd := #0;

    while (APath.Len > 0) and (EdgeIdx < 4) do
    begin
      APath.Trim(sListSeparators);
      if APath.Len = 0 then
        Break;

      if APath.Text^ in ['A'..'Z', 'a'..'z'] then
      begin
        Cmd := APath.Text^;
        APath.Skip;
        APath.Trim(sListSeparators);
      end;

      case Cmd of
        'M', 'm':
          begin
            if APath.TryToFloat(Val, True) then
            begin
              CurrPt.X := Val;
              APath.Trim(sListSeparators);
              if APath.TryToFloat(Val, True) then
                CurrPt.Y := Val;
              FControlPoints[0, 0] := CurrPt;
            end;
          end;

        'L', 'l':
          begin
            if APath.TryToFloat(Val, True) then
            begin
              EndPt.X := Val;
              APath.Trim(sListSeparators);
              if APath.TryToFloat(Val, True) then
                EndPt.Y := Val;

              C1 := FloatPoint(CurrPt.X + (EndPt.X - CurrPt.X) / 3.0, CurrPt.Y + (EndPt.Y - CurrPt.Y) / 3.0);
              C2 := FloatPoint(CurrPt.X + 2.0 * (EndPt.X - CurrPt.X) / 3.0, CurrPt.Y + 2.0 * (EndPt.Y - CurrPt.Y) / 3.0);

              case EdgeIdx of
                0: begin FControlPoints[1, 0] := C1; FControlPoints[2, 0] := C2; FControlPoints[3, 0] := EndPt; end;
                1: begin FControlPoints[3, 1] := C1; FControlPoints[3, 2] := C2; FControlPoints[3, 3] := EndPt; end;
                2: begin FControlPoints[2, 3] := C1; FControlPoints[1, 3] := C2; FControlPoints[0, 3] := EndPt; end;
                3: begin FControlPoints[0, 2] := C1; FControlPoints[0, 1] := C2; end;
              end;

              CurrPt := EndPt;
              Inc(EdgeIdx);
            end;
          end;

        'C', 'c':
          begin
            if APath.TryToFloat(Val, True) then
            begin
              C1.X := Val; APath.Trim(sListSeparators);
              if APath.TryToFloat(Val, True) then C1.Y := Val; APath.Trim(sListSeparators);
              if APath.TryToFloat(Val, True) then C2.X := Val; APath.Trim(sListSeparators);
              if APath.TryToFloat(Val, True) then C2.Y := Val; APath.Trim(sListSeparators);
              if APath.TryToFloat(Val, True) then EndPt.X := Val; APath.Trim(sListSeparators);
              if APath.TryToFloat(Val, True) then EndPt.Y := Val;

              case EdgeIdx of
                0: begin FControlPoints[1, 0] := C1; FControlPoints[2, 0] := C2; FControlPoints[3, 0] := EndPt; end;
                1: begin FControlPoints[3, 1] := C1; FControlPoints[3, 2] := C2; FControlPoints[3, 3] := EndPt; end;
                2: begin FControlPoints[2, 3] := C1; FControlPoints[1, 3] := C2; FControlPoints[0, 3] := EndPt; end;
                3: begin FControlPoints[0, 2] := C1; FControlPoints[0, 1] := C2; end;
              end;

              CurrPt := EndPt;
              Inc(EdgeIdx);
            end;
          end;

        'Z', 'z':
          Break;
      else
        APath.Skip;
      end;
    end;
  end;

  // Boundary 1/3 and 2/3 fallback if edge commands were incomplete
  if EdgeIdx = 0 then
  begin
    FControlPoints[1, 0] := FloatPoint(FControlPoints[0, 0].X + (FControlPoints[3, 0].X - FControlPoints[0, 0].X) / 3.0, FControlPoints[0, 0].Y + (FControlPoints[3, 0].Y - FControlPoints[0, 0].Y) / 3.0);
    FControlPoints[2, 0] := FloatPoint(FControlPoints[0, 0].X + 2.0 * (FControlPoints[3, 0].X - FControlPoints[0, 0].X) / 3.0, FControlPoints[0, 0].Y + 2.0 * (FControlPoints[3, 0].Y - FControlPoints[0, 0].Y) / 3.0);
    FControlPoints[1, 3] := FloatPoint(FControlPoints[0, 3].X + (FControlPoints[3, 3].X - FControlPoints[0, 3].X) / 3.0, FControlPoints[0, 3].Y + (FControlPoints[3, 3].Y - FControlPoints[0, 3].Y) / 3.0);
    FControlPoints[2, 3] := FloatPoint(FControlPoints[0, 3].X + 2.0 * (FControlPoints[3, 3].X - FControlPoints[0, 3].X) / 3.0, FControlPoints[0, 3].Y + 2.0 * (FControlPoints[3, 3].Y - FControlPoints[0, 3].Y) / 3.0);
    FControlPoints[0, 1] := FloatPoint(FControlPoints[0, 0].X + (FControlPoints[0, 3].X - FControlPoints[0, 0].X) / 3.0, FControlPoints[0, 0].Y + (FControlPoints[0, 3].Y - FControlPoints[0, 0].Y) / 3.0);
    FControlPoints[0, 2] := FloatPoint(FControlPoints[0, 0].X + 2.0 * (FControlPoints[0, 3].X - FControlPoints[0, 0].X) / 3.0, FControlPoints[0, 0].Y + 2.0 * (FControlPoints[0, 3].Y - FControlPoints[0, 0].Y) / 3.0);
    FControlPoints[3, 1] := FloatPoint(FControlPoints[3, 0].X + (FControlPoints[3, 3].X - FControlPoints[3, 0].X) / 3.0, FControlPoints[3, 0].Y + (FControlPoints[3, 3].Y - FControlPoints[3, 0].Y) / 3.0);
    FControlPoints[3, 2] := FloatPoint(FControlPoints[3, 0].X + 2.0 * (FControlPoints[3, 3].X - FControlPoints[3, 0].X) / 3.0, FControlPoints[3, 0].Y + 2.0 * (FControlPoints[3, 3].Y - FControlPoints[3, 0].Y) / 3.0);
  end;

  // Interior Coons patch bilinear blending calculation
  for i := 1 to 2 do
  begin
    u := i / 3.0;
    for j := 1 to 2 do
    begin
      v := j / 3.0;
      BilinearX := (1.0 - u) * (1.0 - v) * FControlPoints[0, 0].X + u * (1.0 - v) * FControlPoints[3, 0].X + u * v * FControlPoints[3, 3].X + (1.0 - u) * v * FControlPoints[0, 3].X;
      BilinearY := (1.0 - u) * (1.0 - v) * FControlPoints[0, 0].Y + u * (1.0 - v) * FControlPoints[3, 0].Y + u * v * FControlPoints[3, 3].Y + (1.0 - u) * v * FControlPoints[0, 3].Y;

      FControlPoints[i, j].X := (1.0 - u) * FControlPoints[0, j].X + u * FControlPoints[3, j].X + (1.0 - v) * FControlPoints[i, 0].X + v * FControlPoints[i, 3].X - BilinearX;
      FControlPoints[i, j].Y := (1.0 - u) * FControlPoints[0, j].Y + u * FControlPoints[3, j].Y + (1.0 - v) * FControlPoints[i, 0].Y + v * FControlPoints[i, 3].Y - BilinearY;
    end;
  end;
end;

function TSvgMeshPatchNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

function TSvgMeshPatchNode.GetCornerColor(Index: integer): TSvgColor;
begin
  if (Index >= 0) and (Index <= High(FCornerColors)) then
    Result := FCornerColors[Index]
  else
    Result := TSvgColor.None;
end;

function TSvgMeshPatchNode.GetCornerOpacity(Index: integer): Single;
begin
  if (Index >= 0) and (Index <= High(FCornerOpacities)) then
    Result := FCornerOpacities[Index]
  else
    Result := 1.0;
end;

function TSvgMeshPatchNode.GetElementTag: UTF8String;
begin
  Result := 'meshpatch';
end;

function TSvgMeshPatchNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
//  if FPathStr <> '' then
//    Result := Result + Format(' (path="%s")', [FPathStr]);
end;

function TSvgMeshPatchNode.Clone(AParent: TSvgNode): TSvgNode;
var
  patchRes: TSvgMeshPatchNode;
  i, j: Integer;
begin
  patchRes := TSvgMeshPatchNode(inherited Clone(AParent));

  patchRes.FStopCount := FStopCount;
  for i := 0 to FStopCount - 1 do
  begin
    patchRes.FStops[i].Color := FStops[i].Color;
    patchRes.FStops[i].Opacity := FStops[i].Opacity;
    patchRes.FStops[i].Commands.Assign(FStops[i].Commands);
  end;

  for i := 0 to 3 do
  begin
    patchRes.FCornerColors[i] := FCornerColors[i];
    patchRes.FCornerOpacities[i] := FCornerOpacities[i];
  end;

  for i := 0 to 3 do
    for j := 0 to 3 do
      patchRes.FControlPoints[i, j] := FControlPoints[i, j];
  Result := patchRes;
end;

procedure TSvgMeshPatchNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrPath, attrD:
      begin
        ResolveControlPoints(AValue);
      end;
  else
    inherited ParseAttribute(AKeyword, AValue);
  end;
end;

procedure ProcessPathCommandsForMeshEdge(Commands: TSvgPathCommands; var CurrentPt: TFloatPoint;
  out C1, C2, EndPt: TFloatPoint; DefaultDx, DefaultDy: Single; const ExpectedEndPt: PFloatPoint = nil);
var
  i: Integer;
  Cmd: TSvgPathCommand;
  HasEdge: Boolean;
  BasePt: TFloatPoint;
begin
  BasePt := CurrentPt;
  C1 := BasePt;
  C2 := BasePt;
  EndPt := BasePt;
  HasEdge := False;

  if (Commands <> nil) and (Commands.Count > 0) then
  begin
    for i := 0 to Commands.Count - 1 do
    begin
      Cmd := Commands.Commands[i];
      case Cmd.Kind of
        pckMoveTo:
          begin
            if Cmd.IsRelative then
              CurrentPt := FloatPoint(BasePt.X + Cmd.MoveTo.P.X, BasePt.Y + Cmd.MoveTo.P.Y)
            else
              CurrentPt := Cmd.MoveTo.P;
            BasePt := CurrentPt;
          end;

        pckLineTo:
          begin
            if Cmd.IsRelative then
              EndPt := FloatPoint(BasePt.X + Cmd.LineTo.P.X, BasePt.Y + Cmd.LineTo.P.Y)
            else
              EndPt := Cmd.LineTo.P;
            C1 := FloatPoint(CurrentPt.X + (EndPt.X - CurrentPt.X) / 3.0, CurrentPt.Y + (EndPt.Y - CurrentPt.Y) / 3.0);
            C2 := FloatPoint(CurrentPt.X + 2.0 * (EndPt.X - CurrentPt.X) / 3.0, CurrentPt.Y + 2.0 * (EndPt.Y - CurrentPt.Y) / 3.0);
            HasEdge := True;
            Break;
          end;

        pckCurveTo:
          begin
            if Cmd.IsRelative then
            begin
              C1 := FloatPoint(BasePt.X + Cmd.CurveTo.C1.X, BasePt.Y + Cmd.CurveTo.C1.Y);
              C2 := FloatPoint(BasePt.X + Cmd.CurveTo.C2.X, BasePt.Y + Cmd.CurveTo.C2.Y);
              if (Cmd.ParamPairCount = 2) and (ExpectedEndPt <> nil) then
                EndPt := ExpectedEndPt^
              else
                EndPt := FloatPoint(BasePt.X + Cmd.CurveTo.P.X, BasePt.Y + Cmd.CurveTo.P.Y);
            end else
            begin
              C1 := Cmd.CurveTo.C1;
              C2 := Cmd.CurveTo.C2;
              if (Cmd.ParamPairCount = 2) and (ExpectedEndPt <> nil) then
                EndPt := ExpectedEndPt^
              else
                EndPt := Cmd.CurveTo.P;
            end;
            HasEdge := True;
            Break;
          end;

        pckConicTo:
          begin
            if Cmd.IsRelative then
            begin
              C1 := FloatPoint(BasePt.X + Cmd.ConicTo.P1.X, BasePt.Y + Cmd.ConicTo.P1.Y);
              C2 := FloatPoint(BasePt.X + Cmd.ConicTo.P.X, BasePt.Y + Cmd.ConicTo.P.Y);
              EndPt := FloatPoint(BasePt.X + Cmd.ConicTo.P.X, BasePt.Y + Cmd.ConicTo.P.Y);
            end else
            begin
              C1 := Cmd.ConicTo.P1;
              C2 := Cmd.ConicTo.P;
              EndPt := Cmd.ConicTo.P;
            end;
            HasEdge := True;
            Break;
          end;

        pckEllipticalArc:
          begin
            if Cmd.IsRelative then
              EndPt := FloatPoint(BasePt.X + Cmd.Arc.EndPoint.X, BasePt.Y + Cmd.Arc.EndPoint.Y)
            else
              EndPt := Cmd.Arc.EndPoint;
            C1 := FloatPoint(CurrentPt.X + (EndPt.X - CurrentPt.X) / 3.0, CurrentPt.Y + (EndPt.Y - CurrentPt.Y) / 3.0);
            C2 := FloatPoint(CurrentPt.X + 2.0 * (EndPt.X - CurrentPt.X) / 3.0, CurrentPt.Y + 2.0 * (EndPt.Y - CurrentPt.Y) / 3.0);
            HasEdge := True;
            Break;
          end;
      end;
    end;
  end;

  if not HasEdge then
  begin
    EndPt := FloatPoint(CurrentPt.X + DefaultDx, CurrentPt.Y + DefaultDy);
    C1 := FloatPoint(CurrentPt.X + DefaultDx / 3.0, CurrentPt.Y + DefaultDy / 3.0);
    C2 := FloatPoint(CurrentPt.X + 2.0 * DefaultDx / 3.0, CurrentPt.Y + 2.0 * DefaultDy / 3.0);
  end;
end;

procedure TSvgMeshGradientNode.ResolveNode;
begin
  inherited ResolveNode;
  ResolveMesh;
end;

procedure TSvgMeshGradientNode.ResolveMesh;
type
  TSvgMeshVertex = record
    Pt: TFloatPoint;
    Color: TSvgColor;
    Opacity: Single;
  end;
var
  RowIdx, PatchIdx, e, i, j: Integer;
  PatchNode, NeighborPatch: TSvgMeshPatchNode;
  RowList: TList<TSvgMeshRowNode>;
  Patches: array of array of TSvgMeshPatchNode;
  Grid: array of array of TSvgMeshVertex;
  RowCount, ColCount, RowI, ColI: Integer;
  MeshCursor, StartPt, C1, C2, EndPt: TFloatPoint;
  u, v, BilinearX, BilinearY: Single;
  DefaultDxs: array[0..3] of Single;
  DefaultDys: array[0..3] of Single;
begin
  RowList := TList<TSvgMeshRowNode>.Create;
  try
    for RowIdx := 0 to Children.Count - 1 do
      if Children[RowIdx] is TSvgMeshRowNode then
        RowList.Add(TSvgMeshRowNode(Children[RowIdx]));

    RowCount := RowList.Count;
    if (RowCount = 0) then
      exit;

    ColCount := 0;
    for PatchIdx := 0 to RowList[0].Children.Count - 1 do
      if RowList[0].Children[PatchIdx] is TSvgMeshPatchNode then
        Inc(ColCount);

    if (ColCount = 0) then
      exit;

    SetLength(Patches, RowCount, ColCount);
    for RowI := 0 to RowCount - 1 do
    begin
      ColI := 0;
      for PatchIdx := 0 to RowList[RowI].Children.Count - 1 do
        if RowList[RowI].Children[PatchIdx] is TSvgMeshPatchNode then
        begin
          if (ColI < ColCount) then
          begin
            Patches[RowI, ColI] := TSvgMeshPatchNode(RowList[RowI].Children[PatchIdx]);
            Inc(ColI);
          end;
        end;
    end;

    DefaultDxs[0] :=  100.0; DefaultDys[0] :=    0.0;
    DefaultDxs[1] :=    0.0; DefaultDys[1] :=  100.0;
    DefaultDxs[2] := -100.0; DefaultDys[2] :=    0.0;
    DefaultDxs[3] :=    0.0; DefaultDys[3] := -100.0;

    SetLength(Grid, RowCount + 1, ColCount + 1);
    for RowI := 0 to RowCount do
      for ColI := 0 to ColCount do
      begin
        Grid[RowI, ColI].Color := TSvgColor.Create(clBlack32);
        Grid[RowI, ColI].Opacity := 1.0;
      end;

    MeshCursor := FloatPoint(FX.ToPixels, FY.ToPixels);
    Grid[0, 0].Pt := MeshCursor;

    for RowI := 0 to RowCount - 1 do
    begin
      if (RowI > 0) and (Patches[RowI - 1, 0] <> nil) then
        MeshCursor := Patches[RowI - 1, 0].FControlPoints[0, 3];

      for ColI := 0 to ColCount - 1 do
      begin
        PatchNode := Patches[RowI, ColI];
        if (PatchNode = nil) then
          continue;

        // Check if any stop path contains cubic curve commands
        e := 0;
        while (FMeshType <> smtBicubic) and (e < PatchNode.FStopCount) do
        begin
          if (PatchNode.StopPathCommands[e] <> nil) and (PatchNode.StopPathCommands[e].Count > 0) then
            for i := 0 to PatchNode.StopPathCommands[e].Count - 1 do
              if (PatchNode.StopPathCommands[e].Commands[i].Kind = pckCurveTo) then
              begin
                FMeshType := smtBicubic;
                Break;
              end;

          Inc(e);
        end;

        // SVG 2 / Inkscape 2D Mesh Grid Vertex Resolution
        // --- Edge 0 (Top) ---
        if (RowI > 0) then
        begin
          NeighborPatch := Patches[RowI - 1, ColI];
          if (NeighborPatch <> nil) then
          begin
            PatchNode.FControlPoints[0, 0] := NeighborPatch.FControlPoints[0, 3];
            PatchNode.FControlPoints[1, 0] := NeighborPatch.FControlPoints[1, 3];
            PatchNode.FControlPoints[2, 0] := NeighborPatch.FControlPoints[2, 3];
            PatchNode.FControlPoints[3, 0] := NeighborPatch.FControlPoints[3, 3];
          end;
        end else
        begin
          StartPt := MeshCursor;
          ProcessPathCommandsForMeshEdge(PatchNode.StopPathCommands[0], StartPt, C1, C2, EndPt, DefaultDxs[0], DefaultDys[0]);
          PatchNode.FControlPoints[0, 0] := StartPt;
          PatchNode.FControlPoints[1, 0] := C1;
          PatchNode.FControlPoints[2, 0] := C2;
          PatchNode.FControlPoints[3, 0] := EndPt;
          MeshCursor := EndPt;

          Grid[0, ColI].Pt := StartPt;
          Grid[0, ColI + 1].Pt := EndPt;

          if (PatchNode.FStopCount > 0) and PatchNode.FStops[0].Color.IsSet then
          begin
            if (ColI = 0) then
            begin
              Grid[0, 0].Color := PatchNode.FStops[0].Color;
              Grid[0, 0].Opacity := PatchNode.FStops[0].Opacity;
            end;
          end;
        end;

        // --- Edge 1 (Right) ---
        StartPt := PatchNode.FControlPoints[3, 0];
        if (RowI = 0) then
          e := 1
        else
          e := 0;
        ProcessPathCommandsForMeshEdge(PatchNode.StopPathCommands[e], StartPt, C1, C2, EndPt, DefaultDxs[1], DefaultDys[1]);
        PatchNode.FControlPoints[3, 1] := C1;
        PatchNode.FControlPoints[3, 2] := C2;
        PatchNode.FControlPoints[3, 3] := EndPt;

        Grid[RowI + 1, ColI + 1].Pt := EndPt;

        if (RowI = 0) and (ColI = 0) then
        begin
          if (e < PatchNode.FStopCount) and PatchNode.FStops[e].Color.IsSet then
          begin
            Grid[0, 1].Color := PatchNode.FStops[e].Color;
            Grid[0, 1].Opacity := PatchNode.FStops[e].Opacity;
          end else
            Grid[0, 1].Color := Grid[0, 0].Color;
        end else
        begin
          if (e < PatchNode.FStopCount) and PatchNode.FStops[e].Color.IsSet then
          begin
            Grid[RowI, ColI + 1].Color := PatchNode.FStops[e].Color;
            Grid[RowI, ColI + 1].Opacity := PatchNode.FStops[e].Opacity;
          end;
        end;

        // --- Edge 2 (Bottom) ---
        StartPt := PatchNode.FControlPoints[3, 3];
        if (RowI = 0) then
          e := 2
        else
          e := 1;
        if (ColI > 0) and (Patches[RowI, ColI - 1] <> nil) then
          ProcessPathCommandsForMeshEdge(PatchNode.StopPathCommands[e], StartPt, C1, C2, EndPt, DefaultDxs[2], DefaultDys[2], @Patches[RowI, ColI - 1].FControlPoints[3, 3])
        else
          ProcessPathCommandsForMeshEdge(PatchNode.StopPathCommands[e], StartPt, C1, C2, EndPt, DefaultDxs[2], DefaultDys[2]);
        PatchNode.FControlPoints[2, 3] := C1;
        PatchNode.FControlPoints[1, 3] := C2;
        PatchNode.FControlPoints[0, 3] := EndPt;

        Grid[RowI + 1, ColI].Pt := EndPt;

        if (RowI = 0) and (ColI = 0) then
        begin
          if (e < PatchNode.FStopCount) and PatchNode.FStops[e].Color.IsSet then
          begin
            Grid[1, 1].Color := PatchNode.FStops[e].Color;
            Grid[1, 1].Opacity := PatchNode.FStops[e].Opacity;
          end else
            Grid[1, 1].Color := Grid[0, 1].Color;
        end else
        begin
          if (e < PatchNode.FStopCount) and PatchNode.FStops[e].Color.IsSet then
          begin
            Grid[RowI + 1, ColI + 1].Color := PatchNode.FStops[e].Color;
            Grid[RowI + 1, ColI + 1].Opacity := PatchNode.FStops[e].Opacity;
          end else
            Grid[RowI + 1, ColI + 1].Color := Grid[RowI, ColI + 1].Color;
        end;

        // --- Edge 3 (Left) ---
        if (ColI > 0) then
        begin
          NeighborPatch := Patches[RowI, ColI - 1];
          if (NeighborPatch <> nil) then
          begin
            PatchNode.FControlPoints[0, 0] := NeighborPatch.FControlPoints[3, 0];
            PatchNode.FControlPoints[0, 1] := NeighborPatch.FControlPoints[3, 1];
            PatchNode.FControlPoints[0, 2] := NeighborPatch.FControlPoints[3, 2];
            PatchNode.FControlPoints[0, 3] := NeighborPatch.FControlPoints[3, 3];
          end;
        end else
        begin
          StartPt := PatchNode.FControlPoints[0, 3];
          if (RowI = 0) then
            e := 3
          else
            e := 2;
          ProcessPathCommandsForMeshEdge(PatchNode.StopPathCommands[e], StartPt, C1, C2, EndPt, DefaultDxs[3], DefaultDys[3], @PatchNode.FControlPoints[0, 0]);
          PatchNode.FControlPoints[0, 2] := C1;
          PatchNode.FControlPoints[0, 1] := C2;
          PatchNode.FControlPoints[0, 0] := EndPt;

          if (RowI = 0) and (ColI = 0) then
          begin
            if (e < PatchNode.FStopCount) and PatchNode.FStops[e].Color.IsSet then
            begin
              Grid[1, 0].Color := PatchNode.FStops[e].Color;
              Grid[1, 0].Opacity := PatchNode.FStops[e].Opacity;
            end else
              Grid[1, 0].Color := Grid[1, 1].Color;
          end else
          begin
            if (e < PatchNode.FStopCount) and PatchNode.FStops[e].Color.IsSet then
            begin
              Grid[RowI + 1, 0].Color := PatchNode.FStops[e].Color;
              Grid[RowI + 1, 0].Opacity := PatchNode.FStops[e].Opacity;
            end else
              Grid[RowI + 1, 0].Color := Grid[RowI, 0].Color;
          end;
        end;

        // Map resolved 2D grid vertices to patch 4 corners
        PatchNode.CornerColors[0] := Grid[RowI, ColI].Color;
        PatchNode.CornerOpacities[0] := Grid[RowI, ColI].Opacity;
        PatchNode.CornerColors[1] := Grid[RowI, ColI + 1].Color;
        PatchNode.CornerOpacities[1] := Grid[RowI, ColI + 1].Opacity;
        PatchNode.CornerColors[2] := Grid[RowI + 1, ColI + 1].Color;
        PatchNode.CornerOpacities[2] := Grid[RowI + 1, ColI + 1].Opacity;
        PatchNode.CornerColors[3] := Grid[RowI + 1, ColI].Color;
        PatchNode.CornerOpacities[3] := Grid[RowI + 1, ColI].Opacity;

        // --- Coons interior control points calculation ---
        for i := 1 to 2 do
        begin
          u := i / 3.0;
          for j := 1 to 2 do
          begin
            v := j / 3.0;
            BilinearX := (1.0 - u) * (1.0 - v) * PatchNode.FControlPoints[0, 0].X +
                        u * (1.0 - v) * PatchNode.FControlPoints[3, 0].X +
                        u * v * PatchNode.FControlPoints[3, 3].X +
                        (1.0 - u) * v * PatchNode.FControlPoints[0, 3].X;
            BilinearY := (1.0 - u) * (1.0 - v) * PatchNode.FControlPoints[0, 0].Y +
                        u * (1.0 - v) * PatchNode.FControlPoints[3, 0].Y +
                        u * v * PatchNode.FControlPoints[3, 3].Y +
                        (1.0 - u) * v * PatchNode.FControlPoints[0, 3].Y;

            PatchNode.FControlPoints[i, j].X := (1.0 - u) * PatchNode.FControlPoints[0, j].X +
                                               u * PatchNode.FControlPoints[3, j].X +
                                               (1.0 - v) * PatchNode.FControlPoints[i, 0].X +
                                               v * PatchNode.FControlPoints[i, 3].X - BilinearX;
            PatchNode.FControlPoints[i, j].Y := (1.0 - u) * PatchNode.FControlPoints[0, j].Y +
                                               u * PatchNode.FControlPoints[3, j].Y +
                                               (1.0 - v) * PatchNode.FControlPoints[i, 0].Y +
                                               v * PatchNode.FControlPoints[i, 3].Y - BilinearY;
          end;
        end;
      end;
    end;
  finally
    RowList.Free;
  end;
end;

function TSvgMeshPatchNode.GetStopPathCommands(Index: Integer): TSvgPathCommands;
begin
  if (Index >= 0) and (Index < FStopCount) then
    Result := FStops[Index].Commands
  else
    Result := nil;
end;

procedure TSvgMeshPatchNode.AddStop(AColor: TSvgColor; AOpacity: Single);
const
  Path: TValuePUtf8Char = (Text: nil; Len: 0);
begin
  AddStop(AColor, AOpacity, Path);
end;

procedure TSvgMeshPatchNode.AddStop(AColor: TSvgColor; AOpacity: Single; const APath: TValuePUtf8Char);
begin
  if (FStopCount > High(FStops)) then
    exit;

  FStops[FStopCount].Color := AColor;
  FStops[FStopCount].Opacity := EnsureRange(AOpacity, 0.0, 1.0);
  FStops[FStopCount].Commands.Clear;
  if (APath.Len <> 0) then
    ParseSvgPathData(APath, FStops[FStopCount].Commands);
  Inc(FStopCount);
end;

procedure TSvgMeshPatchNode.SetCornerColor(AIndex: Integer; AColor: TSvgColor);
begin
  if (AIndex < 0) or (AIndex > High(FCornerColors)) then
    exit;
  FCornerColors[AIndex] := AColor;
end;

procedure TSvgMeshPatchNode.SetCornerOpacity(AIndex: integer; const Value: Single);
begin
  if (AIndex < 0) or (AIndex > High(FCornerOpacities)) then
    exit;
  FCornerOpacities[AIndex] := EnsureRange(Value, 0.0, 1.0);
end;


//------------------------------------------------------------------------------
//
//      TSvgMeshRowNode
//
//------------------------------------------------------------------------------
constructor TSvgMeshRowNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
end;

function TSvgMeshRowNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

function TSvgMeshRowNode.GetElementTag: UTF8String;
begin
  Result := 'meshrow';
end;


//------------------------------------------------------------------------------
//
//      TSvgMeshGradientNode
//
//------------------------------------------------------------------------------
constructor TSvgMeshGradientNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FMeshType := smtBilinear;
  // TODO : Gradients support chained template inheritance via 'href'. Defaults should only be applied to anything unset after 'href' chain has been applied.
  FX := TSvgLength.Create(0.0, suPx);
  FY := TSvgLength.Create(0.0, suPx);
  FGradientUnits := guUserSpaceOnUse; // Default for SVG 2 meshGradient
end;

function TSvgMeshGradientNode.Clone(AParent: TSvgNode): TSvgNode;
var
  meshRes: TSvgMeshGradientNode;
begin
  meshRes := TSvgMeshGradientNode(inherited Clone(AParent));
  meshRes.FMeshType := FMeshType;
  meshRes.FX := FX;
  meshRes.FY := FY;
  Result := meshRes;
end;

function TSvgMeshGradientNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (type=%s, x=%s, y=%s)',
    [SvgMeshTypeToString(FMeshType), SvgLengthToString(FX), SvgLengthToString(FY)]);
end;

function TSvgMeshGradientNode.CanFill: boolean;
begin
  Result := True;
end;

procedure TSvgMeshGradientNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrType:
      FMeshType := ParseSvgMeshType(AValue);

    attrX:
      FX := TSvgLength.Parse(AValue);

    attrY:
      FY := TSvgLength.Parse(AValue);
  else
    inherited ParseAttribute(AKeyword, AValue);
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgClipPathNode
//
//------------------------------------------------------------------------------
function TSvgClipPathNode.GetElementTag: UTF8String;
begin
  Result := 'clippath';
end;

function TSvgClipPathNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

constructor TSvgClipPathNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FClipPathUnits := guUserSpaceOnUse;
end;

function TSvgClipPathNode.Clone(AParent: TSvgNode): TSvgNode;
var
  clipRes: TSvgClipPathNode;
begin
  clipRes := TSvgClipPathNode(inherited Clone(AParent));
  clipRes.FClipPathUnits := FClipPathUnits;
  Result := clipRes;
end;

function TSvgClipPathNode.DumpNode(Indent: Integer): string;
var
  unitsStr: string;
begin
  Result := inherited DumpNode(Indent);
  case FClipPathUnits of
    guObjectBoundingBox: unitsStr := 'guObjectBoundingBox';
  else
    unitsStr := 'guUserSpaceOnUse';
  end;
  Result := Result + Format(' (clipPathUnits=%s)', [unitsStr]);
end;

procedure TSvgClipPathNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrClipPathUnits:
      begin
        if AValue.CompareText('objectboundingbox') then
          FClipPathUnits := guObjectBoundingBox
        else
          FClipPathUnits := guUserSpaceOnUse;
      end;
  else
    inherited;
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgMaskNode
//
//------------------------------------------------------------------------------
function TSvgMaskNode.GetElementTag: UTF8String;
begin
  Result := 'mask';
end;

function TSvgMaskNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

constructor TSvgMaskNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FX := TSvgLength.Create(-10.0, suPercent);
  FY := TSvgLength.Create(-10.0, suPercent);
  FWidth := TSvgLength.Create(120.0, suPercent);
  FHeight := TSvgLength.Create(120.0, suPercent);
  FMaskUnits := guObjectBoundingBox;
  FMaskContentUnits := guUserSpaceOnUse;
  FMaskType := mtLuminance;
end;

function TSvgMaskNode.Clone(AParent: TSvgNode): TSvgNode;
var
  maskRes: TSvgMaskNode;
begin
  maskRes := TSvgMaskNode(inherited Clone(AParent));
  maskRes.FX := FX;
  maskRes.FY := FY;
  maskRes.FWidth := FWidth;
  maskRes.FHeight := FHeight;
  maskRes.FMaskUnits := FMaskUnits;
  maskRes.FMaskContentUnits := FMaskContentUnits;
  maskRes.FMaskType := FMaskType;
  maskRes.FSpecified := FSpecified;
  Result := maskRes;
end;

function TSvgMaskNode.DumpNode(Indent: Integer): string;
var
  maskUnitsStr, contentUnitsStr: string;
begin
  Result := inherited DumpNode(Indent);
  case FMaskUnits of
    guUserSpaceOnUse: maskUnitsStr := 'guUserSpaceOnUse';
  else
    maskUnitsStr := 'guObjectBoundingBox';
  end;
  case FMaskContentUnits of
    guObjectBoundingBox: contentUnitsStr := 'guObjectBoundingBox';
  else
    contentUnitsStr := 'guUserSpaceOnUse';
  end;
  Result := Result + Format(' (x=%s, y=%s, width=%s, height=%s, maskUnits=%s, maskContentUnits=%s)',
    [SvgLengthToString(FX), SvgLengthToString(FY), SvgLengthToString(FWidth), SvgLengthToString(FHeight), maskUnitsStr, contentUnitsStr]);
  if (FMaskType = mtAlpha) then
    Result := Result + ' (mask-type=alpha)';
end;

procedure TSvgMaskNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
var
  Val: TValuePUtf8Char;
begin
  case AKeyword of
    attrTransform:
      // Per SVG 1.1 §14.4 and CSS Transforms 1 §2, <mask> is not transformable.
      ;

    attrX:
      begin
        FX := TSvgLength.Parse(AValue);
        Include(FSpecified, mpX);
      end;

    attrY:
      begin
        FY := TSvgLength.Parse(AValue);
        Include(FSpecified, mpY);
      end;

    attrWidth:
      begin
        FWidth := TSvgLength.Parse(AValue);
        Include(FSpecified, mpWidth);
      end;

    attrHeight:
      begin
        FHeight := TSvgLength.Parse(AValue);
        Include(FSpecified, mpHeight);
      end;

    attrMaskUnits:
      begin
        if AValue.CompareText('userspaceonuse') then
          FMaskUnits := guUserSpaceOnUse
        else
          FMaskUnits := guObjectBoundingBox;
      end;

    attrMaskContentUnits:
      begin
        if AValue.CompareText('objectboundingbox') then
          FMaskContentUnits := guObjectBoundingBox
        else
          FMaskContentUnits := guUserSpaceOnUse;
      end;

    attrMaskType:
      begin
        Val := AValue;
        Val.Trim;
        if Val.CompareText('alpha') then
          FMaskType := mtAlpha
        else
        if Val.CompareText('luminance') then
          FMaskType := mtLuminance;
      end;
  else
    inherited;
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgPatternNode
//
//------------------------------------------------------------------------------
function TSvgPatternNode.GetElementTag: UTF8String;
begin
  Result := 'pattern';
end;

function TSvgPatternNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

constructor TSvgPatternNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FOverflow := ofHidden;
  FX := TSvgLength.Create(0.0, suPx);
  FY := TSvgLength.Create(0.0, suPx);
  FWidth := TSvgLength.Create(0.0, suPx);
  FHeight := TSvgLength.Create(0.0, suPx);
  FPatternUnits := guObjectBoundingBox;
  FPatternContentUnits := guUserSpaceOnUse;
  FPatternTransform := IdentityMatrix;
  FViewBox.IsDefined := False;
  FPreserveAspectRatio := TSvgPreserveAspectRatio.Default;
  FHref := '';
  FSpecified := [];
end;

function TSvgPatternNode.Clone(AParent: TSvgNode): TSvgNode;
var
  patRes: TSvgPatternNode;
begin
  patRes := TSvgPatternNode(inherited Clone(AParent));
  patRes.FX := FX;
  patRes.FY := FY;
  patRes.FWidth := FWidth;
  patRes.FHeight := FHeight;
  patRes.FPatternUnits := FPatternUnits;
  patRes.FPatternContentUnits := FPatternContentUnits;
  patRes.FPatternTransform := FPatternTransform;
  patRes.FViewBox := FViewBox;
  patRes.FPreserveAspectRatio := FPreserveAspectRatio;
  patRes.FHref := FHref;
  patRes.FSpecified := FSpecified;
  Result := patRes;
end;

function TSvgPatternNode.DumpNode(Indent: Integer): string;
var
  patUnitsStr, contentUnitsStr: string;
begin
  Result := inherited DumpNode(Indent);
  case FPatternUnits of
    guUserSpaceOnUse: patUnitsStr := 'guUserSpaceOnUse';
  else
    patUnitsStr := 'guObjectBoundingBox';
  end;
  case FPatternContentUnits of
    guObjectBoundingBox: contentUnitsStr := 'guObjectBoundingBox';
  else
    contentUnitsStr := 'guUserSpaceOnUse';
  end;
  Result := Result + Format(' (x=%s, y=%s, width=%s, height=%s, patternUnits=%s, patternContentUnits=%s)',
    [SvgLengthToString(FX), SvgLengthToString(FY), SvgLengthToString(FWidth), SvgLengthToString(FHeight), patUnitsStr, contentUnitsStr]);
  if FHref <> '' then
    Result := Result + ' (href="' + string(FHref) + '")';
end;

procedure TSvgPatternNode.InheritFrom(ParentPattern: TSvgPatternNode);
var
  i: Integer;
begin
  if ParentPattern = nil then Exit;

  if not (ppX in FSpecified) and (ppX in ParentPattern.FSpecified) then
  begin
    FX := ParentPattern.FX;
    Include(FSpecified, ppX);
  end;
  if not (ppY in FSpecified) and (ppY in ParentPattern.FSpecified) then
  begin
    FY := ParentPattern.FY;
    Include(FSpecified, ppY);
  end;
  if not (ppWidth in FSpecified) then
  begin
    FWidth := ParentPattern.FWidth;
    if ppWidth in ParentPattern.FSpecified then
      Include(FSpecified, ppWidth);
  end;
  if not (ppHeight in FSpecified) then
  begin
    FHeight := ParentPattern.FHeight;
    if ppHeight in ParentPattern.FSpecified then
      Include(FSpecified, ppHeight);
  end;
  if not (ppPatternUnits in FSpecified) and (ppPatternUnits in ParentPattern.FSpecified) then
  begin
    FPatternUnits := ParentPattern.FPatternUnits;
    Include(FSpecified, ppPatternUnits);
  end;
  if not (ppPatternContentUnits in FSpecified) and (ppPatternContentUnits in ParentPattern.FSpecified) then
  begin
    FPatternContentUnits := ParentPattern.FPatternContentUnits;
    Include(FSpecified, ppPatternContentUnits);
  end;
  if not (ppPatternTransform in FSpecified) and (ppPatternTransform in ParentPattern.FSpecified) then
  begin
    FPatternTransform := ParentPattern.FPatternTransform;
    Include(FSpecified, ppPatternTransform);
  end;
  if not (ppViewBox in FSpecified) and (ppViewBox in ParentPattern.FSpecified) then
  begin
    FViewBox := ParentPattern.FViewBox;
    Include(FSpecified, ppViewBox);
  end;
  if not (ppPreserveAspectRatio in FSpecified) and (ppPreserveAspectRatio in ParentPattern.FSpecified) then
  begin
    FPreserveAspectRatio := ParentPattern.FPreserveAspectRatio;
    Include(FSpecified, ppPreserveAspectRatio);
  end;

  if (Children.Count = 0) and (ParentPattern.Children.Count > 0) then
  begin
    for i := 0 to ParentPattern.Children.Count - 1 do
      AddChild(ParentPattern.Children[i].Clone(Self));
  end;
end;

procedure TSvgPatternNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrHref, attrXLinkHref:
      FHref := AValue.ToUtf8;

    attrX:
      begin
        FX := TSvgLength.Parse(AValue);
        Include(FSpecified, ppX);
      end;

    attrY:
      begin
        FY := TSvgLength.Parse(AValue);
        Include(FSpecified, ppY);
      end;

    attrWidth:
      begin
        FWidth := TSvgLength.Parse(AValue);
        Include(FSpecified, ppWidth);
      end;

    attrHeight:
      begin
        FHeight := TSvgLength.Parse(AValue);
        Include(FSpecified, ppHeight);
      end;

    attrPatternUnits:
      begin
        if AValue.CompareText('userspaceonuse') then
          FPatternUnits := guUserSpaceOnUse
        else
          FPatternUnits := guObjectBoundingBox;
        Include(FSpecified, ppPatternUnits);
      end;

    attrPatternContentUnits:
      begin
        if AValue.CompareText('objectboundingbox') then
          FPatternContentUnits := guObjectBoundingBox
        else
          FPatternContentUnits := guUserSpaceOnUse;
        Include(FSpecified, ppPatternContentUnits);
      end;

    attrPatternTransform:
      begin
        FPatternTransform := ParseSvgTransform(AValue);
        Include(FSpecified, ppPatternTransform);
      end;

    attrViewBox:
      begin
        FViewBox := TSvgViewBox.Parse(AValue);
        Include(FSpecified, ppViewBox);
      end;

    attrPreserveAspectRatio:
      begin
        FPreserveAspectRatio := TSvgPreserveAspectRatio.Parse(AValue);
        Include(FSpecified, ppPreserveAspectRatio);
      end;
  else
    inherited;
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgFilterPrimitiveNode
//
//------------------------------------------------------------------------------
function TSvgFilterPrimitiveNode.TNamedResults.FindIndex(Value: TValuePUtf8Char): integer;
var
  L, H, Mid: integer;
  Cmp: integer;
begin
  if (Count = 0) then
    Exit(-1);

  L := 0;
  H := Count - 1;
  while (L <= H) do
  begin
    Mid := L + (H - L) div 2;
    Cmp := Value.CompareTextOrdinal(List[Mid].Name);
    if (Cmp < 0) then
      H := Mid - 1
    else
    if (Cmp > 0) then
      L := Mid + 1
    else
      Exit(List[Mid].Index);
  end;
  Result := -1;
end;

function TSvgFilterPrimitiveNode.TNamedResults.GetInsertIndex(const Value: UTF8String): integer;
var
  L, H, Mid: integer;
  Cmp: integer;
begin
  L := 0;
  H := Count - 1;
  while (L <= H) do
  begin
    Mid := L + (H - L) div 2;
    Cmp := UTF8Tools.CompareTextOrdinal(Value, List[Mid].Name);
    if (Cmp < 0) then
      H := Mid - 1
    else
      L := Mid + 1;
  end;
  Result := L;
end;

function TSvgFilterPrimitiveNode.TNamedResults.ResolveFilterInput(const AName: UTF8String; ADefault: TSvgFilterInputKind): TSvgFilterInput;
var
  Value: TValuePUtf8Char;
begin
  Value := TValuePUtf8Char.FromString(AName);
  Value.Trim;

  Result.Kind := fikNamedResult;
  Result.Index := -1;

  case Value.Len of
    0:
      Result.Kind := ADefault;

    9:
      if Value.CompareText('fillpaint') then
        Result.Kind := fikFillPaint;

    11:
      if Value.CompareText('strokepaint') then
        Result.Kind := fikStrokePaint
      else
      if Value.CompareText('sourcealpha') then
        Result.Kind := fikSourceAlpha;

    13:
      if Value.CompareText('sourcegraphic') then
        Result.Kind := fikSourceGraphic;

    15:
      if Value.CompareText('backgroundalpha') then
        Result.Kind := fikBackgroundAlpha
      else
      if Value.CompareText('backgroundimage') then
        Result.Kind := fikBackgroundImage;

  end;

  if (Result.Kind = fikNamedResult) then
  begin
    Result.Index := FindIndex(Value);

    if (Result.Index < 0) then
      Result.Kind := ADefault;
  end;
end;

function TSvgFilterPrimitiveNode.GetHasX: Boolean;
begin
  Result := fppX in FSpecified;
end;

function TSvgFilterPrimitiveNode.GetHasY: Boolean;
begin
  Result := fppY in FSpecified;
end;

function TSvgFilterPrimitiveNode.GetHasWidth: Boolean;
begin
  Result := fppWidth in FSpecified;
end;

function TSvgFilterPrimitiveNode.GetHasHeight: Boolean;
begin
  Result := fppHeight in FSpecified;
end;

constructor TSvgFilterPrimitiveNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FX := TSvgLength.Create(0.0, suPercent);
  FY := TSvgLength.Create(0.0, suPercent);
  FWidth := TSvgLength.Create(100.0, suPercent);
  FHeight := TSvgLength.Create(100.0, suPercent);
  FSpecified := [];
end;

function TSvgFilterPrimitiveNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

function TSvgFilterPrimitiveNode.Clone(AParent: TSvgNode): TSvgNode;
var
  primRes: TSvgFilterPrimitiveNode;
begin
  primRes := TSvgFilterPrimitiveNode(inherited Clone(AParent));
  primRes.FIn1 := FIn1;
  primRes.FIn2 := FIn2;
  primRes.FResult := FResult;
  primRes.FResolvedIn1 := FResolvedIn1;
  primRes.FResolvedIn2 := FResolvedIn2;
  primRes.FX := FX;
  primRes.FY := FY;
  primRes.FWidth := FWidth;
  primRes.FHeight := FHeight;
  primRes.FSpecified := FSpecified;
  Result := primRes;
end;

procedure TSvgFilterPrimitiveNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrIn:
      FIn1 := AValue.ToUtf8;

    attrIn2:
      FIn2 := AValue.ToUtf8;

    attrResult:
      FResult := AValue.ToUtf8;

    attrX:
      begin
        FX := TSvgLength.Parse(AValue);
        Include(FSpecified, fppX);
      end;

    attrY:
      begin
        FY := TSvgLength.Parse(AValue);
        Include(FSpecified, fppY);
      end;

    attrWidth:
      begin
        FWidth := TSvgLength.Parse(AValue);
        Include(FSpecified, fppWidth);
      end;

    attrHeight:
      begin
        FHeight := TSvgLength.Parse(AValue);
        Include(FSpecified, fppHeight);
      end;
  else
    inherited;
  end;
end;

procedure TSvgFilterPrimitiveNode.ResolveFilterNode(NamedResults: TNamedResults; ADefault: TSvgFilterInputKind);
begin
  ResolvedIn1 := NamedResults.ResolveFilterInput(In1, ADefault);
  ResolvedIn2 := NamedResults.ResolveFilterInput(In2, ADefault);
end;

function TSvgFilterPrimitiveNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  if (FX.Value <> 0.0) or (FX.UnitType <> suPercent) or
     (FY.Value <> 0.0) or (FY.UnitType <> suPercent) or
     (FWidth.Value <> 100.0) or (FWidth.UnitType <> suPercent) or
     (FHeight.Value <> 100.0) or (FHeight.UnitType <> suPercent) then
    Result := Result + Format(' (x=%s, y=%s, width=%s, height=%s)',
      [SvgLengthToString(FX), SvgLengthToString(FY), SvgLengthToString(FWidth), SvgLengthToString(FHeight)]);
end;

function TSvgFilterPrimitiveNode.GetIsReferenceTarget: boolean;
begin
  Result := (FResult <> ''); // TODO : Replace with boolean flag
end;


//------------------------------------------------------------------------------
//
//      TSvgFeGaussianBlurNode
//
//------------------------------------------------------------------------------
function TSvgFeGaussianBlurNode.Clone(AParent: TSvgNode): TSvgNode;
var
  blurRes: TSvgFeGaussianBlurNode;
begin
  blurRes := TSvgFeGaussianBlurNode(inherited Clone(AParent));
  blurRes.FStdDeviationX := FStdDeviationX;
  blurRes.FStdDeviationY := FStdDeviationY;
  Result := blurRes;
end;

procedure TSvgFeGaussianBlurNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
var
  Value: TValuePUtf8Char;
begin
  case AKeyword of
    attrStdDeviation:
      begin
        Value := AValue;
        Value.Trim(sListSeparators);
        if Value.TryToFloat(FStdDeviationX, True) then
        begin
          Value.Trim(sListSeparators);
          if not Value.TryToFloat(FStdDeviationY, True) then
            FStdDeviationY := FStdDeviationX;
        end;
      end;
  else
    inherited;
  end;
end;

function TSvgFeGaussianBlurNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (stdDeviation=%s %s)',
    [FloatToString(FStdDeviationX), FloatToString(FStdDeviationY)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeColorMatrixNode
//
//------------------------------------------------------------------------------
constructor TSvgFeColorMatrixNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FMatrixType := cmMatrix;
  FValues := nil;
end;

function TSvgFeColorMatrixNode.Clone(AParent: TSvgNode): TSvgNode;
var
  cmRes: TSvgFeColorMatrixNode;
begin
  cmRes := TSvgFeColorMatrixNode(inherited Clone(AParent));
  cmRes.FMatrixType := FMatrixType;
  cmRes.FValues := Copy(FValues, 0, Length(FValues));
  Result := cmRes;
end;

procedure TSvgFeColorMatrixNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
var
  Value, Values: TValuePUtf8Char;
  i: Integer;
begin
  case AKeyword of
    attrType:
      FMatrixType := ParseSvgFeColorMatrixType(AValue);

    attrValues:
      begin
        Values := AValue;
        Values.Trim;
        i := 0;
        while (Values.Len > 0) do
        begin
          Value := Values.Split(sListSeparators, True);

          if (Value.Len = 0) then
            break;

          if (i > High(FValues)) then
            SetLength(FValues, i + 20);

          if (not Value.TryToFloat(FValues[i])) then
            break;
          Inc(i);
        end;
        SetLength(FValues, i);
      end;
  else
    inherited;
  end;
end;

function TSvgFeColorMatrixNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (type=%s)', [FeColorMatrixTypeToString(FMatrixType)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeBlendNode
//
//------------------------------------------------------------------------------
constructor TSvgFeBlendNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FMode := bmNormal;
end;

function TSvgFeBlendNode.Clone(AParent: TSvgNode): TSvgNode;
var
  blendRes: TSvgFeBlendNode;
begin
  blendRes := TSvgFeBlendNode(inherited Clone(AParent));
  blendRes.FMode := FMode;
  Result := blendRes;
end;

procedure TSvgFeBlendNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrMode:
      FMode := ParseSvgBlendMode(AValue);
  else
    inherited;
  end;
end;

function TSvgFeBlendNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (mode=%s)', [SvgBlendModeToString(FMode)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeCompositeNode
//
//------------------------------------------------------------------------------
constructor TSvgFeCompositeNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FOperator := coOver;
  FK1 := 0.0;
  FK2 := 0.0;
  FK3 := 0.0;
  FK4 := 0.0;
end;

function TSvgFeCompositeNode.Clone(AParent: TSvgNode): TSvgNode;
var
  compRes: TSvgFeCompositeNode;
begin
  compRes := TSvgFeCompositeNode(inherited Clone(AParent));
  compRes.FOperator := FOperator;
  compRes.FK1 := FK1;
  compRes.FK2 := FK2;
  compRes.FK3 := FK3;
  compRes.FK4 := FK4;
  Result := compRes;
end;

procedure TSvgFeCompositeNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrOperator:
      FOperator := ParseSvgCompositeOperator(AValue);

    attrK1:
      AValue.TryToFloat(FK1);

    attrK2:
      AValue.TryToFloat(FK2);

    attrK3:
      AValue.TryToFloat(FK3);

    attrK4:
      AValue.TryToFloat(FK4);

  else
    inherited;
  end;
end;

function TSvgFeCompositeNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (operator=%s)', [SvgCompositeOperatorToString(FOperator)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeMergeNodeChild
//
//------------------------------------------------------------------------------
function TSvgFeMergeNodeChild.GetIsRenderable: Boolean;
begin
  Result := False;
end;

function TSvgFeMergeNodeChild.Clone(AParent: TSvgNode): TSvgNode;
var
  childRes: TSvgFeMergeNodeChild;
begin
  childRes := TSvgFeMergeNodeChild(inherited Clone(AParent));
  childRes.FIn1 := FIn1;
  childRes.FResolvedIn1 := FResolvedIn1;
  Result := childRes;
end;

procedure TSvgFeMergeNodeChild.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrIn: FIn1 := AValue.ToUtf8;
  else
    inherited;
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgFeMergeNode
//
//------------------------------------------------------------------------------
procedure TSvgFeMergeNode.ResolveFilterNode(NamedResults: TSvgFilterPrimitiveNode.TNamedResults; ADefault: TSvgFilterInputKind);
var
  i: integer;
begin
  inherited;

  for i := 0 to Children.Count - 1 do
    if Children[i] is TSvgFeMergeNodeChild then
      TSvgFeMergeNodeChild(Children[i]).ResolvedIn1 := NamedResults.ResolveFilterInput(TSvgFeMergeNodeChild(Children[i]).In1, ADefault);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeOffsetNode
//
//------------------------------------------------------------------------------
function TSvgFeOffsetNode.Clone(AParent: TSvgNode): TSvgNode;
var
  offRes: TSvgFeOffsetNode;
begin
  offRes := TSvgFeOffsetNode(inherited Clone(AParent));
  offRes.FDx := FDx;
  offRes.FDy := FDy;
  Result := offRes;
end;

procedure TSvgFeOffsetNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
{$if defined(SVG32_STRICT)}
var
  Value: TValuePUtf8Char;
{$ifend}
begin
  case AKeyword of
    attrDx:
      begin
{$if defined(SVG32_STRICT)}
        Value := AValue;
        if (not Value.TryToFloat(FDx, True)) or (Value.Len > 0) then
          FDx := 0.0;
{$else}
        AValue.TryToFloat(FDx);
{$ifend}
      end;

    attrDy:
      begin
{$if defined(SVG32_STRICT)}
        Value := AValue;
        if (not Value.TryToFloat(FDy, True)) or (Value.Len > 0) then
          FDy := 0.0;
{$else}
        AValue.TryToFloat(FDy);
{$ifend}
      end;
  else
    inherited;
  end;
end;

function TSvgFeOffsetNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (dx=%s, dy=%s)', [FloatToString(FDx), FloatToString(FDy)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeFloodNode
//
//------------------------------------------------------------------------------
constructor TSvgFeFloodNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FFloodColor := TSvgColor.Create(clBlack32);
  FFloodOpacity := 1.0;
end;

function TSvgFeFloodNode.Clone(AParent: TSvgNode): TSvgNode;
var
  floodRes: TSvgFeFloodNode;
begin
  floodRes := TSvgFeFloodNode(inherited Clone(AParent));
  floodRes.FFloodColor := FFloodColor;
  floodRes.FFloodOpacity := FFloodOpacity;
  Result := floodRes;
end;

procedure TSvgFeFloodNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrFloodColor:
      FFloodColor := TSvgColor.Parse(AValue);

    attrFloodOpacity:
      if AValue.TryToPercent(FFloodOpacity) then
        FFloodOpacity := EnsureRange(FFloodOpacity, 0.0, 1.0);

  else
    inherited;
  end;
end;

function TSvgFeFloodNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (flood-color=%s, flood-opacity=%s)',
    [SvgColorToString(FFloodColor), FloatToString(FFloodOpacity)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeFuncNode
//
//------------------------------------------------------------------------------
constructor TSvgFeFuncNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FFuncType := ctIdentity;
  FSlope := 1.0;
  FIntercept := 0.0;
  FAmplitude := 1.0;
  FExponent := 1.0;
  FOffset := 0.0;
  FTableValues := nil;
end;

function TSvgFeFuncNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

function TSvgFeFuncNode.Clone(AParent: TSvgNode): TSvgNode;
var
  funcRes: TSvgFeFuncNode;
begin
  funcRes := TSvgFeFuncNode(inherited Clone(AParent));
  funcRes.FFuncType := FFuncType;
  funcRes.FSlope := FSlope;
  funcRes.FIntercept := FIntercept;
  funcRes.FAmplitude := FAmplitude;
  funcRes.FExponent := FExponent;
  funcRes.FOffset := FOffset;
  funcRes.FTableValues := Copy(FTableValues, 0, Length(FTableValues));
  Result := funcRes;
end;

procedure TSvgFeFuncNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrType:
      FFuncType := ParseSvgComponentTransferType(AValue);

    attrTableValues:
      FTableValues := ParseFloatArray(AValue);

    attrSlope:
      AValue.TryToFloat(FSlope);

    attrIntercept:
      AValue.TryToFloat(FIntercept);

    attrAmplitude:
      AValue.TryToFloat(FAmplitude);

    attrExponent:
      AValue.TryToFloat(FExponent);

    attrOffset:
      AValue.TryToFloat(FOffset);
  else
    inherited;
  end;
end;

function TSvgFeFuncNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (type=%s)', [ComponentTransferTypeToString(FFuncType)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeDropShadowNode
//
//------------------------------------------------------------------------------
constructor TSvgFeDropShadowNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FDx := 2.0;
  FDy := 2.0;
  FStdDeviationX := 2.0;
  FStdDeviationY := 2.0;
  FFloodColor := TSvgColor.Create(clBlack32);
  FFloodOpacity := 1.0;
end;

function TSvgFeDropShadowNode.Clone(AParent: TSvgNode): TSvgNode;
var
  dropRes: TSvgFeDropShadowNode;
begin
  dropRes := TSvgFeDropShadowNode(inherited Clone(AParent));
  dropRes.FDx := FDx;
  dropRes.FDy := FDy;
  dropRes.FStdDeviationX := FStdDeviationX;
  dropRes.FStdDeviationY := FStdDeviationY;
  dropRes.FFloodColor := FFloodColor;
  dropRes.FFloodOpacity := FFloodOpacity;
  Result := dropRes;
end;

procedure TSvgFeDropShadowNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
var
  Value: TValuePUtf8Char;
begin
  case AKeyword of
    attrDx:
      begin
{$if defined(SVG32_STRICT)}
        // The resvg unit tests expects us to discard the value if the value
        // is specified as anything but a pure number.
        // Not that it matters because we will still fail any test that
        // involves blur due to differences in our blur algorithms.
        Value := AValue;
        if (not Value.TryToFloat(FDx, True)) or (Value.Len > 0) then
          FDx := 0.0;
{$else}
        AValue.TryToFloat(FDx);
{$ifend}
      end;

    attrDy:
      begin
{$if defined(SVG32_STRICT)}
        Value := AValue;
        if (not Value.TryToFloat(FDy, True)) or (Value.Len > 0) then
          FDy := 0.0;
{$else}
        AValue.TryToFloat(FDy);
{$ifend}
      end;

    attrStdDeviation:
      begin
        Value := AValue;
        Value.Trim(sListSeparators);
        if Value.TryToFloat(FStdDeviationX, True) then
        begin
          Value.Trim(sListSeparators);
          if not Value.TryToFloat(FStdDeviationY, True) then
            FStdDeviationY := FStdDeviationX;
        end;
      end;

    attrFloodColor:
      FFloodColor := TSvgColor.Parse(AValue);

    attrFloodOpacity:
      if AValue.TryToPercent(FFloodOpacity) then
        FFloodOpacity := EnsureRange(FFloodOpacity, 0.0, 1.0);

  else
    inherited;
  end;
end;

function TSvgFeDropShadowNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (dx=%s, dy=%s, stdDeviation=%s %s, flood-color=%s, flood-opacity=%s)',
    [FloatToString(FDx), FloatToString(FDy), FloatToString(FStdDeviationX), FloatToString(FStdDeviationY),
     SvgColorToString(FFloodColor), FloatToString(FFloodOpacity)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFilterNode
//
//------------------------------------------------------------------------------
function TSvgFilterNode.GetElementTag: UTF8String;
begin
  Result := 'filter';
end;

function TSvgFilterNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

constructor TSvgFilterNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FX := TSvgLength.Create(-10.0, suPercent);
  FY := TSvgLength.Create(-10.0, suPercent);
  FWidth := TSvgLength.Create(120.0, suPercent);
  FHeight := TSvgLength.Create(120.0, suPercent);
  FFilterUnits := guObjectBoundingBox;
  FPrimitiveUnits := guUserSpaceOnUse;
end;

function TSvgFilterNode.Clone(AParent: TSvgNode): TSvgNode;
var
  filterRes: TSvgFilterNode;
begin
  filterRes := TSvgFilterNode(inherited Clone(AParent));
  filterRes.FX := FX;
  filterRes.FY := FY;
  filterRes.FWidth := FWidth;
  filterRes.FHeight := FHeight;
  filterRes.FFilterUnits := FFilterUnits;
  filterRes.FPrimitiveUnits := FPrimitiveUnits;
  Result := filterRes;
end;

procedure TSvgFilterNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrTransform:
      // Per SVG 1.1 §15.3 and CSS Transforms 1 §2, <filter> is not transformable.
      ;

    attrX:
      FX := TSvgLength.Parse(AValue);

    attrY:
      FY := TSvgLength.Parse(AValue);

    attrWidth:
      FWidth := TSvgLength.Parse(AValue);

    attrHeight:
      FHeight := TSvgLength.Parse(AValue);

    attrFilterUnits:
      begin
        if AValue.CompareText('userspaceonuse') then
          FFilterUnits := guUserSpaceOnUse
        else
          FFilterUnits := guObjectBoundingBox;
      end;

    attrPrimitiveUnits:
      begin
        if AValue.CompareText('objectboundingbox') then
          FPrimitiveUnits := guObjectBoundingBox
        else
          FPrimitiveUnits := guUserSpaceOnUse;
      end;
  else
    inherited;
  end;
end;

procedure TSvgFilterNode.ResolveFilterNodeInputs;
var
  NamedResults: TSvgFilterPrimitiveNode.TNamedResults;
  NamedResult: TSvgFilterPrimitiveNode.TNamedResult;
  i: Integer;
  Node: TSvgNode;
  PrimNode: TSvgFilterPrimitiveNode;
  DefaultInputKind: TSvgFilterInputKind;
  Index: integer;
begin
  NamedResults := nil; // Defer creation of the list until we know that we actually need it
  try
    DefaultInputKind := fikSourceGraphic;

    NamedResult.Index := -1; // Flag that insertion isn't pending

    for i := 0 to Children.Count - 1 do
    begin
      Node := Children[i];
      if not (Node is TSvgFilterPrimitiveNode) then
        continue;

      PrimNode := TSvgFilterPrimitiveNode(Node);

      if (NamedResults = nil) then
        NamedResults := TSvgFilterPrimitiveNode.TNamedResults.Create;

      // Do we have a deferred insertion?
      if (NamedResult.Index <> -1) then
      begin
        // Insert ordered
        Index := NamedResults.GetInsertIndex(NamedResult.Name);
        NamedResults.Insert(Index, NamedResult);
      end;

      PrimNode.ResolveFilterNode(NamedResults, DefaultInputKind);

      // Now that we have a "previous result", switch the default to it
      DefaultInputKind := fikPreviousResult;

      if (PrimNode.ResultName <> '') then
      begin
       // There's no point in adding the last entry to the list; Nobody will read it.
       // So we defer it until we need to search the list. The flag that indicates
       // that we have done so is (NamedResult.Index <> -1)
        NamedResult.Name := PrimNode.ResultName;
        NamedResult.Index := NamedResults.Count; // Record unordered index
      end else
        NamedResult.Index := -1;
    end;
  finally
    NamedResults.Free;
  end;
end;

function TSvgFilterNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
end;


//------------------------------------------------------------------------------
//
//      TSvgMarkerNode
//
//------------------------------------------------------------------------------
function TSvgMarkerNode.GetElementTag: UTF8String;
begin
  Result := 'marker';
end;

function TSvgMarkerNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

constructor TSvgMarkerNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FOverflow := ofHidden;
  FRefX := TSvgLength.Create(0.0, suPx);
  FRefY := TSvgLength.Create(0.0, suPx);
  FMarkerWidth := TSvgLength.Create(3.0, suPx);
  FMarkerHeight := TSvgLength.Create(3.0, suPx);
  FMarkerUnits := muStrokeWidth;
  FOrient := moAngle;
  FOrientAngle := 0.0;
  FViewBox.IsDefined := False;
  FPreserveAspectRatio := TSvgPreserveAspectRatio.Default;
end;

function TSvgMarkerNode.Clone(AParent: TSvgNode): TSvgNode;
var
  MarkerRes: TSvgMarkerNode;
begin
  MarkerRes := TSvgMarkerNode(inherited Clone(AParent));
  MarkerRes.FRefX := FRefX;
  MarkerRes.FRefY := FRefY;
  MarkerRes.FMarkerWidth := FMarkerWidth;
  MarkerRes.FMarkerHeight := FMarkerHeight;
  MarkerRes.FMarkerUnits := FMarkerUnits;
  MarkerRes.FOrient := FOrient;
  MarkerRes.FOrientAngle := FOrientAngle;
  MarkerRes.FViewBox := FViewBox;
  MarkerRes.FPreserveAspectRatio := FPreserveAspectRatio;
  Result := MarkerRes;
end;

procedure TSvgMarkerNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrRefX:
      FRefX := TSvgLength.Parse(AValue);

    attrRefY:
      FRefY := TSvgLength.Parse(AValue);

    attrMarkerWidth:
      FMarkerWidth := TSvgLength.Parse(AValue);

    attrMarkerHeight:
      FMarkerHeight := TSvgLength.Parse(AValue);

    attrMarkerUnits:
      begin
        if AValue.CompareText('userspaceonuse') then
          FMarkerUnits := muUserSpaceOnUse
        else
          FMarkerUnits := muStrokeWidth;
      end;

    attrOrient:
      begin
        if AValue.CompareText('auto') then
          FOrient := moAuto
        else
        if AValue.CompareText('auto-start-reverse') then
          FOrient := moAutoStartReverse
        else
        begin
          FOrient := moAngle;
          AValue.TryToFloat(FOrientAngle);
        end;
      end;

    attrViewBox:
      FViewBox := TSvgViewBox.Parse(AValue);

    attrPreserveAspectRatio:
      FPreserveAspectRatio := TSvgPreserveAspectRatio.Parse(AValue);

  else
    inherited;
  end;
end;


//------------------------------------------------------------------------------
//
//      TValuePUtf8CharComparer
//
//------------------------------------------------------------------------------
// Custom comparer for TSvgNodeDictionary.
// Case sensitive!
//------------------------------------------------------------------------------
type
  TValuePUtf8CharComparer = class(TCustomComparer<TValuePUtf8Char>)
  private class var
    FOrdinal: TValuePUtf8CharComparer;
  private
    class destructor Destroy;
  public
    class function Ordinal: TValuePUtf8CharComparer;

{$ifndef FPC}
    function Compare(const Left, Right: TValuePUtf8Char): integer; override;
    function Equals(const Left, Right: TValuePUtf8Char): Boolean; reintroduce; overload; override;
    function GetHashCode(const Value: TValuePUtf8Char): Integer; reintroduce; overload; override;
{$else PatheticCompiler}
    function Compare(constref Left, Right: TValuePUtf8Char): LongInt; override;
    function Equals(constref Left, Right: TValuePUtf8Char): Boolean; reintroduce; overload; override;
    function GetHashCode(constref Value: TValuePUtf8Char): UInt32; reintroduce; overload; override;
{$endif}
  end;

class destructor TValuePUtf8CharComparer.Destroy;
begin
  FreeAndNil(FOrdinal);
end;

class function TValuePUtf8CharComparer.Ordinal: TValuePUtf8CharComparer;
begin
  if (FOrdinal = nil) then
    FOrdinal := TValuePUtf8CharComparer.Create;
  Result := FOrdinal;
end;

{$ifndef FPC}
function TValuePUtf8CharComparer.Compare(const Left, Right: TValuePUtf8Char): integer;
{$else PatheticCompiler}
function TValuePUtf8CharComparer.Compare(constref Left, Right: TValuePUtf8Char): LongInt;
{$endif}
begin
  Result := Left.CompareOrdinal(Right);
end;

{$ifndef FPC}
function TValuePUtf8CharComparer.Equals(const Left, Right: TValuePUtf8Char): Boolean;
{$else PatheticCompiler}
function TValuePUtf8CharComparer.Equals(constref Left, Right: TValuePUtf8Char): Boolean;
{$endif}
begin
  Result := (Left.Len = Right.Len) and CompareMem(Left.Text, Right.Text, Left.Len);
end;

{$ifndef FPC}
function TValuePUtf8CharComparer.GetHashCode(const Value: TValuePUtf8Char): Integer;
{$else PatheticCompiler}
function TValuePUtf8CharComparer.GetHashCode(constref Value: TValuePUtf8Char): UInt32;
{$endif}
var
  Hash: Cardinal;
  i: Integer;
  c: Byte;
begin
  Hash := 2166136261;
  for i := 0 to Value.Len - 1 do
  begin
    c := Byte(Value.Text[i]);
    Hash := (Hash xor c) * 16777619;
  end;
{$ifndef FPC}
  Result := Integer(Hash);
{$else PatheticCompiler}
  Result := Int64(Hash);
{$endif};
end;


//------------------------------------------------------------------------------
//
//      TSvgDocumentNode
//
//------------------------------------------------------------------------------
constructor TSvgDocumentNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FOverflow := ofHidden;
  FX := TSvgLength.Create(0.0, suPx);
  FY := TSvgLength.Create(0.0, suPx);
  FWidth := TSvgLength.Create(100.0, suPercent); // Actually 'auto' but we don't resolve that properly
  FHeight := TSvgLength.Create(100.0, suPercent);
  FViewBox.IsDefined := False;
  FPreserveAspectRatio := TSvgPreserveAspectRatio.Default;
  FBackgroundColor := TSvgColor.None;

  FNodes := TSvgNodeDictionary.Create(TValuePUtf8CharComparer.Ordinal);
end;

destructor TSvgDocumentNode.Destroy;
begin
  FNodes.Free;

  inherited;
end;

function TSvgDocumentNode.CanCull: boolean;
begin
  // Root document node (FParent = nil) is never culled directly, while nested
  // <svg> document nodes (FParent <> nil) can be safely culled using their
  // accurately calculated parent-space visual bounding box provided all
  // renderable descendants are cullable.
  Result := (FParent <> nil) and inherited CanCull;
end;

function TSvgDocumentNode.HasVisibleBackground: Boolean;
begin
  if FBackgroundColor.IsNone or (not FBackgroundColor.IsSet) then
    Exit(False);
  if FBackgroundColor.IsCurrentColor then
    Result := (AlphaComponent(GetColor32) > 0)
  else
    Result := FBackgroundColor.IsVisible;
end;

function TSvgDocumentNode.GetNestedDocumentBounds(const AViewport: TFloatRect; AVisual: Boolean): TFloatRect;
var
  DocW, DocH, DocX, DocY: Single;
  DocViewBox: TSvgViewBox;
  DocTargetRect, InnerViewport: TFloatRect;
  DocVpMat: TFloatMatrix;
  ChildrenBox, TransformedBox: TFloatRect;
  BBoxWidth, BBoxHeight: Single;
begin
  // Calculate target placement rectangle in parent user space from X, Y, Width, and Height
  if (FWidth.IsAuto) then
    DocW := AViewport.Width
  else
    DocW := GetSizePx(FWidth, AViewport.Width);
  if (FHeight.IsAuto) then
    DocH := AViewport.Height
  else
    DocH := GetSizePx(FHeight, AViewport.Height);
  DocX := GetSizePx(FX, AViewport.Width);
  DocY := GetSizePx(FY, AViewport.Height);

  DocTargetRect := FloatRect(DocX, DocY, DocX + DocW, DocY + DocH);

  // Resolve inner viewBox; defaults to (0, 0, DocW, DocH) when unspecified
  DocViewBox := FViewBox;
  if not DocViewBox.IsValid then
  begin
    if (DocW > 0) and (DocH > 0) then
      DocViewBox := TSvgViewBox.Create(0, 0, DocW, DocH)
    else
      DocViewBox := TSvgViewBox.Create(0, 0, AViewport.Width, AViewport.Height);
  end;

  InnerViewport := FloatRect(DocViewBox.X, DocViewBox.Y, DocViewBox.X + DocViewBox.Width, DocViewBox.Y + DocViewBox.Height);
  DocVpMat := DocViewBox.GetTransform(DocTargetRect, FPreserveAspectRatio);

  // Evaluate children's bounding box in inner viewBox space (fill-only or visual with strokes/filter expansions)
  if AVisual then
    // Evaluate children's visual bounding box (including strokes and child filter expansions) in inner viewBox space
    ChildrenBox := inherited GetVisualBoundingBox(InnerViewport)
  else
    // Evaluate children's fill geometry bounding box within inner viewBox space
    ChildrenBox := inherited GetObjectBoundingBox(InnerViewport);

  if (ChildrenBox.Right <= ChildrenBox.Left) and (ChildrenBox.Bottom <= ChildrenBox.Top) then
  begin
    if AVisual and Visible and HasVisibleBackground and (not DocTargetRect.IsEmpty) then
      TransformedBox := DocTargetRect
    else
      Exit(FloatRect(0, 0, 0, 0));
  end else
  begin
    // Transform child bounding box from inner viewBox space to parent space using DocVpMat
    TransformedBox := TFloatMatrixHelper(DocVpMat).TransformRect(ChildrenBox);

    // Clip to nested document viewport bounds when overflow is not visible
    if (FOverflow <> ofVisible) then
    begin
      if not GR32.IntersectRect(TransformedBox, TransformedBox, DocTargetRect) then
        TransformedBox := FloatRect(0, 0, 0, 0);
    end;

    if AVisual and Visible and HasVisibleBackground and (not DocTargetRect.IsEmpty) then
    begin
      if TransformedBox.IsEmpty then
        TransformedBox := DocTargetRect
      else
        GR32.UnionRect(TransformedBox, TransformedBox, DocTargetRect);
    end;

    if TransformedBox.IsEmpty then
      Exit(FloatRect(0, 0, 0, 0));
  end;

  Result := TransformedBox;

  // Visual bounds also expand for any filter effect attached to the document node
  if AVisual and (ResolvedFilter <> nil) then
  begin
    if (Result.IsEmpty) then
      Result := DocTargetRect;

    BBoxWidth := Result.Width;
    BBoxHeight := Result.Height;
    if BBoxWidth <= 0 then BBoxWidth := 1.0;
    if BBoxHeight <= 0 then BBoxHeight := 1.0;

    if (ResolvedFilter.FilterUnits = guObjectBoundingBox) then
    begin
      Result.Left := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.X, 1.0) * BBoxWidth;
      Result.Top := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Y, 1.0) * BBoxHeight;
      Result.Right := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.Width, 1.0) * BBoxWidth;
      Result.Bottom := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Height, 1.0) * BBoxHeight;
    end else
    begin
      Result.Left := ResolvedFilter.GetSizePx(ResolvedFilter.X, AViewport.Width);
      Result.Top := ResolvedFilter.GetSizePx(ResolvedFilter.Y, AViewport.Height);
      Result.Right := Result.Left + ResolvedFilter.GetSizePx(ResolvedFilter.Width, AViewport.Width);
      Result.Bottom := Result.Top + ResolvedFilter.GetSizePx(ResolvedFilter.Height, AViewport.Height);
    end;
  end;
end;

function TSvgDocumentNode.GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect;
begin
  // For the root document node (FParent = nil), coordinates are already in the root viewBox space.
  if (FParent = nil) then
    Exit(inherited GetObjectBoundingBox(AViewport));

  // For nested <svg> documents (FParent <> nil), calculate target rectangle in parent user space.
  Result := GetNestedDocumentBounds(AViewport, False);
end;

function TSvgDocumentNode.GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect;
begin
  // For the root document node (FParent = nil), coordinates are already in the root viewBox space.
  if (FParent = nil) then
  begin
    Result := inherited GetVisualBoundingBox(AViewport);
    if Visible and HasVisibleBackground and (not AViewport.IsEmpty) then
    begin
      if Result.IsEmpty then
        Result := AViewport
      else
        GR32.UnionRect(Result, Result, AViewport);
    end;
    Exit;
  end;

  // For nested <svg> documents (FParent <> nil), calculate target rectangle in parent user space.
  Result := GetNestedDocumentBounds(AViewport, True);
end;

function TSvgDocumentNode.Clone(AParent: TSvgNode): TSvgNode;
var
  DocRes: TSvgDocumentNode;
begin
  DocRes := TSvgDocumentNode(inherited Clone(AParent));
  DocRes.FX := FX;
  DocRes.FY := FY;
  if (AParent is TSvgUseNode) then
  begin
    if (not TSvgUseNode(AParent).Width.IsAuto) then
      DocRes.FWidth := TSvgUseNode(AParent).Width
    else
      DocRes.FWidth := FWidth;
    if (not TSvgUseNode(AParent).Height.IsAuto) then
      DocRes.FHeight := TSvgUseNode(AParent).Height
    else
      DocRes.FHeight := FHeight;
  end else
  begin
    DocRes.FWidth := FWidth;
    DocRes.FHeight := FHeight;
  end;
  DocRes.FViewBox := FViewBox;
  DocRes.FPreserveAspectRatio := FPreserveAspectRatio;
  DocRes.FBackgroundColor := FBackgroundColor;
  Result := DocRes;
end;

function TSvgDocumentNode.GetElementTag: UTF8String;
begin
  Result := 'svg';
end;

function TSvgDocumentNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  Result := Result + Format(' (width=%s, height=%s)', [SvgLengthToString(FWidth), SvgLengthToString(FHeight)]);
end;

function TSvgDocumentNode.FindNodeById(AID: TValuePUtf8Char): TSvgNode;
var
  Key: TValuePUtf8Char;
begin
  Key := AID;
  Key.Trim('#');

  if not FNodes.TryGetValue(Key, Result) then
    Result := inherited FindNodeById(AID);
end;

procedure TSvgDocumentNode.NodeAdded(ANode: TSvgNode);
begin
  if (ANode.ID <> '') then
{$if defined(FPC) or (CompilerVersion > 32.0)}
    FNodes.TryAdd(TValuePUtf8Char.FromString(ANode.ID), ANode); // Ignore duplicate; Do not add to dictionary
{$else}
    // Delphi 10.2 does have the TryAdd method but thinks it doesn't
    FNodes.AddOrSetValue(TValuePUtf8Char.FromString(ANode.ID), ANode);
{$ifend}
  inherited NodeAdded(ANode);
end;

procedure TSvgDocumentNode.NodeRemoved(ANode: TSvgNode);
begin
  if (ANode.ID <> '') then
    FNodes.Remove(TValuePUtf8Char.FromString(ANode.ID));
  inherited NodeRemoved(ANode);
end;

procedure TSvgDocumentNode.ResolveSwitchNodes;

  procedure ProcessNode(ANode: TSvgNode);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
    SwitchNode: TSvgSwitchNode;
    Child: TSvgNode;
  begin
    if ANode = nil then
      Exit;

    if (ANode is TSvgSwitchNode) then
    begin
      SwitchNode := TSvgSwitchNode(ANode);
      // Stage 2 Normalization: Evaluate conditional processing and store pointer to selected Child on TSvgSwitchNode,
      // while preserving all parsed Child nodes in FChildren for complete AST preservation.
      SwitchNode.SelectedChild := SwitchNode.GetSelectedChild;

      if (SwitchNode.SelectedChild <> nil) then
        ProcessNode(SwitchNode.SelectedChild);
    end else
    if (ANode is TSvgCustomGroupNode) then
    begin
      Group := TSvgCustomGroupNode(ANode);

      for i := 0 to Group.Children.Count - 1 do
      begin
        Child := Group.Children[i];
        if (Child <> nil) and Child.PassesConditionalProcessing then
          ProcessNode(Child);
      end;
    end else
    if (ANode is TSvgImageNode) then
    begin
      if (TSvgImageNode(ANode).ResolvedTargetNode <> nil) then
        ProcessNode(TSvgImageNode(ANode).ResolvedTargetNode);
    end;
  end;

begin
  ProcessNode(Self);
end;

procedure TSvgDocumentNode.ResolveUseNodes;
const
  // Maximum recursion depth limit to prevent stack overflow from deep <use> structures
  MaxUseDepth = 32;

  procedure ProcessNode(ANode: TSvgNode; ADepth: Integer);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
    UseNode: TSvgUseNode;
    TargetNode, ClonedNode: TSvgNode;
    ID: TValuePUtf8Char;
  begin
    // Abort if node is nil, already being resolved (cycle detected), or max depth reached
    if (ANode = nil) or (nsResolving in ANode.FState) or (ADepth > MaxUseDepth) then
      Exit;

    // Mark current node as active in the resolution call stack
    Include(ANode.FState, nsResolving);
    try
      if (ANode is TSvgUseNode) then
      begin
        UseNode := TSvgUseNode(ANode);
        // Only attempt expansion if UseNode has a non-empty href and no children cloned yet
        if (UseNode.Href <> '') and (UseNode.Children.Count = 0) then
        begin
          ID := TValuePUtf8Char.FromString(UseNode.Href);
          // Strip leading '#' from element ID reference if present
          ID.Trim('#');

          TargetNode := UseNode.FindNodeById(ID);
          // W3C SVG Circular Reference Prevention:
          // Only clone target if TargetNode exists and is not currently being resolved (O(1), zero-allocation)
          if (TargetNode <> nil) and (not(nsResolving in TargetNode.FState)) then
          begin
            // Keep TargetNode.FResolving = True active while cloning AND resolving the cloned subtree
            Include(TargetNode.FState, nsResolving);
            try
              ClonedNode := TargetNode.Clone(UseNode);
              UseNode.AddChild(ClonedNode);

              // Recursively resolve cloned subtree while TargetNode remains marked as resolving
              ProcessNode(ClonedNode, ADepth + 1);
            finally
              Exclude(TargetNode.FState, nsResolving);
            end;
          end;
        end;
      end else
      if (ANode is TSvgCustomGroupNode) then
      begin
        // Recurse into children of regular container groups
        Group := TSvgCustomGroupNode(ANode);
        for i := 0 to Group.Children.Count - 1 do
          ProcessNode(Group.Children[i], ADepth + 1);
      end;
    finally
      // Reset resolving flag upon exiting node resolution traversal
      Exclude(ANode.FState, nsResolving);
    end;
  end;

begin
  ProcessNode(Self, 0);
end;

procedure TSvgDocumentNode.SetColor32(const Value: TColor32);
begin
  SetColor(TSvgColor.Create(Value));
end;

procedure TSvgDocumentNode.ResolveGradients;

  procedure ResolveGradient(AGradientNode: TSvgGradientNode);
  var
    ParentTarget: TSvgNode;
    TargetGradientNode: TSvgGradientNode;
    ID: TValuePUtf8Char;
  begin
    if (AGradientNode = nil) or (nsResolving in AGradientNode.FState) or (AGradientNode.Href = '') then
      Exit;

    Include(AGradientNode.FState, nsResolving);
    try
      ID := ExtractUrlID(AGradientNode.Href);
      ParentTarget := AGradientNode.FindNodeByID(ID);

      if (ParentTarget is TSvgGradientNode) then
      begin
        TargetGradientNode := TSvgGradientNode(ParentTarget);
        if TargetGradientNode.Href <> '' then
          ResolveGradient(TargetGradientNode);
        AGradientNode.InheritFrom(TargetGradientNode);
      end;
    finally
      Exclude(AGradientNode.FState, nsResolving);
    end;
  end;

  procedure ProcessNode(ANode: TSvgNode);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
  begin
    if (ANode is TSvgGradientNode) then
      ResolveGradient(TSvgGradientNode(ANode));

    if ANode is TSvgCustomGroupNode then
    begin
      Group := TSvgCustomGroupNode(ANode);
      for i := 0 to Group.Children.Count - 1 do
        ProcessNode(Group.Children[i]);
    end else
    if (ANode is TSvgImageNode) then
    begin
      if (TSvgImageNode(ANode).ResolvedTargetNode <> nil) then
        ProcessNode(TSvgImageNode(ANode).ResolvedTargetNode);
    end;
  end;

begin
  ProcessNode(Self);
end;

procedure TSvgDocumentNode.ResolveImageNodes(AStyleSheet: TObject);
const
  MaxImageDepth = 8;

  procedure ApplyTargetCascade(ANode: TSvgNode; const ATargetId: UTF8String);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
  begin
    if (ANode = nil) or (AStyleSheet = nil) then
      Exit;

    TSvgCssStyleSheet(AStyleSheet).ApplyToNode(ANode, ATargetId);
    if (ANode.StyleAttr <> '') then
      ANode.ParseStyleAttribute(ANode.StyleAttr);

    if (ANode is TSvgCustomGroupNode) then
    begin
      Group := TSvgCustomGroupNode(ANode);
      for i := 0 to Group.Children.Count - 1 do
        ApplyTargetCascade(Group.Children[i], ATargetId);
    end;
  end;

  procedure CopyIDs(ASource, ADest: TSvgNode);
  var
    i: Integer;
    SrcGroup, DstGroup: TSvgCustomGroupNode;
  begin
    if (ASource = nil) or (ADest = nil) then
      Exit;

    // Assign directly to the backing field (bypassing SetID/NodeAdded) so the
    // document's ID lookup dictionary is not modified.
    ADest.FID := ASource.FID;

    if (ASource is TSvgCustomGroupNode) and (ADest is TSvgCustomGroupNode) then
    begin
      SrcGroup := TSvgCustomGroupNode(ASource);
      DstGroup := TSvgCustomGroupNode(ADest);
      for i := 0 to Min(SrcGroup.Children.Count, DstGroup.Children.Count) - 1 do
        CopyIDs(SrcGroup.Children[i], DstGroup.Children[i]);
    end;
  end;

  procedure ClearIDs(ANode: TSvgNode);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
  begin
    if (ANode = nil) then
      Exit;

    ANode.FID := '';

    if ANode is TSvgCustomGroupNode then
    begin
      Group := TSvgCustomGroupNode(ANode);
      for i := 0 to Group.Children.Count - 1 do
        ClearIDs(Group.Children[i]);
    end;
  end;

  procedure ProcessNode(ANode: TSvgNode; ADepth: Integer);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
    ImageNode: TSvgImageNode;
    HrefVal, FragVal: TValuePUtf8Char;
    TargetNode, ClonedTarget: TSvgNode;
  begin
    if (ANode = nil) or (nsResolving in ANode.FState) or (ADepth > MaxImageDepth) then
      Exit;

    Include(ANode.FState, nsResolving);
    try
      if ANode is TSvgImageNode then
      begin
        ImageNode := TSvgImageNode(ANode);
        HrefVal := TValuePUtf8Char.FromString(ImageNode.Href);
        HrefVal.Trim;

        if HrefVal.StartsText('#', False) and (ImageNode.ResolvedTargetNode = nil) then
        begin
          FragVal := ExtractUrlID(HrefVal);
          ImageNode.FragmentId := FragVal.ToUtf8;
          TargetNode := ImageNode.FindNodeByID(FragVal);

          if (TargetNode <> nil) and (not (nsResolving in TargetNode.FState)) then
          begin
            Include(TargetNode.FState, nsResolving);
            try
              ClonedTarget := TargetNode.Clone(ImageNode);
              ImageNode.ResolvedTargetNode := ClonedTarget;

              if (AStyleSheet <> nil) and TSvgCssStyleSheet(AStyleSheet).HasTargetRules then
              begin
                // TSvgNode.Clone intentionally leaves FID empty across the cloned subtree to
                // prevent duplicate ID collisions in TSvgDocumentNode's ID lookup dictionary.
                // Temporarily mirror source IDs onto the cloned subtree so both #target:target
                // and nested #childId selectors match during CSS cascade evaluation, then
                // clear them.
                CopyIDs(TargetNode, ClonedTarget);
                try

                  ApplyTargetCascade(ClonedTarget, ImageNode.FragmentId);

                finally
                  ClearIDs(ClonedTarget);
                end;
              end;

              ProcessNode(ClonedTarget, ADepth + 1);
            finally
              Exclude(TargetNode.FState, nsResolving);
            end;
          end;
        end;
      end else
      if (ANode is TSvgCustomGroupNode) then
      begin
        Group := TSvgCustomGroupNode(ANode);
        for i := 0 to Group.Children.Count - 1 do
          ProcessNode(Group.Children[i], ADepth + 1);
      end;
    finally
      Exclude(ANode.FState, nsResolving);
    end;
  end;

begin
  ProcessNode(Self, 0);
end;

procedure TSvgDocumentNode.Resolve(AStyleSheet: TObject);
begin
  ResolveImageNodes(AStyleSheet);
  ResolveUseNodes;
  ResolveGradients;
  ResolvePatterns;
  ResolveMarkers;
  ResolveClipPathsAndMasks;
  ResolvePaintServers;
  ResolveFilters;
  ResolveTextPaths;
  ResolveSwitchNodes;
end;

procedure TSvgDocumentNode.ResolveClipPathsAndMasks;

  procedure ProcessNode(ANode: TSvgNode);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
    TargetNode: TSvgNode;
    ID: TValuePUtf8Char;
  begin
    if (ANode = nil) then
      Exit;

    if (ANode.ClipPathID <> '') then
    begin
      ID := ExtractUrlID(ANode.ClipPathID);
      TargetNode := ANode.FindNodeById(ID);
      if (TargetNode is TSvgClipPathNode) then
        ANode.ResolvedClipPath := TSvgClipPathNode(TargetNode);
    end;

    if (ANode.MaskID <> '') then
    begin
      ID := ExtractUrlID(ANode.MaskID);
      TargetNode := ANode.FindNodeById(ID);
      if (TargetNode is TSvgMaskNode) then
        ANode.ResolvedMask := TSvgMaskNode(TargetNode);
    end;

    if (ANode is TSvgCustomGroupNode) then
    begin
      Group := TSvgCustomGroupNode(ANode);
      for i := 0 to Group.Children.Count - 1 do
        ProcessNode(Group.Children[i]);
    end else
    if (ANode is TSvgImageNode) then
    begin
      if (TSvgImageNode(ANode).ResolvedTargetNode <> nil) then
        ProcessNode(TSvgImageNode(ANode).ResolvedTargetNode);
    end;
  end;

begin
  ProcessNode(Self);
end;

procedure TSvgDocumentNode.ResolveFilters;

  procedure ProcessNode(ANode: TSvgNode);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
    TargetNode: TSvgNode;
    ID: TValuePUtf8Char;
  begin
    if (ANode = nil) then
      exit;

    if (ANode is TSvgFilterNode) then
      TSvgFilterNode(ANode).ResolveFilterNodeInputs;

    ID := TValuePUtf8Char.FromString(ANode.FilterID);
    if (ID.Len > 0) and (not ID.CompareText('none')) then // Do not resolve 'none' filter
    begin
      ID := ExtractUrlID(ID);
      TargetNode := ANode.FindNodeById(ID);

      if (TargetNode is TSvgFilterNode) then
        ANode.ResolvedFilter := TSvgFilterNode(TargetNode);
    end;

    if (ANode is TSvgCustomGroupNode) then
    begin
      Group := TSvgCustomGroupNode(ANode);
      for i := 0 to Group.Children.Count - 1 do
        ProcessNode(Group.Children[i]);
    end else
    if (ANode is TSvgImageNode) then
    begin
      if (TSvgImageNode(ANode).ResolvedTargetNode <> nil) then
        ProcessNode(TSvgImageNode(ANode).ResolvedTargetNode);
    end;
  end;

begin
  ProcessNode(Self);
end;

procedure TSvgDocumentNode.ResolvePaintServers;

  procedure ProcessNode(ANode: TSvgNode);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
    FillRef: TSvgFill;
    StrokeStruct: TSvgStroke;
    TargetNode: TSvgNode;
    ID: TValuePUtf8Char;
  begin
    if (ANode = nil) then
      Exit;

    if (ANode.Fill.Url <> '') then
    begin
      ID := ExtractUrlID(ANode.Fill.Url);
      TargetNode := ANode.FindNodeByID(ID);
      if (TargetNode is TSvgPaintServerNode) then
      begin
        FillRef := ANode.Fill;
        FillRef.ResolvedPaintServer := TSvgPaintServerNode(TargetNode);
        ANode.Fill := FillRef;
      end;
    end;

    if (ANode.Stroke.Url <> '') then
    begin
      ID := ExtractUrlID(ANode.Stroke.Url);
      TargetNode := ANode.FindNodeByID(ID);
      if (TargetNode is TSvgPaintServerNode) then
      begin
        StrokeStruct := ANode.Stroke;
        StrokeStruct.ResolvedPaintServer := TSvgPaintServerNode(TargetNode);
        ANode.Stroke := StrokeStruct;
      end;
    end;

    if (ANode is TSvgCustomGroupNode) then
    begin
      Group := TSvgCustomGroupNode(ANode);
      for i := 0 to Group.Children.Count - 1 do
        ProcessNode(Group.Children[i]);
    end else
    if (ANode is TSvgImageNode) then
    begin
      if (TSvgImageNode(ANode).ResolvedTargetNode <> nil) then
        ProcessNode(TSvgImageNode(ANode).ResolvedTargetNode);
    end;
  end;

begin
  ProcessNode(Self);
end;

procedure TSvgDocumentNode.ResolveMarkers;

  procedure ProcessNode(ANode: TSvgNode);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
    TargetNode: TSvgNode;
    ID: TValuePUtf8Char;
  begin
    if (ANode = nil) then
      exit;

    if (ANode.MarkerStart <> '') then
    begin
      ID := ExtractUrlID(ANode.MarkerStart);
      TargetNode := ANode.FindNodeById(ID);
      if (TargetNode is TSvgMarkerNode) then
        ANode.ResolvedMarkerStart := TSvgMarkerNode(TargetNode);
    end;

    if (ANode.MarkerMid <> '') then
    begin
      ID := ExtractUrlID(ANode.MarkerMid);
      TargetNode := ANode.FindNodeByID(ID);
      if (TargetNode is TSvgMarkerNode) then
        ANode.ResolvedMarkerMid := TSvgMarkerNode(TargetNode);
    end;

    if (ANode.MarkerEnd <> '') then
    begin
      ID := ExtractUrlID(ANode.MarkerEnd);
      TargetNode := ANode.FindNodeByID(ID);
      if (TargetNode is TSvgMarkerNode) then
        ANode.ResolvedMarkerEnd := TSvgMarkerNode(TargetNode);
    end;

    if (ANode is TSvgCustomGroupNode) then
    begin
      Group := TSvgCustomGroupNode(ANode);
      for i := 0 to Group.Children.Count - 1 do
        ProcessNode(Group.Children[i]);
    end else
    if (ANode is TSvgImageNode) then
    begin
      if (TSvgImageNode(ANode).ResolvedTargetNode <> nil) then
        ProcessNode(TSvgImageNode(ANode).ResolvedTargetNode);
    end;
  end;

begin
  ProcessNode(Self);
end;

procedure TSvgDocumentNode.ResolveTextPaths;

  // Traverses AST to locate <textPath> nodes and bind their Href string
  // references to actual TSvgPathNode targets in the document.
  procedure ProcessNode(ANode: TSvgNode);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
    TextPathNode: TSvgTextPathNode;
    TargetNode: TSvgNode;
    ID: TValuePUtf8Char;
  begin
    if (ANode = nil) then
      exit;

    if (ANode is TSvgTextPathNode) then
    begin
      TextPathNode := TSvgTextPathNode(ANode);
      if (TextPathNode.Href <> '') then
      begin
        ID := ExtractUrlID(TextPathNode.Href);
        TargetNode := TextPathNode.FindNodeByID(ID);
        if (TargetNode is TSvgPathNode) then
          TextPathNode.ResolvedPathNode := TSvgPathNode(TargetNode);
      end;
    end;

    if (ANode is TSvgCustomGroupNode) then
    begin
      Group := TSvgCustomGroupNode(ANode);
      for i := 0 to Group.Children.Count - 1 do
        ProcessNode(Group.Children[i]);
    end else
    if (ANode is TSvgImageNode) then
    begin
      if (TSvgImageNode(ANode).ResolvedTargetNode <> nil) then
        ProcessNode(TSvgImageNode(ANode).ResolvedTargetNode);
    end;
  end;

begin
  ProcessNode(Self);
end;

procedure TSvgDocumentNode.ResolvePatterns;

  procedure ResolvePattern(APat: TSvgPatternNode);
  var
    ParentTarget: TSvgNode;
    TargetPatternNode: TSvgPatternNode;
    ID: TValuePUtf8Char;
  begin
    if (APat = nil) or (nsResolving in APat.FState) or (APat.Href = '') then
      Exit;

    Include(APat.FState, nsResolving);
    try
      ID := ExtractUrlID(APat.Href);
      ParentTarget := APat.FindNodeByID(ID);
      if ParentTarget is TSvgPatternNode then
      begin
        TargetPatternNode := TSvgPatternNode(ParentTarget);
        if TargetPatternNode.Href <> '' then
          ResolvePattern(TargetPatternNode);
        APat.InheritFrom(TargetPatternNode);
      end;
    finally
      Exclude(APat.FState, nsResolving);
    end;
  end;

  procedure ProcessNode(ANode: TSvgNode);
  var
    i: Integer;
    Group: TSvgCustomGroupNode;
  begin
    if (ANode is TSvgPatternNode) then
      ResolvePattern(TSvgPatternNode(ANode));

    if (ANode is TSvgCustomGroupNode) then
    begin
      Group := TSvgCustomGroupNode(ANode);
      for i := 0 to Group.Children.Count - 1 do
        ProcessNode(Group.Children[i]);
    end else
    if (ANode is TSvgImageNode) then
    begin
      if (TSvgImageNode(ANode).ResolvedTargetNode <> nil) then
        ProcessNode(TSvgImageNode(ANode).ResolvedTargetNode);
    end;
  end;

begin
  ProcessNode(Self);
end;

procedure TSvgDocumentNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
var
  Val: TValuePUtf8Char;
begin
  case AKeyword of
    attrX:
      FX := TSvgLength.Parse(AValue);

    attrY:
      FY := TSvgLength.Parse(AValue);

    attrWidth:
      FWidth := TSvgLength.Parse(AValue);

    attrHeight:
      FHeight := TSvgLength.Parse(AValue);

    attrViewBox:
      FViewBox := TSvgViewBox.Parse(AValue);

    attrPreserveAspectRatio:
      FPreserveAspectRatio := TSvgPreserveAspectRatio.Parse(AValue);

    attrBackgroundColor:
      // CSS Backgrounds and Borders: background-color is a CSS property (not an SVG presentation attribute).
      if AFromCss then
      begin
        Val := AValue;
        Val.Trim;
        Val.TrimEnd;
        if Val.CompareText('inherit') then
        begin
          if (FParent is TSvgDocumentNode) then
            FBackgroundColor := TSvgDocumentNode(FParent).BackgroundColor
          else
            FBackgroundColor := TSvgColor.None;
        end else
        if Val.CompareText('initial') or Val.CompareText('unset') or Val.CompareText('transparent') then
          FBackgroundColor := TSvgColor.None
        else
          FBackgroundColor := TSvgColor.Parse(Val);
      end;

  else
    inherited;
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgPathNode
//
//------------------------------------------------------------------------------
constructor TSvgPathNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FProperties.Kind := skPath;
  FPathCommands := TSvgPathCommands.Create;
  FPathLength := 0;
  FHasPathLength := False;
  FCachedViewport := FloatRect(NaN, Nan, Nan, Nan);
end;

destructor TSvgPathNode.Destroy;
begin
  FPathCommands.Free;
  inherited Destroy;
end;

function TSvgPathNode.GetPathData(const AViewport: TFloatRect; ATransformation: TAffineTransformation; var APolyClosed: TPolyClosedState): TArrayOfArrayOfFloatPoint;
var
  ViewportWidth, ViewportHeight: Single;
  i, Count: Integer;
  IsAxisAligned, IsIdent: Boolean;
  p, p2, r: TFloatPoint;
  Points: TArrayOfFloatPoint;
  n: Single;
  CacheKey: TCacheKey;
begin
  ViewportWidth := AViewport.Width;
  ViewportHeight := AViewport.Height;

  CacheKey.ViewportWidth := ViewportWidth;
  CacheKey.ViewportHeight := ViewportHeight;
  CacheKey.Matrix := ATransformation.Matrix;

  if (FCache.PathData <> nil) and (CompareMem(@CacheKey, @FCache.Key, SizeOf(TCacheKey))) then
  begin
    Result := FCache.PathData;
    APolyClosed := FCache.PolyClosed;
{$if defined(BENCHMARK_FLATTEN)}
    for Points in Result do
      Inc(SvgVertexCount, Length(Points));
{$ifend}
    Exit;
  end;

  IsIdent := TFloatMatrixHelper(ATransformation.Matrix).IsIdentity;
  if (not IsIdent) then // Test saves us a Sqrt
    IsAxisAligned := TFloatMatrixHelper(ATransformation.Matrix).IsAxisAligned
  else
    IsAxisAligned := True;

  APolyClosed := nil; // nil=False

  (*
    Note: We have a minor bug with vector-effect="non-scaling-stroke", or maybe even with
          stroked curves in general: The tesselation tolerances are based on the unstroked
          curves.
          For example, let's say a radius 2px circle flattens to 6 vertices. If we now apply
          a 20px stroke to that flattened path, we get a 12px radius hexagon.

          <svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 200 200">
            <g transform="translate(100, 100) scale(0.05)">
              <circle cx="0" cy="0" r="10" fill="gold" stroke="navy" stroke-width="12" vector-effect="non-scaling-stroke"/>
            </g>
          </svg>

          In order to solve this problem generally we would have to:
            1) Pass the stroke width/radius offset from the call site, calculate the circle/arc
               steps based on the adjusted radius, and pass those to the circle/arc function.
          or
            2) Temporarily apply a scaled transformation based on radius/stroke width ratio,
               flatten, and apply the reverse scaled transformation to the result before
               returning it.
          Either solutions are pretty invasive, and I don't think the problem justifies the
          required changes.
  *)

  (*
  ** If the transformation is axis-aligned we do a simple translation of coordinates,
  ** and scale of dimensions and then flatten in world space. Otherwise for simple
  ** shapes (lines basically) we "flatten" in user space and then transform to world
  ** space, and finally for curves we convert to arcs, transform in user space and
  ** then flatten to world space.
  *)
  case FProperties.Kind of
    skPath:
      Result := FPathCommands.Flatten(AViewport, ATransformation, APolyClosed);

    skPolyline, skPolygon:
      begin
        Count := Length(FPolyPoints);
        if Count < 2 then
          Result := nil
        else
        begin
          SetLength(Result, 1);

          // Polygon should have First=Last but let's make sure
          if (FProperties.Kind = skPolygon) then
          begin
            if (FPolyPoints[0].X <> FPolyPoints[Count - 1].X) or (FPolyPoints[0].Y <> FPolyPoints[Count - 1].Y) then
              Inc(Count);
            APolyClosed := [True];
          end;

          if (not IsIdent) then
          begin
            SetLength(Points, Count);

            // Translate all points
            for i := 0 to High(FPolyPoints) do
              Points[i] := ATransformation.Transform(FPolyPoints[i]);

            // Copy missing polygon endpoint
            if (FProperties.Kind = skPolygon) and (Count > Length(FPolyPoints)) then
              Points[Count-1] := Points[0];
          end else
          begin
            // No translation; Just copy. This will likely never happen.
            if (FProperties.Kind = skPolygon) then
            begin
              // First = Last?
              if (FPolyPoints[0].X = FPolyPoints[Count - 1].X) and (FPolyPoints[0].Y = FPolyPoints[Count - 1].Y) then
                // Yup; Just copy
                Points := Copy(FPolyPoints)
              else
              begin
                // Nope; Copy and add missing endpoint
                SetLength(Points, Count + 1);
                Move(FPolyPoints[0], Points[0], Count * SizeOf(TFloatPoint));
                Points[Count] := FPolyPoints[0];
              end;
            end else
              Points := Copy(FPolyPoints);
          end;
          Result[0] := Points;
        end;
      end;

    skRect:
      begin
        APolyClosed := [True];
        p.X := GetSizePx(FProperties.rect.X, ViewportWidth);
        p.Y := GetSizePx(FProperties.rect.Y, ViewportHeight);
        GetRadiiPx(FProperties.rect.Rx, FProperties.rect.Ry, ViewportWidth, ViewportHeight, r.X, r.Y);

        if (IsAxisAligned) then
        begin
          p := ATransformation.Transform(p);

          Result := CreateRectPath(
            p.X,
            p.Y,
            GetSizePx(FProperties.rect.Width, ViewportWidth) * TFloatMatrixHelper(ATransformation.Matrix).GetScaleX,
            GetSizePx(FProperties.rect.Height, ViewportHeight) * TFloatMatrixHelper(ATransformation.Matrix).GetScaleY,
            r.X * TFloatMatrixHelper(ATransformation.Matrix).GetScaleX,
            r.Y * TFloatMatrixHelper(ATransformation.Matrix).GetScaleY
          );
        end else
        begin
          Result := CreateRectPath(
            p.X,
            p.Y,
            GetSizePx(FProperties.rect.Width, ViewportWidth),
            GetSizePx(FProperties.rect.Height, ViewportHeight),
            r.X,
            r.Y
          );

          TransformPolyPolygonInplace(Result, ATransformation);
        end;
      end;

    skCircle:
      begin
        APolyClosed := [True];
        if (IsAxisAligned) then
        begin
          p.X := GetSizePx(FProperties.circle.Cx, ViewportWidth);
          p.Y := GetSizePx(FProperties.circle.Cy, ViewportHeight);
          p := ATransformation.Transform(p);

          if (TFloatMatrixHelper(ATransformation.Matrix).GetScaleX = TFloatMatrixHelper(ATransformation.Matrix).GetScaleY) then
            Result := CreateCirclePath(
              p.X,
              p.Y,
              GetSizePx(FProperties.circle.R, AViewport) * TFloatMatrixHelper(ATransformation.Matrix).GetScaleX
            )
          else
          begin
            n := GetSizePx(FProperties.circle.R, AViewport);
            Result := CreateEllipsePath(
              p.X,
              p.Y,
              n * TFloatMatrixHelper(ATransformation.Matrix).GetScaleX,
              n * TFloatMatrixHelper(ATransformation.Matrix).GetScaleY
            );
          end;
        end else
        begin
          Result := CreateCirclePath(
            GetSizePx(FProperties.circle.Cx, ViewportWidth),
            GetSizePx(FProperties.circle.Cy, ViewportHeight),
            GetSizePx(FProperties.circle.R, AViewport),
            ATransformation
          );
        end;
      end;

    skEllipse:
      begin
        if GetRadiiPx(FProperties.ellipse.Rx, FProperties.ellipse.Ry, ViewportWidth, ViewportHeight, r.X, r.Y) then
        begin
          APolyClosed := [True];
          p.X := GetSizePx(FProperties.ellipse.Cx, ViewportWidth);
          p.Y := GetSizePx(FProperties.ellipse.Cy, ViewportHeight);

          if (IsAxisAligned) then
          begin
            p := ATransformation.Transform(p);

            Result := CreateEllipsePath(
              p.X,
              p.Y,
              r.X * TFloatMatrixHelper(ATransformation.Matrix).GetScaleX,
              r.Y * TFloatMatrixHelper(ATransformation.Matrix).GetScaleY
            );
          end else
          begin
            Result := CreateEllipsePath(
              p.X,
              p.Y,
              r.X,
              r.Y,
              ATransformation
            );
          end;
        end;
      end;

    skLine:
      if (not IsIdent) then
      begin
        p.X := GetSizePx(FProperties.line.X1, ViewportWidth);
        p.Y := GetSizePx(FProperties.line.Y1, ViewportHeight);
        p2.X := GetSizePx(FProperties.line.X2, ViewportWidth);
        p2.Y := GetSizePx(FProperties.line.Y2, ViewportHeight);
        p := ATransformation.Transform(p);
        p2 := ATransformation.Transform(p2);
        Result := CreateLinePath(
          p.X,
          p.Y,
          p2.X,
          p2.Y
        );
      end else
      begin
        Result := CreateLinePath(
          GetSizePx(FProperties.line.X1, ViewportWidth),
          GetSizePx(FProperties.line.Y1, ViewportHeight),
          GetSizePx(FProperties.line.X2, ViewportWidth),
          GetSizePx(FProperties.line.Y2, ViewportHeight)
        );
      end;
  end;

  SanitizePolyPolygon(Result, APolyClosed);

  FCache.PathData := Result;
  FCache.PolyClosed := APolyClosed;
  FCache.Key := CacheKey;

{$if defined(BENCHMARK_FLATTEN)}
  for Points in Result do
    Inc(SvgVertexCount, Length(Points));
{$ifend}
end;

{$if defined(UNIT_TEST)}
function TSvgPathNode.GetPathData(const AViewport: TFloatRect; const AScale: Single): TArrayOfArrayOfFloatPoint;
var
  Trans: TAffineTransformation;
  PolyClosed: TPolyClosedState;
begin
  Trans := TAffineTransformation.Create;
  try
    if AScale <> 1.0 then
      Trans.Scale(AScale, AScale);
    Result := GetPathData(AViewport, Trans, PolyClosed);
  finally
    Trans.Free;
  end;
end;

function TSvgPathNode.GetPathData(AViewportWidth, AViewportHeight: Single): TArrayOfArrayOfFloatPoint;
begin
  Result := GetPathData(FloatRect(0, 0, AViewportWidth, AViewportHeight), 1.0);
end;

function TSvgPathNode.GetPathData: TArrayOfArrayOfFloatPoint;
begin
  Result := GetPathData(FloatRect(0, 0, 0, 0), 1.0);
end;
{$ifend}

function TSvgPathNode.GetElementTag: UTF8String;
begin
  case FProperties.Kind of
    skRect: Result := 'rect';
    skCircle: Result := 'circle';
    skEllipse: Result := 'ellipse';
    skLine: Result := 'line';
    skPolyline: Result := 'polyline';
    skPolygon: Result := 'polygon';
  else
    Result := 'path';
  end;
end;

function TSvgPathNode.HandlesOwnOffscreen: Boolean;
begin
  // RenderPathNode computes exact stroked geometry ROI and objectBoundingBox
  // before allocating any offscreen surface.
  Result := True;
end;

function TSvgPathNode.Clone(AParent: TSvgNode): TSvgNode;
var
  pathRes: TSvgPathNode;
begin
  pathRes := TSvgPathNode(inherited Clone(AParent));
  pathRes.FProperties := FProperties;
  pathRes.FWidth := FWidth;
  pathRes.FHeight := FHeight;
  pathRes.PathCommands.Assign(PathCommands);
  pathRes.FPolyPoints := Copy(FPolyPoints);
  pathRes.FPathLength := FPathLength;
  pathRes.FHasPathLength := FHasPathLength;

  // Don't clone the cache
  pathRes.FCache.PathData := nil;
  pathRes.FCachedViewport := FloatRect(NaN, Nan, Nan, Nan);

  Result := pathRes;
end;

procedure TSvgPathNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
var
  Val: Single;
begin
  case AKeyword of
    attrPathLength:
      begin
        if AValue.TryToFloat(Val) and (Val >= 0) then
        begin
          FPathLength := Val;
          FHasPathLength := True;
        end;
      end;
  else
    inherited;
  end;
end;

function TSvgPathNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  if not FFill.Color.IsNone then
    Result := Result + Format(' (fill=%s)', [SvgColorToString(FFill.Color)]);
  if FFill.Url <> '' then
    Result := Result + Format(' (fillUrl=%s)', [FFill.Url]);
  if not FStroke.Color.IsNone then
    Result := Result + Format(' (stroke=%s)', [SvgColorToString(FStroke.Color)]);
  if FHasPathLength then
    Result := Result + Format(' (pathLength=%s)', [FloatToString(FPathLength)]);
end;

function PointsEqual(const A, B: TFloatPoint): Boolean; inline;
begin
  Result := (Abs(A.X - B.X) < 1E-6) and (Abs(A.Y - B.Y) < 1E-6);
end;

function GetArcTangents(const P0, PEnd: TFloatPoint; Rx, Ry, AngleRad: Single;
  LargeArc, Sweep: Boolean; out OutAngle, InAngle: Single): Boolean;
var
  SinPhi, CosPhi: Single;
  Dx, Dy, X1p, Y1p: Single;
  RxSq, RySq, X1pSq, Y1pSq, Lambda: Single;
  Num, Denom, Factor: Single;
  Cxp, Cyp, Cx, Cy: Single;
  Ux, Uy, Vx, Vy: Single;
  Theta1, DeltaTheta, Theta2: Single;
  Tdx, Tdy: Single;
begin
  Result := False;
  if PointsEqual(P0, PEnd) or (Abs(Rx) < 1E-6) or (Abs(Ry) < 1E-6) then
    Exit;

  Rx := Abs(Rx);
  Ry := Abs(Ry);
  GR32_Math.SinCos(AngleRad, SinPhi, CosPhi);

  // Step 1: Compute (x1', y1')
  Dx := (P0.X - PEnd.X) * 0.5;
  Dy := (P0.Y - PEnd.Y) * 0.5;
  X1p := CosPhi * Dx + SinPhi * Dy;
  Y1p := -SinPhi * Dx + CosPhi * Dy;

  // Ensure radii are large enough
  RxSq := Sqr(Rx);
  RySq := Sqr(Ry);
  X1pSq := Sqr(X1p);
  Y1pSq := Sqr(Y1p);
  Lambda := (X1pSq / RxSq) + (Y1pSq / RySq);
  if Lambda > 1.0 then
  begin
    Lambda := Sqrt(Lambda);
    Rx := Rx * Lambda;
    Ry := Ry * Lambda;
    RxSq := Sqr(Rx);
    RySq := Sqr(Ry);
  end;

  // Step 2: Compute (cx', cy')
  Denom := (RxSq * Y1pSq) + (RySq * X1pSq);
  if Denom < 1E-12 then
    Exit;
  Num := Max(0.0, (RxSq * RySq) - Denom);
  Factor := Sqrt(Num / Denom);
  if LargeArc = Sweep then
    Factor := -Factor;

  Cxp := Factor * ((Rx * Y1p) / Ry);
  Cyp := Factor * (-(Ry * X1p) / Rx);

  // Step 3: Compute (cx, cy)
  Cx := CosPhi * Cxp - SinPhi * Cyp + (P0.X + PEnd.X) * 0.5;
  Cy := SinPhi * Cxp + CosPhi * Cyp + (P0.Y + PEnd.Y) * 0.5;

  // Step 4: Compute theta1 and deltaTheta
  Ux := (X1p - Cxp) / Rx;
  Uy := (Y1p - Cyp) / Ry;
  Vx := (-X1p - Cxp) / Rx;
  Vy := (-Y1p - Cyp) / Ry;

  Theta1 := ArcTan2(Uy, Ux);
  DeltaTheta := ArcTan2(Ux * Vy - Uy * Vx, Ux * Vx + Uy * Vy);

  if (not Sweep) and (DeltaTheta > 0) then
    DeltaTheta := DeltaTheta - (2 * Pi)
  else
  if Sweep and (DeltaTheta < 0) then
    DeltaTheta := DeltaTheta + (2 * Pi);

  Theta2 := Theta1 + DeltaTheta;

  // Tangent at Theta1 (OutAngle)
  Tdx := -Rx * Sin(Theta1);
  Tdy := Ry * Cos(Theta1);
  if DeltaTheta < 0 then
  begin
    Tdx := -Tdx;
    Tdy := -Tdy;
  end;
  OutAngle := ArcTan2(SinPhi * Tdx + CosPhi * Tdy, CosPhi * Tdx - SinPhi * Tdy);

  // Tangent at Theta2 (InAngle)
  Tdx := -Rx * Sin(Theta2);
  Tdy := Ry * Cos(Theta2);
  if DeltaTheta < 0 then
  begin
    Tdx := -Tdx;
    Tdy := -Tdy;
  end;
  InAngle := ArcTan2(SinPhi * Tdx + CosPhi * Tdy, CosPhi * Tdx - SinPhi * Tdy);

  Result := True;
end;

function TSvgPathNode.GetMarkerVertices(const AViewport: TFloatRect): TMarkerVertices;
type
  PMarkerVertex = ^TMarkerVertex;
var
  Count, LastIdx, SubStartIdx: Integer;
  HasSubpath: Boolean;
  CurPt, SubStartPt: TFloatPoint;

  procedure AddVertex(const Pt: TFloatPoint; IsStart: Boolean);
  var
    V: PMarkerVertex;
  begin
    if (Count >= Length(Result)) then
      SetLength(Result, Count * 2);
    V := @Result[Count];
    Inc(Count);

    V.Position := Pt;
    V.InAngle := NaN;
    V.OutAngle := NaN;
    V.SubpathStartIdx := SubStartIdx;
    V.IsSubpathStart := IsStart;
    V.IsSubpathEnd := False;
    V.IsClosed := False;
  end;

  // Note: Do not use GR32_Geometry.GetAngleOfPt2FromPt1; It uses a different
  // coordinate system.
  function GetVectorAngle(const P1, P2: TFloatPoint): Single;
  var
    dx, dy: Single;
  begin
    dx := P2.X - P1.X;
    dy := P2.Y - P1.Y;
    if (Abs(dx) < 1E-6) and (Abs(dy) < 1E-6) then
      Result := 0.0
    else
      Result := ArcTan2(dy, dx);
  end;

  procedure CloseSubpath(IsClosedCmd: Boolean);
  var
    CloseAngle: Single;
    StartIdx, j: Integer;
  begin
    if not HasSubpath then
      Exit;

    LastIdx := Count - 1;
    StartIdx := Result[LastIdx].SubpathStartIdx;
    Result[LastIdx].IsSubpathEnd := True;

    if IsClosedCmd then
    begin
      for j := SubStartIdx to LastIdx do
        Result[j].IsClosed := True;

      if not PointsEqual(Result[LastIdx].Position, Result[StartIdx].Position) then
      begin
        // Z draws a closing segment back to SubStartPt
        CloseAngle := GetVectorAngle(Result[LastIdx].Position, Result[StartIdx].Position);
        Result[LastIdx].OutAngle := CloseAngle;
        Result[StartIdx].InAngle := CloseAngle;
      end else
      if LastIdx > StartIdx then
        // Zero-length Z: inherit incoming angle from the final segment
        Result[StartIdx].InAngle := Result[LastIdx].InAngle;
    end;

    HasSubpath := False;
  end;

  procedure EmitMoveTo(const Pt: TFloatPoint);
  begin
    if HasSubpath then
      CloseSubpath(False);
    SubStartPt := Pt;
    CurPt := SubStartPt;
    SubStartIdx := Count;
    AddVertex(CurPt, True);
    HasSubpath := True;
  end;

  procedure EmitLineTo(const Pt: TFloatPoint);
  var
    Ang: Single;
  begin
    if PointsEqual(CurPt, Pt) then
      exit;
    Ang := GetVectorAngle(CurPt, Pt);
    Result[Count - 1].OutAngle := Ang;
    AddVertex(Pt, False);
    Result[Count - 1].InAngle := Ang;
    CurPt := Pt;
  end;

  procedure EmitArcTo(const Pt: TFloatPoint; Rx, Ry: Single);
  var
    SegOut, SegIn: Single;
  begin
    if PointsEqual(CurPt, Pt) then
      exit;

    if not GetArcTangents(CurPt, Pt, Rx, Ry, 0.0, False, True, SegOut, SegIn) then
    begin
      SegOut := GetVectorAngle(CurPt, Pt);
      SegIn := SegOut;
    end;
    Result[Count - 1].OutAngle := SegOut;
    AddVertex(Pt, False);
    Result[Count - 1].InAngle := SegIn;
    CurPt := Pt;
  end;

  procedure EmitPath;
  var
    i: Integer;
    Cmd: TSvgPathCommand;
    SegOut, SegIn: Single;
    HasSeg: Boolean;
  begin
    SetLength(Result, FPathCommands.Count);
    for i := 0 to FPathCommands.Count - 1 do
    begin
      Cmd := FPathCommands.Commands[i];

      case Cmd.Kind of
        pckMoveTo:
          begin
            if HasSubpath then
              CloseSubpath(False);

            SubStartPt := Cmd.MoveTo.P;
            CurPt := SubStartPt;
            SubStartIdx := Count;
            AddVertex(CurPt, True);
            HasSubpath := True;
          end;

        pckLineTo:
          begin
            if not HasSubpath then
            begin
              SubStartPt := CurPt;
              SubStartIdx := Count;
              AddVertex(CurPt, True);
              HasSubpath := True;
            end;

            if not PointsEqual(CurPt, Cmd.LineTo.P) then
            begin
              SegOut := GetVectorAngle(CurPt, Cmd.LineTo.P);
              SegIn := SegOut;
              Result[Count - 1].OutAngle := SegOut;
              AddVertex(Cmd.LineTo.P, False);
              Result[Count - 1].InAngle := SegIn;
              CurPt := Cmd.LineTo.P;
            end;
          end;

        pckCurveTo:
          begin
            if not HasSubpath then
            begin
              SubStartPt := CurPt;
              SubStartIdx := Count;
              AddVertex(CurPt, True);
              HasSubpath := True;
            end;

            // Outgoing tangent from CurPt
            if not PointsEqual(CurPt, Cmd.CurveTo.C1) then
              SegOut := GetVectorAngle(CurPt, Cmd.CurveTo.C1)
            else
            if not PointsEqual(CurPt, Cmd.CurveTo.C2) then
              SegOut := GetVectorAngle(CurPt, Cmd.CurveTo.C2)
            else
            if not PointsEqual(CurPt, Cmd.CurveTo.P) then
              SegOut := GetVectorAngle(CurPt, Cmd.CurveTo.P)
            else
              Continue; // Degenerate zero-length curve

            // Incoming tangent to CurveTo.P
            if not PointsEqual(Cmd.CurveTo.C2, Cmd.CurveTo.P) then
              SegIn := GetVectorAngle(Cmd.CurveTo.C2, Cmd.CurveTo.P)
            else
            if not PointsEqual(Cmd.CurveTo.C1, Cmd.CurveTo.P) then
              SegIn := GetVectorAngle(Cmd.CurveTo.C1, Cmd.CurveTo.P)
            else
              SegIn := GetVectorAngle(CurPt, Cmd.CurveTo.P);

            Result[Count - 1].OutAngle := SegOut;
            AddVertex(Cmd.CurveTo.P, False);
            Result[Count - 1].InAngle := SegIn;
            CurPt := Cmd.CurveTo.P;
          end;

        pckConicTo:
          begin
            if not HasSubpath then
            begin
              SubStartPt := CurPt;
              SubStartIdx := Count;
              AddVertex(CurPt, True);
              HasSubpath := True;
            end;

            // Outgoing tangent from CurPt
            if not PointsEqual(CurPt, Cmd.ConicTo.P1) then
              SegOut := GetVectorAngle(CurPt, Cmd.ConicTo.P1)
            else
            if not PointsEqual(CurPt, Cmd.ConicTo.P) then
              SegOut := GetVectorAngle(CurPt, Cmd.ConicTo.P)
            else
              Continue; // Degenerate zero-length curve

            // Incoming tangent to ConicTo.P
            if not PointsEqual(Cmd.ConicTo.P1, Cmd.ConicTo.P) then
              SegIn := GetVectorAngle(Cmd.ConicTo.P1, Cmd.ConicTo.P)
            else
              SegIn := GetVectorAngle(CurPt, Cmd.ConicTo.P);

            Result[Count - 1].OutAngle := SegOut;
            AddVertex(Cmd.ConicTo.P, False);
            Result[Count - 1].InAngle := SegIn;
            CurPt := Cmd.ConicTo.P;
          end;

        pckEllipticalArc:
          begin
            if not HasSubpath then
            begin
              SubStartPt := CurPt;
              SubStartIdx := Count;
              AddVertex(CurPt, True);
              HasSubpath := True;
            end;

            if not PointsEqual(CurPt, Cmd.Arc.EndPoint) then
            begin
              HasSeg := GetArcTangents(
                CurPt, Cmd.Arc.EndPoint,
                Cmd.Arc.RadiusX, Cmd.Arc.RadiusY, Cmd.Arc.AngleRad,
                (Cmd.Arc.Part = apMajor),
                (Cmd.Arc.Direction = adPositive),
                SegOut, SegIn
              );

              if not HasSeg then
              begin
                // SVG spec: zero-radius arc degrades to a straight line
                SegOut := GetVectorAngle(CurPt, Cmd.Arc.EndPoint);
                SegIn := SegOut;
              end;

              Result[Count - 1].OutAngle := SegOut;
              AddVertex(Cmd.Arc.EndPoint, False);
              Result[Count - 1].InAngle := SegIn;
              CurPt := Cmd.Arc.EndPoint;
            end;
          end;

        pckEndPath:
          begin
            CloseSubpath(Cmd.Closed);
            if Cmd.Closed then
              CurPt := SubStartPt; // SVG spec: Z resets current point to subpath start
          end;
      end;
    end;
  end;

  procedure EmitPolyline(Closed: boolean);
  var
    i: integer;
  begin
    if (FPolyPoints = nil) or (Length(FPolyPoints) = 0) then
      exit;

    SetLength(Result, Length(FPolyPoints));

    EmitMoveTo(FPolyPoints[0]);
    for i := 1 to High(FPolyPoints) do
      EmitLineTo(FPolyPoints[i]);

    CloseSubpath(FProperties.Kind = skPolygon);
  end;

  procedure EmitLine;
  begin
    SetLength(Result, 2);

    EmitMoveTo(FloatPoint(
      GetSizePx(FProperties.line.X1, AViewport.Width),
      GetSizePx(FProperties.line.Y1, AViewport.Height)
    ));

    EmitLineTo(FloatPoint(
      GetSizePx(FProperties.line.X2, AViewport.Width),
      GetSizePx(FProperties.line.Y2, AViewport.Height)
    ));

    CloseSubpath(False);
  end;

  procedure EmitCircle;
  var
    Diag: Single;
    R: Single;
    CenterX, CenterY: Single;
  begin
    Diag := FastSqrt((Sqr(AViewport.Width) + Sqr(AViewport.Height)) * 0.5);
    R := GetSizePx(FProperties.circle.R, Diag);

    if (R <= 0.0) then
      exit;

    SetLength(Result, 5);

    CenterX := GetSizePx(FProperties.circle.Cx, AViewport.Width);
    CenterY := GetSizePx(FProperties.circle.Cy, AViewport.Height);

    EmitMoveTo(FloatPoint(CenterX + R, CenterY    ));
    EmitArcTo( FloatPoint(CenterX    , CenterY + R), R, R);
    EmitArcTo( FloatPoint(CenterX - R, CenterY    ), R, R);
    EmitArcTo( FloatPoint(CenterX    , CenterY - R), R, R);
    EmitArcTo( FloatPoint(CenterX + R, CenterY    ), R, R);

    CloseSubpath(True);
  end;

  procedure EmitRect;
  var
    X, Y, W, H: Single;
    Rx, Ry: Single;
  begin
    W := GetSizePx(FProperties.rect.Width, AViewport.Width);
    H := GetSizePx(FProperties.rect.Height, AViewport.Height);

    if (W > 0) and (H > 0) then
    begin
      X := GetSizePx(FProperties.rect.X, AViewport.Width);
      Y := GetSizePx(FProperties.rect.Y, AViewport.Height);

      // SVG 2 rx/ry auto-fallback and clamping rules
      GetRadiiPx(FProperties.rect.Rx, FProperties.rect.Ry, AViewport, Rx, Ry);
      Rx := Min(Max(0.0, Rx), W * 0.5);
      Ry := Min(Max(0.0, Ry), H * 0.5);

      if (Rx <= 0.0) or (Ry <= 0.0) then
      begin
        SetLength(Result, 4);

        EmitMoveTo(FloatPoint(X    , Y    ));
        EmitLineTo(FloatPoint(X + W, Y    ));
        EmitLineTo(FloatPoint(X + W, Y + H));
        EmitLineTo(FloatPoint(X    , Y + H));

        CloseSubpath(True);
      end else
      begin
        SetLength(Result, 9);

        EmitMoveTo(FloatPoint(X + Rx    , Y         ));
        EmitLineTo(FloatPoint(X + W - Rx, Y         ));
        EmitArcTo( FloatPoint(X + W     , Y + Ry    ), Rx, Ry);
        EmitLineTo(FloatPoint(X + W     , Y + H - Ry));
        EmitArcTo( FloatPoint(X + W - Rx, Y + H     ), Rx, Ry);
        EmitLineTo(FloatPoint(X + Rx    , Y + H     ));
        EmitArcTo( FloatPoint(X         , Y + H - Ry), Rx, Ry);
        EmitLineTo(FloatPoint(X         , Y + Ry    ));
        EmitArcTo( FloatPoint(X + Rx    , Y         ), Rx, Ry);

        CloseSubpath(True);
      end;
    end;
  end;

  procedure EmitEllipse;
  var
    Cx, Cy, Rx, Ry: Single;
  begin
    // SVG 2 rx/ry auto-fallback
    if not GetRadiiPx(FProperties.ellipse.Rx, FProperties.ellipse.Ry, AViewport, Rx, Ry) then
      exit;

    Cx := GetSizePx(FProperties.ellipse.Cx, AViewport.Width);
    Cy := GetSizePx(FProperties.ellipse.Cy, AViewport.Height);

    SetLength(Result, 5);
    EmitMoveTo(FloatPoint(Cx + Rx, Cy     ));
    EmitArcTo( FloatPoint(Cx     , Cy + Ry), Rx, Ry);
    EmitArcTo( FloatPoint(Cx - Rx, Cy     ), Rx, Ry);
    EmitArcTo( FloatPoint(Cx     , Cy - Ry), Rx, Ry);
    EmitArcTo( FloatPoint(Cx + Rx, Cy     ), Rx, Ry);

    CloseSubpath(True);
  end;

begin
  Count := 0;

  SubStartIdx := -1;
  HasSubpath := False;
  CurPt := FloatPoint(0, 0);
  SubStartPt := CurPt;

  case FProperties.Kind of
    skPath:
      EmitPath;

    skPolyline, skPolygon:
      EmitPolyline(FProperties.Kind = skPolygon);

    skRect:
      EmitRect;

    skLine:
      EmitLine;

    skCircle:
      EmitCircle;

    skEllipse:
      EmitEllipse;
  end;

  if HasSubpath then
    CloseSubpath(False);

  SetLength(Result, Count);
end;

function TSvgPathNode.GetControlPoints(const AViewport: TFloatRect): TArrayOfArrayOfFloatPoint;
var
  r: TFloatRect;
  p: TFloatPoint;
  rad: TFloatPoint;
  ViewportWidth, ViewportHeight: Single;
  i: Integer;
  Cmd: TSvgPathCommand;
  Path: TFlattenedPath;
begin
  Result := nil;
  ViewportWidth := AViewport.Width;
  ViewportHeight := AViewport.Height;

  // Note that although we are using a TFlattenedPath, we are not actually
  // flattening anything. We just use it to collect the control points.
  Path := TFlattenedPath.Create;
  try
    case FProperties.Kind of
      skPath:
        begin
          if (FPathCommands.Count = 0) then
            exit;

          for i := 0 to FPathCommands.Count - 1 do
          begin
            Cmd := FPathCommands.Commands[i];

            case Cmd.Kind of
              pckMoveTo:
                begin
                  Path.EndPath;
                  Path.LineTo(Cmd.MoveTo.P);
                end;

              pckLineTo:
                Path.LineTo(Cmd.LineTo.P);

              pckEllipticalArc:
                Path.LineTo(Cmd.Arc.EndPoint);

              pckCurveTo:
                Path.LineTo(Cmd.CurveTo.P);

              pckConicTo:
                Path.LineTo(Cmd.ConicTo.P);

              pckEndPath:
                Path.EndPath;
            end;
          end;
        end;

      skPolyline:
        if (FPolyPoints <> nil) then
          Path.PolyLine(FPolyPoints);

      skPolygon:
        if (FPolyPoints <> nil) then
          Path.Polygon(FPolyPoints);

      skRect:
        begin
          r.Left := GetSizePx(FProperties.rect.X, ViewportWidth);
          r.Top := GetSizePx(FProperties.rect.Y, ViewportHeight);
          r.Right := r.Left + GetSizePx(FProperties.rect.Width, ViewportWidth);
          r.Bottom := r.Top + GetSizePx(FProperties.rect.Height, ViewportHeight);
          Path.Rectangle(r);
        end;

      skLine:
        begin
          Path.MoveTo(GetSizePx(FProperties.line.X1, ViewportWidth), GetSizePx(FProperties.line.Y1, ViewportHeight));
          Path.LineTo(GetSizePx(FProperties.line.X2, ViewportWidth), GetSizePx(FProperties.line.Y2, ViewportHeight));
        end;

      skCircle:
        begin
          p.X := GetSizePx(FProperties.circle.Cx, ViewportWidth);
          p.Y := GetSizePx(FProperties.circle.Cy, ViewportHeight);
          rad.X := GetSizePx(FProperties.circle.R, AViewport);
          Path.MoveTo(p.x + rad.X, p.Y);
          Path.LineTo(p.x, p.Y + rad.X);
          Path.LineTo(p.x - rad.X, p.Y);
          Path.LineTo(p.x, p.Y - rad.X);
        end;

      skEllipse:
        begin
          p.X := GetSizePx(FProperties.ellipse.Cx, ViewportWidth);
          p.Y := GetSizePx(FProperties.ellipse.Cy, ViewportHeight);
          rad.X := GetSizePx(FProperties.ellipse.Rx, AViewport);
          rad.Y := GetSizePx(FProperties.ellipse.Ry, AViewport);
          Path.MoveTo(p.x + rad.X, p.Y);
          Path.LineTo(p.x, p.Y + rad.X);
          Path.LineTo(p.x - rad.X, p.Y);
          Path.LineTo(p.x, p.Y - rad.X);
        end;
    end;

    Path.EndPath;

    Result := Path.Path;
  finally
    Path.Free;
  end;
end;

function TSvgPathNode.GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  First: Boolean;

  procedure ExpandPt(const P: TFloatPoint);
  begin
    if First then
    begin
      Result := FloatRect(P.X, P.Y, P.X, P.Y);
      First := False;
    end else
    begin
      if P.X < Result.Left then Result.Left := P.X;
      if P.X > Result.Right then Result.Right := P.X;
      if P.Y < Result.Top then Result.Top := P.Y;
      if P.Y > Result.Bottom then Result.Bottom := P.Y;
    end;
  end;

var
  VpW, VpH, rx, ry, cx, cy, r, x1, y1, x2, y2: Single;
  i: Integer;
  Cmd: TSvgPathCommand;
  CurrPt: TFloatPoint;
begin
  if (not IsNan(FCachedViewport.Left)) and (FCachedViewport = AViewport) then
    Exit(FCachedObjectBoundingBox);

  Result := FloatRect(0, 0, 0, 0);

  FCachedViewport := Result;
  FCachedObjectBoundingBox := Result;

  VpW := AViewport.Width;
  VpH := AViewport.Height;

  case FProperties.Kind of
    skRect:
      begin
        Result.Left := GetSizePx(FProperties.rect.X, VpW);
        Result.Top := GetSizePx(FProperties.rect.Y, VpH);
        Result.Right := Result.Left + GetSizePx(FProperties.rect.Width, VpW);
        Result.Bottom := Result.Top + GetSizePx(FProperties.rect.Height, VpH);
      end;

    skCircle:
      begin
        cx := GetSizePx(FProperties.circle.Cx, VpW);
        cy := GetSizePx(FProperties.circle.Cy, VpH);
        r := GetSizePx(FProperties.circle.R, AViewport);
        Result := FloatRect(cx - r, cy - r, cx + r, cy + r);
      end;

    skEllipse:
      begin
        cx := GetSizePx(FProperties.ellipse.Cx, VpW);
        cy := GetSizePx(FProperties.ellipse.Cy, VpH);
        GetRadiiPx(FProperties.ellipse.Rx, FProperties.ellipse.Ry, VpW, VpH, rx, ry);
        Result := FloatRect(cx - rx, cy - ry, cx + rx, cy + ry);
      end;

    skLine:
      begin
        x1 := GetSizePx(FProperties.line.X1, VpW);
        y1 := GetSizePx(FProperties.line.Y1, VpH);
        x2 := GetSizePx(FProperties.line.X2, VpW);
        y2 := GetSizePx(FProperties.line.Y2, VpH);
        Result := FloatRect(Min(x1, x2), Min(y1, y2), Max(x1, x2), Max(y1, y2));
      end;

    skPolyline, skPolygon:
      begin
        if (FPolyPoints = nil) then
          exit;
        Result.TopLeft := FPolyPoints[0];
        Result.BottomRight := Result.TopLeft;
        First := False;
        for i := 1 to High(FPolyPoints) do
          ExpandPt(FPolyPoints[i]);
      end;

    skPath:
      begin
        if (FPathCommands.Count = 0) then
          exit;

        First := True;
        CurrPt := FloatPoint(0, 0);
        for i := 0 to FPathCommands.Count - 1 do
        begin
          Cmd := FPathCommands.Commands[i];
          case Cmd.Kind of
            pckMoveTo:
              begin
                ExpandPt(Cmd.MoveTo.P);
                CurrPt := Cmd.MoveTo.P;
              end;

            pckLineTo:
              begin
                ExpandPt(Cmd.LineTo.P);
                CurrPt := Cmd.LineTo.P;
              end;

            pckEllipticalArc:
              begin
                // Envelope covering arc bulge from both start and end points
                ExpandPt(FloatPoint(CurrPt.X - Cmd.Arc.RadiusX, CurrPt.Y - Cmd.Arc.RadiusY));
                ExpandPt(FloatPoint(CurrPt.X + Cmd.Arc.RadiusX, CurrPt.Y + Cmd.Arc.RadiusY));
                ExpandPt(FloatPoint(Cmd.Arc.EndPoint.X - Cmd.Arc.RadiusX, Cmd.Arc.EndPoint.Y - Cmd.Arc.RadiusY));
                ExpandPt(FloatPoint(Cmd.Arc.EndPoint.X + Cmd.Arc.RadiusX, Cmd.Arc.EndPoint.Y + Cmd.Arc.RadiusY));
                ExpandPt(Cmd.Arc.EndPoint);
                CurrPt := Cmd.Arc.EndPoint;
              end;

            pckCurveTo:
              begin
                ExpandPt(Cmd.CurveTo.C1);
                ExpandPt(Cmd.CurveTo.C2);
                ExpandPt(Cmd.CurveTo.P);
                CurrPt := Cmd.CurveTo.P;
              end;

            pckConicTo:
              begin
                ExpandPt(Cmd.ConicTo.P1);
                ExpandPt(Cmd.ConicTo.P);
                CurrPt := Cmd.ConicTo.P;
              end;
          end;
        end;
      end;

  end;

  // Cache the result
  FCachedViewport := AViewPort;
  FCachedObjectBoundingBox := Result;
end;


//------------------------------------------------------------------------------
//
//      TSvgDefsNode
//
//------------------------------------------------------------------------------
function TSvgDefsNode.GetElementTag: UTF8String;
begin
  Result := 'defs';
end;

function TSvgDefsNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;


//------------------------------------------------------------------------------
//
//      TSvgSymbolNode
//
//------------------------------------------------------------------------------
function TSvgSymbolNode.GetElementTag: UTF8String;
begin
  Result := 'symbol';
end;

function TSvgSymbolNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

constructor TSvgSymbolNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FOverflow := ofHidden;
  FX := TSvgLength.Create(0.0, suPx);
  FY := TSvgLength.Create(0.0, suPx);
  FWidth := TSvgLength.Create(suAuto);
  FHeight := TSvgLength.Create(suAuto);
  FViewBox.IsDefined := False;
  FPreserveAspectRatio := TSvgPreserveAspectRatio.Default;
end;

function TSvgSymbolNode.Clone(AParent: TSvgNode): TSvgNode;
var
  Instance: TSvgSymbolInstanceNode;
  SymbolClone: TSvgSymbolNode;
  i: Integer;
  UseNode: TSvgUseNode;
begin
  if AParent is TSvgUseNode then
  begin
    UseNode := TSvgUseNode(AParent);
    Instance := TSvgSymbolInstanceNode.Create(AParent);
    Instance.FCssClassName := FCssClassName;
    Instance.FStyleAttr := FStyleAttr;
    Instance.FTransform := FTransform;
    Instance.FDisplay := FDisplay;
    if (npVisibility in FSpecified) then
      Instance.Visible := FVisible;
    Instance.FMixBlendMode := FMixBlendMode;
    Instance.FIsolation := FIsolation;
    Instance.FOpacity := FOpacity;

    FFill.ApplySpecified(Instance.FFill);
    FStroke.ApplySpecified(Instance.FStroke);

    // Defer viewport and viewBox transform calculation to render/bounds time so
    // percentage lengths on <use> and <symbol> resolve against the active viewport.
    // Note: Instead of copying the symbol and use properties we just save pointers
    // to them. A bit dangerous...
    Instance.FUseNode := UseNode;
    Instance.FSymbolNode := Self;
(*
    Instance.FViewBox := FViewBox;
    Instance.FUseWidth := UseNode.Width;
    Instance.FUseHeight := UseNode.Height;
    Instance.FSymbolX := FX;
    Instance.FSymbolY := FY;
    Instance.FSymbolWidth := FWidth;
    Instance.FSymbolHeight := FHeight;
    Instance.FPreserveAspectRatio := FPreserveAspectRatio;
*)
    // <symbol> defaults to overflow:hidden per SVG spec.
    // FOverflow on the symbol node was set to ofHidden in Create().
    Instance.FOverflowHidden := (FOverflow = ofHidden) or (FOverflow = ofScroll);
    Instance.FClip := FClip;

    for i := 0 to Children.Count - 1 do
      Instance.AddChild(Children[i].Clone(Instance));

    Result := Instance;
  end else
  begin
    SymbolClone := TSvgSymbolNode.Create(AParent);
    SymbolClone.FCssClassName := FCssClassName;
    SymbolClone.FStyleAttr := FStyleAttr;
    SymbolClone.FTransform := FTransform;
    SymbolClone.FDisplay := FDisplay;
    if (npVisibility in FSpecified) then
      SymbolClone.Visible := FVisible;
    SymbolClone.FMixBlendMode := FMixBlendMode;
    SymbolClone.FIsolation := FIsolation;
    SymbolClone.FOpacity := FOpacity;
    SymbolClone.FOverflow := FOverflow;
    SymbolClone.FClip := FClip;
    SymbolClone.FX := FX;
    SymbolClone.FY := FY;
    SymbolClone.FWidth := FWidth;
    SymbolClone.FHeight := FHeight;
    SymbolClone.FViewBox := FViewBox;
    SymbolClone.FPreserveAspectRatio := FPreserveAspectRatio;

    FFill.ApplySpecified(SymbolClone.FFill);
    FStroke.ApplySpecified(SymbolClone.FStroke);

    for i := 0 to Children.Count - 1 do
      SymbolClone.AddChild(Children[i].Clone(SymbolClone));

    Result := SymbolClone;
  end;
end;

procedure TSvgSymbolNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrX:
      FX := TSvgLength.Parse(AValue);

    attrY:
      FY := TSvgLength.Parse(AValue);

    attrWidth:
      FWidth := TSvgLength.Parse(AValue);

    attrHeight:
      FHeight := TSvgLength.Parse(AValue);

    attrViewBox:
      FViewBox := TSvgViewBox.Parse(AValue);

    attrPreserveAspectRatio:
      FPreserveAspectRatio := TSvgPreserveAspectRatio.Parse(AValue);

  else
    inherited;
  end;
end;

function TSvgSymbolNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  if FViewBox.IsValid then
    Result := Result + Format(' (viewBox="%s %s %s %s")',
      [FloatToString(FViewBox.X), FloatToString(FViewBox.Y), FloatToString(FViewBox.Width), FloatToString(FViewBox.Height)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgSymbolInstanceNode
//
//------------------------------------------------------------------------------
function TSvgSymbolInstanceNode.GetIsRenderable: Boolean;
begin
  Result := True;
end;

function TSvgSymbolInstanceNode.Clone(AParent: TSvgNode): TSvgNode;
begin
  Result := inherited;
(*
  TSvgSymbolInstanceNode(Result).FViewBox := FViewBox;
  TSvgSymbolInstanceNode(Result).FPreserveAspectRatio := FPreserveAspectRatio;
  TSvgSymbolInstanceNode(Result).FUseWidth := FUseWidth;
  TSvgSymbolInstanceNode(Result).FUseHeight := FUseHeight;
  TSvgSymbolInstanceNode(Result).FSymbolX := FSymbolX;
  TSvgSymbolInstanceNode(Result).FSymbolY := FSymbolY;
  TSvgSymbolInstanceNode(Result).FSymbolWidth := FSymbolWidth;
  TSvgSymbolInstanceNode(Result).FSymbolHeight := FSymbolHeight;
*)
  TSvgSymbolInstanceNode(Result).FUseNode := FUseNode; // Cloning pointers... Not nice.
  TSvgSymbolInstanceNode(Result).FSymbolNode := FSymbolNode;
  TSvgSymbolInstanceNode(Result).FOverflowHidden := FOverflowHidden;
end;

procedure TSvgSymbolInstanceNode.ComputeViewport(const AParentViewport: TFloatRect;
  out AViewMat: TFloatMatrix; out ASymbolViewport: TFloatRect;
  out ATargetRect: TFloatRect; out AHasViewport: Boolean);
var
  X, Y, Width, Height: Single;
begin
  // <use> width/height override <symbol> width/height when specified (> 0)

  // 1. Resolve Width: <use> overrides <symbol> unless <use> is auto;
  //    if both are auto, <symbol> defaults to 100% of AParentViewport.Width.
  if (not FUseNode.Width.IsAuto) then
    Width := GetSizePx(FUseNode.Width, AParentViewport.Width)
  else
  if (not FSymbolNode.Width.IsAuto) then
    Width := GetSizePx(FSymbolNode.Width, AParentViewport.Width)
  else
    Width := AParentViewport.Width;

  // 2. Resolve Height: same rule against AParentViewport.Height
  if (not FUseNode.Height.IsAuto) then
    Height := GetSizePx(FUseNode.Height, AParentViewport.Height)
  else
  if (not FSymbolNode.Height.IsAuto) then
    Height := GetSizePx(FSymbolNode.Height, AParentViewport.Height)
  else
    Height := AParentViewport.Height;

  // 3. Zero or negative resolved width/height disables rendering (SVG 2 Sec 5.6)
  if (Width <= 0) or (Height <= 0) then
  begin
    ATargetRect := FloatRect(0, 0, 0, 0);
    AViewMat := IdentityMatrix;
    ASymbolViewport := FloatRect(0, 0, 0, 0);
    AHasViewport := False;
    Exit;
  end;

  X := GetSizePx(FSymbolNode.X, AParentViewport.Width);
  Y := GetSizePx(FSymbolNode.Y, AParentViewport.Height);

  ATargetRect := FloatRect(X, Y, X + Width, Y + Height);
  AHasViewport := True;

  if FSymbolNode.ViewBox.IsValid then
  begin
    // Target viewport rect in the symbol's coordinate space (after symbol's transform, before viewBox)
    AViewMat := FSymbolNode.ViewBox.GetTransform(ATargetRect, FSymbolNode.PreserveAspectRatio);
    // Children resolve percentage lengths against the viewBox coordinate space
    ASymbolViewport := FSymbolNode.ViewBox;
  end else
  begin
    // No viewBox, but an explicit size exists: establish a Width * Height viewport
    AViewMat := IdentityMatrix;
    if (X <> 0) or (Y <> 0) then
      TFloatMatrixHelper(AViewMat).Translate(X, Y);
    ASymbolViewport := FloatRect(0, 0, Width, Height);
  end;
end;

function TSvgSymbolInstanceNode.GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  ViewMat: TFloatMatrix;
  SymbolVp, TargetRect, Box: TFloatRect;
  HasVp: Boolean;
begin
  // Resolve viewport dynamically so percentage lengths and viewBox scaling are
  // reflected in the bounding box (FTransform only holds the symbol's own transform).
  ComputeViewport(AViewport, ViewMat, SymbolVp, TargetRect, HasVp);
  if HasVp then
    Box := inherited GetObjectBoundingBox(SymbolVp)
  else
    Box := inherited GetObjectBoundingBox(AViewport);

  if (Box.Right <= Box.Left) and (Box.Bottom <= Box.Top) then
    Exit(Box);

  if IsIdentityMatrix(ViewMat) then
    Exit(Box);

  Result := TFloatMatrixHelper(ViewMat).TransformRect(Box);
end;

function TSvgSymbolInstanceNode.GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  ViewMat: TFloatMatrix;
  SymbolVp, TargetRect, Box: TFloatRect;
  HasVp: Boolean;
begin
  ComputeViewport(AViewport, ViewMat, SymbolVp, TargetRect, HasVp);
  if HasVp then
    Box := inherited GetVisualBoundingBox(SymbolVp)
  else
    Box := inherited GetVisualBoundingBox(AViewport);

  if (Box.Right <= Box.Left) and (Box.Bottom <= Box.Top) then
    Exit(Box);

  if not IsIdentityMatrix(ViewMat) then
    Result := TFloatMatrixHelper(ViewMat).TransformRect(Box)
  else
    Result := Box;

  // When overflow is hidden, visual bounds cannot exceed the symbol's viewport rect
  if HasVp and FOverflowHidden then
    GR32.IntersectRect(Result, Result, TargetRect);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeMorphologyNode
//
//------------------------------------------------------------------------------
constructor TSvgFeMorphologyNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FOperator := moErode;
  FRadiusX := 0.0;
  FRadiusY := 0.0;
end;

function TSvgFeMorphologyNode.Clone(AParent: TSvgNode): TSvgNode;
var
  morphRes: TSvgFeMorphologyNode;
begin
  morphRes := TSvgFeMorphologyNode(inherited Clone(AParent));
  morphRes.FOperator := FOperator;
  morphRes.FRadiusX := FRadiusX;
  morphRes.FRadiusY := FRadiusY;
  Result := morphRes;
end;

procedure TSvgFeMorphologyNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
var
  Value: TValuePUtf8Char;
begin
  case AKeyword of
    attrOperator:
      FOperator := ParseSvgMorphologyOperator(AValue);

    attrRadius:
      begin
        Value := AValue;
        Value.Trim(sListSeparators);
        if Value.TryToFloat(FRadiusX, True) then
        begin
          Value.Trim(sListSeparators);
          if not Value.TryToFloat(FRadiusY, True) then
            FRadiusY := FRadiusX;
        end;
      end;
  else
    inherited;
  end;
end;

function TSvgFeMorphologyNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (operator=%s, radius=%s %s)',
    [MorphologyOperatorToString(FOperator), FloatToString(FRadiusX), FloatToString(FRadiusY)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeTurbulenceNode
//
//------------------------------------------------------------------------------
function TSvgFeTurbulenceNode.GetElementTag: UTF8String;
begin
  Result := 'feTurbulence';
end;

constructor TSvgFeTurbulenceNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FBaseFrequencyX := 0.0;
  FBaseFrequencyY := 0.0;
  FNumOctaves := 1;
  FSeed := 0.0;
  FStitchTiles := stNoStitch;
  FTurbulenceType := ttTurbulence;
end;

function TSvgFeTurbulenceNode.Clone(AParent: TSvgNode): TSvgNode;
var
  turbRes: TSvgFeTurbulenceNode;
begin
  turbRes := TSvgFeTurbulenceNode(inherited Clone(AParent));
  turbRes.FBaseFrequencyX := FBaseFrequencyX;
  turbRes.FBaseFrequencyY := FBaseFrequencyY;
  turbRes.FNumOctaves := FNumOctaves;
  turbRes.FSeed := FSeed;
  turbRes.FStitchTiles := FStitchTiles;
  turbRes.FTurbulenceType := FTurbulenceType;
  Result := turbRes;
end;

procedure TSvgFeTurbulenceNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
var
  Value: TValuePUtf8Char;
begin
  case AKeyword of
    attrBaseFrequency:
      begin
        Value := AValue;
        Value.Trim(sListSeparators);
        if Value.TryToFloat(FBaseFrequencyX, True) then
        begin
          Value.Trim(sListSeparators);
          if not Value.TryToFloat(FBaseFrequencyY, True) then
            FBaseFrequencyY := FBaseFrequencyX;
        end;
        if FBaseFrequencyX < 0 then
          FBaseFrequencyX := 0;
        if FBaseFrequencyY < 0 then
          FBaseFrequencyY := 0;
      end;

    attrNumOctaves:
      begin
        FNumOctaves := AValue.ToCardinal(0);
      end;

    attrSeed:
      AValue.TryToFloat(FSeed);

    attrStitchTiles:
      FStitchTiles := ParseSvgStitchTiles(AValue);

    attrType:
      FTurbulenceType := ParseSvgTurbulenceType(AValue);

  else
    inherited;
  end;
end;

function TSvgFeTurbulenceNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (type=%s, baseFrequency=%s %s, numOctaves=%d, seed=%s, stitchTiles=%s)',
    [TurbulenceTypeToString(FTurbulenceType), FloatToString(FBaseFrequencyX), FloatToString(FBaseFrequencyY),
     FNumOctaves, FloatToString(FSeed), StitchTilesToString(FStitchTiles)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeDisplacementMapNode
//
//------------------------------------------------------------------------------
function TSvgFeDisplacementMapNode.GetElementTag: UTF8String;
begin
  Result := 'feDisplacementMap';
end;

constructor TSvgFeDisplacementMapNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FScale := 0.0;
  FXChannelSelector := csA;
  FYChannelSelector := csA;
end;

function TSvgFeDisplacementMapNode.Clone(AParent: TSvgNode): TSvgNode;
var
  dispRes: TSvgFeDisplacementMapNode;
begin
  dispRes := TSvgFeDisplacementMapNode(inherited Clone(AParent));
  dispRes.FScale := FScale;
  dispRes.FXChannelSelector := FXChannelSelector;
  dispRes.FYChannelSelector := FYChannelSelector;
  Result := dispRes;
end;

procedure TSvgFeDisplacementMapNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrScale:
      AValue.TryToFloat(FScale);

    attrXChannelSelector:
      FXChannelSelector := ParseSvgChannelSelector(AValue);

    attrYChannelSelector:
      FYChannelSelector := ParseSvgChannelSelector(AValue);

  else
    inherited;
  end;
end;

function TSvgFeDisplacementMapNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (scale=%s, xChannelSelector=%s, yChannelSelector=%s)',
    [FloatToString(FScale), ChannelSelectorToString(FXChannelSelector), ChannelSelectorToString(FYChannelSelector)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeTileNode
//
//------------------------------------------------------------------------------
function TSvgFeTileNode.GetElementTag: UTF8String;
begin
  Result := 'fetile';
end;

function TSvgFeTileNode.Clone(AParent: TSvgNode): TSvgNode;
begin
  Result := TSvgFeTileNode(inherited Clone(AParent));
end;


//------------------------------------------------------------------------------
//
//      TSvgFeConvolveMatrixNode
//
//------------------------------------------------------------------------------
constructor TSvgFeConvolveMatrixNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FOrderX := 3;
  FOrderY := 3;
  FKernelMatrix := nil;
  FDivisor := 1.0;
  FHasDivisor := False;
  FBias := 0.0;
  FTargetX := 1;
  FHasTargetX := False;
  FTargetY := 1;
  FHasTargetY := False;
  FEdgeMode := emDuplicate;
  FKernelUnitLengthX := 1.0;
  FKernelUnitLengthY := 1.0;
  FPreserveAlpha := False;
end;

function TSvgFeConvolveMatrixNode.GetElementTag: UTF8String;
begin
  Result := 'feConvolveMatrix';
end;

function TSvgFeConvolveMatrixNode.GetEffectiveTargetX: Integer;
begin
  if FHasTargetX then
    Result := FTargetX
  else
    Result := FOrderX div 2;
end;

function TSvgFeConvolveMatrixNode.GetEffectiveTargetY: Integer;
begin
  if FHasTargetY then
    Result := FTargetY
  else
    Result := FOrderY div 2;
end;

function TSvgFeConvolveMatrixNode.GetEffectiveDivisor: Single;
var
  i: Integer;
  Sum: Double;
begin
  if FHasDivisor then
    Exit(FDivisor);

  Sum := 0.0;
  for i := 0 to High(FKernelMatrix) do
    Sum := Sum + FKernelMatrix[i];

  if Abs(Sum) < 1e-6 then
    Result := 1.0
  else
    Result := Sum;
end;

function TSvgFeConvolveMatrixNode.Clone(AParent: TSvgNode): TSvgNode;
var
  convRes: TSvgFeConvolveMatrixNode;
begin
  convRes := TSvgFeConvolveMatrixNode(inherited Clone(AParent));
  convRes.FOrderX := FOrderX;
  convRes.FOrderY := FOrderY;
  convRes.FKernelMatrix := Copy(FKernelMatrix);
  convRes.FDivisor := FDivisor;
  convRes.FHasDivisor := FHasDivisor;
  convRes.FBias := FBias;
  convRes.FTargetX := FTargetX;
  convRes.FHasTargetX := FHasTargetX;
  convRes.FTargetY := FTargetY;
  convRes.FHasTargetY := FHasTargetY;
  convRes.FEdgeMode := FEdgeMode;
  convRes.FKernelUnitLengthX := FKernelUnitLengthX;
  convRes.FKernelUnitLengthY := FKernelUnitLengthY;
  convRes.FPreserveAlpha := FPreserveAlpha;
  Result := convRes;
end;

procedure TSvgFeConvolveMatrixNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
var
  Values, Val1, Val2: TValuePUtf8Char;
begin
  case AKeyword of
    attrOrder:
      begin
        Values := AValue;
        Values.Trim;
        Val1 := Values.Split(sListSeparators, True);
        if Val1.Len > 0 then
        begin
          FOrderX := Val1.ToCardinal(3);
          Val2 := Values.Split(sListSeparators, True);
          if Val2.Len > 0 then
            FOrderY := Val2.ToCardinal(FOrderX)
          else
            FOrderY := FOrderX;
        end;
        if FOrderX < 1 then FOrderX := 1;
        if FOrderY < 1 then FOrderY := 1;
      end;

    attrKernelMatrix:
      FKernelMatrix := ParseFloatArray(AValue);

    attrDivisor:
      begin
        if AValue.TryToFloat(FDivisor) then
          FHasDivisor := True;
      end;

    attrBias:
      AValue.TryToFloat(FBias);

    attrTargetX:
      begin
        FTargetX := AValue.ToCardinal(FOrderX div 2);
        FHasTargetX := True;
      end;

    attrTargetY:
      begin
        FTargetY := AValue.ToCardinal(FOrderY div 2);
        FHasTargetY := True;
      end;

    attrEdgeMode:
      FEdgeMode := ParseSvgEdgeMode(AValue);

    attrKernelUnitLength:
      begin
        Values := AValue;
        Values.Trim(sListSeparators);
        if Values.TryToFloat(FKernelUnitLengthX, True) then
        begin
          Values.Trim(sListSeparators);
          if not Values.TryToFloat(FKernelUnitLengthY, True) then
            FKernelUnitLengthY := FKernelUnitLengthX;
        end;
      end;

    attrPreserveAlpha:
      FPreserveAlpha := AValue.ToBoolean;
  else
    inherited;
  end;
end;

function TSvgFeConvolveMatrixNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (order=%d %d, edgeMode=%s, preserveAlpha=%s)',
    [FOrderX, FOrderY, EdgeModeToString(FEdgeMode), BoolToStr(FPreserveAlpha, True)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgFeImageNode
//
//------------------------------------------------------------------------------
constructor TSvgFeImageNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FPreserveAspectRatio := TSvgPreserveAspectRatio.Default;
end;

function TSvgFeImageNode.Clone(AParent: TSvgNode): TSvgNode;
begin
  Result := TSvgFeImageNode(inherited Clone(AParent));
  TSvgFeImageNode(Result).FHref := FHref;
  TSvgFeImageNode(Result).FPreserveAspectRatio := FPreserveAspectRatio;
  TSvgFeImageNode(Result).FResolvedTargetNode := FResolvedTargetNode;
end;

procedure TSvgFeImageNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrHref, attrXLinkHref, attrSrc:
      FHref := UTF8Tools.Trim(AValue.ToUtf8);

    attrPreserveAspectRatio:
      FPreserveAspectRatio := TSvgPreserveAspectRatio.Parse(AValue);
  else
    inherited;
  end;
end;

procedure TSvgFeImageNode.ResolveFilterNode(NamedResults: TSvgFilterPrimitiveNode.TNamedResults; ADefault: TSvgFilterInputKind);
var
  ID: TValuePUtf8Char;
begin
  inherited;

  if (Href <> '') then
  begin
    ID := ExtractUrlID(Href);
    ResolvedTargetNode := FindNodeByID(ID);
  end;
end;

function TSvgFeImageNode.GetElementTag: UTF8String;
begin
  Result := 'feImage';
end;

function TSvgFeImageNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  if FHref <> '' then
    Result := Result + Format(' (href="%s")', [FHref]);
end;


//------------------------------------------------------------------------------
//
//      TSvgLightNode / Light Source Implementations
//
//------------------------------------------------------------------------------
function TSvgLightNode.GetIsRenderable: Boolean;
begin
  Result := False;
end;

// TSvgFeDistantLightNode
constructor TSvgFeDistantLightNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FAzimuth := 0.0;
  FElevation := 0.0;
end;

function TSvgFeDistantLightNode.GetElementTag: UTF8String;
begin
  Result := 'feDistantLight';
end;

function TSvgFeDistantLightNode.Clone(AParent: TSvgNode): TSvgNode;
var
  dlRes: TSvgFeDistantLightNode;
begin
  dlRes := TSvgFeDistantLightNode(inherited Clone(AParent));
  dlRes.FAzimuth := FAzimuth;
  dlRes.FElevation := FElevation;
  Result := dlRes;
end;

procedure TSvgFeDistantLightNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrAzimuth:
      AValue.TryToFloat(FAzimuth);

    attrElevation:
      AValue.TryToFloat(FElevation);
  else
    inherited;
  end;
end;

function TSvgFeDistantLightNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (azimuth=%s, elevation=%s)',
    [FloatToString(FAzimuth), FloatToString(FElevation)]);
end;

// TSvgFePointLightNode
constructor TSvgFePointLightNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FX := 0.0;
  FY := 0.0;
  FZ := 0.0;
end;

function TSvgFePointLightNode.GetElementTag: UTF8String;
begin
  Result := 'fePointLight';
end;

function TSvgFePointLightNode.Clone(AParent: TSvgNode): TSvgNode;
var
  plRes: TSvgFePointLightNode;
begin
  plRes := TSvgFePointLightNode(inherited Clone(AParent));
  plRes.FX := FX;
  plRes.FY := FY;
  plRes.FZ := FZ;
  Result := plRes;
end;

procedure TSvgFePointLightNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrX:
      AValue.TryToFloat(FX);

    attrY:
      AValue.TryToFloat(FY);

    attrZ:
      AValue.TryToFloat(FZ);
  else
    inherited;
  end;
end;

function TSvgFePointLightNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (x=%s, y=%s, z=%s)',
    [FloatToString(FX), FloatToString(FY), FloatToString(FZ)]);
end;

// TSvgFeSpotLightNode
constructor TSvgFeSpotLightNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FX := 0.0;
  FY := 0.0;
  FZ := 0.0;
  FPointsAtX := 0.0;
  FPointsAtY := 0.0;
  FPointsAtZ := 0.0;
  FSpecularExponent := 1.0;
  FLimitingConeAngle := 90.0;
  FHasLimitingConeAngle := False;
end;

function TSvgFeSpotLightNode.GetElementTag: UTF8String;
begin
  Result := 'feSpotLight';
end;

function TSvgFeSpotLightNode.Clone(AParent: TSvgNode): TSvgNode;
var
  slRes: TSvgFeSpotLightNode;
begin
  slRes := TSvgFeSpotLightNode(inherited Clone(AParent));
  slRes.FX := FX;
  slRes.FY := FY;
  slRes.FZ := FZ;
  slRes.FPointsAtX := FPointsAtX;
  slRes.FPointsAtY := FPointsAtY;
  slRes.FPointsAtZ := FPointsAtZ;
  slRes.FSpecularExponent := FSpecularExponent;
  slRes.FLimitingConeAngle := FLimitingConeAngle;
  slRes.FHasLimitingConeAngle := FHasLimitingConeAngle;
  Result := slRes;
end;

procedure TSvgFeSpotLightNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrX:
      AValue.TryToFloat(FX);

    attrY:
      AValue.TryToFloat(FY);

    attrZ:
      AValue.TryToFloat(FZ);

    attrPointsAtX:
      AValue.TryToFloat(FPointsAtX);

    attrPointsAtY:
      AValue.TryToFloat(FPointsAtY);

    attrPointsAtZ:
      AValue.TryToFloat(FPointsAtZ);

    attrSpecularExponent:
      AValue.TryToFloat(FSpecularExponent);

    attrLimitingConeAngle:
      begin
        AValue.TryToFloat(FLimitingConeAngle);
        FHasLimitingConeAngle := True;
      end;
  else
    inherited;
  end;
end;

function TSvgFeSpotLightNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (x=%s, y=%s, z=%s, pointsAtX=%s, pointsAtY=%s, pointsAtZ=%s, specularExponent=%s)',
    [FloatToString(FX), FloatToString(FY), FloatToString(FZ),
     FloatToString(FPointsAtX), FloatToString(FPointsAtY), FloatToString(FPointsAtZ),
     FloatToString(FSpecularExponent)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgLightingFilterNode Implementations
//
//------------------------------------------------------------------------------
constructor TSvgLightingFilterNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FSurfaceScale := 1.0;
  FLightingColor := TSvgColor.Create(clWhite32);
  FKernelUnitLengthX := 1.0;
  FKernelUnitLengthY := 1.0;
end;

function TSvgLightingFilterNode.GetLightNode: TSvgLightNode;
var
  i: Integer;
begin
  for i := 0 to Children.Count - 1 do
  begin
    if Children[i] is TSvgLightNode then
      Exit(TSvgLightNode(Children[i]));
  end;
  Result := nil;
end;

function TSvgLightingFilterNode.Clone(AParent: TSvgNode): TSvgNode;
var
  lfRes: TSvgLightingFilterNode;
begin
  lfRes := TSvgLightingFilterNode(inherited Clone(AParent));
  lfRes.FSurfaceScale := FSurfaceScale;
  lfRes.FLightingColor := FLightingColor;
  lfRes.FKernelUnitLengthX := FKernelUnitLengthX;
  lfRes.FKernelUnitLengthY := FKernelUnitLengthY;
  Result := lfRes;
end;

procedure TSvgLightingFilterNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
var
  Values, Val1, Val2: TValuePUtf8Char;
begin
  case AKeyword of
    attrSurfaceScale:
      AValue.TryToFloat(FSurfaceScale);

    attrLightingColor:
      FLightingColor := TSvgColor.Parse(AValue);

    attrKernelUnitLength:
      begin
        Values := AValue;
        Values.Trim;
        Val1 := Values.Split(sListSeparators, True);
        if Val1.Len > 0 then
        begin
          Val1.TryToFloat(FKernelUnitLengthX);
          Val2 := Values.Split(sListSeparators, True);
          if Val2.Len > 0 then
            Val2.TryToFloat(FKernelUnitLengthY)
          else
            FKernelUnitLengthY := FKernelUnitLengthX;
        end;
      end;
  else
    inherited;
  end;
end;

function TSvgLightingFilterNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (surfaceScale=%s, lighting-color=%s)',
    [FloatToString(FSurfaceScale), SvgColorToString(FLightingColor)]);
end;

// TSvgFeDiffuseLightingNode
constructor TSvgFeDiffuseLightingNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FDiffuseConstant := 1.0;
end;

function TSvgFeDiffuseLightingNode.GetElementTag: UTF8String;
begin
  Result := 'feDiffuseLighting';
end;

function TSvgFeDiffuseLightingNode.Clone(AParent: TSvgNode): TSvgNode;
var
  diffRes: TSvgFeDiffuseLightingNode;
begin
  diffRes := TSvgFeDiffuseLightingNode(inherited Clone(AParent));
  diffRes.FDiffuseConstant := FDiffuseConstant;
  Result := diffRes;
end;

procedure TSvgFeDiffuseLightingNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrDiffuseConstant:
      AValue.TryToFloat(FDiffuseConstant);
  else
    inherited ParseAttribute(AKeyword, AValue, AFromCss);
  end;
end;

function TSvgFeDiffuseLightingNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (diffuseConstant=%s)', [FloatToString(FDiffuseConstant)]);
end;

// TSvgFeSpecularLightingNode
constructor TSvgFeSpecularLightingNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FSpecularConstant := 1.0;
  FSpecularExponent := 1.0;
end;

function TSvgFeSpecularLightingNode.GetElementTag: UTF8String;
begin
  Result := 'feSpecularLighting';
end;

function TSvgFeSpecularLightingNode.Clone(AParent: TSvgNode): TSvgNode;
var
  specRes: TSvgFeSpecularLightingNode;
begin
  specRes := TSvgFeSpecularLightingNode(inherited Clone(AParent));
  specRes.FSpecularConstant := FSpecularConstant;
  specRes.FSpecularExponent := FSpecularExponent;
  Result := specRes;
end;

procedure TSvgFeSpecularLightingNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrSpecularConstant:
      AValue.TryToFloat(FSpecularConstant);

    attrSpecularExponent:
      AValue.TryToFloat(FSpecularExponent);
  else
    inherited ParseAttribute(AKeyword, AValue, AFromCss);
  end;
end;

function TSvgFeSpecularLightingNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent) + Format(' (specularConstant=%s, specularExponent=%s)',
    [FloatToString(FSpecularConstant), FloatToString(FSpecularExponent)]);
end;


//------------------------------------------------------------------------------
//
//      TSvgUseNode
//
//------------------------------------------------------------------------------
constructor TSvgUseNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FHref := '';
  FX := TSvgLength.Create(0.0, suPx);
  FY := TSvgLength.Create(0.0, suPx);
  FWidth := TSvgLength.Create(suAuto);
  FHeight := TSvgLength.Create(suAuto);
end;

function TSvgUseNode.CanCull: boolean;
begin
  Result := False;
end;

function TSvgUseNode.GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  dx, dy: Single;
begin
  Result := inherited GetObjectBoundingBox(AViewport);
  if (Result.Right <= Result.Left) and (Result.Bottom <= Result.Top) then
    Exit;
  // Apply <use> x/y offset in the parent viewport's coordinate space
  dx := GetSizePx(FX, AViewport.Width);
  dy := GetSizePx(FY, AViewport.Height);
  if (dx <> 0) or (dy <> 0) then
    GR32.OffsetRect(Result, dx, dy);
end;

function TSvgUseNode.GetVisualBoundingBox(const AViewport: TFloatRect): TFloatRect;
var
  dx, dy: Single;
begin
  Result := inherited GetVisualBoundingBox(AViewport);
  if (Result.Right <= Result.Left) and (Result.Bottom <= Result.Top) then
    Exit;
  // Apply <use> x/y offset in the parent viewport's coordinate space
  dx := GetSizePx(FX, AViewport.Width);
  dy := GetSizePx(FY, AViewport.Height);
  if (dx <> 0) or (dy <> 0) then
    GR32.OffsetRect(Result, dx, dy);
end;

function TSvgUseNode.Clone(AParent: TSvgNode): TSvgNode;
var
  useRes: TSvgUseNode;
begin
  useRes := TSvgUseNode(inherited Clone(AParent));
  useRes.FHref := FHref;
  useRes.FX := FX;
  useRes.FY := FY;
  useRes.FWidth := FWidth;
  useRes.FHeight := FHeight;
  Result := useRes;
end;

function TSvgUseNode.GetElementTag: UTF8String;
begin
  Result := 'use';
end;

function TSvgUseNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  if FHref <> '' then
    Result := Result + Format(' (href="%s")', [FHref]);
end;

procedure TSvgUseNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrHref, attrXLinkHref:
      FHref := AValue.ToUtf8;

    attrX:
      FX := TSvgLength.Parse(AValue);

    attrY:
      FY := TSvgLength.Parse(AValue);

    attrWidth:
      FWidth := TSvgLength.Parse(AValue);

    attrHeight:
      FHeight := TSvgLength.Parse(AValue);
  else
    inherited;
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgImageNode
//
//------------------------------------------------------------------------------
constructor TSvgImageNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FOverflow := ofHidden;
  FX := TSvgLength.Create(0.0, suPx);
  FY := TSvgLength.Create(0.0, suPx);
  FWidth := TSvgLength.Create(suAuto);//(0.0, suPx);
  FHeight := TSvgLength.Create(suAuto);//(0.0, suPx);
  FPreserveAspectRatio := TSvgPreserveAspectRatio.Default;
end;

function TSvgImageNode.Clone(AParent: TSvgNode): TSvgNode;
begin
  Result := TSvgImageNode(inherited Clone(AParent));
  TSvgImageNode(Result).FX := FX;
  TSvgImageNode(Result).FY := FY;
  TSvgImageNode(Result).FWidth := FWidth;
  TSvgImageNode(Result).FHeight := FHeight;
  TSvgImageNode(Result).FHref := FHref;
  TSvgImageNode(Result).FPreserveAspectRatio := FPreserveAspectRatio;
  if (FResolvedTargetNode <> nil) then
    TSvgImageNode(Result).FResolvedTargetNode := FResolvedTargetNode.Clone(Result);
end;

procedure TSvgImageNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrX:
      FX := TSvgLength.Parse(AValue);

    attrY:
      FY := TSvgLength.Parse(AValue);

    attrWidth:
      FWidth := TSvgLength.Parse(AValue);

    attrHeight:
      FHeight := TSvgLength.Parse(AValue);

    attrHref, attrXLinkHref, attrSrc:
      FHref := UTF8Tools.Trim(AValue.ToUtf8);

    attrPreserveAspectRatio:
      FPreserveAspectRatio := TSvgPreserveAspectRatio.Parse(AValue);
  else
    inherited;
  end;
end;

procedure TSvgImageNode.SetResolvedTargetNode(const Value: TSvgNode);
begin
  if (FResolvedTargetNode = Value) then
    exit;
  FResolvedTargetNode.Free;
  FResolvedTargetNode := Value;
end;

function TSvgImageNode.GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect;
begin
  Result.Left := GetSizePx(FX, AViewport.Width);
  Result.Top := GetSizePx(FY, AViewport.Height);
  // TODO : For TSvgLength.IsAuto we should resolve to the intrinsic image dimensions,
  // but we can't because they aren't known by the node. We would need to pass them
  // to GetObjectBoundingBox in order to fully support TSvgLength.IsAuto here.
  if (FWidth.IsAuto) then
    Result.Right := Result.Left + AViewport.Width // Should be Image.Width
  else
    Result.Right := Result.Left + GetSizePx(FWidth, AViewport.Width);
  if (FHeight.IsAuto) then
    Result.Bottom := Result.Top + AViewport.Height // Should be Image.Height
  else
    Result.Bottom := Result.Top + GetSizePx(FHeight, AViewport.Height);
end;

function TSvgImageNode.GetElementTag: UTF8String;
begin
  Result := 'image';
end;

destructor TSvgImageNode.Destroy;
begin
  FResolvedTargetNode.Free;
  inherited;
end;

function TSvgImageNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  Result := Result + Format(' (x=%s, y=%s, width=%s, height=%s)',
    [SvgLengthToString(FX), SvgLengthToString(FY), SvgLengthToString(FWidth), SvgLengthToString(FHeight)]);
  if FHref <> '' then
    Result := Result + Format(' (href="%s")', [FHref]);
end;


//------------------------------------------------------------------------------
//
//      TSvgTextNode
//
//------------------------------------------------------------------------------
function TSvgTextNode.GetElementTag: UTF8String;
begin
  Result := 'text';
end;

function TSvgTextNode.HandlesOwnOffscreen: Boolean;
begin
  // RenderTextNode collects exact glyph-outline geometry to compute true
  // objectBoundingBox and ROI bounds before allocating any offscreen surface.
  Result := True;
end;

function TSvgTextNode.IsTextRoot: Boolean;
begin
  Result := True;
end;


//------------------------------------------------------------------------------
//
//      TSvgTSpanNode
//
//------------------------------------------------------------------------------
function TSvgTSpanNode.GetElementTag: UTF8String;
begin
  Result := 'tspan';
end;


//------------------------------------------------------------------------------
//
//      TSvgTextAreaNode
//
//------------------------------------------------------------------------------
constructor TSvgTextAreaNode.Create(AParent: TSvgNode);
begin
  inherited Create(AParent);
  FOverflow := ofHidden;
  FWidth := TSvgLength.Create(100.0, suPercent);
  FHeight := TSvgLength.Create(100.0, suPercent);
end;

function TSvgTextAreaNode.Clone(AParent: TSvgNode): TSvgNode;
begin
  Result := TSvgTextAreaNode(inherited Clone(AParent));
  TSvgTextAreaNode(Result).FWidth := FWidth;
  TSvgTextAreaNode(Result).FHeight := FHeight;
end;

procedure TSvgTextAreaNode.ParseAttribute(AKeyword: TSvgAttributeKeyword; const AValue: TValuePUtf8Char; AFromCss: Boolean);
begin
  case AKeyword of
    attrWidth:
      FWidth := TSvgLength.Parse(AValue);

    attrHeight:
      FHeight := TSvgLength.Parse(AValue);
  else
    inherited;
  end;
end;

function TSvgTextAreaNode.GetObjectBoundingBox(const AViewport: TFloatRect): TFloatRect;
begin
  Result.Left := GetSizePx(X, AViewport.Width);
  Result.Top := GetSizePx(Y, AViewport.Height);
  Result.Right := Result.Left + GetSizePx(FWidth, AViewport.Width);
  Result.Bottom := Result.Top + GetSizePx(FHeight, AViewport.Height);
end;

function TSvgTextAreaNode.GetElementTag: UTF8String;
begin
  Result := 'textarea';
end;

function TSvgTextAreaNode.IsTextRoot: Boolean;
begin
  Result := True;
end;

function TSvgTextAreaNode.DumpNode(Indent: Integer): string;
begin
  Result := inherited DumpNode(Indent);
  Result := Result + Format(' (width=%s, height=%s)',
    [SvgLengthToString(FWidth), SvgLengthToString(FHeight)]);
end;


//------------------------------------------------------------------------------
//
//      Misc. vector parsers
//
//------------------------------------------------------------------------------
function ParseFloatArray(Values: TValuePUtf8Char): TArrayOfFloat;
var
  Count: Integer;
  Val: Single;
begin
  Values.Trim;

  if (Values.Len = 0) or (Values.CompareText('none')) then
    Exit(nil);

  Count := 0;
  SetLength(Result, 8);

  while (Values.Len > 0) do
  begin
    Values.Trim(sListSeparators);
    if (not Values.TryToFloat(Val, True)) then
      break;

    if (Count > High(Result)) then
      SetLength(Result, Length(Result) * 2);

    Result[Count] := Val;
    Inc(Count);
  end;

  SetLength(Result, Count);
end;

function ParseLengthArray(Values: TValuePUtf8Char): TArrayOfSvgLength;
var
  Count: Integer;
  LengthValue: TSvgLength;
  Len: PtrInt;
begin
  Values.Trim;

  if (Values.Len = 0) or (Values.CompareText('none')) then
    Exit(nil);

  Count := 0;
  SetLength(Result, 8);

  while (Values.Len > 0) do
  begin
    Values.Trim(sListSeparators);
    if (Values.Len = 0) then
      break;

    Len := Values.Len;
    LengthValue := TSvgLength.ParseAndSkip(Values);
    if (Len = Values.Len) then
      break; // Avoid infinite loop on invalid input

    if (Count > High(Result)) then
      SetLength(Result, Length(Result) * 2);

    Result[Count] := LengthValue;
    Inc(Count);
  end;

  SetLength(Result, Count);
end;

//------------------------------------------------------------------------------

function ParseStrokeDashArray(Values: TValuePUtf8Char): TArrayOfSvgLength;
var
  Count: Integer;
  LengthValue: TSvgLength;
  Len: PtrInt;
  i: integer;
begin
  Result := nil;

  Values.Trim;
  if (Values.Len = 0) or Values.CompareText('none') then
    Exit;

  Count := 0;
  SetLength(Result, 8);

  while (Values.Len > 0) do
  begin
    Values.Trim(sListSeparators);
    if (Values.Len = 0) then
      break;

    Len := Values.Len;
    LengthValue := TSvgLength.ParseAndSkip(Values);
    if (Len = Values.Len) then
      break;

    if (Count > High(Result)) then
      SetLength(Result, Length(Result) * 2);
    Result[Count] := LengthValue;
    Inc(count);
  end;

  if (Count = 0) then
    Exit;

  // Per W3C SVG 1.1 Specification Section 11.4:
  // If an odd number of values is provided, then the list of values is repeated to yield an even number of values.
  if Odd(count) then
  begin
    SetLength(Result, Count * 2);
    for i := 0 to Count - 1 do
      Result[Count + i] := Result[i];
  end else
    SetLength(Result, Count);
end;


//------------------------------------------------------------------------------
//
//      Angle Value Parser
//
//------------------------------------------------------------------------------
function TryParseSvgAngle(var AValue: TValuePUtf8Char; out Value: Single; Skip: boolean): boolean;
var
  AngleUnit: TValuePUtf8Char;
begin
  Result := False;
  Value := 0.0;
  if (AValue.Len = 0) then
    Exit;

  // Get value
  if (not AValue.TryToFloat(Value, True)) then
    exit;

  // Isolate unit
  AngleUnit := AValue.Split(sListSeparators, True);

  // Value without a unit is illegal according to the specs, but we'll allow it.
  // - Firefox:         Allow
  // - Chromium Blink:  Allow
  // - Inkscape:        Disallow
  // - resvg:           Mostly allow. A few (5-6) resvg test cases only pass if
  //                    we disallow, but a lot more (20-30) then fail. Strange.
  if (AngleUnit.Len = 0) then
    Exit(True);

  case AngleUnit.Text^ of
    'd':
      if AngleUnit.CompareText('deg') then
        Result := True;

    'r':
      if AngleUnit.CompareText('rad') then
      begin
        Result := True;
        Value := RadToDeg(Value);
      end;

    't':
      if AngleUnit.CompareText('turn') then
      begin
        Result := True;
        Value := Value * 360.0;
      end;

    'g':
      if AngleUnit.CompareText('grad') then
      begin
        Result := True;
        Value := Value * 0.9;
      end;
  end;
end;

function ParseSvgAngle(const AValue: TValuePUtf8Char): Single;
var
  Val: TValuePUtf8Char;
begin
  Val := AValue;
  if not TryParseSvgAngle(Val, Result, False) then
    Result := 0.0;
end;


//------------------------------------------------------------------------------
//
//      Transform Parser
//
//------------------------------------------------------------------------------
{$if defined(UNIT_TEST)}
function ParseSvgTransform(const AValue: UTF8String): TFloatMatrix; overload;
begin
   Result := ParseSvgTransform(TValuePUtf8Char.FromString(AValue));
end;
{$ifend}

function ParseSvgTransform(AValue: TValuePUtf8Char): TFloatMatrix;
type
  TParamValues = array[0..5] of Single;

  function ExtractParams(Params: TValuePUtf8Char; var ParamValues: TParamValues; MaxCount: integer; FirstIsAngle: boolean = False): integer;
  var
    Float: Single;
  begin
    Result := 0;
    while (Params.Len > 0) and (Result <= High(ParamValues)) and (Result < MaxCount) do
    begin
      Params.Trim(sListSeparators);

      if (Result = 0) and (FirstIsAngle) then
      begin
        if (not TryParseSvgAngle(Params, Float, True)) then
          break;
      end else
      if (not Params.TryToFloat(Float, True)) then
        break;

      ParamValues[Result] := Float;
      Inc(Result);
    end;
  end;

var
  Command: TValuePUtf8Char;
  Params: TValuePUtf8Char;
  ParamValues: TParamValues;
  Count: integer;
  Matrix: TFloatMatrixHelper;
begin
  Result := IdentityMatrix;
  AValue.Trim;

  while (AValue.Len > 0) do
  begin
    AValue.Trim(sListSeparators);
    if (AValue.Len = 0) then
      Break;

    Command := AValue;
    if (not AValue.SkipUntil(['('], False)) then
      break;
    Command.Len := Command.Len - AValue.Len;
    Command.TrimEnd;

    AValue.Skip; // Skip '('
    AValue.Trim;

    Params := AValue;
    if (not AValue.SkipUntil([')'], False)) then
      break;
    Params.Len := Params.Len - AValue.Len;

    AValue.Skip; // Skip ')'

    Matrix.Matrix := IdentityMatrix;

    (*
      Transform functions
      https://developer.mozilla.org/en-US/docs/Web/SVG/Reference/Attribute/transform#transform_functions

        matrix(<a> <b> <c> <d> <e> <f>)
        translate(<x> [<y>])
        scale(<x> [<y>])
        rotate(<a> [<x> <y>])
        skewX(<a>)
        skewY(<a>)
    *)

    case Command.Len of
      5:
        if Command.CompareText('scale') then
        begin
          // Syntax: scale(<x> [<y>])
          Count := ExtractParams(Params, ParamValues, 2);

          if (Count >= 2) then
            Matrix.Scale(ParamValues[0], ParamValues[1])
          else
          if (Count = 1) then
            Matrix.Scale(ParamValues[0], ParamValues[0]);
        end else
        if Command.CompareText('skewx') then
        begin
          // Syntax: skewX(<a>)
          Count := ExtractParams(Params, ParamValues, 1, True);

          if (Count >= 1) then
            Matrix.Skew(Tan(DegToRad(ParamValues[0])), 0);
        end else
        if Command.CompareText('skewy') then
        begin
          // Syntax: skewY(<a>)
          Count := ExtractParams(Params, ParamValues, 1, True);

          if (Count >= 1) then
            Matrix.Skew(0, Tan(DegToRad(ParamValues[0])));
        end;

      6:
        if Command.CompareText('rotate') then
        begin
          // Syntax: rotate(<a> [<x> <y>])
          Count := ExtractParams(Params, ParamValues, 3, True);

          if (Count >= 3) then
            Matrix.Rotate(ParamValues[1], ParamValues[2], ParamValues[0])
          else
          if (Count >= 1) then
            Matrix.Rotate(ParamValues[0]);
        end else
        if Command.CompareText('matrix') then
        begin
          // Syntax: matrix(<a> <b> <c> <d> <e> <f>)
          Count := ExtractParams(Params, ParamValues, 6);

          if (Count >= 6) then
          begin
            Matrix.Matrix[0, 0] := ParamValues[0];
            Matrix.Matrix[0, 1] := ParamValues[1];
            Matrix.Matrix[0, 2] := 0;
            Matrix.Matrix[1, 0] := ParamValues[2];
            Matrix.Matrix[1, 1] := ParamValues[3];
            Matrix.Matrix[1, 2] := 0;
            Matrix.Matrix[2, 0] := ParamValues[4];
            Matrix.Matrix[2, 1] := ParamValues[5];
            Matrix.Matrix[2, 2] := 1;
          end;
        end;
    else
      if Command.CompareText('translate') then
      begin
          // Syntax: translate(<x> [<y>])
          Count := ExtractParams(Params, ParamValues, 2);

        if (Count >= 2) then
          Matrix.Translate(ParamValues[0], ParamValues[1])
        else
        if (Count = 1) then
          Matrix.Translate(ParamValues[0], 0);
      end
    end;

    // In SVG, transform functions in a transform list are applied right-to-left (innermost to outermost).
    // Pre-multiplying Matrix onto Result achieves the correct right-to-left evaluation order.
 {$if (not defined(FPC)) and (CompilerVersion = 37.0) and defined(TARGET_X86)}
    // Work around "F2084 Internal Error: C2802" in Delphi 13, 32-bit, release
    Result := Mult(Result, Matrix.Matrix);
{$else}
    TFloatMatrixHelper(Result) := Matrix * Result;
{$ifend}
  end;
end;

//------------------------------------------------------------------------------

{$if defined(UNIT_TEST)}
function ParsePolylinePath(const AValues: string; AClosed: Boolean): TArrayOfArrayOfFloatPoint;
begin
  Result := [ParsePolylinePath(TValuePUtf8Char.FromString(UTF8String(AValues)), AClosed)];
end;
{$ifend}

function ParsePolylinePath(AValues: TValuePUtf8Char; AClosed: Boolean): TArrayOfFloatPoint;
var
  Count: integer;
  Point: TFloatPoint;
begin
  Count := 0;
  SetLength(Result, 16);

  while (AValues.Len > 0) do
  begin
    AValues.Trim(sListSeparators);
    if (not AValues.TryToFloat(Point.X, True)) then
      break;

    AValues.Trim(sListSeparators);
    if (not AValues.TryToFloat(Point.Y, True)) then
      break;

    if (Count > High(Result)) then
      SetLength(Result, Length(Result) * 2);

    Result[Count] := Point;
    Inc(Count);
  end;

  if (Count < 2) then
    Exit(nil);

  if (AClosed) then
  begin
    Inc(Count);
    if (Count > Length(Result)) then
      SetLength(Result, Count);
    Result[Count-1] := Result[0];
  end;
  SetLength(Result, Count);
end;


//------------------------------------------------------------------------------
//
//      XML Parsing
//
//------------------------------------------------------------------------------
function ParseSvgXml(AText: TValuePUtf8Char; var AErrorMessage: string): TSvgDocumentNode;
var
  cssStyleSheet: TSvgCssStyleSheet;

  procedure ParseStopStyle(AParentNode: TSvgNode; AStyle: TValuePUtf8Char; var AColor: TSvgColor; var AOpacity: Single; var AElementColor: TSvgColor);
  var
    n: Single;
    OneProp: TValuePUtf8Char;
  begin
    OneProp := AStyle.Split(';', True);
    OneProp.Trim; // Trim spaces after ';'

    while (OneProp.Len > 0) do
    begin
      if OneProp.StartsText('stop-color:', True) then
      begin
        OneProp.Trim;
        OneProp.TrimEnd;
        if OneProp.CompareText('inherit') then
          AColor := AParentNode.StopColor
        else
          AColor := TSvgColor.Parse(OneProp);
      end else
      if OneProp.StartsText('stop-opacity:', True) then
      begin
        if (OneProp.TryToPercent(n)) then
          AOpacity := EnsureRange(n, 0.0, 1.0);
      end else
      if OneProp.StartsText('color:', True) then
      begin
        OneProp.Trim;
        OneProp.TrimEnd;
        if OneProp.CompareText('inherit') then
          AElementColor := TSvgColor.Unset
        else
          AElementColor := TSvgColor.Parse(OneProp);
      end;

      // Move on to the next property
      OneProp := AStyle.Split(';', True);
      OneProp.Trim;
    end;
  end;

  procedure ParseAttributes(ANode: TSvgNode; var AParser: TXmlParser);
  var
    Value: TValuePUtf8Char;
    Utf8: RawUtf8;
    Keyword: TSvgAttributeKeyword;
  begin
    while AParser.ParseNext = xtAttribute do
    begin
      if not SvgAttributeKeywordDictionary.Lookup(AParser.Name, Keyword) then
        continue;

      if IsUtf8(AParser) and TryValueToUtf8(AParser, Utf8) then
      begin
        Value.Text := PAnsiChar(Utf8);
        Value.Len := Length(Utf8);
        ANode.ParseAttribute(Keyword, Value);
      end else
        ANode.ParseAttribute(Keyword, TValuePUtf8Char(AParser.Value));
    end;
  end;

  function ParseSubtree(var AParser: TXmlParser; AParent: TSvgNode): TSvgNode;
  var
    tagKeyword: TSvgTagKeyword;
    StopTag: TSvgStopTagKeyword;
    TagName: TValuePUtf8Char;
    UnicodeText: UnicodeString;
    node: TSvgNode;
    startDepth: Byte;
    n: Single;
    stopOffset, stopOpacity: Single;
    childNode: TSvgNode;
    Utf8: RawUtf8;
    PointsUtf8: RawUtf8;
    Value: TValuePUtf8Char;
    Points: TValuePUtf8Char;
    stopPath: TValuePUtf8Char;
    stopStyleUtf8: RawUtf8;
    stopClass: RawUtf8;
    stopId: RawUtf8;
    Color: TSvgColor;
    ElementColor: TSvgColor;
    TextPosNode: TSvgTextPositioningNode;
  begin
    Result := nil;
    node := nil;
    if (AParser.Kind <> xtElementStart) then
      exit;
    TagName := AParser.Name;
    startDepth := AParser.Depth;

    if (SvgKeywordDictionary.Lookup(AParser.Name, tagKeyword)) then
      case tagKeyword of
        tagSvg:
          begin
            node := TSvgDocumentNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagTitle:
          if (AParent is TSvgDocumentNode) then
          begin
            // Very simple title parser; We just need a one-liner for the unit test
            AParser.ParseNext;
            while not(AParser.Kind in [xtEof, xtError]) do
            begin
              case AParser.Kind of
                xtText:
                  if AParser.ValueToUtf8(Utf8) then
                    TSvgDocumentNode(AParent).Title := string(Utf8)
                  else
                    TSvgDocumentNode(AParent).Title := TValuePUtf8Char(AParser.Value).ToString;
                xtCData:
                  TSvgDocumentNode(AParent).Title := TValuePUtf8Char(AParser.Value).ToString;
              else
                AParser.ParseNext;
                continue;
              end;
              break;
            end;
          end;

        tagG:
          begin
            node := TSvgGroupNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagSwitch:
          begin
            node := TSvgSwitchNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagUse:
          begin
            node := TSvgUseNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagDefs:
          begin
            node := TSvgDefsNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagStop:
          begin
            if (AParent <> nil) and ((AParent is TSvgGradientNode) or (AParent is TSvgMeshPatchNode)) then
            begin
              stopOffset := 0.0;
              stopOpacity := 1.0;
              stopPath := Default(TValuePUtf8Char);
              stopStyleUtf8 := '';
              stopId := '';
              stopClass := '';
              ElementColor := TSvgColor.Unset;

              if AParent is TSvgGradientNode then
                Color := TSvgColor.Create(clBlack32)
              else
                Color := TSvgColor.Unset;

              // 1. Parse XML presentation attributes (lowest cascade priority)
              while AParser.ParseNext = xtAttribute do
              begin
                if (SvgStopTagDictionary.Lookup(AParser.Name, StopTag)) then
                  case StopTag of
                    stopTagOffset:
                      if (TValuePUtf8Char(AParser.Value).TryToPercent(n)) then
                        stopOffset := n;

                    stopTagStopColor:
                      begin
                        Value := TValuePUtf8Char(AParser.Value);
                        Value.Trim;
                        Value.TrimEnd;
                        if Value.CompareText('inherit') then
                          Color := AParent.StopColor
                        else
                          Color := TSvgColor.Parse(Value);
                      end;

                    stopTagStopOpacity:
                      if (TValuePUtf8Char(AParser.Value).TryToPercent(n)) then
                        stopOpacity := EnsureRange(n, 0.0, 1.0);

                    stopTagColor:
                      begin
                        Value := TValuePUtf8Char(AParser.Value);
                        Value.Trim;
                        Value.TrimEnd;
                        if Value.CompareText('inherit') then
                          ElementColor := TSvgColor.Unset
                        else
                          ElementColor := TSvgColor.Parse(Value);
                      end;

                    stopTagPath:
                      stopPath := TValuePUtf8Char(AParser.Value);

                    stopTagId:
                      stopId := TValuePUtf8Char(AParser.Value).ToUtf8;

                    stopTagClass, stopTagClassName:
                      stopClass := TValuePUtf8Char(AParser.Value).ToUtf8;

                    stopTagStyle:
                      if IsUtf8(AParser) and TryValueToUtf8(AParser, Utf8) then
                        stopStyleUtf8 := Utf8
                      else
                        stopStyleUtf8 := TValuePUtf8Char(AParser.Value).ToUtf8;
                  end;
              end;

              // 2. Apply matching CSS stylesheet rules (medium cascade priority)
              if (cssStyleSheet <> nil) and (not cssStyleSheet.IsEmpty) then
                cssStyleSheet.ApplyToStop(AParent, stopClass, stopId, Color, StopOpacity, ElementColor);

              // 3. Apply inline style="..." (highest cascade priority)
              if (stopStyleUtf8 <> '') then
                ParseStopStyle(AParent, TValuePUtf8Char.FromString(stopStyleUtf8), Color, stopOpacity, ElementColor);

              // Resolve currentColor if <stop> declared its own 'color'
              if Color.IsCurrentColor and ElementColor.IsSet and (not ElementColor.IsCurrentColor) then
                Color := ElementColor;

              if AParent is TSvgGradientNode then
                TSvgGradientNode(AParent).AddStop(stopOffset, Color, stopOpacity)
              else
                TSvgMeshPatchNode(AParent).AddStop(Color, stopOpacity, stopPath);
            end else
            begin
              while (AParser.ParseNext = xtAttribute) do
                ;
            end;

            if (AParser.Kind = xtElementEnd) then
              AParser.ParseNext;
            Exit(nil);
          end;

        tagMask:
          begin
            node := TSvgMaskNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagPath:
          begin
            node := TSvgPathNode.Create(AParent);
            Points.Len := 0;
            while AParser.ParseNext = xtAttribute do
            begin
              if AParser.Name.CompareText('d') then
              begin
                if IsUtf8(AParser) and TryValueToUtf8(AParser, PointsUtf8) then
                begin
                  Points.Text := PAnsiChar(PointsUtf8);
                  Points.Len := Length(PointsUtf8);
                end else
                  Points := TValuePUtf8Char(AParser.Value);
              end else
              begin
                if IsUtf8(AParser) and TryValueToUtf8(AParser, Utf8) then
                begin
                  Value.Text := PAnsiChar(Utf8);
                  Value.Len := Length(Utf8);
                end else
                  Value := TValuePUtf8Char(AParser.Value);
                TSvgPathNode(node).ParseAttribute(AParser.Name, Value);
              end;
            end;
            if (Points.Len > 0) then
            begin
              ParseSvgPathData(Points, TSvgPathNode(node).PathCommands);
              TSvgPathNode(node).PathCommands.EndPath;
            end;
          end;

        tagRect:
          begin
            node := TSvgPathNode.Create(AParent);
            TSvgPathNode(node).FProperties.Kind := skRect;
            while AParser.ParseNext = xtAttribute do
            begin
              case AParser.Name.Len of
                1:
                  if AParser.Name.CompareText('x') then
                    TSvgPathNode(node).FProperties.rect.X := TSvgLength.Parse(TValuePUtf8Char(AParser.Value))
                  else
                  if AParser.Name.CompareText('y') then
                    TSvgPathNode(node).FProperties.rect.Y := TSvgLength.Parse(TValuePUtf8Char(AParser.Value))
                  else
                    TSvgPathNode(node).ParseAttribute(AParser.Name, TValuePUtf8Char(AParser.Value));

                2:
                  if AParser.Name.CompareText('rx') then
                    TSvgPathNode(node).FProperties.rect.Rx := TSvgLength.Parse(TValuePUtf8Char(AParser.Value))
                  else
                  if AParser.Name.CompareText('ry') then
                    TSvgPathNode(node).FProperties.rect.Ry := TSvgLength.Parse(TValuePUtf8Char(AParser.Value))
                  else
                    TSvgPathNode(node).ParseAttribute(AParser.Name, TValuePUtf8Char(AParser.Value));

                5:
                  if AParser.Name.CompareText('width') then
                    TSvgPathNode(node).FProperties.rect.Width := TSvgLength.Parse(TValuePUtf8Char(AParser.Value))
                  else
                    TSvgPathNode(node).ParseAttribute(AParser.Name, TValuePUtf8Char(AParser.Value));

                6:
                  if AParser.Name.CompareText('height') then
                    TSvgPathNode(node).FProperties.rect.Height := TSvgLength.Parse(TValuePUtf8Char(AParser.Value))
                  else
                    TSvgPathNode(node).ParseAttribute(AParser.Name, TValuePUtf8Char(AParser.Value));
              else
                TSvgPathNode(node).ParseAttribute(AParser.Name, TValuePUtf8Char(AParser.Value));
              end;
            end;
          end;

        tagLine:
          begin
            node := TSvgPathNode.Create(AParent);
            TSvgPathNode(node).FProperties.Kind := skLine;
            while AParser.ParseNext = xtAttribute do
            begin
              if (AParser.Name.Len = 2) then
              begin
                case AParser.Name.Text^ of
                  'x', 'X':
                    case AParser.Name.Text[1] of
                      '1':
                        TSvgPathNode(node).FProperties.line.X1 := TSvgLength.Parse(TValuePUtf8Char(AParser.Value));
                      '2':
                        TSvgPathNode(node).FProperties.line.X2 := TSvgLength.Parse(TValuePUtf8Char(AParser.Value));
                    else
                      TSvgPathNode(node).ParseAttribute(AParser.Name, TValuePUtf8Char(AParser.Value));
                    end;
                  'y', 'Y':
                    case AParser.Name.Text[1] of
                      '1':
                        TSvgPathNode(node).FProperties.line.Y1 := TSvgLength.Parse(TValuePUtf8Char(AParser.Value));
                      '2':
                        TSvgPathNode(node).FProperties.line.Y2 := TSvgLength.Parse(TValuePUtf8Char(AParser.Value));
                    else
                      TSvgPathNode(node).ParseAttribute(AParser.Name, TValuePUtf8Char(AParser.Value));
                    end;
                else
                  TSvgPathNode(node).ParseAttribute(AParser.Name, TValuePUtf8Char(AParser.Value));
                end;
              end else
                TSvgPathNode(node).ParseAttribute(AParser.Name, TValuePUtf8Char(AParser.Value));
            end;
          end;

        tagStyle:
          begin
            AParser.ConsumeText(Utf8);
            if (Utf8 <> '') and (cssStyleSheet <> nil) then
              cssStyleSheet.AppendCss(Utf8);
            Exit(nil);
          end;

        tagCircle:
          begin
            node := TSvgPathNode.Create(AParent);
            TSvgPathNode(node).FProperties.Kind := skCircle;
            while AParser.ParseNext = xtAttribute do
            begin
              if AParser.Name.CompareText('cx') then
                TSvgPathNode(node).FProperties.circle.Cx := TSvgLength.Parse(TValuePUtf8Char(AParser.Value))
              else
              if AParser.Name.CompareText('cy') then
                TSvgPathNode(node).FProperties.circle.Cy := TSvgLength.Parse(TValuePUtf8Char(AParser.Value))
              else
              if AParser.Name.CompareText('r') then
                TSvgPathNode(node).FProperties.circle.R := TSvgLength.Parse(TValuePUtf8Char(AParser.Value))
              else
                TSvgPathNode(node).ParseAttribute(AParser.Name, TValuePUtf8Char(AParser.Value));
            end;
          end;

        tagLineargradient:
          begin
            node := TSvgLinearGradientNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagRadialgradient:
          begin
            node := TSvgRadialGradientNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagConicgradient:
          begin
            node := TSvgConicalGradientNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagMeshgradient:
          begin
            node := TSvgMeshGradientNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagMeshrow:
          begin
            node := TSvgMeshRowNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagMeshpatch:
          begin
            node := TSvgMeshPatchNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagClippath:
          begin
            node := TSvgClipPathNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagPattern:
          begin
            node := TSvgPatternNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagMarker:
          begin
            node := TSvgMarkerNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagSymbol:
          begin
            node := TSvgSymbolNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagImage:
          begin
            node := TSvgImageNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFilter:
          begin
            node := TSvgFilterNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFegaussianblur:
          begin
            node := TSvgFeGaussianBlurNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFecolormatrix:
          begin
            node := TSvgFeColorMatrixNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFeblend:
          begin
            node := TSvgFeBlendNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFecomposite:
          begin
            node := TSvgFeCompositeNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFemerge:
          begin
            node := TSvgFeMergeNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFemergenode:
          begin
            node := TSvgFeMergeNodeChild.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFeoffset:
          begin
            node := TSvgFeOffsetNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFeflood:
          begin
            node := TSvgFeFloodNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFedropshadow:
          begin
            node := TSvgFeDropShadowNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFemorphology:
          begin
            node := TSvgFeMorphologyNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFecomponenttransfer:
          begin
            node := TSvgFeComponentTransferNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFeturbulence:
          begin
            node := TSvgFeTurbulenceNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFedisplacementmap:
          begin
            node := TSvgFeDisplacementMapNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFetile:
          begin
            node := TSvgFeTileNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFeconvolvematrix:
          begin
            node := TSvgFeConvolveMatrixNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFediffuselighting:
          begin
            node := TSvgFeDiffuseLightingNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFespecularlighting:
          begin
            node := TSvgFeSpecularLightingNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFedistantlight:
          begin
            node := TSvgFeDistantLightNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFepointlight:
          begin
            node := TSvgFePointLightNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFespotlight:
          begin
            node := TSvgFeSpotLightNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFeimage:
          begin
            node := TSvgFeImageNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFefuncR:
          begin
            node := TSvgFeFuncRNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFefuncG:
          begin
            node := TSvgFeFuncGNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFefuncB:
          begin
            node := TSvgFeFuncBNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagFefuncA:
          begin
            node := TSvgFeFuncANode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagText:
          begin
            node := TSvgTextNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagTspan:
          begin
            node := TSvgTSpanNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagTextpath:
          begin
            node := TSvgTextPathNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagTextarea:
          begin
            node := TSvgTextAreaNode.Create(AParent);
            ParseAttributes(node, AParser);
          end;

        tagTbreak:
          begin
            // Insert an explicit line break sentinel (#11) that NormalizeTextWhitespace
            // converts to #10 regardless of white-space mode (trimming surrounding collapsible spaces).
            if AParent is TSvgTextPositioningNode then
            begin
              TextPosNode := TSvgTextPositioningNode(AParent);
              if TextPosNode.Children.Count = 0 then
                TextPosNode.FTextContent := TextPosNode.FTextContent + #11
              else
              begin
                childNode := TextPosNode.Children.Last;
                if (childNode is TSvgTSpanNode) and (tpAnonymous in TSvgTSpanNode(childNode).FSpecified) then
                  TSvgTSpanNode(childNode).FTextContent := TSvgTSpanNode(childNode).FTextContent + #11
                else
                begin
                  childNode := TSvgTSpanNode.Create(AParent);
                  Include(TSvgTSpanNode(childNode).FSpecified, tpAnonymous);
                  TSvgTSpanNode(childNode).FTextContent := #11;
                  TextPosNode.AddChild(childNode);
                end;
              end;
            end;

            // Consumes any attributes, advances past xtElementEnd if present,
            // and exit immediately returning nil.
            // This prevents dummy TSvgNode creation and stops the
            // depth-draining loop from skipping remaining XML tokens inside
            // the parent text element.
            while AParser.ParseNext = xtAttribute do ;

            if AParser.Kind = xtElementEnd then
              AParser.ParseNext;
            Exit(nil);
          end;

        tagEllipse:
          begin
            node := TSvgPathNode.Create(AParent);
            TSvgPathNode(node).FProperties.Kind := skEllipse;
            while AParser.ParseNext = xtAttribute do
            begin
              if (AParser.Name.Len = 2) then
              begin
                case AParser.Name.Text^ of
                  'c', 'C':
                    if (AParser.Name.Text[1] in ['x', 'X']) then
                    begin
                      TSvgPathNode(node).FProperties.ellipse.Cx := TSvgLength.Parse(TValuePUtf8Char(AParser.Value));
                      continue;
                    end else
                    if (AParser.Name.Text[1] in ['y', 'Y']) then
                    begin
                      TSvgPathNode(node).FProperties.ellipse.Cy := TSvgLength.Parse(TValuePUtf8Char(AParser.Value));
                      continue;
                    end;

                  'r', 'R':
                    if (AParser.Name.Text[1] in ['x', 'X']) then
                    begin
                      TSvgPathNode(node).FProperties.ellipse.Rx := TSvgLength.Parse(TValuePUtf8Char(AParser.Value));
                      continue;
                    end else
                    if (AParser.Name.Text[1] in ['y', 'Y']) then
                    begin
                      TSvgPathNode(node).FProperties.ellipse.Ry := TSvgLength.Parse(TValuePUtf8Char(AParser.Value));
                      continue;
                    end;
                end;
              end;
              TSvgPathNode(node).ParseAttribute(AParser.Name, TValuePUtf8Char(AParser.Value));
            end;
          end;

        tagPolyline, tagPolygon:
          begin
            node := TSvgPathNode.Create(AParent);
            if tagKeyword = tagPolyline then
              TSvgPathNode(node).ShapeKind := skPolyline
            else
              TSvgPathNode(node).ShapeKind := skPolygon;
            Points.Len := 0;
            while AParser.ParseNext = xtAttribute do
            begin
              if AParser.Name.CompareText('points') then
              begin
                if IsUtf8(AParser) and TryValueToUtf8(AParser, PointsUtf8) then
                begin
                  Points.Text := PAnsiChar(PointsUtf8);
                  Points.Len := Length(PointsUtf8);
                end else
                  Points := TValuePUtf8Char(AParser.Value);
              end else
              begin
                if IsUtf8(AParser) and TryValueToUtf8(AParser, Utf8) then
                begin
                  Value.Text := PAnsiChar(Utf8);
                  Value.Len := Length(Utf8);
                end else
                  Value := TValuePUtf8Char(AParser.Value);
                TSvgPathNode(node).ParseAttribute(AParser.Name, Value);
              end;
            end;
            if (Points.Len > 0) then
              TSvgPathNode(node).FPolyPoints := ParsePolylinePath(Points, (tagKeyword = tagPolygon));
          end;
      end;

    if node = nil then
    begin
      node := TSvgGenericNode.Create(AParent);
      ParseAttributes(node, AParser);
    end;

    // CSS Specificity Cascade Hierarchy (W3C SVG 1.1 / CSS2):
    // 1. XML Presentation Attributes (e.g., fill="green") are parsed first (lowest priority).
    // 2. CSS Stylesheet Rules (* -> tag -> .class -> #id) are applied next via ApplyToNode,
    //    allowing stylesheet selectors to override presentation attributes.
    // 3. Inline style="..." attributes (specificity 1000) are parsed LAST, ensuring inline
    //    styles override stylesheet rules and presentation attributes (highest priority).
    if (cssStyleSheet <> nil) and (not cssStyleSheet.IsEmpty) then
      cssStyleSheet.ApplyToNode(node, TagName, node.CssClassName, node.ID);

    // Apply deferred inline style attribute after stylesheet rules to enforce inline specificity dominance
    if (node <> nil) and (node.StyleAttr <> '') then
      node.ParseStyleAttribute(node.StyleAttr);

    if node is TSvgCustomGroupNode then
    begin

      while not(AParser.Kind in [xtEof, xtError]) do
      begin

        if (AParser.Kind = xtElementEnd) and (AParser.Depth < startDepth) then
        begin
          if (node is TSvgTextPositioningNode) and not (AParent is TSvgTextPositioningNode) then
            NormalizeTextWhitespace(TSvgTextPositioningNode(node));
          AParser.ParseNext;
          Break;
        end;

        if (AParser.Kind = xtElementStart) then
        begin

          childNode := ParseSubtree(AParser, node);
          if childNode <> nil then
            TSvgCustomGroupNode(node).AddChild(childNode);

        end else
        if (AParser.Kind in [xtText, xtCData]) and (node is TSvgTextPositioningNode) then
        begin

          if (AParser.Kind = xtCData) then
            UnicodeText := TValuePUtf8Char(AParser.Value).ToString
          else
          begin
            if AParser.ValueToUtf8(Utf8) then
              UnicodeText := string(Utf8)
            else
              UnicodeText := TValuePUtf8Char(AParser.Value).ToString;
          end;

          if (UnicodeText <> '') then
          begin
            // XML 1.0 §2.11 end-of-line normalization (#13#10 -> #10)
            NormalizeLinebreaksInline(UnicodeText);

            TextPosNode := TSvgTextPositioningNode(node);
            if TextPosNode.Children.Count = 0 then
              TextPosNode.FTextContent := TextPosNode.FTextContent + UnicodeText
            else
            begin
              // Append to trailing anonymous tspan if present, otherwise create a new one
              // to preserve exact document order for tree-order whitespace normalization.
              childNode := TextPosNode.Children.Last;
              if (childNode is TSvgTSpanNode) and (tpAnonymous in TSvgTSpanNode(childNode).FSpecified) then
                TSvgTSpanNode(childNode).FTextContent := TSvgTSpanNode(childNode).FTextContent + UnicodeText
              else
              begin
                childNode := TSvgTSpanNode.Create(node);
                Include(TSvgTSpanNode(childNode).FSpecified, tpAnonymous);
                TSvgTSpanNode(childNode).FTextContent := UnicodeText;
                TextPosNode.AddChild(childNode);
              end;
            end;
          end;
          AParser.ParseNext;

        end else
          AParser.ParseNext;

      end;

    end else
    begin

      while (not (AParser.Kind in [xtEof, xtError])) and (AParser.Depth >= startDepth) do
        AParser.ParseNext;

      if AParser.Kind = xtElementEnd then
        AParser.ParseNext;

    end;

    Result := node;
  end;

var
  Parser: TXmlParser;
  RootNode: TSvgNode;
begin
  Result := nil;

  if (AText.Text = nil) or (AText.Len <= 0) then
  begin
    AErrorMessage := 'No document';
    Exit;
  end;

  Parser.Init(AText.Text, AText.Len, [xpoNoException, xpoStripNamespacePrefix, xpoKeepWhiteSpace]);

  cssStyleSheet := TSvgCssStyleSheet.Create;
  try
    try

      while (Parser.Kind <> xtError) and (not (Parser.ParseNext in [xtEof, xtError])) do
      begin
        if Parser.Kind = xtElementStart then
        begin
          RootNode := ParseSubtree(Parser, nil);

          if (RootNode is TSvgDocumentNode) then
          begin
            if (Result <> nil) then
            begin
              // We already have a root node; Ignore the new one
              RootNode.Free;
              continue;
            end;
            Result := TSvgDocumentNode(RootNode);
          end else
          if (RootNode <> nil) then
          begin
            Result := TSvgDocumentNode.Create(nil);
            Result.AddChild(RootNode);
          end else
            // Failed to parse; Reject what we have so far
            FreeAndNil(Result);

          if (Parser.Kind <> xtError) and (Result <> nil) then
          begin
            // Apply collected <style> stylesheet rules to the root <svg> node, which was
            // opened before any child <style> blocks were parsed. Re-apply inline style="..."
            // afterwards so inline declarations keep higher specificity.
            if (not cssStyleSheet.IsEmpty) then
            begin
              cssStyleSheet.ApplyToNode(Result);
              if (Result.StyleAttr <> '') then
                Result.ParseStyleAttribute(Result.StyleAttr);
            end;

            Result.Resolve(cssStyleSheet);
            Exit;
          end;
        end;
      end;

    except
      Result.Free;
      raise;
    end;

  finally
    cssStyleSheet.Free;
  end;

  if (Parser.Kind = xtError) then
    AErrorMessage := Format('[Line %d]: %s', [Parser.LastErrorLine, XML_ERROR[Parser.LastError]])
  else
    AErrorMessage := '';
end;

//------------------------------------------------------------------------------

function ParseSvgXml(AText: TValuePUtf8Char): TSvgDocumentNode;
var
  ErrorMessage: string;
begin
  Result := ParseSvgXml(AText, ErrorMessage);
end;

//------------------------------------------------------------------------------

function ParseSvgXml(AText: PAnsiChar; TextLen: NativeInt; var AErrorMessage: string): TSvgDocumentNode;
var
  UTF8: TValuePUtf8Char;
begin
  UTF8.Text := AText;
  UTF8.Len := TextLen;
  Result := ParseSvgXml(UTF8, AErrorMessage);
end;

//------------------------------------------------------------------------------

function ParseSvgXml(AText: PAnsiChar; TextLen: NativeInt): TSvgDocumentNode;
var
  ErrorMessage: string;
  UTF8: TValuePUtf8Char;
begin
  UTF8.Text := AText;
  UTF8.Len := TextLen;
  Result := ParseSvgXml(UTF8, ErrorMessage);
end;

//------------------------------------------------------------------------------

function ParseSvgXml(const AText: UTF8String): TSvgDocumentNode;
begin
  Result := ParseSvgXml(PAnsiChar(AText), Length(AText));
end;

//------------------------------------------------------------------------------

function ParseSvgXml(const AText: UTF8String; var AErrorMessage: string): TSvgDocumentNode;
begin
  Result := ParseSvgXml(PAnsiChar(AText), Length(AText), AErrorMessage);
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

procedure InitializeKeywordDictionaries;
var
  Tag: TSvgTagKeyword;
  StopTag: TSvgStopTagKeyword;
  Attr: TSvgAttributeKeyword;
begin
  for Tag := Low(TSvgTagKeyword) to High(TSvgTagKeyword) do
    SvgKeywordDictionary.Add(sSvgTagKeywords[Tag], Tag);

  // Singular alias for <defs> tag
  SvgKeywordDictionary.Add('def', tagDefs);

  for StopTag := Low(TSvgStopTagKeyword) to High(TSvgStopTagKeyword) do
    SvgStopTagDictionary.Add(sSvgStopTagKeywords[StopTag], StopTag);

  // Aliases for <conicGradient> tag
  SvgKeywordDictionary.Add('conicalGradient', tagConicgradient);
  SvgKeywordDictionary.Add('sweepGradient', tagConicgradient);
  SvgKeywordDictionary.Add('angularGradient', tagConicgradient);

  for Attr := Low(TSvgAttributeKeyword) to High(TSvgAttributeKeyword) do
    SvgAttributeKeywordDictionary.Add(sSvgAttributeKeywords[Attr], Attr);

  // Aliases for conic gradient attributes
  SvgAttributeKeywordDictionary.Add('start-angle', attrStartAngle);
  SvgAttributeKeywordDictionary.Add('end-angle', attrEndAngle);
  SvgAttributeKeywordDictionary.Add('a', attrAngle);
  SvgAttributeKeywordDictionary.Add('from', attrStartAngle);
  SvgAttributeKeywordDictionary.Add('to', attrEndAngle);

  // Alias for xml:space when TXmlParser strips the 'xml:' namespace prefix (xpoStripNamespacePrefix)
  SvgAttributeKeywordDictionary.Add('space', attrXmlSpace);
end;

initialization
  InitializeKeywordDictionaries;
{$if defined(POSIX)}
  PosixPageSize := sysconf(_SC_PAGESIZE);
{$ifend}
end.
