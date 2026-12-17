unit GR32_Paths;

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
 * The Original Code is Vectorial Polygon Rasterizer for Graphics32
 *
 * The Initial Developer of the Original Code is
 * Mattias Andersson <mattias@centaurix.com>
 *
 * Portions created by the Initial Developer are Copyright (C) 2012
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

// ****************************************************************************
// Define one of the following three *CubicBezierCurve symbols to select
// the algorithm used to flatten cubic Bezier curves.
//
// - RecursiveCubicBezierCurve is the classic De Casteljau algorithm.
//
// - WangCubicBezierCurve is fast but not very precise.
//
// - RaphLevienCubicBezierCurve is reasonably fast and produces far less
//   vertices for the same error tolerance.
//
// If none of the symbols are defined, the RaphLevienCubicBezierCurve
// implementation is used.
//
{-$define RecursiveCubicBezierCurve}
{-$define RaphLevienCubicBezierCurve}
{-$define WantCubicBezierCurve}
// ****************************************************************************

// ****************************************************************************
// Define one of the following two *QuadraticBezierCurve symbols to select
// the algorithm used to flatten quadratic Bezier curves.
//
// - RecursiveQuadraticBezierCurve is the classic De Casteljau algorithm.
//
// - RaphLevienQuadraticBezierCurve is a new analytic algorithm which
//   produces far less vertices for the same error tolerance.
//
// If none of the symbols are defined, the RaphLevienQuadraticBezierCurve
// implementation is used.
//
{-$define RecursiveQuadraticBezierCurve}
{-$define RaphLevienQuadraticBezierCurve}
// ****************************************************************************

// Define PATH_ADDPOINT_PACKING to have the path classes pack sequences
// of duplicate points being added to a path, to a single point.
// Define PATH_ADDPOINT_NOPACKING to disable PATH_ADDPOINT_PACKING.
{$define PATH_ADDPOINT_PACKING}

uses
  Classes, SysUtils, Graphics,
  GR32,
  GR32_Math,
  GR32_Polygons,
  GR32_Transforms,
  GR32_Brushes,
  GR32_Geometry,
  GR32.Text.Types;

const
  DefaultCircleSteps = 100;
  DefaultBezierTolerance = 0.25;
  DefaultArcTolerance = 0.1;
  MinCubicTolerance: Single = 0.05;
  MinQuadraticTolerance: Single = 0.05;


type
  TArcPart = (
    apMajor,  // "Large arc" >= pi (180 degrees)
    apMinor   // "Small arc" =< pi (180 degrees)
  );
  TArcDirection = (
    adPositive,  // Positive angle direction
    adNegative   // Negative angle direction
  );

  TControlPointOrigin = (cpNone, cpCubic, cpConic);

//------------------------------------------------------------------------------
//
//      TCustomPath
//
//------------------------------------------------------------------------------
// Abstract path base class.
// - Manages CurrentPoint, LastControlPoint, and StartPoint.
// - Handles relative to absolute translation.
// - Performs no flattening; Curve methods produces no output by default.
//------------------------------------------------------------------------------
// Note:
// In order to support derived classes that does not flatten shapes, and which
// need to manage shape primitives on their own, for each primitive shape
// overload there should be one virtual method for the absolute position variant
// and one for the relative position variant. The various primitive overloads
// should all call one of these two methods so that the absolute overloads calls
// the absolute virtual method, and the relative overloads call the relative
// virtual method.
// For example:
//   1. CurveToRelative(C2, P) calls the virtual CurveToRelative(C1, C2, P)
//   2. CurveToRelative(C1, C2, P) calls the virtual CurveTo(const C1, C2, P)
// The #1 indirection enables the derived class to record that the shape is
// relative. If CurveToRelative(C2, P) called CurveTo directly then that
// information would be lost.
//------------------------------------------------------------------------------
type
  TAddPointEvent = function(const APoint: TFloatPoint): boolean of object;

type
  TCustomPath = class abstract(TThreadPersistent)
  private
    FCurrentPoint: TFloatPoint;
    FStartPoint: TFloatPoint;
    FLastControlPoint: TFloatPoint;
    FControlPointOrigin: TControlPointOrigin;
  protected
    procedure AssignTo(Dest: TPersistent); override;

    // AddPoint returns False *if* the point equals the previous point in
    // the buffer. Otherwise returns True.
    // If PATH_ADDPOINT_PACKING is defined then False also implies that
    // the point wasn't added, and True that the point was added.
    function AddPoint(const APoint: TFloatPoint): boolean; virtual;

    // Apart from AddPoint and the Line* methods, the Do* methods below are the
    // only ones that directly produce vertices (in the derived classes where
    // that functionality has been implemented).
    // In this base class the more simple curve methods have optional placeholder
    // implementations that just generate simple approximations using straight
    // lines - if CUSTOMPATH_PLACEHOLDERS is defined.
    {-$define CUSTOMPATH_PLACEHOLDERS}
    procedure DoCubicBezierCurve(const P2, P3, P4: TFloatPoint); virtual;
    procedure DoQuadraticBezierCurve(const P2, P3: TFloatPoint); virtual;
    procedure DoArc(const P: TFloatPoint; StartAngle, EndAngle, Radius: TFloat); virtual;
    procedure DoEllipticalArc(ACenter: TFloatPoint; ARadiusX, ARadiusY: TFloat; ARotation: TFloat; AStartAngle, AEndAngle: TFloat; ACounterclockwise: Boolean); overload; virtual;
    procedure DoEllipticalArc(AEndPoint: TFloatPoint; ARadiusX, ARadiusY: TFloat; ARotation: TFloat; APart: TArcPart; ASweep: TArcDirection);overload; virtual;
    procedure DoRoundRect(const Rect: TFloatRect; const Radius: TFloat); virtual;
    procedure DoCircle(const Cx, Cy, Radius: TFloat; Steps: Integer); virtual;
    procedure DoEllipse(const Cx, Cy, Rx, Ry: TFloat; Steps: Integer); virtual;
    procedure DoRectangle(const Rect: TFloatRect); virtual;

    property LastControlPoint: TFloatPoint read FLastControlPoint write FLastControlPoint;
    property ControlPointOrigin: TControlPointOrigin read FControlPointOrigin write FControlPointOrigin;
    property StartPoint: TFloatPoint read FStartPoint write FStartPoint;
  public
    constructor Create; override;

    procedure Clear; virtual;

    // BeginPath does nothing [*]; Path is started automatically.
    // However, we have kept it as it may be more intuitive for the user to
    // wrap their polyline calls in BeginPath/EndPath.
    // [*] It actually calls EndPath internally to ensure that any path
    //     currently in progress is committed before we begin a new one.
    procedure BeginPath;
    procedure EndPath(Close: boolean = False); virtual;
    procedure ClosePath; deprecated 'Use EndPath(True) instead';

    (*
    ** Movement
    *)
    procedure MoveTo(const X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure MoveTo(const P: TFloatPoint); overload; virtual;
    procedure MoveToRelative(const X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure MoveToRelative(const P: TFloatPoint); overload; virtual;

    (*
    ** Lines and Curves
    *)
    procedure LineTo(const X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure LineTo(const P: TFloatPoint); overload; virtual;
    procedure LineToRelative(const X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure LineToRelative(const P: TFloatPoint); overload; virtual;
    procedure HorizontalLineTo(const X: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure HorizontalLineToRelative(const X: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure VerticalLineTo(const Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure VerticalLineToRelative(const Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    // Cubic beziers
    procedure CurveTo(const X1, Y1, X2, Y2, X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure CurveTo(const X2, Y2, X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure CurveTo(const C1, C2, P: TFloatPoint); overload; virtual;
    procedure CurveTo(const C2, P: TFloatPoint); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure CurveToRelative(const X1, Y1, X2, Y2, X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure CurveToRelative(const X2, Y2, X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure CurveToRelative(const C1, C2, P: TFloatPoint); overload; virtual;
    procedure CurveToRelative(const C2, P: TFloatPoint); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    // Quadratic bezier
    procedure ConicTo(const X1, Y1, X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure ConicTo(const P1, P: TFloatPoint); overload; virtual;
    procedure ConicTo(const X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure ConicTo(const P: TFloatPoint); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure ConicToRelative(const X1, Y1, X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure ConicToRelative(const P1, P: TFloatPoint); overload; virtual;
    procedure ConicToRelative(const X, Y: TFloat); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    procedure ConicToRelative(const P: TFloatPoint); overload; {$IFDEF USEINLINING} inline; {$ENDIF}
    // Arcs
    procedure Arc(const P: TFloatPoint; StartAngle, EndAngle, Radius: TFloat); virtual;
    // - HTML 5 style Elliptical Arc
    procedure EllipticalArc(ACenter: TFloatPoint; ARadiusX, ARadiusY: TFloat; ARotation: TFloat; AStartAngle, AEndAngle: TFloat; ACounterclockwise: Boolean = False); overload; virtual;
    // - SVG style Elliptical Arc
    procedure EllipticalArc(AEndPoint: TFloatPoint; ARadiusX, ARadiusY: TFloat; ARotation: TFloat; APart: TArcPart; ASweep: TArcDirection); overload; virtual;
    procedure EllipticalArcRelative(AEndPoint: TFloatPoint; ARadiusX, ARadiusY: TFloat; ARotation: TFloat; APart: TArcPart; ASweep: TArcDirection); overload; virtual;
    // Polylines
    procedure PolyLine(const APoints: TArrayOfFloatPoint; AOffset: integer = 0); virtual;
    procedure PolyPolyLine(const APoints: TArrayOfArrayOfFloatPoint); virtual;

    (*
    ** Closed Polygons
    *)
    procedure Rectangle(const Rect: TFloatRect); virtual;
    procedure RoundRect(const Rect: TFloatRect; const Radius: TFloat); virtual;
    procedure Ellipse(Rx, Ry: TFloat; Steps: Integer = DefaultCircleSteps); overload; virtual;
    procedure Ellipse(const Cx, Cy, Rx, Ry: TFloat; Steps: Integer = DefaultCircleSteps); overload; virtual;
    procedure Circle(const Cx, Cy, Radius: TFloat; Steps: Integer = DefaultCircleSteps); overload; virtual;
    procedure Circle(const Center: TFloatPoint; Radius: TFloat; Steps: Integer = DefaultCircleSteps); overload;
    procedure Polygon(const APoints: TArrayOfFloatPoint); virtual;
    procedure PolyPolygon(const APoints: TArrayOfArrayOfFloatPoint); virtual;

    (*
    ** State
    *)
    property CurrentPoint: TFloatPoint read FCurrentPoint write FCurrentPoint;
  end;

//------------------------------------------------------------------------------
//
//      TFlattenedPath
//
//------------------------------------------------------------------------------
// Wraps a poly-polygon constructed by the shape methods.
// - Performs flattening of curved shapes.
//------------------------------------------------------------------------------
type
  TFlattenedPath = class(TCustomPath)
  public const
    AddPointPackTolerance: Single = 0.05; // We could likely get by with a much higher tolerance, but this is safe
  private
    FPath: TArrayOfArrayOfFloatPoint;
    FClosed: TBooleanArray;
    FClosedCount: integer;
    FPoints: TArrayOfFloatPoint;
    FPointIndex: Integer;
    FLastWasPassive: boolean;
    FOnBeginPath: TNotifyEvent;
    FOnEndPath: TNotifyEvent;
    FCubicBezierTolerance: TFloat;
    FQuadraticBezierTolerance: TFloat;
    FEllipticalArcTolerance: TFloat;
  protected
    function GetPoints: TArrayOfFloatPoint;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    function AddPoint(const APoint: TFloatPoint): boolean; override;
    procedure DoBeginPath; virtual;
    procedure DoEndPath; virtual;
    procedure ClearPoints;

    procedure DoCubicBezierCurve(const P2, P3, P4: TFloatPoint); override;
    procedure DoQuadraticBezierCurve(const P2, P3: TFloatPoint); override;
    procedure DoArc(const P: TFloatPoint; StartAngle, EndAngle, Radius: TFloat); override;
    procedure DoEllipticalArc(ACenter: TFloatPoint; ARadiusX, ARadiusY: TFloat; ARotation: TFloat; AStartAngle, AEndAngle: TFloat; ACounterclockwise: Boolean); overload; override;
    procedure DoEllipticalArc(AEndPoint: TFloatPoint; ARadiusX, ARadiusY: TFloat; ARotation: TFloat; APart: TArcPart; ASweep: TArcDirection);overload; override;
    procedure DoRoundRect(const Rect: TFloatRect; const Radius: TFloat); override;
    procedure DoCircle(const Cx, Cy, Radius: TFloat; Steps: Integer); override;
    procedure DoEllipse(const Cx, Cy, Rx, Ry: TFloat; Steps: Integer); override;

    // Points temporarily holds the vertices used to build a path. Cleared after path has been constructed.
    // Note that the Points property returns a trimmed copy of the internal array.
    property Points: TArrayOfFloatPoint read GetPoints;
    property ClosedCount: integer read FClosedCount;
    // LastWasPassive=False specifies that the last vertex was a pen movement
    // that produced ink (e.g. LineTo), while LastWasPassive=True specifies
    // that it was a passive pen movement (e.g. MoveTo).
    // When LastWasPassive=True, FPointIndex will always be 1 and the FPoints
    // buffer will contain a single vertex.
    property LastWasPassive: boolean read FLastWasPassive write FLastWasPassive;
  public
    constructor Create; override;

    procedure Clear; override;

    procedure EndPath(Close: boolean = False); override;

    // MoveTo* implicitly ends the current path.
    procedure MoveTo(const P: TFloatPoint); override;

    property Path: TArrayOfArrayOfFloatPoint read FPath;
    property PathClosed: TBooleanArray read FClosed;

    property OnBeginPath: TNotifyEvent read FOnBeginPath write FOnBeginPath;
    property OnEndPath: TNotifyEvent read FOnEndPath write FOnEndPath;

    // Flattening tolerances. Initialized to the global defaults.
    property CubicBezierTolerance: TFloat read FCubicBezierTolerance write FCubicBezierTolerance;
    property QuadraticBezierTolerance: TFloat read FQuadraticBezierTolerance write FQuadraticBezierTolerance;
    property EllipticalArcTolerance: TFloat read FEllipticalArcTolerance write FEllipticalArcTolerance;
  end;

//------------------------------------------------------------------------------
//
//      TCustomCanvas
//
//------------------------------------------------------------------------------
// Abstract base class for paths with an associated transformation.
// - Introduces the abstract DrawPath method.
// - DrawPath is called when the path has changed (subject to batching), after
//   which the path is cleared.
//------------------------------------------------------------------------------
type
  TCustomCanvas = class abstract(TFlattenedPath)
  private
    FTransformation: TTransformation;
  protected
    procedure SetTransformation(const Value: TTransformation);
  protected
    procedure AssignTo(Dest: TPersistent); override;
    procedure DoChanged; override;
    procedure DrawPath(const Path: TFlattenedPath); virtual; abstract;
  public
    property Transformation: TTransformation read FTransformation write SetTransformation;
  end;


//------------------------------------------------------------------------------
//
//      TCustomCanvas32
//
//------------------------------------------------------------------------------
// Wraps a TCustomBitmap32 and renders the path onto it.
// Introduces:
// - Rasterization via a polygon rasterizer.
// - Brush collection.
// - Vectorized text output via the bitmap's backend.
// Note that a bitmap with a backend that implements the font support interfaces
// is required for text output. Attempting to use the text functions on a bitmap
// that doesn't support these will raise an exception.
//------------------------------------------------------------------------------
type
  TCustomCanvas32 = class(TCustomCanvas)
  private
    FBitmap: TCustomBitmap32;
    FFont: TFont; // Cached access to backend font object. All hell will break loose if backend is changed
    FRenderer: TPolygonRenderer32;
    FBrushes: TBrushCollection;
  protected
    function GetRendererClassName: string;
    procedure SetRendererClassName(const Value: string);
    procedure SetRenderer(ARenderer: TPolygonRenderer32);
  protected
    procedure AssignTo(Dest: TPersistent); override;
    procedure DrawPath(const Path: TFlattenedPath); override;
    class function GetPolygonRendererClass: TPolygonRenderer32Class; virtual;
    procedure BrushCollectionChangeHandler(Sender: TObject); virtual;
    function GetFont: TFont; virtual;
  public
    constructor Create(ABitmap: TCustomBitmap32); reintroduce; virtual;
    destructor Destroy; override;

    procedure RenderText(X, Y: TFloat; const Text: string; Flags: Cardinal); overload;
    procedure RenderText(const DstRect: TFloatRect; const Text: string; Flags: Cardinal); overload;
    function MeasureText(const DstRect: TFloatRect; const Text: string; Flags: Cardinal): TFloatRect; overload;

    procedure RenderText(X, Y: TFloat; const Text: string); overload;
    procedure RenderText(X, Y: TFloat; const Text: string; const Layout: TTextLayout); overload;
    procedure RenderText(const DstRect: TFloatRect; const Text: string; const Layout: TTextLayout); overload;
    function MeasureText(const DstRect: TFloatRect; const Text: string; const Layout: TTextLayout): TFloatRect; overload;

    function GetFontFaceMetrics(const Layout: TTextLayout; var FontFaceMetrics: TFontFaceMetrics32): boolean;
    // Note: GetGlyphMetrics returns True if it could retrieve metrics for *any* of the
    // requested glyphs, and False only if it could retrive metrics for none of them.
    // The caller should examine the TGlyphMetrics32.Valid flag for each glyph metric
    // to determine if it is valid or not.
    function GetGlyphMetrics(const Text: string; var GlyphMetrics: TGlyphStringMetrics32): boolean;
    // GetKerning returns an array of kerning values based on the specified text.
    // The first element in the Kerning array corresponds to the kerning between Text[1] and Text[2]
    // and the resulting array will thus have one less element than the length of the input string.
    // If the backend doesn't support kerning, or the length of the input text is less than 2
    // characters, the function returns False, otherwise True.
    function GetKerning(const Text: string; var Kerning: TGlyphStringKerning): boolean;
    function GetKerningPair(FirstChar, SecondChar: char): Single;

    // Shaped glyph-run API (OpenType GSUB/GPOS)
    function ShapeText(const Text: string; const Layout: TTextLayout; out ShapedRun: TShapedGlyphRun32): boolean;
    procedure RenderShapedGlyph(GlyphID: Cardinal; X, Y: TFloat);
    function GetSingleGlyphMetrics(GlyphID: Cardinal; out Metrics: TGlyphMetrics32): boolean;

    property Bitmap: TCustomBitmap32 read FBitmap;
    property Font: TFont read GetFont;
    property Renderer: TPolygonRenderer32 read FRenderer write SetRenderer;
    property RendererClassName: string read GetRendererClassName write SetRendererClassName;
    property Brushes: TBrushCollection read FBrushes;
  end;


//------------------------------------------------------------------------------
//
//      TCanvas32
//
//------------------------------------------------------------------------------
// Wraps a TBitmap32.
// Introduces:
// - Rasterization via a polygon rasterizer.
// - Brush collection.
//------------------------------------------------------------------------------
type
  TCanvas32 = class(TCustomCanvas32)
  protected
    function GetBitmap: TBitmap32;
  public
    constructor Create(ABitmap: TBitmap32); reintroduce; virtual;
    property Bitmap: TBitmap32 read GetBitmap;
  end;


//------------------------------------------------------------------------------
//
//      Global curve flattening tolerances
//
//------------------------------------------------------------------------------
var
  CBezierTolerance: TFloat = DefaultBezierTolerance;
  QBezierTolerance: TFloat = DefaultBezierTolerance;
  CArcTolerance: TFloat = DefaultArcTolerance;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  Math,
  Types,
  GR32_Backends,
  GR32_VectorUtils;

const
  VertexBufferSizeLow = 256;
  VertexBufferSizeGrow = 128;

function CubicBezierFlatness(const P1, P2, P3, P4: TFloatPoint): TFloat; {$IFDEF USEINLINING} inline; {$ENDIF}
begin
  Result :=
    Abs(P1.X + P3.X - 2 * P2.X) +
    Abs(P1.Y + P3.Y - 2 * P2.Y) +
    Abs(P2.X + P4.X - 2 * P3.X) +
    Abs(P2.Y + P4.Y - 2 * P3.Y);
end;

function CubicBezierFlatnessSq(const P1, P2, P3, P4: TFloatPoint): TFloat; {$IFDEF USEINLINING} inline; {$ENDIF}
var
  dx, dy, L2, d1Sq, d2Sq: TFloat;
begin
  dx := P4.X - P1.X;
  dy := P4.Y - P1.Y;
  L2 := dx * dx + dy * dy;
  if L2 < 1e-12 then
  begin
    d1Sq := Sqr(P2.X - P1.X) + Sqr(P2.Y - P1.Y);
    d2Sq := Sqr(P3.X - P1.X) + Sqr(P3.Y - P1.Y);
  end else
  begin
    L2 := 1 / L2;
    d1Sq := Sqr((P2.X - P1.X) * dy - (P2.Y - P1.Y) * dx) * L2;
    d2Sq := Sqr((P3.X - P1.X) * dy - (P3.Y - P1.Y) * dx) * L2;
  end;
  Result := Max(d1Sq, d2Sq);
end;

function QuadraticBezierFlatness(const P1, P2, P3: TFloatPoint): TFloat; {$IFDEF USEINLINING} inline; {$ENDIF}
begin
  Result :=
    Abs(P1.x + P3.x - 2 * P2.x) +
    Abs(P1.y + P3.y - 2 * P2.y);
end;

//------------------------------------------------------------------------------
//
//      Cubic Bezier curve flattening
//
//------------------------------------------------------------------------------
type
  TCubicBezierCurve = procedure(const P1, P2, P3, P4: TFloatPoint; const AddPoint: TAddPointEvent; const Tolerance: TFloat);


//------------------------------------------------------------------------------
// Recursive subdivision using Paul de Casteljau's algorithm
//------------------------------------------------------------------------------
procedure RecursiveCubicBezierCurve(const P1, P2, P3, P4: TFloatPoint; const AddPoint: TAddPointEvent; const Tolerance: TFloat);
const
  MaxRecursionDepth = 16;
var
  EffectiveToleranceSq, Span: TFloat;
  EffectiveTolerance: TFloat;
  Depth: Integer;

  procedure DoCubicBezierCurve(const P1, P2, P3, P4: TFloatPoint);
  var
    P12, P23, P34, P123, P234, P1234: TFloatPoint;
  begin
    if (Depth >= MaxRecursionDepth) or (CubicBezierFlatnessSq(P1, P2, P3, P4) < EffectiveToleranceSq) then
      AddPoint(P1)
    else
    begin
      P12.X   := (P1.X + P2.X) * 0.5;
      P12.Y   := (P1.Y + P2.Y) * 0.5;
      P23.X   := (P2.X + P3.X) * 0.5;
      P23.Y   := (P2.Y + P3.Y) * 0.5;
      P34.X   := (P3.X + P4.X) * 0.5;
      P34.Y   := (P3.Y + P4.Y) * 0.5;
      P123.X  := (P12.X + P23.X) * 0.5;
      P123.Y  := (P12.Y + P23.Y) * 0.5;
      P234.X  := (P23.X + P34.X) * 0.5;
      P234.Y  := (P23.Y + P34.Y) * 0.5;
      P1234.X := (P123.X + P234.X) * 0.5;
      P1234.Y := (P123.Y + P234.Y) * 0.5;

      if (P1234.X = P1.X) and (P1234.Y = P1.Y) then
      begin
        AddPoint(P1);
        Exit;
      end;

      Inc(Depth);
      DoCubicBezierCurve(P1, P12, P123, P1234);
      DoCubicBezierCurve(P1234, P234, P34, P4);
      Dec(Depth);
    end;
  end;

begin
  EffectiveTolerance := Tolerance;
  Span := Abs(P4.X - P1.X) + Abs(P4.Y - P1.Y) +
          Abs(P2.X - P1.X) + Abs(P2.Y - P1.Y) +
          Abs(P3.X - P2.X) + Abs(P3.Y - P2.Y) +
          Abs(P4.X - P3.X) + Abs(P4.Y - P3.Y);
  if Span > 0 then
    EffectiveTolerance := Min(EffectiveTolerance, Max(MinCubicTolerance, Span * 1e-3));
  EffectiveToleranceSq := EffectiveTolerance * EffectiveTolerance;

  Depth := 0;
  DoCubicBezierCurve(P1, P2, P3, P4);
end;


//------------------------------------------------------------------------------
// Analytic subdivision using Raph Levien's quadratics algorithm
// License: Apache 2.0
// https://www.apache.org/licenses/LICENSE-2.0
//------------------------------------------------------------------------------
// Recursively approximate cubic pieces by quadratics, then flattens the
// quadratics.
//------------------------------------------------------------------------------
procedure RaphLevienCubicBezierCurve(const P1, P2, P3, P4: TFloatPoint; const AddPoint: TAddPointEvent; const Tolerance: TFloat);
const
  ToQuadTolerance: TFloat = 0.1;
  MaxQuadPieces: integer = 65536;
  MaxQuadPieces6: TFloat = 65536.0*65536.0*65536.0*65536.0*65536.0*65536.0; // MaxQuadPieces^6
  OneOverSix: TFloat = 1.0 / 6.0;
  OneHalf: TFloat = 0.5;
  OneQuarter: TFloat = 0.25;
type
  TFlattenParams = record
    A0, A2: TFloat;
    U0, UScale: TFloat;
    Value: TFloat;
  end;

  TQuadPiece = record
    P0, P1, P2: TFloatPoint;
    Params: TFlattenParams;
  end;
  {$POINTERMATH ON}
  TQuadPieceBuffer = array[0..0] of TQuadPiece;
  PQuadPieceBuffer = ^TQuadPieceBuffer;

const
  // Max capacity of the stack-allocated TQuadPiece buffer.
  // If we exceed this limit, then we switch to a heap-allocated buffer.
  cStackQuadsCapacity = 32;//16;
var
  StackQuads: array[0..cStackQuadsCapacity - 1] of TQuadPiece;
  HeapQuads: PQuadPieceBuffer;
  Quads: PQuadPieceBuffer; // array of TQuadPiece
  QuadCount, QuadIdx, i, n: Integer;
  Accuracy, SqrtTolerance, SqrtRemainingTolerance: TFloat;
  MaxHypot2, Error, Ratio, Sum, Step, ValSum, Target: TFloat;
  SubP0, SubP3, SubC1, SubC2, QuadP1: TFloatPoint;
  T0, T1, DT, InvQuadCount, T: TFloat;
  Dx, Dy, L2, D1x, D1y, D2x, D2y, Proj, Cross1, Cross2, TolSqL2: TFloat;
  Params: TFlattenParams;

  function Add(const A, B: TFloatPoint): TFloatPoint; inline;
  begin
    Result := FloatPoint(A.X + B.X, A.Y + B.Y);
  end;

  function Subtract(const A, B: TFloatPoint): TFloatPoint; inline;
  begin
    Result := FloatPoint(A.X - B.X, A.Y - B.Y);
  end;

  function ScalePoint(const A: TFloatPoint; const S: TFloat): TFloatPoint; inline;
  begin
    Result := FloatPoint(A.X * S, A.Y * S);
  end;

  function Dot(const A, B: TFloatPoint): TFloat; inline;
  begin
    Result := A.X * B.X + A.Y * B.Y;
  end;

  function Cross(const A, B: TFloatPoint): TFloat; inline;
  begin
    Result := A.X * B.Y - A.Y * B.X;
  end;

  function Hypot(const A: TFloatPoint): TFloat; inline;
  begin
    Result := FastSqrt(A.X * A.X + A.Y * A.Y); // TODO : Is this really faster than GR32_Math.Hypot?
  end;

  function CubicEval(const A, B, C, D: TFloatPoint; const U: TFloat): TFloatPoint; inline;
  var
    MU: TFloat;
  begin
    MU := 1 - U;
    Result := Add(
      Add(ScalePoint(A, MU * MU * MU),
          ScalePoint(B, 3 * MU * MU * U)),
      Add(ScalePoint(C, 3 * MU * U * U),
          ScalePoint(D, U * U * U)));
  end;

  function CubicDerivative(const A, B, C, D: TFloatPoint; const U: TFloat): TFloatPoint; inline;
  var
    MU: TFloat;
  begin
    MU := 1 - U;
    Result := ScalePoint(
      Add(
        Add(ScalePoint(Subtract(B, A), MU * MU),
            ScalePoint(Subtract(C, B), 2 * MU * U)),
        ScalePoint(Subtract(D, C), U * U)),
      3);
  end;

  function ApproxParabolaIntegral(const X: TFloat): TFloat; inline;
  const
    D: TFloat = 0.67;
  begin
    Result := X /
      (1 - D + FastSqrt(FastSqrt(D * D * D * D + OneQuarter * X * X)));
  end;

  function ApproxParabolaInverseIntegral(const X: TFloat): TFloat; inline;
  const
    B: TFloat = 0.39;
  begin
    Result := X * (1 - B + FastSqrt(B * B + OneQuarter * X * X));
  end;

  procedure EstimateQuadratic(const A, B, C: TFloatPoint; const SqrtTol: TFloat; out R: TFlattenParams);
  var
    D01, D12, DD, Chord: TFloatPoint;
    CrossValue, X0, X2, Scale, SqrtScale: TFloat;
    A0, A2, DA, XMin, Denom, U0, U2: TFloat;
    SameSign: Boolean;
  begin
    R.A0 := 0;
    R.A2 := 0;
    R.U0 := 0;
    R.UScale := 0;
    R.Value := 0;

    D01 := Subtract(B, A);
    D12 := Subtract(C, B);
    DD := Subtract(D01, D12);
    Chord := Subtract(C, A);

    CrossValue := Cross(Chord, DD);

    // Degenerate quadratic: no useful canonical-parabola mapping.
    if CrossValue = 0 then
      Exit;

    X0 := Dot(D01, DD) / CrossValue;
    X2 := Dot(D12, DD) / CrossValue;

    if (X2 = X0) then
      Exit;

    Scale := Abs(CrossValue / (Hypot(DD) * (X2 - X0)));
    A0 := ApproxParabolaIntegral(X0);
    A2 := ApproxParabolaIntegral(X2);
    DA := Abs(A2 - A0);

    if IsNan(Scale) or IsInfinite(Scale) then
      Exit;

    SqrtScale := Sqrt(Scale);
    SameSign :=
      ((X0 = 0) and (X2 = 0)) or
      ((X0 > 0) and (X2 > 0)) or
      ((X0 < 0) and (X2 < 0));

    if SameSign then
      R.Value := DA * SqrtScale
    else
    begin
      // Handle the cusp case, where curvature changes sign.
      if SqrtScale = 0 then
        Exit;

      XMin := SqrtTol / SqrtScale;
      Denom := ApproxParabolaIntegral(XMin);
      if Denom = 0 then
        Exit;

      R.Value := SqrtTol * DA / Denom;
    end;

    U0 := ApproxParabolaInverseIntegral(A0);
    U2 := ApproxParabolaInverseIntegral(A2);

    R.A0 := A0;
    R.A2 := A2;
    R.U0 := U0;

    if (U2 <> U0) then
      R.UScale := 1 / (U2 - U0);

    if IsNan(R.Value) or IsInfinite(R.Value) or (R.Value < 0) then
      R.Value := 0;
  end;

  function DetermineQuadraticT(const R: TFlattenParams; const Fraction: TFloat): TFloat; inline;
  var
    A, U: TFloat;
  begin
    A := R.A0 + (R.A2 - R.A0) * Fraction;
    U := ApproxParabolaInverseIntegral(A);

    if (R.UScale = 0) then
      Result := Fraction
    else
      Result := (U - R.U0) * R.UScale;

    if Result < 0 then Result := 0;
    if Result > 1 then Result := 1;
  end;

  function QuadraticEval(const A, B, C: TFloatPoint; const U: TFloat): TFloatPoint; inline;
  var
    MU: TFloat;
  begin
    MU := 1 - U;
    Result := Add(
      Add(ScalePoint(A, MU * MU), ScalePoint(B, 2 * MU * U)),
      ScalePoint(C, U * U));
  end;

begin
  AddPoint(P1);

  if (Tolerance <= 0) or IsNan(Tolerance) or IsInfinite(Tolerance) then
  begin
    AddPoint(P4);
    Exit;
  end;

  // Fast convex-hull flatness early-out (zero divisions, zero sqrts):
  // - If both control points P2 and P3 project onto segment [P1, P4] and lie
  //   within Tolerance of the chord line, the entire cubic curve lies within
  //   Tolerance of the chord by the convex hull property.
  Dx := P4.X - P1.X;
  Dy := P4.Y - P1.Y;
  L2 := Dx * Dx + Dy * Dy;
  D1x := P2.X - P1.X;
  D1y := P2.Y - P1.Y;
  D2x := P3.X - P1.X;
  D2y := P3.Y - P1.Y;
  if (L2 > 1e-12) then
  begin
    Proj := D1x * Dx + D1y * Dy;
    if (Proj >= 0) and (Proj <= L2) then
    begin
      Proj := D2x * Dx + D2y * Dy;
      if (Proj >= 0) and (Proj <= L2) then
      begin
        TolSqL2 := Tolerance * Tolerance * L2;
        Cross1 := D1x * Dy - D1y * Dx;
        if (Cross1 * Cross1 <= TolSqL2) then
        begin
          Cross2 := D2x * Dy - D2y * Dx;
          if Cross2 * Cross2 <= TolSqL2 then
          begin
            AddPoint(P4);
            Exit;
          end;
        end;
      end;
    end;
  end else
  if (D1x * D1x + D1y * D1y <= Tolerance * Tolerance) and
     (D2x * D2x + D2y * D2y <= Tolerance * Tolerance) then
  begin
    AddPoint(P4);
    Exit;
  end;

  Accuracy := Tolerance * ToQuadTolerance;
  SqrtTolerance := FastSqrt(Tolerance);
  SqrtRemainingTolerance := SqrtTolerance * FastSqrt(1 - ToQuadTolerance);

  if (SqrtRemainingTolerance = 0) then
  begin
    AddPoint(P4);
    Exit;
  end;

  // Estimate how many equal-parameter cubic pieces are needed for the
  // cubic-to-quadratic approximation.
  MaxHypot2 := 432 * Accuracy * Accuracy;
  SubC1 := Subtract(ScalePoint(P2, 3), P1);
  SubC2 := Subtract(ScalePoint(P3, 3), P4);
  Error := Dot(Subtract(SubC2, SubC1), Subtract(SubC2, SubC1));

  if (MaxHypot2 <= 0) then
    QuadCount := 1
  else
  begin
    Ratio := Error / MaxHypot2;

    if (Ratio <= 1) then
      QuadCount := 1
    else
    if IsNan(Ratio) or IsInfinite(Ratio) or (Ratio >= MaxQuadPieces6) then
      QuadCount := MaxQuadPieces
    else
      QuadCount := Ceil(Power(Ratio, OneOverSix));

    if (QuadCount < 1) then
      QuadCount := 1
    else
    if (QuadCount > MaxQuadPieces) then
      QuadCount := MaxQuadPieces;
  end;

  // Fast path for single quadratic approximation (most common case):
  // Avoids CubicEval/CubicDerivative calls and any array allocation.
  // Note: SubC1 = 3*P2 - P1 and SubC2 = 3*P3 - P4 were already computed above.
  if (QuadCount = 1) then
  begin
    QuadP1.X := (SubC1.X + SubC2.X) * OneQuarter;
    QuadP1.Y := (SubC1.Y + SubC2.Y) * OneQuarter;

    EstimateQuadratic(P1, QuadP1, P4, SqrtRemainingTolerance, Params);

    n := Ceil(OneHalf * Params.Value / SqrtRemainingTolerance);
    if (n > 1) then
    begin
      Step := 1.0 / n;
      for i := 1 to n - 1 do
      begin
        T := DetermineQuadraticT(Params, i * Step);
        AddPoint(QuadraticEval(P1, QuadP1, P4, T));
      end;
    end;

    AddPoint(P4);
    Exit;
  end;

  if (QuadCount <= cStackQuadsCapacity) then
  begin
    // Use stack-allocated array
    Quads := @StackQuads[0];
    HeapQuads := nil;
  end else
  begin
    // Use heap-allocated array
    GetMem(HeapQuads, QuadCount * SizeOf(TQuadPiece));
    Quads := HeapQuads;
    // We have no try...except resource protection here on purpose.
    // The overhead is too high compared to the risk of a minor leak.
  end;

  Sum := 0;
  InvQuadCount := 1.0 / QuadCount;

  // Convert each cubic subsegment to its approximating quadratic and
  // estimate that quadratic's analytic flattening effort.
  for i := 0 to QuadCount - 1 do
  begin
    T0 := i * InvQuadCount;
    T1 := (i + 1) * InvQuadCount;
    DT := T1 - T0;

    SubP0 := CubicEval(P1, P2, P3, P4, T0);
    SubP3 := CubicEval(P1, P2, P3, P4, T1);

    // Exact control points of this cubic subsegment, using its endpoint
    // derivatives.
    SubC1 := Add(SubP0,
      ScalePoint(CubicDerivative(P1, P2, P3, P4, T0), DT / 3));
    SubC2 := Subtract(SubP3,
      ScalePoint(CubicDerivative(P1, P2, P3, P4, T1), DT / 3));

    Quads[i].P0 := SubP0;
    Quads[i].P1 := ScalePoint(
      Add(
        Subtract(ScalePoint(SubC1, 3), SubP0),
        Subtract(ScalePoint(SubC2, 3), SubP3)),
      OneQuarter);
    Quads[i].P2 := SubP3;

    EstimateQuadratic(Quads[i].P0, Quads[i].P1, Quads[i].P2, SqrtRemainingTolerance, Params);

    Quads[i].Params := Params;
    Sum := Sum + Params.Value;
  end;

  n := Ceil(OneHalf * Sum / SqrtRemainingTolerance);
  if (n < 1) then
    n := 1;

  Step := Sum / n;
  i := 1;
  ValSum := 0;

  // Distribute line samples across the quadratic pieces according to
  // their accumulated analytic flattening estimates.
  for QuadIdx := 0 to QuadCount - 1 do
  begin
    Params := Quads[QuadIdx].Params;
    Target := i * Step;

    while (Params.Value > 0) and (Target < ValSum + Params.Value) do
    begin
      T := DetermineQuadraticT(Params, (Target - ValSum) / Params.Value);

      AddPoint(QuadraticEval(
        Quads[QuadIdx].P0,
        Quads[QuadIdx].P1,
        Quads[QuadIdx].P2,
        T));

      Inc(i);
      if i = n + 1 then
        Break;

      Target := i * Step;
    end;

    ValSum := ValSum + Params.Value;
  end;

  AddPoint(P4);

  if (HeapQuads <> nil) then
    FreeMem(HeapQuads);
end;

//------------------------------------------------------------------------------
// Subdivision of cubic bezier using Wang's Bézier tessellation algorithm.
//------------------------------------------------------------------------------
procedure WangCubicBezierCurve(const P1, P2, P3, P4: TFloatPoint; const AddPoint: TAddPointEvent; const Tolerance: TFloat);
var
  EffectiveTolerance, Span: TFloat;
  dx12, dy12, dx23, dy23, dx34, dy34: TFloat;
  ddx1, ddy1, ddx2, ddy2: TFloat;
  max_dd2: TFloat;
  Count: Integer;
  OneOverCount: TFloat;
  i: Integer;
  t, mt: TFloat;
  p: TFloatPoint;
begin
  EffectiveTolerance := Tolerance;
  Span := Abs(P4.X - P1.X) + Abs(P4.Y - P1.Y) +
          Abs(P2.X - P1.X) + Abs(P2.Y - P1.Y) +
          Abs(P3.X - P2.X) + Abs(P3.Y - P2.Y) +
          Abs(P4.X - P3.X) + Abs(P4.Y - P3.Y);
  if Span > 0 then
    EffectiveTolerance := Min(EffectiveTolerance, Max(MinCubicTolerance, Span * 1e-3));

  dx12 := P2.X - P1.X;
  dy12 := P2.Y - P1.Y;
  dx23 := P3.X - P2.X;
  dy23 := P3.Y - P2.Y;
  dx34 := P4.X - P3.X;
  dy34 := P4.Y - P3.Y;

  ddx1 := dx23 - dx12;
  ddy1 := dy23 - dy12;
  ddx2 := dx34 - dx23;
  ddy2 := dy34 - dy23;

  max_dd2 := Max(ddx1 * ddx1 + ddy1 * ddy1, ddx2 * ddx2 + ddy2 * ddy2);

  Count := Ceil(Sqrt(Max(0.0, 6.0 * Sqrt(max_dd2) / (8.0 * EffectiveTolerance))));
  if Count < 1 then
    Count := 1;

  OneOverCount := 1.0 / Count;

  AddPoint(P1);

  for i := 1 to Count - 1 do
  begin
    t := i * OneOverCount;
    mt := 1.0 - t;

    p.X := P1.X * (mt * mt * mt) +
           P2.X * (3.0 * mt * mt * t) +
           P3.X * (3.0 * mt * t * t) +
           P4.X * (t * t * t);

    p.Y := P1.Y * (mt * mt * mt) +
           P2.Y * (3.0 * mt * mt * t) +
           P3.Y * (3.0 * mt * t * t) +
           P4.Y * (t * t * t);

    AddPoint(p);
  end;

  AddPoint(P4);
end;

//------------------------------------------------------------------------------
//
//      Quadratic Bezier curve flattening
//
//------------------------------------------------------------------------------
type
  TQuadraticBezierCurve = procedure(const P1, P2, P3: TFloatPoint; const AddPoint: TAddPointEvent; const Tolerance: TFloat);


//------------------------------------------------------------------------------
// Recursive subdivision using Paul de Casteljau's algorithm
//------------------------------------------------------------------------------
procedure RecursiveQuadraticBezierCurve(const P1, P2, P3: TFloatPoint; const AddPoint: TAddPointEvent; const Tolerance: TFloat);
const
  MaxRecursionDepth = 16;
var
  EffectiveTolerance, Span: TFloat;
  Depth: integer;

  procedure DoQuadraticBezierCurve(const P1, P2, P3: TFloatPoint);
  var
    P12, P23, P123: TFloatPoint;
  begin
    if (Depth >= MaxRecursionDepth) or (QuadraticBezierFlatness(P1, P2, P3) < EffectiveTolerance) then
      AddPoint(P1)
    else
    begin
      P12.X := (P1.X + P2.X) * 0.5;
      P12.Y := (P1.Y + P2.Y) * 0.5;
      P23.X := (P2.X + P3.X) * 0.5;
      P23.Y := (P2.Y + P3.Y) * 0.5;
      P123.X := (P12.X + P23.X) * 0.5;
      P123.Y := (P12.Y + P23.Y) * 0.5;

      if (P123.X = P1.X) and (P123.Y = P1.Y) then
      begin
        AddPoint(P1);
        Exit;
      end;

      Inc(Depth);
      DoQuadraticBezierCurve(P1, P12, P123);
      DoQuadraticBezierCurve(P123, P23, P3);
      Dec(Depth);
    end;
  end;

begin
  EffectiveTolerance := Tolerance;
  Span := Abs(P3.X - P1.X) + Abs(P3.Y - P1.Y) +
          Abs(P2.X - P1.X) + Abs(P2.Y - P1.Y) +
          Abs(P3.X - P2.X) + Abs(P3.Y - P2.Y);
  if Span > 0 then
    EffectiveTolerance := Min(EffectiveTolerance, Max(MinQuadraticTolerance, Span * 1e-3));

  Depth := 0;
  DoQuadraticBezierCurve(P1, P2, P3);
end;


//------------------------------------------------------------------------------
// Analytic subdivision using Raph Levien's algorithm
// License: Apache 2.0
// https://www.apache.org/licenses/LICENSE-2.0
//------------------------------------------------------------------------------
procedure RaphLevienQuadraticBezierCurve(const P1, P2, P3: TFloatPoint; const AddPoint: TAddPointEvent; const Tolerance: TFloat);
var
  EffectiveTolerance, Span: TFloat;
  x0, x2, Scale: Single;

  // Determine the x values and scaling to map to y=x^2
  procedure MapToBasic;
  var
    ddX: Single;
    ddY: Single;
    u0: Single;
    u2: Single;
    Cross: Single;
    OneOverCross: Single;
  begin
    ddX := 2 * P2.X - P1.X - P3.X;
    ddY := 2 * P2.Y - P1.Y - P3.Y;
    u0 := (P2.X - P1.X) * ddX + (P2.Y - P1.Y) * ddY;
    u2 := (P3.X - P2.X) * ddX + (P3.Y - P2.Y) * ddY;
    Cross := (P3.X - P1.X) * ddY - (P3.Y - P1.Y) * ddX;

    // Fix sporadic error with rasterization of some fonts
    if (Cross = 0) then
    begin
      Scale := 0;
      exit;
    end;

    OneOverCross := 1 / Cross;

    x0 := u0 * OneOverCross;
    x2 := u2 * OneOverCross;
    // There's probably a more elegant formulation of this...
    Scale := Abs(Cross) / (GR32_Math.Hypot(ddX, ddY) * Abs(x2 - x0));
  end;

  // Compute an approximation to int (1 + 4x^2) ^ -0.25 dx
  // This isn't especially good but will do.
  function ApproxMyint(x: Single): Single; {$IFDEF USEINLINING} inline; {$ENDIF}
  const
    d: Single = 0.67;
  begin
    Result := x / (1 - d + Math.Power(Math.IntPower(d, 4) + 0.25 * x * x, 0.25));
  end;

  // Approximate the inverse of the function above.
  // This is better.
  function ApproxInvMyint(x: Single): Single; {$IFDEF USEINLINING} inline; {$ENDIF}
  const
    b: Single = 0.39;
  begin
    Result := x * (1 - b + Sqrt(b * b + 0.25 * x * x));
  end;

  procedure Evaluate(t: Single);
  var
    mt: Single;
    mt_mt: Single;
    t_mt: Single;
    t_t: Single;
    Point: TFloatPoint;
  begin
    mt := 1 - t;
    mt_mt := mt * mt;
    t_mt := t * mt;
    t_t := t * t;

    Point.X := P1.X * mt_mt + 2 * P2.X * t_mt + P3.X * t_t;
    Point.Y := P1.Y * mt_mt + 2 * P2.Y * t_mt + P3.Y * t_t;

    AddPoint(Point);
  end;

var
  a0: Single;
  a2: Single;
  a2_less_a0: Single;
  Count: integer;
  OneOverCount: Single;
  u0: Single;
  u2: Single;
  u2_less_u0: Single;
  OneOver_u2_less_u0: Single;
  i: integer;
  u: Single;
  t: Single;
begin
  MapToBasic;

  EffectiveTolerance := Tolerance;
  Span := Abs(P3.X - P1.X) + Abs(P3.Y - P1.Y) +
          Abs(P2.X - P1.X) + Abs(P2.Y - P1.Y) +
          Abs(P3.X - P2.X) + Abs(P3.Y - P2.Y);
  if Span > 0 then
    EffectiveTolerance := Min(EffectiveTolerance, Max(MinQuadraticTolerance, Span * 1e-3));

  a0 := ApproxMyint(x0);
  a2 := ApproxMyint(x2);
  a2_less_a0 := a2 - a0;

  Count := Ceil(0.5 * Abs(a2_less_a0) * Sqrt(Scale / EffectiveTolerance));

  if (Count = 0) then
    exit;

  OneOverCount := 1 / Count;

  u0 := ApproxInvMyint(a0);
  u2 := ApproxInvMyint(a2);
  u2_less_u0 := u2 - u0;
  OneOver_u2_less_u0 := 1 / u2_less_u0;

  Evaluate(0);

  for i := 1 to Count-1 do
  begin
    u := ApproxInvMyint(a0 + ((a2_less_a0) * i) * OneOverCount);
    t := (u - u0) * OneOver_u2_less_u0;
    Evaluate(t);
  end;

  Evaluate(1);
end;

{$if (not defined(RecursiveCubicBezierCurve)) and (not defined(RaphLevienCubicBezierCurve)) and (not defined(WangCubicBezierCurve))}
  {$define RaphLevienCubicBezierCurve}
{$ifend}

var
  CubicBezierCurve: TCubicBezierCurve =
{$if defined(RecursiveCubicBezierCurve)}
    RecursiveCubicBezierCurve;
{$elseif defined(WangCubicBezierCurve)}
    WangCubicBezierCurve;
{$elseif defined(RaphLevienCubicBezierCurve)}
    RaphLevienCubicBezierCurve;
{$ifend}


{$if (not defined(RecursiveQuadraticBezierCurve)) and (not defined(RaphLevienQuadraticBezierCurve))}
  {$define RaphLevienQuadraticBezierCurve}
{$ifend}

var
  QuadraticBezierCurve: TQuadraticBezierCurve =
{$if defined(RecursiveQuadraticBezierCurve)}
    RecursiveQuadraticBezierCurve;
{$elseif defined(RaphLevienQuadraticBezierCurve)}
    RaphLevienQuadraticBezierCurve;
{$ifend}


//------------------------------------------------------------------------------
//
//      TCustomPath
//
//------------------------------------------------------------------------------
constructor TCustomPath.Create;
begin
  inherited;
  FControlPointOrigin := cpNone;
end;

procedure TCustomPath.AssignTo(Dest: TPersistent);
begin
  if (Dest is TCustomPath) then
  begin
    TCustomPath(Dest).Clear;
    TCustomPath(Dest).FCurrentPoint := FCurrentPoint;
    TCustomPath(Dest).FStartPoint := FStartPoint;
    TCustomPath(Dest).FLastControlPoint := FLastControlPoint;
    TCustomPath(Dest).FControlPointOrigin := FControlPointOrigin;
  end else
    inherited;
end;

function TCustomPath.AddPoint(const APoint: TFloatPoint): boolean;
begin
  Result := True;
end;

procedure TCustomPath.Arc(const P: TFloatPoint; StartAngle, EndAngle, Radius: TFloat);
begin
  DoArc(P, StartAngle, EndAngle, Radius);
  FControlPointOrigin := cpNone;
end;

procedure TCustomPath.EllipticalArc(ACenter: TFloatPoint; ARadiusX, ARadiusY: TFloat; ARotation: TFloat; AStartAngle, AEndAngle: TFloat; ACounterclockwise: Boolean);
begin
  DoEllipticalArc(ACenter, ARadiusX, ARadiusY, ARotation, AStartAngle, AEndAngle, ACounterclockwise);
  FControlPointOrigin := cpNone;
end;

procedure TCustomPath.EllipticalArc(AEndPoint: TFloatPoint; ARadiusX, ARadiusY: TFloat; ARotation: TFloat; APart: TArcPart; ASweep: TArcDirection);
begin
  DoEllipticalArc(AEndPoint, ARadiusX, ARadiusY, ARotation, APart, ASweep);
  FCurrentPoint := AEndPoint;
  FControlPointOrigin := cpNone;
end;

procedure TCustomPath.EllipticalArcRelative(AEndPoint: TFloatPoint; ARadiusX, ARadiusY: TFloat; ARotation: TFloat; APart: TArcPart; ASweep: TArcDirection);
begin
  EllipticalArc(OffsetPoint(AEndPoint, FCurrentPoint), ARadiusX, ARadiusY, ARotation, APart, ASweep);
end;

procedure TCustomPath.BeginPath;
begin
end;

procedure TCustomPath.Circle(const Cx, Cy, Radius: TFloat; Steps: Integer);
begin
  DoCircle(Cx, Cy, Radius, Steps);
end;

procedure TCustomPath.Circle(const Center: TFloatPoint; Radius: TFloat; Steps: Integer);
begin
  Circle(Center.X, Center.Y, Radius, Steps);
end;

procedure TCustomPath.Clear;
begin
  FCurrentPoint := FloatPoint(0, 0);
  FStartPoint := FloatPoint(0, 0);
  FLastControlPoint := FloatPoint(0, 0);
  FControlPointOrigin := cpNone;
end;

procedure TCustomPath.ClosePath;
begin
  EndPath(True);
end;

procedure TCustomPath.ConicTo(const P1, P: TFloatPoint);
begin
  DoQuadraticBezierCurve(P1, P); // From CurrentPoint
  AddPoint(P);
  FCurrentPoint := P;
  FLastControlPoint := P1;
  FControlPointOrigin := cpConic;
end;

procedure TCustomPath.ConicTo(const X1, Y1, X, Y: TFloat);
begin
  ConicTo(FloatPoint(X1, Y1), FloatPoint(X, Y));
end;

procedure TCustomPath.ConicTo(const X, Y: TFloat);
begin
  ConicTo(FloatPoint(X, Y));
end;

procedure TCustomPath.ConicTo(const P: TFloatPoint);
var
  P1: TFloatPoint;
begin
  if FControlPointOrigin = cpConic then
  begin
    P1.X := FCurrentPoint.X + (FCurrentPoint.X - FLastControlPoint.X);
    P1.Y := FCurrentPoint.Y + (FCurrentPoint.Y - FLastControlPoint.Y);
  end
  else
    P1 := FCurrentPoint;
  ConicTo(P1, P);
end;

procedure TCustomPath.ConicToRelative(const X, Y: TFloat);
begin
  ConicToRelative(FloatPoint(X, Y));
end;

procedure TCustomPath.ConicToRelative(const P: TFloatPoint);
var
  P1: TFloatPoint;
begin
  if FControlPointOrigin = cpConic then
  begin
    P1.X := FCurrentPoint.X - FLastControlPoint.X;
    P1.Y := FCurrentPoint.Y - FLastControlPoint.Y;
  end
  else
    P1 := FloatPoint(0, 0);

  ConicToRelative(P1, P);
end;

procedure TCustomPath.ConicToRelative(const X1, Y1, X, Y: TFloat);
begin
  ConicToRelative(FloatPoint(X1, Y1), FloatPoint(X, Y));
end;

procedure TCustomPath.ConicToRelative(const P1, P: TFloatPoint);
begin
  ConicTo(OffsetPoint(P1, FCurrentPoint), OffsetPoint(P, FCurrentPoint));
end;

procedure TCustomPath.CurveTo(const C1, C2, P: TFloatPoint);
begin
  DoCubicBezierCurve(C1, C2, P); // From CurrentPoint
  AddPoint(P);
  FCurrentPoint := P;
  FLastControlPoint := C2;
  FControlPointOrigin := cpCubic;
end;

procedure TCustomPath.CurveTo(const X1, Y1, X2, Y2, X, Y: TFloat);
begin
  CurveTo(FloatPoint(X1, Y1), FloatPoint(X2, Y2), FloatPoint(X, Y));
end;

procedure TCustomPath.CurveTo(const X2, Y2, X, Y: TFloat);
begin
  CurveTo(FloatPoint(X2, Y2), FloatPoint(X, Y));
end;

procedure TCustomPath.CurveTo(const C2, P: TFloatPoint);
var
  C1: TFloatPoint;
begin
  if FControlPointOrigin = cpCubic then
  begin
    C1.X := FCurrentPoint.X - (FLastControlPoint.X - FCurrentPoint.X);
    C1.Y := FCurrentPoint.Y - (FLastControlPoint.Y - FCurrentPoint.Y);
  end
  else
    C1 := FCurrentPoint;
  CurveTo(C1, C2, P);
end;

procedure TCustomPath.CurveToRelative(const X1, Y1, X2, Y2, X, Y: TFloat);
begin
  CurveToRelative(FloatPoint(X1, Y1), FloatPoint(X2, Y2), FloatPoint(X, Y));
end;

procedure TCustomPath.CurveToRelative(const X2, Y2, X, Y: TFloat);
begin
  CurveToRelative(FloatPoint(X2, Y2), FloatPoint(X, Y));
end;

procedure TCustomPath.CurveToRelative(const C1, C2, P: TFloatPoint);
begin
  CurveTo(OffsetPoint(C1, FCurrentPoint), OffsetPoint(C2, FCurrentPoint), OffsetPoint(P, FCurrentPoint));
end;

procedure TCustomPath.CurveToRelative(const C2, P: TFloatPoint);
var
  C1: TFloatPoint;
begin
  if FControlPointOrigin = cpCubic then
  begin
    C1.X := FCurrentPoint.X - FLastControlPoint.X;
    C1.Y := FCurrentPoint.Y - FLastControlPoint.Y;
  end
  else
    C1 := FloatPoint(0, 0);
  CurveToRelative(C1, C2, P);
end;

procedure TCustomPath.DoArc(const P: TFloatPoint; StartAngle, EndAngle, Radius: TFloat);
begin
{$if defined(CUSTOMPATH_PLACEHOLDERS)}
  LineTo(P);
{$ifend}
end;

procedure TCustomPath.DoCircle(const Cx, Cy, Radius: TFloat; Steps: Integer);
begin
{$if defined(CUSTOMPATH_PLACEHOLDERS)}
  Rectangle(FloatRect(Cx-Radius/2, Cy-Radius/2, Cx+Radius/2, Cy+Radius/2));
{$ifend}
end;

procedure TCustomPath.DoCubicBezierCurve(const P2, P3, P4: TFloatPoint);
begin
{$if defined(CUSTOMPATH_PLACEHOLDERS)}
  // P1 is FCurrentPoint
  LineTo(P2);
  LineTo(P3);
  // Caller will add P4
{$ifend}
end;

procedure TCustomPath.DoEllipse(const Cx, Cy, Rx, Ry: TFloat; Steps: Integer);
begin
{$if defined(CUSTOMPATH_PLACEHOLDERS)}
  Rectangle(FloatRect(Cx-Rx/2, Cy-Ry/2, Cx+Rx/2, Cy+Ry/2));
{$ifend}
end;

procedure TCustomPath.DoEllipticalArc(ACenter: TFloatPoint; ARadiusX, ARadiusY, ARotation, AStartAngle, AEndAngle: TFloat;
  ACounterclockwise: Boolean);
begin
{$if defined(CUSTOMPATH_PLACEHOLDERS)}
  LineTo(ACenter);
{$ifend}
end;

procedure TCustomPath.DoEllipticalArc(AEndPoint: TFloatPoint; ARadiusX, ARadiusY, ARotation: TFloat; APart: TArcPart;
  ASweep: TArcDirection);
begin
{$if defined(CUSTOMPATH_PLACEHOLDERS)}
  LineTo(AEndPoint);
{$ifend}
end;

procedure TCustomPath.DoQuadraticBezierCurve(const P2, P3: TFloatPoint);
begin
{$if defined(CUSTOMPATH_PLACEHOLDERS)}
  // P1 is FCurrentPoint
  LineTo(P2);
  // Caller will add P3
{$ifend}
end;

procedure TCustomPath.DoRectangle(const Rect: TFloatRect);
begin
  Polygon(GR32_VectorUtils.Rectangle(Rect));
end;

procedure TCustomPath.DoRoundRect(const Rect: TFloatRect; const Radius: TFloat);
begin
{$if defined(CUSTOMPATH_PLACEHOLDERS)}
  Rectangle(Rect);
{$ifend}
end;

procedure TCustomPath.Ellipse(const Cx, Cy, Rx, Ry: TFloat; Steps: Integer);
begin
  DoEllipse(Cx, Cy, Rx, Ry, Steps);
end;

procedure TCustomPath.Ellipse(Rx, Ry: TFloat; Steps: Integer);
begin
  Ellipse(FCurrentPoint.X, FCurrentPoint.Y, Rx, Ry);
end;

procedure TCustomPath.EndPath(Close: boolean = False);
begin
  if Close then
  begin
    FCurrentPoint := FStartPoint;
    FControlPointOrigin := cpNone;
  end;
end;

procedure TCustomPath.LineTo(const P: TFloatPoint);
begin
  AddPoint(P);
  FCurrentPoint := P;
  FControlPointOrigin := cpNone;
end;

procedure TCustomPath.HorizontalLineTo(const X: TFloat);
begin
  LineTo(FloatPoint(X, FCurrentPoint.Y));
end;

procedure TCustomPath.HorizontalLineToRelative(const X: TFloat);
begin
  LineToRelative(FloatPoint(X, 0));
end;

procedure TCustomPath.LineTo(const X, Y: TFloat);
begin
  LineTo(FloatPoint(X, Y));
end;

procedure TCustomPath.LineToRelative(const X, Y: TFloat);
begin
  LineToRelative(FloatPoint(X, Y));
end;

procedure TCustomPath.LineToRelative(const P: TFloatPoint);
begin
  LineTo(FloatPoint(FCurrentPoint.X + P.X, FCurrentPoint.Y + P.Y));
end;

procedure TCustomPath.MoveTo(const X, Y: TFloat);
begin
  MoveTo(FloatPoint(X, Y));
end;

procedure TCustomPath.MoveToRelative(const X, Y: TFloat);
begin
  MoveToRelative(FloatPoint(X, Y));
end;

procedure TCustomPath.MoveToRelative(const P: TFloatPoint);
begin
  MoveTo(FloatPoint(FCurrentPoint.X + P.X, FCurrentPoint.Y + P.Y));
end;

procedure TCustomPath.Rectangle(const Rect: TFloatRect);
begin
  DoRectangle(Rect);
end;

procedure TCustomPath.RoundRect(const Rect: TFloatRect; const Radius: TFloat);
begin
  DoRoundRect(Rect, Radius);
end;

procedure TCustomPath.VerticalLineTo(const Y: TFloat);
begin
  LineTo(FloatPoint(FCurrentPoint.X, Y));
end;

procedure TCustomPath.VerticalLineToRelative(const Y: TFloat);
begin
  LineToRelative(FloatPoint(0, Y));
end;

procedure TCustomPath.Polygon(const APoints: TArrayOfFloatPoint);
begin
  if (Length(APoints) = 0) then
    Exit;

  BeginUpdate;

  MoveTo(APoints[0]); // Implicitly ends any current path

  // Offset=1 because we've already added the first vertex
  PolyLine(APoints, 1);
  EndPath(True);

  EndUpdate;
end;

procedure TCustomPath.PolyPolygon(const APoints: TArrayOfArrayOfFloatPoint);
var
  i: Integer;
begin
  if Length(APoints) = 0 then
    Exit;

  BeginUpdate;

  for i := 0 to High(APoints) do
    Polygon(APoints[i]);

  EndUpdate;
end;

procedure TCustomPath.PolyLine(const APoints: TArrayOfFloatPoint; AOffset: integer);
var
  i: Integer;
begin
  if (AOffset > High(APoints)) then
    Exit;

  BeginUpdate;

  for i := AOffset to High(APoints) do
    LineTo(APoints[i]);

  EndUpdate;
end;

procedure TCustomPath.PolyPolyline(const APoints: TArrayOfArrayOfFloatPoint);
var
  i: Integer;
begin
  if Length(APoints) = 0 then
    Exit;

  BeginUpdate;

  for i := 0 to High(APoints) do
  begin
    if (i > 0) then
      EndPath;
    Polyline(APoints[i]);
  end;

  EndUpdate;
end;

procedure TCustomPath.MoveTo(const P: TFloatPoint);
begin
  FCurrentPoint := P;
  FStartPoint := P;
  FControlPointOrigin := cpNone;
end;

//------------------------------------------------------------------------------
//
//      TFlattenedPath
//
//------------------------------------------------------------------------------
procedure TFlattenedPath.EndPath(Close: boolean = False);
var
  n: Integer;
begin
  if (FPointIndex = 0) then
    exit;

  // If the last (and only) point was a MoveTo, then just ignore it and clear the buffer
  if (LastWasPassive) then
  begin
    ClearPoints;
    exit;
  end;

  if (Close) then
  begin
    AddPoint(FPoints[0]);
    Inc(FClosedCount);
  end;

  inherited;

  // Grow path list
  n := Length(FPath);
  SetLength(FPath, n + 1);
  SetLength(FClosed, n + 1);

  // Save vertex buffer in path list
  FPath[n] := Copy(FPoints, 0, FPointIndex);
  FClosed[n] := Close;

  ClearPoints;

  DoEndPath;
end;

procedure TFlattenedPath.Clear;
begin
  inherited;

  // Clear path list
  FPath := nil;
  FClosed := nil;
  FClosedCount := 0;
  // ...and vertex buffer
  ClearPoints;
end;

procedure TFlattenedPath.ClearPoints;
begin
  // Reset vertex counter...
  FPointIndex := 0;
  // ...but try to be clever about buffer size to minimize
  // reallocation and memory waste
  if (Length(FPoints) > VertexBufferSizeLow) then
    SetLength(FPoints, VertexBufferSizeLow);
  // FPoints := nil;
end;

constructor TFlattenedPath.Create;
begin
  inherited;

  FCubicBezierTolerance := CBezierTolerance;
  FQuadraticBezierTolerance := QBezierTolerance;
  FEllipticalArcTolerance := CArcTolerance;
end;

procedure TFlattenedPath.DoBeginPath;
begin
  EndPath; //implicitly finish a prior path

  if (Assigned(FOnBeginPath)) then
    FOnBeginPath(Self);
end;

procedure TFlattenedPath.DoEndPath;
begin
  if (Assigned(FOnEndPath)) then
    FOnEndPath(Self);

  Changed;
end;

procedure TFlattenedPath.DoArc(const P: TFloatPoint; StartAngle, EndAngle, Radius: TFloat);
begin
  PolyLine(BuildArc(P, StartAngle, EndAngle, Radius));
end;

procedure TFlattenedPath.DoCircle(const Cx, Cy, Radius: TFloat; Steps: Integer);
begin
  Polygon(GR32_VectorUtils.Circle(Cx, Cy, Radius, Steps));
end;

procedure TFlattenedPath.DoCubicBezierCurve(const P2, P3, P4: TFloatPoint);
begin
  CubicBezierCurve(CurrentPoint, P2, P3, P4, AddPoint, CubicBezierTolerance);
end;

procedure TFlattenedPath.DoEllipse(const Cx, Cy, Rx, Ry: TFloat; Steps: Integer);
begin
  Polygon(GR32_VectorUtils.Ellipse(Cx, Cy, Rx, Ry, Steps));
end;

procedure TFlattenedPath.DoEllipticalArc(AEndPoint: TFloatPoint; ARadiusX, ARadiusY, ARotation: TFloat; APart: TArcPart;
  ASweep: TArcDirection);
const
  MINSTEPS = 6;
var
  p1, p2: TFloatPoint;
  dx, dy: TFloat;
  rx, ry: TFloat;
  SinPhi, CosPhi: TFloat;
  dpx, dpy: TFloat;
  ux, uy, uLength: TFloat;
  s, Factor: TFloat;
  wx, wy: TFloat;
  rwx, rwy: TFloat;
  c: TFloatPoint;
  e1x, e1y, e2x, e2y: TFloat;
  StartAngle, DeltaAngle: TFloat;
  LargeArcFlag, SweepFlag: Boolean;
  EffectiveRadius, StepAngle, Alpha: TFloat;
  Steps, i: Integer;
  U_x, U_y, V_x, V_y: TFloat;
  SinStep, CosStep: TFloat;
  SinA, CosA, NewCosA: TFloat;
  Pt: TFloatPoint;
begin
  p1 := CurrentPoint;
  p2 := AEndPoint;

  // If start point equals end point, nothing to draw
  if (Abs(p1.X - p2.X) < 1e-6) and (Abs(p1.Y - p2.Y) < 1e-6) then
    Exit;

  rx := Abs(ARadiusX);
  ry := Abs(ARadiusY);

  // If radii are degenerate (0), draw straight line to target
  if (rx < 1e-6) or (ry < 1e-6) then
  begin
    LineTo(p2);
    Exit;
  end;

  LargeArcFlag := (APart = apMajor);
  SweepFlag    := (ASweep = adPositive);

  // Half-distance vector d = (p1 - p2) / 2
  dx := (p1.X - p2.X) * 0.5;
  dy := (p1.Y - p2.Y) * 0.5;

  // d' = R(-phi) * d (rotate by -phi)
  GR32_Math.SinCos(ARotation, SinPhi, CosPhi);
  dpx := CosPhi * dx + SinPhi * dy;
  dpy := -SinPhi * dx + CosPhi * dy;

  // u = d' / r (scale by 1/r)
  ux := dpx / rx;
  uy := dpy / ry;

  // Check u length
  uLength := Sqrt(ux * ux + uy * uy);
  if uLength > 1.0 then
  begin
    // Radii scaling factor if points are too far apart for radii
    rx := rx * uLength;
    ry := ry * uLength;
    ux := ux / uLength;
    uy := uy / uLength;
    uLength := 1.0;
  end;

  // Center displacement factor s in scaled parameter space
  if LargeArcFlag <> SweepFlag then
    s := 1.0
  else
    s := -1.0;

  Factor := s * Sqrt(Max(0, 1.0 - uLength * uLength)) / uLength;
  wx := Factor * uy;
  wy := -Factor * ux;

  // Reconstruct ellipse center c = (p1 + p2)/2 + R(phi) * (r * w)
  rwx := rx * wx;
  rwy := ry * wy;
  c.X := (p1.X + p2.X) * 0.5 + (CosPhi * rwx - SinPhi * rwy);
  c.Y := (p1.Y + p2.Y) * 0.5 + (SinPhi * rwx + CosPhi * rwy);

  // Start vector e1 = u - w, End vector e2 = -u - w on parameter unit circle
  e1x := ux - wx;
  e1y := uy - wy;
  e2x := -ux - wx;
  e2y := -uy - wy;

  StartAngle := ArcTan2(e1y, e1x);
  DeltaAngle := ArcTan2(e1x * e2y - e1y * e2x, e1x * e2x + e1y * e2y);

  if SweepFlag then
  begin
    if (DeltaAngle < 0) then
      DeltaAngle := DeltaAngle + 2 * Pi;
  end else
  begin
    if (DeltaAngle > 0) then
      DeltaAngle := DeltaAngle - 2 * Pi;
  end;

  EffectiveRadius := Max(rx, ry);
  Alpha := 2 * ArcCos(Max(-1.0, Min(1.0, 1.0 - EllipticalArcTolerance / Max(EffectiveRadius, EllipticalArcTolerance))));
  if Alpha > 1e-6 then
    Steps := Max(MINSTEPS, Ceil(Abs(DeltaAngle) / Alpha))
  else
    Steps := MINSTEPS;

  StepAngle := DeltaAngle / Steps;

  U_x := rx * CosPhi;
  U_y := rx * SinPhi;
  V_x := -ry * SinPhi;
  V_y := ry * CosPhi;

  GR32_Math.SinCos(StepAngle, SinStep, CosStep);
  GR32_Math.SinCos(StartAngle, SinA, CosA);

  BeginUpdate;
  try
    for i := 1 to Steps-1 do
    begin
      NewCosA := CosA * CosStep - SinA * SinStep;
      SinA := SinA * CosStep + CosA * SinStep;
      CosA := NewCosA;

      Pt.X := c.X + U_x * CosA + V_x * SinA;
      Pt.Y := c.Y + U_y * CosA + V_y * SinA;
      LineTo(Pt);
    end;

    // Ensure the final step snaps to the target end point to avoid minor
    // floating point recurrence drift (e.g. a chain of calls to
    // EllipticalArc).
    if Steps > 0 then
      LineTo(p2);

  finally
    EndUpdate;
  end;
end;

procedure TFlattenedPath.DoEllipticalArc(ACenter: TFloatPoint; ARadiusX, ARadiusY, ARotation, AStartAngle, AEndAngle: TFloat;
  ACounterclockwise: Boolean);
var
  SweepAngle: TFloat;
  Steps: Integer;
  StepAngle, Alpha: TFloat;
  SinRot, CosRot: TFloat;
  Ux, Uy, Vx, Vy: TFloat;
  CosStep, SinStep: TFloat;
  CosA, SinA, NewCosA: TFloat;
  I: Integer;
  Pt: TFloatPoint;
  EffectiveRadius: TFloat;
const
  MINSTEPS = 6;
  OneOver2Pi: Single = 1 / (2 * Pi);
begin
  ARadiusX := Abs(ARadiusX);
  ARadiusY := Abs(ARadiusY);

  if (ARadiusX < 1e-6) or (ARadiusY < 1e-6) then
  begin
    LineTo(ACenter);
    Exit;
  end;

  // Compute sweep angle according to HTML5 canvas specification
  SweepAngle := AEndAngle - AStartAngle;
  if ACounterclockwise then
  begin
    if SweepAngle > 0 then
      SweepAngle := SweepAngle - 2 * Pi * (Trunc(SweepAngle * OneOver2Pi) + 1);
    if SweepAngle <= -2 * Pi then
      SweepAngle := -2 * Pi;
  end else
  begin
    if SweepAngle < 0 then
      SweepAngle := SweepAngle + 2 * Pi * (Trunc(-SweepAngle * OneOver2Pi) + 1);
    if SweepAngle >= 2 * Pi then
      SweepAngle := 2 * Pi;
  end;

  if Abs(SweepAngle) < 1e-6 then
  begin
    GR32_Math.SinCos(ARotation, SinRot, CosRot);
    GR32_Math.SinCos(AStartAngle, SinA, CosA);
    Ux := ARadiusX * CosRot;
    Uy := ARadiusX * SinRot;
    Vx := -ARadiusY * SinRot;
    Vy := ARadiusY * CosRot;
    Pt.X := ACenter.X + Ux * CosA + Vx * SinA;
    Pt.Y := ACenter.Y + Uy * CosA + Vy * SinA;
    LineTo(Pt);
    Exit;
  end;

  EffectiveRadius := Max(ARadiusX, ARadiusY);
  Alpha := 2 * ArcCos(Max(-1.0, Min(1.0, 1.0 - EllipticalArcTolerance / Max(EffectiveRadius, EllipticalArcTolerance))));
  if Alpha > 1e-6 then
    Steps := Max(MINSTEPS, Ceil(Abs(SweepAngle) / Alpha))
  else
    Steps := MINSTEPS;

  StepAngle := SweepAngle / Steps;

  GR32_Math.SinCos(ARotation, SinRot, CosRot);
  Ux := ARadiusX * CosRot;
  Uy := ARadiusX * SinRot;
  Vx := -ARadiusY * SinRot;
  Vy := ARadiusY * CosRot;

  GR32_Math.SinCos(StepAngle, SinStep, CosStep);
  GR32_Math.SinCos(AStartAngle, SinA, CosA);

  BeginUpdate;
  try
    Pt.X := ACenter.X + Ux * CosA + Vx * SinA;
    Pt.Y := ACenter.Y + Uy * CosA + Vy * SinA;
    LineTo(Pt);

    for I := 1 to Steps do
    begin
      NewCosA := CosA * CosStep - SinA * SinStep;
      SinA    := SinA * CosStep + CosA * SinStep;
      CosA    := NewCosA;

      Pt.X := ACenter.X + Ux * CosA + Vx * SinA;
      Pt.Y := ACenter.Y + Uy * CosA + Vy * SinA;

      LineTo(Pt);
    end;
  finally
    EndUpdate;
  end;
end;

procedure TFlattenedPath.DoQuadraticBezierCurve(const P2, P3: TFloatPoint);
begin
  QuadraticBezierCurve(CurrentPoint, P2, P3, AddPoint, QuadraticBezierTolerance);
end;

procedure TFlattenedPath.DoRoundRect(const Rect: TFloatRect; const Radius: TFloat);
begin
  Polygon(GR32_VectorUtils.RoundRect(Rect, Radius));
end;

procedure TFlattenedPath.MoveTo(const P: TFloatPoint);
begin
  EndPath;

  inherited;

  // If the last vertex was also a MoveTo then just move the vertex we have stored.
  // Since a MoveTo will purge the buffer, set FPointIndex=0, and then add a point,
  // FPointIndex should be 1 at this point.
  if (LastWasPassive) and (FPointIndex > 0) then
  begin

    Assert(FPointIndex = 1);
    FPoints[0] := P;

  end else
  begin

    AddPoint(P);
    LastWasPassive := True;

  end;
end;

function TFlattenedPath.AddPoint(const APoint: TFloatPoint): boolean;
var
  p: TFloatPoint;
begin
  if (FPointIndex = 0) then
    DoBeginPath;

  // Is the point different from the last one added to the buffer?
  Result := (LastWasPassive) or (FPointIndex = 0) or
    (Abs(APoint.X-FPoints[FPointIndex-1].X) > AddPointPackTolerance) or
    (Abs(APoint.Y-FPoints[FPointIndex-1].Y) > AddPointPackTolerance);

{$if (defined(PATH_ADDPOINT_PACKING)) and (not defined(PATH_ADDPOINT_NOPACKING))}
  if (not Result) then
    exit;
{$ifend}

  // Work around for Delphi compiler bug.
  // We'll get an AV on the assignment below without it.
  p := APoint;

  // Grow buffer if required
  if (FPointIndex > High(FPoints)) then
    SetLength(FPoints, Length(FPoints) + VertexBufferSizeGrow);

  // Add vertex to buffer
  FPoints[FPointIndex] := p;
  Inc(FPointIndex);

  LastWasPassive := False;
end;

procedure TFlattenedPath.AssignTo(Dest: TPersistent);
var
  i: Integer;
begin
  if (Dest is TFlattenedPath) then
  begin
    TFlattenedPath(Dest).BeginUpdate;
    try
      inherited;

      TFlattenedPath(Dest).DoBeginPath;
      SetLength(TFlattenedPath(Dest).FPath, Length(FPath));
      for i := 0 to High(FPath) do
      begin
        SetLength(TFlattenedPath(Dest).FPath[i], Length(FPath[i]));
        Move(FPath[i, 0], TFlattenedPath(Dest).FPath[i, 0], Length(FPath[i]) * SizeOf(TFloatPoint));
      end;
      TFlattenedPath(Dest).FClosed := FClosed;
      TFlattenedPath(Dest).FClosedCount := FClosedCount;
      TFlattenedPath(Dest).DoEndPath;

      TFlattenedPath(Dest).Changed;

      TFlattenedPath(Dest).FCubicBezierTolerance := FCubicBezierTolerance;
      TFlattenedPath(Dest).FQuadraticBezierTolerance := FQuadraticBezierTolerance;
      TFlattenedPath(Dest).FEllipticalArcTolerance := FEllipticalArcTolerance;
    finally
      TFlattenedPath(Dest).EndUpdate;
    end;
  end else
    inherited;
end;

function TFlattenedPath.GetPoints: TArrayOfFloatPoint;
begin
  Result := Copy(FPoints, 0, FPointIndex);
end;


//------------------------------------------------------------------------------
//
//      TCustomCanvas
//
//------------------------------------------------------------------------------
procedure TCustomCanvas.AssignTo(Dest: TPersistent);
begin
  if (Dest is TCustomCanvas) then
  begin
    TCustomCanvas(Dest).BeginUpdate;
    inherited;
    TCustomCanvas(Dest).Transformation := FTransformation;
    TCustomCanvas(Dest).EndUpdate;
  end else
    inherited;
end;

procedure TCustomCanvas.DoChanged;
begin
  inherited;

  DrawPath(Self);
  Clear;
end;

procedure TCustomCanvas.SetTransformation(const Value: TTransformation);
begin
  if FTransformation <> Value then
  begin
    FTransformation := Value;
    Changed;
  end;
end;


//------------------------------------------------------------------------------
//
//      TCustomCanvas32
//
//------------------------------------------------------------------------------
constructor TCustomCanvas32.Create(ABitmap: TCustomBitmap32);
begin
  if (ABitmap = nil) then
    raise Exception.Create('Bitmap parameter required');

  inherited Create;

  FBitmap := ABitmap;
  FRenderer := GetPolygonRendererClass.Create;
  // No need to set Bitmap here. It's done in DrawPath()
  // FRenderer.Bitmap := ABitmap;
  FBrushes := TBrushCollection.Create(Self);
  FBrushes.OnChange := BrushCollectionChangeHandler;
end;

destructor TCustomCanvas32.Destroy;
begin
  FBrushes.Free;
  FRenderer.Free;
  inherited;
end;

procedure TCustomCanvas32.AssignTo(Dest: TPersistent);
begin
  if (Dest is TCustomCanvas32) then
  begin
    TCustomCanvas32(Dest).BeginUpdate;
    inherited;
    // DONE : Shouldn't this be .FBitmap.Assign(FBitmap)?
    // No, because TCustomCanvas32 doesn't own the bitmap; It just references it.
    TCustomCanvas32(Dest).FBitmap := FBitmap;

    TCustomCanvas32(Dest).FRenderer.Assign(FRenderer);
    TCustomCanvas32(Dest).FBrushes.Assign(FBrushes);
    TCustomCanvas32(Dest).Changed;
    TCustomCanvas32(Dest).EndUpdate;
  end else
    inherited;
end;

procedure TCustomCanvas32.BrushCollectionChangeHandler(Sender: TObject);
begin
  Changed;
end;

procedure TCustomCanvas32.DrawPath(const Path: TFlattenedPath);
var
  ClipRect: TFloatRect;
  i: Integer;
  Closed: boolean;
begin
  if (Length(Path.Path) = 0) then
    exit;

  ClipRect := FloatRect(Bitmap.ClipRect);
  Renderer.Bitmap := Bitmap;

  // Simple case: All paths are closed or all paths are open
  if (Path.ClosedCount = 0) or (Path.ClosedCount = Length(Path.Path)) then
  begin
    Closed := (Path.ClosedCount > 0);
    for i := 0 to FBrushes.Count-1 do
      if FBrushes[i].Visible then
        FBrushes[i].PolyPolygonFS(Renderer, Path.Path, ClipRect, Transformation, Closed);
  end else
  // Not so simple case: Some paths are closed, some are open
  begin
    for i := 0 to FBrushes.Count-1 do
      if FBrushes[i].Visible then
        FBrushes[i].PolyPolygonMixedFS(Renderer, Path.Path, ClipRect, Transformation, Path.PathClosed);
  end;
end;

function TCustomCanvas32.GetFont: TFont;
var
  FontSupport: IFontSupport;
begin
  if (FFont = nil) then
  begin
    if (Supports(Bitmap.Backend, IFontSupport, FontSupport)) then
      FFont := FontSupport.Font
    else
      raise Exception.Create(RCStrInappropriateBackend);
  end;
  Result := FFont;
end;

function TCustomCanvas32.GetFontFaceMetrics(const Layout: TTextLayout; var FontFaceMetrics: TFontFaceMetrics32): boolean;
var
  TextToPath2: ITextToPathSupport2;
begin
  if (Supports(Bitmap.Backend, ITextToPathSupport2, TextToPath2)) then
    Result := TextToPath2.GetFontFaceMetrics(Layout, FontFaceMetrics)
  else
    raise Exception.Create(RCStrInappropriateBackend);
end;

class function TCustomCanvas32.GetPolygonRendererClass: TPolygonRenderer32Class;
begin
  Result := DefaultPolygonRendererClass;
end;

function TCustomCanvas32.GetRendererClassName: string;
begin
  Result := FRenderer.ClassName;
end;

function TCustomCanvas32.GetGlyphMetrics(const Text: string; var GlyphMetrics: TGlyphStringMetrics32): boolean;
var
  TextToPath2: ITextToPathSupport2;
begin
  if (Supports(Bitmap.Backend, ITextToPathSupport2, TextToPath2)) then
    Result := TextToPath2.GetGlyphMetrics(Text, GlyphMetrics)
  else
    raise Exception.Create(RCStrInappropriateBackend);
end;

function TCustomCanvas32.GetKerning(const Text: string; var Kerning: TGlyphStringKerning): boolean;
var
  KerningSupport: IFontKerningSupport;
  Codepoints: TCodepointString;
  i: integer;
begin
  if (Length(Text) < 2) then
  begin
    SetLength(Kerning, 0);
    Exit(False);
  end;

  if (not Supports(Bitmap.Backend, IFontKerningSupport, KerningSupport)) then
  begin
    SetLength(Kerning, Length(Text)-1);
    FillChar(Kerning[0], Length(Kerning)*SizeOf(Single), 0);
    Exit(False);
  end;

  SetLength(Codepoints, Length(Text));
  for i := 0 to High(Codepoints) do
    Codepoints[i] := Ord(Text[i+1]);

  Kerning := KerningSupport.GetCodepointKerningPairs(Codepoints);
  Result := True;
end;

function TCustomCanvas32.GetKerningPair(FirstChar, SecondChar: char): Single;
var
  KerningSupport: IFontKerningSupport;
begin
  if (not Supports(Bitmap.Backend, IFontKerningSupport, KerningSupport)) then
    Exit(0.0);

  Result := KerningSupport.GetCodepointKerningPair(Ord(FirstChar), Ord(SecondChar));
end;

function TCustomCanvas32.ShapeText(const Text: string; const Layout: TTextLayout; out ShapedRun: TShapedGlyphRun32): boolean;
var
  ShapingSupport: ITextShapingSupport;
begin
  if (Supports(Bitmap.Backend, ITextShapingSupport, ShapingSupport)) then
    Result := ShapingSupport.ShapeText(Text, Layout, ShapedRun)
  else
    raise Exception.Create(RCStrInappropriateBackend);
end;

procedure TCustomCanvas32.RenderShapedGlyph(GlyphID: Cardinal; X, Y: TFloat);
var
  ShapingSupport: ITextShapingSupport;
begin
  if (Supports(Bitmap.Backend, ITextShapingSupport, ShapingSupport)) then
    ShapingSupport.GetGlyphOutline(GlyphID, Self, X, Y)
  else
    raise Exception.Create(RCStrInappropriateBackend);
end;

function TCustomCanvas32.GetSingleGlyphMetrics(GlyphID: Cardinal; out Metrics: TGlyphMetrics32): boolean;
var
  ShapingSupport: ITextShapingSupport;
begin
  if (Supports(Bitmap.Backend, ITextShapingSupport, ShapingSupport)) then
    Result := ShapingSupport.GetSingleGlyphMetrics(GlyphID, Metrics)
  else
    raise Exception.Create(RCStrInappropriateBackend);
end;

function TCustomCanvas32.MeasureText(const DstRect: TFloatRect; const Text: string; const Layout: TTextLayout): TFloatRect;
var
  TextToPath: ITextToPathSupport;
  TextToPath2: ITextToPathSupport2;
begin
  if (Supports(Bitmap.Backend, ITextToPathSupport2, TextToPath2)) then
    Result := TextToPath2.MeasureText(DstRect, Text, Layout)
  else
  if (Supports(Bitmap.Backend, ITextToPathSupport, TextToPath)) then
    Result := TextToPath.MeasureText(DstRect, Text, LayoutToTextFlags(Layout))
  else
    raise Exception.Create(RCStrInappropriateBackend);
end;

function TCustomCanvas32.MeasureText(const DstRect: TFloatRect; const Text: string; Flags: Cardinal): TFloatRect;
var
  Layout: TTextLayout;
begin
  Layout := DefaultTextLayout;
  TextFlagsToLayout(Flags, Layout);
  Result := MeasureText(DstRect, Text, Layout);
end;

procedure TCustomCanvas32.RenderText(const DstRect: TFloatRect; const Text: string; const Layout: TTextLayout);
var
  TextToPath: ITextToPathSupport;
  TextToPath2: ITextToPathSupport2;
begin
  if (Supports(Bitmap.Backend, ITextToPathSupport2, TextToPath2)) then
    TextToPath2.TextToPath(Self, DstRect, Text, Layout)
  else
  if (Supports(Bitmap.Backend, ITextToPathSupport, TextToPath)) then
    TextToPath.TextToPath(Self, DstRect, Text, LayoutToTextFlags(Layout))
  else
    raise Exception.Create(RCStrInappropriateBackend);
end;

procedure TCustomCanvas32.RenderText(const DstRect: TFloatRect; const Text: string; Flags: Cardinal);
var
  Layout: TTextLayout;
begin
  Layout := DefaultTextLayout;
  TextFlagsToLayout(Flags, Layout);
  RenderText(DstRect, Text, Layout);
end;

procedure TCustomCanvas32.RenderText(X, Y: TFloat; const Text: string);
begin
  RenderText(X, Y, Text, DefaultTextLayout);
end;

procedure TCustomCanvas32.RenderText(X, Y: TFloat; const Text: string; const Layout: TTextLayout);
var
  TextToPath: ITextToPathSupport;
  TextToPath2: ITextToPathSupport2;
begin
  if (Supports(Bitmap.Backend, ITextToPathSupport2, TextToPath2)) then
    TextToPath2.TextToPath(Self, X, Y, Text, Layout)
  else
  if (Supports(Bitmap.Backend, ITextToPathSupport, TextToPath)) then
    TextToPath.TextToPath(Self, X, Y, Text, LayoutToTextFlags(Layout))
  else
    raise Exception.Create(RCStrInappropriateBackend);
end;

procedure TCustomCanvas32.RenderText(X, Y: TFloat; const Text: string; Flags: Cardinal);
var
  Layout: TTextLayout;
begin
  Layout := DefaultTextLayout;
  TextFlagsToLayout(Flags, Layout);
  RenderText(X, Y, Text, Layout);
end;

procedure TCustomCanvas32.SetRenderer(ARenderer: TPolygonRenderer32);
begin
  if (ARenderer <> nil) and (FRenderer <> ARenderer) then
  begin
    if (FRenderer <> nil) then
      FRenderer.Free;
    FRenderer := ARenderer;
    Changed;
  end;
end;

procedure TCustomCanvas32.SetRendererClassName(const Value: string);
var
  RendererClass: TPolygonRenderer32Class;
begin
  if (Value <> '') and (FRenderer.ClassName <> Value) and (PolygonRendererList <> nil) then
  begin
    RendererClass := PolygonRendererList.Find(Value);
    if (RendererClass <> nil) then
      Renderer := RendererClass.Create;
  end;
end;

//------------------------------------------------------------------------------
//
//      TCanvas32
//
//------------------------------------------------------------------------------
constructor TCanvas32.Create(ABitmap: TBitmap32);
begin
  inherited Create(ABitmap);
end;

function TCanvas32.GetBitmap: TBitmap32;
begin
  Result := TBitmap32(inherited Bitmap);
end;

end.
