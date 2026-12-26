unit GR32.SVG.Stroke;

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
  GR32,
  GR32_Paths,
  GR32_Polygons,
  GR32_Transforms,
  GR32.SVG.Path;

//------------------------------------------------------------------------------
// The Arc endpoint fallback(*) algorithms implemented here are based on research
// done by Tavmjong Bah: http://tavmjong.free.fr/SVG/LINEJOIN_STUDY/#arcs
// We implement Tav's option 2 and 3 here.
//
// *) A fallback is applied when the two outer arcs of a stroked curve doesn't
//    intersect.
//------------------------------------------------------------------------------


//------------------------------------------------------------------------------
//
//      Endpoint Tangent & Curvature Types
//
//------------------------------------------------------------------------------
type
  // Analytical geometry at one endpoint of a path segment in stroke space.
  // Curvature is signed: positive when curving toward (-Tangent.Y, Tangent.X),
  // negative when curving away, and 0 for straight segments.
  TSvgCurveEndpoint = record
    Point: TFloatPoint;
    Tangent: TFloatPoint;
    Curvature: TFloat;
    IsValid: Boolean;
  end;

  TSvgSegmentEndpoints = record
    Start: TSvgCurveEndpoint;
    Finish: TSvgCurveEndpoint;
  end;

  TSvgSubpathEndpoints = TArray<TSvgSegmentEndpoints>;
  TSvgPathEndpoints = TArray<TSvgSubpathEndpoints>;

//------------------------------------------------------------------------------
//
//      Analytical Endpoint Evaluation
//
//------------------------------------------------------------------------------

// Evaluate start/finish unit tangents and signed curvatures for a line segment.
function EvaluateLineEndpoints(const P0, P1: TFloatPoint): TSvgSegmentEndpoints;

// Evaluate start/finish unit tangents and signed curvatures for a quadratic Bezier curve.
function EvaluateConicEndpoints(const P0, P1, P2: TFloatPoint): TSvgSegmentEndpoints;

// Evaluate start/finish unit tangents and signed curvatures for a cubic Bezier curve.
function EvaluateCurveEndpoints(const P0, C1, C2, P3: TFloatPoint): TSvgSegmentEndpoints;

// Evaluate start/finish unit tangents and signed curvatures for an SVG elliptical arc.
function EvaluateEllipticalArcEndpoints(const P0, P1: TFloatPoint;
  ARadiusX, ARadiusY, ARotation: TFloat; APart: TArcPart; ASweep: TArcDirection): TSvgSegmentEndpoints;

// Extract transformed per-segment endpoint tangents and curvatures for all subpaths
// in ASvgPathCommands without flattening.
function ExtractPathSegmentEndpoints(ACommands: TSvgPathCommands; ATransformation: TAffineTransformation): TSvgPathEndpoints; overload;
function ExtractPathSegmentEndpoints(ACommands: TSvgPathCommands; ATransformation: TAffineTransformation; out ASubpathClosed: TPolyClosedState): TSvgPathEndpoints; overload;

//------------------------------------------------------------------------------
//
//      arcs Line Join Solver & Tessellation
//
//------------------------------------------------------------------------------
type
  TSvgDoublePoint = record
    X, Y: Double;
  end;

  // Represents one side of an outer stroke offset edge at a join vertex:
  // either a straight ray (IsCurved = False) or a circular arc (IsCurved = True).
  TSvgOffsetEdge = record
    Origin: TFloatPoint;      // Outer offset endpoint Qk = P + h * N_outer
    Direction: TFloatPoint;   // Unit extension direction (+T1 for incoming, -T2 for outgoing)
    OuterNormal: TFloatPoint; // Unit normal pointing toward the outer side of the join
    IsCurved: Boolean;
    Center: TSvgDoublePoint;  // Osculating circle center (when IsCurved); Double to avoid precision loss at large radii
    Radius: Double;           // Offset circle radius > 0 (when IsCurved)
    SignedRadius: Double;     // Signed offset radius along OuterNormal (when IsCurved)
    SweepSign: Double;        // +1 if advancing along Direction increases angle around Center, -1 otherwise
    IsInverted: Boolean;      // True if concave radius <= half-stroke-width (degenerate offset circle)
  end;

  TSvgArcsJoinKind = (
    ajkNone,       // Collinear forward (0 deg) or degenerate; no join wedge needed
    ajkBevel,      // 180 deg reversal, miterlimit exceeded, or diverging fallback -> bevel only
    ajkDirect,     // Direct line-line, circle-line, or circle-circle intersection
    ajkAdjusted    // Tavmjong Bah Option 2 curvature-adjusted tangent circle fallback
  );

  TSvgArcsJoinSolution = record
    Kind: TSvgArcsJoinKind;
    Vertex: TFloatPoint;
    OuterStart: TFloatPoint;  // Q1
    OuterEnd: TFloatPoint;    // Q2
    Intersection: TFloatPoint;
    IsClipped: Boolean;       // True when clipped at stroke-miterlimit instead of meeting at Intersection
    ClipPoint1: TFloatPoint;  // Clipped end of Edge1 (when IsClipped)
    ClipPoint2: TFloatPoint;  // Clipped start of Edge2 (when IsClipped)
    Edge1: TSvgOffsetEdge;    // Possibly curvature-adjusted when Kind = ajkAdjusted
    Edge2: TSvgOffsetEdge;    // Possibly curvature-adjusted when Kind = ajkAdjusted
    OrigEdge1: TSvgOffsetEdge;// Unadjusted offset edge 1 (used for seam-free stroke overlap)
    OrigEdge2: TSvgOffsetEdge;// Unadjusted offset edge 2 (used for seam-free stroke overlap)
    DeltaAngle1: TFloat;      // Signed sweep angle from Q1 to Intersection/ClipPoint1 on Edge1 (when Edge1.IsCurved)
    DeltaAngle2: TFloat;      // Signed sweep angle from Intersection/ClipPoint2 to Q2 on Edge2 (when Edge2.IsCurved)
    MiterRatio: TFloat;       // 2 * ||Intersection - Vertex|| / StrokeWidth
    OuterSign: TFloat;        // -1 for c > 0 (CW/right turn in screen space), +1 for c < 0 (CCW/left turn)
  end;

/// Solve the SVG 2 / SVG Strokes 'arcs' line join at a vertex between an incoming
/// and outgoing analytical segment endpoint.
function SolveArcsJoin(const AInEndpoint, AOutEndpoint: TSvgCurveEndpoint;
  AStrokeWidth, AMiterLimit: TFloat): TSvgArcsJoinSolution;

/// Tessellate a solved 'arcs' line join into a positively-oriented (CW in screen space)
/// wedge polygon suitable for pfWinding union with a jsBevel base stroke.
/// Returns nil if the solution is ajkNone or ajkBevel.
function BuildArcsJoinWedge(const ASolution: TSvgArcsJoinSolution;
  AArcTolerance: TFloat = DefaultArcTolerance): TArrayOfFloatPoint;

/// Build complete stroke polygons for a path using stroke-linejoin="arcs":
/// base jsBevel stroke polygons plus analytical arcs join wedges.
function BuildArcsStrokePolygons(ACommands: TSvgPathCommands;
  ATransformation: TAffineTransformation;
  const AFlattenedPoints: TArrayOfArrayOfFloatPoint;
  const APolyClosed: TPolyClosedState;
  AStrokeWidth: TFloat;
  AEndStyle: TEndStyle;
  AMiterLimit: TFloat;
  const ADashArray: TArrayOfFloat = nil;
  ADashOffset: TFloat = 0): TArrayOfArrayOfFloatPoint;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  Types, SysUtils, Math,
  GR32_Math,
  GR32_Geometry,
  GR32_VectorUtils,
  GR32.SVG.Types;

const
  cEpsilon = 1e-6;
  cCloseEpsilon = 1e-3;
  cMinCurvature = 1e-7;

// Workaround for FreePascal 'Error: Illegal type conversion: "Single" to "Double"' when
// doing a Double() type cast. I'm sooo tired of that sh*t.
// This is used in places where we *need* double precision to avoid errors.
// See issue #424.
function ToDouble(Value: Single): Double; inline;
begin
  Result := Value;
end;

function MakeEndpointFromDerivatives(const APoint, AD1, AD2: TFloatPoint;
  out AEndpoint: TSvgCurveEndpoint): Boolean;
var
  Len1: Double;
  InvLen1: Double;
  Cross: Double;
  Kappa: Double;
begin
  Len1 := GR32_Math.Hypot(ToDouble(AD1.X), ToDouble(AD1.Y));
  if (Len1 <= cEpsilon) then
  begin
    AEndpoint := Default(TSvgCurveEndpoint);
    Exit(False);
  end;

  InvLen1 := 1.0 / Len1;
  AEndpoint.Point := APoint;
  AEndpoint.Tangent.X := AD1.X * InvLen1;
  AEndpoint.Tangent.Y := AD1.Y * InvLen1;

  Cross := ToDouble(AD1.X) * ToDouble(AD2.Y) - ToDouble(AD1.Y) * ToDouble(AD2.X);
  Kappa := Cross * (InvLen1 * InvLen1 * InvLen1);
  if (Abs(Kappa) < cMinCurvature) then
    Kappa := 0.0;
  AEndpoint.Curvature := Kappa;
  AEndpoint.IsValid := True;
  Result := True;
end;

function MakeLinearEndpoint(const APoint, ADir: TFloatPoint;
  out AEndpoint: TSvgCurveEndpoint): Boolean;
var
  Len: TFloat;
  InvLen: TFloat;
begin
  Len := GR32_Math.Hypot(ADir.X, ADir.Y);
  if (Len <= cEpsilon) then
  begin
    AEndpoint := Default(TSvgCurveEndpoint);
    Exit(False);
  end;

  InvLen := 1.0 / Len;

  AEndpoint.Point := APoint;
  AEndpoint.Tangent.X := ADir.X * InvLen;
  AEndpoint.Tangent.Y := ADir.Y * InvLen;
  AEndpoint.Curvature := 0.0;
  AEndpoint.IsValid := True;
  Result := True;
end;

//------------------------------------------------------------------------------
//
//      Analytical Endpoint Evaluation
//
//------------------------------------------------------------------------------
function EvaluateLineEndpoints(const P0, P1: TFloatPoint): TSvgSegmentEndpoints;
var
  Dir: TFloatPoint;
begin
  Dir.X := P1.X - P0.X;
  Dir.Y := P1.Y - P0.Y;

  if not MakeLinearEndpoint(P0, Dir, Result.Start) then
    Exit(Default(TSvgSegmentEndpoints));

  Result.Finish := Result.Start;
  Result.Finish.Point := P1;
end;

//------------------------------------------------------------------------------

function EvaluateConicEndpoints(const P0, P1, P2: TFloatPoint): TSvgSegmentEndpoints;
var
  D1, D2, Chord: TFloatPoint;
begin
  Result := Default(TSvgSegmentEndpoints);

  // Second derivative of quadratic Bezier is constant: B''(t) = 2 * (P0 - 2*P1 + P2)
  D2.X := 2.0 * (P0.X - 2.0 * P1.X + P2.X);
  D2.Y := 2.0 * (P0.Y - 2.0 * P1.Y + P2.Y);

  // Start: B'(0) = 2 * (P1 - P0)
  D1.X := 2.0 * (P1.X - P0.X);
  D1.Y := 2.0 * (P1.Y - P0.Y);
  if not MakeEndpointFromDerivatives(P0, D1, D2, Result.Start) then
  begin
    // Degenerate handle P1 = P0: curve is collinear along P2 - P0
    Chord.X := P2.X - P0.X;
    Chord.Y := P2.Y - P0.Y;
    if not MakeLinearEndpoint(P0, Chord, Result.Start) then
      Exit;
  end;

  // Finish: B'(1) = 2 * (P2 - P1)
  D1.X := 2.0 * (P2.X - P1.X);
  D1.Y := 2.0 * (P2.Y - P1.Y);
  if not MakeEndpointFromDerivatives(P2, D1, D2, Result.Finish) then
  begin
    Chord.X := P2.X - P0.X;
    Chord.Y := P2.Y - P0.Y;
    if not MakeLinearEndpoint(P2, Chord, Result.Finish) then
      Result.Start.IsValid := False;
  end;
end;

//------------------------------------------------------------------------------

function EvaluateCurveEndpoints(const P0, C1, C2, P3: TFloatPoint): TSvgSegmentEndpoints;
var
  D1, D2, Fallback: TFloatPoint;
begin
  Result := Default(TSvgSegmentEndpoints);

  // Start: B'(0) = 3 * (C1 - P0), B''(0) = 6 * (P0 - 2*C1 + C2)
  D1.X := 3.0 * (C1.X - P0.X);
  D1.Y := 3.0 * (C1.Y - P0.Y);
  D2.X := 6.0 * (P0.X - 2.0 * C1.X + C2.X);
  D2.Y := 6.0 * (P0.Y - 2.0 * C1.Y + C2.Y);

  if not MakeEndpointFromDerivatives(P0, D1, D2, Result.Start) then
  begin
    // Degenerate start handle (C1 = P0): fall back to C2 - P0, then P3 - P0
    Fallback.X := C2.X - P0.X;
    Fallback.Y := C2.Y - P0.Y;
    if not MakeLinearEndpoint(P0, Fallback, Result.Start) then
    begin
      Fallback.X := P3.X - P0.X;
      Fallback.Y := P3.Y - P0.Y;
      if not MakeLinearEndpoint(P0, Fallback, Result.Start) then
        Exit;
    end;
  end;

  // Finish: B'(1) = 3 * (P3 - C2), B''(1) = 6 * (C1 - 2*C2 + P3)
  D1.X := 3.0 * (P3.X - C2.X);
  D1.Y := 3.0 * (P3.Y - C2.Y);
  D2.X := 6.0 * (C1.X - 2.0 * C2.X + P3.X);
  D2.Y := 6.0 * (C1.Y - 2.0 * C2.Y + P3.Y);

  if not MakeEndpointFromDerivatives(P3, D1, D2, Result.Finish) then
  begin
    // Degenerate finish handle (C2 = P3): fall back to P3 - C1, then P3 - P0
    Fallback.X := P3.X - C1.X;
    Fallback.Y := P3.Y - C1.Y;
    if not MakeLinearEndpoint(P3, Fallback, Result.Finish) then
    begin
      Fallback.X := P3.X - P0.X;
      Fallback.Y := P3.Y - P0.Y;
      if not MakeLinearEndpoint(P3, Fallback, Result.Finish) then
        Result.Start.IsValid := False;
    end;
  end;
end;

//------------------------------------------------------------------------------

function EvaluateEllipticalArcEndpoints(const P0, P1: TFloatPoint;
  ARadiusX, ARadiusY, ARotation: TFloat; APart: TArcPart; ASweep: TArcDirection): TSvgSegmentEndpoints;
var
  dx, dy: Double;
  rx, ry: Double;
  SinPhi, CosPhi: Double;
  dpx, dpy: Double;
  ux, uy, uLength: Double;
  s, Factor: Double;
  wx, wy: Double;
  e1x, e1y, e2x, e2y: Double;
  StartAngle, DeltaAngle, EndAngle: Double;
  LargeArcFlag, SweepFlag: Boolean;
  U, V: TSvgDoublePoint;
  SinT, CosT: Double;
  D1, D2: TFloatPoint;
  DirSign: Double;
begin
  Result := Default(TSvgSegmentEndpoints);

  if (Abs(P0.X - P1.X) < cEpsilon) and (Abs(P0.Y - P1.Y) < cEpsilon) then
    Exit;

  rx := Abs(ToDouble(ARadiusX));
  ry := Abs(ToDouble(ARadiusY));
  if (rx < cEpsilon) or (ry < cEpsilon) then
    Exit(EvaluateLineEndpoints(P0, P1));

  LargeArcFlag := (APart = apMajor);
  SweepFlag := (ASweep = adPositive);

  dx := (ToDouble(P0.X) - ToDouble(P1.X)) * 0.5;
  dy := (ToDouble(P0.Y) - ToDouble(P1.Y)) * 0.5;

  Math.SinCos(ToDouble(ARotation), SinPhi, CosPhi);
  dpx := CosPhi * dx + SinPhi * dy;
  dpy := -SinPhi * dx + CosPhi * dy;

  ux := dpx / rx;
  uy := dpy / ry;
  uLength := GR32_Math.Hypot(ux, uy);
  if (uLength > 1.0) then
  begin
    rx := rx * uLength;
    ry := ry * uLength;
    ux := ux / uLength;
    uy := uy / uLength;
    Factor := 0.0;
  end else
  // Snap near-unit normalized half-chord lengths to an exact semicircle.
  // Because Sqrt(1 - u^2) has an infinite derivative at u = 1, a 1-2 ULP
  // Single-precision rounding error in the transformed inputs (~6e-8) would
  // otherwise tilt the semicircle endpoint tangent by ~3.5e-4 rad and cause
  // SolveArcsJoin to misclassify a 180-degree reversal as an intersecting turn.
  if (uLength >= 1.0 - cEpsilon) then
    Factor := 0.0
  else
  begin
    if (LargeArcFlag <> SweepFlag) then
      s := 1.0
    else
      s := -1.0;

    if uLength > 0.0 then
      Factor := s * Sqrt(Max(0.0, 1.0 - uLength * uLength)) / uLength
    else
      Factor := 0.0;
  end;
  wx := Factor * uy;
  wy := -Factor * ux;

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

  if (Abs(DeltaAngle) < cEpsilon) then
    Exit(EvaluateLineEndpoints(P0, P1));

  U.X := rx * CosPhi;
  U.Y := rx * SinPhi;
  V.X := -ry * SinPhi;
  V.Y := ry * CosPhi;

  // Negate first derivative when sweeping negatively so tangent follows traversal;
  // second derivative sign is invariant under parameter reversal.
  if (DeltaAngle >= 0) then
    DirSign := 1.0
  else
    DirSign := -1.0;

  // Start endpoint (theta = StartAngle)
  Math.SinCos(StartAngle, SinT, CosT);
  D1.X := DirSign * (-U.X * SinT + V.X * CosT);
  D1.Y := DirSign * (-U.Y * SinT + V.Y * CosT);
  D2.X := -U.X * CosT - V.X * SinT;
  D2.Y := -U.Y * CosT - V.Y * SinT;
  if not MakeEndpointFromDerivatives(P0, D1, D2, Result.Start) then
    Exit;

  // Finish endpoint (theta = StartAngle + DeltaAngle)
  EndAngle := StartAngle + DeltaAngle;
  Math.SinCos(EndAngle, SinT, CosT);
  D1.X := DirSign * (-U.X * SinT + V.X * CosT);
  D1.Y := DirSign * (-U.Y * SinT + V.Y * CosT);
  D2.X := -U.X * CosT - V.X * SinT;
  D2.Y := -U.Y * CosT - V.Y * SinT;
  if not MakeEndpointFromDerivatives(P1, D1, D2, Result.Finish) then
    Result.Start.IsValid := False;
end;

//------------------------------------------------------------------------------

function ExtractPathSegmentEndpoints(ACommands: TSvgPathCommands;
  ATransformation: TAffineTransformation): TSvgPathEndpoints;
var
  UnusedClosed: TPolyClosedState;
begin
  Result := ExtractPathSegmentEndpoints(ACommands, ATransformation, UnusedClosed);
end;

function ExtractPathSegmentEndpoints(ACommands: TSvgPathCommands;
  ATransformation: TAffineTransformation; out ASubpathClosed: TPolyClosedState): TSvgPathEndpoints;
var
  i: Integer;
  Cmd: TSvgPathCommand;
  CurrPt, SubpathStartPt: TFloatPoint;
  P, C1, C2, P1: TFloatPoint;
  ScaleX, ScaleY: Single;
  AxisAlignedUniformOrUnrotated: Boolean;
  ArcProps: TTransformedArcProps;
  SubpathCount: Integer;
  CurrentSubpath: TSvgSubpathEndpoints;
  SegCount: Integer;
  Seg: TSvgSegmentEndpoints;

  procedure AppendSegment(const ASeg: TSvgSegmentEndpoints);
  begin
    if not ASeg.Start.IsValid then
      Exit;
    if SegCount >= Length(CurrentSubpath) then
      SetLength(CurrentSubpath, Max(8, Length(CurrentSubpath) * 2));
    CurrentSubpath[SegCount] := ASeg;
    Inc(SegCount);
  end;

  procedure FinalizeSubpath(AClosed: Boolean);
  begin
    if SegCount > 0 then
    begin
      SetLength(CurrentSubpath, SegCount);
      if SubpathCount >= Length(Result) then
      begin
        SetLength(Result, Max(4, Length(Result) * 2));
        SetLength(ASubpathClosed, Length(Result));
      end;
      Result[SubpathCount] := CurrentSubpath;
      ASubpathClosed[SubpathCount] := AClosed;
      Inc(SubpathCount);
      CurrentSubpath := nil;
      SegCount := 0;
    end;
  end;

begin
  Result := nil;
  ASubpathClosed := nil;
  if (ACommands = nil) or (ACommands.Count = 0) then
    Exit;

  SubpathCount := 0;
  CurrentSubpath := nil;
  SegCount := 0;
  CurrPt := FloatPoint(0, 0);
  SubpathStartPt := CurrPt;

  ScaleX := TFloatMatrixHelper(ATransformation.Matrix).GetScaleX;
  ScaleY := TFloatMatrixHelper(ATransformation.Matrix).GetScaleY;

  for i := 0 to ACommands.Count - 1 do
  begin
    Cmd := ACommands.Commands[i];
    case Cmd.Kind of
      pckMoveTo:
        begin
          FinalizeSubpath(False);
          CurrPt := ATransformation.Transform(Cmd.MoveTo.P);
          SubpathStartPt := CurrPt;
        end;

      pckLineTo:
        begin
          P := ATransformation.Transform(Cmd.LineTo.P);
          Seg := EvaluateLineEndpoints(CurrPt, P);
          AppendSegment(Seg);
          CurrPt := P;
        end;

      pckCurveTo:
        begin
          C1 := ATransformation.Transform(Cmd.CurveTo.C1);
          C2 := ATransformation.Transform(Cmd.CurveTo.C2);
          P := ATransformation.Transform(Cmd.CurveTo.P);
          Seg := EvaluateCurveEndpoints(CurrPt, C1, C2, P);
          AppendSegment(Seg);
          CurrPt := P;
        end;

      pckConicTo:
        begin
          P1 := ATransformation.Transform(Cmd.ConicTo.P1);
          P := ATransformation.Transform(Cmd.ConicTo.P);
          Seg := EvaluateConicEndpoints(CurrPt, P1, P);
          AppendSegment(Seg);
          CurrPt := P;
        end;

      pckEllipticalArc:
        begin
          P := ATransformation.Transform(Cmd.Arc.EndPoint);
          AxisAlignedUniformOrUnrotated :=
            TFloatMatrixHelper(ATransformation.Matrix).IsAxisAligned and
            ((ScaleX = ScaleY) or (Cmd.Arc.AngleRad = 0));

          if AxisAlignedUniformOrUnrotated then
            Seg := EvaluateEllipticalArcEndpoints(CurrPt, P,
              Cmd.Arc.RadiusX * ScaleX, Cmd.Arc.RadiusY * ScaleY,
              Cmd.Arc.AngleRad, Cmd.Arc.Part, Cmd.Arc.Direction)
          else
          begin
            ArcProps := TransformArcProps(Cmd.Arc.RadiusX, Cmd.Arc.RadiusY,
              Cmd.Arc.AngleRad, Cmd.Arc.Direction, ATransformation.Matrix);
            Seg := EvaluateEllipticalArcEndpoints(CurrPt, P,
              ArcProps.RadiusX, ArcProps.RadiusY,
              ArcProps.AngleRad, Cmd.Arc.Part, ArcProps.Sweep);
          end;

          AppendSegment(Seg);
          CurrPt := P;
        end;

      pckEndPath:
        begin
          if Cmd.Closed and ((Abs(CurrPt.X - SubpathStartPt.X) > cCloseEpsilon) or
            (Abs(CurrPt.Y - SubpathStartPt.Y) > cCloseEpsilon)) then
          begin
            Seg := EvaluateLineEndpoints(CurrPt, SubpathStartPt);
            AppendSegment(Seg);
          end;
          FinalizeSubpath(Cmd.Closed);
          CurrPt := SubpathStartPt;
        end;
    end;
  end;

  FinalizeSubpath(False);
  SetLength(Result, SubpathCount);
  SetLength(ASubpathClosed, SubpathCount);
end;

//------------------------------------------------------------------------------
//
//      arcs Line Join Solver & Fallback Helpers
//
//------------------------------------------------------------------------------
const
  cMaxOffsetRadius = 1e6;
  cAngleEps = 1e-5;
  cMaxArcSteps = 1024;

//------------------------------------------------------------------------------

function ComputeSweepSign(const ACenter: TSvgDoublePoint; const AOrigin, ADirection: TFloatPoint): Double;
var
  Ux, Uy, Vx, Vy: Double;
begin
  // Positive-angle tangent at AOrigin around ACenter is (-Uy, Ux)
  Ux := AOrigin.X - ACenter.X;
  Uy := AOrigin.Y - ACenter.Y;
  Vx := -Uy;
  Vy := Ux;
  if (Vx * ADirection.X + Vy * ADirection.Y) >= 0.0 then
    Result := 1.0
  else
    Result := -1.0;
end;

//------------------------------------------------------------------------------

function MakeOffsetEdge(const AEndpoint: TSvgCurveEndpoint;
  const ADirection: TFloatPoint; AOuterSign, AHalfWidth: TFloat): TSvgOffsetEdge;
var
  NOuter: TFloatPoint;
  OuterKappa: Double;
  ROff: Double;
begin
  Result := Default(TSvgOffsetEdge);

  // Outer normal = OuterSign * (-T.Y, T.X)
  NOuter.X := AOuterSign * (-AEndpoint.Tangent.Y);
  NOuter.Y := AOuterSign * (AEndpoint.Tangent.X);

  Result.OuterNormal := NOuter;
  Result.Direction := ADirection;
  Result.Origin.X := AEndpoint.Point.X + AHalfWidth * NOuter.X;
  Result.Origin.Y := AEndpoint.Point.Y + AHalfWidth * NOuter.Y;

  OuterKappa := AOuterSign * AEndpoint.Curvature;
  if Abs(OuterKappa) < cMinCurvature then
  begin
    Result.IsCurved := False;
    Exit;
  end;

  ROff := (1.0 / OuterKappa) - AHalfWidth;
  if (OuterKappa > 0.0) and (ROff <= cEpsilon) then
  begin
    // Centerline bends toward the outer side with radius <= half-stroke-width:
    // the outer offset circle collapses or inverts. Mark as inverted so the
    // curvature-adjustment fallback can synthesize a valid tangent arc.
    Result.IsCurved := True;
    Result.IsInverted := True;
    Exit;
  end;

  if Abs(ROff) > cMaxOffsetRadius then
  begin
    Result.IsCurved := False;
    Exit;
  end;

  Result.IsCurved := True;
  Result.SignedRadius := ROff;
  Result.Radius := Abs(ROff);
  Result.Center.X := Result.Origin.X + ROff * NOuter.X;
  Result.Center.Y := Result.Origin.Y + ROff * NOuter.Y;
  Result.SweepSign := ComputeSweepSign(Result.Center, Result.Origin, Result.Direction);
end;

//------------------------------------------------------------------------------

function MakeStraightCopy(const AEdge: TSvgOffsetEdge): TSvgOffsetEdge;
begin
  Result := AEdge;
  Result.IsCurved := False;
  Result.IsInverted := False;
  Result.Radius := 0.0;
  Result.SignedRadius := 0.0;
  Result.SweepSign := 0.0;
end;

//------------------------------------------------------------------------------

function ComputeBevelOutwardNormal(const AEdge1, AEdge2: TSvgOffsetEdge): TFloatPoint;
var
  SumN, SumD: TFloatPoint;
  LenN, LenD: Double;
begin
  // Both (N_outer1 + N_outer2) and (D1 + D2) point along the exact outward
  // normal of the bevel chord Q1->Q2. Pick whichever has larger magnitude to
  // avoid cancellation near 0-degree or 180-degree turns.
  SumN.X := AEdge1.OuterNormal.X + AEdge2.OuterNormal.X;
  SumN.Y := AEdge1.OuterNormal.Y + AEdge2.OuterNormal.Y;
  LenN := GR32_Math.Hypot(SumN.X, SumN.Y);

  SumD.X := AEdge1.Direction.X + AEdge2.Direction.X;
  SumD.Y := AEdge1.Direction.Y + AEdge2.Direction.Y;
  LenD := GR32_Math.Hypot(SumD.X, SumD.Y);

  if (LenN >= LenD) then
  begin
    if (LenN > cEpsilon) then
    begin
      Result.X := SumN.X / LenN;
      Result.Y := SumN.Y / LenN;
    end else
      Result := FloatPoint(0, 0);
  end else
  begin
    if (LenD > cEpsilon) then
    begin
      Result.X := SumD.X / LenD;
      Result.Y := SumD.Y / LenD;
    end else
      Result := FloatPoint(0, 0);
  end;
end;

//------------------------------------------------------------------------------

function PositiveSweepAngle(const AEdge: TSvgOffsetEdge; const APoint: TFloatPoint): Double;
var
  StartAngle, EndAngle, Delta, AngleTol: Double;
begin
  StartAngle := ArcTan2(ToDouble(AEdge.Origin.Y) - AEdge.Center.Y, ToDouble(AEdge.Origin.X) - AEdge.Center.X);
  EndAngle := ArcTan2(ToDouble(APoint.Y) - AEdge.Center.Y, ToDouble(APoint.X) - AEdge.Center.X);

  if (AEdge.SweepSign >= 0.0) then
    Delta := EndAngle - StartAngle
  else
    Delta := StartAngle - EndAngle;

  // Scale the angular tolerance inversely with radius so a point slightly behind
  // Origin on a very large circle is not falsely snapped to 0.
  AngleTol := Min(cAngleEps, 1e-4 / Max(1.0, AEdge.Radius));

  while (Delta < -AngleTol) do
    Delta := Delta + 2.0 * Pi;
  while (Delta >= 2.0 * Pi - AngleTol) do
    Delta := Delta - 2.0 * Pi;
  if (Delta < 0.0) then
    Delta := 0.0;

  Result := Delta;
end;

//------------------------------------------------------------------------------

function EvaluateCandidate(const AEdge1, AEdge2: TSvgOffsetEdge;
  const ABevelNormal: TFloatPoint; AHalfWidth: TFloat;
  const ACandidate: TFloatPoint;
  out APosAngle1, APosAngle2, ATotalLen: Double): Boolean;
var
  OutwardProj: Double;
  LineTol: Double;
  T1, T2: Double;
  Len1, Len2: Double;
begin
  APosAngle1 := 0.0;
  APosAngle2 := 0.0;
  ATotalLen := 0.0;

  LineTol := cEpsilon * Max(1.0, AHalfWidth);

  // Intersection must lie on the outward side of the bevel chord Q1->Q2
  OutwardProj := (ACandidate.X - AEdge1.Origin.X) * ABevelNormal.X +
                 (ACandidate.Y - AEdge1.Origin.Y) * ABevelNormal.Y;
  if (OutwardProj < -LineTol) then
    Exit(False);

  if AEdge1.IsCurved then
  begin
    APosAngle1 := PositiveSweepAngle(AEdge1, ACandidate);
    if (APosAngle1 > Pi + cAngleEps) then
      Exit(False);
    Len1 := AEdge1.Radius * APosAngle1;
  end else
  begin
    T1 := (ACandidate.X - AEdge1.Origin.X) * AEdge1.Direction.X +
          (ACandidate.Y - AEdge1.Origin.Y) * AEdge1.Direction.Y;
    if (T1 < -LineTol) then
      Exit(False);
    Len1 := Max(0.0, T1);
  end;

  if AEdge2.IsCurved then
  begin
    APosAngle2 := PositiveSweepAngle(AEdge2, ACandidate);
    if (APosAngle2 > Pi + cAngleEps) then
      Exit(False);
    Len2 := AEdge2.Radius * APosAngle2;
  end else
  begin
    T2 := (ACandidate.X - AEdge2.Origin.X) * AEdge2.Direction.X +
          (ACandidate.Y - AEdge2.Origin.Y) * AEdge2.Direction.Y;
    if (T2 < -LineTol) then
      Exit(False);
    Len2 := Max(0.0, T2);
  end;

  ATotalLen := Len1 + Len2;
  Result := True;
end;

//------------------------------------------------------------------------------
// Line-Line: TryIntersectLineLine
//------------------------------------------------------------------------------
function TryIntersectLineLine(const AEdge1, AEdge2: TSvgOffsetEdge;
  const ABevelNormal: TFloatPoint; AHalfWidth: TFloat;
  out AIntersection: TFloatPoint; out APosAngle1, APosAngle2: Double): Boolean;
var
  Det, Dx, Dy, T1, TotalLen: Double;
  Cand: TFloatPoint;
begin
  APosAngle1 := 0.0;
  APosAngle2 := 0.0;
  AIntersection := FloatPoint(0, 0);

  Det := AEdge1.Direction.X * AEdge2.Direction.Y - AEdge1.Direction.Y * AEdge2.Direction.X;
  if (Abs(Det) <= 1e-9) then
    Exit(False);

  Dx := AEdge2.Origin.X - AEdge1.Origin.X;
  Dy := AEdge2.Origin.Y - AEdge1.Origin.Y;
  T1 := (Dx * AEdge2.Direction.Y - Dy * AEdge2.Direction.X) / Det;

  Cand.X := AEdge1.Origin.X + T1 * AEdge1.Direction.X;
  Cand.Y := AEdge1.Origin.Y + T1 * AEdge1.Direction.Y;

  if EvaluateCandidate(AEdge1, AEdge2, ABevelNormal, AHalfWidth, Cand, APosAngle1, APosAngle2, TotalLen) then
  begin
    AIntersection := Cand;
    Result := True;
  end else
    Result := False;
end;

//------------------------------------------------------------------------------
// Circle-Line: TryIntersectCircleLine
//------------------------------------------------------------------------------
function TryIntersectCircleLine(const AEdge1, AEdge2: TSvgOffsetEdge;
  const ABevelNormal: TFloatPoint; AHalfWidth: TFloat;
  out AIntersection: TFloatPoint; out APosAngle1, APosAngle2: Double): Boolean;
var
  CircleEdge, LineEdge: TSvgOffsetEdge;
  Dx, Dy, Fx, Fy, B, C0, Disc, SqrtDisc, Q: Double;
  Roots: array[0..1] of Double;
  RootCount, k: Integer;
  Cand: TFloatPoint;
  Ang1, Ang2, TotalLen, BestLen: Double;
begin
  Result := False;
  AIntersection := FloatPoint(0, 0);
  APosAngle1 := 0.0;
  APosAngle2 := 0.0;

  if AEdge1.IsCurved then
  begin
    CircleEdge := AEdge1;
    LineEdge := AEdge2;
  end else
  begin
    CircleEdge := AEdge2;
    LineEdge := AEdge1;
  end;

  Dx := ToDouble(LineEdge.Origin.X) - ToDouble(CircleEdge.Origin.X);
  Dy := ToDouble(LineEdge.Origin.Y) - ToDouble(CircleEdge.Origin.Y);
  // Express F = LineEdge.Origin - CircleEdge.Center as D - SignedRadius * OuterNormal
  // so the R^2 terms cancel analytically and avoid catastrophic cancellation for large radii.
  Fx := Dx - CircleEdge.SignedRadius * ToDouble(CircleEdge.OuterNormal.X);
  Fy := Dy - CircleEdge.SignedRadius * ToDouble(CircleEdge.OuterNormal.Y);
  B := Fx * ToDouble(LineEdge.Direction.X) + Fy * ToDouble(LineEdge.Direction.Y);
  C0 := (Dx * Dx + Dy * Dy) - 2.0 * CircleEdge.SignedRadius *
        (Dx * ToDouble(CircleEdge.OuterNormal.X) + Dy * ToDouble(CircleEdge.OuterNormal.Y));
  Disc := B * B - C0;

  if (Disc < -1e-4 * Max(1.0, CircleEdge.Radius)) then
    Exit(False);

  if (Disc <= 0.0) then
  begin
    Roots[0] := -B;
    RootCount := 1;
  end else
  begin
    // Don't use FastSqrt here; We need Double precision
    SqrtDisc := Sqrt(Disc);
    // Numerically stable Citardauq quadratic formula to avoid cancellation when |B| >> |C0|
    if (B >= 0.0) then
      Q := -B - SqrtDisc
    else
      Q := -B + SqrtDisc;
    Roots[0] := Q;
    if (Abs(Q) > 1e-12) then
      Roots[1] := C0 / Q
    else
      Roots[1] := 0.0;
    RootCount := 2;
  end;

  BestLen := 1e30;
  for k := 0 to RootCount - 1 do
  begin
    Cand.X := LineEdge.Origin.X + Roots[k] * LineEdge.Direction.X;
    Cand.Y := LineEdge.Origin.Y + Roots[k] * LineEdge.Direction.Y;
    if EvaluateCandidate(AEdge1, AEdge2, ABevelNormal, AHalfWidth, Cand, Ang1, Ang2, TotalLen) and (TotalLen < BestLen) then
    begin
      BestLen := TotalLen;
      AIntersection := Cand;
      APosAngle1 := Ang1;
      APosAngle2 := Ang2;
      Result := True;
    end;
  end;
end;

//------------------------------------------------------------------------------
// Circle-Circle: TryIntersectCircleCircle
//------------------------------------------------------------------------------
function TryIntersectCircleCircle(const AEdge1, AEdge2: TSvgOffsetEdge;
  const ABevelNormal: TFloatPoint; AHalfWidth: TFloat;
  out AIntersection: TFloatPoint; out APosAngle1, APosAngle2: Double): Boolean;
var
  Dx, Dy, Dist: Double;
  R1, R2, Tol: Double;
  A, HSq, Hc: Double;
  Ex, Ey, Pmx, Pmy: Double;
  Cands: array[0..1] of TFloatPoint;
  CandCount, k: Integer;
  Ang1, Ang2, TotalLen, BestLen: Double;
begin
  Result := False;
  AIntersection := FloatPoint(0, 0);
  APosAngle1 := 0.0;
  APosAngle2 := 0.0;

  Dx := AEdge2.Center.X - AEdge1.Center.X;
  Dy := AEdge2.Center.Y - AEdge1.Center.Y;
  Dist := GR32_Math.Hypot(Dx, Dy);

  R1 := AEdge1.Radius;
  R2 := AEdge2.Radius;
  Tol := 1e-4 * Max(1.0, Max(R1, R2));

  // Concentric, disjoint, or nested circles do not intersect cleanly
  if (Dist <= 1e-7) or (Dist > R1 + R2 + Tol) or (Dist < Abs(R1 - R2) - Tol) then
    Exit(False);

  A := (R1 * R1 - R2 * R2 + Dist * Dist) / (2.0 * Dist);
  HSq := R1 * R1 - A * A;
  if (HSq < 0.0) then
    HSq := 0.0;
  Hc := Sqrt(HSq);

  Ex := Dx / Dist;
  Ey := Dy / Dist;
  Pmx := AEdge1.Center.X + A * Ex;
  Pmy := AEdge1.Center.Y + A * Ey;

  if Hc <= 1e-7 then
  begin
    Cands[0].X := Pmx;
    Cands[0].Y := Pmy;
    CandCount := 1;
  end else
  begin
    Cands[0].X := Pmx - Hc * Ey;
    Cands[0].Y := Pmy + Hc * Ex;
    Cands[1].X := Pmx + Hc * Ey;
    Cands[1].Y := Pmy - Hc * Ex;
    CandCount := 2;
  end;

  BestLen := 1e30;
  for k := 0 to CandCount - 1 do
    if EvaluateCandidate(AEdge1, AEdge2, ABevelNormal, AHalfWidth, Cands[k], Ang1, Ang2, TotalLen) and (TotalLen < BestLen) then
    begin
      BestLen := TotalLen;
      AIntersection := Cands[k];
      APosAngle1 := Ang1;
      APosAngle2 := Ang2;
      Result := True;
    end;
end;

//------------------------------------------------------------------------------
//
//      TryAdjustBothCircles
//
//------------------------------------------------------------------------------
// Tavmjong Bah's Option 3 fallback (symmetric Circle-Circle):
// - Simultaneously scale both curvatures by s in (0, 1) (r1' = r1/s, r2' = r2/s)
//   so both offset circles become tangent without breaking symmetry when R1 = R2.
//------------------------------------------------------------------------------
function TryAdjustBothCircles(const AEdge1, AEdge2: TSvgOffsetEdge;
  const ABevelNormal: TFloatPoint; AHalfWidth: TFloat;
  out ANewEdge1, ANewEdge2: TSvgOffsetEdge;
  out AIntersection: TFloatPoint; out APosAngle1, APosAngle2: Double): Boolean;
var
  Ax, Ay, Bx, By: Double;
  A, B, BSq, CTarget, C, Disc, SqrtDisc: Double;
  TargetIdx, RootIdx, RootCount: Integer;
  Roots: array[0..1] of Double;
  S, BestS: Double;
  R1, R2: Double;
  CandE1, CandE2: TSvgOffsetEdge;
  Dx, Dy, Dist, Ux, Uy: Double;
  PPlus, PMinus, CandPt: TFloatPoint;
  ErrPlus, ErrMinus, MaxErr: Double;
  Ang1, Ang2, TotalLen: Double;
  OneOver2A, OneOverB: Double;
begin
  Result := False;
  ANewEdge1 := AEdge1;
  ANewEdge2 := AEdge2;
  AIntersection := FloatPoint(0, 0);
  APosAngle1 := 0.0;
  APosAngle2 := 0.0;

  if (not AEdge1.IsCurved) or (not AEdge2.IsCurved) or AEdge1.IsInverted or AEdge2.IsInverted then
    Exit(False);

  Ax := AEdge2.Origin.X - AEdge1.Origin.X;
  Ay := AEdge2.Origin.Y - AEdge1.Origin.Y;
  Bx := AEdge2.SignedRadius * AEdge2.OuterNormal.X -
        AEdge1.SignedRadius * AEdge1.OuterNormal.X;
  By := AEdge2.SignedRadius * AEdge2.OuterNormal.Y -
        AEdge1.SignedRadius * AEdge1.OuterNormal.Y;

  A := Ax * Ax + Ay * Ay;
  B := 2.0 * (Ax * Bx + Ay * By);
  BSq := Bx * Bx + By * By;

  BestS := -1.0;

  // TargetIdx = 0: external tangency (|r1| + |r2|), TargetIdx = 1: internal tangency (||r1| - |r2||)
  for TargetIdx := 0 to 1 do
  begin
    if (TargetIdx = 0) then
      CTarget := AEdge1.Radius + AEdge2.Radius
    else
      CTarget := Abs(AEdge1.Radius - AEdge2.Radius);

    C := BSq - CTarget * CTarget;
    RootCount := 0;

    if (A > 1e-12) then
    begin
      OneOver2A := 1.0 / (2.0 * A); // Static inside loop, but it's only twio iterations
      Disc := B * B - 4.0 * A * C;
      if (Disc >= 0.0) then
      begin
        SqrtDisc := Sqrt(Disc);
        Roots[0] := (-B + SqrtDisc) * OneOver2A;
        Roots[1] := (-B - SqrtDisc) * OneOver2A;
        RootCount := 2;
      end;
    end else
    if Abs(B) > 1e-12 then
    begin
      OneOverB := 1.0 / B; // Static inside loop, but it's only twio iterations
      Roots[0] := -C * OneOverB;
      RootCount := 1;
    end;

    for RootIdx := 0 to RootCount - 1 do
    begin
      S := Roots[RootIdx];
      // Require strictly decreasing curvature (0 < s < 1)
      if (S <= 1e-4) or (S >= 1.0 - 1e-7) then
        continue;

      R1 := AEdge1.SignedRadius / S;
      R2 := AEdge2.SignedRadius / S;
      if (Abs(R1) > cMaxOffsetRadius) or (Abs(R2) > cMaxOffsetRadius) then
        continue;

      CandE1 := AEdge1;
      CandE1.SignedRadius := R1;
      CandE1.Radius := Abs(R1);
      CandE1.Center.X := CandE1.Origin.X + R1 * CandE1.OuterNormal.X;
      CandE1.Center.Y := CandE1.Origin.Y + R1 * CandE1.OuterNormal.Y;
      CandE1.SweepSign := ComputeSweepSign(CandE1.Center, CandE1.Origin, CandE1.Direction);

      CandE2 := AEdge2;
      CandE2.SignedRadius := R2;
      CandE2.Radius := Abs(R2);
      CandE2.Center.X := CandE2.Origin.X + R2 * CandE2.OuterNormal.X;
      CandE2.Center.Y := CandE2.Origin.Y + R2 * CandE2.OuterNormal.Y;
      CandE2.SweepSign := ComputeSweepSign(CandE2.Center, CandE2.Origin, CandE2.Direction);

      Dx := CandE2.Center.X - CandE1.Center.X;
      Dy := CandE2.Center.Y - CandE1.Center.Y;
      Dist := GR32_Math.Hypot(Dx, Dy);
      if (Dist <= 1e-7) then
        continue;

      Ux := Dx / Dist;
      Uy := Dy / Dist;

      PPlus.X := CandE1.Center.X + CandE1.Radius * Ux;
      PPlus.Y := CandE1.Center.Y + CandE1.Radius * Uy;
      PMinus.X := CandE1.Center.X - CandE1.Radius * Ux;
      PMinus.Y := CandE1.Center.Y - CandE1.Radius * Uy;

      ErrPlus := Abs(GR32_Math.Hypot(PPlus.X - CandE2.Center.X, PPlus.Y - CandE2.Center.Y) - CandE2.Radius);
      ErrMinus := Abs(GR32_Math.Hypot(PMinus.X - CandE2.Center.X, PMinus.Y - CandE2.Center.Y) - CandE2.Radius);

      MaxErr := Max(1e-2, 1e-3 * Max(CandE1.Radius, CandE2.Radius));
      if (ErrPlus <= ErrMinus) then
      begin
        if (ErrPlus > MaxErr) then
          continue;
        CandPt := PPlus;
      end else
      begin
        if (ErrMinus > MaxErr) then
          continue;
        CandPt := PMinus;
      end;

      if EvaluateCandidate(CandE1, CandE2, ABevelNormal, AHalfWidth, CandPt, Ang1, Ang2, TotalLen) and (S > BestS) then
      begin
        BestS := S;
        ANewEdge1 := CandE1;
        ANewEdge2 := CandE2;
        AIntersection := CandPt;
        APosAngle1 := Ang1;
        APosAngle2 := Ang2;
        Result := True;
      end;
    end;
  end;
end;

//------------------------------------------------------------------------------
//
//      TryAdjustCircleToCircle
//
//------------------------------------------------------------------------------
// Tavmjong Bah's Option 2 fallback (Circle-Circle):
// - Keep AFixedEdge constant and solve the linear Apollonius equation for the
//   signed radius r of AAdjEdge such that the adjusted circle passes through
//   AAdjEdge.Origin with tangent AAdjEdge.Direction and is tangent to AFixedEdge.
//------------------------------------------------------------------------------
function TryAdjustCircleToCircle(const AEdge1, AEdge2: TSvgOffsetEdge;
  AAdjustFirst: Boolean; const ABevelNormal: TFloatPoint; AHalfWidth: TFloat;
  out ANewEdge1, ANewEdge2: TSvgOffsetEdge;
  out AIntersection: TFloatPoint; out APosAngle1, APosAngle2: Double): Boolean;
var
  FixedEdge, AdjEdge, CandAdjEdge, TestE1, TestE2: TSvgOffsetEdge;
  Vx, Vy, VSq, VN, Rf, Numerator, Denom, R: Double;
  SignIdx: Integer;
  S: Double;
  Dx, Dy, Dist, Ux, Uy: Double;
  PPlus, PMinus, CandPt: TFloatPoint;
  ErrPlus, ErrMinus, MaxErr: Double;
  Ang1, Ang2, TotalLen, Score, BestScore: Double;
begin
  Result := False;
  ANewEdge1 := AEdge1;
  ANewEdge2 := AEdge2;
  AIntersection := FloatPoint(0, 0);
  APosAngle1 := 0.0;
  APosAngle2 := 0.0;

  if AAdjustFirst then
  begin
    AdjEdge := AEdge1;
    FixedEdge := AEdge2;
  end else
  begin
    AdjEdge := AEdge2;
    FixedEdge := AEdge1;
  end;

  if (not FixedEdge.IsCurved) or FixedEdge.IsInverted then
    Exit(False);

  Rf := FixedEdge.Radius;
  Vx := AdjEdge.Origin.X - FixedEdge.Center.X;
  Vy := AdjEdge.Origin.Y - FixedEdge.Center.Y;
  VSq := Vx * Vx + Vy * Vy;
  VN := Vx * AdjEdge.OuterNormal.X + Vy * AdjEdge.OuterNormal.Y;
  Numerator := Rf * Rf - VSq;

  BestScore := 1e30;
  for SignIdx := 0 to 1 do
  begin
    if (SignIdx = 0) then
      S := -1.0
    else
      S := 1.0;

    Denom := 2.0 * (VN - S * Rf);
    if (Abs(Denom) <= 1e-9) then
      continue;

    R := Numerator / Denom;
    if (Abs(R) <= cEpsilon) or (Abs(R) > cMaxOffsetRadius) then
      continue;

    CandAdjEdge := AdjEdge;
    CandAdjEdge.IsCurved := True;
    CandAdjEdge.IsInverted := False;
    CandAdjEdge.SignedRadius := R;
    CandAdjEdge.Radius := Abs(R);
    CandAdjEdge.Center.X := CandAdjEdge.Origin.X + R * CandAdjEdge.OuterNormal.X;
    CandAdjEdge.Center.Y := CandAdjEdge.Origin.Y + R * CandAdjEdge.OuterNormal.Y;
    CandAdjEdge.SweepSign := ComputeSweepSign(CandAdjEdge.Center, CandAdjEdge.Origin, CandAdjEdge.Direction);

    Dx := CandAdjEdge.Center.X - FixedEdge.Center.X;
    Dy := CandAdjEdge.Center.Y - FixedEdge.Center.Y;
    Dist := GR32_Math.Hypot(Dx, Dy);
    if (Dist <= 1e-7) then
      continue;

    Ux := Dx / Dist;
    Uy := Dy / Dist;

    // Pick whichever point on the line of centers lies on both tangent circles
    PPlus.X := FixedEdge.Center.X + Rf * Ux;
    PPlus.Y := FixedEdge.Center.Y + Rf * Uy;
    PMinus.X := FixedEdge.Center.X - Rf * Ux;
    PMinus.Y := FixedEdge.Center.Y - Rf * Uy;

    ErrPlus := Abs(GR32_Math.Hypot(PPlus.X - CandAdjEdge.Center.X, PPlus.Y - CandAdjEdge.Center.Y) - CandAdjEdge.Radius);
    ErrMinus := Abs(GR32_Math.Hypot(PMinus.X - CandAdjEdge.Center.X, PMinus.Y - CandAdjEdge.Center.Y) - CandAdjEdge.Radius);

    MaxErr := Max(1e-2, 1e-3 * Max(Rf, CandAdjEdge.Radius));
    if (ErrPlus <= ErrMinus) then
    begin
      if (ErrPlus > MaxErr) then
        continue;
      CandPt := PPlus;
    end else
    begin
      if (ErrMinus > MaxErr) then
        continue;
      CandPt := PMinus;
    end;

    if AAdjustFirst then
    begin
      TestE1 := CandAdjEdge;
      TestE2 := FixedEdge;
    end else
    begin
      TestE1 := FixedEdge;
      TestE2 := CandAdjEdge;
    end;

    if EvaluateCandidate(TestE1, TestE2, ABevelNormal, AHalfWidth, CandPt, Ang1, Ang2, TotalLen) then
    begin
      // Prefer the solution with the smallest curvature change from the original arc
      if AdjEdge.IsCurved and (not AdjEdge.IsInverted) and (Abs(AdjEdge.SignedRadius) > cEpsilon) then
        Score := Abs((1.0 / R) - (1.0 / AdjEdge.SignedRadius))
      else
        Score := TotalLen;

      if (Score < BestScore) then
      begin
        BestScore := Score;
        ANewEdge1 := TestE1;
        ANewEdge2 := TestE2;
        AIntersection := CandPt;
        APosAngle1 := Ang1;
        APosAngle2 := Ang2;
        Result := True;
      end;
    end;
  end;
end;

//------------------------------------------------------------------------------
//
//      TryAdjustCircleToLine
//
//------------------------------------------------------------------------------
// Tavmjong Bah's Option 2 fallback (Circle-Line):
// - Keep the straight edge fixed and solve for a circle through the curved edge's
//   origin with preserved tangent that is tangent to the fixed line.
//------------------------------------------------------------------------------
function TryAdjustCircleToLine(const AEdge1, AEdge2: TSvgOffsetEdge;
  AAdjustFirst: Boolean; const ABevelNormal: TFloatPoint; AHalfWidth: TFloat;
  out ANewEdge1, ANewEdge2: TSvgOffsetEdge;
  out AIntersection: TFloatPoint; out APosAngle1, APosAngle2: Double): Boolean;
var
  FixedEdge, AdjEdge, CandAdjEdge, TestE1, TestE2: TSvgOffsetEdge;
  DotN, DistQ, Denom, R, Tf: Double;
  SignIdx: Integer;
  S: Double;
  CandPt: TFloatPoint;
  Ang1, Ang2, TotalLen, Score, BestScore: Double;
begin
  Result := False;
  ANewEdge1 := AEdge1;
  ANewEdge2 := AEdge2;
  AIntersection := FloatPoint(0, 0);
  APosAngle1 := 0.0;
  APosAngle2 := 0.0;

  if AAdjustFirst then
  begin
    AdjEdge := AEdge1;
    FixedEdge := AEdge2;
  end else
  begin
    AdjEdge := AEdge2;
    FixedEdge := AEdge1;
  end;

  DotN := AdjEdge.OuterNormal.X * FixedEdge.OuterNormal.X +
          AdjEdge.OuterNormal.Y * FixedEdge.OuterNormal.Y;
  DistQ := (AdjEdge.Origin.X - FixedEdge.Origin.X) * FixedEdge.OuterNormal.X +
           (AdjEdge.Origin.Y - FixedEdge.Origin.Y) * FixedEdge.OuterNormal.Y;

  BestScore := 1e30;
  for SignIdx := 0 to 1 do
  begin
    if (SignIdx = 0) then
      S := -1.0
    else
      S := 1.0;

    Denom := DotN - S;
    if (Abs(Denom) <= 1e-9) then
      continue;

    R := -DistQ / Denom;
    if (Abs(R) <= cEpsilon) or (Abs(R) > cMaxOffsetRadius) then
      continue;

    CandAdjEdge := AdjEdge;
    CandAdjEdge.IsCurved := True;
    CandAdjEdge.IsInverted := False;
    CandAdjEdge.SignedRadius := R;
    CandAdjEdge.Radius := Abs(R);
    CandAdjEdge.Center.X := CandAdjEdge.Origin.X + R * CandAdjEdge.OuterNormal.X;
    CandAdjEdge.Center.Y := CandAdjEdge.Origin.Y + R * CandAdjEdge.OuterNormal.Y;
    CandAdjEdge.SweepSign := ComputeSweepSign(CandAdjEdge.Center, CandAdjEdge.Origin, CandAdjEdge.Direction);

    // Project circle center onto the fixed line to find the exact tangent point
    Tf := (CandAdjEdge.Center.X - FixedEdge.Origin.X) * FixedEdge.Direction.X +
          (CandAdjEdge.Center.Y - FixedEdge.Origin.Y) * FixedEdge.Direction.Y;
    CandPt.X := FixedEdge.Origin.X + Tf * FixedEdge.Direction.X;
    CandPt.Y := FixedEdge.Origin.Y + Tf * FixedEdge.Direction.Y;

    if AAdjustFirst then
    begin
      TestE1 := CandAdjEdge;
      TestE2 := FixedEdge;
    end else
    begin
      TestE1 := FixedEdge;
      TestE2 := CandAdjEdge;
    end;

    if EvaluateCandidate(TestE1, TestE2, ABevelNormal, AHalfWidth, CandPt, Ang1, Ang2, TotalLen) then
    begin
      if AdjEdge.IsCurved and (not AdjEdge.IsInverted) and (Abs(AdjEdge.SignedRadius) > cEpsilon) then
        Score := Abs((1.0 / R) - (1.0 / AdjEdge.SignedRadius))
      else
        Score := TotalLen;

      if (Score < BestScore) then
      begin
        BestScore := Score;
        ANewEdge1 := TestE1;
        ANewEdge2 := TestE2;
        AIntersection := CandPt;
        APosAngle1 := Ang1;
        APosAngle2 := Ang2;
        Result := True;
      end;
    end;
  end;
end;

//------------------------------------------------------------------------------

// Intersect a single offset edge (ray or circular arc from Origin to Intersection)
// with the miter-clip line: (X - AVertex) . AClipNormal = AClipDist.
function TryClipEdgeToMiterLine(const AEdge: TSvgOffsetEdge;
  const AVertex, AClipNormal: TFloatPoint; AClipDist, AMaxPosAngle: Double;
  out AClipPoint: TFloatPoint; out AClipPosAngle: Double): Boolean;
var
  Denom, Numer, T: Double;
  Dc, R, S, Mx, My, Lx, Ly: Double;
  Cands: array[0..1] of TFloatPoint;
  CandCount, k: Integer;
  Ang, BestAng: Double;
begin
  Result := False;
  AClipPoint := AEdge.Origin;
  AClipPosAngle := 0.0;

  if not AEdge.IsCurved then
  begin
    Denom := AEdge.Direction.X * AClipNormal.X +
             AEdge.Direction.Y * AClipNormal.Y;
    if (Abs(Denom) <= 1e-9) then
      Exit(False);

    Numer := AClipDist -
      ((AEdge.Origin.X - AVertex.X) * AClipNormal.X +
       (AEdge.Origin.Y - AVertex.Y) * AClipNormal.Y);
    T := Numer / Denom;
    if (T < -cEpsilon) then
      Exit(False);
    if (T < 0.0) then
      T := 0.0;

    AClipPoint.X := AEdge.Origin.X + T * AEdge.Direction.X;
    AClipPoint.Y := AEdge.Origin.Y + T * AEdge.Direction.Y;
    Exit(True);
  end;

  // Circular arc intersection with the clipping line
  Dc := AClipDist -
    ((AEdge.Center.X - AVertex.X) * AClipNormal.X +
     (AEdge.Center.Y - AVertex.Y) * AClipNormal.Y);
  R := AEdge.Radius;
  if (Abs(Dc) > R + 1e-4 * Max(1.0, R)) then
    Exit(False);

  Mx := AEdge.Center.X + Dc * AClipNormal.X;
  My := AEdge.Center.Y + Dc * AClipNormal.Y;
  S := Sqrt(Max(0.0, R * R - Dc * Dc));
  Lx := -AClipNormal.Y;
  Ly := AClipNormal.X;

  if (S <= 1e-7) then
  begin
    Cands[0].X := Mx;
    Cands[0].Y := My;
    CandCount := 1;
  end else
  begin
    Cands[0].X := Mx + S * Lx;
    Cands[0].Y := My + S * Ly;
    Cands[1].X := Mx - S * Lx;
    Cands[1].Y := My - S * Ly;
    CandCount := 2;
  end;

  // Pick the first crossing along the arc from Origin toward Intersection
  BestAng := 1e30;
  for k := 0 to CandCount - 1 do
  begin
    Ang := PositiveSweepAngle(AEdge, Cands[k]);
    if (Ang <= AMaxPosAngle + cAngleEps) and (Ang < BestAng) then
    begin
      BestAng := Ang;
      AClipPoint := Cands[k];
      AClipPosAngle := Min(Ang, AMaxPosAngle);
      Result := True;
    end;
  end;
end;

//------------------------------------------------------------------------------
//
//      SolveArcsJoin
//
//------------------------------------------------------------------------------
function SolveArcsJoin(const AInEndpoint, AOutEndpoint: TSvgCurveEndpoint;
  AStrokeWidth, AMiterLimit: TFloat): TSvgArcsJoinSolution;
var
  HalfWidth, EffectiveMiterLimit: TFloat;
  CrossVal, DotVal: Double;
  OuterSign: TFloat;
  Dir1, Dir2, BevelNormal: TFloatPoint;
  Edge1, Edge2, AdjEdge1, AdjEdge2, LineEdge1, LineEdge2: TSvgOffsetEdge;
  InterPt, ClipNormal, ClipPt1, ClipPt2: TFloatPoint;
  PosAng1, PosAng2, ClipAng1, ClipAng2: Double;
  Solved, IsAdjusted, AdjustFirst: Boolean;
  MiterDist, ClipDist: Double;
begin
  Result := Default(TSvgArcsJoinSolution);
  Result.Kind := ajkNone;

  if (not AInEndpoint.IsValid) or (not AOutEndpoint.IsValid) or (AStrokeWidth <= cEpsilon) then
    Exit;

  HalfWidth := AStrokeWidth * 0.5;
  EffectiveMiterLimit := Max(1.0, AMiterLimit);

  CrossVal := ToDouble(AInEndpoint.Tangent.X) * ToDouble(AOutEndpoint.Tangent.Y) -
              ToDouble(AInEndpoint.Tangent.Y) * ToDouble(AOutEndpoint.Tangent.X);
  DotVal := ToDouble(AInEndpoint.Tangent.X) * ToDouble(AOutEndpoint.Tangent.X) +
            ToDouble(AInEndpoint.Tangent.Y) * ToDouble(AOutEndpoint.Tangent.Y);

  if (Abs(CrossVal) <= cEpsilon) then
  begin
    // 0-degree smooth continuation: no join needed;
    // 180-degree reversal: per SVG Strokes spec, fall back to bevel.
    if (DotVal < 0.0) then
      Result.Kind := ajkBevel;
    Exit;
  end;

  // CrossVal > 0 => turning toward +N_+ (CW/right turn in Y-down), outer side is -N_+
  if (CrossVal > 0.0) then
    OuterSign := -1.0
  else
    OuterSign := 1.0;

  Dir1 := AInEndpoint.Tangent;
  Dir2 := FloatPoint(-AOutEndpoint.Tangent.X, -AOutEndpoint.Tangent.Y);

  Edge1 := MakeOffsetEdge(AInEndpoint, Dir1, OuterSign, HalfWidth);
  Edge2 := MakeOffsetEdge(AOutEndpoint, Dir2, OuterSign, HalfWidth);
  BevelNormal := ComputeBevelOutwardNormal(Edge1, Edge2);

  Result.Vertex := AInEndpoint.Point;
  Result.OuterStart := Edge1.Origin;
  Result.OuterEnd := Edge2.Origin;
  Result.Edge1 := Edge1;
  Result.Edge2 := Edge2;
  Result.OrigEdge1 := Edge1;
  Result.OrigEdge2 := Edge2;
  Result.OuterSign := OuterSign;

  Solved := False;
  IsAdjusted := False;
  PosAng1 := 0.0;
  PosAng2 := 0.0;
  InterPt := FloatPoint(0, 0);

  // 1. Direct intersection when neither offset circle is inverted
  if (not Edge1.IsInverted) and (not Edge2.IsInverted) then
  begin
    if (not Edge1.IsCurved) and (not Edge2.IsCurved) then
      // Two lines
      Solved := TryIntersectLineLine(Edge1, Edge2, BevelNormal, HalfWidth, InterPt, PosAng1, PosAng2)
    else
    if Edge1.IsCurved and Edge2.IsCurved then
      // Two curves
      Solved := TryIntersectCircleCircle(Edge1, Edge2, BevelNormal, HalfWidth, InterPt, PosAng1, PosAng2)
    else
      // A line and a curve
      Solved := TryIntersectCircleLine(Edge1, Edge2, BevelNormal, HalfWidth, InterPt, PosAng1, PosAng2);
  end;

  // 2. Non-intersecting / inverted fallback (Tavmjong Bah Option 3 -> Option 2 -> Option 1 -> Line-Line)
  if not Solved then
  begin
    IsAdjusted := True;
    AdjEdge1 := Edge1;
    AdjEdge2 := Edge2;

    // 2a. Option 3 (symmetric both-circle adjustment) for disjoint circles,
    //     followed by Option 2 (single-circle adjustment) for nested/inverted circles.
    if Edge1.IsCurved and Edge2.IsCurved then
    // Two curves
    begin
      if (not Edge1.IsInverted) and (not Edge2.IsInverted) and
        (GR32_Math.Hypot(Edge2.Center.X - Edge1.Center.X, Edge2.Center.Y - Edge1.Center.Y) > (Edge1.Radius + Edge2.Radius)) then
        Solved := TryAdjustBothCircles(Edge1, Edge2, BevelNormal, HalfWidth, AdjEdge1, AdjEdge2, InterPt, PosAng1, PosAng2);

      if not Solved then
      begin
        if Edge1.IsInverted and (not Edge2.IsInverted) then
          AdjustFirst := True
        else
        if Edge2.IsInverted and (not Edge1.IsInverted) then
          AdjustFirst := False
        else
          AdjustFirst := (Edge1.Radius <= Edge2.Radius);

        if not (Edge1.IsInverted and Edge2.IsInverted) then
        begin
          Solved := TryAdjustCircleToCircle(Edge1, Edge2, AdjustFirst, BevelNormal, HalfWidth, AdjEdge1, AdjEdge2, InterPt, PosAng1, PosAng2);
          if (not Solved) and (not Edge1.IsInverted) and (not Edge2.IsInverted) then
            Solved := TryAdjustCircleToCircle(Edge1, Edge2, not AdjustFirst, BevelNormal, HalfWidth, AdjEdge1, AdjEdge2, InterPt, PosAng1, PosAng2);
        end;
      end;
    end else
    if Edge1.IsCurved and (not Edge2.IsCurved) then
    // A curve and a line
    begin
      Solved := TryAdjustCircleToLine(Edge1, Edge2, True, BevelNormal, HalfWidth, AdjEdge1, AdjEdge2, InterPt, PosAng1, PosAng2);
    end else
    if (not Edge1.IsCurved) and Edge2.IsCurved then
    // A line and a curve
    begin
      Solved := TryAdjustCircleToLine(Edge1, Edge2, False, BevelNormal, HalfWidth, AdjEdge1, AdjEdge2, InterPt, PosAng1, PosAng2);
    end;

    // 2b. Option 1: Replace the smaller-radius (or inverted) arc with a straight ray
    if (not Solved) and Edge1.IsCurved and Edge2.IsCurved and (not (Edge1.IsInverted and Edge2.IsInverted)) then
    begin
      if Edge1.IsInverted or ((not Edge2.IsInverted) and (Edge1.Radius <= Edge2.Radius)) then
      begin
        LineEdge1 := MakeStraightCopy(Edge1);
        if TryIntersectCircleLine(LineEdge1, Edge2, BevelNormal, HalfWidth, InterPt, PosAng1, PosAng2) then
        begin
          AdjEdge1 := LineEdge1;
          AdjEdge2 := Edge2;
          Solved := True;
        end;
      end;

      if (not Solved) and (Edge2.IsInverted or (not Edge1.IsInverted)) then
      begin
        LineEdge2 := MakeStraightCopy(Edge2);
        if TryIntersectCircleLine(Edge1, LineEdge2, BevelNormal, HalfWidth, InterPt, PosAng1, PosAng2) then
        begin
          AdjEdge1 := Edge1;
          AdjEdge2 := LineEdge2;
          Solved := True;
        end;
      end;
    end;

    // 2c. Final straight-line miter fallback before bevel
    if not Solved then
    begin
      LineEdge1 := MakeStraightCopy(Edge1);
      LineEdge2 := MakeStraightCopy(Edge2);
      if TryIntersectLineLine(LineEdge1, LineEdge2, BevelNormal, HalfWidth, InterPt, PosAng1, PosAng2) then
      begin
        AdjEdge1 := LineEdge1;
        AdjEdge2 := LineEdge2;
        Solved := True;
      end;
    end;

    if Solved then
    begin
      Result.Edge1 := AdjEdge1;
      Result.Edge2 := AdjEdge2;
    end;
  end;

  if not Solved then
  begin
    Result.Kind := ajkBevel;
    Exit;
  end;

  // 3. stroke-miterlimit check: per W3C SVG Strokes, when 2 * ||I - P|| / StrokeWidth
  // exceeds MiterLimit, clip the arcs join at distance MiterLimit * HalfWidth from Vertex
  // perpendicular to the direction from Vertex to Intersection (falling back to bevel if
  // clipping fails numerically).
  MiterDist := GR32_Math.Hypot(InterPt.X - Result.Vertex.X, InterPt.Y - Result.Vertex.Y);
  Result.MiterRatio := MiterDist / HalfWidth;
  Result.Intersection := InterPt;

  if Result.MiterRatio > EffectiveMiterLimit then
  begin
    ClipDist := EffectiveMiterLimit * HalfWidth;
    if (MiterDist > cEpsilon) then
    begin
      ClipNormal.X := (InterPt.X - Result.Vertex.X) / MiterDist;
      ClipNormal.Y := (InterPt.Y - Result.Vertex.Y) / MiterDist;

      if TryClipEdgeToMiterLine(Result.Edge1, Result.Vertex, ClipNormal, ClipDist, PosAng1, ClipPt1, ClipAng1) and
         TryClipEdgeToMiterLine(Result.Edge2, Result.Vertex, ClipNormal, ClipDist, PosAng2, ClipPt2, ClipAng2) then
      begin
        Result.IsClipped := True;
        Result.ClipPoint1 := ClipPt1;
        Result.ClipPoint2 := ClipPt2;
        if Result.Edge1.IsCurved then
          Result.DeltaAngle1 := Result.Edge1.SweepSign * ClipAng1;
        if Result.Edge2.IsCurved then
          Result.DeltaAngle2 := -Result.Edge2.SweepSign * ClipAng2;

        if IsAdjusted then
          Result.Kind := ajkAdjusted
        else
          Result.Kind := ajkDirect;
        Exit;
      end;
    end;

    Result.Kind := ajkBevel;
    Exit;
  end;

  if Result.Edge1.IsCurved then
    Result.DeltaAngle1 := Result.Edge1.SweepSign * PosAng1;
  // Tracing from Intersection back to Q2 moves opposite to Edge2.Direction (-T2)
  if Result.Edge2.IsCurved then
    Result.DeltaAngle2 := -Result.Edge2.SweepSign * PosAng2;

  if IsAdjusted then
    Result.Kind := ajkAdjusted
  else
    Result.Kind := ajkDirect;
end;

//------------------------------------------------------------------------------

function ComputeArcSteps(ARadius, AAbsDeltaAngle: Double; ATolerance: TFloat): Integer;
var
  EffTol, Alpha: Double;
begin
  if (AAbsDeltaAngle <= cAngleEps) then
    Exit(1);

  EffTol := Max(1e-3, ATolerance);
  if (ARadius <= EffTol) then
    Result := Max(1, Ceil(AAbsDeltaAngle / (Pi * 0.25)))
  else
  begin
    Alpha := 2.0 * ArcCos(Max(-1.0, Min(1.0, 1.0 - EffTol / ARadius)));
    if (Alpha > 1e-6) then
      Result := Max(1, Ceil(AAbsDeltaAngle / Alpha))
    else
      Result := 1;
  end;

  if (Result > cMaxArcSteps) then
    Result := cMaxArcSteps;
end;

//------------------------------------------------------------------------------

function ComputeCurvedOverlapPoint(const AOrigEdge: TSvgOffsetEdge;
  AHalfWidth, ATolerance: TFloat; out AOverlapPt: TFloatPoint): Boolean;
var
  EffTol, R, OverlapArcLen, OverlapAngle: Double;
  HalfSin, SinTheta, OneMinusCos, ToCenterSign: Double;
begin
  Result := False;
  AOverlapPt := AOrigEdge.Origin;
  if (not AOrigEdge.IsCurved) or AOrigEdge.IsInverted or (AOrigEdge.Radius <= cEpsilon) then
    Exit;

  // Step slightly into the body of the original curve along its exact osculating
  // circle (opposite to the join extension direction) to seal the tiny V-notch
  // between the flattened polyline's chord normal and the analytical normal.
  // The chord-to-tangent angle error is at most phi ~= Sqrt(2 * tol / R), so the
  // outer-edge gap is h * phi ~= HalfWidth * Sqrt(2 * tol / R), which shrinks to 0
  // as R -> infinity (nearly straight curves).
  EffTol := Max(1e-3, ATolerance);
  R := AOrigEdge.Radius;
  OverlapArcLen := 1.5 * AHalfWidth * Sqrt(2.0 * EffTol / R);

  // Skip overlap point when the V-notch is negligible (e.g. near-straight curves
  // with huge osculating radius).
  if (OverlapArcLen < 0.05) then
    Exit;

  // Cap the step so tight curves never sweep past a small angle or half-width
  OverlapArcLen := Min(OverlapArcLen, Min(ToDouble(AHalfWidth), 0.12 * R));
  OverlapAngle := OverlapArcLen / R;

  // Compute P(theta) relative to Origin using:
  //   P(theta) = Origin - R * sin(theta) * Direction + R * (1 - cos(theta)) * ToCenter
  // where 1 - cos(theta) = 2 * sin^2(theta / 2) avoids catastrophic cancellation.
  SinTheta := Sin(OverlapAngle);
  HalfSin := Sin(0.5 * OverlapAngle);
  OneMinusCos := 2.0 * HalfSin * HalfSin;
  if (AOrigEdge.SignedRadius >= 0.0) then
    ToCenterSign := 1.0
  else
    ToCenterSign := -1.0;

  AOverlapPt.X := ToDouble(AOrigEdge.Origin.X) - R * SinTheta * ToDouble(AOrigEdge.Direction.X) +
                  R * OneMinusCos * ToCenterSign * ToDouble(AOrigEdge.OuterNormal.X);
  AOverlapPt.Y := ToDouble(AOrigEdge.Origin.Y) - R * SinTheta * ToDouble(AOrigEdge.Direction.Y) +
                  R * OneMinusCos * ToCenterSign * ToDouble(AOrigEdge.OuterNormal.Y);
  Result := True;
end;

//------------------------------------------------------------------------------
//
//      BuildArcsJoinWedge
//
//------------------------------------------------------------------------------
function BuildArcsJoinWedge(const ASolution: TSvgArcsJoinSolution; AArcTolerance: TFloat): TArrayOfFloatPoint;
var
  Steps1, Steps2, TotalPts, Idx, k: Integer;
  HasOv1, HasOv2: Boolean;
  HalfWidth: TFloat;
  OvPt1, OvPt2: TFloatPoint;
  StartAngle, StepAngle: Double;
  SinStep, CosStep, SinA, CosA, NewCosA: Double;
  SignedArea: Double;
  n: Integer;
begin
  Result := nil;
  if not (ASolution.Kind in [ajkDirect, ajkAdjusted]) then
    Exit;

  if ASolution.Edge1.IsCurved then
    Steps1 := ComputeArcSteps(ASolution.Edge1.Radius, Abs(ASolution.DeltaAngle1), AArcTolerance)
  else
    Steps1 := 1;

  if ASolution.Edge2.IsCurved then
    Steps2 := ComputeArcSteps(ASolution.Edge2.Radius, Abs(ASolution.DeltaAngle2), AArcTolerance)
  else
    Steps2 := 1;

  HalfWidth := GR32_Math.Hypot(ToDouble(ASolution.OuterStart.X - ASolution.Vertex.X),
                               ToDouble(ASolution.OuterStart.Y - ASolution.Vertex.Y));
  HasOv1 := ComputeCurvedOverlapPoint(ASolution.OrigEdge1, HalfWidth, AArcTolerance, OvPt1);
  HasOv2 := ComputeCurvedOverlapPoint(ASolution.OrigEdge2, HalfWidth, AArcTolerance, OvPt2);

  // Polygon vertices:
  //   Unclipped: Vertex -> [Ov1] -> OuterStart -> (Steps1-1 arc1 pts) -> Intersection -> (Steps2-1 arc2 pts) -> OuterEnd -> [Ov2]
  //   Clipped:   Vertex -> [Ov1] -> OuterStart -> (Steps1-1 arc1 pts) -> ClipPoint1 -> ClipPoint2 -> (Steps2-1 arc2 pts) -> OuterEnd -> [Ov2]
  if ASolution.IsClipped then
    TotalPts := 5 + (Steps1 - 1) + (Steps2 - 1)
  else
    TotalPts := 4 + (Steps1 - 1) + (Steps2 - 1);
  if HasOv1 then
    Inc(TotalPts);
  if HasOv2 then
    Inc(TotalPts);

  SetLength(Result, TotalPts);
  Idx := 0;

  Result[Idx] := ASolution.Vertex;
  Inc(Idx);
  if HasOv1 then
  begin
    Result[Idx] := OvPt1;
    Inc(Idx);
  end;
  Result[Idx] := ASolution.OuterStart;
  Inc(Idx);

  if ASolution.Edge1.IsCurved and (Steps1 > 1) then
  begin
    StartAngle := ArcTan2(ToDouble(ASolution.OuterStart.Y) - ASolution.Edge1.Center.Y,
                          ToDouble(ASolution.OuterStart.X) - ASolution.Edge1.Center.X);
    StepAngle := ASolution.DeltaAngle1 / Steps1;
    Math.SinCos(StepAngle, SinStep, CosStep);
    Math.SinCos(StartAngle, SinA, CosA);

    for k := 1 to Steps1 - 1 do
    begin
      NewCosA := CosA * CosStep - SinA * SinStep;
      SinA := SinA * CosStep + CosA * SinStep;
      CosA := NewCosA;

      Result[Idx].X := ASolution.Edge1.Center.X + ASolution.Edge1.Radius * CosA;
      Result[Idx].Y := ASolution.Edge1.Center.Y + ASolution.Edge1.Radius * SinA;
      Inc(Idx);
    end;
  end;

  if ASolution.IsClipped then
  begin
    Result[Idx] := ASolution.ClipPoint1;
    Inc(Idx);
    Result[Idx] := ASolution.ClipPoint2;
    Inc(Idx);
  end else
  begin
    Result[Idx] := ASolution.Intersection;
    Inc(Idx);
  end;

  if ASolution.Edge2.IsCurved and (Steps2 > 1) then
  begin
    if ASolution.IsClipped then
      StartAngle := ArcTan2(ToDouble(ASolution.ClipPoint2.Y) - ASolution.Edge2.Center.Y,
                            ToDouble(ASolution.ClipPoint2.X) - ASolution.Edge2.Center.X)
    else
      StartAngle := ArcTan2(ToDouble(ASolution.Intersection.Y) - ASolution.Edge2.Center.Y,
                            ToDouble(ASolution.Intersection.X) - ASolution.Edge2.Center.X);
    StepAngle := ASolution.DeltaAngle2 / Steps2;
    Math.SinCos(StepAngle, SinStep, CosStep);
    Math.SinCos(StartAngle, SinA, CosA);

    for k := 1 to Steps2 - 1 do
    begin
      NewCosA := CosA * CosStep - SinA * SinStep;
      SinA := SinA * CosStep + CosA * SinStep;
      CosA := NewCosA;

      Result[Idx].X := ASolution.Edge2.Center.X + ASolution.Edge2.Radius * CosA;
      Result[Idx].Y := ASolution.Edge2.Center.Y + ASolution.Edge2.Radius * SinA;
      Inc(Idx);
    end;
  end;

  Result[Idx] := ASolution.OuterEnd;
  Inc(Idx);
  if HasOv2 then
    Result[Idx] := OvPt2;

  // Ensure positive shoelace signed area (CW in screen Y-down space) so the wedge
  // matches BuildPolyPolyLine's +1 winding under pfWinding and never cancels out.
  SignedArea := 0.0;
  for k := 0 to TotalPts - 1 do
  begin
    n := (k + 1) mod TotalPts;
    SignedArea := SignedArea + (Result[k].X * Result[n].Y - Result[k].Y * Result[n].X);
  end;

  if (SignedArea < 0.0) then
    Result := ReversePolygon(Result);
end;

//------------------------------------------------------------------------------

function IsJoinInsideAnyDash(const AInEndpoint, AOutEndpoint: TSvgCurveEndpoint; const ADashes: TArray<TArrayOfArrayOfFloatPoint>): Boolean;
const
  cVertexMatchTolSq = 1e-2;
var
  i, j, m: Integer;
  Dash: TArrayOfFloatPoint;
  P, PrevV, NextV: TFloatPoint;
  Dx, Dy: TFloat;
begin
  Result := False;
  P := AInEndpoint.Point;

  for i := 0 to High(ADashes) do
    for j := 0 to High(ADashes[i]) do
    begin
      Dash := ADashes[i, j];
      // Interior vertices only (0 and High(Dash) are dash caps, not joins)
      for m := 1 to High(Dash) - 1 do
      begin
        Dx := Dash[m].X - P.X;
        Dy := Dash[m].Y - P.Y;
        if ((Dx * Dx + Dy * Dy) <= cVertexMatchTolSq) then
        begin
          PrevV.X := Dash[m].X - Dash[m - 1].X;
          PrevV.Y := Dash[m].Y - Dash[m - 1].Y;
          NextV.X := Dash[m + 1].X - Dash[m].X;
          NextV.Y := Dash[m + 1].Y - Dash[m].Y;

          if ((PrevV.X * AInEndpoint.Tangent.X + PrevV.Y * AInEndpoint.Tangent.Y) > 0.0) and
             ((NextV.X * AOutEndpoint.Tangent.X + NextV.Y * AOutEndpoint.Tangent.Y) > 0.0) then
            Exit(True);
        end;
      end;
    end;
end;

//------------------------------------------------------------------------------
//
//      BuildArcsStrokePolygons
//
//------------------------------------------------------------------------------
function BuildArcsStrokePolygons(ACommands: TSvgPathCommands;
  ATransformation: TAffineTransformation;
  const AFlattenedPoints: TArrayOfArrayOfFloatPoint;
  const APolyClosed: TPolyClosedState;
  AStrokeWidth: TFloat;
  AEndStyle: TEndStyle;
  AMiterLimit: TFloat;
  const ADashArray: TArrayOfFloat;
  ADashOffset: TFloat): TArrayOfArrayOfFloatPoint;
var
  i, j, s, k, SegCount: Integer;
  Closed: Boolean;
  DashedPolys: TArray<TArrayOfArrayOfFloatPoint>; // Lots of arrays :-)
  PathEndpoints: TSvgPathEndpoints;
  SubpathClosed: TPolyClosedState;
  Subpath: TSvgSubpathEndpoints;
  HasDashes: Boolean;
  Wedges: TArrayOfArrayOfFloatPoint;
  WedgeCount, BaseCount: Integer;

  procedure TryAddJoinWedge(const AInEp, AOutEp: TSvgCurveEndpoint);
  var
    Sol: TSvgArcsJoinSolution;
    Wedge: TArrayOfFloatPoint;
  begin
    if HasDashes and (not IsJoinInsideAnyDash(AInEp, AOutEp, DashedPolys)) then
      Exit;

    Sol := SolveArcsJoin(AInEp, AOutEp, AStrokeWidth, AMiterLimit);
    Wedge := BuildArcsJoinWedge(Sol, CArcTolerance);
    if (Wedge <> nil) then
    begin
      if (WedgeCount >= Length(Wedges)) then
        SetLength(Wedges, Max(8, Length(Wedges) * 2));
      Wedges[WedgeCount] := Wedge;
      Inc(WedgeCount);
    end;
  end;

begin
  Result := nil;
  if (AFlattenedPoints = nil) or (AStrokeWidth <= 0.0) then
    Exit;

  HasDashes := (ADashArray <> nil);
  SetLength(DashedPolys, Length(AFlattenedPoints));

  // 1. Build base stroke geometry using jsBevel
  //    This closely mirrors the logic in TSvgRenderer.RenderPathNode,
  //    except we save the dashed polyline before stroking so we can
  //    do the join-inside-dash test on it. In order to reduce dynamic
  //    array reallocation, we save the individual dashed polypolylines,
  //    and process these individually, instead of building one long
  //    polypolyline. This optimization might cause errors in some edge
  //    cases; I'm not sure. If it does, it can be fixed in IsJoinInsideAnyDash.
  for i := 0 to High(AFlattenedPoints) do
  begin
    Closed := (APolyClosed <> nil) and (i <= High(APolyClosed)) and APolyClosed[i];

    if HasDashes then
    begin
      DashedPolys[i] := BuildDashedLine(AFlattenedPoints[i], ADashArray, ADashOffset, Closed);
      if (DashedPolys[i] <> nil) then
        for j := 0 to High(DashedPolys[i]) do
          Result := Result + BuildPolyPolyLine([DashedPolys[i, j]], False, AStrokeWidth, jsBevel, AEndStyle, AMiterLimit);
    end else
      Result := Result + BuildPolyPolyLine([AFlattenedPoints[i]], Closed, AStrokeWidth, jsBevel, AEndStyle, AMiterLimit);
  end;

  if (ACommands = nil) or (ACommands.Count = 0) or (AStrokeWidth <= cEpsilon) then
    Exit;

  // 2. Extract analytical endpoints and emit arcs join wedges at every corner
  PathEndpoints := ExtractPathSegmentEndpoints(ACommands, ATransformation, SubpathClosed);
  if (PathEndpoints = nil) then
    Exit;

  Wedges := nil;
  WedgeCount := 0;

  for s := 0 to High(PathEndpoints) do
  begin
    Subpath := PathEndpoints[s];
    SegCount := Length(Subpath);
    if (SegCount = 0) then
      continue;

    // Internal joins between consecutive segments
    for k := 0 to SegCount - 2 do
      TryAddJoinWedge(Subpath[k].Finish, Subpath[k + 1].Start);

    // Closing join for closed subpaths
    if (s <= High(SubpathClosed)) and SubpathClosed[s] then
      TryAddJoinWedge(Subpath[SegCount - 1].Finish, Subpath[0].Start);
  end;

  if (WedgeCount > 0) then
  begin
    BaseCount := Length(Result);
    SetLength(Result, BaseCount + WedgeCount);
    for k := 0 to WedgeCount - 1 do
      Result[BaseCount + k] := Wedges[k];
  end;
end;

end.
