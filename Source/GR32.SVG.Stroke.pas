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
  Types, SysUtils, Math,
  GR32,
  GR32_Paths,
  GR32_Transforms,
  GR32_Math,
  GR32_Geometry,
  GR32.SVG.Types,
  GR32.SVG.Path;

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

/// Evaluate start/finish unit tangents and signed curvatures for a line segment.
function EvaluateLineEndpoints(const P0, P1: TFloatPoint): TSvgSegmentEndpoints;

/// Evaluate start/finish unit tangents and signed curvatures for a quadratic Bezier curve.
function EvaluateConicEndpoints(const P0, P1, P2: TFloatPoint): TSvgSegmentEndpoints;

/// Evaluate start/finish unit tangents and signed curvatures for a cubic Bezier curve.
function EvaluateCurveEndpoints(const P0, C1, C2, P3: TFloatPoint): TSvgSegmentEndpoints;

/// Evaluate start/finish unit tangents and signed curvatures for an SVG elliptical arc.
function EvaluateEllipticalArcEndpoints(const P0, P1: TFloatPoint;
  ARadiusX, ARadiusY, ARotation: TFloat; APart: TArcPart; ASweep: TArcDirection): TSvgSegmentEndpoints;

/// Extract transformed per-segment endpoint tangents and curvatures for all subpaths
/// in ASvgPathCommands without flattening.
function ExtractPathSegmentEndpoints(ACommands: TSvgPathCommands;
  ATransformation: TAffineTransformation): TSvgPathEndpoints;

implementation

const
  cEpsilon = 1e-6;
  cMinCurvature = 1e-7;

function MakeEndpointFromDerivatives(const APoint, AD1, AD2: TFloatPoint;
  out AEndpoint: TSvgCurveEndpoint): Boolean;
var
  Len1: TFloat;
  InvLen1: TFloat;
  Kappa: TFloat;
begin
  Len1 := GR32_Math.Hypot(AD1.X, AD1.Y);
  if Len1 <= cEpsilon then
  begin
    AEndpoint := Default(TSvgCurveEndpoint);
    Exit(False);
  end;

  InvLen1 := 1.0 / Len1;
  AEndpoint.Point := APoint;
  AEndpoint.Tangent.X := AD1.X * InvLen1;
  AEndpoint.Tangent.Y := AD1.Y * InvLen1;

  Kappa := CrossProduct(AD1, AD2) * (InvLen1 * InvLen1 * InvLen1);
  if Abs(Kappa) < cMinCurvature then
    Kappa := 0.0;
  AEndpoint.Curvature := Kappa;
  AEndpoint.IsValid := True;
  Result := True;
end;

function MakeLinearEndpoint(const APoint, ADir: TFloatPoint;
  out AEndpoint: TSvgCurveEndpoint): Boolean;
var
  Len: TFloat;
begin
  Len := GR32_Math.Hypot(ADir.X, ADir.Y);
  if Len <= cEpsilon then
  begin
    AEndpoint := Default(TSvgCurveEndpoint);
    Exit(False);
  end;

  AEndpoint.Point := APoint;
  AEndpoint.Tangent.X := ADir.X / Len;
  AEndpoint.Tangent.Y := ADir.Y / Len;
  AEndpoint.Curvature := 0.0;
  AEndpoint.IsValid := True;
  Result := True;
end;

function EvaluateLineEndpoints(const P0, P1: TFloatPoint): TSvgSegmentEndpoints;
var
  Dir: TFloatPoint;
begin
  Dir.X := P1.X - P0.X;
  Dir.Y := P1.Y - P0.Y;

  if not MakeLinearEndpoint(P0, Dir, Result.Start) then
  begin
    Result := Default(TSvgSegmentEndpoints);
    Exit;
  end;

  Result.Finish := Result.Start;
  Result.Finish.Point := P1;
end;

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

function EvaluateEllipticalArcEndpoints(const P0, P1: TFloatPoint;
  ARadiusX, ARadiusY, ARotation: TFloat; APart: TArcPart; ASweep: TArcDirection): TSvgSegmentEndpoints;
var
  dx, dy: TFloat;
  rx, ry: TFloat;
  SinPhi, CosPhi: TFloat;
  dpx, dpy: TFloat;
  ux, uy, uLength: TFloat;
  s, Factor: TFloat;
  wx, wy: TFloat;
  e1x, e1y, e2x, e2y: TFloat;
  StartAngle, DeltaAngle, EndAngle: TFloat;
  LargeArcFlag, SweepFlag: Boolean;
  U, V: TFloatPoint;
  SinT, CosT: TFloat;
  D1, D2: TFloatPoint;
  DirSign: TFloat;
begin
  Result := Default(TSvgSegmentEndpoints);

  if (Abs(P0.X - P1.X) < cEpsilon) and (Abs(P0.Y - P1.Y) < cEpsilon) then
    Exit;

  rx := Abs(ARadiusX);
  ry := Abs(ARadiusY);
  if (rx < cEpsilon) or (ry < cEpsilon) then
    Exit(EvaluateLineEndpoints(P0, P1));

  LargeArcFlag := (APart = apMajor);
  SweepFlag := (ASweep = adPositive);

  dx := (P0.X - P1.X) * 0.5;
  dy := (P0.Y - P1.Y) * 0.5;

  GR32_Math.SinCos(ARotation, SinPhi, CosPhi);
  dpx := CosPhi * dx + SinPhi * dy;
  dpy := -SinPhi * dx + CosPhi * dy;

  ux := dpx / rx;
  uy := dpy / ry;
  uLength := Sqrt(ux * ux + uy * uy);
  if uLength > 1.0 then
  begin
    rx := rx * uLength;
    ry := ry * uLength;
    ux := ux / uLength;
    uy := uy / uLength;
    uLength := 1.0;
  end;

  if LargeArcFlag <> SweepFlag then
    s := 1.0
  else
    s := -1.0;

  if uLength > 0.0 then
    Factor := s * Sqrt(Max(0.0, 1.0 - uLength * uLength)) / uLength
  else
    Factor := 0.0;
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
    if DeltaAngle < 0 then
      DeltaAngle := DeltaAngle + 2 * Pi;
  end else
  begin
    if DeltaAngle > 0 then
      DeltaAngle := DeltaAngle - 2 * Pi;
  end;

  if Abs(DeltaAngle) < cEpsilon then
    Exit(EvaluateLineEndpoints(P0, P1));

  U := FloatPoint(rx * CosPhi, rx * SinPhi);
  V := FloatPoint(-ry * SinPhi, ry * CosPhi);

  // Negate first derivative when sweeping negatively so tangent follows traversal;
  // second derivative sign is invariant under parameter reversal.
  if DeltaAngle >= 0 then
    DirSign := 1.0
  else
    DirSign := -1.0;

  // Start endpoint (theta = StartAngle)
  GR32_Math.SinCos(StartAngle, SinT, CosT);
  D1.X := DirSign * (-U.X * SinT + V.X * CosT);
  D1.Y := DirSign * (-U.Y * SinT + V.Y * CosT);
  D2.X := -U.X * CosT - V.X * SinT;
  D2.Y := -U.Y * CosT - V.Y * SinT;
  if not MakeEndpointFromDerivatives(P0, D1, D2, Result.Start) then
    Exit;

  // Finish endpoint (theta = StartAngle + DeltaAngle)
  EndAngle := StartAngle + DeltaAngle;
  GR32_Math.SinCos(EndAngle, SinT, CosT);
  D1.X := DirSign * (-U.X * SinT + V.X * CosT);
  D1.Y := DirSign * (-U.Y * SinT + V.Y * CosT);
  D2.X := -U.X * CosT - V.X * SinT;
  D2.Y := -U.Y * CosT - V.Y * SinT;
  if not MakeEndpointFromDerivatives(P1, D1, D2, Result.Finish) then
    Result.Start.IsValid := False;
end;

function ExtractPathSegmentEndpoints(ACommands: TSvgPathCommands;
  ATransformation: TAffineTransformation): TSvgPathEndpoints;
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

  procedure FinalizeSubpath;
  begin
    if SegCount > 0 then
    begin
      SetLength(CurrentSubpath, SegCount);
      if SubpathCount >= Length(Result) then
        SetLength(Result, Max(4, Length(Result) * 2));
      Result[SubpathCount] := CurrentSubpath;
      Inc(SubpathCount);
      CurrentSubpath := nil;
      SegCount := 0;
    end;
  end;

begin
  Result := nil;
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
          FinalizeSubpath;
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
          if Cmd.Closed and ((Abs(CurrPt.X - SubpathStartPt.X) > cEpsilon) or
            (Abs(CurrPt.Y - SubpathStartPt.Y) > cEpsilon)) then
          begin
            Seg := EvaluateLineEndpoints(CurrPt, SubpathStartPt);
            AppendSegment(Seg);
          end;
          FinalizeSubpath;
          CurrPt := SubpathStartPt;
        end;
    end;
  end;

  FinalizeSubpath;
  SetLength(Result, SubpathCount);
end;

end.
