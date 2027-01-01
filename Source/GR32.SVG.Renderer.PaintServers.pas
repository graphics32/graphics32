unit GR32.SVG.Renderer.PaintServers;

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
{$include GR32_SVG.inc}

uses
  SysUtils, Classes, Math, Types,
  GR32,
  GR32_Polygons,
  GR32_ColorGradients,
  GR32.SVG.Types,
  GR32.SVG.Tree,
  GR32.SVG.Renderer;


//------------------------------------------------------------------------------
//
//      TPaintServerRenderer
//
//------------------------------------------------------------------------------
// Abstract base class for paint server renderers
//------------------------------------------------------------------------------
type
  TPaintServerRenderer = class abstract
  public
    // TryGetSolidColor returns True if the node can be painted using a solid
    // color (returned in AColor), as opposed to for example, a gradient.
    class function TryGetSolidColor(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; AOpacity: Single; out AColor: TColor32): Boolean; virtual;
    class function CreateFiller(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; const ABounds: TFloatRect; AOpacity: Single = 1.0): TCustomPolygonFiller; virtual;
  end;

  TPaintServerRendererClass = class of TPaintServerRenderer;


//------------------------------------------------------------------------------
//
//      TPaintServerRendererPattern
//
//------------------------------------------------------------------------------
// Painter server renderer for TSvgPatternNode
//------------------------------------------------------------------------------
type
  TPaintServerRendererPattern = class(TPaintServerRenderer)
  public
    class function CreateFiller(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; const ABounds: TFloatRect; AOpacity: Single = 1.0): TCustomPolygonFiller; override;
  end;

  TPaintServerRendererPatternClass = class of TPaintServerRendererPattern;


//------------------------------------------------------------------------------
//
//      TPaintServerRendererGradient
//
//------------------------------------------------------------------------------
// Painter server renderer base class for TSvgGradientNode
//------------------------------------------------------------------------------
type
  TPaintServerRendererGradient = class abstract(TPaintServerRenderer)
  protected const
    WrapMode: array[TSvgSpreadMethod] of TWrapMode = (wmClamp, wmReflect, wmRepeat);
  protected
    class function DoCreateFiller(ARenderer: TSvgRenderer; AGradNode: TSvgGradientNode; const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller; virtual; abstract;
    class function GetCachedLUT(ARenderer: TSvgRenderer; AGradNode: TSvgGradientNode; AOpacity: Single): TColor32LookupTable;
    class function ResolveStopColor(ARenderer: TSvgRenderer; AColorContext: TSvgNode; const AStop: TSvgGradientStop; AOpacity: Single): TColor32; overload;
    class function ResolveStopColor(ARenderer: TSvgRenderer; AColorContext: TSvgNode; const AColor: TSvgColor; AOpacity: Single): TColor32; overload;
  public
    class function TryGetSolidColor(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; AOpacity: Single; out AColor: TColor32): Boolean; override;
    class function CreateFiller(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; const ABounds: TFloatRect; AOpacity: Single = 1.0): TCustomPolygonFiller; override;
  end;

  TPaintServerRendererGradientClass = class of TPaintServerRendererGradient;


//------------------------------------------------------------------------------
//
//      TPaintServerRendererLinearGradient
//
//------------------------------------------------------------------------------
// Painter server renderer for TSvgLinearGradientNode
//------------------------------------------------------------------------------
type
  TPaintServerRendererLinearGradient = class abstract(TPaintServerRendererGradient)
  protected
    class function DoCreateFiller(ARenderer: TSvgRenderer; AGradNode: TSvgGradientNode; const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller; override;
  public
    class function TryGetSolidColor(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; AOpacity: Single; out AColor: TColor32): Boolean; override;
  end;


//------------------------------------------------------------------------------
//
//      TPaintServerRendererRadialGradient
//
//------------------------------------------------------------------------------
// Painter server renderer for TSvgRadialGradientNode
//------------------------------------------------------------------------------
type
  TPaintServerRendererRadialGradient = class abstract(TPaintServerRendererGradient)
  protected
    class function DoCreateFiller(ARenderer: TSvgRenderer; AGradNode: TSvgGradientNode; const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller; override;
  public
    class function TryGetSolidColor(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; AOpacity: Single; out AColor: TColor32): Boolean; override;
  end;


//------------------------------------------------------------------------------
//
//      TPaintServerRendererConicalGradient
//
//------------------------------------------------------------------------------
// Painter server renderer for TSvgConicalGradientNode
//------------------------------------------------------------------------------
type
  TPaintServerRendererConicalGradient = class abstract(TPaintServerRendererGradient)
  protected
    class function DoCreateFiller(ARenderer: TSvgRenderer; AGradNode: TSvgGradientNode; const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller; override;
  end;


//------------------------------------------------------------------------------
//
//      TPaintServerRendererMeshGradient
//
//------------------------------------------------------------------------------
// Painter server renderer for TSvgMeshGradientNode
//------------------------------------------------------------------------------
type
  TPaintServerRendererMeshGradient = class abstract(TPaintServerRendererGradient)
  protected
    class function DoCreateFiller(ARenderer: TSvgRenderer; AGradNode: TSvgGradientNode; const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller; override;
  end;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  GR32_LowLevel,
  GR32_Math,
  GR32_Transforms,
  GR32_Resamplers,
  GR32_VectorUtils;

// Workaround for FreePascal 'Error: Illegal type conversion: "Single" to "Double"'
// when doing a Double() type cast where double precision is required.
function ToDouble(Value: Single): Double; inline;
begin
  Result := Value;
end;

//------------------------------------------------------------------------------
//
//      TPaintServerRenderer
//
//------------------------------------------------------------------------------
class function TPaintServerRenderer.TryGetSolidColor(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; AOpacity: Single; out AColor: TColor32): Boolean;
begin
  AColor := 0;
  Result := False;
end;

class function TPaintServerRenderer.CreateFiller(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller;
begin
  Result := nil;
end;


//------------------------------------------------------------------------------
//
//      TPaintServerRendererGradient
//
//------------------------------------------------------------------------------

class function TPaintServerRendererGradient.TryGetSolidColor(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; AOpacity: Single; out AColor: TColor32): Boolean;
var
  GradNode: TSvgGradientNode;
begin
  AColor := 0;
  Result := False;
  if (ANode = nil) then
    Exit;

  // Per W3C SVG 1.1 Specification §13.2.4:
  // "If no stops are defined, then painting shall occur as if 'none' were specified as the paint style."
  if (not TSvgGradientNode(ANode).CanFill) then
  begin
    AColor := clNone32;
    Exit(True);
  end;

  GradNode := TSvgGradientNode(ANode);
  if (GradNode.Stops.Count = 1) then
  begin
    AColor := ResolveStopColor(ARenderer, GradNode, GradNode.Stops[0], AOpacity);
    Result := True;
  end;
end;

class function TPaintServerRendererGradient.CreateFiller(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller;
begin
  Result := nil;
  if (ANode = nil) then
    exit;

  if (not TSvgGradientNode(ANode).CanFill) then
    Exit;

  Result := DoCreateFiller(ARenderer, TSvgGradientNode(ANode), ABounds, AOpacity);
end;

class function TPaintServerRendererGradient.GetCachedLUT(ARenderer: TSvgRenderer; AGradNode: TSvgGradientNode; AOpacity: Single): TColor32LookupTable;
var
  EffectiveCurrentColor: TColor32;
  Gradient: TColor32Gradient;
  i: Integer;
  Stop: TSvgGradientStop;
  StopColor: TColor32;
  StopOffset, MaxOffset: Single;
begin
  if ARenderer.CurrentColor.IsSet then
    EffectiveCurrentColor := ARenderer.CurrentColor.ToColor32
  else
    EffectiveCurrentColor := AGradNode.Color.ToColor32;

  if AGradNode.GetCachedLUT(AGradNode.Stops.Count, AOpacity, EffectiveCurrentColor, TObject(Result)) then
    Exit;

  // No LUT or cache key mismatch
  if (Result = nil) then
    Result := TColor32LookupTable.Create;

  Gradient := TColor32Gradient.Create;
  try
    // Per SVG 1.1 §13.2.4 and SVG 2 §14.2.4:
    // Offsets are clamped to [0, 1], and each stop's offset must be >= the
    // largest preceding stop offset (out-of-order offsets are clamped up rather
    // than re-sorted, preserving document order and producing hard color steps).
    MaxOffset := 0.0;
    for i := 0 to AGradNode.Stops.Count - 1 do
    begin
      Stop := AGradNode.Stops[i];
      StopOffset := Stop.Offset;
      if StopOffset < MaxOffset then
        StopOffset := MaxOffset
      else
      if StopOffset > 1.0 then
        StopOffset := 1.0;
      MaxOffset := StopOffset;

      StopColor := ResolveStopColor(ARenderer, AGradNode, Stop, AOpacity);
      Gradient.AddColorStop(StopOffset, StopColor);
    end;
    Gradient.FillColorLookUpTable(Result);
  finally
    Gradient.Free;
  end;

  AGradNode.SetCachedLUT(AGradNode.Stops.Count, AOpacity, EffectiveCurrentColor, Result);
end;

class function TPaintServerRendererGradient.ResolveStopColor(ARenderer: TSvgRenderer; AColorContext: TSvgNode; const AStop: TSvgGradientStop; AOpacity: Single): TColor32;
var
  EffectiveColor: TSvgColor;
begin
  if AStop.Color.IsCurrentColor then
  begin
    if ARenderer.CurrentColor.IsSet then
      EffectiveColor := ARenderer.CurrentColor
    else
      EffectiveColor := AColorContext.Color;
  end else
    EffectiveColor := AStop.Color;

  Result := EffectiveColor.ToColor32;

  if (AStop.Opacity < 1.0) or (AOpacity < 1.0) then
    ScaleAlpha(Result, AStop.Opacity * AOpacity);
end;

class function TPaintServerRendererGradient.ResolveStopColor(ARenderer: TSvgRenderer; AColorContext: TSvgNode; const AColor: TSvgColor; AOpacity: Single): TColor32;
var
  EffectiveColor: TSvgColor;
begin
  if AColor.IsCurrentColor then
  begin
    if ARenderer.CurrentColor.IsSet then
      EffectiveColor := ARenderer.CurrentColor
    else
      EffectiveColor := AColorContext.Color;
  end else
    EffectiveColor := AColor;

  Result := EffectiveColor.ToColor32;

  if (AOpacity < 1.0) then
    ScaleAlpha(Result, AOpacity);
end;

//------------------------------------------------------------------------------
//
//      TPaintServerRendererLinearGradient
//
//------------------------------------------------------------------------------

class function TPaintServerRendererLinearGradient.TryGetSolidColor(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; AOpacity: Single; out AColor: TColor32): Boolean;
var
  LinearNode: TSvgLinearGradientNode;
  x1, y1, x2, y2: Single;
begin
  Result := inherited TryGetSolidColor(ARenderer, ANode, AOpacity, AColor);
  if Result or (ANode = nil) or (not TSvgGradientNode(ANode).CanFill) then
    Exit;

  LinearNode := TSvgLinearGradientNode(ANode);
  if (LinearNode.GradientUnits = guObjectBoundingBox) then
  begin
    x1 := LinearNode.GetSizePx(LinearNode.X1, 1.0);
    y1 := LinearNode.GetSizePx(LinearNode.Y1, 1.0);
    x2 := LinearNode.GetSizePx(LinearNode.X2, 1.0);
    y2 := LinearNode.GetSizePx(LinearNode.Y2, 1.0);
  end else
  begin
    x1 := LinearNode.GetSizePx(LinearNode.X1, ARenderer.ViewportRect.Width);
    y1 := LinearNode.GetSizePx(LinearNode.Y1, ARenderer.ViewportRect.Height);
    x2 := LinearNode.GetSizePx(LinearNode.X2, ARenderer.ViewportRect.Width);
    y2 := LinearNode.GetSizePx(LinearNode.Y2, ARenderer.ViewportRect.Height);
  end;

  // Per SVG specification, if x1 = x2 and y1 = y2, the area is painted
  // as a single color using the color and opacity of the last gradient stop.
  if (x1 = x2) and (y1 = y2) then
  begin
    AColor := ResolveStopColor(ARenderer, LinearNode, LinearNode.Stops[LinearNode.Stops.Count - 1], AOpacity);
    Result := True;
  end;
end;

class function TPaintServerRendererLinearGradient.DoCreateFiller(ARenderer: TSvgRenderer; AGradNode: TSvgGradientNode; const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller;
var
  BoundsWidth, BoundsHeight: Single;
  LinearNode: TSvgLinearGradientNode;
  LinearFiller: TLinearGradientPolygonFiller;
  Transform, TotalTransform, BboxMat: TFloatMatrixHelper;
  PointStart, PointEnd: TFloatPoint;
  M: TFloatMatrix;
  dx, dy, LenSq, Det, InvScale, a, b, GradLenSq: Double;
  LUT: TColor32LookupTable;
begin
  BoundsWidth := ABounds.Width;
  BoundsHeight := ABounds.Height;
  if (BoundsWidth <= 0) then
    BoundsWidth := 1.0;
  if (BoundsHeight <= 0) then
    BoundsHeight := 1.0;

  Transform.Matrix := AGradNode.Transform;

  LinearNode := TSvgLinearGradientNode(AGradNode);

  if (LinearNode.GradientUnits = guObjectBoundingBox) then
  begin
    PointStart.X := LinearNode.GetSizePx(LinearNode.X1, 1.0);
    PointStart.Y := LinearNode.GetSizePx(LinearNode.Y1, 1.0);
    PointEnd.X := LinearNode.GetSizePx(LinearNode.X2, 1.0);
    PointEnd.Y := LinearNode.GetSizePx(LinearNode.Y2, 1.0);

    BboxMat.Matrix := IdentityMatrix;
    BboxMat.Scale(BoundsWidth, BoundsHeight);
    BboxMat.Translate(ABounds.Left, ABounds.Top);
    // Per SVG §13.2.2, objectBoundingBox maps normalized [0..1] gradient space into
    // the element's untransformed user-space bounding box (ABounds), and then the
    // element's CTM maps user space into device space:
    //   gradientTransform * userBBoxTransform * CTM
    TotalTransform := Transform * BboxMat * ARenderer.Transformation.Matrix;
  end else
  begin
    PointStart.X := LinearNode.GetSizePx(LinearNode.X1, ARenderer.ViewportRect.Width);
    PointStart.Y := LinearNode.GetSizePx(LinearNode.Y1, ARenderer.ViewportRect.Height);
    PointEnd.X := LinearNode.GetSizePx(LinearNode.X2, ARenderer.ViewportRect.Width);
    PointEnd.Y := LinearNode.GetSizePx(LinearNode.Y2, ARenderer.ViewportRect.Height);
    TotalTransform := Transform * ARenderer.Transformation.Matrix;
  end;

  if (not TotalTransform.IsIdentity) then
  begin
    // TLinearGradientPolygonFiller evaluates orthogonal projection onto (PointStart -> PointEnd),
    // which assumes iso-color lines are perpendicular to the gradient vector.
    // Under a non-conformal affine transform (skew, or rotation combined with non-uniform
    // scaling such as a non-square objectBoundingBox), iso-color lines are sheared and are
    // no longer perpendicular to M(PointEnd) - M(PointStart).
    //
    // Because the gradient parameter t(x, y) = a*x + b*y + c remains affine after applying M,
    // we compute its exact device-space gradient vector (a, b) = (M^-1)^T * (d / |d|^2) and
    // construct an equivalent orthogonal endpoint pair:
    //   Q1 = M(PointStart)
    //   Q2 = Q1 + (a, b) / (a^2 + b^2)
    // When M is conformal, this reduces identically to Q2 = M(PointEnd).
    dx := PointEnd.X - PointStart.X;
    dy := PointEnd.Y - PointStart.Y;
    LenSq := dx * dx + dy * dy;
    M := TotalTransform.Matrix;
    Det := M[0, 0] * M[1, 1] - M[1, 0] * M[0, 1];

    PointStart := TotalTransform.TransformPoint(PointStart);

    if (LenSq > 1e-12) and (Abs(Det) > 1e-12) then
    begin
      InvScale := 1.0 / (LenSq * Det);
      a := ( dx * M[1, 1] - dy * M[0, 1]) * InvScale;
      b := (-dx * M[1, 0] + dy * M[0, 0]) * InvScale;
      GradLenSq := a * a + b * b;
      if (GradLenSq > 1e-12) then
        PointEnd := FloatPoint(PointStart.X + a / GradLenSq, PointStart.Y + b / GradLenSq)
      else
        PointEnd := PointStart;
    end else
      PointEnd := PointStart;
  end;

  LUT := GetCachedLUT(ARenderer, AGradNode, AOpacity);
  LinearFiller := TLinearGradientPolygonFiller.Create(LUT);
  try
    LinearFiller.StartPoint := PointStart;
    LinearFiller.EndPoint := PointEnd;
    LinearFiller.WrapMode := WrapMode[AGradNode.SpreadMethod];
  except
    LinearFiller.Free;
    raise;
  end;

  Result := LinearFiller;
end;


//------------------------------------------------------------------------------
//
//      TPaintServerRendererRadialGradient
//
//------------------------------------------------------------------------------
class function TPaintServerRendererRadialGradient.TryGetSolidColor(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode; AOpacity: Single; out AColor: TColor32): Boolean;
var
  RadialNode: TSvgRadialGradientNode;
  r, fr: Single;
begin
  AColor := 0;
  Result := False;
  if (ANode = nil) then
    Exit;

  // Per W3C SVG 1.1 Specification §13.2.4:
  // "If no stops are defined, then painting shall occur as if 'none' were specified as the paint style."
  if (not TSvgGradientNode(ANode).CanFill) then
  begin
    AColor := clNone32;
    Exit(True);
  end;

  RadialNode := TSvgRadialGradientNode(ANode);
  if (RadialNode.GradientUnits = guObjectBoundingBox) then
  begin
    r := RadialNode.GetSizePx(RadialNode.R, 1.0);
    fr := RadialNode.GetSizePx(RadialNode.Fr, 1.0);
  end else
  begin
    r := RadialNode.GetSizePx(RadialNode.R, ARenderer.ViewportRect);
    fr := RadialNode.GetSizePx(RadialNode.Fr, ARenderer.ViewportRect);
  end;

  // Per SVG specification, a negative radius is an error (invalid gradient).
  if (r < 0) then
    Exit;

  // Per SVG 2 §13.2.3, negative fr is treated as 0 (default).
  if (fr < 0) then
    fr := 0;

  // Per SVG specification, a zero radius (with zero focal radius) or a single stop
  // paints the area as a single color using the color and opacity of the last gradient stop.
  if ((r = 0) and (fr = 0)) or (RadialNode.Stops.Count = 1) then
  begin
    AColor := ResolveStopColor(ARenderer, RadialNode, RadialNode.Stops[RadialNode.Stops.Count - 1], AOpacity);
    Result := True;
  end;
end;

class function TPaintServerRendererRadialGradient.DoCreateFiller(ARenderer: TSvgRenderer; AGradNode: TSvgGradientNode; const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller;
var
  BoundsWidth, BoundsHeight: Single;
  RadialNode: TSvgRadialGradientNode;
  cx, cy, r, fx, fy, fr: Single;
  RadialFiller: TSVGRadialGradientPolygonFiller;
  RadialExFiller: TRadialExGradientPolygonFiller;
  UseRadialEx: Boolean;
{$if not defined(SVG32_SVG11_RADIAL_CLAMP)}
  FocalDistSqr: Double;
{$ifend}
  Transform, TotalTransform, BboxMat: TFloatMatrixHelper;
  LUT: TColor32LookupTable;
begin
  BoundsWidth := ABounds.Width;
  BoundsHeight := ABounds.Height;
  if (BoundsWidth <= 0) then
    BoundsWidth := 1.0;
  if (BoundsHeight <= 0) then
    BoundsHeight := 1.0;

  Transform.Matrix := AGradNode.Transform;

  RadialNode := TSvgRadialGradientNode(AGradNode);

  if (RadialNode.GradientUnits = guObjectBoundingBox) then
  begin
    cx := RadialNode.GetSizePx(RadialNode.Cx, 1.0);
    cy := RadialNode.GetSizePx(RadialNode.Cy, 1.0);
    r := RadialNode.GetSizePx(RadialNode.R, 1.0);
    fx := RadialNode.GetSizePx(RadialNode.Fx, 1.0);
    fy := RadialNode.GetSizePx(RadialNode.Fy, 1.0);
    fr := RadialNode.GetSizePx(RadialNode.Fr, 1.0);

    BboxMat.Matrix := IdentityMatrix;
    BboxMat.Scale(BoundsWidth, BoundsHeight);
    BboxMat.Translate(ABounds.Left, ABounds.Top);
    // Map normalized [0..1] gradient space into the element's untransformed user-space
    // bounding box (ABounds), then apply the element's CTM into device space.
    TotalTransform := Transform * BboxMat * ARenderer.Transformation.Matrix;
  end else
  begin
    cx := RadialNode.GetSizePx(RadialNode.Cx, ARenderer.ViewportRect.Width);
    cy := RadialNode.GetSizePx(RadialNode.Cy, ARenderer.ViewportRect.Height);
    r := RadialNode.GetSizePx(RadialNode.R, ARenderer.ViewportRect);
    fx := RadialNode.GetSizePx(RadialNode.Fx, ARenderer.ViewportRect.Width);
    fy := RadialNode.GetSizePx(RadialNode.Fy, ARenderer.ViewportRect.Height);
    fr := RadialNode.GetSizePx(RadialNode.Fr, ARenderer.ViewportRect);
    TotalTransform := Transform * ARenderer.Transformation.Matrix;
  end;

  if (r < 0) then
  begin
    // Per SVG specification, a negative radius is an error (invalid gradient).
    Result := nil;
    Exit;
  end;

  // Per SVG 2 §13.2.3, negative fr is invalid; fall back to the default 0.
  if (fr < 0) then
    fr := 0;

  LUT := GetCachedLUT(ARenderer, AGradNode, AOpacity);

  // Use the two-circle conical gradient filler whenever SVG 2 focal radius fr > 0,
  // or (unless SVG32_SVG11_RADIAL_CLAMP is defined) when the focal point (fx, fy)
  // lies on or outside the outer circle (cx, cy, r).
  // Normal in-circle gradients with fr = 0 continue using the faster TSVGRadialGradientPolygonFiller.
  UseRadialEx := (fr > 0);
{$if not defined(SVG32_SVG11_RADIAL_CLAMP)}
  if (not UseRadialEx) and (r > 0) then
  begin
    FocalDistSqr := Sqr(ToDouble(fx) - ToDouble(cx)) + Sqr(ToDouble(fy) - ToDouble(cy));
    UseRadialEx := (FocalDistSqr >= Sqr(ToDouble(r)));
  end;
{$ifend}

  if UseRadialEx then
  begin
    RadialExFiller := TRadialExGradientPolygonFiller.Create(LUT);
    try
      RadialExFiller.Center1 := FloatPoint(fx, fy);
      RadialExFiller.Radius1 := fr;
      RadialExFiller.Center2 := FloatPoint(cx, cy);
      RadialExFiller.Radius2 := r;
      RadialExFiller.TransformMatrix := TotalTransform.Matrix;
      RadialExFiller.WrapMode := WrapMode[AGradNode.SpreadMethod];
    except
      RadialExFiller.Free;
      raise;
    end;

    Result := RadialExFiller;
    Exit;
  end;

  RadialFiller := TSVGRadialGradientPolygonFiller.Create(LUT);
  try
    // Pass the gradient-space circle and focal point along with TotalTransform so
    // arbitrary affine transforms (rotation, skew, non-uniform scale) are evaluated
    // accurately per pixel by mapping device coordinates back into gradient space.
    RadialFiller.EllipseBounds := FloatRect(cx - r, cy - r, cx + r, cy + r);
    RadialFiller.FocalPoint := FloatPoint(fx, fy);
    RadialFiller.TransformMatrix := TotalTransform.Matrix;
    RadialFiller.WrapMode := WrapMode[AGradNode.SpreadMethod];
  except
    RadialFiller.Free;
    raise;
  end;

  Result := RadialFiller;
end;

//------------------------------------------------------------------------------
//
//      TPaintServerRendererConicalGradient
//
//------------------------------------------------------------------------------
class function TPaintServerRendererConicalGradient.DoCreateFiller(ARenderer: TSvgRenderer; AGradNode: TSvgGradientNode; const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller;
var
  i: Integer;
  Stop: TSvgGradientStop;
  StopColor: TColor32;
  StopOffset, MaxOffset: Single;
  BoundsWidth, BoundsHeight: Single;
  ConicalNode: TSvgConicalGradientNode;
  cx, cy: Single;
  ConicalFiller: TSVGConicalGradientPolygonFiller;
  Transform, TotalTransform, BboxMat: TFloatMatrixHelper;
begin
  BoundsWidth := ABounds.Width;
  BoundsHeight := ABounds.Height;
  if BoundsWidth <= 0 then
    BoundsWidth := 1.0;
  if BoundsHeight <= 0 then
    BoundsHeight := 1.0;

  Transform.Matrix := AGradNode.Transform;

  ConicalNode := TSvgConicalGradientNode(AGradNode);

  if ConicalNode.GradientUnits = guObjectBoundingBox then
  begin
    cx := ConicalNode.GetSizePx(ConicalNode.Cx, 1.0);
    cy := ConicalNode.GetSizePx(ConicalNode.Cy, 1.0);

    BboxMat.Matrix := IdentityMatrix;
    BboxMat.Scale(BoundsWidth, BoundsHeight);
    BboxMat.Translate(ABounds.Left, ABounds.Top);
    // Map normalized [0..1] gradient space into the element's untransformed user-space
    // bounding box (ABounds), then apply the element's CTM into device space.
    TotalTransform := Transform * BboxMat * ARenderer.Transformation.Matrix;
  end else
  begin
    cx := ConicalNode.GetSizePx(ConicalNode.Cx, ARenderer.ViewportRect.Width);
    cy := ConicalNode.GetSizePx(ConicalNode.Cy, ARenderer.ViewportRect.Height);
    TotalTransform := Transform * ARenderer.Transformation.Matrix;
  end;

  ConicalFiller := TSVGConicalGradientPolygonFiller.Create;
  try
    ConicalFiller.Center := FloatPoint(cx, cy);
    ConicalFiller.Angle := DegToRad(ConicalNode.Angle);
    ConicalFiller.StartAngle := DegToRad(ConicalNode.StartAngle);
    ConicalFiller.EndAngle := DegToRad(ConicalNode.EndAngle);
    ConicalFiller.TransformMatrix := TotalTransform.Matrix;
    ConicalFiller.WrapMode := WrapMode[AGradNode.SpreadMethod];

    ConicalFiller.Gradient.ClearColorStops;
    // Clamp stop offsets to [0, 1] and enforce non-decreasing order per SVG 1.1 §13.2.4 / SVG 2 §14.2.4.
    MaxOffset := 0.0;
    for i := 0 to AGradNode.Stops.Count - 1 do
    begin
      Stop := AGradNode.Stops[i];
      StopOffset := Stop.Offset;
      if StopOffset < MaxOffset then
        StopOffset := MaxOffset
      else
      if StopOffset > 1.0 then
        StopOffset := 1.0;
      MaxOffset := StopOffset;

      StopColor := ResolveStopColor(ARenderer, AGradNode, Stop, AOpacity);
      ConicalFiller.Gradient.AddColorStop(StopOffset, StopColor);
    end;
  except
    ConicalFiller.Free;
    raise;
  end;

  Result := ConicalFiller;
end;


//------------------------------------------------------------------------------
//
//      TPaintServerRendererMeshGradient
//
//------------------------------------------------------------------------------
class function TPaintServerRendererMeshGradient.DoCreateFiller(ARenderer: TSvgRenderer; AGradNode: TSvgGradientNode;
  const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller;
var
  MeshNode: TSvgMeshGradientNode;
  MeshFiller: TSVGMeshGradientPolygonFiller;
  RowNode: TSvgMeshRowNode;
  PatchNode: TSvgMeshPatchNode;
  Patch: TSVGMeshPatch;
  RowIdx, PatchIdx, StopIdx, k1, k2: Integer;
  StopColor: TColor32;
  Transform, TotalTransform, BboxMat: TFloatMatrixHelper;
begin
  MeshNode := TSvgMeshGradientNode(AGradNode);
  MeshNode.ResolveMesh;

  MeshFiller := TSVGMeshGradientPolygonFiller.Create;

  if MeshNode.MeshType = smtBicubic then
    MeshFiller.MeshType := mgtBicubic
  else
    MeshFiller.MeshType := mgtBilinear;

  for RowIdx := 0 to MeshNode.Children.Count - 1 do
  begin
    if MeshNode.Children[RowIdx] is TSvgMeshRowNode then
    begin
      RowNode := TSvgMeshRowNode(MeshNode.Children[RowIdx]);
      for PatchIdx := 0 to RowNode.Children.Count - 1 do
      begin
        if RowNode.Children[PatchIdx] is TSvgMeshPatchNode then
        begin
          PatchNode := TSvgMeshPatchNode(RowNode.Children[PatchIdx]);

          Patch := Default(TSVGMeshPatch);

          for k1 := 0 to 3 do
            for k2 := 0 to 3 do
              Patch.ControlPoints[k1, k2] := PatchNode.ControlPoints[k1, k2];

          for StopIdx := 0 to 3 do
          begin
            StopColor := ResolveStopColor(ARenderer, PatchNode, PatchNode.CornerColors[StopIdx], PatchNode.CornerOpacities[StopIdx] * AOpacity);
            Patch.Colors[StopIdx] := StopColor;
          end;

          MeshFiller.AddPatch(Patch);
        end;
      end;
    end;
  end;

  Transform.Matrix := AGradNode.Transform;

  if MeshNode.GradientUnits = guObjectBoundingBox then
  begin
    BboxMat.Matrix := IdentityMatrix;
    BboxMat.Scale(ABounds.Width, ABounds.Height);
    BboxMat.Translate(ABounds.Left, ABounds.Top);
    TotalTransform := Transform * BboxMat * ARenderer.Transformation.Matrix;
  end else
    TotalTransform := Transform * ARenderer.Transformation.Matrix;

  MeshFiller.TransformMatrix := TotalTransform.Matrix;
  Result := MeshFiller;
end;

//------------------------------------------------------------------------------
//
//      TPaintServerRendererPattern
//
//------------------------------------------------------------------------------
class function TPaintServerRendererPattern.CreateFiller(ARenderer: TSvgRenderer; ANode: TSvgCustomGroupNode;
  const ABounds: TFloatRect; AOpacity: Single): TCustomPolygonFiller;
var
  PatternNode: TSvgPatternNode;
  BoundsWidth, BoundsHeight, ViewportWidth, ViewportHeight: Single;
  TileX, TileY, TileWidth, TileHeight, ScaledTileWidth, ScaledTileHeight, TileRatioX, TileRatioY: Single;
  PatternBitmap: TBitmap32;
  i, BitmapWidth, BitmapHeight: Integer;
  SavedViewport: TFloatRect;
  ContentMat: TFloatMatrixHelper;
  TileViewBox: TSvgViewBox;
  MatrixScaleX, MatrixScaleY: Single;
  PatternTransform: TFloatMatrixHelper;
  TotalTransform: TFloatMatrixHelper;
  InvMat: TFloatMatrix;
  PatternFiller: TSvgPatternPolygonFiller;
const
  cMaxPatternDimension = 4096;
begin
  Result := nil;
  if (ANode = nil) or (ANode.Children.Count = 0) then
    Exit;

  PatternNode := TSvgPatternNode(ANode);

  BoundsWidth := ABounds.Width;
  BoundsHeight := ABounds.Height;
  if (BoundsWidth <= 0) then
    BoundsWidth := 1.0;
  if (BoundsHeight <= 0) then
    BoundsHeight := 1.0;

  ViewportWidth := ARenderer.ViewportRect.Width;
  ViewportHeight := ARenderer.ViewportRect.Height;
  if (ViewportWidth <= 0) then
    ViewportWidth := 1.0;
  if (ViewportHeight <= 0) then
    ViewportHeight := 1.0;

  PatternTransform.Matrix := PatternNode.PatternTransform;
  TotalTransform := PatternTransform * ARenderer.Transformation.Matrix;

  // ABounds is provided in the element's untransformed user-space coordinates.
  // When patternUnits = guObjectBoundingBox (default), tile attributes x, y, width, height
  // are defined in normalized bounding box units [0..1] (or percentages) relative to ABounds.
  // Using PatternNode.<Attr>.ToPixels(1.0) correctly evaluates both percentages (50% -> 0.5)
  // and fractions/numbers (0.5 -> 0.5) against the 1.0 normalized reference size.
  if (PatternNode.PatternUnits = guObjectBoundingBox) then
  begin
    TileWidth := PatternNode.Width.ToPixels(1.0) * BoundsWidth;
    TileHeight := PatternNode.Height.ToPixels(1.0) * BoundsHeight;
    TileX := ABounds.Left + PatternNode.X.ToPixels(1.0) * BoundsWidth;
    TileY := ABounds.Top + PatternNode.Y.ToPixels(1.0) * BoundsHeight;
  end else
  begin
    TileX := PatternNode.GetSizePx(PatternNode.X, ViewportWidth);
    TileY := PatternNode.GetSizePx(PatternNode.Y, ViewportHeight);
    TileWidth := PatternNode.GetSizePx(PatternNode.Width, ViewportWidth);
    TileHeight := PatternNode.GetSizePx(PatternNode.Height, ViewportHeight);
  end;

  if (TileWidth <= 0) or (TileHeight <= 0) then
    Exit;

  MatrixScaleX := GR32_Math.Hypot(TotalTransform.Matrix[0, 0], TotalTransform.Matrix[0, 1]);
  MatrixScaleY := GR32_Math.Hypot(TotalTransform.Matrix[1, 0], TotalTransform.Matrix[1, 1]);
  if (MatrixScaleX <= 0) then
    MatrixScaleX := 1.0;
  if (MatrixScaleY <= 0) then
    MatrixScaleY := 1.0;

  // When zoomed in, clamp tile bitmap dimensions proportionally so the aspect ratio
  // of the tile is strictly preserved, preventing anisotropic distortion (e.g. rhombuses
  // becoming squares or angles changing from 60° to 45°/90°).
  ScaledTileWidth := TileWidth * MatrixScaleX;
  ScaledTileHeight := TileHeight * MatrixScaleY;
  if (ScaledTileWidth > cMaxPatternDimension) or (ScaledTileHeight > cMaxPatternDimension) then
  begin
    if (ScaledTileWidth > ScaledTileHeight) then
    begin
      BitmapWidth := cMaxPatternDimension;
      BitmapHeight := Clamp(Round(ScaledTileHeight * cMaxPatternDimension / ScaledTileWidth), 1, cMaxPatternDimension);
    end else
    begin
      BitmapHeight := cMaxPatternDimension;
      BitmapWidth := Clamp(Round(ScaledTileWidth * cMaxPatternDimension / ScaledTileHeight), 1, cMaxPatternDimension);
    end;
  end else
  begin
    BitmapWidth := Clamp(Round(ScaledTileWidth), 1, cMaxPatternDimension);
    BitmapHeight := Clamp(Round(ScaledTileHeight), 1, cMaxPatternDimension);
  end;

  PatternFiller := nil;
  PatternBitmap := TBitmap32.Create;
  try
    PatternBitmap.SetSize(BitmapWidth, BitmapHeight);
    PatternBitmap.DrawMode := dmBlend;

    ARenderer.Transformation.Push;
    try
      SavedViewport := ARenderer.ViewportRect;

      ARenderer.Transformation.Clear;
      ARenderer.ViewportRect := FloatRect(0, 0, BitmapWidth, BitmapHeight);

      // Sets up ContentMat to render pattern child geometry onto offscreen tile bitmap
      ContentMat.Matrix := IdentityMatrix;
      if PatternNode.ViewBox.IsValid then
      begin
        TileViewBox := PatternNode.ViewBox;
        ContentMat.Matrix := TileViewBox.GetTransform(FloatRect(0, 0, BitmapWidth, BitmapHeight), PatternNode.PreserveAspectRatio);
      end else
      if PatternNode.PatternContentUnits = guObjectBoundingBox then
      begin
        // When patternContentUnits = guObjectBoundingBox, child geometry coordinates
        // are defined in normalized [0..1] bounding box units relative to the element's
        // untransformed user-space bounding box (BoundsWidth, BoundsHeight).
        // The tile's content coordinate system origin (0, 0) is at the top-left of the tile bitmap,
        // so content is scaled to the tile bitmap without translating by the pattern tile offset.
        TileRatioX := BitmapWidth / TileWidth;
        TileRatioY := BitmapHeight / TileHeight;
        ContentMat.Scale(BoundsWidth * TileRatioX, BoundsHeight * TileRatioY);
      end else
      begin
        // When patternContentUnits = guUserSpaceOnUse, child geometry coordinates
        // are defined in user space units directly mapping 1:1 with tile space.
        TileRatioX := BitmapWidth / TileWidth;
        TileRatioY := BitmapHeight / TileHeight;
        ContentMat.Scale(TileRatioX, TileRatioY);
      end;

      ARenderer.ApplyMatrix(ContentMat.Matrix);

      for i := 0 to PatternNode.Children.Count - 1 do
        ARenderer.RenderNode(PatternBitmap, PatternNode.Children[i]);

    finally
      ARenderer.Transformation.Pop;
      ARenderer.ViewportRect := SavedViewport;
    end;

    if (AOpacity < 1.0) then
      PatternBitmap.MasterAlpha := Round(AOpacity * 255);

    PatternFiller := TSvgPatternPolygonFiller.Create(PatternBitmap);
    PatternBitmap := nil; // Filler now owns the bitmap

    if IsIdentityMatrix(TotalTransform.Matrix) then
    begin
      // Pattern can be blitted 1:1 by filler
      PatternFiller.AffineTransform := False;
      PatternFiller.OffsetX := Round(TileX);
      PatternFiller.OffsetY := Round(TileY);
    end else
    begin
      // Pattern must be transformed and sampled by filler
      InvMat := TotalTransform.Matrix;
      GR32_Transforms.Invert(InvMat);

      PatternFiller.AffineTransform := True;
      PatternFiller.InvMatrix := InvMat;
      PatternFiller.TileX := TileX;
      PatternFiller.TileY := TileY;
      PatternFiller.TileWidth := TileWidth;
      PatternFiller.TileHeight := TileHeight;
      PatternFiller.ScaleBmpX := BitmapWidth / TileWidth;
      PatternFiller.ScaleBmpY := BitmapHeight / TileHeight;
    end;

    Result := PatternFiller;
  except
    PatternBitmap.Free;
    PatternFiller.Free;
    raise;
  end;
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

procedure RegisterRenderers;
begin
  TSvgPatternNode.RegisterRenderClass(TPaintServerRendererPattern);

  TSvgLinearGradientNode.RegisterRenderClass(TPaintServerRendererLinearGradient);
  TSvgRadialGradientNode.RegisterRenderClass(TPaintServerRendererRadialGradient);
  TSvgConicalGradientNode.RegisterRenderClass(TPaintServerRendererConicalGradient);
  TSvgMeshGradientNode.RegisterRenderClass(TPaintServerRendererMeshGradient);
end;

initialization
  RegisterRenderers;
end.
