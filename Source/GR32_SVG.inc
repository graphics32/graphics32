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

//------------------------------------------------------------------------------
//
//      GR32_SVG.inc
//
//------------------------------------------------------------------------------
// Compile-time configuration defines for Graphics32 SVG support
//------------------------------------------------------------------------------


//------------------------------------------------------------------------------
//      Parsing & Specification Compatibility
//------------------------------------------------------------------------------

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

// Define SVG32_SVG11_RADIAL_CLAMP to clamp radialGradient focal points (fx, fy)
// that lie outside the outer circle (cx, cy, r) onto the circle boundary per
// SVG 1.1 §13.2.3 (matching Inkscape). When not defined, SVG 2 two-circle
// conical radial gradient semantics are used (matching Firefox, Chrome, resvg).
{-$define SVG32_SVG11_RADIAL_CLAMP}

// Define SVG32_FIREFOX to mimic Firefox's behavior in the cases where it differs
// from the SVG1.1 or SVG2 specs.
{-$define SVG32_FIREFOX}

// Define SVG32_INKSCAPE to mimic Inkscape's behavior in the cases where it differs
// from the SVG1.1 or SVG2 specs.
{-$define SVG32_INKSCAPE}

{$if defined(SVG32_INKSCAPE)}
{$undef SVG32_FIREFOX}
{$define SVG32_SVG11_RADIAL_CLAMP}
{$ifend}


//------------------------------------------------------------------------------
//      Path Flattening
//------------------------------------------------------------------------------

{-$define SVG32_CULL_SHAPES} // Replaces out-of-viewport beziers with straight line segments. Needs work
{$define SVG32_MIN_CURVE_SPAN} // Collapse curves to lines if the span is below a limit (half a pixel)


//------------------------------------------------------------------------------
//      Renderer
//------------------------------------------------------------------------------

{$define SVG32_USE_SIMD_MASK_FILTERS}
{-$define SVG32_ROI_DEBUGDRAW} // Visualize ROI
{$define SVG32_CACHE_BITMAPS}

// Define SVG32_FRUSTUM_CULLING to have elements outside the viewport
// (bitmap.ClipRect) culled.
{$define SVG32_FRUSTUM_CULLING}

// Define SVG32_HIQ_AFFINE_TRANSFORM to perform affine bitmap transformations
// using TKernelResampler instead of TLinearResampler.
//
// By default TLinearResampler is used to perform affine bitmap transformations.
// Unfortunately this resampler does not handle semitransparency correctly (it
// resamples straight RGB instead of premultiplied RGB) so it might produce dark
// edges in the transitions between opaque and transparent pixels.
// To avoid this problem a kernel resampler (TKernelResampler) can be used
// instead at the cost of some performance.
{-$define SVG32_HIQ_AFFINE_TRANSFORM}


//------------------------------------------------------------------------------
//      Filters
//------------------------------------------------------------------------------

// The W3C SVG 1.1. test cases relies on the input being
// linear RGB, and we don't currently support the
// color-interpolation-filters attribute, so we have to
// assume the input is sRGB and do the conversion to linear.
// We can enable this on a filter-by-filter basis since it isn't really
// that important, and most renderers ignore the problem anyway
{$define SVG32_FEDISPLACEMENTMAP_GAMMA}
{$define SVG32_FECOMPONENTTRANSFER_GAMMA}
