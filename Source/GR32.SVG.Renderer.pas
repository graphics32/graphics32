unit GR32.SVG.Renderer;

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

// Define SVG32_FIREFOX to mimic Firefox's behavior in the cases where it differs
// from the SVG1.1 or SVG2 specs.
{-$define SVG32_FIREFOX}

// Define SVG32_INKSCAPE to mimic Inkscape's behavior in the cases where it differs
// from the SVG1.1 or SVG2 specs.
{-$define SVG32_INKSCAPE}

{$if defined(SVG32_INKSCAPE)}
{$undef SVG32_FIREFOX}
{$ifend}


{$if defined(DCC) and (CompilerVersion >= 28.0)}
  {$define USE_PPL} // Use Delphi's Parallel Programming Library (introduced XE7)
{$ifend}

uses
  SysUtils, Classes, Graphics, Generics.Collections,
  GR32,
  GR32_Transforms,
  GR32_Rasterizers,
  GR32_Polygons,
  GR32_VectorUtils,
  GR32_ColorGradients,
  GR32.Text.Types,
  GR32.SVG.Types,
  GR32.SVG.Tree;

//------------------------------------------------------------------------------
//
//      TMapPool<T>
//
//------------------------------------------------------------------------------
// Manages a pool of TCustomMap objects.
//------------------------------------------------------------------------------
type
  TMapPool<T: TCustomMap; TElement> = class abstract(TObject)
  private type
    TPoolEntry = record
      Element: T;
      Size: Int64;
      Generation: Cardinal; // FGeneration at the time the entry was released into the pool
      Timestamp: UInt64; // FClock at the time the entry was released into the pool
    end;
{$if not defined(FPC)}
    TPool = TList<TPoolEntry>; // List of maps ordered by byte size. Smallest first.
{$else}
    TPool = class(TList<TPoolEntry>)
    public
      property List: TArray<TPoolEntry> read FItems;
    end;
{$ifend}
  private
    FPool: TPool;
    FMaxSize: Int64;
    FPoolSize: Int64;
    FGeneration: Cardinal; // Generation: Incremented when Sweep is called
    FMaxAge: Cardinal;
    FClock: UInt64; // Age: Incremented every time Release is called
    function GetCount: Integer;
  protected
    function CreateNewMap: T; virtual; abstract;
    procedure PrepareMap(Map: T); virtual;
    function GetMapBufferSize(Map: T): Int64; virtual;
    function CandidateWouldReallocate(Candidate: T; TargetSize: Int64): boolean; virtual;
    procedure PurgeFromPool(Index: integer);
  public
    constructor Create(AMaxSize: Int64 = 0);
    destructor Destroy; override;
    function Acquire(AWidth, AHeight: Integer; AClear: Boolean = True): T;
    procedure Release(Map: T); virtual;
    procedure Sweep; // Increments generation counter and sweeps based on generation age
    procedure Clear;
    property MaxSize: Int64 read FMaxSize write FMaxSize;
    property MaxAge: Cardinal read FMaxAge write FMaxAge;
    property PoolSize: Int64 read FPoolSize;
    property Count: Integer read GetCount;
  end;

//------------------------------------------------------------------------------
//
//      TSvgBitmapPool
//
//------------------------------------------------------------------------------
// Reusable pool of intermediate TCustomBitmap32 offscreen surfaces to eliminate
// frequent heap allocations/deallocations during nested group opacity, clip
// path, and mask compositing.
// All bitmaps use the TMemoryBackend backend.
//------------------------------------------------------------------------------
type
  TSvgBitmapPool = class(TMapPool<TCustomBitmap32, TColor32>)
  private
    FBitmapMaxOversize: NativeInt;
  protected
    function CreateNewMap: TCustomBitmap32; override;
    procedure PrepareMap(Map: TCustomBitmap32); override;
    function GetMapBufferSize(Map: TCustomBitmap32): Int64; override;
    function CandidateWouldReallocate(Candidate: TCustomBitmap32; TargetSize: Int64): boolean; override;
  public
    procedure Release(Map: TCustomBitmap32); override;
    property BitmapMaxOversize: NativeInt read FBitmapMaxOversize write FBitmapMaxOversize;
  end;


//------------------------------------------------------------------------------
//
//      TSvgPatternPolygonFiller
//
//------------------------------------------------------------------------------
// Tiling bitmap polygon filler with transformation support.
//------------------------------------------------------------------------------
type
  TSvgPatternPolygonFiller = class(TBitmapPolygonFiller)
  private
    FPatternBmp: TBitmap32;
    FAffineTransform: Boolean;
    FInvMatrix: TFloatMatrix;
    FTileX: Single;
    FTileY: Single;
    FTileWidth: Single;
    FTileHeight: Single;
    FScaleBmpX: Single;
    FScaleBmpY: Single;
    FWrapProcX, FWrapProcY: TWrapProc;
  protected
    function GetFillLine: TFillLineEvent; override;
    procedure FillLineAxisAligned(Dst: PColor32; DstX, DstY, Length: Integer;
      AlphaValues: PColor32; CombineMode: TCombineMode);
    procedure FillLineTransformed(Dst: PColor32; DstX, DstY, Length: Integer;
      AlphaValues: PColor32; CombineMode: TCombineMode);
  public
    constructor Create(APatternBmp: TBitmap32); reintroduce;
    destructor Destroy; override;

    procedure BeginRendering; override;

    property PatternBmp: TBitmap32 read FPatternBmp;
    property AffineTransform: Boolean read FAffineTransform write FAffineTransform;
    property InvMatrix: TFloatMatrix read FInvMatrix write FInvMatrix;
    property TileX: Single read FTileX write FTileX;
    property TileY: Single read FTileY write FTileY;
    property TileWidth: Single read FTileWidth write FTileWidth;
    property TileHeight: Single read FTileHeight write FTileHeight;
    property ScaleBmpX: Single read FScaleBmpX write FScaleBmpX;
    property ScaleBmpY: Single read FScaleBmpY write FScaleBmpY;
  end;


//------------------------------------------------------------------------------
//
//      TSvgRenderer
//
//------------------------------------------------------------------------------
type
  TFontInfo = record
    FontFamily: UTF8String;
    Style: TFontStyles;
    Size: integer;
  end;

  TResamplerQuality = (
    rqFast,             // Resample using TNearestResampler
    rqNormal,           // Resample using TLinearResampler
    rqHigh              // Resample using TKernelResampler
  );

  TSvgProcessingMode = (// https://www.w3.org/TR/SVG/conform.html#processing-modes
    pmSecureStatic,     // Default: External files disabled; data: URIs & #fragments allowed (SVG 2 Secure Static Mode)
    pmStatic            // External files allowed via OnResolveExternalFile (SVG 2 Static Mode)
  );

  TSvgRendererResolveExternalFileEvent = procedure(Sender: TObject; const Filename: string; Stream: TStream; var Allow: boolean) of object;
  TSvgRendererResolveFontEvent = procedure(Sender: TObject; const AFontFamily, AWeightStr, AStyleStr: string; ASize: integer; var AFontInfo: TFontInfo);

  TSvgRenderer = class(TObject)
  private const
    // Maps TSvgJoinStyle to GR32 TJoinStyle for polyline-based stroking
    // (sjsArcs on <path> elements is handled separately via BuildArcsStrokePolygons)
    SvgJoinStyleMap: array[TSvgJoinStyle] of TJoinStyle = (jsMiter, jsBevel, jsRound, jsMiter);
  private const
    cMaxFilterDimension = 1024;
    cBitmapMaxOversize = 512*1024;
    cBitmapPoolMaxSize = 256*1024*1024;
    cBitmapPoolMaxAge = 8;

  protected type
    TThemeColor = (tcStroke, tcFill);

  private type
    TSvgPaintContext = record
    private
      FContextNode: TSvgNode;
      FContextBounds: TFloatRect;
      FHasContextBounds: Boolean;
      function GetActive: boolean;
      function GetContextBounds: TFloatRect;
      function GetTransformedContextBounds: TFloatRect;
      procedure SetContextNode(const Value: TSvgNode);
    public
      ContextViewport: TFloatRect;
      ContextMatrix: TFloatMatrix;
      ContextOffscreenOffset: TPoint;
      FillColor: TSvgColor;
      FillPaintServer: TSvgPaintServerNode;
      StrokeColor: TSvgColor;
      StrokePaintServer: TSvgPaintServerNode;

      property ContextNode: TSvgNode read FContextNode write SetContextNode;
      property ContextBounds: TFloatRect read GetContextBounds; // User-space GetObjectBoundingBox of the context element
      property TransformedContextBounds: TFloatRect read GetTransformedContextBounds;
      property Active: boolean read GetActive;
    end;

  private
    FTarget: TCustomBitmap32;
    FViewportRect: TFloatRect;
    FDocumentRoot: TSvgDocumentNode;
    FBitmapPool: TSvgBitmapPool;
    FPolyRenderer: TPolygonRenderer32;
    FProcessingMode: TSvgProcessingMode;
    FRecursionDepth: integer;
    FRenderingClipPath: integer;
    FFilteredNode: TSvgNode;
    FTransformation: TAffineTransformation;
    FResamplers: array[TResamplerQuality] of TCustomResampler;
    FRasterizer: TRasterizer;
    FTransformer: TCustomSampler;

    FThemeFillColor: TSvgColor;
    FThemeStrokeColor: TSvgColor;
    FCurrentColor: TSvgColor;
    FOverridePreserveAspectRatio: Boolean;
    FPreserveAspectRatioOverride: TSvgPreserveAspectRatio;
    FOffscreenOffset: TPoint;
    FOnResolveExternalFile: TSvgRendererResolveExternalFileEvent;
    FOnResolveFontEvent: TSvgRendererResolveFontEvent;
    FMaxFilterDimension: integer;
    FCanRasterizeText: boolean;
    FPaintContext: TSvgPaintContext;

    function GetTransformation: TAffineTransformation;
    procedure SetThemeFillColor32(AColor: TColor32);
    procedure SetThemeStrokeColor32(AColor: TColor32);
    function GetThemeFillColor32: TColor32;
    function GetThemeStrokeColor32: TColor32;
    procedure SetCurrentColor32(AColor: TColor32);
    function GetCurrentColor32: TColor32;
    function GetIsRenderingClipPath: boolean;
    function GetResampler(Quality: TResamplerQuality): TCustomResampler;
    function GetBitmapMaxOversize: integer;
    function GetBitmapPoolMaxSize: integer;
    procedure SetBitmapMaxOversize(const Value: integer);
    procedure SetBitmapPoolMaxSize(const Value: integer);
  protected
    // Fill/stroke a polypolygon OR fill a bitmap.
    // If APoints=nil then ATarget is filled directly, otherwise the polypolygon is
    // rendered onto it using the fill/stroke.
    // When AObjectBounds is non-nil it supplies explicit target-space objectBoundingBox
    // bounds for paint servers (e.g. <text>/<tspan> sharing the enclosing <text> bbox,
    // or stroked paths using unstroked geometry) instead of GetPathBounds(APoints).
    procedure RenderPolyPolygon(ATarget: TCustomBitmap32; APaintServer: TSvgPaintServerNode; AOpacity: Single; AColor: TSvgColor;
      const APoints: TArrayOfArrayOfFloatPoint = nil; AFillMode: TPolyFillMode = pfWinding; AUseContextPaint: Boolean = False;
      const AObjectBounds: PFloatRect = nil);
    procedure AdjustOffscreenOffset(X, Y: integer);


    procedure SetupResampler(ABitmap: TCustomBitmap32; AQuality: TResamplerQuality);
    procedure Transform(Dst, Src: TCustomBitmap32; Transformation: TTransformation; const DstClip: TRect; Reverse: boolean; AResampler: TCustomResampler);

    procedure RenderPathNode(ATarget: TCustomBitmap32; APathNode: TSvgPathNode);
    procedure RenderImageNode(ATarget: TCustomBitmap32; AImageNode: TSvgImageNode);
    procedure RenderImage(ATarget: TCustomBitmap32; const AHref: UTF8String; const ATargetRect: TFloatRect; const APreserveAspectRatio: TSvgPreserveAspectRatio; AImageNode: TSvgImageNode = nil);
    // Renders vector text/decoration outlines for ANode.
    // When AUserObjectBounds is non-nil it supplies the enclosing <text> element's
    // local user-space typographic bounding box for paint servers, clip-paths, and masks.
    procedure RenderTextPathData(ATarget: TCustomBitmap32; const APathPoints: TArrayOfArrayOfFloatPoint; ANode: TSvgNode;
      const AUserObjectBounds: PFloatRect = nil);
    procedure RenderTextAreaNode(ATarget: TCustomBitmap32; ATextAreaNode: TSvgTextAreaNode);
    function LayoutAndRenderTextNode(ATarget: TCustomBitmap32; ATextNode: TSvgTextNode; AMeasureOnly: Boolean; out AMeasuredBounds: TFloatRect): Boolean;
    function MeasureTextObjectBoundingBox(ATextNode: TSvgTextNode; out ABounds: TFloatRect): Boolean;
    function GetNodeObjectBoundingBox(ANode: TSvgNode): TFloatRect;
    procedure RenderTextNode(ATarget: TCustomBitmap32; ATextNode: TSvgTextNode);
    procedure RenderGroupNode(ATarget: TCustomBitmap32; AGroupNode: TSvgCustomGroupNode);
    procedure RenderClipPathNode(AMaskBmp: TCustomBitmap32; AClipNode: TSvgClipPathNode; const AUserObjectBounds: TFloatRect; const ARoiRect: TRect);
    procedure RenderClipShape(AMaskBmp: TCustomBitmap32; ANode: TSvgNode; const AUserObjectBounds: TFloatRect);
    procedure RenderMaskNode(AMaskBmp: TCustomBitmap32; AMaskNode: TSvgMaskNode; const AUserObjectBounds, ATargetBounds: TFloatRect; const ARoiRect: TRect);
    procedure RenderMarker(ATarget: TCustomBitmap32; AMarker: TSvgMarkerNode; const AVertex: TFloatPoint; AAngle: Single; AStrokeWidth: Single); // Angle is in radians!
    procedure RenderMarkers(ATarget: TCustomBitmap32; APathNode: TSvgPathNode; const AMarkerVertices: TSvgPathNode.TMarkerVertices; AStrokeWidth: Single);
    function CanUseScreenSpaceFilter(AFilterNode: TSvgFilterNode; ANode: TSvgNode; const TotalMat: TFloatMatrixHelper;
      const NodeBounds, UserFilterRegionRect: TFloatRect; out BlurMarginLocal: Single): Boolean;
    procedure RenderFilter(ATarget: TCustomBitmap32; AFilterNode: TSvgFilterNode; ANode: TSvgNode);
    procedure RenderNodeContent(ATarget: TCustomBitmap32; ANode: TSvgNode);
    procedure RenderNodeUnfiltered(ATarget: TCustomBitmap32; ANode: TSvgNode);
    function CanCullNode(ATarget: TCustomBitmap32; ANode: TSvgNode): boolean;
    function CanRasterizeText(ABitmap: TCustomBitmap32): boolean;
    procedure ApplyClipPath(ATarget: TCustomBitmap32; ANode: TSvgNode; const AUserObjectBounds: TFloatRect; const ARoiRect: TRect; ATranslate: boolean = True);
    procedure ApplyClipPathNode(ATarget: TCustomBitmap32; AClipNode: TSvgClipPathNode; const AUserObjectBounds: TFloatRect; const ARoiRect: TRect; ATranslate: boolean = True);
    procedure ApplyClipShape(ATarget: TCustomBitmap32; ANode: TSvgNode; const AUserObjectBounds: TFloatRect; const ARoiRect: TRect; ATranslate: boolean = True);
    procedure ApplyMaskNode(ATarget: TCustomBitmap32; AMaskNode: TSvgMaskNode; const AUserObjectBounds, ATargetBounds: TFloatRect; const ARoiRect: TRect);
    function GetTransformedPoints(const APoints: TArrayOfArrayOfFloatPoint): TArrayOfArrayOfFloatPoint;
    function GetPathBounds(const APoints: TArrayOfArrayOfFloatPoint): TFloatRect;
    function GetEffectiveColor(ANode: TSvgNode; AColor: TSvgColor; AThemeColor: TThemeColor = tcFill): TSvgColor; // protected to be accesible by TFilterContext
    function GetEffectiveFontWeight(ANode: TSvgNode): Integer;
    function ResolveDocumentViewBox(ADoc: TSvgDocumentNode; AViewportWidth, AViewportHeight: Single): TSvgViewBox;
    procedure VerticalBlur32(ASource, ADest: TCustomBitmap32; ARadius: TFloat);
    procedure ResolveFont(ANode: TSvgNode; ASize: integer; var AFontInfo: TFontInfo); overload;
    procedure ResolveFont(const AFontFamily, AWeightStr, AStyleStr: UTF8String; ASize: integer; var AFontInfo: TFontInfo); overload;
    procedure DoResolveFont(const AFontFamily, AWeightStr, AStyleStr: UTF8String; ASize: integer; var AFontInfo: TFontInfo); virtual;
    function DoResolveExternalFile(const Filename: string; Stream: TStream): boolean; virtual;
    function ResolveFillPaint(ANode: TSvgNode; AOpacity: Single): boolean; overload;
    function ResolveFillPaint(ANode: TSvgNode; AOpacity: Single; out AColor: TSvgColor; out APaintServer: TSvgPaintServerNode): boolean; overload;
    function ResolveFillPaint(ANode: TSvgNode; AOpacity: Single; out AColor: TSvgColor; out APaintServer: TSvgPaintServerNode; out AUseContextBounds: Boolean): boolean; overload;
    function ResolveStrokePaint(ANode: TSvgNode; AOpacity: Single; AStrokeWidth: Single; out AColor: TSvgColor; out APaintServer: TSvgPaintServerNode): boolean; overload;
    function ResolveStrokePaint(ANode: TSvgNode; AOpacity: Single; AStrokeWidth: Single; out AColor: TSvgColor; out APaintServer: TSvgPaintServerNode; out AUseContextBounds: Boolean): boolean; overload;
    function ResolveImageTargetRect(ANode: TSvgImageNode; AImageWidth, AImageHeight: Single; const ADestRect: TFloatRect): TFloatRect;
    procedure BeginRenderClipPath;
    procedure EndRenderClipPath;
    property IsRenderingClipPath: boolean read GetIsRenderingClipPath;
    // NeedsOffscreenSurface: Centralized check determining whether ANode requires
    // offscreen surface allocation for clip-path, mask, opacity, blend mode, or
    // container isolation, and resolves the effective blend mode to use when
    // compositing. Depends on ANode.InheritsBlendMode and
    // ANode.NeedsOffscreenIsolation(FDocumentRoot).
    function NeedsOffscreenSurface(ANode: TSvgNode; out ABlendMode: TSvgBlendMode): Boolean;
    // CompositeOffscreenSurface: Applies clip-path, alpha mask, opacity, and
    // blends AOffscreenBmp onto ATarget at ARoi's origin in the standard SVG
    // compositing order (clip-path -> mask -> opacity -> blend).
    procedure CompositeOffscreenSurface(ATarget, AOffscreenBmp: TCustomBitmap32; ANode: TSvgNode;
      const AObjectBounds, AUnclippedWorldBounds: TFloatRect; const ARoi: TRect; ABlendMode: TSvgBlendMode);

    property Target: TCustomBitmap32 read FTarget;
    property Resampler[Quality: TResamplerQuality]: TCustomResampler read GetResampler;
    property BitmapPool: TSvgBitmapPool read FBitmapPool;
  public
    constructor Create; virtual;
    destructor Destroy; override;

    function GetOffscreenBitmap(AWidth, AHeight: Integer; AClear: Boolean = True): TCustomBitmap32;
    procedure ReleaseOffscreenBitmap(var ABitmap: TCustomBitmap32);
    procedure BlendOffscreenSurface(ATarget, ASource: TCustomBitmap32; ABlendMode: TSvgBlendMode; AX: Integer; AY: Integer); overload;
    procedure BlendOffscreenSurface(ATarget, ASource: TCustomBitmap32; ABlendMode: TSvgBlendMode); overload;
    procedure StretchOffscreenSurface(ATarget, ASource: TCustomBitmap32; ABlendMode: TSvgBlendMode; ADestRect: TRect);

    procedure ApplyMatrix(const AMatrix: TFloatMatrix);
    procedure ClearThemeColors;

    procedure RenderDocument(ATarget: TCustomBitmap32; ADoc: TSvgDocumentNode; const ATargetRect: TFloatRect; AViewportWidth, AViewportHeight: Single); overload;
    procedure RenderDocument(ATarget: TCustomBitmap32; ADoc: TSvgDocumentNode; const ATargetRect: TFloatRect); overload;
    procedure RenderDocument(ATarget: TCustomBitmap32; ADoc: TSvgDocumentNode); overload;
    procedure RenderNode(ATarget: TCustomBitmap32; ANode: TSvgNode);

    function GetDocumentBounds(ADoc: TSvgDocumentNode; const ATargetRect: TFloatRect): TFloatRect; overload;
    function GetDocumentBounds(ADoc: TSvgDocumentNode; const ATargetRect: TFloatRect; AViewportWidth, AViewportHeight: Single): TFloatRect; overload;

    property Transformation: TAffineTransformation read GetTransformation;
    property ViewportRect: TFloatRect read FViewportRect write FViewportRect;
    property ProcessingMode: TSvgProcessingMode read FProcessingMode write FProcessingMode;
    property ThemeFillColor: TSvgColor read FThemeFillColor write FThemeFillColor;
    property ThemeFillColor32: TColor32 read GetThemeFillColor32 write SetThemeFillColor32;
    property ThemeStrokeColor: TSvgColor read FThemeStrokeColor write FThemeStrokeColor;
    property ThemeStrokeColor32: TColor32 read GetThemeStrokeColor32 write SetThemeStrokeColor32;
    property CurrentColor: TSvgColor read FCurrentColor write FCurrentColor;
    property CurrentColor32: TColor32 read GetCurrentColor32 write SetCurrentColor32;
    property OverridePreserveAspectRatio: Boolean read FOverridePreserveAspectRatio write FOverridePreserveAspectRatio;
    property PreserveAspectRatioOverride: TSvgPreserveAspectRatio read FPreserveAspectRatioOverride write FPreserveAspectRatioOverride;

    property MaxFilterDimension: integer read FMaxFilterDimension write FMaxFilterDimension;
    property BitmapMaxOversize: integer read GetBitmapMaxOversize write SetBitmapMaxOversize;
    property BitmapPoolMaxSize: integer read GetBitmapPoolMaxSize write SetBitmapPoolMaxSize;

    property OnResolveExternalFile: TSvgRendererResolveExternalFileEvent read FOnResolveExternalFile write FOnResolveExternalFile;
    property OnResolveFontEvent: TSvgRendererResolveFontEvent read FOnResolveFontEvent write FOnResolveFontEvent;
  end;

//------------------------------------------------------------------------------

var
  SvgSystemFonts: record
    SansSerif: UTF8String;
    Serif: UTF8String;
    Monospace: UTF8String;
  end = (
    SansSerif:          'Arial';
    Serif:              'Times New Roman';
    Monospace:          'Courier New'
  );

var
  DefaultSvgTextLayout: TTextLayout = (
    (*
    ** Vertical typeface metrics
    *)
    VerticalMetrics:            vmTypographic;

    (*
    ** Vertical line spacing
    *)
    InterLineFactor:            1.0;
    InterParagraphFactor:       1.5;

    (*
    ** Alignment
    *)
    AlignmentHorizontal:        TextAlignHorLeft;
    AlignmentVertical:          TextAlignVerTop;

    (*
    ** Horizontal justification
    *)
    AlignmentHorizontalLastLine: TextAlignHorLastStart;

    MinInterWordSpaceFactor:    0.8;
    MaxInterWordSpaceFactor:    2.0;
    MaxInterCharSpaceFactor:    0.2;


    (*
    ** Misc
    *)
    Kerning:                    True; // Kerning is enabled by default in svg
    WordWrap:                   False;
    SingleLine:                 True;
    LineBreakIsParagraph:       False;
    DoubleLineBreakIsParagraph: False;
    RemoveLeadingSpace:         False;
    TrimSideBearings:           False;

    (*
    ** Clipping
    *)
    ClipLayout:                 True;
    ClipRaster:                 True;
  );

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  Types,
  Math,
  GR32_Blend,
  GR32_Math,
  GR32_LowLevel,
  GR32_Backends,
  GR32_Backends_Generic,
  GR32_Paths,
  GR32_Resamplers,
  GR32_Filters,
  GR32.Blur,
  GR32.Transpose,
  GR32.Blend.Modes,
  GR32.Blend.Modes.PorterDuff,
  GR32.Blend.Modes.PhotoShop,
  GR32.SVG.Utf8,
  GR32.SVG.Path,
  GR32.SVG.Stroke,
  // The following units need to be referenced so they can register their renderers
  GR32.SVG.Renderer.Filters,
  GR32.SVG.Renderer.PaintServers;

const
  OneOver255: Single = 1 / 255;

const
  cMaxRecursions = 20;

function GetTotalPathLength(const APoints: TArrayOfArrayOfFloatPoint; const APolyClosed: TArray<boolean>): Single;
var
  i, j: Integer;
  p1, p2: TFloatPoint;
  First: integer;
begin
  Result := 0;

  for i := 0 to High(APoints) do
  begin
    if (Length(APoints[i]) < 2) then
      continue;

    if (APolyClosed <> nil) and (i <= High(APolyClosed)) and (APolyClosed[i]) then
    begin
      First := 0;
      p2 := APoints[i][High(APoints[i])] // Closing segment goes from last to first point
    end else
    begin
      First := 1;
      p2 := APoints[i][0];
    end;

    for j := First to High(APoints[i]) do
    begin
      p1 := p2;
      p2 := APoints[i][j];
      Result := Result + GR32_Math.Hypot(p2.X - p1.X, p2.Y - p1.Y);
    end;
  end;
end;

(*
  GetPointAndTangentAtDistance:
  Calculates the 2D position (APoint) and tangent orientation angle in degrees (ATangentAngle)
  at a specified linear distance (ADistance) along a poly-polygon path (APoints).
  Returns True if ADistance falls within the total length of the path.
  Returns False if ADistance is less than 0 or exceeds the total path length (W3C SVG 1.1 §10.10 clipping behavior).
*)
function GetPointAndTangentAtDistance(const APoints: TArrayOfArrayOfFloatPoint; ADistance: Single; out APoint: TFloatPoint; out ATangentAngle: Single): Boolean;
var
  i, j: Integer;
  p1, p2: TFloatPoint;
  SegmentLength, AccumulatedLength, RemainingDistance, dx, dy, t: Single;
begin
  Result := False;
  APoint := FloatPoint(0, 0);
  ATangentAngle := 0;
  if (Length(APoints) = 0) or (ADistance < 0) then
    Exit;

  AccumulatedLength := 0;
  for i := 0 to High(APoints) do
  begin
    for j := 0 to High(APoints[i]) - 1 do
    begin
      p1 := APoints[i][j];
      p2 := APoints[i][j + 1];
      dx := p2.X - p1.X;
      dy := p2.Y - p1.Y;

      if (dx = 0) and (dy = 0) then
        Continue;

      SegmentLength := GR32_Math.Hypot(dx, dy);

      if (ADistance >= AccumulatedLength) and (ADistance <= AccumulatedLength + SegmentLength) then
      begin
        RemainingDistance := ADistance - AccumulatedLength;
        t := RemainingDistance / SegmentLength;
        // Lerp
        APoint.X := p1.X + t * dx;
        APoint.Y := p1.Y + t * dy;
        ATangentAngle := RadToDeg(ArcTan2(dy, dx));
        Exit(True);
      end;

      AccumulatedLength := AccumulatedLength + SegmentLength;
    end;
  end;
end;

function GetSubtreeText(ANode: TSvgNode): UnicodeString;
var
  Child: TSvgNode;
begin
  Result := '';
  if ANode is TSvgTextPositioningNode then
    Result := TSvgTextPositioningNode(ANode).TextContent;

  if ANode is TSvgCustomGroupNode then
  begin
    for Child in TSvgCustomGroupNode(ANode).Children do
      Result := Result + GetSubtreeText(Child);
  end;
end;

function SvgBlendModeToBlenderClass(ABlendMode: TSvgBlendMode): TGraphics32BlenderClass;
const
  cBlendModeMap: array[TSvgBlendMode] of string = (
    '',
    cBlendMultiply,
    cBlendScreen,
    cBlendOverlay,
    cBlendDarken,
    cBlendLighten,
    cBlendColorDodge,
    cBlendColorBurn,
    cBlendHardLight,
    cBlendSoftLight,
    cBlendDifference,
    cBlendExclusion,
    cBlendHue,
    cBlendSaturation,
    cBlendColor,
    cBlendLuminosity
  );
begin
  Result := Graphics32BlendService.BlenderByID(cBlendModeMap[ABlendMode]);
  if (Result = nil) then
    Result := TGraphics32BlenderNormal;
end;

function GetEffectiveMixBlendMode(ANode: TSvgNode): TSvgBlendMode;
var
  Node: TSvgNode;
begin
  if ANode = nil then
    Exit(bmNormal);

  Node := ANode;
  while (Node <> nil) do
  begin
    if (Node.MixBlendMode <> bmNormal) then
      Exit(Node.MixBlendMode);

    if (Node is TSvgCustomGroupNode) and (TSvgCustomGroupNode(Node).Isolation = isoIsolate) then
      Break;

    Node := Node.Parent;
  end;
  Result := bmNormal;
end;

procedure ApplyAlphaMask(AMask, ATarget: TCustomBitmap32);
{$if not defined(SVG32_USE_SIMD_MASK_FILTERS)}
var
  SourceP, DestP: PColor32;
  i: Integer;
  AlphaVal: Byte;
{$ifend}
begin
{$if defined(SVG32_USE_SIMD_MASK_FILTERS)}
  ScaleAlphaLine(PColor32(AMask.Bits), PColor32(ATarget.Bits), ATarget.PixelCount);
{$else}
    SourceP := PColor32(AMask.Bits);
    DestP := PColor32(ATarget.Bits);

    for i := 0 to ATarget.PixelCount - 1 do
    begin
      AlphaVal := AlphaComponent(SourceP^);
      if AlphaVal < 255 then
        ScaleAlpha(DestP^, AlphaVal * OneOver255);
      Inc(DestP);
      Inc(SourceP);
    end;
{$ifend}
end;

procedure ApplyLuminanceMask(AMask, ATarget: TCustomBitmap32);
{$if not defined(SVG32_USE_SIMD_MASK_FILTERS)}
var
  SourceP: PColor32Entry;
  DestP: PColor32;
  i: Integer;
  Gray: Byte;
{$ifend}
begin
{$if defined(SVG32_USE_SIMD_MASK_FILTERS)}
  GR32_Filters.ApplyAlphaMask(PColor32(AMask.Bits), PColor32(ATarget.Bits), ATarget.PixelCount);
{$else}
    SourceP := PColor32Entry(AMask.Bits);
    DestP := PColor32(ATarget.Bits);

    for i := 0 to ATarget.PixelCount - 1 do
    begin
      Gray := Intensity(SourceP.ARGB);
      Gray := Round(Gray * SourceP.A * OneOver255);
      if Gray < 255 then
        ScaleAlpha(DestP^, Gray * OneOver255);
      Inc(DestP);
      Inc(SourceP);
    end;
{$ifend}
end;

procedure ApplyOpacity(ATarget: TCustomBitmap32; AOpacity: Single);
{$if not defined(SVG32_USE_SIMD_MASK_FILTERS)}
var
  SourceP, DestP: PColor32;
  i: Integer;
{$ifend}
begin
  if (AOpacity >= 1.0) then
    exit;

{$if defined(SVG32_USE_SIMD_MASK_FILTERS)}
    ScaleAlphaMems(PColor32(ATarget.Bits), ATarget.PixelCount, AOpacity);
{$else}
    SourceP := PColor32(ATarget.Bits);
    for i := 0 to ATarget.PixelCount - 1 do
    begin
      ScaleAlpha(SourceP^, AOpacity);
      Inc(SourceP);
    end;
{$ifend}
end;

function TSvgRenderer.GetEffectiveFontWeight(ANode: TSvgNode): Integer;
var
  ParentWeight: Integer;
begin
  if (ANode = nil) then
    Exit(400);

  case ANode.FontWeight.Kind of
    fwAbsolute:
      Result := Round(ANode.FontWeight.Value);

    fwNormal:
      Result := 400;

    fwBold:
      Result := 700;

    fwBolder:
      begin
        if (ANode.Parent <> nil) then
          ParentWeight := GetEffectiveFontWeight(ANode.Parent)
        else
          ParentWeight := 400;

        if ParentWeight < 400 then
          Result := 400
        else
        if ParentWeight < 600 then
          Result := 700
        else
          Result := 900;
      end;

    fwLighter:
      begin
        if (ANode.Parent <> nil) then
          ParentWeight := GetEffectiveFontWeight(ANode.Parent)
        else
          ParentWeight := 400;

        if ParentWeight > 700 then
          Result := 700
        else
        if ParentWeight >= 600 then
          Result := 400
        else
          Result := 100;
      end;
  else
    Result := 400;
  end;
end;

function TSvgRenderer.GetEffectiveColor(ANode: TSvgNode; AColor: TSvgColor; AThemeColor: TThemeColor): TSvgColor;
var
  ColorNode: TSvgNode;
begin
  if (AColor.IsNone) then
    Exit(AColor);

  if AColor.IsCurrentColor then
  begin
    // Renderer-level CurrentColor override takes precedence if explicitly set
    if FCurrentColor.IsSet then
      Result := FCurrentColor
    else
    if ANode <> nil then
    begin
      // Determine the node context to resolve currentColor from:
      // In CSS/SVG, currentColor on an inherited fill/stroke property resolves
      // against the color property of the element where fill/stroke was declared (e.g. W3C SVG test color-prop-05-t).
      // Walk up the parent hierarchy to find the node where fill/stroke was explicitly specified.
      // If fill/stroke was specified on ANode itself (or inside a cloned <use> subtree), ANode itself is used.
      ColorNode := ANode;
      if (AThemeColor = tcFill) then
      begin
        while (ColorNode <> nil) and not (fpColor in ColorNode.Fill.Specified) do
          ColorNode := ColorNode.Parent;
        if ColorNode = nil then
          ColorNode := ANode;
      end else
      if (AThemeColor = tcStroke) then
      begin
        while (ColorNode <> nil) and not (spColor in ColorNode.Stroke.Specified) do
          ColorNode := ColorNode.Parent;
        if ColorNode = nil then
          ColorNode := ANode;
      end;

      Result := ColorNode.Color;
      if Result.IsCurrentColor then
        Result := TSvgColor.Create(clBlack32);
    end else
      Result := TSvgColor.Create(clBlack32);
  end else
  begin
    case AThemeColor of
      tcStroke:
        if (FThemeStrokeColor.IsSet) then
          Result := FThemeStrokeColor
        else
          Result := AColor;

      tcFill:
        if (FThemeFillColor.IsSet) then
          Result := FThemeFillColor
        else
          Result := AColor;
    end;
  end;
end;

procedure TSvgRenderer.BeginRenderClipPath;
begin
  Inc(FRenderingClipPath);
end;

procedure TSvgRenderer.EndRenderClipPath;
begin
  Dec(FRenderingClipPath);
end;

function TSvgRenderer.GetIsRenderingClipPath: boolean;
begin
  Result := (FRenderingClipPath > 0);
end;

procedure TSvgRenderer.SetThemeFillColor32(AColor: TColor32);
begin
  FThemeFillColor := TSvgColor.Create(AColor);
end;

function TSvgRenderer.GetThemeFillColor32: TColor32;
begin
  Result := FThemeFillColor.Color;
end;

procedure TSvgRenderer.SetThemeStrokeColor32(AColor: TColor32);
begin
  FThemeStrokeColor := TSvgColor.Create(AColor);
end;

procedure TSvgRenderer.SetupResampler(ABitmap: TCustomBitmap32; AQuality: TResamplerQuality);
begin
  case AQuality of
    rqFast:
      ABitmap.ResamplerClassName := TNearestResampler.ClassName;

    rqNormal:
      ABitmap.ResamplerClassName := TLinearResampler.ClassName;

    rqHigh:
      begin
        ABitmap.ResamplerClassName := TKernelResampler.ClassName;
        TKernelResampler(ABitmap.Resampler).KernelClassName := TLinearKernel.ClassName; // Default is TBoxKernel
      end;
  end;

  ABitmap.Resampler.PixelAccessMode := pamTransparentEdge; // Required for proper AA
end;

procedure TSvgRenderer.Transform(Dst, Src: TCustomBitmap32; Transformation: TTransformation; const DstClip: TRect; Reverse: boolean;
  AResampler: TCustomResampler);
var
  DstRect: TRect;
begin
  if (not GR32.IntersectRect(DstRect, DstClip, Dst.ClipRect)) then
    Exit;

  if (FTransformer = nil) then
    FTransformer := TTransformer.Create(nil, nil);

  if (FRasterizer = nil) then
  begin
{$if defined(USE_PPL)}
    FRasterizer := TMultithreadedRegularRasterizer.Create;
{$else}
    FRasterizer := DefaultRasterizerClass.Create;
{$ifend}
    FRasterizer.Sampler := FTransformer;
  end;

  TTransformer(FTransformer).Sampler := AResampler;
  TTransformer(FTransformer).Transformation := Transformation;
  TTransformer(FTransformer).ReverseTransform := Reverse;
  try

    AResampler.Bitmap := Src;
    try

      FRasterizer.Rasterize(Dst, DstRect, Src);

    finally
      AResampler.Bitmap := nil;
    end;

  finally
    TTransformer(FTransformer).Sampler := nil;
    TTransformer(FTransformer).Transformation := nil;
    TTransformer(FTransformer).ReverseTransform := Reverse;
  end;

  Dst.Changed(DstRect);
end;

function TSvgRenderer.GetResampler(Quality: TResamplerQuality): TCustomResampler;
begin
  Result := FResamplers[Quality];

  if (Result = nil) then
  begin
    case Quality of
      rqFast:
        Result := TNearestResampler.Create;

      rqNormal:
        Result := TLinearResampler.Create;

      rqHigh:
        begin
          Result := TKernelResampler.Create;
          TKernelResampler(Result).KernelClassName := TLinearKernel.ClassName; // Default is TBoxKernel
        end;
    end;

    Result.PixelAccessMode := pamTransparentEdge; // Required for proper AA
    FResamplers[Quality] := Result;
  end;
end;

function TSvgRenderer.GetThemeStrokeColor32: TColor32;
begin
  Result := FThemeStrokeColor.Color;
end;

procedure TSvgRenderer.SetBitmapMaxOversize(const Value: integer);
begin
  FBitmapPool.BitmapMaxOversize := Value;
end;

procedure TSvgRenderer.SetBitmapPoolMaxSize(const Value: integer);
begin
  FBitmapPool.MaxSize := Value;
end;

procedure TSvgRenderer.SetCurrentColor32(AColor: TColor32);
begin
  FCurrentColor := TSvgColor.Create(AColor);
end;

function TSvgRenderer.GetBitmapMaxOversize: integer;
begin
  Result := FBitmapPool.BitmapMaxOversize;
end;

function TSvgRenderer.GetBitmapPoolMaxSize: integer;
begin
  Result := FBitmapPool.MaxSize;
end;

function TSvgRenderer.GetCurrentColor32: TColor32;
begin
  Result := FCurrentColor.Color;
end;

function TSvgRenderer.CanCullNode(ATarget: TCustomBitmap32; ANode: TSvgNode): boolean;
var
  VisualBounds: TFloatRect;
  WorldBounds: TFloatRect;
  HasMarkers, HasFill: boolean;
  WorldStrokeWidth: Single;
const
  MinStrokeWidthSqr: Single = 0.1 * 0.1;
begin
{$if defined(SVG32_FRUSTUM_CULLING)}
  (*
  ** Test for early frustum culling
  *)

  if (ATarget = nil) or (ANode = nil) then
    Exit(True);

  // Never cull clip path definitions or the active filter source graphic
  if (IsRenderingClipPath) or (ANode = FFilteredNode) or (not ANode.CanCull) then
    Exit(False);

  VisualBounds := ANode.GetVisualBoundingBox(FViewportRect);

  // If bounds are empty (or degenerate), there is nothing to draw.
  if (VisualBounds.IsEmpty) then
    Exit(True);

  FTransformation.Push;
  try
    // Combine parent world transformation with node local transformation
    if not IsIdentityMatrix(ANode.Transform) then
      ApplyMatrix(ANode.Transform);

    // Cull invisible hairline strokes on leaf path/shape nodes only;
    // container nodes (e.g. <g>) may have descendants that override fill/stroke/markers,
    // and non-path nodes (e.g. <image>) do not paint with fill/stroke.
    if (ANode is TSvgPathNode) then
    begin
      HasMarkers := (ANode.ResolvedMarkerStart <> nil) or (ANode.ResolvedMarkerMid <> nil) or (ANode.ResolvedMarkerEnd <> nil);
      HasFill := ResolveFillPaint(ANode, ANode.Fill.Opacity);

      if (not HasMarkers) and (not HasFill) then
      begin
        WorldStrokeWidth := ANode.GetSizePx(ANode.Stroke.Width, FViewportRect);
        if (ANode.VectorEffect = veNonScalingStroke) then
          WorldStrokeWidth := WorldStrokeWidth * WorldStrokeWidth
        else
          WorldStrokeWidth := (WorldStrokeWidth * WorldStrokeWidth) * TFloatMatrixHelper(FTransformation.Matrix).GetScaleSqr;
        if (WorldStrokeWidth < MinStrokeWidthSqr) then
          Exit(True);
      end;
    end;

    // Transform local visual bounds into target screen space
    WorldBounds := FTransformation.GetTransformedBounds(VisualBounds);
  finally
    FTransformation.Pop;
  end;

  // Test if completely outside visible target
  Result := not GR32.IntersectRect(WorldBounds, WorldBounds, FloatRect(ATarget.ClipRect));

  // Level-of-detail culling for microscopic sub-pixel elements
  Result := Result or ((WorldBounds.Width < 0.2) and (WorldBounds.Height < 0.2));
{$else}
  Result := False;
{$ifend}
end;

function TSvgRenderer.CanRasterizeText(ABitmap: TCustomBitmap32): boolean;
begin
  Result := FCanRasterizeText and
    Supports(ABitmap.Backend, IFontSupport) and
    Supports(ABitmap.Backend, ITextToPathSupport2) and
    Supports(ABitmap.Backend, ITextShapingSupport);
end;

procedure TSvgRenderer.ClearThemeColors;
begin
  FThemeFillColor := TSvgColor.Unset;
  FThemeStrokeColor := TSvgColor.Unset;
  FCurrentColor := TSvgColor.Unset;
end;

{ TSvgPatternPolygonFiller }

procedure TSvgPatternPolygonFiller.BeginRendering;
begin
  inherited;

  // Pre-fetch optimized integer wrapping procedures for pattern bitmap pixel dimensions.
  // Uses WrapPow2 (bitwise AND) if tile dimension is a power-of-two or assembly Wrap otherwise.
  FWrapProcX := GetOptimalWrap(FPatternBmp.Width - 1);
  FWrapProcY := GetOptimalWrap(FPatternBmp.Height - 1);
end;

constructor TSvgPatternPolygonFiller.Create(APatternBmp: TBitmap32);
begin
  inherited Create;
  FPatternBmp := APatternBmp;
  Pattern := FPatternBmp;
  FAffineTransform := False;
  FInvMatrix := IdentityMatrix;
  FTileX := 0;
  FTileY := 0;
  FTileWidth := 1;
  FTileHeight := 1;
  FScaleBmpX := 1;
  FScaleBmpY := 1;
end;

destructor TSvgPatternPolygonFiller.Destroy;
begin
  FPatternBmp.Free;
  inherited Destroy;
end;

function TSvgPatternPolygonFiller.GetFillLine: TFillLineEvent;
begin
  if FAffineTransform then
  begin
    // Fast path: If the inverse matrix is axis-aligned (no rotation/skew),
    // use FillLineAxisAligned which precomputes Y row coordinates once per scanline
    // and uses 16.16 TFixed integer stepping along X.
    // My test shows that the gain from this optimization is... (drumroll) Zero!
    if (Abs(FInvMatrix[0, 1]) < 1e-5) and (Abs(FInvMatrix[1, 0]) < 1e-5) then
      Result := FillLineAxisAligned
    else
      Result := FillLineTransformed;
  end else
    Result := inherited GetFillLine;
end;

procedure TSvgPatternPolygonFiller.FillLineAxisAligned(Dst: PColor32; DstX, DstY, Length: Integer;
  AlphaValues: PColor32; CombineMode: TCombineMode);
{$POINTERMATH ON}
var
  X: Integer;
  PtY, V, Vpx: Single;
  Iy, Y1, Y2: Integer;
  Wy, Wx: Cardinal;
  X1, X2: Integer;
  BitmapWidth, BitmapHeight: Integer;
  SrcColor: TColor32;
  BlendMem: TBlendMem;
  BlendMemEx: TBlendMemEx;
  MasterAlpha: Integer;
  Row1, Row2: array[0..1] of TColor32;
  Row1Base, Row2Base: PColor32;
  // 16.16 Fixed-Point stepping variables for X
  CurrX_Fixed, StepX_Fixed: TFixed;
  Width_Fixed: TFixed;
  IsPow2Width: Boolean;
  MaskWidth: Integer;
  Ix: Integer;
  U0, Upx0: Single;
begin
  if (FPatternBmp = nil) or (FPatternBmp.Width <= 0) or (FPatternBmp.Height <= 0) or
     (FTileWidth <= 0) or (FTileHeight <= 0) then
    Exit;

  BitmapWidth := FPatternBmp.Width;
  BitmapHeight := FPatternBmp.Height;

  // 1. Precalculate Y row parameters once for the entire scanline (Dy = 0)
  PtY := DstX * FInvMatrix[0, 1] + DstY * FInvMatrix[1, 1] + FInvMatrix[2, 1];
  V := GR32_LowLevel.Wrap(PtY - FTileY, FTileHeight);
  Vpx := V * FScaleBmpY - 0.5;

  Iy := Floor(Vpx);
  Wy := Clamp(Round((Vpx - Iy) * 256.0), 0, 256);

  Y1 := FWrapProcY(Iy, BitmapHeight - 1);
  Y2 := FWrapProcY(Iy + 1, BitmapHeight - 1);

  Row1Base := @FPatternBmp.Bits[Y1 * BitmapWidth];
  Row2Base := @FPatternBmp.Bits[Y2 * BitmapWidth];

  BlendMem := BLEND_MEM[CombineMode]^;
  BlendMemEx := BLEND_MEM_EX[CombineMode]^;
  MasterAlpha := FPatternBmp.MasterAlpha;

  // 2. Set up 16.16 fixed-point horizontal stepping
  StepX_Fixed := Fixed(FInvMatrix[0, 0] * FScaleBmpX);
  Width_Fixed := BitmapWidth shl 16;
  IsPow2Width := IsPowerOf2(BitmapWidth);
  MaskWidth := BitmapWidth - 1;

  // Initial user-to-bitmap continuous coordinate for DstX
  U0 := GR32_LowLevel.Wrap(DstX * FInvMatrix[0, 0] + DstY * FInvMatrix[1, 0] + FInvMatrix[2, 0] - FTileX, FTileWidth);
  Upx0 := U0 * FScaleBmpX - 0.5;
  CurrX_Fixed := Fixed(Upx0);

  // 3. Fast scanline loop using 16.16 TFixed stepping
  for X := 0 to Length - 1 do
  begin
    // Wrap continuous 16.16 coordinate into [0..Width_Fixed)
    if IsPow2Width then
    begin
      // Power-of-two bitmask wrapping
      Ix := (CurrX_Fixed shr 16) and MaskWidth;
      X1 := Ix;
      X2 := (Ix + 1) and MaskWidth;
    end else
    begin
      // General wrapping for non-power-of-two dimensions
      while (CurrX_Fixed < 0) do
        Inc(CurrX_Fixed, Width_Fixed);
      while (CurrX_Fixed >= Width_Fixed) do
        Dec(CurrX_Fixed, Width_Fixed);

      Ix := CurrX_Fixed shr 16;
      X1 := Ix;
      X2 := Ix + 1;
      if (X2 >= BitmapWidth) then
        X2 := 0;
    end;

    // Sub-pixel 8-bit weight from fractional 16-bit bits: [0..256]
    Wx := (Cardinal(CurrX_Fixed) and $FF00) shr 8;

    // AlphaInterpolator parameter convention: index 0 = X2, index 1 = X1
    Row1[1] := Row1Base[X1];
    Row1[0] := Row1Base[X2];

    Row2[1] := Row2Base[X1];
    Row2[0] := Row2Base[X2];

    // Performs bilinear interpolation using optimized SIMD/Pascal AlphaInterpolator
    SrcColor := AlphaInterpolator(Wx, Wy, @Row2[0], @Row1[0]);

    if (MasterAlpha < 255) then
      ScaleAlpha(SrcColor, MasterAlpha * OneOver255);

    if (AlphaValues <> nil) then
    begin
      BlendMemEx(SrcColor, Dst^, AlphaValues^);
      Inc(AlphaValues);
    end else
    if (FPatternBmp.DrawMode = dmBlend) then
      BlendMem(SrcColor, Dst^)
    else
      Dst^ := SrcColor;

    Inc(Dst);
    Inc(CurrX_Fixed, StepX_Fixed);
  end;
end;

procedure TSvgPatternPolygonFiller.FillLineTransformed(Dst: PColor32; DstX, DstY, Length: Integer;
  AlphaValues: PColor32; CombineMode: TCombineMode);
var
  X: Integer;
  PtX, PtY: Single;
  Dx, Dy: Single;
  U, V, Upx, Vpx: Single;
  Ix, Iy: Integer;
  Wx, Wy: Cardinal;
  X1, X2, Y1, Y2: Integer;
  BitmapWidth, BitmapHeight: Integer;
  SrcColor: TColor32;
  BlendMem: TBlendMem;
  BlendMemEx: TBlendMemEx;
  MasterAlpha: Integer;
  Row1, Row2: array[0..1] of TColor32;
begin
  if (FPatternBmp = nil) or (FPatternBmp.Width <= 0) or (FPatternBmp.Height <= 0) or
     (FTileWidth <= 0) or (FTileHeight <= 0) then
    Exit;

  BitmapWidth := FPatternBmp.Width;
  BitmapHeight := FPatternBmp.Height;

  // Calculates starting point in pattern coordinate space for target pixel (DstX, DstY)
  PtX := DstX * FInvMatrix[0, 0] + DstY * FInvMatrix[1, 0] + FInvMatrix[2, 0];
  PtY := DstX * FInvMatrix[0, 1] + DstY * FInvMatrix[1, 1] + FInvMatrix[2, 1];

  // Incremental step per X pixel advancement along the scanline
  Dx := FInvMatrix[0, 0];
  Dy := FInvMatrix[0, 1];

  BlendMem := BLEND_MEM[CombineMode]^;
  BlendMemEx := BLEND_MEM_EX[CombineMode]^;
  MasterAlpha := FPatternBmp.MasterAlpha;

  for X := 0 to Length - 1 do
  begin
    // Use Wrap to constrain continuous float pattern coordinates into tile
    // bounds [0..FTileWidth) and [0..FTileHeight)
    U := GR32_LowLevel.Wrap(PtX - FTileX, FTileWidth);
    V := GR32_LowLevel.Wrap(PtY - FTileY, FTileHeight);

    // Maps tile coordinate (U, V) to continuous bitmap pixel space
    Upx := U * FScaleBmpX - Single(0.5); // We have to cast to Single or Delphi will do a Double->Single conversion (D13,x64)
    Vpx := V * FScaleBmpY - Single(0.5);

    Ix := FastFloor(Upx);
    Iy := FastFloor(Vpx);

    Wx := Clamp(FastRound((Upx - Ix) * Single(256.0)), 0, 256); // FastRound is about 6x faster than Round here (D13,x64)
    Wy := Clamp(FastRound((Vpx - Iy) * Single(256.0)), 0, 256);

    // Tile modulo wrapping across 4 neighbor pixels for continuous bilinear sampling
    X1 := FWrapProcX(Ix, BitmapWidth - 1);
    X2 := FWrapProcX(Ix + 1, BitmapWidth - 1);

    Y1 := FWrapProcY(Iy, BitmapHeight - 1);
    Y2 := FWrapProcY(Iy + 1, BitmapHeight - 1);

    // The funky array ordering matches AlphaInterpolator parameter convention (X2 at
    // index 0, X1 at index 1) and is due to the way AlphaInterpolator is implemented
    // and what its normal purpose is; It's used internally by the resamplers and
    // this is the setup they use.
    Row1[1] := FPatternBmp.Bits[X1 + Y1 * BitmapWidth];
    Row1[0] := FPatternBmp.Bits[X2 + Y1 * BitmapWidth];

    Row2[1] := FPatternBmp.Bits[X1 + Y2 * BitmapWidth];
    Row2[0] := FPatternBmp.Bits[X2 + Y2 * BitmapWidth];

    // Performs 2D bilinear interpolation across 4 neighbor pixels
    SrcColor := AlphaInterpolator(Wx, Wy, @Row2[0], @Row1[0]);

    if (MasterAlpha < 255) then
      ScaleAlpha(SrcColor, MasterAlpha * OneOver255);

    if (AlphaValues <> nil) then
    begin
      BlendMemEx(SrcColor, Dst^, AlphaValues^);
      Inc(AlphaValues);
    end else
    if (FPatternBmp.DrawMode = dmBlend) then
      BlendMem(SrcColor, Dst^)
    else
      Dst^ := SrcColor;

    Inc(Dst);
    PtX := PtX + Dx;
    PtY := PtY + Dy;
  end;
end;

{ TMapPool<T> }

constructor TMapPool<T, TElement>.Create(AMaxSize: Int64);
begin
  inherited Create;
  FPool := TPool.Create;
  FMaxSize := AMaxSize;
end;

destructor TMapPool<T, TElement>.Destroy;
begin
  Clear;
  FPool.Free;
  inherited Destroy;
end;

function TMapPool<T, TElement>.GetMapBufferSize(Map: T): Int64;
begin
  Result := Map.ByteCount;
end;

function TMapPool<T, TElement>.Acquire(AWidth, AHeight: Integer; AClear: Boolean): T;
var
  LowIdx, HighIdx, MidIdx, CandidateIdx: Integer;
  TargetSize, CandidateSize, TestSize: Int64;
  Candidate: T;
  i: integer;
begin
  // Binary search the pool for candidate surface with existing buffer size (in
  // bytes) sufficient for requested bounds, in order to avoid costly buffer
  // reallocations.
  Candidate := nil;
  CandidateSize := 0;
  CandidateIdx := -1;
  TargetSize := Int64(AWidth) * Int64(AHeight) * SizeOf(TElement);
  LowIdx := 0;
  HighIdx := FPool.Count - 1;
  while (LowIdx <= HighIdx) do
  begin
    MidIdx := (LowIdx + HighIdx) div 2;
    TestSize := FPool.List[MidIdx].Size;
    if (TestSize >= TargetSize) then
    begin
      CandidateIdx := MidIdx;
      Candidate := FPool.List[CandidateIdx].Element;
      CandidateSize := TestSize;

      if (CandidateSize = TargetSize) then
        break;
      HighIdx := MidIdx - 1;
    end else
      LowIdx := MidIdx + 1;
  end;

  // If the candidate is oversize and would cause a reallocation
  // once resized below, we might as well keep it in the pool and
  // instead create a new item
  if (Candidate <> nil) then
  begin
    if (CandidateSize > TargetSize) and CandidateWouldReallocate(Candidate, TargetSize) then
       Candidate := nil;
  end;

  if (Candidate = nil) then
  begin
    // Instantiate a new map if no candidate with sufficient buffer dimensions
    // exists in pool
    Result := CreateNewMap;
    try

      while True do
      begin
        try

          Result.SetSize(AWidth, AHeight, AClear);
          break;

        except
          on E: EOutOfMemory do
          begin
            // Try to recover from out-of-memory by freeing items from the pool.
            // Note that this might fail, even though there is available memory,
            // due to memory fragmentation.
            // We don't worry about performance here. We just try to survive.
{$if (not defined(FPC)) and (CompilerVersion >= 36.0)}
            if (FPool.IsEmpty) then
{$else}
            if (FPool.Count = 0) then
{$ifend}
              raise;
            // Delete the last (i.e. largest) item
            PurgeFromPool(FPool.Count-1);
            // And delete a few items from the start (i.e. the smallest)
            i := 16;
{$if (not defined(FPC)) and (CompilerVersion >= 36.0)}
            while (not FPool.IsEmpty) and (i > 0) do
{$else}
            while (FPool.Count > 0) and (i > 0) do
{$ifend}
            begin
              PurgeFromPool(0);
              Dec(i);
            end;
          end;
        end;
      end;

    except
      // SetSize might bomb on out-of-memory or too large bitmap
      Result.Free;
      raise;
    end;
  end else
  begin
    Result := Candidate;
    FPool.Delete(CandidateIdx);
    Dec(FPoolSize, CandidateSize);

    // Set dimensions. If we're lucky then this doesn't cause a reallocation
    Result.SetSize(AWidth, AHeight, AClear);
{$ifdef DEBUG}
    Result.EndLockUpdate; // For debug: Signal that bitmap is out of pool
{$endif DEBUG}
  end;

  PrepareMap(Result);
end;

function TMapPool<T, TElement>.CandidateWouldReallocate(Candidate: T; TargetSize: Int64): boolean;
begin
  Result := False;
end;

procedure TMapPool<T, TElement>.Clear;
var
  i: integer;
begin
  for i := 0 to FPool.Count-1 do
    FPool.List[i].Element.Free;
  FPool.Clear;
  FPoolSize := 0;
end;

function TMapPool<T, TElement>.GetCount: Integer;
begin
  Result := FPool.Count;
end;

procedure TMapPool<T, TElement>.Sweep;
var
  i: Integer;
begin
  Inc(FGeneration);
  if (FMaxAge = 0) then
    Exit;

  // Sweep entries that have not been reused within the last FMaxAge frames.
  // Preserves both large and small active surfaces while reclaiming stale
  // buffers left over from previous zoom/pan states.
  for i := FPool.Count - 1 downto 0 do
    if (FGeneration - FPool.List[i].Generation) > FMaxAge then
      PurgeFromPool(i);
end;

procedure TMapPool<T, TElement>.PrepareMap(Map: T);
begin
end;

procedure TMapPool<T, TElement>.PurgeFromPool(Index: integer);
begin
  FPool.List[Index].Element.Free;
  Dec(FPoolSize, FPool.List[Index].Size);
  FPool.Delete(Index);
end;

procedure TMapPool<T, TElement>.Release(Map: T);
{$if defined(SVG32_CACHE_BITMAPS)}
var
  LowIdx, HighIdx, Index: Integer;
  TargetByteCount, TestByteCount: Int64;
  i, OldestIdx: Integer;
  OldestTimestamp: UInt64;
  PoolEntry: TPoolEntry;
{$ifend}
begin
  if (Map = nil) then
    exit;

{$if defined(SVG32_CACHE_BITMAPS)}

  TargetByteCount := GetMapBufferSize(Map);

  // Is there room in the pool?
  if (FMaxSize > 0) and (FPoolSize + TargetByteCount > FMaxSize) then
  begin
    // Map is simply too big to ever fit in the pool
    if (TargetByteCount > FMaxSize) then
    begin
      Map.Free;
      exit;
    end;

    // Evict least-recently-used entries (lowest Timestamp) until there is room,
    // preserving active surfaces of all sizes rather than biasing by size.
    while (FPool.Count > 0) and (FPoolSize + TargetByteCount > FMaxSize) do
    begin
      OldestIdx := 0;
      OldestTimestamp := FPool.List[0].Timestamp;
      for i := 1 to FPool.Count - 1 do
        if (FPool.List[i].Timestamp < OldestTimestamp) then
        begin
          OldestTimestamp := FPool.List[i].Timestamp;
          OldestIdx := i;
        end;
      PurgeFromPool(OldestIdx);
    end;
  end;

  // Insert ordered by buffer size
  LowIdx := 0;
  HighIdx := FPool.Count - 1;
  while (LowIdx <= HighIdx) do
  begin
    Index := (LowIdx + HighIdx) div 2;
    TestByteCount := FPool.List[Index].Size;
    if (TargetByteCount < TestByteCount) then
      HighIdx := Index - 1
    else
      LowIdx := Index + 1;
  end;

  Inc(FClock); // Tick, tock

  PoolEntry.Element := Map;
  PoolEntry.Size := TargetByteCount;
  PoolEntry.Generation := FGeneration;
  PoolEntry.Timestamp := FClock;
  FPool.Insert(LowIdx, PoolEntry);

{$ifdef DEBUG}
  Map.BeginLockUpdate; // For debug: Signal that bitmap is in pool
{$endif DEBUG}
  Inc(FPoolSize, TargetByteCount);

{$else}
  Map.Free;
{$ifend}
end;

{ TSvgBitmapPool }

function TSvgBitmapPool.CandidateWouldReallocate(Candidate: TCustomBitmap32; TargetSize: Int64): boolean;
begin
  if (TMemoryBackend(Candidate.Backend).MaxOversize <> 0) then
  begin
    Result := (GetMapBufferSize(Candidate) - TargetSize > TMemoryBackend(Candidate.Backend).MaxOversize);
  end else
    Result := False;
end;

function TSvgBitmapPool.CreateNewMap: TCustomBitmap32;
begin
  Result := TBitmap32.Create(TMemoryBackend);
  TMemoryBackend(Result.Backend).MaxOversize := BitmapMaxOversize;
  // Prevent update notification overhead; Nobody's listening
  Result.BeginLockUpdate;
end;

function TSvgBitmapPool.GetMapBufferSize(Map: TCustomBitmap32): Int64;
begin
  Result := TMemoryBackend(Map.Backend).Size;
end;

procedure TSvgBitmapPool.PrepareMap(Map: TCustomBitmap32);
begin
  Map.MasterAlpha := 255;
  Map.DrawMode := dmBlend;
  Map.CombineMode := cmMerge;
  Map.ResetClipRect;
end;


procedure TSvgBitmapPool.Release(Map: TCustomBitmap32);
begin
  if (Map <> nil) then
  begin
    if not(Map.Backend is TMemoryBackend) then
    begin
      // Not one of ours; Kill it!
      Map.Free;
      exit;
    end;

    Map.OnPixelCombine := nil;
  end else
    exit;

  inherited;
end;

{ TSvgRenderer }

constructor TSvgRenderer.Create;
begin
  inherited Create;
  FTransformation := TAffineTransformation.Create;
  FViewportRect := FloatRect(0, 0, 0, 0);
  FDocumentRoot := nil;
  FBitmapPool := TSvgBitmapPool.Create;
  FBitmapPool.BitmapMaxOversize := cBitmapMaxOversize;
  FBitmapPool.MaxSize := cBitmapPoolMaxSize;
  FBitmapPool.MaxAge := cBitmapPoolMaxAge;
  FProcessingMode := pmSecureStatic;
  FThemeFillColor := TSvgColor.Unset;
  FThemeStrokeColor := TSvgColor.Unset;
  FCurrentColor := TSvgColor.Unset;
  FMaxFilterDimension := cMaxFilterDimension;
  FCanRasterizeText := True; // Assume we can - until we know better
end;

destructor TSvgRenderer.Destroy;
begin
  FTransformation.Free;
  FBitmapPool.Free;
  FPolyRenderer.Free;
  FResamplers[rqFast].Free;
  FResamplers[rqNormal].Free;
  FResamplers[rqHigh].Free;
  FRasterizer.Free;
  FTransformer.Free;
  inherited Destroy;
end;

function TSvgRenderer.GetTransformation: TAffineTransformation;
begin
  Result := FTransformation;
end;

function TSvgRenderer.GetOffscreenBitmap(AWidth, AHeight: Integer; AClear: Boolean): TCustomBitmap32;
begin
  Result := FBitmapPool.Acquire(AWidth, AHeight, AClear);
end;

procedure TSvgRenderer.ReleaseOffscreenBitmap(var ABitmap: TCustomBitmap32);
begin
  FBitmapPool.Release(ABitmap);
  ABitmap := nil;
end;

procedure TSvgRenderer.ApplyMatrix(const AMatrix: TFloatMatrix);
begin
  FTransformation.Clear(Mult(FTransformation.Matrix, AMatrix));
end;

procedure TSvgRenderer.StretchOffscreenSurface(ATarget, ASource: TCustomBitmap32; ABlendMode: TSvgBlendMode; ADestRect: TRect);
var
  BlenderClass: TGraphics32BlenderClass;
  Blender: TCustomGraphics32Blender;
  Combiner: TPixelCombineEvent;
begin
  if (ASource = nil) or (ATarget = nil) then
    Exit;

{$if defined(SVG32_ROI_DEBUGDRAW)}
  if (ATarget <> nil) then
  begin
    var DebugRect := ADestRect;
    var DebugColor := Random($7F) or (Random($7F) shl 8) or (Random($7F) shl 16);
    ATarget.FrameRectTS(DebugRect, $7F000000 or DebugColor);
    GR32.InflateRect(DebugRect, 1, 1);
    DebugColor := (DebugColor shl 1);
    ATarget.FillRectTS(DebugRect, $3F000000 or DebugColor);
  end;
{$ifend}

  if (ABlendMode <> bmNormal) then
  begin
    BlenderClass := SvgBlendModeToBlenderClass(ABlendMode);

    if (BlenderClass <> nil) and (BlenderClass <> TGraphics32BlenderNormal) then
    begin
      Blender := BlenderClass.Create;
      try
        Blender.GetPixelCombiner(Combiner);

        if Assigned(Combiner) then
        begin
          StretchTransfer(ATarget, ADestRect, ATarget.ClipRect,
            ASource, ASource.BoundsRect,
            Resampler[rqNormal], dmCustom, Combiner);
          exit;
        end;
      finally
        Blender.Free;
      end;
    end;
  end;

  StretchTransfer(ATarget, ADestRect, ATarget.ClipRect,
    ASource, ASource.BoundsRect,
    Resampler[rqNormal], dmBlend);
end;

procedure TSvgRenderer.BlendOffscreenSurface(ATarget, ASource: TCustomBitmap32; ABlendMode: TSvgBlendMode; AX: Integer; AY: Integer);
var
  BlenderClass: TGraphics32BlenderClass;
  Blender: TCustomGraphics32Blender;
  Combiner: TPixelCombineEvent;
begin
  if (ASource = nil) or (ATarget = nil) then
    Exit;

{$if defined(SVG32_ROI_DEBUGDRAW)}
  if (ATarget <> nil) then
  begin
    var DebugRect := ASource.BoundsRect;
    GR32.OffsetRect(DebugRect, AX, AY);
    var DebugColor := Random($7F) or (Random($7F) shl 8) or (Random($7F) shl 16);
    ATarget.FrameRectTS(DebugRect, $7F000000 or DebugColor);
    GR32.InflateRect(DebugRect, 1, 1);
    DebugColor := (DebugColor shl 1);
    ATarget.FillRectTS(DebugRect, $3F000000 or DebugColor);
  end;
{$ifend}

  if (ABlendMode <> bmNormal) then
  begin
    BlenderClass := SvgBlendModeToBlenderClass(ABlendMode);

    if (BlenderClass <> nil) and (BlenderClass <> TGraphics32BlenderNormal) then
    begin
      Blender := BlenderClass.Create;
      try
        Blender.GetPixelCombiner(Combiner);

        if Assigned(Combiner) then
        begin
          ASource.DrawMode := dmCustom;
          ASource.OnPixelCombine := Combiner;

          ASource.DrawTo(ATarget, AX, AY);

          ASource.OnPixelCombine := nil;
          exit;
        end;
      finally
        Blender.Free;
      end;
    end;
  end;

  ASource.DrawMode := dmBlend;
  ASource.CombineMode := cmMerge;
  ASource.DrawTo(ATarget, AX, AY);
end;

procedure TSvgRenderer.BlendOffscreenSurface(ATarget, ASource: TCustomBitmap32; ABlendMode: TSvgBlendMode);
begin
  BlendOffscreenSurface(ATarget, ASource, ABlendMode, 0, 0);
end;

function TSvgRenderer.NeedsOffscreenSurface(ANode: TSvgNode; out ABlendMode: TSvgBlendMode): Boolean;
begin
  ABlendMode := bmNormal;
  // Per W3C SVG 1.1 §15.2, bypass offscreen surface creation for the node being
  // filtered when generating SourceGraphic (RenderFilter applies clip/mask/opacity
  // after filter execution).
  if (ANode = nil) or (ANode = FFilteredNode) then
    Exit(False);

  if not IsRenderingClipPath then
  begin
    if ANode.InheritsBlendMode then
      ABlendMode := GetEffectiveMixBlendMode(ANode)
    else
      ABlendMode := ANode.MixBlendMode;
  end;

  // Per W3C SVG 1.1 §14.3.5, offscreen opacity/mask/blend/isolation allocation
  // is bypassed inside a <clipPath>, while clip-path references still apply.
  Result := (ANode.HasClipPath) or
    ((not IsRenderingClipPath) and
     ((ANode.Opacity < 1.0) or
      (ANode.ResolvedMask <> nil) or
      (ANode.InheritsBlendMode and (ABlendMode <> bmNormal)) or
      ANode.NeedsOffscreenIsolation(FDocumentRoot)));
end;

procedure TSvgRenderer.CompositeOffscreenSurface(ATarget, AOffscreenBmp: TCustomBitmap32; ANode: TSvgNode;
  const AObjectBounds, AUnclippedWorldBounds: TFloatRect; const ARoi: TRect; ABlendMode: TSvgBlendMode);
begin
  if (ANode.HasClipPath) then
    ApplyClipPath(AOffscreenBmp, ANode, AObjectBounds, ARoi);

  if (not IsRenderingClipPath) and (ANode.ResolvedMask <> nil) then
    ApplyMaskNode(AOffscreenBmp, ANode.ResolvedMask, AObjectBounds, AUnclippedWorldBounds, ARoi);

  // Opacity and mix-blend-mode are bypassed when evaluating <clipPath> geometry.
  if (not IsRenderingClipPath) and (ANode.Opacity < 1.0) then
    ApplyOpacity(AOffscreenBmp, ANode.Opacity);

  if IsRenderingClipPath then
    BlendOffscreenSurface(ATarget, AOffscreenBmp, bmNormal, ARoi.Left, ARoi.Top)
  else
    BlendOffscreenSurface(ATarget, AOffscreenBmp, ABlendMode, ARoi.Left, ARoi.Top);
end;

function TSvgRenderer.GetTransformedPoints(const APoints: TArrayOfArrayOfFloatPoint): TArrayOfArrayOfFloatPoint;
var
  i, j, len: Integer;
begin
  SetLength(Result, Length(APoints));
  for i := 0 to High(APoints) do
  begin
    len := Length(APoints[i]);
    SetLength(Result[i], len);
    for j := 0 to len - 1 do
      Result[i][j] := FTransformation.Transform(APoints[i][j]);
  end;
end;

function TSvgRenderer.GetPathBounds(const APoints: TArrayOfArrayOfFloatPoint): TFloatRect;
var
  i, j: Integer;
  pt: TFloatPoint;
  first: Boolean;
begin
  first := True;
  Result := FloatRect(0, 0, 0, 0);
  for i := 0 to High(APoints) do
  begin
    for j := 0 to High(APoints[i]) do
    begin
      pt := APoints[i][j];
      if first then
      begin
        Result := FloatRect(pt.X, pt.Y, pt.X, pt.Y);
        first := False;
      end else
      begin
        if pt.X < Result.Left then Result.Left := pt.X;
        if pt.X > Result.Right then Result.Right := pt.X;
        if pt.Y < Result.Top then Result.Top := pt.Y;
        if pt.Y > Result.Bottom then Result.Bottom := pt.Y;
      end;
    end;
  end;
end;

procedure TSvgRenderer.RenderPolyPolygon(ATarget: TCustomBitmap32; APaintServer: TSvgPaintServerNode; AOpacity: Single; AColor: TSvgColor;
  const APoints: TArrayOfArrayOfFloatPoint; AFillMode: TPolyFillMode; AUseContextPaint: Boolean;
  const AObjectBounds: PFloatRect);
var
  Bounds: TFloatRect;
  Filler: TCustomPolygonFiller;
  Color: TColor32;
  HasSolidColor: Boolean;
  PaintServerRenderer: TPaintServerRendererClass;
  EffectiveMatrix: TFloatMatrixHelper;
  OffscreenOffset: TFloatPoint;
begin
  HasSolidColor := False;

  (*
  ** Fill using paint server
  *)
  if (APaintServer <> nil) then
  begin
    Filler := nil;

    // Get a paint server renderer...
    PaintServerRenderer := TPaintServerRendererClass(APaintServer.GetRenderClass);
    if (PaintServerRenderer <> nil) then
    begin
      if PaintServerRenderer.TryGetSolidColor(Self, APaintServer, AOpacity, Color) then
      begin
        if (AlphaComponent(Color) = 0) then
          Exit;
        HasSolidColor := True;
      end else
      if AUseContextPaint and FPaintContext.Active then
      begin
        // 1. Compute context element's world bounds adjusted for any nested offscreen ROI shift
        OffscreenOffset := FloatPoint(FPaintContext.ContextOffscreenOffset - FOffscreenOffset);
        Bounds := FPaintContext.TransformedContextBounds;
        GR32.OffsetRect(Bounds, OffscreenOffset.X, OffscreenOffset.Y);

        // 2. Reconstruct the context element's transformation in the active RenderBmp space
        //    (removing marker rotation/translation and adjusting for any offscreen ROI shift)
        EffectiveMatrix.Matrix := FPaintContext.ContextMatrix;
        if (OffscreenOffset.X <> 0.0) or (OffscreenOffset.Y <> 0.0) then
          EffectiveMatrix.Translate(OffscreenOffset.X, OffscreenOffset.Y);

        FTransformation.Push;
        try
          FTransformation.Clear(EffectiveMatrix.Matrix);
          // ...and get a filler from it
          Filler := PaintServerRenderer.CreateFiller(Self, APaintServer, Bounds, AOpacity);
        finally
          FTransformation.Pop;
        end;
      end else
      begin
        // Use caller-supplied objectBoundingBox bounds when provided (e.g. enclosing
        // <text> bbox for <tspan>, or unstroked geometry for strokes); otherwise fall
        // back to the tight bounds of the rendered polygon itself.
        if (AObjectBounds <> nil) then
          Bounds := AObjectBounds^
        else
          Bounds := GetPathBounds(APoints);
        // ...and get a filler from it
        Filler := PaintServerRenderer.CreateFiller(Self, APaintServer, Bounds, AOpacity);
      end;
    end;

    if (Filler <> nil) then
    begin
      try

        if (APoints <> nil) then
        begin
          // Fill target using polygon filler
          if (FPolyRenderer = nil) then
            FPolyRenderer := DefaultPolygonRendererClass.Create(ATarget);

          FPolyRenderer.Bitmap := ATarget;
          FPolyRenderer.Filler := Filler;
          try
            FPolyRenderer.FillMode := AFillMode;

            FPolyRenderer.PolyPolygonFS(APoints);
          finally
            FPolyRenderer.Filler := nil;
          end;
        end else
          // Fill target using filler
          FillBitmap(ATarget, Filler);

      finally
        Filler.Free;
      end;
      exit;
    end;
    // Fall-through to paint solid
  end;

  (*
  ** Fill using solid color
  *)
  if (not HasSolidColor) then
  begin
    if (not AColor.IsVisible) then
      exit;

    Color := AColor.Color;
    if (AOpacity < 1.0) then
      ScaleAlpha(Color, AOpacity);

    if (AlphaComponent(Color) = 0) then
      exit;
  end;

  if (APoints <> nil) then
  begin
    // Fill target using solid polygon filler
    if (FPolyRenderer = nil) then
      FPolyRenderer := DefaultPolygonRendererClass.Create(ATarget);

    FPolyRenderer.Bitmap := ATarget;
    FPolyRenderer.Color := Color;
    FPolyRenderer.FillMode := AFillMode;

    FPolyRenderer.PolyPolygonFS(APoints);
  end else
    // Clear target to color
    ATarget.Clear(Color);
end;

procedure TSvgRenderer.RenderPathNode(ATarget: TCustomBitmap32; APathNode: TSvgPathNode);
var
  TransformedPoints: TArrayOfArrayOfFloatPoint;
  MarkerVertices: TSvgPathNode.TMarkerVertices;
  UserStrokeWidth, StrokeWidth, MaxStrokeExtent: Single;
  MatScale, ScaledOffset, DashScale, TotalLen: Single;
  Points, StrokePoints: TArrayOfArrayOfFloatPoint;
  PolyClosed: TArray<boolean>;
  Closed: boolean;
  ScaledDashArray: TArrayOfFloat;
  i, j: Integer;
  FloatRoi: TFloatRect;
  RoiRect: TRect;
  NeedsOffscreen: Boolean;
  NodeOpacityFactor: Single;
  EffectiveBlendMode: TSvgBlendMode;
  RenderBmp, OffscreenBmp: TCustomBitmap32;
  FillColor, StrokeColor: TSvgColor;
  HasFill, HasStroke, HasMarkers: boolean;
  FillPaintServer, StrokePaintServer: TSvgPaintServerNode;
  PaintOrder: TSvgPaintOrderElement;
  UseContextFillBounds, UseContextStrokeBounds: boolean;
  BoundingBox: TFloatRect;
  StrokeObjectBounds: TFloatRect;
  StrokeBoundsPtr: PFloatRect;
  CachedObjectBoundingBox: TFloatRect;
  HasObjectBoundingBox: boolean;

  function ObjectBoundingBox: TFloatRect;
  begin
    if (not HasObjectBoundingBox) then
    begin
      // Can be expensive, so we evaluate lazily and cache
      CachedObjectBoundingBox := APathNode.GetObjectBoundingBox(FViewportRect);
      HasObjectBoundingBox := True;
    end;
    Result := CachedObjectBoundingBox;
  end;

var
  DashArray: TArrayOfFloat;
begin
  if (APathNode = nil) or (ATarget = nil) then
    Exit;

  (*
  ** 1. Determine what elements we need to process here
  **    We need to calculate the effective colors even if the stroke or fill
  **    has a paint-server, because the paint-server might not be able to
  **    create a filler (e.g. if the fill area is empty) in which case we must
  **    fall back to solid fill/stroke.
  *)
  UserStrokeWidth := APathNode.GetSizePx(APathNode.Stroke.Width, FViewportRect.Width);
  HasStroke := ResolveStrokePaint(APathNode, APathNode.Stroke.Opacity, UserStrokeWidth, StrokeColor, StrokePaintServer, UseContextStrokeBounds);
  HasFill := ResolveFillPaint(APathNode, APathNode.Fill.Opacity, FillColor, FillPaintServer, UseContextFillBounds);
  HasMarkers := (APathNode.ResolvedMarkerStart <> nil) or (APathNode.ResolvedMarkerMid <> nil) or (APathNode.ResolvedMarkerEnd <> nil);

  (*
  ** 2. Generate path and transform into world coordinates
  *)
  if (APathNode.VectorEffect = veNonScalingStroke) then
    MatScale := 1.0
  else
    MatScale := TFloatMatrixHelper(FTransformation.Matrix).GetScale;
  TransformedPoints := APathNode.GetPathData(FViewportRect, FTransformation, PolyClosed);
  if (TransformedPoints = nil) then
    Exit;

  (*
  ** 3. Generate stroke polygons if stroked
  *)
  StrokePoints := nil;
  StrokeWidth := 0; // Silences compile warning
  if (HasStroke) then
  begin
    StrokeWidth := UserStrokeWidth * MatScale;
    ScaledDashArray := nil;
    ScaledOffset := 0;
    if (APathNode.Stroke.DashArray <> nil) then
    begin
      if APathNode.HasPathLength and (APathNode.PathLength > 0) then
      begin
        TotalLen := GetTotalPathLength(TransformedPoints, PolyClosed);
        if TotalLen > 0 then
          DashScale := TotalLen / APathNode.PathLength
        else
          DashScale := MatScale;
      end else
        DashScale := MatScale;

      DashArray := APathNode.Stroke.ResolveDashArray(APathNode.GetFontSizePx, FViewportRect);
      SetLength(ScaledDashArray, Length(DashArray));
      for i := 0 to High(DashArray) do
        ScaledDashArray[i] := DashArray[i] * DashScale;
      ScaledOffset := -APathNode.GetSizePx(APathNode.Stroke.DashOffset, FViewportRect) * DashScale;
    end;

    if (APathNode.Stroke.JoinStyle = sjsArcs) and
       (APathNode.ShapeKind = skPath) and
       (APathNode.PathCommands.Count > 0) then
    begin
      StrokePoints := BuildArcsStrokePolygons(
        APathNode.PathCommands,
        FTransformation,
        TransformedPoints,
        PolyClosed,
        StrokeWidth,
        APathNode.Stroke.EndStyle,
        APathNode.Stroke.MiterLimit,
        ScaledDashArray,
        ScaledOffset);
    end else
    begin
      for i := 0 to High(TransformedPoints) do
      begin
        Closed := (PolyClosed <> nil) and (i <= High(PolyClosed)) and (PolyClosed[i]);

        if (ScaledDashArray <> nil) then
        begin
          Points := BuildDashedLine(TransformedPoints[i], ScaledDashArray, ScaledOffset, Closed);
          for j := 0 to High(Points) do
            StrokePoints := StrokePoints + BuildPolyPolyLine([Points[j]], False, StrokeWidth, SvgJoinStyleMap[APathNode.Stroke.JoinStyle],
              APathNode.Stroke.EndStyle, APathNode.Stroke.MiterLimit);
        end else
          StrokePoints := StrokePoints + BuildPolyPolyLine([TransformedPoints[i]], Closed, StrokeWidth, SvgJoinStyleMap[APathNode.Stroke.JoinStyle],
            APathNode.Stroke.EndStyle, APathNode.Stroke.MiterLimit);
      end;
    end;
  end;

  (*
  ** 4. Calculate ROI bounding box after stroking and collect all output
  **    poly-polygons produced and rendered by the polygon node
  *)
  FloatRoi := PolyPolygonBounds(TransformedPoints);
  if HasStroke then // TODO : Check for (APathNode.Stroke.JoinStyle in [sjsMiter, sjsArcs]) ?
  begin
    MaxStrokeExtent := (StrokeWidth * 0.5) * Max(1.0, APathNode.Stroke.MiterLimit);
    GR32.InflateRect(FloatRoi, MaxStrokeExtent, MaxStrokeExtent);
  end;

  // Intersect FloatRoi with ATarget.ClipRect so offscreen surface allocations remain bounded strictly
  // to the visible target viewport instead of allocating huge buffers when zoomed in.
  if not GR32.IntersectRect(FloatRoi, FloatRoi, FloatRect(ATarget.ClipRect)) then
  begin
    // GR32.IntersectRect returns False for zero-width/zero-height paths (such as horizontal/vertical
    // segments or single-point subpaths with stroke="none"), which can still render markers!
    // See issue #77
    if (not HasMarkers) or
       (FloatRoi.Right < ATarget.ClipRect.Left) or (FloatRoi.Left > ATarget.ClipRect.Right) or
       (FloatRoi.Bottom < ATarget.ClipRect.Top) or (FloatRoi.Top > ATarget.ClipRect.Bottom) then
      exit;
  end;

  RoiRect := MakeRect(FloatRoi, rrOutside);

  (*
  ** 5. Check whether offscreen bitmap compositing is required (opacity, clip-path, mask, blend-mode)
  *)
  if IsRenderingClipPath then
  begin
    // Per W3C SVG 1.1 Specification §14.3.5 ("Clipping paths"):
    // The raw geometry of each child in a 'clipPath' element is used, conceptually
    // forming a 100% opaque binary clipping region. Presentation properties such as
    // 'opacity', 'fill-opacity', 'stroke', 'filter', and 'mask' on children of 'clipPath'
    // are ignored, and shape fill geometry is rendered at 100% alpha (clWhite32) into
    // the clip mask surface to prevent child opacity from dimming clipped content.

    // Per W3C SVG 1.1 Specification §14.3.5 ("Clipping paths"):
    // "The 'fill' and 'stroke' properties on children of a 'clipPath' element are ignored.
    // Shape fill geometry is used as the clipping path, regardless of whether 'fill' is
    // specified or set to 'none'."
    FillColor := TSvgColor.Create(clWhite32);
    HasFill := True;

    if HasFill then
    begin
      // W3C SVG 1.1 §14.3.5:
      // If a child inside <clipPath> has a 'clip-path' property, the child shape
      // is clipped by that referenced clipPath before unioning with other children.
      if (APathNode.HasClipPath) then
      begin
        OffscreenBmp := GetOffscreenBitmap(RoiRect.Width, RoiRect.Height, True);
        try
          TranslatePolyPolygonInplace(TransformedPoints, -RoiRect.Left, -RoiRect.Top);
          RenderPolyPolygon(OffscreenBmp, nil, 1.0, FillColor, TransformedPoints, APathNode.Fill.FillRule);

          HasObjectBoundingBox := False;
          ApplyClipPath(OffscreenBmp, APathNode, ObjectBoundingBox, RoiRect);
          BlendOffscreenSurface(ATarget, OffscreenBmp, bmNormal, RoiRect.Left, RoiRect.Top);
        finally
          ReleaseOffscreenBitmap(OffscreenBmp);
        end;
      end else
        RenderPolyPolygon(ATarget, nil, 1.0, FillColor, TransformedPoints, APathNode.Fill.FillRule);
    end;
    Exit;
  end;

  if (HasMarkers) then
    // Note: Markers are in user space
    MarkerVertices := APathNode.GetMarkerVertices(FViewportRect)
  else
    MarkerVertices := nil;
  HasMarkers := HasMarkers and (MarkerVertices <> nil);

  // Per W3C SVG 1.1 Specification §15.2, when rendering the SourceGraphic input for a filter,
  // the target node's clip-path, mask, opacity, and mix-blend-mode are bypassed up front
  // so the filter primitives operate on unclipped raw graphic content. Those presentation
  // properties are subsequently applied to the filtered result surface in RenderFilter.
  NodeOpacityFactor := 1.0;
  if (APathNode = FFilteredNode) then
  begin
    EffectiveBlendMode := bmNormal;
    NeedsOffscreen := False;
  end else
  begin
    EffectiveBlendMode := GetEffectiveMixBlendMode(APathNode);
    NeedsOffscreen := (EffectiveBlendMode <> bmNormal) or (APathNode.HasClipPath) or
                      (APathNode.ResolvedMask <> nil);
    if (not NeedsOffscreen) and (APathNode.Opacity < 1.0) then
    begin
      // Offscreen isolation for element opacity is only needed when multiple paint layers
      // (fill + stroke, or markers) can overlap each other. For a single paint layer,
      // folding opacity directly into fill/stroke opacity produces the exact same result
      // without allocating, clearing, or blending an offscreen surface.
      if HasMarkers or (HasFill and (StrokePoints <> nil)) then
        NeedsOffscreen := True
      else
        NodeOpacityFactor := APathNode.Opacity;
    end;
  end;

  OffscreenBmp := nil;
  try

    if NeedsOffscreen then
    begin
      // Defer allocation of ROI bitmap until bounds are actually known after stroking
      OffscreenBmp := GetOffscreenBitmap(RoiRect.Width, RoiRect.Height, True);
      RenderBmp := OffscreenBmp;

      // Translate output poly-polygons to ROI coordinate space prior to rendering
      TranslatePolyPolygonInplace(TransformedPoints, -RoiRect.Left, -RoiRect.Top);
      if (StrokePoints <> nil) then
        TranslatePolyPolygonInplace(StrokePoints, -RoiRect.Left, -RoiRect.Top);
    end else
      RenderBmp := ATarget;

    if (HasFill or HasStroke or HasMarkers) then
    begin
      if NeedsOffscreen then
      begin
        FTransformation.Push;
        Inc(FOffscreenOffset.X, RoiRect.Left);
        Inc(FOffscreenOffset.Y, RoiRect.Top);
        FTransformation.Translate(-RoiRect.Left, -RoiRect.Top);
      end;
      try
        // By default, order is Fill, Stroke, Markers. If APathNode.PaintOrder specifies
        // a different sequence (e.g. Stroke before Fill, or Markers between/before),
        // dispatch the rendering of Fill, Stroke, and Markers according to that order.
        HasObjectBoundingBox := False;
        for PaintOrder in APathNode.PaintOrder do
        begin
          case PaintOrder of
            poFill:
              (*
              ** 6. Fill Rendering
              *)
              if (HasFill) then
              begin
                if (FillPaintServer <> nil) then
                begin
                  if UseContextFillBounds then
                    BoundingBox := FPaintContext.ContextBounds
                  else
                    BoundingBox := ObjectBoundingBox;
                  if not FillPaintServer.ShouldApply(BoundingBox) then
                    FillPaintServer := nil;
                end;

                RenderPolyPolygon(RenderBmp, FillPaintServer, APathNode.Fill.Opacity * NodeOpacityFactor, FillColor, TransformedPoints, APathNode.Fill.FillRule, UseContextFillBounds);
              end;

            poStroke:
              (*
              ** 7. Stroke Rendering
              *)
              if (StrokePoints <> nil) then
              begin
                if (StrokePaintServer <> nil) then
                begin
                  if UseContextStrokeBounds then
                    BoundingBox := FPaintContext.ContextBounds
                  else
                    BoundingBox := ObjectBoundingBox;
                  if not StrokePaintServer.ShouldApply(BoundingBox) then
                    StrokePaintServer := nil;
                end;

                // Per W3C SVG 1.1 §7.11 & §13.2, objectBoundingBox paint servers applied
                // to a stroke must use the unstroked shape's geometry bounding box
                // (TransformedPoints), not the stroke-expanded polygon bounds (StrokePoints).
                if (StrokePaintServer <> nil) and (not UseContextStrokeBounds) then
                begin
                  StrokeObjectBounds := GetPathBounds(TransformedPoints);
                  StrokeBoundsPtr := @StrokeObjectBounds;
                end else
                  StrokeBoundsPtr := nil;

                RenderPolyPolygon(RenderBmp, StrokePaintServer, APathNode.Stroke.Opacity * NodeOpacityFactor, StrokeColor, StrokePoints, pfWinding, UseContextStrokeBounds, StrokeBoundsPtr);
              end;

            poMarkers:
              (*
              ** 8. Markers Rendering
              *)
              if (HasMarkers) then
                RenderMarkers(RenderBmp, APathNode, MarkerVertices, UserStrokeWidth);
          end;
        end;

      finally
        if NeedsOffscreen then
        begin
          Dec(FOffscreenOffset.X, RoiRect.Left);
          Dec(FOffscreenOffset.Y, RoiRect.Top);
          FTransformation.Pop;
        end;
      end;
    end;

    (*
    ** 9. Apply Offscreen Compositing (ClipPath, Mask, Opacity, Blend)
    *)
    if NeedsOffscreen then
    begin
      if (APathNode.HasClipPath) or (APathNode.ResolvedMask <> nil) then
        BoundingBox := ObjectBoundingBox
      else
        BoundingBox := Default(TFloatRect);

      CompositeOffscreenSurface(ATarget, OffscreenBmp, APathNode, BoundingBox, FloatRoi, RoiRect, EffectiveBlendMode);
    end;

  finally
    ReleaseOffscreenBitmap(OffscreenBmp);
  end;
end;

procedure TSvgRenderer.ApplyMaskNode(ATarget: TCustomBitmap32; AMaskNode: TSvgMaskNode; const AUserObjectBounds, ATargetBounds: TFloatRect; const ARoiRect: TRect);
var
  MaskBmp: TCustomBitmap32;
begin
  if (AMaskNode = nil) then
    exit;

  // Guard against self-referencing / cyclic mask chains
  if (FRecursionDepth > cMaxRecursions) then
    exit;

  Inc(FRecursionDepth);
  try
    MaskBmp := GetOffscreenBitmap(ATarget.Width, ATarget.Height, False); // RenderMaskNode clears bitmap
    try

      FTransformation.Push;
      try
        FTransformation.Translate(-ARoiRect.Left, -ARoiRect.Top);

        RenderMaskNode(MaskBmp, AMaskNode, AUserObjectBounds, ATargetBounds, ARoiRect);
      finally
        FTransformation.Pop;
      end;

      // If a 'mask' property is specified on the <mask> element itself,
      // apply the referenced mask to this mask's rendered surface.
      if (AMaskNode.ResolvedMask <> nil) and (AMaskNode.ResolvedMask <> AMaskNode) then
        ApplyMaskNode(MaskBmp, AMaskNode.ResolvedMask, AUserObjectBounds, ATargetBounds, ARoiRect);

      if (AMaskNode.MaskType = mtAlpha) then
        ApplyAlphaMask(MaskBmp, ATarget)
      else
        ApplyLuminanceMask(MaskBmp, ATarget);

    finally
      ReleaseOffscreenBitmap(MaskBmp);
    end;
  finally
    Dec(FRecursionDepth);
  end;
end;

procedure TSvgRenderer.AdjustOffscreenOffset(X, Y: integer);
begin
  Inc(FOffscreenOffset.X, X);
  Inc(FOffscreenOffset.Y, Y);
end;

procedure TSvgRenderer.ApplyClipPath(ATarget: TCustomBitmap32; ANode: TSvgNode; const AUserObjectBounds: TFloatRect;
  const ARoiRect: TRect; ATranslate: boolean);
begin
  if (ANode = nil) then
    Exit;

  if (ANode.ResolvedClipPath <> nil) then
    ApplyClipPathNode(ATarget, ANode.ResolvedClipPath, AUserObjectBounds, ARoiRect, ATranslate)
  else
  if (not ANode.ClipPathShape.IsNone) then
    ApplyClipShape(ATarget, ANode, AUserObjectBounds, ARoiRect, ATranslate);
end;

procedure TSvgRenderer.ApplyClipPathNode(ATarget: TCustomBitmap32; AClipNode: TSvgClipPathNode; const AUserObjectBounds: TFloatRect;
  const ARoiRect: TRect; ATranslate: boolean);
var
  MaskBmp: TCustomBitmap32;
begin
  if (AClipNode = nil) then
    exit;

  if (ATranslate) then
    FTransformation.Push;
  try
    if (ATranslate) then
      FTransformation.Translate(-ARoiRect.Left, -ARoiRect.Top);

    MaskBmp := GetOffscreenBitmap(ATarget.Width, ATarget.Height, False); // RenderClipPathNode clears bitmap
    try
      RenderClipPathNode(MaskBmp, AClipNode, AUserObjectBounds, ARoiRect);

      ApplyAlphaMask(MaskBmp, ATarget);

    finally
      ReleaseOffscreenBitmap(MaskBmp);
    end;
  finally
    if (ATranslate) then
      FTransformation.Pop;
  end;
end;

procedure TSvgRenderer.ApplyClipShape(ATarget: TCustomBitmap32; ANode: TSvgNode; const AUserObjectBounds: TFloatRect;
  const ARoiRect: TRect; ATranslate: boolean);
var
  MaskBmp: TCustomBitmap32;
begin
  if (ANode = nil) or (ANode.ClipPathShape.IsNone) then
    Exit;

  if (ATranslate) then
    FTransformation.Push;
  try
    if (ATranslate) then
      FTransformation.Translate(-ARoiRect.Left, -ARoiRect.Top);

    MaskBmp := GetOffscreenBitmap(ATarget.Width, ATarget.Height, False); // RenderClipShape clears bitmap
    try
      RenderClipShape(MaskBmp, ANode, AUserObjectBounds);

      ApplyAlphaMask(MaskBmp, ATarget);
    finally
      ReleaseOffscreenBitmap(MaskBmp);
    end;
  finally
    if (ATranslate) then
      FTransformation.Pop;
  end;
end;

procedure TSvgRenderer.RenderClipShape(AMaskBmp: TCustomBitmap32; ANode: TSvgNode; const AUserObjectBounds: TFloatRect);

  procedure RenderRoundedClipRect(const ARect, ARefBox: TFloatRect; const ABorderRadius: TSvgClipBorderRadius);
  var
    RectW, RectH: Single;
    CornerRx, CornerRy: array[TSvgClipCorner] of Single;
    Corner: TSvgClipCorner;
    Scale, MatScale: Single;
    HasAnyRadius: Boolean;
    Points: TArrayOfFloatPoint;
    PointCount: Integer;
    i: Integer;

    procedure AppendPoint(const AX, AY: Single);
    begin
      if (PointCount >= Length(Points)) then
        SetLength(Points, Max(16, Length(Points) * 2));
      Points[PointCount] := FloatPoint(AX, AY);
      Inc(PointCount);
    end;

    procedure AppendCornerArc(const ACx, ACy, ARx, ARy, AStartAngle, AEndAngle: Single);
    var
      ArcSteps, k: Integer;
      Angle: Single;
      S, C: Single;
    begin
      ArcSteps := Max(2, Integer(CalculateCircleSteps(Max(ARx, ARy) * MatScale) div 4));
      for k := 0 to ArcSteps do
      begin
        Angle := AStartAngle + (AEndAngle - AStartAngle) * (k / ArcSteps);
        GR32_Math.SinCos(Angle, S, C);
        AppendPoint(ACx + ARx * C, ACy + ARy * S);
      end;
    end;

  begin
    RectW := ARect.Right - ARect.Left;
    RectH := ARect.Bottom - ARect.Top;
    if (RectW <= 0.0) or (RectH <= 0.0) then
      Exit;

    HasAnyRadius := False;
    for Corner := Low(TSvgClipCorner) to High(TSvgClipCorner) do
    begin
      if ABorderRadius.HasRadius then
      begin
        CornerRx[Corner] := Max(0.0, ANode.GetSizePx(ABorderRadius.RadiusX[Corner], ARefBox.Width));
        CornerRy[Corner] := Max(0.0, ANode.GetSizePx(ABorderRadius.RadiusY[Corner], ARefBox.Height));
        if (CornerRx[Corner] <= 0.0) or (CornerRy[Corner] <= 0.0) then
        begin
          CornerRx[Corner] := 0.0;
          CornerRy[Corner] := 0.0;
        end else
          HasAnyRadius := True;
      end else
      begin
        CornerRx[Corner] := 0.0;
        CornerRy[Corner] := 0.0;
      end;
    end;

    if not HasAnyRadius then
    begin
      SetLength(Points, 4);
      Points[0] := FTransformation.Transform(FloatPoint(ARect.Left, ARect.Top));
      Points[1] := FTransformation.Transform(FloatPoint(ARect.Right, ARect.Top));
      Points[2] := FTransformation.Transform(FloatPoint(ARect.Right, ARect.Bottom));
      Points[3] := FTransformation.Transform(FloatPoint(ARect.Left, ARect.Bottom));
      RenderPolyPolygon(AMaskBmp, nil, 1.0, TSvgColor.Create(clWhite32), PolyPolygon(Points), pfWinding);
      Exit;
    end;

    // Reduce overlapping corner radii proportionally per CSS Backgrounds & Borders Level 3 §4.5
    Scale := 1.0;
    if (CornerRx[ccTopLeft] + CornerRx[ccTopRight] > RectW) then
      Scale := Min(Scale, RectW / (CornerRx[ccTopLeft] + CornerRx[ccTopRight]));
    if (CornerRx[ccBottomLeft] + CornerRx[ccBottomRight] > RectW) then
      Scale := Min(Scale, RectW / (CornerRx[ccBottomLeft] + CornerRx[ccBottomRight]));
    if (CornerRy[ccTopLeft] + CornerRy[ccBottomLeft] > RectH) then
      Scale := Min(Scale, RectH / (CornerRy[ccTopLeft] + CornerRy[ccBottomLeft]));
    if (CornerRy[ccTopRight] + CornerRy[ccBottomRight] > RectH) then
      Scale := Min(Scale, RectH / (CornerRy[ccTopRight] + CornerRy[ccBottomRight]));

    if (Scale < 1.0) then
      for Corner := Low(TSvgClipCorner) to High(TSvgClipCorner) do
      begin
        CornerRx[Corner] := CornerRx[Corner] * Scale;
        CornerRy[Corner] := CornerRy[Corner] * Scale;
      end;

    MatScale := TFloatMatrixHelper(FTransformation.Matrix).GetScale;
    if (MatScale <= 0.0) then
      MatScale := 1.0;

    PointCount := 0;
    Points := nil;

    // Top-left corner
    if (CornerRx[ccTopLeft] > 0.0) then
      AppendCornerArc(ARect.Left + CornerRx[ccTopLeft], ARect.Top + CornerRy[ccTopLeft],
        CornerRx[ccTopLeft], CornerRy[ccTopLeft], Pi, 1.5 * Pi)
    else
      AppendPoint(ARect.Left, ARect.Top);

    // Top-right corner
    if (CornerRx[ccTopRight] > 0.0) then
      AppendCornerArc(ARect.Right - CornerRx[ccTopRight], ARect.Top + CornerRy[ccTopRight],
        CornerRx[ccTopRight], CornerRy[ccTopRight], 1.5 * Pi, 2.0 * Pi)
    else
      AppendPoint(ARect.Right, ARect.Top);

    // Bottom-right corner
    if (CornerRx[ccBottomRight] > 0.0) then
      AppendCornerArc(ARect.Right - CornerRx[ccBottomRight], ARect.Bottom - CornerRy[ccBottomRight],
        CornerRx[ccBottomRight], CornerRy[ccBottomRight], 0.0, 0.5 * Pi)
    else
      AppendPoint(ARect.Right, ARect.Bottom);

    // Bottom-left corner
    if (CornerRx[ccBottomLeft] > 0.0) then
      AppendCornerArc(ARect.Left + CornerRx[ccBottomLeft], ARect.Bottom - CornerRy[ccBottomLeft],
        CornerRx[ccBottomLeft], CornerRy[ccBottomLeft], 0.5 * Pi, Pi)
    else
      AppendPoint(ARect.Left, ARect.Bottom);

    SetLength(Points, PointCount);
    for i := 0 to PointCount - 1 do
      Points[i] := FTransformation.Transform(Points[i]);

    RenderPolyPolygon(AMaskBmp, nil, 1.0, TSvgColor.Create(clWhite32), PolyPolygon(Points), pfWinding);
  end;

var
  Shape: TSvgClipShape;
  RefBox, ClipRect: TFloatRect;
  Cx, Cy, Radius, Rx, Ry: Single;
  MatScale: Single;
  Steps: Cardinal;
  Points: TArrayOfFloatPoint;
  PolyPoints: TArrayOfArrayOfFloatPoint;
  PolyClosed: TPolyClosedState;
  PathCommands: TSvgPathCommands;
  ObjMat: TFloatMatrixHelper;
  FillMode: TPolyFillMode;
  i: integer;
begin
  if (AMaskBmp = nil) then
    Exit;

  AMaskBmp.Clear(0);

  if (ANode = nil) or (ANode.ClipPathShape.IsNone) then
    Exit;

  Shape := ANode.ClipPathShape;

  // Determine reference box per CSS Masking Level 1 §5.1:
  // For SVG elements without an associated CSS layout box, margin-box, border-box,
  // padding-box, content-box, and the omitted default all compute to fill-box.
  case Shape.GeometryBox of
    cgbStrokeBox:
      RefBox := ANode.GetStrokeBoundingBox(FViewportRect);

    cgbViewBox:
      RefBox := FViewportRect;
  else
    RefBox := AUserObjectBounds;
  end;

  case Shape.Kind of
    cskCircle:
      begin
        // Resolve center position against reference box
        if (Shape.Circle.CenterX.Edge = cpeEnd) then
          Cx := RefBox.Right - ANode.GetSizePx(Shape.Circle.CenterX.Offset, RefBox.Width)
        else
          Cx := RefBox.Left + ANode.GetSizePx(Shape.Circle.CenterX.Offset, RefBox.Width);

        if (Shape.Circle.CenterY.Edge = cpeEnd) then
          Cy := RefBox.Bottom - ANode.GetSizePx(Shape.Circle.CenterY.Offset, RefBox.Height)
        else
          Cy := RefBox.Top + ANode.GetSizePx(Shape.Circle.CenterY.Offset, RefBox.Height);

        // Resolve radius per CSS Shapes Level 1 §2.2
        case Shape.Circle.Radius.Kind of
          crkClosestSide:
            Radius := Min(Min(Abs(Cx - RefBox.Left), Abs(RefBox.Right - Cx)),
                          Min(Abs(Cy - RefBox.Top),  Abs(RefBox.Bottom - Cy)));

          crkFarthestSide:
            Radius := Max(Max(Abs(Cx - RefBox.Left), Abs(RefBox.Right - Cx)),
                          Max(Abs(Cy - RefBox.Top),  Abs(RefBox.Bottom - Cy)));

          crkLength:
            Radius := ANode.GetSizePx(Shape.Circle.Radius.Value, RefBox);
        else
          Exit;
        end;

        if (Radius <= 0.0) then
          Exit;

        // Normally we would:
        //   1. Transform the circle into another shape.
        //   2. Flatten it as whatever shape it has become (e.g. a sheared ellipse).
        //   3. Render the flattened polygon.
        // Instead we:
        //   1. Transform the radius (simple scale).
        //   2. Flatten as a circle.
        //   3. Transform the flattened polygon.
        //   4. Render the polygon.
        // We do this for simplicity, to avoid having to duplicate the whole
        // circle-to-4-arc-segments tranformation nightmare (see TSvgPathNode
        // flattening).
        MatScale := TFloatMatrixHelper(FTransformation.Matrix).GetScale;
        if (MatScale <= 0.0) then
          MatScale := 1.0;

        Steps := CalculateCircleSteps(Radius * MatScale);
        Points := Circle(FloatPoint(Cx, Cy), Radius, Steps);
        for i := 0 to High(Points) do
          Points[i] := FTransformation.Transform(Points[i]);

        RenderPolyPolygon(AMaskBmp, nil, 1.0, TSvgColor.Create(clWhite32), PolyPolygon(Points), pfWinding);
      end;

    cskEllipse:
      begin
        // Resolve center position against reference box
        if (Shape.Ellipse.CenterX.Edge = cpeEnd) then
          Cx := RefBox.Right - ANode.GetSizePx(Shape.Ellipse.CenterX.Offset, RefBox.Width)
        else
          Cx := RefBox.Left + ANode.GetSizePx(Shape.Ellipse.CenterX.Offset, RefBox.Width);

        if (Shape.Ellipse.CenterY.Edge = cpeEnd) then
          Cy := RefBox.Bottom - ANode.GetSizePx(Shape.Ellipse.CenterY.Offset, RefBox.Height)
        else
          Cy := RefBox.Top + ANode.GetSizePx(Shape.Ellipse.CenterY.Offset, RefBox.Height);

        // Resolve horizontal radius (rx) per CSS Shapes Level 1 §2.2
        case Shape.Ellipse.RadiusX.Kind of
          crkClosestSide:
            Rx := Min(Abs(Cx - RefBox.Left), Abs(RefBox.Right - Cx));

          crkFarthestSide:
            Rx := Max(Abs(Cx - RefBox.Left), Abs(RefBox.Right - Cx));

          crkLength:
            Rx := ANode.GetSizePx(Shape.Ellipse.RadiusX.Value, RefBox.Width);
        else
          Exit;
        end;

        // Resolve vertical radius (ry) per CSS Shapes Level 1 §2.2
        case Shape.Ellipse.RadiusY.Kind of
          crkClosestSide:
            Ry := Min(Abs(Cy - RefBox.Top), Abs(RefBox.Bottom - Cy));

          crkFarthestSide:
            Ry := Max(Abs(Cy - RefBox.Top), Abs(RefBox.Bottom - Cy));

          crkLength:
            Ry := ANode.GetSizePx(Shape.Ellipse.RadiusY.Value, RefBox.Height);
        else
          Exit;
        end;

        if (Rx <= 0.0) or (Ry <= 0.0) then
          Exit;

        MatScale := TFloatMatrixHelper(FTransformation.Matrix).GetScale;
        if (MatScale <= 0.0) then
          MatScale := 1.0;

        Steps := CalculateCircleSteps(Max(Rx, Ry) * MatScale);
        Points := GR32_VectorUtils.Ellipse(FloatPoint(Cx, Cy), FloatPoint(Rx, Ry), Steps);
        for i := 0 to High(Points) do
          Points[i] := FTransformation.Transform(Points[i]);

        RenderPolyPolygon(AMaskBmp, nil, 1.0, TSvgColor.Create(clWhite32), PolyPolygon(Points), pfWinding);
      end;

    cskRect:
      begin
        // Resolve rect(top right bottom left [round <border-radius>]) per CSS Shapes Level 1 §2.2
        if Shape.Rect.Top.IsAuto then
          ClipRect.Top := RefBox.Top
        else
          ClipRect.Top := RefBox.Top + ANode.GetSizePx(Shape.Rect.Top, RefBox.Height);

        if Shape.Rect.Right.IsAuto then
          ClipRect.Right := RefBox.Right
        else
          ClipRect.Right := RefBox.Left + ANode.GetSizePx(Shape.Rect.Right, RefBox.Width);

        if Shape.Rect.Bottom.IsAuto then
          ClipRect.Bottom := RefBox.Bottom
        else
          ClipRect.Bottom := RefBox.Top + ANode.GetSizePx(Shape.Rect.Bottom, RefBox.Height);

        if Shape.Rect.Left.IsAuto then
          ClipRect.Left := RefBox.Left
        else
          ClipRect.Left := RefBox.Left + ANode.GetSizePx(Shape.Rect.Left, RefBox.Width);

        RenderRoundedClipRect(ClipRect, RefBox, Shape.Rect.BorderRadius);
      end;

    cskInset:
      begin
        // Resolve inset(top right bottom left [round <border-radius>]) per CSS Shapes Level 1 §2.2
        ClipRect.Top := RefBox.Top + ANode.GetSizePx(Shape.Inset.Top, RefBox.Height);
        ClipRect.Right := RefBox.Right - ANode.GetSizePx(Shape.Inset.Right, RefBox.Width);
        ClipRect.Bottom := RefBox.Bottom - ANode.GetSizePx(Shape.Inset.Bottom, RefBox.Height);
        ClipRect.Left := RefBox.Left + ANode.GetSizePx(Shape.Inset.Left, RefBox.Width);

        RenderRoundedClipRect(ClipRect, RefBox, Shape.Inset.BorderRadius);
      end;

    cskXywh:
      begin
        // Resolve xywh(x y width height [round <border-radius>]) per CSS Shapes Level 1 §2.2
        ClipRect.Left := RefBox.Left + ANode.GetSizePx(Shape.Xywh.X, RefBox.Width);
        ClipRect.Top := RefBox.Top + ANode.GetSizePx(Shape.Xywh.Y, RefBox.Height);
        ClipRect.Right := ClipRect.Left + ANode.GetSizePx(Shape.Xywh.Width, RefBox.Width);
        ClipRect.Bottom := ClipRect.Top + ANode.GetSizePx(Shape.Xywh.Height, RefBox.Height);

        RenderRoundedClipRect(ClipRect, RefBox, Shape.Xywh.BorderRadius);
      end;

    cskGeometryBox:
      begin
        // Per CSS Masking Level 1 §5.1: standalone <geometry-box> clips to the edges of RefBox
        RenderRoundedClipRect(RefBox, RefBox, Default(TSvgClipBorderRadius));
      end;

    cskPolygon:
      begin
        if (Length(Shape.PolygonPoints) < 3) then
          Exit;

        SetLength(Points, Length(Shape.PolygonPoints));
        for i := 0 to High(Shape.PolygonPoints) do
        begin
          Points[i].X := RefBox.Left + ANode.GetSizePx(Shape.PolygonPoints[i].X, RefBox.Width);
          Points[i].Y := RefBox.Top + ANode.GetSizePx(Shape.PolygonPoints[i].Y, RefBox.Height);
          Points[i] := FTransformation.Transform(Points[i]);
        end;

        if (Shape.FillRule = cfrEvenOdd) then
          FillMode := pfAlternate
        else
          FillMode := pfWinding;

        RenderPolyPolygon(AMaskBmp, nil, 1.0, TSvgColor.Create(clWhite32), PolyPolygon(Points), FillMode);
      end;

    cskPath:
      begin
        if (Shape.PathData = '') then
          Exit;

        PathCommands := TSvgPathCommands.Create;
        try
          ParseSvgPathData(TValuePUtf8Char.FromString(Shape.PathData), PathCommands);
          PathCommands.EndPath;
          if (PathCommands.Count = 0) then
            Exit;

          FTransformation.Push;
          try
            // Per CSS Masking Level 1 §5.1: path() coordinates are relative to RefBox origin
            if (RefBox.Left <> 0.0) or (RefBox.Top <> 0.0) then
            begin
              ObjMat.Matrix := IdentityMatrix;
              ObjMat.Translate(RefBox.Left, RefBox.Top);
              ApplyMatrix(ObjMat.Matrix);
            end;

            PolyClosed := nil;
            PolyPoints := PathCommands.Flatten(FViewportRect, FTransformation, PolyClosed);
          finally
            FTransformation.Pop;
          end;

          if (Length(PolyPoints) = 0) then
            Exit;

          if (Shape.FillRule = cfrEvenOdd) then
            FillMode := pfAlternate
          else
            FillMode := pfWinding;

          RenderPolyPolygon(AMaskBmp, nil, 1.0, TSvgColor.Create(clWhite32), PolyPoints, FillMode);
        finally
          PathCommands.Free;
        end;
      end;
  end;
end;

procedure TSvgRenderer.RenderClipPathNode(AMaskBmp: TCustomBitmap32; AClipNode: TSvgClipPathNode; const AUserObjectBounds: TFloatRect; const ARoiRect: TRect);
var
  Width, Height: Single;
  ObjMat: TFloatMatrixHelper;
  i: Integer;
begin
  // Renders child nodes of a <clipPath> onto a temporary alpha surface.
  // If clipPathUnits = guObjectBoundingBox, applies translation and
  // scale derived from target object bounds in user space.
  //
  // Per W3C SVG 1.1 Specification §14.3.5 ("Clipping paths"), children of a <clipPath>
  // evaluate strictly as raw geometric clipping shapes at 100% alpha (solid coverage).
  // We set FIsRenderingClipPath := True to bypass visual presentation properties
  // (filters, offscreen opacity compositing, masks, sub-clipPaths, and paint servers).
  if (AMaskBmp = nil) then
    Exit;

  AMaskBmp.Clear(0); // Clear to 0 transparent so filled shapes paint non-zero alpha inside clip region

  if (AClipNode = nil) then
    Exit;

  BeginRenderClipPath;
  try
    FTransformation.Push;
    try
      // Apply the <clipPath> element's own transform attribute (W3C SVG 1.1 §14.3.5).
      // Applied before clipPathUnits="objectBoundingBox" because <clipPath transform="...">
      // is specified in user space while child shapes use objectBoundingBox [0..1] coordinates.
      if not IsIdentityMatrix(AClipNode.Transform) then
        ApplyMatrix(AClipNode.Transform);

      FTransformation.Push;
      try
        if AClipNode.ClipPathUnits = guObjectBoundingBox then
        begin
          // Scale and translate in user space BEFORE the element's world transform
          Width := AUserObjectBounds.Width;
          Height := AUserObjectBounds.Height;
          if Width <= 0 then
            Width := 1.0;
          if Height <= 0 then
            Height := 1.0;

          ObjMat.Matrix := IdentityMatrix;
          ObjMat.Scale(Width, Height);
          ObjMat.Translate(AUserObjectBounds.Left, AUserObjectBounds.Top);
          ApplyMatrix(ObjMat.Matrix);
        end;

        for i := 0 to AClipNode.Children.Count - 1 do
          RenderNode(AMaskBmp, AClipNode.Children[i]);
      finally
        FTransformation.Pop;
      end;

      // W3C SVG 1.1 §14.3.5 ("Clipping paths"):
      // If a 'clip-path' property is specified on the <clipPath> element itself,
      // intersect the resulting clipping path with the referenced clipPath.

      // Guard against self-referencing clip-path, clip-mask etc.
      if (FRecursionDepth > cMaxRecursions) then
        Exit;

      Inc(FRecursionDepth);
      try

        if AClipNode.HasClipPath then
          ApplyClipPath(AMaskBmp, AClipNode, AUserObjectBounds, ARoiRect, False);

      finally
        Dec(FRecursionDepth);
      end;

    finally
      FTransformation.Pop;
    end;
  finally
    EndRenderClipPath;
  end;
end;

procedure TSvgRenderer.RenderMaskNode(AMaskBmp: TCustomBitmap32; AMaskNode: TSvgMaskNode;
  const AUserObjectBounds, ATargetBounds: TFloatRect; const ARoiRect: TRect);
var
  Width, Height: Single;
  MaskRect: TFloatRect;
  ScreenMaskRect: TFloatRect;
  ClipBounds: TRect;
  Quad: TArrayOfFloatPoint;
  StencilBitmap: TCustomBitmap32;
  i: Integer;
  ObjMat: TFloatMatrixHelper;
  HasMaskRegion: boolean;
begin
  // Renders child nodes of a <mask> onto a temporary luminance/alpha surface.
  // If maskContentUnits = guObjectBoundingBox, applies translation and scale
  // derived from target object bounds in ROI coordinate space.

  if (AMaskBmp = nil) then
    exit;

  if (AMaskNode = nil) then
  begin
    AMaskBmp.Clear(clBlack32); // No masking
    exit;
  end;

  // Clear entire mask surface to transparent black (0), NOT opaque clBlack32!
  // Note: In luminance masks, (R=0, G=0, B=0, A=0) has luminance*alpha = 0, AND in
  // alpha masks A=0 ensures masked-out regions outside ClipBounds remain completely
  // transparent.
  AMaskBmp.Clear(0);

  // If the 'mask' property references a 'mask' element containing no children,
  // the element referencing it is not rendered.
  if (AMaskNode.Children.Count = 0) then
    exit;

  HasMaskRegion := True;
{$if defined(SVG32_INKSCAPE)}
  // Inkscape exports emit <mask maskUnits="userSpaceOnUse"> without x/y/width/height
  // while placing mask paths outside the root viewBox (compensated by group transforms).
  // This bug appears to be "known" (first reported around 2009ish).
  // https://bugs.launchpad.net/inkscape/+bug/404009
  // https://gitlab.com/inkscape/inkscape/-/work_items/3183
  if (AMaskNode.MaskUnits = guUserSpaceOnUse) and (AMaskNode.Specified = []) then
    HasMaskRegion := False;
{$ifend}

  if (HasMaskRegion) then
  begin
    // 1. Compute <mask> clipping region in local user space
    if (AMaskNode.MaskUnits = guObjectBoundingBox) then
    begin
      MaskRect.Left := AUserObjectBounds.Left + AMaskNode.X.ToPixels(1.0) * AUserObjectBounds.Width;
      MaskRect.Top := AUserObjectBounds.Top + AMaskNode.Y.ToPixels(1.0) * AUserObjectBounds.Height;
      MaskRect.Right := MaskRect.Left + AMaskNode.Width.ToPixels(1.0) * AUserObjectBounds.Width;
      MaskRect.Bottom := MaskRect.Top + AMaskNode.Height.ToPixels(1.0) * AUserObjectBounds.Height;
    end else
    begin
      // maskUnits = guUserSpaceOnUse
      MaskRect.Left := AMaskNode.GetSizePx(AMaskNode.X, FViewportRect.Width);
      MaskRect.Top := AMaskNode.GetSizePx(AMaskNode.Y, FViewportRect.Height);
      MaskRect.Right := MaskRect.Left + AMaskNode.GetSizePx(AMaskNode.Width, FViewportRect.Width);
      MaskRect.Bottom := MaskRect.Top + AMaskNode.GetSizePx(AMaskNode.Height, FViewportRect.Height);
    end;

    // Empty or negative mask region -> everything is masked out (alpha = 0)
    if (MaskRect.IsEmpty) then
      exit;

    // 2. Transform MaskRect into AMaskBmp (ROI) coordinates
    ScreenMaskRect := FTransformation.GetTransformedBounds(MaskRect);
    ClipBounds := MakeRect(ScreenMaskRect, rrOutside);
    if not GR32.IntersectRect(ClipBounds, ClipBounds, AMaskBmp.BoundsRect) then
      exit;
  end;

  // If the mask is rotated/skewed then we render the mask onto a stencil bitmap
  // and use a polygon filler to transfer the poly-clipped mask onto the target
  // mask bitmap. Otherwise we just render the mask directly onto the mask bitmap.
  StencilBitmap := nil;
  try

    if not TFloatMatrixHelper(FTransformation.Matrix).IsAxisAligned then
      StencilBitmap := GetOffscreenBitmap(AMaskBmp.Width, AMaskBmp.Height, True);

    // 3. Render <mask> children into AMaskBmp without pre-clipping so child filters
    //    (e.g. Gaussian blur) can sample source pixels outside ClipBounds.
    FTransformation.Push;
    try

      if (AMaskNode.MaskContentUnits = guObjectBoundingBox) then
      begin
        // Note: For rotated elements with maskContentUnits="objectBoundingBox",
        // scale and translate in user space BEFORE the element's world transform!
        Width := AUserObjectBounds.Width;
        Height := AUserObjectBounds.Height;
        if Width <= 0 then Width := 1.0;
        if Height <= 0 then Height := 1.0;

        ObjMat.Matrix := IdentityMatrix;
        ObjMat.Scale(Width, Height);
        ObjMat.Translate(AUserObjectBounds.Left, AUserObjectBounds.Top);
        ApplyMatrix(ObjMat.Matrix);
      end;

      for i := 0 to AMaskNode.Children.Count - 1 do
        RenderNode(AMaskBmp, AMaskNode.Children[i]);

    finally
      FTransformation.Pop;
    end;

    // 4. Clip AMaskBmp precisely to the 4-corner polygon of MaskRect
    if (StencilBitmap = nil) then
    begin
      if (HasMaskRegion) then
      begin
        // Clear the 4 strips outside ClipBounds to transparent black (0)
        if ClipBounds.Top > 0 then
          AMaskBmp.FillRect(0, 0, AMaskBmp.Width, ClipBounds.Top, 0);
        if ClipBounds.Bottom < AMaskBmp.Height then
          AMaskBmp.FillRect(0, ClipBounds.Bottom, AMaskBmp.Width, AMaskBmp.Height, 0);
        if ClipBounds.Left > 0 then
          AMaskBmp.FillRect(0, ClipBounds.Top, ClipBounds.Left, ClipBounds.Bottom, 0);
        if ClipBounds.Right < AMaskBmp.Width then
          AMaskBmp.FillRect(ClipBounds.Right, ClipBounds.Top, AMaskBmp.Width, ClipBounds.Bottom, 0);
      end;
    end else
    begin
      SetLength(Quad, 4);
      Quad[0] := FTransformation.Transform(FloatPoint(MaskRect.Left, MaskRect.Top));
      Quad[1] := FTransformation.Transform(FloatPoint(MaskRect.Right, MaskRect.Top));
      Quad[2] := FTransformation.Transform(FloatPoint(MaskRect.Right, MaskRect.Bottom));
      Quad[3] := FTransformation.Transform(FloatPoint(MaskRect.Left, MaskRect.Bottom));

      if (FPolyRenderer = nil) then
        FPolyRenderer := DefaultPolygonRendererClass.Create(StencilBitmap);

      FPolyRenderer.Bitmap := StencilBitmap;
      FPolyRenderer.Color := clWhite32;
      FPolyRenderer.FillMode := pfNonZero;
      FPolyRenderer.PolygonFS(Quad);

      // Modulate AMaskBmp alpha by the anti-aliased Quad coverage
      ApplyAlphaMask(StencilBitmap, AMaskBmp);
    end;

  finally
    if (StencilBitmap <> nil) then
      ReleaseOffscreenBitmap(StencilBitmap);
  end;
end;

procedure TSvgRenderer.RenderMarker(ATarget: TCustomBitmap32; AMarker: TSvgMarkerNode; const AVertex: TFloatPoint; AAngle: Single; AStrokeWidth: Single);
var
  mw, mh, rx, ry: Single;
  vpMat: TFloatMatrixHelper;
  viewMat: TFloatMatrix;
  vpW, vpH: Single;
  i, k: Integer;
  markerViewBox: TSvgViewBox;
  RefPt: TFloatPoint;
  MarkerClipRect, TransformedRect, ClipBounds: TFloatRect;
  SavedClipRect, ClipRect, Roi: TRect;
  IsAxisAligned: Boolean;
  Pts: array[0..3] of TFloatPoint;
  ClipPoly: TArrayOfArrayOfFloatPoint;
  OffscreenBmp, MaskBmp: TCustomBitmap32;
begin
  if (AMarker = nil) or (AMarker.Children.Count = 0) or (ATarget = nil) then
    Exit;

  vpW := FViewportRect.Right - FViewportRect.Left;
  vpH := FViewportRect.Bottom - FViewportRect.Top;
  if vpW <= 0 then
    vpW := 1.0;
  if vpH <= 0 then
    vpH := 1.0;

  mw := AMarker.GetSizePx(AMarker.MarkerWidth, vpW);
  mh := AMarker.GetSizePx(AMarker.MarkerHeight, vpH);

  // Per SVG 1.1 §11.6.2, a markerWidth or markerHeight of <= 0 disables rendering of the marker.
  if (mw <= 0) or (mh <= 0) then
    Exit;

  if (AMarker.MarkerUnits = muStrokeWidth) and (AStrokeWidth <= 0) then
    AStrokeWidth := 1.0;

  rx := AMarker.GetSizePx(AMarker.RefX, mw);
  ry := AMarker.GetSizePx(AMarker.RefY, mh);

  // SVG Marker transformation sequence (innermost to outermost):
  // 1. Local marker content -> Map viewBox onto marker viewport (0, 0, mw, mh) via viewMat
  // 2. Clip to marker viewport (0, 0, mw, mh) when overflow is hidden or scroll
  // 3. Shift by (-RefPt.X, -RefPt.Y), scale by AStrokeWidth (if strokeWidth units),
  //    rotate by AAngle, and translate to path vertex AVertex via vpMat
  if AMarker.ViewBox.IsValid then
  begin
    markerViewBox := AMarker.ViewBox;
    viewMat := markerViewBox.GetTransform(FloatRect(0, 0, mw, mh), AMarker.PreserveAspectRatio);
    RefPt := TFloatMatrixHelper(viewMat).TransformPoint(
      FloatPoint(
        AMarker.GetSizePx(AMarker.RefX, markerViewBox.Width),
        AMarker.GetSizePx(AMarker.RefY, markerViewBox.Height)
      ));
  end else
  begin
    viewMat := IdentityMatrix;
    RefPt := FloatPoint(rx, ry);
  end;

  vpMat.Matrix := IdentityMatrix;
  vpMat.Translate(-RefPt.X, -RefPt.Y);
  if AMarker.MarkerUnits = muStrokeWidth then
    vpMat.Scale(AStrokeWidth, AStrokeWidth);
  if (AAngle <> 0) then
    vpMat.Rotate(RadToDeg(AAngle));
  vpMat.Translate(AVertex.X, AVertex.Y);

  FTransformation.Push;
  try
    ApplyMatrix(vpMat.Matrix);

    if (AMarker.Overflow in [ofHidden, ofScroll]) then
    begin
      MarkerClipRect := AMarker.GetClipRect(FloatRect(0, 0, mw, mh));
      if MarkerClipRect.IsEmpty then
        Exit;

      IsAxisAligned := (Abs(FTransformation.Matrix[0, 1]) < 1e-5) and
                       (Abs(FTransformation.Matrix[1, 0]) < 1e-5);
      if IsAxisAligned then
      begin
        // Fast path: axis-aligned marker viewport maps directly to Bitmap.ClipRect.
        TransformedRect := FTransformation.GetTransformedBounds(MarkerClipRect);
        ClipRect := MakeRect(TransformedRect, rrOutside);
        if not GR32.IntersectRect(ClipRect, ATarget.ClipRect, ClipRect) then
          Exit;

        SavedClipRect := ATarget.ClipRect;
        try
          ATarget.ClipRect := ClipRect;
          ApplyMatrix(viewMat);
          for i := 0 to AMarker.Children.Count - 1 do
            RenderNode(ATarget, AMarker.Children[i]);
        finally
          ATarget.ClipRect := SavedClipRect;
        end;
      end else
      begin
        // Non-axis-aligned marker viewport (e.g. orient="auto" rotated marker):
        // Render into an offscreen ROI and alpha-mask with the transformed viewport quad.
        Pts[0] := FTransformation.Transform(FloatPoint(MarkerClipRect.Left, MarkerClipRect.Top));
        Pts[1] := FTransformation.Transform(FloatPoint(MarkerClipRect.Right, MarkerClipRect.Top));
        Pts[2] := FTransformation.Transform(FloatPoint(MarkerClipRect.Right, MarkerClipRect.Bottom));
        Pts[3] := FTransformation.Transform(FloatPoint(MarkerClipRect.Left, MarkerClipRect.Bottom));

        ClipBounds := FloatRect(Pts[0].X, Pts[0].Y, Pts[0].X, Pts[0].Y);
        for k := 1 to 3 do
        begin
          if Pts[k].X < ClipBounds.Left then ClipBounds.Left := Pts[k].X;
          if Pts[k].X > ClipBounds.Right then ClipBounds.Right := Pts[k].X;
          if Pts[k].Y < ClipBounds.Top then ClipBounds.Top := Pts[k].Y;
          if Pts[k].Y > ClipBounds.Bottom then ClipBounds.Bottom := Pts[k].Y;
        end;

        if not GR32.IntersectRect(ClipBounds, ClipBounds, FloatRect(ATarget.ClipRect)) then
          Exit;

        Roi := MakeRect(ClipBounds, rrOutside);
        if (Roi.Width <= 0) or (Roi.Height <= 0) then
          Exit;

        OffscreenBmp := GetOffscreenBitmap(Roi.Width, Roi.Height, True);
        try
          FTransformation.Push;
          Inc(FOffscreenOffset.X, Roi.Left);
          Inc(FOffscreenOffset.Y, Roi.Top);
          try
            FTransformation.Translate(-Roi.Left, -Roi.Top);
            ApplyMatrix(viewMat);
            for i := 0 to AMarker.Children.Count - 1 do
              RenderNode(OffscreenBmp, AMarker.Children[i]);
          finally
            Dec(FOffscreenOffset.X, Roi.Left);
            Dec(FOffscreenOffset.Y, Roi.Top);
            FTransformation.Pop;
          end;

          MaskBmp := GetOffscreenBitmap(Roi.Width, Roi.Height, False);
          try
            MaskBmp.Clear(0);
            SetLength(ClipPoly, 1);
            SetLength(ClipPoly[0], 4);
            for k := 0 to 3 do
            begin
              ClipPoly[0][k].X := Pts[k].X - Roi.Left;
              ClipPoly[0][k].Y := Pts[k].Y - Roi.Top;
            end;

            if FPolyRenderer = nil then
              FPolyRenderer := DefaultPolygonRendererClass.Create(MaskBmp);
            FPolyRenderer.Bitmap := MaskBmp;
            FPolyRenderer.Color := clWhite32;
            FPolyRenderer.FillMode := pfWinding;
            FPolyRenderer.PolyPolygonFS(ClipPoly);

            ApplyAlphaMask(MaskBmp, OffscreenBmp);
          finally
            ReleaseOffscreenBitmap(MaskBmp);
          end;

          BlendOffscreenSurface(ATarget, OffscreenBmp, bmNormal, Roi.Left, Roi.Top);
        finally
          ReleaseOffscreenBitmap(OffscreenBmp);
        end;
      end;
    end else
    begin
      ApplyMatrix(viewMat);
      for i := 0 to AMarker.Children.Count - 1 do
        RenderNode(ATarget, AMarker.Children[i]);
    end;
  finally
    FTransformation.Pop;
  end;
end;

procedure TSvgRenderer.RenderMarkers(ATarget: TCustomBitmap32; APathNode: TSvgPathNode; const AMarkerVertices: TSvgPathNode.TMarkerVertices; AStrokeWidth: Single);
type
  TSvgMarkerSlot = (msStart, msMid, msEnd);

  function PointsEqual(const A, B: TFloatPoint): Boolean; inline;
  begin
    Result := (Abs(A.X - B.X) < 1E-6) and (Abs(A.Y - B.Y) < 1E-6);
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

  function BisectAngles(const InAngle, OutAngle: Single): Single;
  var
    SinIn, CosIn: Single;
    SinOut, CosOut: Single;
    SumX, SumY: Single;
  begin
    GR32_Math.SinCos(InAngle, SinIn, CosIn);
    GR32_Math.SinCos(OutAngle, SinOut, CosOut);

    // If the incoming and outgoing directions are exact opposites, the
    // marker orientation should be rotated 90 deg clockwise from the
    // incoming tangent (InAngle + Pi / 2).
    SumX := CosIn + CosOut;
    SumY := SinIn + SinOut;

    // Check for 180-degree opposite vectors (zero-length sum)
    if (Abs(SumX) < 1e-6) and (Abs(SumY) < 1e-6) then
{$if defined(SVG32_INKSCAPE)}
      Result := InAngle + (Pi * 0.5)
{$else}
      // Both Blink (Chrome/Edge) and Inkscape rotate +90 deg clockwise on 180° turns
      Result := InAngle - (Pi * 0.5)
{$ifend}
    else
      Result := ArcTan2(SumY, SumX);
  end;

  function ResolveMarkerAngle(Marker: TSvgMarkerNode; const Vertex: TSvgPathNode.PMarkerVertex; Slot: TSvgMarkerSlot): Single;
  begin
    if (Marker.Orient = moAngle) then
      Exit(DegToRad(Marker.OrientAngle));

    case Slot of
      msStart:
        begin
{$if defined(SVG32_FIREFOX)}
          // Firefox uses the closed-seam bisector angle for start/end markers on closed subpaths
          if Vertex.IsClosed and (not IsNan(Vertex.InAngle)) and (not IsNan(Vertex.OutAngle)) then
            Result := BisectAngles(Vertex.InAngle, Vertex.OutAngle)
          else
{$ifend}
          if not IsNan(Vertex.OutAngle) then
            Result := Vertex.OutAngle
          else
          if not IsNan(Vertex.InAngle) then
            Result := Vertex.InAngle
          else
            Result := 0.0;

          // SVG 2 auto-start-reverse flips the start marker by 180 degrees
          if (Marker.Orient = moAutoStartReverse) then
            Result := Result + Pi;
        end;

      msMid:
        begin
          if (not IsNan(Vertex.InAngle)) and (not IsNan(Vertex.OutAngle)) then
            Result := BisectAngles(Vertex.InAngle, Vertex.OutAngle)
          else
          if not IsNan(Vertex.OutAngle) then
            Result := Vertex.OutAngle
          else
          if not IsNan(Vertex.InAngle) then
            Result := Vertex.InAngle
          else
            Result := 0.0;
        end;

      msEnd:
        begin
{$if defined(SVG32_FIREFOX)}
          // Firefox uses the closed-seam bisector angle for start/end markers on closed subpaths
          if Vertex.IsClosed and (not IsNan(Vertex.InAngle)) and (not IsNan(Vertex.OutAngle)) then
            Result := BisectAngles(Vertex.InAngle, Vertex.OutAngle)
          else
{$ifend}
          if not IsNan(Vertex.InAngle) then
            Result := Vertex.InAngle
          else
          if not IsNan(Vertex.OutAngle) then
            Result := Vertex.OutAngle
          else
            Result := 0.0;
        end;
    else
      Result := 0.0;
    end;
  end;

var
  StartMarker, MidMarker, EndMarker: TSvgMarkerNode;
  i: integer;
  LastVertex: integer;
  Vertex: TSvgPathNode.PMarkerVertex;
  Angle: Single;
  IsLastOfPath, CoincidentClose: Boolean;
  StartVertex: TSvgPathNode.PMarkerVertex;
  SavedPaintContext, NewPaintContext: TSvgPaintContext;
  UseContextFillBounds, UseContextStrokeBounds: boolean;
begin
  if (APathNode = nil) or (Length(AMarkerVertices) = 0) then
    Exit;

  StartMarker := APathNode.ResolvedMarkerStart;
  MidMarker := APathNode.ResolvedMarkerMid;
  EndMarker := APathNode.ResolvedMarkerEnd;

  if (StartMarker = nil) and (MidMarker = nil) and (EndMarker = nil) then
    Exit;

  SavedPaintContext := FPaintContext;
  try
    NewPaintContext.ContextNode := APathNode;
    NewPaintContext.ContextViewport := FViewportRect;
    NewPaintContext.ContextMatrix := FTransformation.Matrix;
    NewPaintContext.ContextOffscreenOffset := FOffscreenOffset;
    ResolveFillPaint(APathNode, 1.0, NewPaintContext.FillColor, NewPaintContext.FillPaintServer, UseContextFillBounds);
    ResolveStrokePaint(APathNode, 1.0, 1.0, NewPaintContext.StrokeColor, NewPaintContext.StrokePaintServer, UseContextStrokeBounds);
    FPaintContext := NewPaintContext;

    LastVertex := High(AMarkerVertices);
    Vertex := @AMarkerVertices[0];

    for i := 0 to LastVertex do
    begin

      IsLastOfPath := (i = LastVertex);

      if Vertex.IsClosed and Vertex.IsSubpathEnd then
        StartVertex := @AMarkerVertices[Vertex.SubpathStartIdx]
      else
        StartVertex := nil;

      // Check if this subpath closed on its coincident end-vertex (i.e. First = Last)
      CoincidentClose := (StartVertex <> nil) and (not Vertex.IsSubpathStart) and
        PointsEqual(Vertex.Position, StartVertex.Position);

      (*
      ** 1. marker-start: Only at the very first vertex of the entire path
      *)
      if (StartMarker <> nil) then
      begin
        Angle := ResolveMarkerAngle(StartMarker, Vertex, msStart);
        RenderMarker(ATarget, StartMarker, Vertex.Position, Angle, AStrokeWidth);
        StartMarker := nil;
      end;

      (*
      ** 2. marker-mid:
      **    - All interior vertices of a subpath
      **    - Plus the start/end seam of any closed subpath
      *)
      if (MidMarker <> nil) then
      begin
        if (i <> 0) and (not IsLastOfPath) and (not CoincidentClose) then
        begin
          // Standard interior vertex
          Angle := ResolveMarkerAngle(MidMarker, Vertex, msMid);
          RenderMarker(ATarget, MidMarker, Vertex.Position, Angle, AStrokeWidth);
        end else
        if Vertex.IsClosed then
        begin
          // Closed subpath seam
          if Vertex.IsSubpathStart {$if defined(SVG32_INKSCAPE)} and (i <> 0) {$ifend} then
          begin
            Angle := ResolveMarkerAngle(MidMarker, Vertex, msMid);
            RenderMarker(ATarget, MidMarker, Vertex.Position, Angle, AStrokeWidth);
          end else
          if Vertex.IsSubpathEnd and IsLastOfPath and (not CoincidentClose) then
          begin
            // Final vertex before Z closes back to sub-path start
            Angle := ResolveMarkerAngle(MidMarker, Vertex, msMid);
            RenderMarker(ATarget, MidMarker, Vertex.Position, Angle, AStrokeWidth);
          end;
        end;
      end;

      (*
      ** 3. marker-end: Only at the very last vertex of the entire path
      *)
      if (EndMarker <> nil) and IsLastOfPath then
      begin
        if Vertex.IsClosed and (not CoincidentClose) then
        begin
          // In SVG 2, Z returns to sub-path start, so marker-end is drawn at the
          // subpath's starting coordinate using the incoming angle of the Z segment.
          Assert(StartVertex <> nil);
          Angle := ResolveMarkerAngle(EndMarker, StartVertex, msEnd);
          RenderMarker(ATarget, EndMarker, StartVertex.Position, Angle, AStrokeWidth);
        end else
        begin
          Angle := ResolveMarkerAngle(EndMarker, Vertex, msEnd);
          RenderMarker(ATarget, EndMarker, Vertex.Position, Angle, AStrokeWidth);
        end;
      end;

      Inc(Vertex);
    end;

  finally
    FPaintContext := SavedPaintContext;
  end;
end;

procedure TSvgRenderer.RenderGroupNode(ATarget: TCustomBitmap32; AGroupNode: TSvgCustomGroupNode);

  procedure DoRenderChildren(ATargetSurface: TCustomBitmap32; Parent: TSvgCustomGroupNode);
  var
    i: integer;
  begin
    for i := 0 to Parent.Children.Count - 1 do
      RenderNode(ATargetSurface, Parent.Children[i]);
  end;

  procedure RenderChildren(ATargetSurface: TCustomBitmap32);
  var
    DocNode: TSvgDocumentNode;
    SymbolInstanceNode: TSvgSymbolInstanceNode;
    UseNode: TSvgUseNode;
    DocW, DocH, DocX, DocY, UseX, UseY: Single;
    DocViewBox: TSvgViewBox;
    DocVpMat, ViewMat, TranslateMat: TFloatMatrix;
    DocTargetRect, SavedViewport, TransformedRect: TFloatRect;
    SymbolViewport, SymbolTargetRect, ClipBounds: TFloatRect;
    SavedClipRect, ClipRect, Roi: TRect;
    HasViewport, IsAxisAligned: Boolean;
    Pts: array[0..3] of TFloatPoint;
    ClipPoly: TArrayOfArrayOfFloatPoint;
    OffscreenBmp, MaskBmp: TCustomBitmap32;
    k: Integer;
    SavedPaintContext, NewPaintContext: TSvgPaintContext;
  begin
    if AGroupNode is TSvgUseNode then
    begin
      UseNode := TSvgUseNode(AGroupNode);

      SavedPaintContext := FPaintContext;
      try
        NewPaintContext.ContextNode := UseNode;
        NewPaintContext.ContextViewport := FViewportRect;
        NewPaintContext.ContextMatrix := FTransformation.Matrix;
        NewPaintContext.ContextOffscreenOffset := FOffscreenOffset;
        ResolveFillPaint(UseNode, 1.0, NewPaintContext.FillColor, NewPaintContext.FillPaintServer);
        ResolveStrokePaint(UseNode, 1.0, 1.0, NewPaintContext.StrokeColor, NewPaintContext.StrokePaintServer);
        FPaintContext := NewPaintContext;

        // <use> x/y attributes can be percentages, so resolve them against the
        // active FViewportRect and translate in local space via ApplyMatrix
        // (FTransformation.Translate would apply in screen space).
        UseNode := TSvgUseNode(AGroupNode);
        UseX := UseNode.GetSizePx(UseNode.X, FViewportRect.Width);
        UseY := UseNode.GetSizePx(UseNode.Y, FViewportRect.Height);
        if (UseX <> 0) or (UseY <> 0) then
        begin
          TranslateMat := IdentityMatrix;
          TFloatMatrixHelper(TranslateMat).Translate(UseX, UseY);
          FTransformation.Push;
          try
            ApplyMatrix(TranslateMat);
            DoRenderChildren(ATargetSurface, AGroupNode);
          finally
            FTransformation.Pop;
          end;
        end else
          DoRenderChildren(ATargetSurface, AGroupNode);
      finally
        FPaintContext := SavedPaintContext;
      end;
    end else
    // A symbol only establishes a viewport when it has an effective size
    // (from its viewBox, or from width/height on the <use> element).
    // When no viewport exists (e.g. <symbol> with no viewBox and <use> with
    // no width/height), the symbol behaves like a plain <g>: no viewport
    // update and no clipping.
    if AGroupNode is TSvgSymbolInstanceNode then
    begin
      SymbolInstanceNode := TSvgSymbolInstanceNode(AGroupNode);
      SymbolInstanceNode.ComputeViewport(FViewportRect, ViewMat, SymbolViewport, SymbolTargetRect, HasViewport);

      if not HasViewport then
      begin
        DoRenderChildren(ATargetSurface, AGroupNode);
        Exit;
      end;

      // <symbol> instances establish their own viewport for child rendering.
      // Note: RenderNodeUnfiltered has already applied the <symbol>'s own
      // FTransform (e.g. transform="rotate(45)") to FTransformation.
      // We now:
      //   1. Clip to SymbolTargetRect (overflow:hidden by default) in the
      //      symbol's coordinate system prior to applying ViewMat.
      //   2. Apply ViewMat and update FViewportRect so percentage lengths inside
      //      the symbol resolve against the symbol's internal coordinate space.
      SavedViewport := FViewportRect;
      FViewportRect := SymbolViewport;
      try
        if SymbolInstanceNode.OverflowHidden then
        begin
          SymbolTargetRect := SymbolInstanceNode.GetClipRect(SymbolTargetRect);
          if (SymbolTargetRect.IsEmpty) then
            Exit;

          // Check only the off-diagonal shear/rotation terms; negative scales
          // (flips) are still axis-aligned rectangles.
          IsAxisAligned := (Abs(FTransformation.Matrix[0, 1]) < 1e-5) and
                           (Abs(FTransformation.Matrix[1, 0]) < 1e-5);
          if IsAxisAligned then
          begin
            // Fast path: axis-aligned viewport maps directly to Bitmap.ClipRect.
            SavedClipRect := ATargetSurface.ClipRect;
            try
              TransformedRect := FTransformation.GetTransformedBounds(SymbolTargetRect);
              ClipRect := MakeRect(TransformedRect, rrOutside);
              GR32.IntersectRect(ClipRect, ATargetSurface.ClipRect, ClipRect);
              ATargetSurface.ClipRect := ClipRect;

              FTransformation.Push;
              try
                ApplyMatrix(ViewMat);
                DoRenderChildren(ATargetSurface, AGroupNode);
              finally
                FTransformation.Pop;
              end;
            finally
              ATargetSurface.ClipRect := SavedClipRect;
            end;
          end else
          begin
            // Non-axis-aligned viewport (e.g. rotated/skewed <symbol>):
            // TCustomBitmap32.ClipRect is axis-aligned and cannot clip to a rotated
            // rectangle, so we render into an offscreen ROI, rasterize the transformed
            // viewport quad into a mask bitmap, and alpha-mask the result.
            Pts[0] := FTransformation.Transform(FloatPoint(SymbolTargetRect.Left, SymbolTargetRect.Top));
            Pts[1] := FTransformation.Transform(FloatPoint(SymbolTargetRect.Right, SymbolTargetRect.Top));
            Pts[2] := FTransformation.Transform(FloatPoint(SymbolTargetRect.Right, SymbolTargetRect.Bottom));
            Pts[3] := FTransformation.Transform(FloatPoint(SymbolTargetRect.Left, SymbolTargetRect.Bottom));

            ClipBounds := FloatRect(Pts[0].X, Pts[0].Y, Pts[0].X, Pts[0].Y);
            for k := 1 to 3 do
            begin
              if Pts[k].X < ClipBounds.Left then ClipBounds.Left := Pts[k].X;
              if Pts[k].X > ClipBounds.Right then ClipBounds.Right := Pts[k].X;
              if Pts[k].Y < ClipBounds.Top then ClipBounds.Top := Pts[k].Y;
              if Pts[k].Y > ClipBounds.Bottom then ClipBounds.Bottom := Pts[k].Y;
            end;

            // Skip rendering if the rotated viewport lies completely outside ATargetSurface.ClipRect
            if not GR32.IntersectRect(ClipBounds, ClipBounds, FloatRect(ATargetSurface.ClipRect)) then
              Exit;

            Roi := MakeRect(ClipBounds, rrOutside);
            if (Roi.Width <= 0) or (Roi.Height <= 0) then
              Exit;

            OffscreenBmp := GetOffscreenBitmap(Roi.Width, Roi.Height, True);
            try
              // Shift rendering into offscreen ROI space, then apply ViewMat for children
              FTransformation.Push;
              Inc(FOffscreenOffset.X, Roi.Left);
              Inc(FOffscreenOffset.Y, Roi.Top);
              try
                FTransformation.Translate(-Roi.Left, -Roi.Top);
                ApplyMatrix(ViewMat);
                DoRenderChildren(OffscreenBmp, AGroupNode);
              finally
                Dec(FOffscreenOffset.X, Roi.Left);
                Dec(FOffscreenOffset.Y, Roi.Top);
                FTransformation.Pop;
              end;

              // Rasterize the rotated viewport quad in ROI space and mask OffscreenBmp
              MaskBmp := GetOffscreenBitmap(Roi.Width, Roi.Height, False);
              try
                MaskBmp.Clear(0);
                SetLength(ClipPoly, 1);
                SetLength(ClipPoly[0], 4);
                for k := 0 to 3 do
                begin
                  ClipPoly[0][k].X := Pts[k].X - Roi.Left;
                  ClipPoly[0][k].Y := Pts[k].Y - Roi.Top;
                end;

                if FPolyRenderer = nil then
                  FPolyRenderer := DefaultPolygonRendererClass.Create(MaskBmp);
                FPolyRenderer.Bitmap := MaskBmp;
                FPolyRenderer.Color := clWhite32;
                FPolyRenderer.FillMode := pfWinding;
                FPolyRenderer.PolyPolygonFS(ClipPoly);

                ApplyAlphaMask(MaskBmp, OffscreenBmp);
              finally
                ReleaseOffscreenBitmap(MaskBmp);
              end;

              BlendOffscreenSurface(ATargetSurface, OffscreenBmp, bmNormal, Roi.Left, Roi.Top);
            finally
              ReleaseOffscreenBitmap(OffscreenBmp);
            end;
          end;
        end else
        begin
          // overflow:visible - apply ViewMat without clipping
          FTransformation.Push;
          try
            ApplyMatrix(ViewMat);
            DoRenderChildren(ATargetSurface, AGroupNode);
          finally
            FTransformation.Pop;
          end;
        end;
      finally
        FViewportRect := SavedViewport;
      end;

    end else
    if (AGroupNode is TSvgDocumentNode) and (AGroupNode <> FDocumentRoot) then
    begin

      DocNode := TSvgDocumentNode(AGroupNode);

      DocW := DocNode.GetSizePx(DocNode.Width, FViewportRect.Width);
      DocH := DocNode.GetSizePx(DocNode.Height, FViewportRect.Height);
      DocX := DocNode.GetSizePx(DocNode.X, FViewportRect.Width);
      DocY := DocNode.GetSizePx(DocNode.Y, FViewportRect.Height);

      DocTargetRect := FloatRect(DocX, DocY, DocX + DocW, DocY + DocH);

      DocViewBox := DocNode.ViewBox;
      if not DocViewBox.IsValid then
      begin
        if (DocW > 0) and (DocH > 0) then
          DocViewBox := TSvgViewBox.Create(0, 0, DocW, DocH)
        else
          DocViewBox := TSvgViewBox.Create(0, 0, FViewportRect.Width, FViewportRect.Height);
      end;

      DocVpMat := DocViewBox.GetTransform(DocTargetRect, DocNode.PreserveAspectRatio);

      SavedViewport := FViewportRect;
      FViewportRect := FloatRect(DocViewBox.X, DocViewBox.Y, DocViewBox.X + DocViewBox.Width, DocViewBox.Y + DocViewBox.Height);
      try
        FTransformation.Push;
        SavedClipRect := ATargetSurface.ClipRect;
        try
          // Clip nested <svg> document viewport if overflow <> ofVisible.
          // Bounding box must be transformed to screen coordinates using parent transformation
          // prior to applying the inner viewBox transform matrix (DocVpMat).
          if (DocNode.Overflow <> ofVisible) then
          begin
            DocTargetRect := DocNode.GetClipRect(DocTargetRect);
            if (DocTargetRect.IsEmpty) then
              Exit;
            TransformedRect := FTransformation.GetTransformedBounds(DocTargetRect);
            ClipRect := MakeRect(TransformedRect, rrOutside);
            GR32.IntersectRect(ClipRect, ATargetSurface.ClipRect, ClipRect);
            ATargetSurface.ClipRect := ClipRect;
          end;

          ApplyMatrix(DocVpMat);

          DoRenderChildren(ATargetSurface, DocNode);

        finally
          ATargetSurface.ClipRect := SavedClipRect;
          FTransformation.Pop;
        end;
      finally
        FViewportRect := SavedViewport;
      end;

    end else
    if AGroupNode is TSvgSwitchNode then
    begin

      if (TSvgSwitchNode(AGroupNode).SelectedChild <> nil) then
        RenderNode(ATargetSurface, TSvgSwitchNode(AGroupNode).SelectedChild);

    end else
      DoRenderChildren(ATargetSurface, AGroupNode);
  end;

begin
  // Note: Offscreen compositing (clip-path, mask, opacity, isolation,
  // enable-background, and blend mode) is handled uniformly by RenderNode
  // before dispatching to RenderNodeContent -> RenderGroupNode.
  if (AGroupNode = nil) or AGroupNode.IsDisplayNone or (not AGroupNode.PassesConditionalProcessing) then
    Exit;

  if (ATarget = nil) then
    Exit;

  RenderChildren(ATarget);
end;

procedure TSvgRenderer.VerticalBlur32(ASource, ADest: TCustomBitmap32; ARadius: TFloat);
var
  TransposedSrc, TransposedDst: TCustomBitmap32;
begin
  if (ASource = nil) or (ADest = nil) then
    Exit;

  if (ARadius < Blur32MinRadius) then
  begin
    ASource.CopyMapTo(ADest);
    Exit;
  end;

  TransposedSrc := GetOffscreenBitmap(ASource.Height, ASource.Width, False);
  TransposedDst := GetOffscreenBitmap(ASource.Height, ASource.Width, False);
  try
    Transpose32(ASource.Bits, TransposedSrc.Bits, ASource.Width, ASource.Height);
    HorizontalBlur32(TransposedSrc, TransposedDst, ARadius);
    Transpose32(TransposedDst.Bits, ADest.Bits, TransposedDst.Width, TransposedDst.Height);
  finally
    ReleaseOffscreenBitmap(TransposedSrc);
    ReleaseOffscreenBitmap(TransposedDst);
  end;
end;
//------------------------------------------------------------------------------

function TSvgRenderer.CanUseScreenSpaceFilter(AFilterNode: TSvgFilterNode; ANode: TSvgNode; const TotalMat: TFloatMatrixHelper;
  const NodeBounds, UserFilterRegionRect: TFloatRect; out BlurMarginLocal: Single): Boolean;
var
  Node: TSvgNode;
  BlurNode: TSvgFeGaussianBlurNode;
  PrimitiveCount: Integer;
  Scale, StdDevX, StdDevY, MaxStdDev, RadiusX, RadiusY: Single;
  EffectiveLocalBounds: TFloatRect;
  PathNode: TSvgPathNode;
  StrokeWidth: Single;
  StrokeColor: TSvgColor;
  HasStroke: Boolean;
begin
  Result := False;
  BlurMarginLocal := 0.0;

  // 1. Exclude elements with clip-path or mask to avoid altering post-filter transform semantics.
  if (ANode.HasClipPath) or (ANode.ResolvedMask <> nil) then
    Exit;

  // 2. Transform must be a similarity transform (uniform scale + rotation/reflection + translation,
  //    with zero shear and zero anisotropic scale) so an isotropic Gaussian kernel is invariant.
  if not TotalMat.IsSimilarity then
    Exit;

  // 3. Restrict to primitiveUnits="userSpaceOnUse" (for objectBoundingBox, stdDeviation scales
  //    independently by BBoxWidth and BBoxHeight).
  if (AFilterNode.PrimitiveUnits <> guUserSpaceOnUse) then
    Exit;

  // 4. Filter primitive graph must contain exactly one TSvgFeGaussianBlurNode child.
  BlurNode := nil;
  PrimitiveCount := 0;
  for Node in AFilterNode.Children do
  begin
    if not (Node is TSvgFilterPrimitiveNode) then
      Continue;

    Inc(PrimitiveCount);
    if (PrimitiveCount > 1) or not (Node is TSvgFeGaussianBlurNode) then
      Exit;

    BlurNode := TSvgFeGaussianBlurNode(Node);
  end;

  if (BlurNode = nil) then
    Exit;

  // Input must be SourceGraphic (default) and no explicit primitive subregion overrides
  // (a rotated primitive subregion rectangle would clip at an angle).
  if (BlurNode.ResolvedIn1.Kind <> fikSourceGraphic) then
    Exit;

  if ([fppX, fppY, fppWidth, fppHeight] * BlurNode.Specified <> []) then
    Exit;

  // Blur must be isotropic (or below the minimum blur radius in both axes).
  Scale := TotalMat.GetScale;
  if (Scale <= 1e-6) then
    Exit;

  StdDevX := BlurNode.StdDeviationX;
  StdDevY := BlurNode.StdDeviationY;
  RadiusX := StdDevX * GaussianSigmaToRadius * Scale;
  RadiusY := StdDevY * GaussianSigmaToRadius * Scale;

  if (Abs(StdDevX - StdDevY) >= 1e-4) and not ((RadiusX < Blur32MinRadius) and (RadiusY < Blur32MinRadius)) then
    Exit;

  // 5. Filter region clipping safety check (W3C SVG 1.1 §15.5):
  //    Verify that the element's local bounds (including stroke) inflated by the Gaussian blur
  //    kernel support lie entirely inside UserFilterRegionRect, so the rotated filter region
  //    never clips the blurred output.
  EffectiveLocalBounds := NodeBounds;
  if (ANode is TSvgPathNode) then
  begin
    PathNode := TSvgPathNode(ANode);
    StrokeWidth := PathNode.GetSizePx(PathNode.Stroke.Width, FViewportRect.Width);
    if (PathNode.Stroke.ResolvedPaintServer = nil) then
      StrokeColor := GetEffectiveColor(PathNode, PathNode.Stroke.Color, tcStroke)
    else
      StrokeColor := TSvgColor.Unset;
    HasStroke := (StrokeWidth > 0) and ((PathNode.Stroke.ResolvedPaintServer <> nil) or (StrokeColor.IsVisible));

    if HasStroke then
    begin
      StrokeWidth := StrokeWidth * 0.5;
      if (PathNode.Stroke.JoinStyle in [sjsMiter, sjsArcs]) then
        StrokeWidth := StrokeWidth * Max(1.0, PathNode.Stroke.MiterLimit);

      GR32.InflateRect(EffectiveLocalBounds, StrokeWidth, StrokeWidth);
    end;
  end;

  if (RadiusX < Blur32MinRadius) and (RadiusY < Blur32MinRadius) then
    BlurMarginLocal := 0.0
  else
  begin
    MaxStdDev := Max(StdDevX, StdDevY);
    BlurMarginLocal := Min(100.0 / Scale, MaxStdDev * GaussianSigmaToRadius);
  end;

  Result :=
    (EffectiveLocalBounds.Left - BlurMarginLocal >= UserFilterRegionRect.Left) and
    (EffectiveLocalBounds.Top - BlurMarginLocal >= UserFilterRegionRect.Top) and
    (EffectiveLocalBounds.Right + BlurMarginLocal <= UserFilterRegionRect.Right) and
    (EffectiveLocalBounds.Bottom + BlurMarginLocal <= UserFilterRegionRect.Bottom);
end;

procedure TSvgRenderer.RenderFilter(ATarget: TCustomBitmap32; AFilterNode: TSvgFilterNode; ANode: TSvgNode);
var
  FilterContext: TFilterContext;
  i, Count: Integer;
  Node, SavedFilteredNode: TSvgNode;
  SourceBounds, FilterBounds, FilterRegionRect, TargetWorldBounds, VisibleROI, RequiredInputRect: TFloatRect;
  PathNode: TSvgPathNode;
  TransformedPoints, StrokePoints: TArrayOfArrayOfFloatPoint;
  PolyClosed: TArray<boolean>;
  StrokeWidth, BBoxWidth, BBoxHeight: Single;
  FilterRegionWidth, FilterRegionHeight: Single;
  NodeBounds, UserFilterRegionRect: TFloatRect;
  OrigNodeBoundsEmpty: Boolean;
  BlurMarginLocal: Single;
  Pts: array[0..3] of TFloatPoint;
  StrokeColor: TSvgColor;
  HasStroke: boolean;
  FilterNode: TSvgFilterPrimitiveNode;
  FilterRenderer: TFilterRendererClass;
  PrimRect: TFloatRect;
  SpecifiedROI, SaveTargetClipRect, DestClip, FilterClipRect, TargetDestRect: TRect;
  IsAxisAligned: Boolean;
  TotalMat, CompositeMat: TFloatMatrixHelper;
  InvMat: TFloatMatrix;
  S_local, OneOverS_local: Single;
  AffineTransform: TAffineTransformation;
  DestBounds: TFloatRect;
  FilterScaleFactor: Single;
begin
  if (AFilterNode = nil) or (ANode = nil) or (ATarget = nil) then
    Exit;

  FilterContext := TFilterContext.Init(Self, ATarget, ANode);
  FilterContext.OffscreenOffset := FOffscreenOffset;

  TotalMat.Matrix := Mult(FTransformation.Matrix, ANode.Transform);
  OneOverS_local := 1.0;
  FilterScaleFactor := 1.0;

  // Calculate local-space object bounds and filter region defined on AFilterNode
  // (x, y, width, height, filterUnits) upfront so non-axis-aligned similarity transforms
  // can be checked for the screen-space isotropic feGaussianBlur fast path.
  //
  // Fallback for empty or degenerate group bounding boxes;
  // If GetObjectBoundingBox returns empty/inverted bounds,
  // we fall back to the target canvas/viewport dimensions,
  // ensuring offscreen surfaces are allocated properly
  // rather than disappearing.
  // See identical logic in TSvgRenderer.RenderNode & TSvgRenderer.RenderGroupNode
  // Use GetNodeObjectBoundingBox so <text> (and groups containing <text>) use
  // measured typographic font bounds instead of the parser's heuristic estimate.
  NodeBounds := GetNodeObjectBoundingBox(ANode);
  OrigNodeBoundsEmpty := NodeBounds.IsEmpty;
  if (OrigNodeBoundsEmpty) then
    NodeBounds := FViewportRect;

  BBoxWidth := NodeBounds.Right - NodeBounds.Left;
  BBoxHeight := NodeBounds.Bottom - NodeBounds.Top;
  // We have already handled these cases above, but whatever
  if BBoxWidth <= 0 then BBoxWidth := 1.0;
  if BBoxHeight <= 0 then BBoxHeight := 1.0;

  if AFilterNode.FilterUnits = guObjectBoundingBox then
  begin
    // Note: Value returned by ToPixels is always treated as a factor
    UserFilterRegionRect.Left := NodeBounds.Left + AFilterNode.GetSizePx(AFilterNode.X, 1.0) * BBoxWidth;
    UserFilterRegionRect.Top := NodeBounds.Top + AFilterNode.GetSizePx(AFilterNode.Y, 1.0) * BBoxHeight;
    UserFilterRegionRect.Right := UserFilterRegionRect.Left + AFilterNode.GetSizePx(AFilterNode.Width, 1.0) * BBoxWidth;
    UserFilterRegionRect.Bottom := UserFilterRegionRect.Top + AFilterNode.GetSizePx(AFilterNode.Height, 1.0) * BBoxHeight;
  end else
  begin
    UserFilterRegionRect.Left := AFilterNode.GetSizePx(AFilterNode.X, FViewportRect.Width);
    UserFilterRegionRect.Top := AFilterNode.GetSizePx(AFilterNode.Y, FViewportRect.Height);
    UserFilterRegionRect.Right := UserFilterRegionRect.Left + AFilterNode.GetSizePx(AFilterNode.Width, FViewportRect.Width);
    UserFilterRegionRect.Bottom := UserFilterRegionRect.Top + AFilterNode.GetSizePx(AFilterNode.Height, FViewportRect.Height);
  end;

  IsAxisAligned := TotalMat.IsAxisAligned;
  if (not IsAxisAligned) and (not OrigNodeBoundsEmpty) then
    IsAxisAligned := CanUseScreenSpaceFilter(AFilterNode, ANode, TotalMat, NodeBounds, UserFilterRegionRect, BlurMarginLocal);

  FTransformation.Push;
  try
    if IsAxisAligned then
    begin
      ApplyMatrix(ANode.Transform);
      FilterContext.Scale := TFloatMatrixHelper(FTransformation.Matrix).GetScale;
    end else
    begin
      S_local := TotalMat.GetScale;
      if S_local <= 0 then
        S_local := 1.0
      else
        OneOverS_local := 1 / S_local;
      FTransformation.Clear;
      FTransformation.Scale(S_local, S_local);
      FilterContext.Scale := S_local;
    end;

    // 1. Calculate source bounds in screen/target space at full resolution.

    if (ANode is TSvgPathNode) and (OrigNodeBoundsEmpty) then
    begin
      // Degenerate/1D path (e.g. horizontal/vertical line) or empty path:
      // flatten to obtain exact bounds before applying stroke inflation.
      PathNode := TSvgPathNode(ANode);
      TransformedPoints := PathNode.GetPathData(FViewportRect, FTransformation, PolyClosed);

      if Length(TransformedPoints) > 0 then
        SourceBounds := PolyPolygonBounds(TransformedPoints)
      else
        SourceBounds := FloatRect(0, 0, 0, 0);
    end else
    if (OrigNodeBoundsEmpty) then
      SourceBounds := FloatRect(0, 0, 0, 0)
    else
    begin
      // Transform cached local-space object bounds to world/screen space.
      // Avoids redundantly flattening TSvgPathNode Beziers twice (once for ROI
      // bounds here and again inside RenderNodeContent).
      Pts[0] := FTransformation.Transform(FloatPoint(NodeBounds.Left, NodeBounds.Top));
      Pts[1] := FTransformation.Transform(FloatPoint(NodeBounds.Right, NodeBounds.Top));
      Pts[2] := FTransformation.Transform(FloatPoint(NodeBounds.Right, NodeBounds.Bottom));
      Pts[3] := FTransformation.Transform(FloatPoint(NodeBounds.Left, NodeBounds.Bottom));

      SourceBounds := FloatRect(Pts[0].X, Pts[0].Y, Pts[0].X, Pts[0].Y);
      for i := 1 to 3 do
      begin
        if (Pts[i].X < SourceBounds.Left) then SourceBounds.Left := Pts[i].X;
        if (Pts[i].X > SourceBounds.Right) then SourceBounds.Right := Pts[i].X;
        if (Pts[i].Y < SourceBounds.Top) then SourceBounds.Top := Pts[i].Y;
        if (Pts[i].Y > SourceBounds.Bottom) then SourceBounds.Bottom := Pts[i].Y;
      end;
    end;

    if (ANode is TSvgPathNode) and (not SourceBounds.IsEmpty or (OrigNodeBoundsEmpty and (Length(TransformedPoints) > 0))) then
    begin
      PathNode := TSvgPathNode(ANode);
      StrokePoints := nil;
      StrokeWidth := PathNode.GetSizePx(PathNode.Stroke.Width, FViewportRect.Width);
      if (PathNode.Stroke.ResolvedPaintServer = nil) then
        StrokeColor := GetEffectiveColor(PathNode, PathNode.Stroke.Color, tcStroke)
      else
        StrokeColor := TSvgColor.Unset;
      HasStroke := (StrokeWidth > 0) and ((PathNode.Stroke.ResolvedPaintServer <> nil) or (StrokeColor.IsVisible));

      if (HasStroke) then
      begin
        // Calculate how far beyond the polygon bounding box the stroke will potentially extend
        StrokeWidth := StrokeWidth * FilterContext.Scale * 0.5;

        if (PathNode.Stroke.JoinStyle in [sjsMiter, sjsArcs]) then
          StrokeWidth := StrokeWidth * Max(1.0, PathNode.Stroke.MiterLimit);

        GR32.InflateRect(SourceBounds, StrokeWidth, StrokeWidth);
      end;
    end;

    FilterContext.NodeBounds := NodeBounds;
    FilterContext.BBoxWidth := BBoxWidth;
    FilterContext.BBoxHeight := BBoxHeight;
    FilterContext.PrimitiveUnits := AFilterNode.PrimitiveUnits;

    FilterRegionRect := UserFilterRegionRect;

    // Transform FilterRegionRect to world/screen space
    Pts[0] := FTransformation.Transform(FloatPoint(FilterRegionRect.Left, FilterRegionRect.Top));
    Pts[1] := FTransformation.Transform(FloatPoint(FilterRegionRect.Right, FilterRegionRect.Top));
    Pts[2] := FTransformation.Transform(FloatPoint(FilterRegionRect.Right, FilterRegionRect.Bottom));
    Pts[3] := FTransformation.Transform(FloatPoint(FilterRegionRect.Left, FilterRegionRect.Bottom));

    FilterRegionRect := FloatRect(Pts[0].X, Pts[0].Y, Pts[0].X, Pts[0].Y);
    for i := 1 to 3 do
    begin
      if (Pts[i].X < FilterRegionRect.Left) then FilterRegionRect.Left := Pts[i].X;
      if (Pts[i].X > FilterRegionRect.Right) then FilterRegionRect.Right := Pts[i].X;
      if (Pts[i].Y < FilterRegionRect.Top) then FilterRegionRect.Top := Pts[i].Y;
      if (Pts[i].Y > FilterRegionRect.Bottom) then FilterRegionRect.Bottom := Pts[i].Y;
    end;

    // If SourceBounds is empty or degenerate (such as when rendering an empty <g filter="..."/> container element),
    // fall back SourceBounds to FilterRegionRect so generator primitives (feFlood, feTurbulence, feTile)
    // or empty element filters render across the filter region.
    if (SourceBounds.IsEmpty) then
      SourceBounds := FilterRegionRect;

    FilterBounds := SourceBounds;

    // 2. Calculate filter-dependent directional margins (e.g. Gaussian blur radius, offset dx/dy)
    // and adjust FilterBounds output rectangle
    for Node in AFilterNode.Children do
    begin
      if not (Node is TSvgFilterPrimitiveNode) then
        Continue;

      FilterNode := TSvgFilterPrimitiveNode(Node);
      FilterRenderer := TFilterRendererClass(FilterNode.GetRenderClass);

      if (FilterRenderer <> nil) then
      begin
        FilterRenderer.AdjustOutputRect(FilterNode, FilterContext, FilterBounds);

        if FilterRenderer.DefaultSubregionIsFilterRegion then
        begin
          if not ([fppX, fppY, fppWidth, fppHeight] <= FilterNode.Specified) then
            GR32.UnionRect(FilterBounds, FilterBounds, FilterRegionRect);
        end;

        if (FilterNode.Specified <> []) then
        begin
          FilterRegionWidth := UserFilterRegionRect.Right - UserFilterRegionRect.Left;
          FilterRegionHeight := UserFilterRegionRect.Bottom - UserFilterRegionRect.Top;

          // --- Resolve X / Left ---
          if fppX in FilterNode.Specified then
          begin
            if (AFilterNode.PrimitiveUnits = guObjectBoundingBox) then
              PrimRect.Left := NodeBounds.Left + FilterNode.GetSizePx(FilterNode.X, 1.0) * BBoxWidth
            else
              PrimRect.Left := FilterNode.GetSizePx(FilterNode.X, FViewportRect.Width);
          end else
            PrimRect.Left := UserFilterRegionRect.Left;

          // --- Resolve Y / Top ---
          if fppY in FilterNode.Specified then
          begin
            if (AFilterNode.PrimitiveUnits = guObjectBoundingBox) then
              PrimRect.Top := NodeBounds.Top + FilterNode.GetSizePx(FilterNode.Y, 1.0) * BBoxHeight
            else
              PrimRect.Top := FilterNode.GetSizePx(FilterNode.Y, FViewportRect.Height);
          end else
            PrimRect.Top := UserFilterRegionRect.Top;

          // --- Resolve Width / Right ---
          if fppWidth in FilterNode.Specified then
          begin
            if (AFilterNode.PrimitiveUnits = guObjectBoundingBox) then
              PrimRect.Right := PrimRect.Left + FilterNode.GetSizePx(FilterNode.Width, 1.0) * BBoxWidth
            else
              PrimRect.Right := PrimRect.Left + FilterNode.GetSizePx(FilterNode.Width, FViewportRect.Width);
          end else
            PrimRect.Right := PrimRect.Left + FilterRegionWidth;

          // --- Resolve Height / Bottom ---
          if fppHeight in FilterNode.Specified then
          begin
            if (AFilterNode.PrimitiveUnits = guObjectBoundingBox) then
              PrimRect.Bottom := PrimRect.Top + FilterNode.GetSizePx(FilterNode.Height, 1.0) * BBoxHeight
            else
              PrimRect.Bottom := PrimRect.Top + FilterNode.GetSizePx(FilterNode.Height, FViewportRect.Height);
          end else
            PrimRect.Bottom := PrimRect.Top + FilterRegionHeight;

          // Transform PrimRect to world/screen space
          Pts[0] := FTransformation.Transform(FloatPoint(PrimRect.Left, PrimRect.Top));
          Pts[1] := FTransformation.Transform(FloatPoint(PrimRect.Right, PrimRect.Top));
          Pts[2] := FTransformation.Transform(FloatPoint(PrimRect.Right, PrimRect.Bottom));
          Pts[3] := FTransformation.Transform(FloatPoint(PrimRect.Left, PrimRect.Bottom));

          PrimRect := FloatRect(Pts[0].X, Pts[0].Y, Pts[0].X, Pts[0].Y);
          for i := 1 to 3 do
          begin
            if (Pts[i].X < PrimRect.Left) then PrimRect.Left := Pts[i].X;
            if (Pts[i].X > PrimRect.Right) then PrimRect.Right := Pts[i].X;
            if (Pts[i].Y < PrimRect.Top) then PrimRect.Top := Pts[i].Y;
            if (Pts[i].Y > PrimRect.Bottom) then PrimRect.Bottom := Pts[i].Y;
          end;

          GR32.UnionRect(FilterBounds, FilterBounds, PrimRect);
        end;
      end;
    end;

    // 3. Clip FilterBounds to FilterRegionRect to determine total Filter ROI

    if FilterBounds.Left < FilterRegionRect.Left then FilterBounds.Left := FilterRegionRect.Left;
    if FilterBounds.Top < FilterRegionRect.Top then FilterBounds.Top := FilterRegionRect.Top;
    if FilterBounds.Right > FilterRegionRect.Right then FilterBounds.Right := FilterRegionRect.Right;
    if FilterBounds.Bottom > FilterRegionRect.Bottom then FilterBounds.Bottom := FilterRegionRect.Bottom;

    if (FilterBounds.IsEmpty) then
      Exit;

    // Clip FilterBounds to visible viewport ATarget.ClipRect (both axis-aligned and non-axis-aligned)
    // to bound offscreen surface allocations strictly to the visible area.
    if IsAxisAligned then
    begin
      if not GR32.IntersectRect(VisibleROI, FilterBounds, FloatRect(ATarget.ClipRect)) then
        Exit;
    end else
    begin
      // For non-axis-aligned filters (e.g. rotate/skew), transform ATarget.ClipRect from screen space
      // back into local filter user space (where FTransformation = Scale(S_local, S_local)) and clip FilterBounds.
      CompositeMat.Matrix := IdentityMatrix;
      CompositeMat.Scale(OneOverS_local, OneOverS_local);
      CompositeMat := CompositeMat * TotalMat;

      if CompositeMat.Determinant <> 0 then
      begin
        InvMat := CompositeMat.Matrix;
        GR32_Transforms.Invert(InvMat);

        AffineTransform := TAffineTransformation.Create;
        try
          AffineTransform.Clear(InvMat);
          DestBounds := AffineTransform.GetTransformedBounds(FloatRect(ATarget.ClipRect));
          if not GR32.IntersectRect(VisibleROI, FilterBounds, DestBounds) then
            Exit;
        finally
          AffineTransform.Free;
        end;
      end else
        Exit;
    end;

    // Use AdjustInputRect across filter primitives to determine what source pixels outside VisibleROI
    // are required by primitives (e.g., feOffset, feGaussianBlur) to produce the visible output.
    // Constrain the resulting filter bounds strictly to RequiredInputRect intersected with FilterRegionRect,
    // ensuring offscreen surfaces remain bounded to the visible viewport plus filter reach on zoom.
    RequiredInputRect := VisibleROI;
    for Node in AFilterNode.Children do
    begin
      if not (Node is TSvgFilterPrimitiveNode) then
        Continue;

      FilterNode := TSvgFilterPrimitiveNode(Node);
      FilterRenderer := TFilterRendererClass(FilterNode.GetRenderClass);
      if (FilterRenderer <> nil) then
        FilterRenderer.AdjustInputRect(FilterNode, FilterContext, RequiredInputRect);
    end;

    GR32.UnionRect(FilterBounds, VisibleROI, RequiredInputRect);
    GR32.IntersectRect(FilterBounds, FilterBounds, FilterRegionRect);

    if (FilterBounds.IsEmpty) then
      Exit;

    FilterContext.ROI := MakeRect(FilterBounds, rrOutside);

    // Protect against too large subregions -> Exception when allocating surface bitmaps
    if (Int64(FilterContext.ROI.Width) * Int64(FilterContext.ROI.Height) > TCustomBitmap32.MaxPixelCount) then
      exit;

    // Verify whether the filter ROI is visible on screen before surface allocation.
    if IsAxisAligned then
    begin
      if not GR32.IntersectRect(FilterContext.ROI, ATarget.ClipRect) then
        Exit;
    end;

    // Clamped Resolution Filter Processing
    // When the required filter surface exceeds MaxFilterDimension (1024), clamp the filter rendering scale
    // proportionally. Re-scale FTransformation, FilterContext.Scale, FilterContext.ROI, and coordinate
    // offsets so that SourceGraphic and all intermediate primitive surfaces (feImage, feDisplacementMap, etc.)
    // are allocated and processed strictly within the budget, preventing OOM and discrete 8-bit quantization aliasing.
    if (FilterContext.ROI.Width > FMaxFilterDimension) or (FilterContext.ROI.Height > FMaxFilterDimension) then
    begin
      FilterScaleFactor := FMaxFilterDimension / Max(FilterContext.ROI.Width, FilterContext.ROI.Height);
      FilterContext.Scale := FilterContext.Scale * FilterScaleFactor;

      FTransformation.Scale(FilterScaleFactor, FilterScaleFactor);

      // Re-scale FilterContext.ROI to the clamped dimensions
      FilterContext.ROI := Rect(
        Round(FilterContext.ROI.Left * FilterScaleFactor),
        Round(FilterContext.ROI.Top * FilterScaleFactor),
        Round(FilterContext.ROI.Left * FilterScaleFactor) + Max(2, Round(FilterContext.ROI.Width * FilterScaleFactor)),
        Round(FilterContext.ROI.Top * FilterScaleFactor) + Max(2, Round(FilterContext.ROI.Height * FilterScaleFactor))
      );
    end;

    // 4. Allocate intermediate filter surfaces constrained to the ROI dimensions in full screen resolution
    FilterContext.SourceGraphic.Bitmap := GetOffscreenBitmap(FilterContext.ROI.Width, FilterContext.ROI.Height, True);
    try

      // Render element into SourceGraphic in ROI coordinate space.
      // Track FFilteredNode := ANode so child rendering methods bypass ANode's own
      // clip-path, mask, opacity, and mix-blend-mode when generating SourceGraphic.
      // Track FOffscreenOffset so child elements, gradients, and patterns map to the clipped surface.
      FTransformation.Push;
      SavedFilteredNode := FFilteredNode;
      FFilteredNode := ANode;
      Inc(FOffscreenOffset.X, FilterContext.ROI.Left);
      Inc(FOffscreenOffset.Y, FilterContext.ROI.Top);
      try
        FTransformation.Translate(-FilterContext.ROI.Left, -FilterContext.ROI.Top);

        RenderNodeContent(FilterContext.SourceGraphic.Bitmap, ANode);
      finally
        Dec(FOffscreenOffset.X, FilterContext.ROI.Left);
        Dec(FOffscreenOffset.Y, FilterContext.ROI.Top);
        FFilteredNode := SavedFilteredNode;
        FTransformation.Pop;
      end;

      FilterContext.SourceGraphic.Region := Rect(0, 0, FilterContext.ROI.Width, FilterContext.ROI.Height);

      FilterContext.CurrentSurface := FilterContext.SourceGraphic;
      FilterContext.UnnamedSurface := nil; // Indicates that CurrentSurface's ownership is outside the filter loop

      // Count number of named surfaces so we can preallocate the surface array
      Count := 0;
      for Node in AFilterNode.Children do
        if (Node is TSvgFilterPrimitiveNode) and TSvgFilterPrimitiveNode(Node).IsReferenceTarget then
          Inc(Count);
      SetLength(FilterContext.NamedSurfaces, Count);
      Count := 0;

      // 5. Process filter primitive nodes sequentially on ROI surfaces
      for Node in AFilterNode.Children do
      begin
        if not (Node is TSvgFilterPrimitiveNode) then
          Continue;

        FilterNode := TSvgFilterPrimitiveNode(Node);

        // Get the renderer that handles the filter node
        FilterRenderer := TFilterRendererClass(FilterNode.GetRenderClass);

        // Calculate primitive subregion bounds (x, y, width, height) per
        // W3C SVG 1.1 Specification §15.5 and W3C Filter Effects Module Level 1 §7.1.
        //
        // - For primitiveUnits="objectBoundingBox", lengths evaluate relative
        //   to the target element bounding box (BBoxWidth, BBoxHeight).
        //   A percentage value like 120% means 1.2*Value and a unitless value
        //   like 1.2 also means 1.2*Value.
        //
        // - For primitiveUnits="userSpaceOnUse", percentage lengths (including
        //   defaults 0%, 0%, 100%, 100%) evaluate relative to the filter
        //   region bounds (UserFilterRegionRect), while absolute lengths
        //   express user-space coordinates.
        //
        // - For omitted subregion attributes (fppX, fppY, fppWidth, fppHeight
        //   not in FilterNode.Specified):
        //
        //   1) Generator and tile primitives (where FilterRenderer's
        //      DefaultSubregionIsFilterRegion = True, e.g. feTile, feFlood,
        //      feTurbulence, feImage), default omitted dimensions to (0%, 0%,
        //      100%, 100%) of the filter region (full ROI).
        //
        //   2) Other primitives default omitted dimensions to the bounding
        //      union of their input surface region(s).
        //

        if (FilterRenderer <> nil) then
        begin
          FilterContext.CurrentSubregion := FilterRenderer.GetRoiRect(FilterNode, FilterContext);

          if (FilterContext.CurrentSubregion.IsEmpty) then
          begin
            if (FilterContext.CurrentSurface.Bitmap <> FilterContext.SourceGraphic.Bitmap) then
            begin
              FilterContext.CurrentSurface := TSurface.Empty;
              ReleaseOffscreenBitmap(FilterContext.UnnamedSurface);
            end;
            FilterRenderer := nil;
          end else
          begin
            // 1. Resolve user-space / objectBoundingBox coordinates upfront for specified dimensions
            FilterRegionWidth := UserFilterRegionRect.Right - UserFilterRegionRect.Left;
            FilterRegionHeight := UserFilterRegionRect.Bottom - UserFilterRegionRect.Top;

            // --- Resolve X / Left ---
            if fppX in FilterNode.Specified then
            begin
              if (AFilterNode.PrimitiveUnits = guObjectBoundingBox) then
                PrimRect.Left := NodeBounds.Left + FilterNode.GetSizePx(FilterNode.X, 1.0) * BBoxWidth
              else
                PrimRect.Left := FilterNode.GetSizePx(FilterNode.X, FViewportRect.Width);
            end else
              // Un-specified: Left will be inherited from RefRoiRect.Left after transformation
              PrimRect.Left := UserFilterRegionRect.Left;

            // --- Resolve Y / Top ---
            if fppY in FilterNode.Specified then
            begin
              if (AFilterNode.PrimitiveUnits = guObjectBoundingBox) then
                PrimRect.Top := NodeBounds.Top + FilterNode.GetSizePx(FilterNode.Y, 1.0) * BBoxHeight
              else
                PrimRect.Top := FilterNode.GetSizePx(FilterNode.Y, FViewportRect.Height);
            end else
              // Un-specified: Top will be inherited from RefRoiRect.Top after transformation
              PrimRect.Top := UserFilterRegionRect.Top;

            // --- Resolve Width / Right ---
            if fppWidth in FilterNode.Specified then
            begin
              if (AFilterNode.PrimitiveUnits = guObjectBoundingBox) then
                PrimRect.Right := PrimRect.Left + FilterNode.GetSizePx(FilterNode.Width, 1.0) * BBoxWidth
              else
                PrimRect.Right := PrimRect.Left + FilterNode.GetSizePx(FilterNode.Width, FViewportRect.Width);
            end else
              PrimRect.Right := PrimRect.Left + FilterRegionWidth;

            // --- Resolve Height / Bottom ---
            if fppHeight in FilterNode.Specified then
            begin
              if (AFilterNode.PrimitiveUnits = guObjectBoundingBox) then
                PrimRect.Bottom := PrimRect.Top + FilterNode.GetSizePx(FilterNode.Height, 1.0) * BBoxHeight
              else
                PrimRect.Bottom := PrimRect.Top + FilterNode.GetSizePx(FilterNode.Height, FViewportRect.Height);
            end else
              PrimRect.Bottom := PrimRect.Top + FilterRegionHeight;
          end;
        end;

        if (FilterRenderer <> nil) then
        begin

          // 2. Transform PrimRect to world/screen space and clip to FilterRegionRect
          Pts[0] := FTransformation.Transform(FloatPoint(PrimRect.Left, PrimRect.Top));
          Pts[1] := FTransformation.Transform(FloatPoint(PrimRect.Right, PrimRect.Top));
          Pts[2] := FTransformation.Transform(FloatPoint(PrimRect.Right, PrimRect.Bottom));
          Pts[3] := FTransformation.Transform(FloatPoint(PrimRect.Left, PrimRect.Bottom));

          PrimRect := FloatRect(Pts[0].X, Pts[0].Y, Pts[0].X, Pts[0].Y);
          for i := 1 to 3 do
          begin
            if (Pts[i].X < PrimRect.Left) then PrimRect.Left := Pts[i].X;
            if (Pts[i].X > PrimRect.Right) then PrimRect.Right := Pts[i].X;
            if (Pts[i].Y < PrimRect.Top) then PrimRect.Top := Pts[i].Y;
            if (Pts[i].Y > PrimRect.Bottom) then PrimRect.Bottom := Pts[i].Y;
          end;

          // Convert PrimRect to ROI-relative integer TRect
          SpecifiedROI := MakeRect(FloatRect(
            PrimRect.Left - FilterContext.ROI.Left,
            PrimRect.Top - FilterContext.ROI.Top,
            PrimRect.Right - FilterContext.ROI.Left,
            PrimRect.Bottom - FilterContext.ROI.Top), rrOutside);

          // 3. Combine specified dimensions with CurrentSubregion fallback
          // Per W3C SVG 1.1 §15.5 ("Filter primitive subregion"):
          // For primitives whose default subregion is the filter region (DefaultSubregionIsFilterRegion = True,
          // such as feImage, feFlood, feTile, feTurbulence), omitted subregion dimensions default to
          // 0%, 0%, 100%, 100% of the filter region. For other primitives, omitted dimensions
          // default to the bounding union of their input surface region(s).
          // To prevent excessive bitmap allocations on high zoom, full-region surfaces are constrained
          // to local ROI bounds (0, 0, ROI.Width, ROI.Height) while FullPrimitiveSubregion records the
          // unconstrained subregion for primitives that scale external content (such as feImage).
          if FilterRenderer.DefaultSubregionIsFilterRegion then
          begin
            FilterContext.FullPrimitiveSubregion := SpecifiedROI;

            if FilterNode.Specified <> [] then
            begin
              FilterContext.CurrentSubregion := SpecifiedROI;

              if (fppWidth in FilterNode.Specified) and not (fppX in FilterNode.Specified) then
                FilterContext.CurrentSubregion.Right := FilterContext.CurrentSubregion.Left + SpecifiedROI.Width;

              if (fppHeight in FilterNode.Specified) and not (fppY in FilterNode.Specified) then
                FilterContext.CurrentSubregion.Bottom := FilterContext.CurrentSubregion.Top + SpecifiedROI.Height;
            end else
            begin
              FilterContext.CurrentSubregion := Rect(0, 0, FilterContext.ROI.Width, FilterContext.ROI.Height);
            end;
          end else
          begin
            if fppX in FilterNode.Specified then
            begin
              FilterContext.CurrentSubregion.Left := SpecifiedROI.Left;
              FilterContext.CurrentSubregion.Right := SpecifiedROI.Right;
            end else
            if fppWidth in FilterNode.Specified then
            begin
              FilterContext.CurrentSubregion.Right := FilterContext.CurrentSubregion.Left + SpecifiedROI.Width;
            end;

            if fppY in FilterNode.Specified then
            begin
              FilterContext.CurrentSubregion.Top := SpecifiedROI.Top;
              FilterContext.CurrentSubregion.Bottom := SpecifiedROI.Bottom;
            end else
            if fppHeight in FilterNode.Specified then
            begin
              FilterContext.CurrentSubregion.Bottom := FilterContext.CurrentSubregion.Top + SpecifiedROI.Height;
            end;

            FilterContext.FullPrimitiveSubregion := FilterContext.CurrentSubregion;
          end;

          // Filter primitive subregions define intermediate boundaries for primitive operations.
          // Intermediate primitive subregions must not be clipped against the visible canvas viewport,
          // as intermediate results may lie partially or fully outside the viewport while still being
          // required by subsequent filter primitives (e.g., when zoomed or panned). Full-region
          // primitives without explicit subregions already default to FilterContext.ROI, and final
          // compositing clips to ATarget.ClipRect.
          (*
          ** Render the filter
          *)
          if (not FilterContext.CurrentSubregion.IsEmpty) and
             (Int64(FilterContext.CurrentSubregion.Width) * Int64(FilterContext.CurrentSubregion.Height) <= TCustomBitmap32.MaxPixelCount) then
          begin

            FilterRenderer.Render(Self, FilterNode, FilterContext);

          end;

        end else
        begin
          // Unsupported filter; Keep the current intermediate result and let
          // the next filter continue with it.
          if (FilterContext.CurrentSurface.Bitmap = FilterContext.SourceGraphic.Bitmap) then
            continue; // No filter has yet produced anything
        end;

        (*
        ** CurrentSurface has been allocated by the filter.
        **
        ** We either:
        **
        ** - Save it in the NamedSurfaces array and nil UnnamedSurface,
        **
        ** or
        **
        ** - Save a pointer to it in UnnamedSurface.
        **
        ** When the next filter's Render method has called "Input := ResolveSurface(...)", it
        ** either:
        **
        ** - Keeps the bitmap alive if Input=CurrentSurface=UnnamedSurface,
        **
        ** or
        **
        ** - Releases the bitmap and nills UnnamedSurface.
        *)


        // CurrentSurface.Bitmap=SourceGraphic.Bitmap will be true if no filter has yet produced anything.
        if (FilterContext.CurrentSurface.Bitmap <> FilterContext.SourceGraphic.Bitmap) then
        begin
          // Note that FilterContext.CurrentSurface.Bitmap can be nil here if the
          // filter didn't produce anything.

          // UnnamedSurface should be nil, but release anything it points to just
          // in case the filter failed to do it.
          ReleaseOffscreenBitmap(FilterContext.UnnamedSurface);

          if FilterNode.IsReferenceTarget then
          begin
            FilterContext.UnnamedSurface := nil; // Transfer ownership of the bitmap to NamedSurfaces[]
            FilterContext.NamedSurfaces[Count] := FilterContext.CurrentSurface;
            Inc(Count);
          end else
            // Transfer ownership of the bitmap to UnnamedSurface
            FilterContext.UnnamedSurface := FilterContext.CurrentSurface.Bitmap;
        end;
      end;

      if (FilterContext.UnnamedSurface <> FilterContext.CurrentSurface.Bitmap) then
        ReleaseOffscreenBitmap(FilterContext.UnnamedSurface);

      // 6. Blend final filtered result surface onto target canvas at full resolution,
      //    clipped to the filter region rect per W3C SVG 1.1 Specification §15.5.
      if (FilterContext.CurrentSurface.Bitmap <> FilterContext.SourceGraphic.Bitmap) then
      begin
        if (ANode.HasClipPath) or (ANode.ResolvedMask <> nil) or (ANode.Opacity < 1.0) then
        begin
          FTransformation.Push;
          try
            ApplyMatrix(ANode.Transform);

            // Compute TargetWorldBounds for clip path / mask resolution
            Pts[0] := FTransformation.Transform(FloatPoint(NodeBounds.Left, NodeBounds.Top));
            Pts[1] := FTransformation.Transform(FloatPoint(NodeBounds.Right, NodeBounds.Top));
            Pts[2] := FTransformation.Transform(FloatPoint(NodeBounds.Right, NodeBounds.Bottom));
            Pts[3] := FTransformation.Transform(FloatPoint(NodeBounds.Left, NodeBounds.Bottom));

            TargetWorldBounds := FloatRect(Pts[0].X, Pts[0].Y, Pts[0].X, Pts[0].Y);
            for i := 1 to 3 do
            begin
              if (Pts[i].X < TargetWorldBounds.Left) then TargetWorldBounds.Left := Pts[i].X;
              if (Pts[i].X > TargetWorldBounds.Right) then TargetWorldBounds.Right := Pts[i].X;
              if (Pts[i].Y < TargetWorldBounds.Top) then TargetWorldBounds.Top := Pts[i].Y;
              if (Pts[i].Y > TargetWorldBounds.Bottom) then TargetWorldBounds.Bottom := Pts[i].Y;
            end;

            FTransformation.Translate(-FilterContext.ROI.Left, -FilterContext.ROI.Top);

            // Per W3C SVG 1.1 §15.2 ("Filter Effects Overview"):
            // "Note that 'clip-path', 'mask' and 'opacity' apply to the target element AFTER 'filter' is applied."
            // Apply target element clip-path, mask, and opacity directly onto the filtered result surface
            // before compositing onto the target canvas.
            if (ANode.HasClipPath) then
              ApplyClipPath(FilterContext.CurrentSurface.Bitmap, ANode, NodeBounds, FilterContext.ROI, False);

            if (ANode.ResolvedMask <> nil) then
              ApplyMaskNode(FilterContext.CurrentSurface.Bitmap, ANode.ResolvedMask, NodeBounds, TargetWorldBounds, FilterContext.ROI);

            if (ANode.Opacity < 1.0) then
              ApplyOpacity(FilterContext.CurrentSurface.Bitmap, ANode.Opacity);

          finally
            FTransformation.Pop;
          end;
        end;

        SaveTargetClipRect := ATarget.ClipRect;
        try

          if IsAxisAligned then
          begin
            FilterClipRect := MakeRect(FilterRegionRect, rrOutside);
            if not GR32.IntersectRect(FilterClipRect, SaveTargetClipRect, FilterClipRect) then
              Exit;
            ATarget.ClipRect := FilterClipRect;

            if (FilterScaleFactor < 1.0) then
            begin
              // Clamped filter resolution: upscale filtered result smoothly onto ATarget using linear resampling
              TargetDestRect := Rect(
                Round((FilterContext.ROI.Left + FilterContext.CurrentSurface.Region.Left) / FilterScaleFactor),
                Round((FilterContext.ROI.Top + FilterContext.CurrentSurface.Region.Top) / FilterScaleFactor),
                Round((FilterContext.ROI.Left + FilterContext.CurrentSurface.Region.Right) / FilterScaleFactor),
                Round((FilterContext.ROI.Top + FilterContext.CurrentSurface.Region.Bottom) / FilterScaleFactor)
              );

              StretchOffscreenSurface(ATarget, FilterContext.CurrentSurface.Bitmap, ANode.MixBlendMode,
                TargetDestRect);
            end else
            begin
              BlendOffscreenSurface(ATarget, FilterContext.CurrentSurface.Bitmap, ANode.MixBlendMode,
                FilterContext.ROI.Left + FilterContext.CurrentSurface.Region.Left,
                FilterContext.ROI.Top + FilterContext.CurrentSurface.Region.Top);
            end;
          end else
          begin
            // Non-axis-aligned filter composition (skew/rotation on element or ancestors):
            // Per W3C SVG 1.1 §15.2, filter effects evaluate in local user coordinate space
            // before element/ancestor affine transforms.
            CompositeMat.Matrix := IdentityMatrix;
            CompositeMat.Translate(FilterContext.ROI.Left + FilterContext.CurrentSurface.Region.Left,
                                   FilterContext.ROI.Top + FilterContext.CurrentSurface.Region.Top);
            if (FilterScaleFactor < 1.0) then
              CompositeMat.Scale(1.0 / FilterScaleFactor, 1.0 / FilterScaleFactor);
            CompositeMat.Scale(OneOverS_local, OneOverS_local);
            CompositeMat := CompositeMat * TotalMat;

            AffineTransform := TAffineTransformation.Create;
            try
              AffineTransform.Clear(CompositeMat.Matrix);
              DestBounds := AffineTransform.GetTransformedBounds(FloatRect(0, 0,
                FilterContext.CurrentSurface.Bitmap.Width, FilterContext.CurrentSurface.Bitmap.Height));
              DestClip := MakeRect(DestBounds, rrOutside);

              if GR32.IntersectRect(DestClip, SaveTargetClipRect, DestClip) then
              begin
{$if defined(SVG32_HIQ_AFFINE_TRANSFORM)}
                Transform(ATarget, FilterContext.CurrentSurface.Bitmap, AffineTransform, DestClip, True, Resampler[rqHigh]);
{$else}
                Transform(ATarget, FilterContext.CurrentSurface.Bitmap, AffineTransform, DestClip, True, Resampler[rqNormal]);
{$ifend}
              end;
            finally
              AffineTransform.Free;
            end;
          end;

        finally
          ATarget.ClipRect := SaveTargetClipRect;
        end;
      end;

    finally
      FilterContext.Finalize;
    end;

  finally
    FTransformation.Pop;
  end;
end;

//------------------------------------------------------------------------------
//
//      Data URI Parsing Helpers
//
//------------------------------------------------------------------------------
// Used by TSvgRenderer.RenderImageNode
//------------------------------------------------------------------------------
function UrlDecode(AStr: TValuePUtf8Char): UTF8String;
var
  Code: Integer;
  Count: integer;
begin
  SetLength(Result, AStr.Len);
  Count := 0;

  while (AStr.Len > 0) do
  begin
    Code := 0;
    case AStr.Text^ of
      '%':
        if (AStr.Len > 2) then
        begin
          AStr.Skip;
          // First digit
          case AStr.Text^ of
            '0'..'9': Code := Ord(AStr.Text^) - Ord('0');
            'a'..'f': Code := Ord(AStr.Text^) - Ord('a') + 10;
            'A'..'F': Code := Ord(AStr.Text^) - Ord('A') + 10;
          else
            Code := 0;
          end;
          AStr.Skip;
          // Second digit
          case AStr.Text^ of
            '0'..'9': Code := Code shl 4 + Ord(AStr.Text^) - Ord('0');
            'a'..'f': Code := Code shl 4 + Ord(AStr.Text^) - Ord('a') + 10;
            'A'..'F': Code := Code shl 4 + Ord(AStr.Text^) - Ord('A') + 10;
          else
            Code := 0;
          end;
        end;

      '+':
        Code := 32;

    else
      Code := Ord(AStr.Text^);
    end;

    if (Code <> 0) then
    begin
      Inc(Count);
      if (Count > Length(Result)) then
        SetLength(Result, Count * 2);
      Result[Count] := UTF8Char(Code);
    end;

    AStr.Skip;
  end;

  SetLength(Result, Count);
end;

procedure DecodeBase64ToStream(ABase64: TValuePUtf8Char; AStream: TStream);

  function DecodeChar(c: UTF8Char): Integer;
  begin
    case c of
      'A'..'Z': Result := Ord(c) - Ord('A');
      'a'..'z': Result := Ord(c) - Ord('a') + 26;
      '0'..'9': Result := Ord(c) - Ord('0') + 52;
      '+': Result := 62;
      '/': Result := 63;
      '=': Result := -2;
    else
      Result := -1;
    end;
  end;

var
  b1, b2, b3: Byte;
  v1, v2, v3, v4: Integer;
  buf: array[0..2] of Byte;
begin
  while (ABase64.Len > 0) do
  begin
    v1 := -1;
    while (ABase64.Len > 0) and (v1 = -1) do
    begin
      v1 := DecodeChar(ABase64.Text^);
      ABase64.Skip;
    end;
    if (v1 < 0) then
      Break;

    v2 := -1;
    while (ABase64.Len > 0) and (v2 = -1) do
    begin
      v2 := DecodeChar(ABase64.Text^);
      ABase64.Skip;
    end;
    if (v2 < 0) then
      Break;

    v3 := -1;
    while (ABase64.Len > 0) and (v3 = -1) do
    begin
      v3 := DecodeChar(ABase64.Text^);
      ABase64.Skip;
    end;
    if (v3 < -1) then
      v3 := -2;

    v4 := -1;
    while (ABase64.Len > 0) and (v4 = -1) do
    begin
      v4 := DecodeChar(ABase64.Text^);
      ABase64.Skip;
    end;
    if (v4 < -1) then
      v4 := -2;

    b1 := (v1 shl 2) or ((v2 and $30) shr 4);
    buf[0] := b1;
    if (v3 >= 0) then
    begin
      b2 := ((v2 and $0F) shl 4) or ((v3 and $3C) shr 2);
      buf[1] := b2;
      if (v4 >= 0) then
      begin
        b3 := ((v3 and $03) shl 6) or v4;
        buf[2] := b3;
        AStream.WriteBuffer(buf[0], 3);
      end else
        AStream.WriteBuffer(buf[0], 2);
    end else
      AStream.WriteBuffer(buf[0], 1);
  end;
end;


//------------------------------------------------------------------------------
//
//      TSvgRenderer.RenderImage
//
//------------------------------------------------------------------------------
procedure TSvgRenderer.RenderImage(ATarget: TCustomBitmap32; const AHref: UTF8String; const ATargetRect: TFloatRect;
  const APreserveAspectRatio: TSvgPreserveAspectRatio; AImageNode: TSvgImageNode);
var
  TargetRect, ClipTargetRect: TFloatRect;
  WidthPx, HeightPx: Single;
  isSvg: Boolean;
  Stream: TMemoryStream;
  SubDoc: TSvgDocumentNode;
  SubRenderer: TSvgRenderer;
  Bitmap: TBitmap32;
  AspectMat, TotalMat: TFloatMatrixHelper;
  DestBounds, SubViewportRect: TFloatRect;
  DestRect, DestClip, SaveTargetClipRect, ImageClipRect: TRect;
  SourceViewBox: TSvgViewBox;
  UTF8Bytes: UTF8String;
  hRef, MimeType: TValuePUtf8Char;
  s: string;
begin
  if (ATarget = nil) or (AHref = '') then
    Exit;

  if (ATargetRect.IsEmpty) then
    Exit;

  Stream := TMemoryStream.Create;
  try
    hRef := TValuePUtf8Char.FromString(AHref);

    if hRef.StartsText('data:', True) then
    begin
      MimeType := hRef.Split(',', True);
      if (MimeType.Len = 0) then
        exit;

      isSvg := MimeType.ContainsText('image/svg+xml') or MimeType.ContainsText('image/svg');

      if MimeType.ContainsText(';base64') then
        DecodeBase64ToStream(hRef, Stream)
      else
      begin
        UTF8Bytes := UrlDecode(hRef);
        if Length(UTF8Bytes) > 0 then
          Stream.WriteBuffer(UTF8Bytes[1], Length(UTF8Bytes));
      end;
    end else
    if (FProcessingMode = pmStatic) then
    begin
      s := hRef.ToString;

      if (not DoResolveExternalFile(s, Stream)) then
        exit;

      isSvg := hRef.EndsText('.svg');
    end else
      exit;

    if (Stream.Size = 0) then
      Exit;
    Stream.Position := 0;

    // Check if content is SVG if not determined by MIME or file extension
    if (not isSvg) then
    begin
      hRef.Text := Stream.Memory;
      hRef.Len := Min(100, Stream.Size); // Limit the scan to something reasonable
      isSvg := hRef.ContainsText('<svg') or hRef.ContainsText('<?xml');
    end;

    if isSvg then
    begin
      SubDoc := ParseSvgXml(PAnsiChar(Stream.Memory), Stream.Size);
      if SubDoc = nil then
        exit;

      try
        SubDoc.Resolve;

        // W3C SVG 1.1 Specification §11.6 & §11.8:
        // An <image> element referencing an SVG document establishes a new viewport defined
        // by the x, y, width, and height attributes of the <image> element.
        // For <feImage> (AImageNode = nil), ATargetRect is already the resolved filter primitive subregion.
        if (AImageNode <> nil) then
        begin
          WidthPx := SubDoc.GetSizePx(SubDoc.Width, ATargetRect.Width);
          if (WidthPx <= 0) and SubDoc.ViewBox.IsValid then
            WidthPx := SubDoc.ViewBox.Width;
          HeightPx := SubDoc.GetSizePx(SubDoc.Height, ATargetRect.Height);
          if (HeightPx <= 0) and SubDoc.ViewBox.IsValid then
            HeightPx := SubDoc.ViewBox.Height;

          TargetRect := ResolveImageTargetRect(AImageNode, WidthPx, HeightPx, ATargetRect);
          if TargetRect.IsEmpty then
            Exit;
        end else
          TargetRect := ATargetRect;

        if SubDoc.ViewBox.IsValid then
        begin
          // 1. Referenced SVG has a valid viewBox: map viewBox onto <image> target viewport
          //    using preserveAspectRatio transformation rules.
          SourceViewBox := SubDoc.ViewBox;
          AspectMat.Matrix := SourceViewBox.GetTransform(TargetRect, APreserveAspectRatio);
          SubViewportRect := SourceViewBox;
        end else
        begin
          // 2. Referenced SVG has NO viewBox: per W3C SVG 1.1 §11.6, preserveAspectRatio is ignored,
          //    and the embedded SVG image's top-left corner is aligned with the top-left corner of the
          //    viewport established by the <image> element without scaling.
          WidthPx := SubDoc.GetSizePx(SubDoc.Width, TargetRect.Width);
          HeightPx := SubDoc.GetSizePx(SubDoc.Height, TargetRect.Height);
          if (WidthPx <= 0) then
            WidthPx := TargetRect.Width;
          if (HeightPx <= 0) then
            HeightPx := TargetRect.Height;

          AspectMat.Matrix := IdentityMatrix;
          AspectMat.Translate(TargetRect.Left, TargetRect.Top);
          SubViewportRect := FloatRect(0, 0, WidthPx, HeightPx);
        end;

        // Establish viewport clip rect for the <image> element in target screen space
        SaveTargetClipRect := ATarget.ClipRect;
        if (AImageNode = nil) or (AImageNode.Overflow <> ofVisible) then
        begin
          if (AImageNode <> nil) then
            ClipTargetRect := AImageNode.GetClipRect(TargetRect)
          else
            ClipTargetRect := TargetRect;

          if (ClipTargetRect.IsEmpty) then
            Exit;

          ImageClipRect := MakeRect(FTransformation.GetTransformedBounds(ClipTargetRect), rrOutside);
          if not GR32.IntersectRect(ImageClipRect, SaveTargetClipRect, ImageClipRect) then
            Exit;
        end else
          ImageClipRect := SaveTargetClipRect;

        FTransformation.Push;
        try
          ApplyMatrix(AspectMat.Matrix);

          ATarget.ClipRect := ImageClipRect;

          SubRenderer := TSvgRenderer.Create;
          try
            SubRenderer.FRecursionDepth := FRecursionDepth; // Let's close this little recursion loophole

            // Set FDocumentRoot so SubDoc is recognized as the root document of the sub-renderer
            // rather than a nested <svg> element, preventing duplicate viewBox transform applications.
            SubRenderer.FDocumentRoot := SubDoc;
            SubRenderer.Transformation.Clear(FTransformation.Matrix);
            SubRenderer.ViewportRect := SubViewportRect;
            // SVG2 section 2.3. Processing modes for SVG sub-resource documents
            // "An SVG embedded within an ‘image’ element must be processed [...] in secure static mode
            SubRenderer.ProcessingMode := pmSecureStatic;

            SubRenderer.RenderNode(ATarget, SubDoc);
          finally
            SubRenderer.Free;
          end;
        finally
          ATarget.ClipRect := SaveTargetClipRect;
          FTransformation.Pop;
        end;
      finally
        SubDoc.Free;
      end;
    end else
    begin
      // Let TBitmap32's image format manager have a go at it. We'll fail with
      // an exception here if no registered image format readers can process
      // the data.
      // Do not use a bitmap from the pool, or at least don't return it to the
      // pool; We don't know what the LoadFromStream does to the bitmap, so we
      // can't guarantee that it can be used elsewhere.
      Bitmap := TBitmap32.Create;
      try
        Bitmap.LoadFromStream(Stream);

        if (Bitmap.Empty) then
          exit;

        Bitmap.DrawMode := dmBlend;
        Bitmap.CombineMode := cmMerge;

        if (AImageNode <> nil) then
        begin
          TargetRect := ResolveImageTargetRect(AImageNode, Bitmap.Width, Bitmap.Height, ATargetRect);
          if TargetRect.IsEmpty then
            Exit;
        end else
          TargetRect := ATargetRect;

        SourceViewBox := TSvgViewBox.Create(0, 0, Bitmap.Width, Bitmap.Height);
        AspectMat.Matrix := SourceViewBox.GetTransform(TargetRect, APreserveAspectRatio);
        TotalMat := AspectMat * FTransformation.Matrix;

        // Establish viewport clip rect for the <image> element in target screen space
        if (AImageNode = nil) or (AImageNode.Overflow <> ofVisible) then
        begin
          if (AImageNode <> nil) then
            ClipTargetRect := AImageNode.GetClipRect(TargetRect)
          else
            ClipTargetRect := TargetRect;

          if (ClipTargetRect.IsEmpty) then
            Exit;

          ImageClipRect := MakeRect(FTransformation.GetTransformedBounds(ClipTargetRect), rrOutside);
          if not GR32.IntersectRect(ImageClipRect, ImageClipRect, ATarget.ClipRect) then
            Exit;
        end else
          ImageClipRect := ATarget.ClipRect;

        FTransformation.Push;
        try
          FTransformation.Clear(TotalMat.Matrix);

          DestBounds := FTransformation.GetTransformedBounds(FloatRect(0, 0, Bitmap.Width, Bitmap.Height));
          DestClip := MakeRect(DestBounds, rrOutside);

          if not GR32.IntersectRect(DestClip, DestClip, ImageClipRect) then
            Exit;

          // If the target is axis-aligned then we don't need to do a transformation.
          // Instead we can do a fast BlockTransfer or StretchTransfer. We might be
          // off by a fractional pixel, but that's not really noticeable.
          if (TotalMat.IsAxisAligned) then
          begin
            DestRect := MakeRect(DestBounds, rrClosest);

            // Check if 1:1 scale and integer alignment -> fast 1:1 BlockTransfer
            if (Abs(TotalMat.Matrix[0, 0] - 1.0) < 1e-4) and (Abs(TotalMat.Matrix[1, 1] - 1.0) < 1e-4) and
               (Abs(TotalMat.Matrix[2, 0] - Round(TotalMat.Matrix[2, 0])) < 1e-4) and (Abs(TotalMat.Matrix[2, 1] - Round(TotalMat.Matrix[2, 1])) < 1e-4) then
              BlockTransfer(ATarget, DestRect.Left, DestRect.Top, DestClip, Bitmap, Bitmap.BoundsRect, dmBlend)
            else
              StretchTransfer(ATarget, DestRect, DestClip, Bitmap, Bitmap.BoundsRect, Resampler[rqNormal], dmBlend);
          end else
            // Transform and render onto target
            Transform(ATarget, Bitmap, FTransformation, DestClip, True, Resampler[rqNormal]);

        finally
          FTransformation.Pop;
        end;
      finally
        Bitmap.Free;
      end;
    end;
  finally
    Stream.Free;
  end;
end;

//------------------------------------------------------------------------------

procedure TSvgRenderer.RenderImageNode(ATarget: TCustomBitmap32; AImageNode: TSvgImageNode);

var
  TargetRect, ClipTargetRect: TFloatRect;
  SourceViewBox: TSvgViewBox;
  SourceBounds: TFloatRect;
  AspectMat: TFloatMatrixHelper;
  SaveTargetClipRect, ImageClipRect: TRect;
begin
  // Per W3C SVG 1.1 §14.3.5 / SVG 2, <image> is not a valid child of <clipPath>.
  if (ATarget = nil) or (AImageNode = nil) or (IsRenderingClipPath) then
    Exit;

  // Early exit if explicit width or height is non-positive (avoids loading external/data resources)
  if ((not AImageNode.Width.IsAuto) and (AImageNode.GetSizePx(AImageNode.Width, FViewportRect.Width) <= 0)) or
     ((not AImageNode.Height.IsAuto) and (AImageNode.GetSizePx(AImageNode.Height, FViewportRect.Height) <= 0)) then
    Exit;

  // Same-document fragment reference (e.g. xlink:href="#target") resolved at parse time
  if (AImageNode.FragmentId <> '') then
  begin
    // Broken reference doesn't render
    if (AImageNode.ResolvedTargetNode = nil) then
      Exit;

    if (AImageNode.ResolvedTargetNode is TSvgDocumentNode) and TSvgDocumentNode(AImageNode.ResolvedTargetNode).ViewBox.IsValid then
      SourceViewBox := TSvgDocumentNode(AImageNode.ResolvedTargetNode).ViewBox
    else
    if (AImageNode.ResolvedTargetNode is TSvgSymbolNode) and TSvgSymbolNode(AImageNode.ResolvedTargetNode).ViewBox.IsValid then
      SourceViewBox := TSvgSymbolNode(AImageNode.ResolvedTargetNode).ViewBox
    else
    begin
      SourceBounds := AImageNode.ResolvedTargetNode.GetVisualBoundingBox(FViewportRect);
      if (SourceBounds.IsEmpty) then
        Exit;
      SourceViewBox := TSvgViewBox.Create(SourceBounds.Left, SourceBounds.Top, SourceBounds.Width, SourceBounds.Height);
    end;

    TargetRect := ResolveImageTargetRect(AImageNode, SourceViewBox.Width, SourceViewBox.Height, FViewportRect);
    if (TargetRect.IsEmpty) then
      Exit;

    AspectMat.Matrix := SourceViewBox.GetTransform(TargetRect, AImageNode.PreserveAspectRatio);

    SaveTargetClipRect := ATarget.ClipRect;
    if (AImageNode.Overflow <> ofVisible) then
    begin
      ClipTargetRect := AImageNode.GetClipRect(TargetRect);
      if (ClipTargetRect.IsEmpty) then
        Exit;

      ImageClipRect := MakeRect(FTransformation.GetTransformedBounds(ClipTargetRect), rrOutside);
      if not GR32.IntersectRect(ImageClipRect, SaveTargetClipRect, ImageClipRect) then
        Exit;
    end else
      ImageClipRect := SaveTargetClipRect;

    FTransformation.Push;
    try

      ATarget.ClipRect := ImageClipRect;
      ApplyMatrix(AspectMat.Matrix);

      RenderNode(ATarget, AImageNode.ResolvedTargetNode);

    finally
      ATarget.ClipRect := SaveTargetClipRect;
      FTransformation.Pop;
    end;
  end else
    RenderImage(ATarget, AImageNode.Href, FViewportRect, AImageNode.PreserveAspectRatio, AImageNode);
end;

//------------------------------------------------------------------------------

function TSvgRenderer.ResolveImageTargetRect(ANode: TSvgImageNode; AImageWidth, AImageHeight: Single; const ADestRect: TFloatRect): TFloatRect;
var
  X, Y, Width, Height: Single;
begin
  if (ANode.Width.IsAuto) and (ANode.Height.IsAuto) then
  begin
    if (AImageWidth > 0) then
      Width := AImageWidth
    else
      Width := 300;
    if (AImageHeight > 0) then
      Height := AImageHeight
    else
      Height := 150;
  end else
  if (ANode.Width.IsAuto) then
  begin
    Height := ANode.GetSizePx(ANode.Height, ADestRect.Height);
    if (Height <= 0) then
      Exit(Default(TFloatRect));

    if (AImageWidth > 0) and (AImageHeight > 0) then
      Width := Height * (AImageWidth / AImageHeight)
    else
    if (AImageWidth > 0) then
      Width := AImageWidth
    else
      Width := 300;
  end else
  if (ANode.Height.IsAuto) then
  begin
    Width := ANode.GetSizePx(ANode.Width, ADestRect.Width);
    if (Width <= 0) then
      Exit(Default(TFloatRect));

    if (AImageWidth > 0) and (AImageHeight > 0) then
      Height := Width * (AImageHeight / AImageWidth)
    else
    if (AImageHeight > 0) then
      Height := AImageHeight
    else
      Height := 150;
  end else
  begin
    Width := ANode.GetSizePx(ANode.Width, ADestRect.Width);
    Height := ANode.GetSizePx(ANode.Height, ADestRect.Height);
  end;

  if (Width <= 0) or (Height <= 0) then
    Exit(Default(TFloatRect));

  X := ANode.GetSizePx(ANode.X, ADestRect.Width);
  Y := ANode.GetSizePx(ANode.Y, ADestRect.Height);

  Result := FloatRect(X, Y, X + Width, Y + Height);
end;

//------------------------------------------------------------------------------

function TSvgRenderer.DoResolveExternalFile(const Filename: string; Stream: TStream): boolean;
begin
  Result := False;
  if (Assigned(FOnResolveExternalFile)) then
    FOnResolveExternalFile(Self, Filename, Stream, Result);
end;

//------------------------------------------------------------------------------

procedure TSvgRenderer.DoResolveFont(const AFontFamily, AWeightStr, AStyleStr: UTF8String; ASize: integer; var AFontInfo: TFontInfo);
begin
  if (Assigned(FOnResolveFontEvent)) then
    FOnResolveFontEvent(Self, string(AFontFamily), string(AWeightStr), string(AStyleStr), ASize, AFontInfo);
end;

procedure TSvgRenderer.ResolveFont(const AFontFamily, AWeightStr, AStyleStr: UTF8String; ASize: integer; var AFontInfo: TFontInfo);
var
  Parser: TValuePUtf8Char;
  Token: TValuePUtf8Char;
  PrimaryCandidate: TValuePUtf8Char;
  FontWeight: TSvgFontWeight;
begin
  Parser := TValuePUtf8Char.FromString(AFontFamily);
  Parser.Trim;
  Parser.TrimEnd;

  // Strip surrounding quotes if present
  Parser.TrimQuotes;
  AFontInfo.FontFamily := '';
  PrimaryCandidate.Len := 0;

  while (Parser.Len > 0) and (AFontInfo.FontFamily = '') do
  begin

    // Extract first font family candidate if a comma-separated fallback list is provided
    Token := Parser.Split(',', True);
    Token.Trim;
    Token.TrimQuotes;

    if (Token.Len = 0) then
      continue;

    if (PrimaryCandidate.Len = 0) then
      PrimaryCandidate := Token;

    case Token.Len of
      0:
        AFontInfo.FontFamily := SvgSystemFonts.SansSerif;

      4:
        case Token.Text^ of
          's', 'S':
            if Token.CompareText('sans') then
              AFontInfo.FontFamily := SvgSystemFonts.SansSerif;

          'm', 'M':
            if Token.CompareText('mono') then
              AFontInfo.FontFamily := SvgSystemFonts.Monospace;
        end;

      5:
        case Token.Text^ of
          's', 'S':
            if Token.CompareText('serif') then
              AFontInfo.FontFamily := SvgSystemFonts.Serif;

          't', 'T':
            if Token.CompareText('times') then
              AFontInfo.FontFamily := SvgSystemFonts.Serif;
        end;

      7:
        case Token.Text^ of
          'c', 'C':
            if Token.CompareText('courier') then
              AFontInfo.FontFamily := SvgSystemFonts.Monospace;
        end;

      9:
        case Token.Text^ of
(* "Noto Sans" is not a virtual font name; It's an actual font.
          'n', 'N':
            if Token.CompareText('noto sans') then
              AFontInfo.FontFamily := SvgSystemFonts.SansSerif;
*)

          'm', 'M':
            if Token.CompareText('monospace') then
              AFontInfo.FontFamily := SvgSystemFonts.Monospace;
        end;

      10:
        case Token.Text[1] of
          's', 'A':
            if Token.CompareText('sans-serif') then
              AFontInfo.FontFamily := SvgSystemFonts.SansSerif;

          'y', 'Y':
            if Token.CompareText('system-ui') then
              AFontInfo.FontFamily := SvgSystemFonts.SansSerif;
        end;
    end;

  end;

  if (AFontInfo.FontFamily = '') then
  begin
    if (PrimaryCandidate.Len <> 0) then
      AFontInfo.FontFamily := PrimaryCandidate.ToUtf8
    else
      AFontInfo.FontFamily := SvgSystemFonts.SansSerif;
  end;

  Parser := TValuePUtf8Char.FromString(AWeightStr);
  if TSvgFontWeight.Parse(Parser, FontWeight) then
    if (FontWeight.Value >= 600.0) then
      Include(AFontInfo.Style, fsBold);

  Parser := TValuePUtf8Char.FromString(AStyleStr);
  Parser.Trim;
  Parser.TrimEnd;
  if Parser.CompareText('italic') or Parser.CompareText('oblique') then
    Include(AFontInfo.Style, fsItalic);

  AFontInfo.Size := ASize;

  // Let the user have a go at it
  DoResolveFont(AFontFamily, AWeightStr, AStyleStr, ASize, AFontInfo);
end;

procedure TSvgRenderer.ResolveFont(ANode: TSvgNode; ASize: integer; var AFontInfo: TFontInfo);
var
  EffectiveWeight: Integer;
begin
  if (ANode = nil) then
    Exit;

  EffectiveWeight := GetEffectiveFontWeight(ANode);
  ResolveFont(ANode.FontFamily, UTF8String(IntToStr(EffectiveWeight)), ANode.FontStyle, ASize, AFontInfo);
end;

//------------------------------------------------------------------------------

function TSvgRenderer.ResolveFillPaint(ANode: TSvgNode; AOpacity: Single): boolean;
var
  Color: TSvgColor;
  PaintServer: TSvgPaintServerNode;
  UseContextBounds: Boolean;
begin
  Result := ResolveFillPaint(ANode, AOpacity, Color, PaintServer, UseContextBounds);
end;

function TSvgRenderer.ResolveFillPaint(ANode: TSvgNode; AOpacity: Single; out AColor: TSvgColor;
  out APaintServer: TSvgPaintServerNode): boolean;
var
  UseContextBounds: Boolean;
begin
  Result := ResolveFillPaint(ANode, AOpacity, AColor, APaintServer, UseContextBounds);
end;

function TSvgRenderer.ResolveFillPaint(ANode: TSvgNode; AOpacity: Single; out AColor: TSvgColor;
  out APaintServer: TSvgPaintServerNode; out AUseContextBounds: Boolean): boolean;
begin
  AUseContextBounds := False;
  AColor := TSvgColor.None;
  APaintServer := nil;

  if (AOpacity <= 0) then
    Exit(False);

  AColor := ANode.Fill.Color;
  APaintServer := ANode.Fill.ResolvedPaintServer;

  if ANode.Fill.ContextFill then
  begin
    if FPaintContext.Active then
    begin
      AColor := FPaintContext.FillColor;
      APaintServer := FPaintContext.FillPaintServer;
      AUseContextBounds := (APaintServer <> nil);
    end;
  end else
  if ANode.Fill.ContextStroke then
  begin
    if FPaintContext.Active then
    begin
      AColor := FPaintContext.StrokeColor;
      APaintServer := FPaintContext.StrokePaintServer;
      AUseContextBounds := (APaintServer <> nil);
    end;
  end else
    // context-stroke and context-fill colors has already resolved currentColor
    AColor := GetEffectiveColor(ANode, AColor, tcFill);

  Assert(not AColor.IsCurrentColor);

  Result := (APaintServer <> nil) or (AColor.IsVisible);
end;

function TSvgRenderer.ResolveStrokePaint(ANode: TSvgNode; AOpacity, AStrokeWidth: Single; out AColor: TSvgColor;
  out APaintServer: TSvgPaintServerNode): boolean;
var
  UseContextBounds: Boolean;
begin
  Result := ResolveStrokePaint(ANode, AOpacity, AStrokeWidth, AColor, APaintServer, UseContextBounds);
end;

function TSvgRenderer.ResolveStrokePaint(ANode: TSvgNode; AOpacity: Single; AStrokeWidth: Single; out AColor: TSvgColor;
  out APaintServer: TSvgPaintServerNode; out AUseContextBounds: Boolean): boolean;
begin
  AUseContextBounds := False;
  AColor := TSvgColor.None;
  APaintServer := nil;

  if (AOpacity <= 0) or (AStrokeWidth <= 0) then
    Exit(False);

  AColor := ANode.Stroke.Color;
  APaintServer := ANode.Stroke.ResolvedPaintServer;

  if ANode.Stroke.ContextFill then
  begin
    if FPaintContext.Active then
    begin
      AColor := FPaintContext.FillColor;
      APaintServer := FPaintContext.FillPaintServer;
      AUseContextBounds := (APaintServer <> nil);
    end;
  end else
  if ANode.Stroke.ContextStroke then
  begin
    if FPaintContext.Active then
    begin
      AColor := FPaintContext.StrokeColor;
      APaintServer := FPaintContext.StrokePaintServer;
      AUseContextBounds := (APaintServer <> nil);
    end;
  end else
    // context-stroke and context-fill colors has already resolved currentColor
    AColor := GetEffectiveColor(ANode, AColor, tcStroke);

  Assert(not AColor.IsCurrentColor);

  Result := (APaintServer <> nil) or (AColor.IsVisible);
end;

//------------------------------------------------------------------------------

procedure TSvgRenderer.RenderTextPathData(ATarget: TCustomBitmap32; const APathPoints: TArrayOfArrayOfFloatPoint; ANode: TSvgNode;
  const AUserObjectBounds: PFloatRect);

  function GetAccumulatedTextOpacity(Node: TSvgNode): Single;
  begin
    Result := 1.0;
    // Root text elements (IsTextRoot = True) apply element-level opacity via
    // RenderNode / RenderTextNode / RenderFilter, so only accumulate opacity
    // from descendant text spans (<tspan>, <textPath>).
    while (Node <> nil) and (Node is TSvgTextPositioningNode) and
      (not TSvgTextPositioningNode(Node).IsTextRoot) do
    begin
      Result := Result * Node.Opacity;
      Node := Node.Parent;
    end;
  end;

var
  TransformedPts, StrokePts, DashedPts: TArrayOfArrayOfFloatPoint;
  StrokeWidth, MatScale, ScaledOffset: Single;
  ScaledDashArray: TArrayOfFloat;
  i, j, k: Integer;
  AccumulatedOpacity, FillOpacity, StrokeOpacity: Single;
  FillColor, StrokeColor: TSvgColor;
  HasFill, HasStroke: boolean;
  FillPaintServer, StrokePaintServer: TSvgPaintServerNode;
  PaintOrder: TSvgPaintOrderElement;
  UseContextFillBounds, UseContextStrokeBounds: boolean;

  BoundingBox: TFloatRect;
  CachedObjectBoundingBox: TFloatRect;
  HasObjectBoundingBox: boolean;

  function ObjectBoundingBox: TFloatRect;
  begin
    if (not HasObjectBoundingBox) then
    begin
      // Prefer the measured typographic <text> bounding box over the parser's
      // heuristic estimate when validating objectBoundingBox paint servers via ShouldApply.
      if (AUserObjectBounds <> nil) then
        CachedObjectBoundingBox := AUserObjectBounds^
      else
        // Can be expensive, so we evaluate lazily and cache
        CachedObjectBoundingBox := ANode.GetObjectBoundingBox(FViewportRect);
      HasObjectBoundingBox := True;
    end;
    Result := CachedObjectBoundingBox;
  end;

var
  DashArray: TArrayOfFloat;
  TargetObjectBounds: TFloatRect;
  PaintBoundsPtr: PFloatRect;
begin
  if (Length(APathPoints) = 0) or (ATarget = nil) then
    Exit;

  if IsRenderingClipPath then
  begin
    // Per W3C SVG 1.1 Specification §14.3.5 ("Clipping paths"):
    // The raw glyph fill geometry of a <text> child inside <clipPath> is used
    // at 100% alpha (clWhite32), ignoring presentation properties such as
    // 'fill', 'fill-opacity', 'stroke', 'stroke-width', and 'opacity'.
    TransformedPts := GetTransformedPoints(APathPoints);
    RenderPolyPolygon(ATarget, nil, 1.0, TSvgColor.Create(clWhite32), TransformedPts, ANode.Fill.FillRule);
    Exit;
  end;

  AccumulatedOpacity := GetAccumulatedTextOpacity(ANode);
  FillOpacity := ANode.Fill.Opacity * AccumulatedOpacity;
  StrokeOpacity := ANode.Stroke.Opacity * AccumulatedOpacity;
  StrokeWidth := ANode.GetSizePx(ANode.Stroke.Width, FViewportRect.Width);

  HasStroke := ResolveStrokePaint(ANode, StrokeOpacity, StrokeWidth, StrokeColor, StrokePaintServer, UseContextStrokeBounds);
  HasFill := ResolveFillPaint(ANode, FillOpacity, FillColor, FillPaintServer, UseContextFillBounds);

  if (not HasFill) and (not HasStroke) then
    exit;

  TransformedPts := GetTransformedPoints(APathPoints);

  // By default, text fill is rendered before text stroke. If ANode.PaintOrder
  // specifies stroke before fill, render stroke first.
  HasObjectBoundingBox := False;
  // Transform the enclosing <text> local user-space bbox into the same target/offscreen
  // space as TransformedPts so both fill and stroke paint servers share the exact same
  // objectBoundingBox (ignoring per-tspan slicing and stroke expansion).
  if (AUserObjectBounds <> nil) then
  begin
    TargetObjectBounds := FTransformation.GetTransformedBounds(AUserObjectBounds^);
    PaintBoundsPtr := @TargetObjectBounds;
  end else
    PaintBoundsPtr := nil;

  for PaintOrder in ANode.PaintOrder do
  begin
    case PaintOrder of
      poFill:
        // 1. Fill Rendering
        if (HasFill) then
        begin
          if (FillPaintServer <> nil) then
          begin
            if UseContextFillBounds then
              BoundingBox := FPaintContext.ContextBounds
            else
              BoundingBox := ObjectBoundingBox;

            if not FillPaintServer.ShouldApply(BoundingBox) then
              FillPaintServer := nil;
          end;

          RenderPolyPolygon(ATarget, FillPaintServer, FillOpacity, FillColor, TransformedPts, ANode.Fill.FillRule, UseContextFillBounds, PaintBoundsPtr);
        end;

      poStroke:
        // 2. Stroke Rendering
        if (HasStroke) then
        begin
          if (ANode.VectorEffect = veNonScalingStroke) then
            MatScale := 1.0
          else
            MatScale := TFloatMatrixHelper(FTransformation.Matrix).GetScale;
          StrokeWidth := StrokeWidth * MatScale;

          ScaledDashArray := nil;
          ScaledOffset := 0;
          DashArray := ANode.Stroke.ResolveDashArray(ANode.GetFontSizePx, FViewportRect);
          if Length(DashArray) > 0 then
          begin
            SetLength(ScaledDashArray, Length(DashArray));
            for k := 0 to High(DashArray) do
              ScaledDashArray[k] := DashArray[k] * MatScale;
            ScaledOffset := -ANode.GetSizePx(ANode.Stroke.DashOffset, FViewportRect) * MatScale;
          end;

          StrokePts := nil;
          for i := 0 to High(TransformedPts) do
          begin
            if Length(ScaledDashArray) > 0 then
            begin
              DashedPts := BuildDashedLine(TransformedPts[i], ScaledDashArray, ScaledOffset, True);
              for j := 0 to High(DashedPts) do
                StrokePts := StrokePts + BuildPolyPolyLine([DashedPts[j]], False, StrokeWidth, SvgJoinStyleMap[ANode.Stroke.JoinStyle],
                  ANode.Stroke.EndStyle, ANode.Stroke.MiterLimit);
            end else
              StrokePts := StrokePts + BuildPolyPolyLine([TransformedPts[i]], True, StrokeWidth, SvgJoinStyleMap[ANode.Stroke.JoinStyle],
                ANode.Stroke.EndStyle, ANode.Stroke.MiterLimit);
          end;

          if (StrokePts <> nil) then
          begin
            if (StrokePaintServer <> nil) then
            begin
              if UseContextStrokeBounds then
                BoundingBox := FPaintContext.ContextBounds
              else
                BoundingBox := ObjectBoundingBox;
              if not StrokePaintServer.ShouldApply(BoundingBox) then
                StrokePaintServer := nil;
            end;

            RenderPolyPolygon(ATarget, StrokePaintServer, StrokeOpacity, StrokeColor, StrokePts, pfWinding, UseContextStrokeBounds, PaintBoundsPtr);
          end;
        end;
    end;
  end;
end;

//------------------------------------------------------------------------------

procedure TSvgRenderer.RenderTextAreaNode(ATarget: TCustomBitmap32; ATextAreaNode: TSvgTextAreaNode);
var
  Text: UnicodeString;
  TextRect: TFloatRect;
  FontSizePx: Integer;
  FontInfo: TFontInfo;
  TextLayout: TTextLayout;
  Canvas: TCustomCanvas32;
  TempBitmap: TBitmap32;
  BitmapWithFont: TCustomBitmap32;
begin
  if (ATextAreaNode = nil) or ATextAreaNode.IsDisplayNone or (not ATextAreaNode.Visible) then
    Exit;

  if (ATarget = nil) then
    Exit;

  if (not FCanRasterizeText) then
    exit;

  TextRect.Left := ATextAreaNode.GetSizePx(ATextAreaNode.X, FViewportRect.Width);
  TextRect.Top := ATextAreaNode.GetSizePx(ATextAreaNode.Y, FViewportRect.Height);
  TextRect.Right := TextRect.Left + ATextAreaNode.GetSizePx(ATextAreaNode.Width, FViewportRect.Width);
  TextRect.Bottom := TextRect.Top + ATextAreaNode.GetSizePx(ATextAreaNode.Height, FViewportRect.Height);

  if (TextRect.IsEmpty) then
    Exit;

  Text := string(ATextAreaNode.TextContent);
  if (Text = '') or (ATextAreaNode.Children.Count > 0) then
    Text := GetSubtreeText(ATextAreaNode);

  if (Text = '') then
    Exit;

  TempBitmap := nil;
  try
    if CanRasterizeText(ATarget) then
      BitmapWithFont := ATarget
    else
    if (FTarget <> nil) and CanRasterizeText(FTarget) then
      BitmapWithFont := FTarget
    else
    begin
      TempBitmap := TBitmap32.Create;
      if not CanRasterizeText(TempBitmap) then
      begin
        FCanRasterizeText := False;
        exit;
      end;
      BitmapWithFont := TempBitmap;
    end;

    Canvas := TCustomCanvas32.Create(BitmapWithFont);
    try
      Canvas.BeginLockUpdate;

      FontSizePx := Round(ATextAreaNode.GetFontSizePx);
      if FontSizePx <= 0 then
        FontSizePx := 12;

      FontInfo := Default(TFontInfo);
      ResolveFont(ATextAreaNode, FontSizePx, FontInfo);

      Canvas.Font.Name := string(FontInfo.FontFamily);
      Canvas.Font.Height := -Max(1, FontInfo.Size);
      Canvas.Font.Style := FontInfo.Style;

      TextLayout := DefaultSvgTextLayout;
      TextLayout.WordWrap := not (ATextAreaNode.WhiteSpace in [wsNoWrap, wsPre]);
      TextLayout.SingleLine := False;
      TextLayout.TrimSideBearings := True;

      case ATextAreaNode.TextAlign of
        taHorLeft:
          TextLayout.AlignmentHorizontal := TextAlignHorLeft;

        taHorRight:
          TextLayout.AlignmentHorizontal := TextAlignHorRight;

        taHorCenter:
          TextLayout.AlignmentHorizontal := TextAlignHorCenter;

        taHorJustify:
          TextLayout.AlignmentHorizontal := TextAlignHorJustify;
      else
        case ATextAreaNode.TextAnchor of
          taMiddle:
            TextLayout.AlignmentHorizontal := TextAlignHorCenter;

          taEnd:
            TextLayout.AlignmentHorizontal := TextAlignHorRight;
        else
          TextLayout.AlignmentHorizontal := TextAlignHorLeft;
        end;
      end;

      Canvas.Clear;
      Canvas.BeginUpdate;

      Canvas.RenderText(TextRect, Text, TextLayout);

      if (Canvas.Path <> nil) then
        RenderTextPathData(ATarget, Canvas.Path, ATextAreaNode);

      // TODO: Implement 'text-decoration' support for TSvgTextAreaNode (ATextAreaNode.TextDecoration).
      // Calculate and render underline, overline, and line-through decoration geometry based on font metrics.

      Canvas.Clear;
      Canvas.EndUpdate;

      Canvas.EndLockUpdate;
    finally
      Canvas.Free;
    end;
  finally
    TempBitmap.Free;
  end;
end;

function TSvgRenderer.LayoutAndRenderTextNode(ATarget: TCustomBitmap32; ATextNode: TSvgTextNode; AMeasureOnly: Boolean; out AMeasuredBounds: TFloatRect): Boolean;
type
  TLastGlyphState = record
    Valid: Boolean;
    LastText: string;
    FontFamily: UTF8String;
    FontSize: Integer;
    FontStyle: TFontStyles;
    UseFontKerning: Boolean;
    ExplicitKerningPx: Single;
  end;
  TCollectedGlyph = record
    Node: TSvgNode;
    Points: TArrayOfArrayOfFloatPoint;
  end;
  TCollectedGlyphArray = TArray<TCollectedGlyph>;
  TTextDecorationMetrics = record
    UnderlineTop, UnderlineBottom: Single;
    OverlineTop, OverlineBottom: Single;
    LineThroughTop, LineThroughBottom: Single;
  end;
  TTextDecorationRun = record
    StartX: Single;
    EndX: Single;
    BaselineY: Single;
    HasTransform: Boolean;
    Transform: TFloatMatrix;
  end;
  TTextDecorationRunArray = TArray<TTextDecorationRun>;

var
  CollectGlyphs: Boolean;
  NeedsOffscreen: Boolean;
  CollectedGlyphs: TCollectedGlyphArray;
  CollectedCount: Integer;
  HasObjectBounds, HasVisualBounds: Boolean;
  ObjectBounds, VisualBounds: TFloatRect;
  MaxNonScalingStroke: Single;

  // Per W3C SVG 1.1 §13.2.2 / §7.11 and SVG 2 §11.2, <tspan> and <textPath> do not
  // define their own objectBoundingBox; paint servers anywhere in the <text> subtree
  // must use the enclosing <text> element's typographic bounding box. Collecting
  // geometry in <text> local user space first also prevents per-glyph rotations from
  // polluting userSpaceOnUse paint server transforms.
  function SubtreeUsesPaintServer(ANode: TSvgNode): Boolean;
  var
    Child: TSvgNode;
  begin
    if (ANode = nil) or ANode.IsDisplayNone then
      Exit(False);

    if (ANode.Fill.ResolvedPaintServer <> nil) or (ANode.Stroke.ResolvedPaintServer <> nil) then
      Exit(True);

    if (ANode is TSvgCustomGroupNode) then
      for Child in TSvgCustomGroupNode(ANode).Children do
        if SubtreeUsesPaintServer(Child) then
          Exit(True);

    Result := False;
  end;

  procedure UnionBounds(var ADest: TFloatRect; const ASrc: TFloatRect);
  begin
    if (ASrc.Left < ADest.Left) then ADest.Left := ASrc.Left;
    if (ASrc.Top < ADest.Top) then ADest.Top := ASrc.Top;
    if (ASrc.Right > ADest.Right) then ADest.Right := ASrc.Right;
    if (ASrc.Bottom > ADest.Bottom) then ADest.Bottom := ASrc.Bottom;
  end;

  // Accumulates the enclosing <text> element's typographic objectBoundingBox as the
  // union of per-cluster character-cell rectangles [x, baseline - Ascent] to
  // [x + Cluster.AdvanceX, baseline - Descent] transformed into <text> local user space.
  // Preserved whitespace and visibility="hidden" spans are included; trailing
  // letter-spacing is excluded.
  procedure AccumulateTextCellBounds(const ACellRect: TFloatRect);
  var
    TransformedCell: TFloatRect;
  begin
    if (not CollectGlyphs) then
      Exit;

    if IsIdentityMatrix(FTransformation.Matrix) then
      TransformedCell := ACellRect
    else
      TransformedCell := FTransformation.GetTransformedBounds(ACellRect);

    if (not HasObjectBounds) then
    begin
      ObjectBounds := TransformedCell;
      HasObjectBounds := True;
    end else
      UnionBounds(ObjectBounds, TransformedCell);
  end;

  procedure EmitTextPathData(const APathPoints: TArrayOfArrayOfFloatPoint; ANode: TSvgNode);
  var
    UserPts: TArrayOfArrayOfFloatPoint;
    GlyphBounds: TFloatRect;
    StrokeWidth, HalfStroke: Single;
    i: Integer;
  begin
    if (Length(APathPoints) = 0) then
      Exit;

    if (not CollectGlyphs) then
    begin
      RenderTextPathData(ATarget, APathPoints, ANode);
      Exit;
    end;

    // During offscreen/paint-server collection, FTransformation starts at IdentityMatrix so
    // non-rotated / non-textPath glyphs are already in ATextNode's local user
    // space and can be copied directly without per-vertex matrix multiplication.
    if IsIdentityMatrix(FTransformation.Matrix) then
    begin
      SetLength(UserPts, Length(APathPoints));
      for i := 0 to High(APathPoints) do
        UserPts[i] := Copy(APathPoints[i]);
    end else
      UserPts := GetTransformedPoints(APathPoints);
    if (Length(UserPts) = 0) then
      Exit;

    if (CollectedCount >= Length(CollectedGlyphs)) then
      SetLength(CollectedGlyphs, Max(16, Length(CollectedGlyphs) * 2));
    CollectedGlyphs[CollectedCount].Node := ANode;
    CollectedGlyphs[CollectedCount].Points := UserPts;
    Inc(CollectedCount);

    // VisualBounds (tight glyph/decoration outlines + stroke inflation) is only needed
    // to size the offscreen ROI so overhangs, decorations, and strokes are never clipped;
    // ObjectBounds stays strictly typographic character-cell based.
    if (not NeedsOffscreen) then
      Exit;

    GlyphBounds := PolyPolygonBounds(UserPts);
    if (not HasVisualBounds) then
    begin
      VisualBounds := GlyphBounds;
      HasVisualBounds := True;
    end else
      UnionBounds(VisualBounds, GlyphBounds);

    if (not IsRenderingClipPath) then
    begin
      StrokeWidth := ANode.GetSizePx(ANode.Stroke.Width, FViewportRect.Width);
      if (StrokeWidth > 0) and
         ((ANode.Stroke.ResolvedPaintServer <> nil) or ANode.Stroke.Color.IsVisible or
          ANode.Stroke.ContextFill or ANode.Stroke.ContextStroke) then
      begin
        HalfStroke := (StrokeWidth * 0.5) * Max(1.0, ANode.Stroke.MiterLimit);
        if (ANode.VectorEffect = veNonScalingStroke) then
        begin
          if (HalfStroke > MaxNonScalingStroke) then
            MaxNonScalingStroke := HalfStroke;
        end else
        begin
          GR32.InflateRect(GlyphBounds, HalfStroke, HalfStroke);
          UnionBounds(VisualBounds, GlyphBounds);
        end;
      end;
    end;
  end;

  function ComputeDecorationMetrics(const AMetrics: TFontFaceMetrics32; AHasMetrics: Boolean; AFontSizePx: Integer): TTextDecorationMetrics;
  var
    FallbackThickness, UnderlineThickness, StrikeoutThickness: Single;
  begin
    FallbackThickness := Max(1.0, AFontSizePx / 15.0);

    // Underline: OpenType post.underlinePosition is signed (negative = below baseline);
    // centered vertically on -UnderlinePosition (matching SVG/resvg convention)
    if AHasMetrics and (AMetrics.UnderlineThickness > 0) then
    begin
      UnderlineThickness := AMetrics.UnderlineThickness;
      Result.UnderlineTop := -AMetrics.UnderlinePosition - UnderlineThickness * 0.5;
    end else
    begin
      UnderlineThickness := FallbackThickness;
      Result.UnderlineTop := AFontSizePx * 0.1 - UnderlineThickness * 0.5;
    end;
    Result.UnderlineBottom := Result.UnderlineTop + UnderlineThickness;

    // Overline: top of ascent, inset by underline thickness so it sits inside the em-box
    if AHasMetrics then
      Result.OverlineTop := -AMetrics.Ascent + UnderlineThickness
    else
      Result.OverlineTop := -AFontSizePx * 0.8 + UnderlineThickness;
    Result.OverlineBottom := Result.OverlineTop + UnderlineThickness;

    // Line-through: OpenType OS/2 yStrikeoutPosition is signed (positive = above baseline)
    if AHasMetrics and (AMetrics.StrikeoutThickness > 0) then
    begin
      StrikeoutThickness := AMetrics.StrikeoutThickness;
      Result.LineThroughTop := -AMetrics.StrikeoutPosition;
    end else
    begin
      StrikeoutThickness := FallbackThickness;
      if AHasMetrics then
        Result.LineThroughTop := -AMetrics.Ascent * 0.35 - StrikeoutThickness * 0.5
      else
        Result.LineThroughTop := -AFontSizePx * 0.3;
    end;
    Result.LineThroughBottom := Result.LineThroughTop + StrikeoutThickness;
  end;

  function MakeDecorationRect(ALeft, ATop, ARight, ABottom: Single): TArrayOfArrayOfFloatPoint;
  begin
    if (ARight <= ALeft) or (ABottom <= ATop) then
      Exit(nil);
    SetLength(Result, 1);
    SetLength(Result[0], 4);
    Result[0][0] := FloatPoint(ALeft, ATop);
    Result[0][1] := FloatPoint(ARight, ATop);
    Result[0][2] := FloatPoint(ARight, ABottom);
    Result[0][3] := FloatPoint(ALeft, ABottom);
  end;

  procedure EmitDecorationRuns(const ARuns: TTextDecorationRunArray; ARunCount: Integer;
    ARelTop, ARelBottom: Single; AStyler: TSvgNode);
  var
    i: Integer;
    RectPoly: TArrayOfArrayOfFloatPoint;
  begin
    if (AStyler = nil) or (ARunCount = 0) then
      Exit;

    for i := 0 to ARunCount - 1 do
    begin
      RectPoly := MakeDecorationRect(
        ARuns[i].StartX, ARuns[i].BaselineY + ARelTop,
        ARuns[i].EndX,   ARuns[i].BaselineY + ARelBottom);
      if (Length(RectPoly) = 0) then
        Continue;

      if ARuns[i].HasTransform then
      begin
        FTransformation.Push;
        try
          ApplyMatrix(ARuns[i].Transform);
          EmitTextPathData(RectPoly, AStyler);
        finally
          FTransformation.Pop;
        end;
      end else
        EmitTextPathData(RectPoly, AStyler);
    end;
  end;

  procedure ComputeTextLengthAdjust(
    ANode: TSvgTextPositioningNode;
    RefWidth, NaturalWidth: Single;
    CharCount: Integer;
    out ExtraSpacing, ScaleFactor: Single;
    out LengthAdjust: TSvgLengthAdjust);
  var
    TargetLength: Single;
  begin
    ExtraSpacing := 0.0;
    ScaleFactor := 1.0;
    LengthAdjust := ANode.LengthAdjust;

    if (not ANode.HasTextLength) then
      exit;

    TargetLength := ANode.GetSizePx(ANode.TextLength, RefWidth);
    if (TargetLength <= 0) or (NaturalWidth <= 0) then
      exit;

    if (LengthAdjust = laSpacingAndGlyphs) then
      ScaleFactor := TargetLength / NaturalWidth
    else // laSpacing
    if (CharCount > 1) then
      ExtraSpacing := (TargetLength - NaturalWidth) / (CharCount - 1);
  end;

  function ShapeNodeText(
    Canvas: TCustomCanvas32;
    ANode: TSvgTextPositioningNode;
    const Text: string;
    RefLen: Single;
    LetterSpacing: Single;
    ExtraSpacing: Single;
    const RotateArray: TArrayOfFloat;
    out ShapedRun: TShapedGlyphRun32;
    out UseFontKerning: Boolean;
    out ExplicitKerningPx: Single): Boolean;
  var
    TextLayout: TTextLayout;
    DisableLigatures: Boolean;
  begin
    UseFontKerning := ANode.Kerning.IsAuto and (ANode.FontKerning <> kernNone);
    ExplicitKerningPx := 0.0;
    if (not ANode.Kerning.IsAuto) then
      ExplicitKerningPx := ANode.GetKerningPx(RefLen);

    TextLayout := DefaultSvgTextLayout;
    TextLayout.AlignmentHorizontal := TextAlignHorLeft;
    TextLayout.AlignmentVertical := TextAlignVerTop;
    TextLayout.Kerning := UseFontKerning;

    // Per CSS Text / SVG 2 §11.5: disable optional ligatures when letter-spacing,
    // explicit kerning, textLength spacing, or per-character dx/dy/rotate arrays
    // separate individual characters within the run.
    DisableLigatures :=
      (LetterSpacing <> 0.0) or
      (ExplicitKerningPx <> 0.0) or
      (ExtraSpacing <> 0.0) or
      (ANode.HasDx and (Length(ANode.DxArray) > 1)) or
      (ANode.HasDy and (Length(ANode.DyArray) > 1)) or
      (Length(RotateArray) > 1);

    if DisableLigatures then
    begin
      TextLayout.Features[OT_TAG_LIGA] := False;
      TextLayout.Features[OT_TAG_CLIG] := False;
    end;

    Result := Canvas.ShapeText(Text, TextLayout, ShapedRun);
  end;

  function GetBoundaryKerning(
    Canvas: TCustomCanvas32;
    const LastGlyph: TLastGlyphState;
    const FontInfo: TFontInfo;
    const FirstClusterText: string;
    UseFontKerning: Boolean): Single;
  var
    PairText: string;
    LayoutOn, LayoutOff: TTextLayout;
    RunOn, RunOff: TShapedGlyphRun32;
    AdvOn, AdvOff: Single;
    i: Integer;
  begin
    Result := 0.0;
    if (not LastGlyph.Valid) then
      Exit;

    // No kerning across different fonts/styles/etc
    if (LastGlyph.FontSize <> FontInfo.Size) or
       (LastGlyph.FontStyle <> FontInfo.Style) or
       (not UTF8Tools.CompareText(LastGlyph.FontFamily, FontInfo.FontFamily)) then
      Exit;

    if LastGlyph.UseFontKerning and UseFontKerning then
    begin
      if (LastGlyph.LastText = '') or (FirstClusterText = '') then
        Exit;

      PairText := LastGlyph.LastText + FirstClusterText;
      LayoutOn := DefaultSvgTextLayout;
      LayoutOn.Kerning := True;
      // Disable ligatures/contextual alternates so only pure kerning delta is measured
      LayoutOn.Features[OT_TAG_LIGA] := False;
      LayoutOn.Features[OT_TAG_CLIG] := False;
      LayoutOn.Features[OT_TAG_CALT] := False;

      LayoutOff := LayoutOn;
      LayoutOff.Kerning := False;

      if Canvas.ShapeText(PairText, LayoutOn, RunOn) and
         Canvas.ShapeText(PairText, LayoutOff, RunOff) then
      begin
        AdvOn := 0.0;
        for i := 0 to High(RunOn.Clusters) do
          AdvOn := AdvOn + RunOn.Clusters[i].AdvanceX;
        AdvOff := 0.0;
        for i := 0 to High(RunOff.Clusters) do
          AdvOff := AdvOff + RunOff.Clusters[i].AdvanceX;
        Result := AdvOn - AdvOff;
      end;
    end else
    if (not LastGlyph.UseFontKerning) and (LastGlyph.ExplicitKerningPx <> 0.0) then
      Result := LastGlyph.ExplicitKerningPx;
  end;

  procedure MeasureTextSubtree(
    Canvas: TCustomCanvas32;
    ParentNode, CurrentNode: TSvgTextPositioningNode;
    RefLen: Single;
    var TotalWidth: Single;
    var CharCount: Integer;
    var LastGlyph: TLastGlyphState);
  var
    Child: TSvgNode;
    Text, FirstClusterText: string;
    ClusterWidth, LetterSpacing, ChildTargetLength: Single;
    FontSizePx: Integer;
    FontInfo: TFontInfo;
    ShapedRun: TShapedGlyphRun32;
    UseFontKerning: Boolean;
    ExplicitKerningPx: Single;
    c, CharIdx: Integer;
    HasSubtreeTransform: Boolean;
    LastCluster: TTextClusterInfo32;
  begin
    if (CurrentNode = nil) or CurrentNode.IsDisplayNone then
      Exit;

    HasSubtreeTransform := (CurrentNode <> ParentNode) and (not IsIdentityMatrix(CurrentNode.Transform));
    if HasSubtreeTransform then
    begin
      LastGlyph.Valid := False;
      FTransformation.Push;
      ApplyMatrix(CurrentNode.Transform);
    end;
    try
      if (CurrentNode <> ParentNode) and (CurrentNode.HasX or CurrentNode.HasY) then
        LastGlyph.Valid := False;

      if (CurrentNode <> ParentNode) and CurrentNode.HasTextLength then
      begin
        LastGlyph.Valid := False;
        ChildTargetLength := CurrentNode.GetSizePx(CurrentNode.TextLength, RefLen);
        TotalWidth := TotalWidth + ChildTargetLength;
        Inc(CharCount);
      end else
      begin
        Text := string(CurrentNode.TextContent);
        if (Text <> '') then
        begin
          FontSizePx := Round(CurrentNode.GetFontSizePx);
          if FontSizePx <= 0 then
            FontSizePx := 12;

          FontInfo := Default(TFontInfo);
          ResolveFont(CurrentNode, FontSizePx, FontInfo);

          Canvas.Font.Name := string(FontInfo.FontFamily);
          Canvas.Font.Height := -Max(1, FontInfo.Size);
          Canvas.Font.Style := FontInfo.Style;

          LetterSpacing := CurrentNode.GetLetterSpacingPx(RefLen);

          if ShapeNodeText(Canvas, CurrentNode, Text, RefLen, LetterSpacing, 0.0, CurrentNode.Rotate,
               ShapedRun, UseFontKerning, ExplicitKerningPx) and
             (Length(ShapedRun.Clusters) > 0) then
          begin
            if (not CurrentNode.HasDx) and (not CurrentNode.HasDy) then
            begin
              FirstClusterText := Copy(Text, ShapedRun.Clusters[0].TextIndex + 1, ShapedRun.Clusters[0].TextLength);
              TotalWidth := TotalWidth + GetBoundaryKerning(Canvas, LastGlyph, FontInfo, FirstClusterText, UseFontKerning);
            end;

            for c := 0 to High(ShapedRun.Clusters) do
            begin
              Inc(CharCount);
              CharIdx := ShapedRun.Clusters[c].TextIndex;
              if (CurrentNode.HasDx) and (CharIdx <= High(CurrentNode.DxArray)) then
                TotalWidth := TotalWidth + CurrentNode.GetSizePx(CurrentNode.DxArray[CharIdx], RefLen);

              ClusterWidth := ShapedRun.Clusters[c].AdvanceX + LetterSpacing;

              if (not UseFontKerning) and (ExplicitKerningPx <> 0.0) and (c < High(ShapedRun.Clusters)) then
                ClusterWidth := ClusterWidth + ExplicitKerningPx;

              TotalWidth := TotalWidth + ClusterWidth;
            end;

            LastCluster := ShapedRun.Clusters[High(ShapedRun.Clusters)];
            LastGlyph.Valid := True;
            LastGlyph.LastText := Copy(Text, LastCluster.TextIndex + 1, LastCluster.TextLength);
            LastGlyph.FontFamily := FontInfo.FontFamily;
            LastGlyph.FontSize := FontInfo.Size;
            LastGlyph.FontStyle := FontInfo.Style;
            LastGlyph.UseFontKerning := UseFontKerning;
            LastGlyph.ExplicitKerningPx := ExplicitKerningPx;
          end;
        end;

        for Child in CurrentNode.Children do
        begin
          if Child is TSvgTextPositioningNode then
            MeasureTextSubtree(Canvas, ParentNode, TSvgTextPositioningNode(Child), RefLen, TotalWidth, CharCount, LastGlyph);
        end;
      end;
    finally
      if HasSubtreeTransform then
      begin
        LastGlyph.Valid := False;
        FTransformation.Pop;
      end;
    end;
  end;

  // Returns True if ANode's subtree contains an embedded text-chunk break
  // (a descendant other than AChunkStart with explicit x/y, or a <textPath>).
  // Used by MeasureTextChunk to decide whether a node with textLength can
  // contribute its exact TextLength directly to the chunk width, or whether
  // we must descend into it to stop at the inner chunk boundary.
  function SubtreeHasChunkBreak(ANode, AChunkStart: TSvgTextPositioningNode): Boolean;
  var
    Child: TSvgNode;
  begin
    Result := False;
    if (ANode = nil) or ANode.IsDisplayNone then
      Exit;

    if (ANode <> AChunkStart) and (ANode.HasX or ANode.HasY) then
      Exit(True);

    for Child in ANode.Children do
    begin
      if (Child is TSvgTextPathNode) then
        Exit(True);

      if (Child is TSvgTextPositioningNode) and SubtreeHasChunkBreak(TSvgTextPositioningNode(Child), AChunkStart) then
        Exit(True);
    end;
  end;

  // Measures the total horizontal advance of the SVG text chunk established by
  // ChunkStartNode. A text chunk starts at the root <text> or any descendant
  // positioning node with explicit x or y, and ends at the next node with
  // explicit x or y, a <textPath>, or the end of the <text> element.
  //
  // Why walk from ATextNode instead of ChunkStartNode?
  //   1. A chunk started by a nested <tspan x="..."> continues into following
  //      sibling nodes (e.g. <text><tspan x="240">Bot</tspan>tom</text>, where
  //      "tom" is a sibling anonymous span, not a child of the <tspan>).
  //   2. Walking from ATextNode propagates any ancestor textLength spacing/scale
  //      parameters down into the chunk being measured.
  //
  // Started/Stopped partition the DFS into two phases:
  //   - Seek: ignore text and <textPath> subtrees until ChunkStartNode is hit.
  //   - Measure: accumulate cluster advances until the next chunk break or EOF.
  procedure MeasureTextChunk(Canvas: TCustomCanvas32; ChunkStartNode: TSvgTextPositioningNode; out TotalWidth: Single);
  var
    Started, Stopped, HasSeenCluster: Boolean;
    MeasureLastGlyph: TLastGlyphState;

    procedure WalkChunk(CurrentNode: TSvgTextPositioningNode; ExtraSpacing, ScaleFactor: Single; LengthAdjust: TSvgLengthAdjust);
    var
      Child: TSvgNode;
      Text, FirstClusterText: string;
      NaturalClusterWidth, ClusterWidth, LetterSpacing, DxVal, BoundaryKerning: Single;
      NaturalWidth: Single;
      CharCount: Integer;
      SubMeasureLastGlyph: TLastGlyphState;
      NodeExtraSpacing, NodeScaleFactor: Single;
      NodeLengthAdjust: TSvgLengthAdjust;
      FontSizePx: Integer;
      FontInfo: TFontInfo;
      ShapedRun: TShapedGlyphRun32;
      UseFontKerning: Boolean;
      ExplicitKerningPx: Single;
      c, CharIdx: Integer;
      HasNodeTransform: Boolean;
      LastCluster: TTextClusterInfo32;
    begin
      if Stopped or (CurrentNode = nil) or CurrentNode.IsDisplayNone then
        Exit;

      // Seek phase: wait until document-order DFS reaches ChunkStartNode.
      // Measure phase: stop immediately at the start of the next text chunk.
      if (not Started) then
      begin
        if (CurrentNode = ChunkStartNode) then
          Started := True;
      end else
      begin
        if CurrentNode.HasX or CurrentNode.HasY then
        begin
          Stopped := True;
          Exit;
        end;
      end;

      // Handle textLength / lengthAdjust:
      // - If we are inside the target chunk and the node has no internal chunk
      //   break, its exact target TextLength is its total contribution (avoids
      //   accumulating trailing ExtraSpacing drift across child clusters).
      // - Otherwise (before Started, or when an inner chunk break splits the
      //   subtree), compute the per-cluster adjustment factors to pass down.
      if CurrentNode.HasTextLength then
      begin
        if Started and (not SubtreeHasChunkBreak(CurrentNode, ChunkStartNode)) then
        begin
          TotalWidth := TotalWidth + CurrentNode.GetSizePx(CurrentNode.TextLength, FViewportRect.Width);
          MeasureLastGlyph.Valid := False;
          HasSeenCluster := True;
          Exit;
        end;

        NaturalWidth := 0.0;
        CharCount := 0;
        SubMeasureLastGlyph := Default(TLastGlyphState);
        MeasureTextSubtree(Canvas, CurrentNode, CurrentNode, FViewportRect.Width, NaturalWidth, CharCount, SubMeasureLastGlyph);
        ComputeTextLengthAdjust(CurrentNode, FViewportRect.Width, NaturalWidth, CharCount, NodeExtraSpacing, NodeScaleFactor, NodeLengthAdjust);
      end else
      begin
        NodeExtraSpacing := ExtraSpacing;
        NodeScaleFactor := ScaleFactor;
        NodeLengthAdjust := LengthAdjust;
      end;

      HasNodeTransform := False;
      if Started then
      begin
        // A transformed <tspan> breaks cross-span boundary kerning on both
        // entry (here) and exit (after children below), matching rendering.
        HasNodeTransform := (CurrentNode <> ATextNode) and (not IsIdentityMatrix(CurrentNode.Transform));
        if HasNodeTransform then
          MeasureLastGlyph.Valid := False;

        Text := string(CurrentNode.TextContent);
        // Only count relative dx shifts after at least one cluster has been seen;
        // a leading dx before the first cluster shifts the chunk origin itself
        // rather than widening the chunk's total advance.
        if (Text = '') and CurrentNode.HasDx and HasSeenCluster then
        begin
          DxVal := CurrentNode.GetSizePx(CurrentNode.Dx, FViewportRect.Width);
          if (NodeLengthAdjust = laSpacingAndGlyphs) then
            DxVal := DxVal * NodeScaleFactor;
          TotalWidth := TotalWidth + DxVal;
        end;

        if (Text <> '') then
        begin
          FontSizePx := Round(CurrentNode.GetFontSizePx);
          if (FontSizePx <= 0) then
            FontSizePx := 12;

          FontInfo := Default(TFontInfo);
          ResolveFont(CurrentNode, FontSizePx, FontInfo);

          Canvas.Font.Name := string(FontInfo.FontFamily);
          Canvas.Font.Height := -Max(1, FontInfo.Size);
          Canvas.Font.Style := FontInfo.Style;

          LetterSpacing := CurrentNode.GetLetterSpacingPx(FViewportRect.Width);

          if ShapeNodeText(Canvas, CurrentNode, Text, FViewportRect.Width, LetterSpacing, NodeExtraSpacing, CurrentNode.Rotate,
               ShapedRun, UseFontKerning, ExplicitKerningPx) and
             (Length(ShapedRun.Clusters) > 0) then
          begin
            // Mirror ProcessTextPositioningNode's exact advance math so the
            // measured chunk width matches the final rendered pen advance.
            if (not CurrentNode.HasDx) and (not CurrentNode.HasDy) then
            begin
              FirstClusterText := Copy(Text, ShapedRun.Clusters[0].TextIndex + 1, ShapedRun.Clusters[0].TextLength);
              BoundaryKerning := GetBoundaryKerning(Canvas, MeasureLastGlyph, FontInfo, FirstClusterText, UseFontKerning);
              if (NodeLengthAdjust = laSpacingAndGlyphs) then
                BoundaryKerning := BoundaryKerning * NodeScaleFactor;
              TotalWidth := TotalWidth + BoundaryKerning;
            end;

            for c := 0 to High(ShapedRun.Clusters) do
            begin
              CharIdx := ShapedRun.Clusters[c].TextIndex;
              // Same leading-dx rule as above: skip dx before the first cluster.
              if CurrentNode.HasDx and (CharIdx <= High(CurrentNode.DxArray)) and HasSeenCluster then
              begin
                DxVal := CurrentNode.GetSizePx(CurrentNode.DxArray[CharIdx], FViewportRect.Width);
                if (NodeLengthAdjust = laSpacingAndGlyphs) then
                  DxVal := DxVal * NodeScaleFactor;
                TotalWidth := TotalWidth + DxVal;
              end;

              NaturalClusterWidth := ShapedRun.Clusters[c].AdvanceX + LetterSpacing;

              if (not UseFontKerning) and (ExplicitKerningPx <> 0.0) and (c < High(ShapedRun.Clusters)) then
                NaturalClusterWidth := NaturalClusterWidth + ExplicitKerningPx;

              if (NodeLengthAdjust = laSpacingAndGlyphs) then
                ClusterWidth := NaturalClusterWidth * NodeScaleFactor
              else
                ClusterWidth := NaturalClusterWidth;

              TotalWidth := TotalWidth + ClusterWidth + NodeExtraSpacing;
              HasSeenCluster := True;
            end;

            // Track the trailing cluster for cross-tspan boundary kerning
            // against the next span inside this same chunk.
            LastCluster := ShapedRun.Clusters[High(ShapedRun.Clusters)];
            MeasureLastGlyph.Valid := True;
            MeasureLastGlyph.LastText := Copy(Text, LastCluster.TextIndex + 1, LastCluster.TextLength);
            MeasureLastGlyph.FontFamily := FontInfo.FontFamily;
            MeasureLastGlyph.FontSize := FontInfo.Size;
            MeasureLastGlyph.FontStyle := FontInfo.Style;
            MeasureLastGlyph.UseFontKerning := UseFontKerning;
            MeasureLastGlyph.ExplicitKerningPx := ExplicitKerningPx;
          end;
        end;
      end;

      for Child in CurrentNode.Children do
      begin
        if (Child is TSvgTextPathNode) then
        begin
          // Skip <textPath> subtrees encountered before ChunkStartNode;
          // once inside the target chunk, a <textPath> terminates the chunk.
          if Started then
          begin
            Stopped := True;
            Exit;
          end;
        end else
        if (Child is TSvgTextPositioningNode) then
        begin
          WalkChunk(TSvgTextPositioningNode(Child), NodeExtraSpacing, NodeScaleFactor, NodeLengthAdjust);
          if Stopped then
            Exit;
        end;
      end;

      if Started and HasNodeTransform then
        MeasureLastGlyph.Valid := False;
    end;

  begin
    TotalWidth := 0.0;
    Started := False;
    Stopped := False;
    HasSeenCluster := False;
    MeasureLastGlyph := Default(TLastGlyphState);
    WalkChunk(ATextNode, 0.0, 1.0, laSpacing);
  end;

  procedure RenderTextPathSubtree(
    Canvas: TCustomCanvas32;
    ParentNode, CurrentNode: TSvgTextPositioningNode;
    const PathPts: TArrayOfArrayOfFloatPoint;
    var ActiveDy: Single;
    TotalLen: Single;
    var CurrentDistance: Single;
    ExtraSpacing, ScaleFactor: Single;
    LengthAdjust: TSvgLengthAdjust;
    var LastGlyph: TLastGlyphState);
  var
    Child: TSvgNode;
    Text, FirstClusterText: string;
    NaturalClusterWidth, ClusterWidth, TangAngle, RadAngle, NormX, NormY, BaseX, BaseY, DxVal, LetterSpacing, GlyphPenX: Single;
    FontSizePx: Integer;
    FontInfo: TFontInfo;
    TextLayout: TTextLayout;
    Point: TFloatPoint;
    RotationMat: TFloatMatrixHelper;
    c, g, CharIdx: Integer;
    FontFaceMetrics: TFontFaceMetrics32;
    ShapedRun: TShapedGlyphRun32;
    Cluster, LastCluster: TTextClusterInfo32;
    Glyph: TShapedGlyph32;
    UseFontKerning: Boolean;
    ExplicitKerningPx, BoundaryKerning: Single;
    RotateArray: TArrayOfFloat;
    CharacterRotationAngle: Single;
    HasSubtreeTransform: Boolean;
    ChildExtraSpacing, ChildScaleFactor: Single;
    ChildLengthAdjust: TSvgLengthAdjust;
    NodeExtraSpacing, NodeScaleFactor: Single;
    NodeLengthAdjust: TSvgLengthAdjust;
    ChildNaturalWidth: Single;
    ChildCharCount: Integer;
    MeasureLastGlyph: TLastGlyphState;
    HasFontMetrics: Boolean;
    UnderlineStyler, OverlineStyler, LineThroughStyler: TSvgNode;
    HasDecorations: Boolean;
    DecoMetrics: TTextDecorationMetrics;
    DecoRect: TArrayOfArrayOfFloatPoint;
    CellTop, CellBottom: Single;
  begin
    if (CurrentNode = nil) or CurrentNode.IsDisplayNone then
      Exit;

    HasSubtreeTransform := (CurrentNode <> ParentNode) and (not IsIdentityMatrix(CurrentNode.Transform));
    if HasSubtreeTransform then
    begin
      LastGlyph.Valid := False;
      FTransformation.Push;
      ApplyMatrix(CurrentNode.Transform);
    end;
    try
      if (CurrentNode <> ParentNode) and CurrentNode.HasTextLength then
      begin
        LastGlyph.Valid := False;
        ChildNaturalWidth := 0.0;
        ChildCharCount := 0;
        MeasureLastGlyph := Default(TLastGlyphState);
        MeasureTextSubtree(Canvas, CurrentNode, CurrentNode, TotalLen, ChildNaturalWidth, ChildCharCount, MeasureLastGlyph);
        ComputeTextLengthAdjust(CurrentNode, TotalLen, ChildNaturalWidth, ChildCharCount, ChildExtraSpacing, ChildScaleFactor, ChildLengthAdjust);
        NodeExtraSpacing := ChildExtraSpacing;
        NodeScaleFactor := ChildScaleFactor;
        NodeLengthAdjust := ChildLengthAdjust;
      end else
      begin
        NodeExtraSpacing := ExtraSpacing;
        NodeScaleFactor := ScaleFactor;
        NodeLengthAdjust := LengthAdjust;
      end;

      Text := string(CurrentNode.TextContent);
      if (Text <> '') then
      begin
        FontSizePx := Round(CurrentNode.GetFontSizePx);
        if FontSizePx <= 0 then
          FontSizePx := 12;

        FontInfo := Default(TFontInfo);
        ResolveFont(CurrentNode, FontSizePx, FontInfo);

        Canvas.Font.Name := string(FontInfo.FontFamily);
        Canvas.Font.Height := -Max(1, FontInfo.Size);
        Canvas.Font.Style := FontInfo.Style;

        if (not AMeasureOnly) and CurrentNode.Visible and (not IsRenderingClipPath) then
        begin
          UnderlineStyler := CurrentNode.GetTextDecorationStyler(tdUnderline, ATextNode);
          OverlineStyler := CurrentNode.GetTextDecorationStyler(tdOverline, ATextNode);
          LineThroughStyler := CurrentNode.GetTextDecorationStyler(tdLineThrough, ATextNode);
          HasDecorations := (UnderlineStyler <> nil) or (OverlineStyler <> nil) or (LineThroughStyler <> nil);
        end else
        begin
          UnderlineStyler := nil;
          OverlineStyler := nil;
          LineThroughStyler := nil;
          HasDecorations := False;
        end;

        if HasDecorations or CollectGlyphs then
        begin
          TextLayout := DefaultSvgTextLayout;
          HasFontMetrics := Canvas.GetFontFaceMetrics(TextLayout, FontFaceMetrics);
        end else
          HasFontMetrics := False;

        if HasDecorations then
          DecoMetrics := ComputeDecorationMetrics(FontFaceMetrics, HasFontMetrics, FontSizePx);

        // Typographic character-cell height spans baseline - Ascent to baseline - Descent
        // (Descent is negative in TFontFaceMetrics32). Fall back to -0.8*em..+0.2*em when
        // font face metrics are unavailable.
        if HasFontMetrics and (FontFaceMetrics.Ascent > FontFaceMetrics.Descent) then
        begin
          CellTop := -FontFaceMetrics.Ascent;
          CellBottom := -FontFaceMetrics.Descent;
        end else
        begin
          CellTop := -FontSizePx * 0.8;
          CellBottom := FontSizePx * 0.2;
        end;

        if (Length(CurrentNode.Rotate) = 0) and (CurrentNode.Parent <> nil) and (CurrentNode.Parent is TSvgTextPositioningNode) then
          RotateArray := TSvgTextPositioningNode(CurrentNode.Parent).Rotate
        else
          RotateArray := CurrentNode.Rotate;

        LetterSpacing := CurrentNode.GetLetterSpacingPx(FViewportRect.Width);

        if ShapeNodeText(Canvas, CurrentNode, Text, TotalLen, LetterSpacing, NodeExtraSpacing, RotateArray,
             ShapedRun, UseFontKerning, ExplicitKerningPx) and
           (Length(ShapedRun.Clusters) > 0) then
        begin
          if (not CurrentNode.HasDx) and (not CurrentNode.HasDy) then
          begin
            FirstClusterText := Copy(Text, ShapedRun.Clusters[0].TextIndex + 1, ShapedRun.Clusters[0].TextLength);
            BoundaryKerning := GetBoundaryKerning(Canvas, LastGlyph, FontInfo, FirstClusterText, UseFontKerning);
            if (NodeLengthAdjust = laSpacingAndGlyphs) then
              BoundaryKerning := BoundaryKerning * NodeScaleFactor;
            CurrentDistance := CurrentDistance + BoundaryKerning;
          end;

          CharacterRotationAngle := 0;
          for c := 0 to High(ShapedRun.Clusters) do
          begin
            Cluster := ShapedRun.Clusters[c];
            CharIdx := Cluster.TextIndex;

            if (CurrentNode.HasDx) and (CharIdx <= High(CurrentNode.DxArray)) then
            begin
              DxVal := CurrentNode.GetSizePx(CurrentNode.DxArray[CharIdx], TotalLen);
              if (NodeLengthAdjust = laSpacingAndGlyphs) then
                DxVal := DxVal * NodeScaleFactor;
              CurrentDistance := CurrentDistance + DxVal;
            end;

            if (CurrentNode.HasDy) and (CharIdx <= High(CurrentNode.DyArray)) then
              ActiveDy := ActiveDy + CurrentNode.GetSizePx(CurrentNode.DyArray[CharIdx], FViewportRect.Height);

            if (CharIdx <= High(RotateArray)) then
              CharacterRotationAngle := RotateArray[CharIdx]
            else
            if (Length(RotateArray) > 0) then
              CharacterRotationAngle := RotateArray[High(RotateArray)];

            NaturalClusterWidth := Cluster.AdvanceX + LetterSpacing;

            if (not UseFontKerning) and (ExplicitKerningPx <> 0.0) and (c < High(ShapedRun.Clusters)) then
              NaturalClusterWidth := NaturalClusterWidth + ExplicitKerningPx;

            if (NodeLengthAdjust = laSpacingAndGlyphs) then
              ClusterWidth := NaturalClusterWidth * NodeScaleFactor
            else
              ClusterWidth := NaturalClusterWidth;

            if (CollectGlyphs or (((not Cluster.IsWhitespace) or HasDecorations) and CurrentNode.Visible)) and
               (GetPointAndTangentAtDistance(PathPts, CurrentDistance + ClusterWidth * 0.5, Point, TangAngle)) then
            begin
              BaseX := Point.X;
              BaseY := Point.Y;

              if (ActiveDy <> 0) then
              begin
                RadAngle := DegToRad(TangAngle);
                GR32_Math.SinCos(RadAngle, NormX, NormY);
                // Normal vector (-sin(Angle), cos(Angle)) perpendicular to path tangent
                BaseX := BaseX - ActiveDy * NormX;
                BaseY := BaseY + ActiveDy * NormY;
              end;

              RotationMat.Matrix := IdentityMatrix;
              if (NodeLengthAdjust = laSpacingAndGlyphs) and (NodeScaleFactor <> 1.0) then
                RotationMat.Scale(NodeScaleFactor, 1.0);
              RotationMat.Rotate(TangAngle + CharacterRotationAngle);
              RotationMat.Translate(BaseX, BaseY);

              FTransformation.Push;
              try
                ApplyMatrix(RotationMat.Matrix);

                // Include whitespace and visibility="hidden" clusters in objectBoundingBox
                // (using Cluster.AdvanceX so trailing letter-spacing is excluded).
                if CollectGlyphs then
                  AccumulateTextCellBounds(FloatRect(
                    -NaturalClusterWidth * 0.5, CellTop,
                    -NaturalClusterWidth * 0.5 + Cluster.AdvanceX, CellBottom));

                if (not AMeasureOnly) and CurrentNode.Visible then
                begin
                  // Paint order (SVG 1.1 §10.10): underline, overline, glyph, line-through
                  if (UnderlineStyler <> nil) then
                  begin
                    DecoRect := MakeDecorationRect(-NaturalClusterWidth * 0.5, DecoMetrics.UnderlineTop,
                      NaturalClusterWidth * 0.5, DecoMetrics.UnderlineBottom);
                    if (Length(DecoRect) > 0) then
                      EmitTextPathData(DecoRect, UnderlineStyler);
                  end;

                  if (OverlineStyler <> nil) then
                  begin
                    DecoRect := MakeDecorationRect(-NaturalClusterWidth * 0.5, DecoMetrics.OverlineTop,
                      NaturalClusterWidth * 0.5, DecoMetrics.OverlineBottom);
                    if (Length(DecoRect) > 0) then
                      EmitTextPathData(DecoRect, OverlineStyler);
                  end;

                  if (not Cluster.IsWhitespace) then
                  begin
                    Canvas.Clear;
                    Canvas.BeginUpdate;
                    try
                      // Vectorize all shaped glyphs in the cluster (base + combining marks)
                      GlyphPenX := -NaturalClusterWidth * 0.5;
                      for g := Cluster.GlyphIndex to Cluster.GlyphIndex + Cluster.GlyphCount - 1 do
                      begin
                        Glyph := ShapedRun.Glyphs[g];
                        Canvas.RenderShapedGlyph(Glyph.GlyphID, GlyphPenX + Glyph.AdvanceOffset, -Glyph.AscenderOffset);
                        GlyphPenX := GlyphPenX + Glyph.AdvanceX;
                      end;

                      // ...and rasterize them
                      if (Canvas.Path <> nil) then
                        EmitTextPathData(Canvas.Path, CurrentNode);
                    finally
                      Canvas.Clear;
                      Canvas.EndUpdate;
                    end;
                  end;

                  if (LineThroughStyler <> nil) then
                  begin
                    DecoRect := MakeDecorationRect(-NaturalClusterWidth * 0.5, DecoMetrics.LineThroughTop,
                      NaturalClusterWidth * 0.5, DecoMetrics.LineThroughBottom);
                    if (Length(DecoRect) > 0) then
                      EmitTextPathData(DecoRect, LineThroughStyler);
                  end;
                end;
              finally
                FTransformation.Pop;
              end;
            end;

            CurrentDistance := CurrentDistance + ClusterWidth + NodeExtraSpacing;
          end;

          LastCluster := ShapedRun.Clusters[High(ShapedRun.Clusters)];
          LastGlyph.Valid := True;
          LastGlyph.LastText := Copy(Text, LastCluster.TextIndex + 1, LastCluster.TextLength);
          LastGlyph.FontFamily := FontInfo.FontFamily;
          LastGlyph.FontSize := FontInfo.Size;
          LastGlyph.FontStyle := FontInfo.Style;
          LastGlyph.UseFontKerning := UseFontKerning;
          LastGlyph.ExplicitKerningPx := ExplicitKerningPx;
        end;
      end;

      for Child in CurrentNode.Children do
      begin
        if (Child is TSvgTextPositioningNode) then
          RenderTextPathSubtree(Canvas, ParentNode, TSvgTextPositioningNode(Child), PathPts, ActiveDy, TotalLen, CurrentDistance, NodeExtraSpacing, NodeScaleFactor, NodeLengthAdjust, LastGlyph);
      end;
    finally
      if HasSubtreeTransform then
      begin
        LastGlyph.Valid := False;
        FTransformation.Pop;
      end;
    end;
  end;

  // Evaluates path arc length and places glyphs at interpolated path distance points
  // aligned to segment tangent orientation angles.
  procedure ProcessTextPathNode(ANode: TSvgTextPathNode; Canvas: TCustomCanvas32);
  var
    PathPts: TArrayOfArrayOfFloatPoint;
    PolyClosed: TArray<boolean>;
    TotalLen, Offset, CurrentDistance, NaturalWidth, TextWidth, ExtraSpacing, ScaleFactor: Single;
    CharCount: Integer;
    HasNodeTransform: Boolean;
    ActiveDy: Single;
    LengthAdjust: TSvgLengthAdjust;
    LastGlyph: TLastGlyphState;
  begin
    if (ANode = nil) or ANode.IsDisplayNone then
      Exit;

    if (ANode.ResolvedPathNode = nil) then
      Exit;

    HasNodeTransform := not IsIdentityMatrix(ANode.Transform);

    if HasNodeTransform then
      FTransformation.Push;
    try
      if HasNodeTransform then
        ApplyMatrix(ANode.Transform);

      FTransformation.Push;
      try

        FTransformation.Clear(ANode.ResolvedPathNode.Transform);

        PathPts := ANode.ResolvedPathNode.GetPathData(FViewportRect, FTransformation, PolyClosed);

      finally
        FTransformation.Pop;
      end;

      if Length(PathPts) = 0 then
        Exit;

      TotalLen := GetTotalPathLength(PathPts, PolyClosed);
      if TotalLen <= 0 then
        Exit;

      Offset := ANode.GetSizePx(ANode.StartOffset, TotalLen);
      if (ANode.ResolvedPathNode <> nil) and ANode.ResolvedPathNode.HasPathLength and
         (ANode.ResolvedPathNode.PathLength > 0) and (ANode.StartOffset.UnitType <> suPercent) then
        Offset := Offset * (TotalLen / ANode.ResolvedPathNode.PathLength);

      NaturalWidth := 0.0;
      CharCount := 0;
      LastGlyph := Default(TLastGlyphState);
      MeasureTextSubtree(Canvas, ANode, ANode, TotalLen, NaturalWidth, CharCount, LastGlyph);

      ComputeTextLengthAdjust(ANode, FViewportRect.Width, NaturalWidth, CharCount, ExtraSpacing, ScaleFactor, LengthAdjust);

      if ANode.HasTextLength then
        TextWidth := ANode.GetSizePx(ANode.TextLength, FViewportRect.Width)
      else
        TextWidth := NaturalWidth;

      if (ANode.TextAnchor <> taStart) then
      begin
        if (ANode.TextAnchor in [taMiddle, taEnd]) then
        begin
          case ANode.TextAnchor of
            taMiddle: Offset := Offset - TextWidth * 0.5;
            taEnd: Offset := Offset - TextWidth;
          end;
        end;
      end;

      CurrentDistance := Offset;
      ActiveDy := 0;
      LastGlyph := Default(TLastGlyphState);
      RenderTextPathSubtree(Canvas, ANode, ANode, PathPts, ActiveDy, TotalLen, CurrentDistance, ExtraSpacing, ScaleFactor, LengthAdjust, LastGlyph);
    finally
      if HasNodeTransform then
        FTransformation.Pop;
    end;
  end;

  procedure ProcessTextPositioningNode(
    ANode: TSvgTextPositioningNode;
    Canvas: TCustomCanvas32;
    var Cursor: TFloatPoint;
    var LastGlyph: TLastGlyphState;
    InheritedExtraSpacing: Single = 0.0;
    InheritedScaleFactor: Single = 1.0;
    InheritedLengthAdjust: TSvgLengthAdjust = laSpacing);
  var
    Child: TSvgNode;
    Text, FirstClusterText: string;
    NaturalClusterWidth, ClusterWidth, LetterSpacing, DxVal, DyVal, GlyphPenX: Single;
    FontSizePx: Integer;
    FontInfo: TFontInfo;
    TextLayout: TTextLayout;
    DrawPoint: TFloatPoint;
    TransformMat: TFloatMatrixHelper;
    HasNodeTransform, HasGlyphTransform, BatchOpen, StartsChunk: Boolean;
    c, g, CharIdx, CharCount: Integer;
    CharacterRotationAngle: Single;
    FontFaceMetrics: TFontFaceMetrics32;
    ShapedRun: TShapedGlyphRun32;
    Cluster, LastCluster: TTextClusterInfo32;
    Glyph: TShapedGlyph32;
    UseFontKerning: Boolean;
    ExplicitKerningPx, BoundaryKerning: Single;
    NaturalWidth, ChunkWidth: Single;
    ActiveExtraSpacing, ActiveScaleFactor: Single;
    ActiveLengthAdjust: TSvgLengthAdjust;
    MeasureLastGlyph: TLastGlyphState;
    HasFontMetrics: Boolean;
    UnderlineStyler, OverlineStyler, LineThroughStyler: TSvgNode;
    HasDecorations: Boolean;
    DecoMetrics: TTextDecorationMetrics;
    DecoRuns: TTextDecorationRunArray;
    DecoRunCount: Integer;
    SimPoint: TFloatPoint;
    SimRotation, SimDx, SimDy, SimNaturalWidth, SimClusterWidth, SimBaselineY: Single;
    SimMat: TFloatMatrixHelper;
    CanMergeRun: Boolean;
    CellTop, CellBottom: Single;

    procedure FlushGlyphBatch;
    begin
      if (not BatchOpen) then
        Exit;
      try
        if (Canvas.Path <> nil) then
          EmitTextPathData(Canvas.Path, ANode);
      finally
        Canvas.Clear;
        Canvas.EndUpdate;
        BatchOpen := False;
      end;
    end;

  begin
    if (ANode = nil) or ANode.IsDisplayNone then
      Exit;

    HasNodeTransform := (ANode <> ATextNode) and (not IsIdentityMatrix(ANode.Transform));

    if HasNodeTransform then
    begin
      LastGlyph.Valid := False;
      FTransformation.Push;
    end;
    try
      if HasNodeTransform then
        ApplyMatrix(ANode.Transform);

      Text := string(ANode.TextContent);

      if ANode.HasX then
      begin
        Cursor.X := ANode.GetSizePx(ANode.X, FViewportRect.Width);
        LastGlyph.Valid := False;
      end;
      // When Text is non-empty, DxArray[0] / DyArray[0] are applied per-cluster
      // in the glyph loop below; only shift Cursor here for container nodes
      // without direct text content (e.g. <text dy="..."><tspan>...</tspan></text>).
      if (Text = '') and ANode.HasDx then
        Cursor.X := Cursor.X + ANode.GetSizePx(ANode.Dx, FViewportRect.Width);

      if ANode.HasY then
      begin
        Cursor.Y := ANode.GetSizePx(ANode.Y, FViewportRect.Height);
        LastGlyph.Valid := False;
      end;
      if (Text = '') and ANode.HasDy then
        Cursor.Y := Cursor.Y + ANode.GetSizePx(ANode.Dy, FViewportRect.Height);

      // Compute local textLength and lengthAdjust parameters if specified on ANode
      if ANode.HasTextLength then
      begin
        LastGlyph.Valid := False;
        NaturalWidth := 0.0;
        CharCount := 0;
        MeasureLastGlyph := Default(TLastGlyphState);
        MeasureTextSubtree(Canvas, ANode, ANode, FViewportRect.Width, NaturalWidth, CharCount, MeasureLastGlyph);
        ComputeTextLengthAdjust(ANode, FViewportRect.Width, NaturalWidth, CharCount, ActiveExtraSpacing, ActiveScaleFactor, ActiveLengthAdjust);
      end else
      begin
        ActiveExtraSpacing := InheritedExtraSpacing;
        ActiveScaleFactor := InheritedScaleFactor;
        ActiveLengthAdjust := InheritedLengthAdjust;
      end;

      // Per SVG 1.1 §10.9.1 / SVG 2 §11.6.1, text-anchor applies once per text chunk
      // (established by the root <text> or a positioning element with explicit x or y)
      // using the total advance of the entire chunk. Any text-anchor inherited by or
      // explicitly set on an inline <tspan> without x/y is intentionally ignored so
      // subsequent spans continue sequentially instead of re-anchoring and overlapping.
      StartsChunk := (ANode = ATextNode) or ANode.HasX or ANode.HasY;
      if StartsChunk and (ANode.TextAnchor <> taStart) then
      begin
        MeasureTextChunk(Canvas, ANode, ChunkWidth);
        case ANode.TextAnchor of
          taMiddle: Cursor.X := Cursor.X - ChunkWidth * 0.5;
          taEnd:    Cursor.X := Cursor.X - ChunkWidth;
        end;
      end;

      if (Text <> '') then
      begin
        FontSizePx := Round(ANode.GetFontSizePx);
        if FontSizePx <= 0 then
          FontSizePx := 12;

        FontInfo := Default(TFontInfo);
        ResolveFont(ANode, FontSizePx, FontInfo);

        Canvas.Font.Name := string(FontInfo.FontFamily);
        Canvas.Font.Height := -Max(1, FontInfo.Size);
        Canvas.Font.Style := FontInfo.Style;

        LetterSpacing := ANode.GetLetterSpacingPx(FViewportRect.Width);

        if ShapeNodeText(Canvas, ANode, Text, FViewportRect.Width, LetterSpacing, ActiveExtraSpacing, ANode.Rotate,
             ShapedRun, UseFontKerning, ExplicitKerningPx) and
           (Length(ShapedRun.Clusters) > 0) then
        begin
          // Apply cross-tspan boundary kerning when continuing seamlessly within the same text chunk
          if (not ANode.HasDx) and (not ANode.HasDy) then
          begin
            FirstClusterText := Copy(Text, ShapedRun.Clusters[0].TextIndex + 1, ShapedRun.Clusters[0].TextLength);
            BoundaryKerning := GetBoundaryKerning(Canvas, LastGlyph, FontInfo, FirstClusterText, UseFontKerning);
            if (ActiveLengthAdjust = laSpacingAndGlyphs) then
              BoundaryKerning := BoundaryKerning * ActiveScaleFactor;
            Cursor.X := Cursor.X + BoundaryKerning;
          end;

          // DrawPoint starts directly at Cursor because text-anchor was already
          // applied once at the chunk start above. DrawPoint.Y is the baseline Y
          // (matching Canvas.RenderShapedGlyph).
          DrawPoint.X := Cursor.X;
          DrawPoint.Y := Cursor.Y;

          // Resolve text-decoration stylers and build decoration runs (SVG 1.1 §10.10)
          DecoRuns := nil;
          DecoRunCount := 0;
          HasDecorations := False;
          UnderlineStyler := nil;
          OverlineStyler := nil;
          LineThroughStyler := nil;
          if (not AMeasureOnly) and ANode.Visible and (not IsRenderingClipPath) then
          begin
            UnderlineStyler := ANode.GetTextDecorationStyler(tdUnderline, ATextNode);
            OverlineStyler := ANode.GetTextDecorationStyler(tdOverline, ATextNode);
            LineThroughStyler := ANode.GetTextDecorationStyler(tdLineThrough, ATextNode);
            HasDecorations := (UnderlineStyler <> nil) or (OverlineStyler <> nil) or (LineThroughStyler <> nil);
          end;

          if HasDecorations or CollectGlyphs then
          begin
            TextLayout := DefaultSvgTextLayout;
            HasFontMetrics := Canvas.GetFontFaceMetrics(TextLayout, FontFaceMetrics);
          end else
            HasFontMetrics := False;
          // Typographic character-cell height spans baseline - Ascent to baseline - Descent
          // (Descent is negative in TFontFaceMetrics32). Fall back to -0.8*em..+0.2*em when
          // font face metrics are unavailable.
          if HasFontMetrics and (FontFaceMetrics.Ascent > FontFaceMetrics.Descent) then
          begin
            CellTop := -FontFaceMetrics.Ascent;
            CellBottom := -FontFaceMetrics.Descent;
          end else
          begin
            CellTop := -FontSizePx * 0.8;
            CellBottom := FontSizePx * 0.2;
          end;

          if HasDecorations then
          begin
            DecoMetrics := ComputeDecorationMetrics(FontFaceMetrics, HasFontMetrics, FontSizePx);
            SetLength(DecoRuns, Length(ShapedRun.Clusters));
            SimPoint := DrawPoint;
            SimRotation := 0.0;

            for c := 0 to High(ShapedRun.Clusters) do
            begin
              Cluster := ShapedRun.Clusters[c];
              CharIdx := Cluster.TextIndex;

              SimDx := 0.0;
              if (ANode.HasDx) and (CharIdx <= High(ANode.DxArray)) then
              begin
                SimDx := ANode.GetSizePx(ANode.DxArray[CharIdx], FViewportRect.Width);
                if (ActiveLengthAdjust = laSpacingAndGlyphs) then
                  SimDx := SimDx * ActiveScaleFactor;
                SimPoint.X := SimPoint.X + SimDx;
              end;

              SimDy := 0.0;
              if (ANode.HasDy) and (CharIdx <= High(ANode.DyArray)) then
              begin
                SimDy := ANode.GetSizePx(ANode.DyArray[CharIdx], FViewportRect.Height);
                SimPoint.Y := SimPoint.Y + SimDy;
              end;

              if (CharIdx <= High(ANode.Rotate)) then
                SimRotation := ANode.Rotate[CharIdx]
              else
              if (Length(ANode.Rotate) > 0) then
                SimRotation := ANode.Rotate[High(ANode.Rotate)];

              SimNaturalWidth := Cluster.AdvanceX + LetterSpacing;

              if (not UseFontKerning) and (ExplicitKerningPx <> 0.0) and (c < High(ShapedRun.Clusters)) then
                SimNaturalWidth := SimNaturalWidth + ExplicitKerningPx;

              if (ActiveLengthAdjust = laSpacingAndGlyphs) then
                SimClusterWidth := SimNaturalWidth * ActiveScaleFactor
              else
                SimClusterWidth := SimNaturalWidth;

              SimBaselineY := SimPoint.Y;

              CanMergeRun := (DecoRunCount > 0) and
                             (SimRotation = 0.0) and
                             (not DecoRuns[DecoRunCount - 1].HasTransform) and
                             (SimDy = 0.0) and
                             ((c = 0) or (SimDx = 0.0)) and
                             (Abs(DecoRuns[DecoRunCount - 1].BaselineY - SimBaselineY) < 1e-4);

              if CanMergeRun then
                DecoRuns[DecoRunCount - 1].EndX := SimPoint.X + SimClusterWidth
              else
              begin
                DecoRuns[DecoRunCount].StartX := SimPoint.X;
                DecoRuns[DecoRunCount].BaselineY := SimBaselineY;
                if SimRotation <> 0.0 then
                begin
                  SimMat.Matrix := IdentityMatrix;
                  if (ActiveLengthAdjust = laSpacingAndGlyphs) and (ActiveScaleFactor <> 1.0) then
                  begin
                    SimMat.Translate(-SimPoint.X, -SimBaselineY);
                    SimMat.Scale(ActiveScaleFactor, 1.0);
                    SimMat.Rotate(SimRotation);
                    SimMat.Translate(SimPoint.X, SimBaselineY);
                    DecoRuns[DecoRunCount].EndX := SimPoint.X + SimNaturalWidth;
                  end else
                  begin
                    SimMat.Rotate(SimPoint.X, SimBaselineY, SimRotation);
                    DecoRuns[DecoRunCount].EndX := SimPoint.X + SimClusterWidth;
                  end;
                  DecoRuns[DecoRunCount].HasTransform := True;
                  DecoRuns[DecoRunCount].Transform := SimMat.Matrix;
                end else
                begin
                  DecoRuns[DecoRunCount].EndX := SimPoint.X + SimClusterWidth;
                  DecoRuns[DecoRunCount].HasTransform := False;
                end;
                Inc(DecoRunCount);
              end;

              SimPoint.X := SimPoint.X + SimClusterWidth + ActiveExtraSpacing;
            end;

            // Paint order (SVG 1.1 §10.10): underline, overline, then glyphs
            EmitDecorationRuns(DecoRuns, DecoRunCount, DecoMetrics.UnderlineTop, DecoMetrics.UnderlineBottom, UnderlineStyler);
            EmitDecorationRuns(DecoRuns, DecoRunCount, DecoMetrics.OverlineTop, DecoMetrics.OverlineBottom, OverlineStyler);
          end;

          CharacterRotationAngle := 0.0;
          BatchOpen := False;
          try
            for c := 0 to High(ShapedRun.Clusters) do
            begin
              Cluster := ShapedRun.Clusters[c];
              CharIdx := Cluster.TextIndex;

              if (ANode.HasDx) and (CharIdx <= High(ANode.DxArray)) then
              begin
                DxVal := ANode.GetSizePx(ANode.DxArray[CharIdx], FViewportRect.Width);
                if (ActiveLengthAdjust = laSpacingAndGlyphs) then
                  DxVal := DxVal * ActiveScaleFactor;
                DrawPoint.X := DrawPoint.X + DxVal;
              end;

              if (ANode.HasDy) and (CharIdx <= High(ANode.DyArray)) then
              begin
                DyVal := ANode.GetSizePx(ANode.DyArray[CharIdx], FViewportRect.Height);
                DrawPoint.Y := DrawPoint.Y + DyVal;
              end;

              // Get the rotation angle. If there's too few we just reuse the previous (we know there's at least one)
              if (CharIdx <= High(ANode.Rotate)) then
                CharacterRotationAngle := ANode.Rotate[CharIdx]
              else
              if (Length(ANode.Rotate) > 0) then
                CharacterRotationAngle := ANode.Rotate[High(ANode.Rotate)];

              NaturalClusterWidth := Cluster.AdvanceX + LetterSpacing;

              if (not UseFontKerning) and (ExplicitKerningPx <> 0.0) and (c < High(ShapedRun.Clusters)) then
                NaturalClusterWidth := NaturalClusterWidth + ExplicitKerningPx;

              if (ActiveLengthAdjust = laSpacingAndGlyphs) then
                ClusterWidth := NaturalClusterWidth * ActiveScaleFactor
              else
                ClusterWidth := NaturalClusterWidth;

              HasGlyphTransform :=
                (CharacterRotationAngle <> 0.0) or
                ((ActiveLengthAdjust = laSpacingAndGlyphs) and (ActiveScaleFactor <> 1.0));

              if (not HasGlyphTransform) then
              begin
                // Include whitespace and visibility="hidden" clusters in objectBoundingBox
                // (using Cluster.AdvanceX so trailing letter-spacing is excluded).
                if CollectGlyphs then
                  AccumulateTextCellBounds(FloatRect(
                    DrawPoint.X, DrawPoint.Y + CellTop,
                    DrawPoint.X + Cluster.AdvanceX, DrawPoint.Y + CellBottom));

                if (not AMeasureOnly) and (not Cluster.IsWhitespace) and ANode.Visible then
                begin
                  // Batch consecutive untransformed glyphs into a single polypolygon
                  if (not BatchOpen) then
                  begin
                    Canvas.Clear;
                    Canvas.BeginUpdate;
                    BatchOpen := True;
                  end;

                  GlyphPenX := DrawPoint.X;
                  for g := Cluster.GlyphIndex to Cluster.GlyphIndex + Cluster.GlyphCount - 1 do
                  begin
                    Glyph := ShapedRun.Glyphs[g];
                    Canvas.RenderShapedGlyph(Glyph.GlyphID, GlyphPenX + Glyph.AdvanceOffset, DrawPoint.Y - Glyph.AscenderOffset);
                    GlyphPenX := GlyphPenX + Glyph.AdvanceX;
                  end;
                end;
              end else
              if CollectGlyphs or ((not Cluster.IsWhitespace) and ANode.Visible) then
              begin
                // Flush any preceding untransformed batch before pushing per-glyph TransformMat.
                FlushGlyphBatch;

                TransformMat.Matrix := IdentityMatrix;
                if (ActiveLengthAdjust = laSpacingAndGlyphs) and (ActiveScaleFactor <> 1.0) then
                begin
                  TransformMat.Translate(-DrawPoint.X, -DrawPoint.Y);
                  TransformMat.Scale(ActiveScaleFactor, 1.0);
                  if CharacterRotationAngle <> 0 then
                    TransformMat.Rotate(CharacterRotationAngle);
                  TransformMat.Translate(DrawPoint.X, DrawPoint.Y);
                end else
                if CharacterRotationAngle <> 0 then
                  TransformMat.Rotate(DrawPoint.X, DrawPoint.Y, CharacterRotationAngle);

                FTransformation.Push;
                try
                  if not IsIdentityMatrix(TransformMat.Matrix) then
                    ApplyMatrix(TransformMat.Matrix);

                  if CollectGlyphs then
                    AccumulateTextCellBounds(FloatRect(
                      DrawPoint.X, DrawPoint.Y + CellTop,
                      DrawPoint.X + Cluster.AdvanceX, DrawPoint.Y + CellBottom));

                  if (not AMeasureOnly) and (not Cluster.IsWhitespace) and ANode.Visible then
                  begin
                    Canvas.Clear;
                    Canvas.BeginUpdate;
                    try
                      GlyphPenX := DrawPoint.X;
                      for g := Cluster.GlyphIndex to Cluster.GlyphIndex + Cluster.GlyphCount - 1 do
                      begin
                        Glyph := ShapedRun.Glyphs[g];
                        Canvas.RenderShapedGlyph(Glyph.GlyphID, GlyphPenX + Glyph.AdvanceOffset, DrawPoint.Y - Glyph.AscenderOffset);
                        GlyphPenX := GlyphPenX + Glyph.AdvanceX;
                      end;

                      if (Canvas.Path <> nil) then
                        EmitTextPathData(Canvas.Path, ANode);
                    finally
                      Canvas.Clear;
                      Canvas.EndUpdate;
                    end;
                  end;
                finally
                  FTransformation.Pop;
                end;
              end;

              DrawPoint.X := DrawPoint.X + ClusterWidth + ActiveExtraSpacing;
            end;

            FlushGlyphBatch;
          finally
            if BatchOpen then
            begin
              Canvas.Clear;
              Canvas.EndUpdate;
            end;
          end;

          // Paint order (SVG 1.1 §10.10): line-through is rendered on top of glyphs
          if HasDecorations then
            EmitDecorationRuns(DecoRuns, DecoRunCount, DecoMetrics.LineThroughTop, DecoMetrics.LineThroughBottom, LineThroughStyler);

          Cursor.X := DrawPoint.X;
          Cursor.Y := DrawPoint.Y;

          LastCluster := ShapedRun.Clusters[High(ShapedRun.Clusters)];
          LastGlyph.Valid := True;
          LastGlyph.LastText := Copy(Text, LastCluster.TextIndex + 1, LastCluster.TextLength);
          LastGlyph.FontFamily := FontInfo.FontFamily;
          LastGlyph.FontSize := FontInfo.Size;
          LastGlyph.FontStyle := FontInfo.Style;
          LastGlyph.UseFontKerning := UseFontKerning;
          LastGlyph.ExplicitKerningPx := ExplicitKerningPx;
        end;
      end;

      for Child in ANode.Children do
      begin
        if Child is TSvgTextPathNode then
        begin
          LastGlyph.Valid := False;
          ProcessTextPathNode(TSvgTextPathNode(Child), Canvas);
          LastGlyph.Valid := False;
        end else
        if Child is TSvgTSpanNode then
          ProcessTextPositioningNode(TSvgTSpanNode(Child), Canvas, Cursor, LastGlyph, ActiveExtraSpacing, ActiveScaleFactor, ActiveLengthAdjust)
        else
        if Child is TSvgTextPositioningNode then
          ProcessTextPositioningNode(TSvgTextPositioningNode(Child), Canvas, Cursor, LastGlyph, ActiveExtraSpacing, ActiveScaleFactor, ActiveLengthAdjust);
      end;
    finally
      if HasNodeTransform then
      begin
        LastGlyph.Valid := False;
        FTransformation.Pop;
      end;
    end;
  end;

var
  Canvas: TCustomCanvas32;
  TempBitmap: TBitmap32;
  BitmapWithFont: TCustomBitmap32;
  Cursor: TFloatPoint;
  LastGlyph: TLastGlyphState;
  EffectiveBlendMode: TSvgBlendMode;
  TargetWorldBounds, UnclippedWorldBounds, FallbackBounds: TFloatRect;
  NodeRoi: TRect;
  OffscreenBmp: TCustomBitmap32;
  GlyphIdx: Integer;
begin
  // LayoutAndRenderTextNode decomposes <text> and <tspan> elements into shaped glyph
  // runs using TCanvas32. It applies font properties, measures text width for text-anchor
  // alignment, updates cursor positions, and either records the enclosing <text>
  // element's typographic objectBoundingBox (AMeasureOnly = True) or paints vector
  // glyph geometry with solid/gradient/pattern fills and strokes.
  Result := False;
  AMeasuredBounds := FloatRect(0, 0, 0, 0);

  if (ATextNode = nil) or ATextNode.IsDisplayNone then
    Exit;

  if (not AMeasureOnly) and (ATarget = nil) then
    exit;

  if (not FCanRasterizeText) then
    exit;

  if AMeasureOnly then
  begin
    NeedsOffscreen := False;
    CollectGlyphs := True;
  end else
  begin
    NeedsOffscreen := NeedsOffscreenSurface(ATextNode, EffectiveBlendMode);
    CollectGlyphs := NeedsOffscreen or ((not IsRenderingClipPath) and SubtreeUsesPaintServer(ATextNode));
  end;
  CollectedGlyphs := nil;
  CollectedCount := 0;
  HasObjectBounds := False;
  HasVisualBounds := False;
  MaxNonScalingStroke := 0.0;

  // We can't be sure that the FTarget bitmap has a backend that supports
  // the Font property and the ATarget bitmap is most likely an off-screen
  // cached bitmap with a TMemoryBackend. If none of them can support Font
  // then we create a temporary bitmap that does.
  TempBitmap := nil;
  try
    if (ATarget <> nil) and CanRasterizeText(ATarget) then
      BitmapWithFont := ATarget
    else
    if (FTarget <> nil) and CanRasterizeText(FTarget) then
      BitmapWithFont := FTarget
    else
    begin
      TempBitmap := TBitmap32.Create;
      if not CanRasterizeText(TempBitmap) then
      begin
        FCanRasterizeText := False;
        exit;
      end;

      BitmapWithFont := TempBitmap;
    end;

    Canvas := TCustomCanvas32.Create(BitmapWithFont);
    try
      Cursor.X := 0;
      Cursor.Y := 0;
      LastGlyph := Default(TLastGlyphState);

      Canvas.BeginLockUpdate;

      if CollectGlyphs then
      begin
        FTransformation.Push;
        try
          FTransformation.Clear(IdentityMatrix);
          ProcessTextPositioningNode(ATextNode, Canvas, Cursor, LastGlyph);
        finally
          FTransformation.Pop;
        end;
      end else
        ProcessTextPositioningNode(ATextNode, Canvas, Cursor, LastGlyph);

      Canvas.EndLockUpdate;
      Canvas.Clear;
    finally
      Canvas.Free;
    end;
  finally
    TempBitmap.Free;
  end;

  if AMeasureOnly then
  begin
    // Return the measured typographic character-cell bounding box in ATextNode's
    // local user space without rasterizing any glyph outlines.
    AMeasuredBounds := ObjectBounds;
    Result := HasObjectBounds;
    Exit;
  end;

  if (not CollectGlyphs) or (CollectedCount = 0) then
    Exit;

  // Fall back to outline bounds if no character-cell bounds were recorded (e.g.
  // decoration-only edge cases) so paint servers still receive valid bounds.
  if (not HasObjectBounds) then
  begin
    if HasVisualBounds then
    begin
      ObjectBounds := VisualBounds;
      HasObjectBounds := True;
    end else
    for GlyphIdx := 0 to CollectedCount - 1 do
    begin
      FallbackBounds := PolyPolygonBounds(CollectedGlyphs[GlyphIdx].Points);
      if (not HasObjectBounds) then
      begin
        ObjectBounds := FallbackBounds;
        HasObjectBounds := True;
      end else
        UnionBounds(ObjectBounds, FallbackBounds);
    end;
  end;

  // When offscreen compositing is not required, replay directly onto ATarget with
  // the enclosing <text> ObjectBounds without allocating an offscreen surface.
  if (not NeedsOffscreen) then
  begin
    for GlyphIdx := 0 to CollectedCount - 1 do
      RenderTextPathData(ATarget, CollectedGlyphs[GlyphIdx].Points, CollectedGlyphs[GlyphIdx].Node, @ObjectBounds);
    Exit;
  end;

  if (not HasVisualBounds) then
    Exit;

  // Compute exact world-space ROI from the collected glyph outlines so offscreen
  // compositing and objectBoundingBox clip-paths/masks use true font geometry
  // rather than the parser's heuristic bounding box estimate.
  TargetWorldBounds := FTransformation.GetTransformedBounds(VisualBounds);
  if MaxNonScalingStroke > 0 then
    GR32.InflateRect(TargetWorldBounds, MaxNonScalingStroke, MaxNonScalingStroke);

  UnclippedWorldBounds := TargetWorldBounds;
  if not GR32.IntersectRect(TargetWorldBounds, TargetWorldBounds, FloatRect(ATarget.ClipRect)) then
    Exit;

  NodeRoi := MakeRect(TargetWorldBounds, rrOutside);

  OffscreenBmp := GetOffscreenBitmap(NodeRoi.Width, NodeRoi.Height, True);
  try
    Inc(FOffscreenOffset.X, NodeRoi.Left);
    Inc(FOffscreenOffset.Y, NodeRoi.Top);
    FTransformation.Push;
    try
      FTransformation.Translate(-NodeRoi.Left, -NodeRoi.Top);

      for GlyphIdx := 0 to CollectedCount - 1 do
        RenderTextPathData(OffscreenBmp, CollectedGlyphs[GlyphIdx].Points, CollectedGlyphs[GlyphIdx].Node, @ObjectBounds);
    finally
      Dec(FOffscreenOffset.X, NodeRoi.Left);
      Dec(FOffscreenOffset.Y, NodeRoi.Top);
      FTransformation.Pop;
    end;

    CompositeOffscreenSurface(ATarget, OffscreenBmp, ATextNode, ObjectBounds, UnclippedWorldBounds, NodeRoi, EffectiveBlendMode);
  finally
    ReleaseOffscreenBitmap(OffscreenBmp);
  end;
  Result := True;
end;

function TSvgRenderer.MeasureTextObjectBoundingBox(ATextNode: TSvgTextNode; out ABounds: TFloatRect): Boolean;
begin
  Result := LayoutAndRenderTextNode(FTarget, ATextNode, True, ABounds);
end;

function TSvgRenderer.GetNodeObjectBoundingBox(ANode: TSvgNode): TFloatRect;

  function SubtreeContainsTextNode(N: TSvgNode): Boolean;
  var
    i: Integer;
    Child: TSvgNode;
  begin
    if (N = nil) or (not N.IsRenderable) or N.IsDisplayNone then
      Exit(False);

    if N is TSvgTextNode then
      Exit(True);

    if N is TSvgSwitchNode then
      Exit(SubtreeContainsTextNode(TSvgSwitchNode(N).SelectedChild));

    if (N is TSvgCustomGroupNode) and (not (N is TSvgTextPositioningNode)) then
      for i := 0 to TSvgCustomGroupNode(N).Children.Count - 1 do
      begin
        Child := TSvgCustomGroupNode(N).Children[i];

        if SubtreeContainsTextNode(Child) then
          Exit(True);
      end;
    Result := False;
  end;

var
  i: Integer;
  Child: TSvgNode;
  ChildBox: TFloatRect;
  First: Boolean;
begin
  // Returns the node's local user-space objectBoundingBox, using renderer-side
  // typographic measurement for <text> elements (and containers with <text>
  // descendants) because the parser has no access to font metrics or text shaping.
  if (ANode = nil) then
    Exit(FloatRect(0, 0, 0, 0));

  if (ANode is TSvgTextNode) then
  begin
    if not MeasureTextObjectBoundingBox(TSvgTextNode(ANode), Result) then
      Result := ANode.GetObjectBoundingBox(FViewportRect);
    Exit;
  end;

  if (ANode is TSvgSwitchNode) then
  begin
    if (TSvgSwitchNode(ANode).SelectedChild <> nil) then
      Result := GetNodeObjectBoundingBox(TSvgSwitchNode(ANode).SelectedChild)
    else
      Result := ANode.GetObjectBoundingBox(FViewportRect);
    Exit;
  end;

  if (ANode is TSvgCustomGroupNode) and (not (ANode is TSvgTextPositioningNode)) and SubtreeContainsTextNode(ANode) then
  begin
    First := True;
    Result := FloatRect(0, 0, 0, 0);
    for i := 0 to TSvgCustomGroupNode(ANode).Children.Count - 1 do
    begin
      Child := TSvgCustomGroupNode(ANode).Children[i];
      if (not Child.IsRenderable) or Child.IsDisplayNone then
        Continue;

      ChildBox := GetNodeObjectBoundingBox(Child);
      if (ChildBox.Right <= ChildBox.Left) and (ChildBox.Bottom <= ChildBox.Top) then
        Continue;

      if not IsIdentityMatrix(Child.Transform) then
        ChildBox := TFloatMatrixHelper(Child.Transform).TransformRect(ChildBox);

      if First then
        Result := ChildBox
      else
      begin
        if ChildBox.Left < Result.Left then Result.Left := ChildBox.Left;
        if ChildBox.Right > Result.Right then Result.Right := ChildBox.Right;
        if ChildBox.Top < Result.Top then Result.Top := ChildBox.Top;
        if ChildBox.Bottom > Result.Bottom then Result.Bottom := ChildBox.Bottom;
      end;
      First := False;
    end;
    Exit;
  end;

  Result := ANode.GetObjectBoundingBox(FViewportRect);
end;

procedure TSvgRenderer.RenderTextNode(ATarget: TCustomBitmap32; ATextNode: TSvgTextNode);
var
  DummyBounds: TFloatRect;
begin
  LayoutAndRenderTextNode(ATarget, ATextNode, False, DummyBounds);
end;

procedure TSvgRenderer.RenderNodeContent(ATarget: TCustomBitmap32; ANode: TSvgNode);
begin
  // TODO : Replace with direct dispatch
  if ANode is TSvgPathNode then
    RenderPathNode(ATarget, TSvgPathNode(ANode))
  else
  if ANode is TSvgImageNode then
    RenderImageNode(ATarget, TSvgImageNode(ANode))
  else
  if ANode is TSvgTextAreaNode then
    RenderTextAreaNode(ATarget, TSvgTextAreaNode(ANode))
  else
  if ANode is TSvgTextNode then
    RenderTextNode(ATarget, TSvgTextNode(ANode))
  else
  if ANode is TSvgCustomGroupNode then
    RenderGroupNode(ATarget, TSvgCustomGroupNode(ANode));
end;

procedure TSvgRenderer.RenderNodeUnfiltered(ATarget: TCustomBitmap32; ANode: TSvgNode);
begin
  FTransformation.Push;
  try
    ApplyMatrix(ANode.Transform);
    RenderNodeContent(ATarget, ANode);
  finally
    FTransformation.Pop;
  end;
end;

procedure TSvgRenderer.RenderNode(ATarget: TCustomBitmap32; ANode: TSvgNode);
var
  OffscreenBmp: TCustomBitmap32;
  EffectiveBlendMode: TSvgBlendMode;
  NodeBounds, MaskObjectBounds: TFloatRect;
  TargetWorldBounds, UnclippedWorldBounds: TFloatRect;
  NodeRoi: TRect;
  i: Integer;
  SaveCombineMode, CombineMode: TCombineMode;
  SaveTarget: TCustomBitmap32;
begin
  if (ATarget = nil) then
    exit;

  if (ANode = nil) or ANode.IsDisplayNone or (not ANode.IsRenderable) or (not ANode.PassesConditionalProcessing) then
    Exit;

  // Per W3C SVG 1.1 §11.5 / SVG 2 §13.6, 'visibility' is an inherited property that only
  // suppresses painting of graphics elements (and text glyphs), not traversal of container
  // elements (<g>, <use>, <svg>, <switch>, <text>, etc.), since descendants may override it
  // with visibility="visible".
  if (not ANode.Visible) and (not (ANode is TSvgCustomGroupNode)) then
    Exit;

  if (ANode.IsRendering) then
    exit;

  // Early frustum culling
  if CanCullNode(ATarget, ANode) then
    exit;

  // Guard against self-referencing clip-path, clip-mask etc.
  if (FRecursionDepth > cMaxRecursions) then
    Exit;

  // Ensure that we have a FTarget in case RenderNode is being called directly
  // (e.g. in the case of a nested svg document). We do this so we can get
  // access to the target bitmap's backend in case we need it for its
  // associated font.
  SaveTarget := FTarget;
  if (FTarget = nil) then
    FTarget := ATarget;

  SaveCombineMode := ATarget.CombineMode;
  ANode.BeginRender;
  Inc(FRecursionDepth);
  try
    // Ensure that we use Merge when drawing directly onto the target bitmap -
    // unless the bitmap is completely opaque in which case we use Blend
    // because it's faster.
    CombineMode := cmBlend;
    for i := 0 to ATarget.PixelCount-1 do
      if (TColor32Entry(ATarget.Bits[i]).A <> 255) then
      begin
        CombineMode := cmMerge;
        break;
      end;
    ATarget.CombineMode := CombineMode;

    // Filter processing takes precedence over direct element rendering.
    // Per W3C SVG 1.1 §14.3.5, filter processing is bypassed when evaluating
    // child elements of a <clipPath>.
    if (ANode.FilterID <> '') and (not IsRenderingClipPath) then
    begin
      // Exit without rendering when a filter ID is specified but not
      // resolved (W3C SVG 1.1 §15.2).
      if ANode.ResolvedFilter <> nil then
        RenderFilter(ATarget, ANode.ResolvedFilter, ANode);
      Exit;
    end;

    // Nodes with HandlesOwnOffscreen = True (e.g. TSvgPathNode, TSvgTextNode)
    // compute exact geometry-derived ROI and objectBoundingBox bounds inside
    // their own render routines. All other nodes (groups, images, textArea)
    // use this unified offscreen compositing path.
    if (not ANode.HandlesOwnOffscreen) and (ATarget <> nil) and NeedsOffscreenSurface(ANode, EffectiveBlendMode) then
    begin
      FTransformation.Push;
      try
        ApplyMatrix(ANode.Transform);

        // Calculate object bounding box in world space
        NodeBounds := ANode.GetVisualBoundingBox(FViewportRect);
        if (NodeBounds.Right <= NodeBounds.Left) or (NodeBounds.Bottom <= NodeBounds.Top) then
        begin
          // Fallback for empty or degenerate bounding boxes;
          // If GetVisualBoundingBox returns empty/inverted bounds,
          // we fall back to the target canvas/viewport dimensions,
          // ensuring offscreen surfaces are allocated properly
          // rather than disappearing.
          // See identical logic in TSvgRenderer.RenderFilter
          TargetWorldBounds := FloatRect(0, 0, ATarget.Width, ATarget.Height);
        end else
          TargetWorldBounds := FTransformation.GetTransformedBounds(NodeBounds);

        UnclippedWorldBounds := TargetWorldBounds;
        if not GR32.IntersectRect(TargetWorldBounds, TargetWorldBounds, FloatRect(ATarget.ClipRect)) then
          Exit;

        NodeRoi := MakeRect(TargetWorldBounds, rrOutside);

        OffscreenBmp := GetOffscreenBitmap(NodeRoi.Width, NodeRoi.Height, True);
        try
          Inc(FOffscreenOffset.X, NodeRoi.Left);
          Inc(FOffscreenOffset.Y, NodeRoi.Top);
          FTransformation.Push;
          try
            FTransformation.Translate(-NodeRoi.Left, -NodeRoi.Top);

            RenderNodeContent(OffscreenBmp, ANode);
          finally
            Dec(FOffscreenOffset.X, NodeRoi.Left);
            Dec(FOffscreenOffset.Y, NodeRoi.Top);
            FTransformation.Pop;
          end;

          // Apply ClipPath, Alpha Mask, Opacity, and Blend
          if (ANode.HasClipPath) or ((not IsRenderingClipPath) and (ANode.ResolvedMask <> nil)) then
          begin
            // Use measured typographic bounds for groups containing <text>.
            MaskObjectBounds := GetNodeObjectBoundingBox(ANode);
            if MaskObjectBounds.IsEmpty then
              MaskObjectBounds := NodeBounds;
          end else
            MaskObjectBounds := Default(TFloatRect);

          CompositeOffscreenSurface(ATarget, OffscreenBmp, ANode, MaskObjectBounds, UnclippedWorldBounds, NodeRoi, EffectiveBlendMode);
        finally
          ReleaseOffscreenBitmap(OffscreenBmp);
        end;
      finally
        FTransformation.Pop;
      end;
      Exit;
    end;

    RenderNodeUnfiltered(ATarget, ANode);

  finally
    Dec(FRecursionDepth);
    ANode.EndRender;
    ATarget.CombineMode := SaveCombineMode;
    FTarget := SaveTarget;
  end;
end;

function TSvgRenderer.ResolveDocumentViewBox(ADoc: TSvgDocumentNode; AViewportWidth, AViewportHeight: Single): TSvgViewBox;
var
  Width, Height: Single;
begin
  Result := ADoc.ViewBox;

  if not Result.IsValid then
  begin
    Width := ADoc.GetSizePx(ADoc.Width, AViewportWidth);
    Height := ADoc.GetSizePx(ADoc.Height, AViewportHeight);

    if (Width > 0) and (Height > 0) then
      Result := TSvgViewBox.Create(0, 0, Width, Height)
    else
      Result := TSvgViewBox.Create(0, 0, AViewportWidth, AViewportHeight);
  end;
end;

function TSvgRenderer.GetDocumentBounds(ADoc: TSvgDocumentNode; const ATargetRect: TFloatRect; AViewportWidth, AViewportHeight: Single): TFloatRect;
var
  vpMat: TFloatMatrix;
  viewBox: TSvgViewBox;
  Aspect: TSvgPreserveAspectRatio;
  UserVisualBounds, RenderedBounds, ClippedRenderedBounds: TFloatRect;
begin
  if (ADoc = nil) then
    Exit(FloatRect(0, 0, 0, 0));

  if FOverridePreserveAspectRatio then
    Aspect := FPreserveAspectRatioOverride
  else
    Aspect := ADoc.PreserveAspectRatio;

  viewBox := ResolveDocumentViewBox(ADoc, AViewportWidth, AViewportHeight);

  // 1. Calculate actual visual geometry bounds in user space
  UserVisualBounds := ADoc.GetVisualBoundingBox(FloatRect(viewBox.X, viewBox.Y, viewBox.X + viewBox.Width, viewBox.Y + viewBox.Height));

  // 2. Compute viewBox-to-target transform matrix
  vpMat := viewBox.GetTransform(ATargetRect, Aspect);

  // 3. Transform user space visual bounds to target screen space
  FTransformation.Push;
  try
    FTransformation.Clear(VpMat);
    RenderedBounds := FTransformation.GetTransformedBounds(UserVisualBounds);
  finally
    FTransformation.Pop;
  end;

  // 4. If overflow <> ofVisible, clip rendered bounds to ATargetRect
  if (ADoc.Overflow <> ofVisible) then
  begin
    if GR32.IntersectRect(ClippedRenderedBounds, RenderedBounds, ATargetRect) then
      RenderedBounds := ClippedRenderedBounds
    else
      RenderedBounds := ATargetRect;
  end;

  Result := RenderedBounds;
end;

function TSvgRenderer.GetDocumentBounds(ADoc: TSvgDocumentNode; const ATargetRect: TFloatRect): TFloatRect;
begin
  Result := GetDocumentBounds(ADoc, ATargetRect, ATargetRect.Width, ATargetRect.Height);
end;

procedure TSvgRenderer.RenderDocument(ATarget: TCustomBitmap32; ADoc: TSvgDocumentNode; const ATargetRect: TFloatRect; AViewportWidth, AViewportHeight: Single);
var
  vpMat: TFloatMatrix;
  viewBox: TSvgViewBox;
  Aspect: TSvgPreserveAspectRatio;
  SaveClip: TRect;
  DocClipRect: TRect;
  DocClipTargetRect: TFloatRect;
begin
 {$if declared(SvgVertexCount)}
   SvgVertexCount := 0;
{$ifend}

  if (ADoc = nil) or (ATarget = nil) then
    Exit;

  FDocumentRoot := ADoc;
  FViewportRect := ATargetRect;

  if FOverridePreserveAspectRatio then
    Aspect := FPreserveAspectRatioOverride
  else
    Aspect := ADoc.PreserveAspectRatio;

  viewBox := ResolveDocumentViewBox(ADoc, AViewportWidth, AViewportHeight);

  FViewportRect := FloatRect(viewBox.X, viewBox.Y, viewBox.X + viewBox.Width, viewBox.Y + viewBox.Height);

  vpMat := viewBox.GetTransform(ATargetRect, Aspect);

  FTransformation.Clear;

  FTransformation.Push;
  try
    ApplyMatrix(vpMat);

    ATarget.BeginLockUpdate;
    SaveClip := ATarget.ClipRect;
    try
      // Per W3C SVG 1.1 §14.3.3 ("The 'overflow' property"), root document content is clipped
      // to the target viewport rectangle unless overflow="visible" is explicitly specified.
      if (ADoc.Overflow <> ofVisible) then
      begin
        DocClipTargetRect := ADoc.GetClipRect(ATargetRect);
        if (DocClipTargetRect.IsEmpty) then
          Exit;
        DocClipRect := MakeRect(DocClipTargetRect, rrOutside);
        GR32.IntersectRect(DocClipRect, ATarget.ClipRect, DocClipRect);
        ATarget.ClipRect := DocClipRect;
      end;

      FTarget := ATarget; // Save root bitmap so we get access to its backend if we need it
      try

        RenderNode(ATarget, ADoc);

      finally
        FTarget := nil;
      end;

    finally
      ATarget.ClipRect := SaveClip;
      ATarget.EndLockUpdate;
    end;
    ATarget.Changed; // Bunch all updates up into a single whole-scene update

  finally
    FTransformation.Pop;
  end;

  FBitmapPool.Sweep; // Sweep stale pool entries
end;

procedure TSvgRenderer.RenderDocument(ATarget: TCustomBitmap32; ADoc: TSvgDocumentNode; const ATargetRect: TFloatRect);
begin
  if (ATarget <> nil) then
    RenderDocument(ATarget, ADoc, ATargetRect, ATargetRect.Width, ATargetRect.Height);
end;

procedure TSvgRenderer.RenderDocument(ATarget: TCustomBitmap32; ADoc: TSvgDocumentNode);
begin
  if (ATarget <> nil) then
    RenderDocument(ATarget, ADoc, FloatRect(0, 0, ATarget.Width, ATarget.Height), ATarget.Width, ATarget.Height);
end;

{ TSvgRenderer.TSvgPaintContext }

function TSvgRenderer.TSvgPaintContext.GetActive: boolean;
begin
  Result := (ContextNode <> nil);
end;

function TSvgRenderer.TSvgPaintContext.GetContextBounds: TFloatRect;
begin
  if (not FHasContextBounds) then
  begin
    // GetObjectBoundingBox can be expensive, so we evaluate it lazily and cache the result
    if (ContextNode <> nil) then
      FContextBounds := ContextNode.GetObjectBoundingBox(ContextViewport)
    else
      FContextBounds := Default(TFloatRect);
    FHasContextBounds := True;
  end;
  Result := FContextBounds;
end;

function TSvgRenderer.TSvgPaintContext.GetTransformedContextBounds: TFloatRect;
begin
  Result := TFloatMatrixHelper(ContextMatrix).TransformRect(ContextBounds);
end;

procedure TSvgRenderer.TSvgPaintContext.SetContextNode(const Value: TSvgNode);
begin
  FContextNode := Value;
  FHasContextBounds := False;
end;

end.
