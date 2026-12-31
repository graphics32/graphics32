unit GR32.Text.Win.DirectWrite;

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
 * Alternatively, the contents of this file may be used under the terms of
 * Free Pascal modified version of the GNU Lesser General Public License
 * Version 2.1 (the "FPC modified LGPL License"), in which case the provisions
 * of this license are applicable instead of those above.
 * Please see the file LICENSE.txt for additional information concerning this
 * license.
 *
 * The Original Code is DirectWrite text provider for Graphics32
 *
 * The Initial Developer of the Original Code is
 * Anders Melander <anders@melander.dk>
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

//------------------------------------------------------------------------------
//
//      DirectWrite font face and text shaper provider for Windows
//
//------------------------------------------------------------------------------
//
//      This unit should be considered internal to Graphics32.
//
//      Use the corresponding functions in GR32.Text.Win or the backend instead.
//
//      Declares self-contained DirectWrite 1.0 COM interfaces and loads
//      dwrite.dll dynamically so it compiles cleanly on Delphi 10.2+ and
//      FreePascal/Lazarus (Win32 and Win64) without relying on Winapi.D2D1.
//
//------------------------------------------------------------------------------

uses
  Generics.Collections,
  Windows,
  Types,

  GR32,
  GR32_Paths,
  GR32.Text.Types,
  GR32.Text.FontFace,
  GR32.Text.Cache;


//------------------------------------------------------------------------------
//
//      DirectWrite availability
//
//------------------------------------------------------------------------------
function IsDirectWriteAvailable: Boolean;


//------------------------------------------------------------------------------
//
//      TDWriteFontFace32
//
//------------------------------------------------------------------------------
// Implements IFontFace32 for Windows using DirectWrite (IDWriteFontFace).
// Supports both TrueType (.ttf) and OpenType CFF (.otf) outlines, caches
// IDWriteFontFace instances by size-independent TFontKey, and caches flattened
// glyph outlines in the shared TGlyphCache.
//------------------------------------------------------------------------------
type
  IDWriteFontFaceAccess = interface
    ['{C82F4E91-1B74-4D63-8A55-9E3C2F71A04D}']
    function GetDWriteFontFace: IUnknown;
    function GetEmSizePx: Single;
    function GetFontScale: Double;
  end;

  TDWriteFontFace32 = class(TInterfacedObject, IFontFace32, IDWriteFontFaceAccess)
  private class var
    // Size-independent font metadata cache
    FFontCache: TDictionary<TFontKey, IUnknown>;

  private
    class constructor Create;
    class destructor Destroy;

  private
    FFontItem: IUnknown; // IDWriteFontItem (internal)
    FDWriteFontFace: IUnknown; // IDWriteFontFace (cached for zero-overhead access)
    FFontKey: TFontKey;
    FEmSizePx: Single;
    FScale: Double;
    FSessionCount: Integer;

    // Outline cache
    FGlyphCacheItem: IGlyphCacheFontItem;
    FCacheToFontScale: Single;

    function GetIsCaching: Boolean; {$IFDEF USEINLINING} inline; {$ENDIF}
    property IsCaching: Boolean read GetIsCaching;

    function BuildFontKey(const ALogFont: TLogFontW): TFontKey;

  private
    // IFontFace32
    procedure BeginSession;
    procedure EndSession;

    function GetFontFaceMetrics(const ATextLayout: TTextLayout; var AFontFaceMetrics: TFontFaceMetrics32): Boolean;
    function GetGlyphID(ACodePoint: Cardinal): Cardinal;
    function GetGlyphIDs(const ACodePoints: TCodepointString; out AGlyphs: TGlyphString): Boolean;
    function GetGlyphMetrics(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32): Boolean;
    function GetGlyphOutline(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32; APath: TCustomPath; AOffsetX: Single = 0; AOffsetY: Single = 0): Boolean;
    function GetKerning(AFirstGlyph, ASecondGlyph: Cardinal): Single;

    // IDWriteFontFaceAccess
    function GetDWriteFontFace: IUnknown;
    function GetEmSizePx: Single;
    function GetFontScale: Double;

  public
    constructor Create(AFont: HFONT);

    class function TryCreate(AFont: HFONT; out AFontFace: IFontFace32): Boolean;
    class procedure ClearCache;
  end;


//------------------------------------------------------------------------------
//
//      TDWriteTextShaper32
//
//------------------------------------------------------------------------------
// Implements ITextShaper32 for Windows using DirectWrite (IDWriteTextAnalyzer).
// Performs OpenType GSUB/GPOS shaping, line-break analysis, deterministic
// 'kern' control, and custom OpenType feature tag overrides.
//------------------------------------------------------------------------------
type
  TDWriteTextShaper32 = class(TInterfacedObject, ITextShaper32)
  public
    function ShapeText(const AFontFace: IFontFace32; const AText: UnicodeString;
      AStartIndex, ALength: Integer; const ATextLayout: TTextLayout;
      out ARun: TShapedGlyphRun32): Boolean;
  end;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  Math,
  SysUtils,
  GR32.Text.Unicode;

//------------------------------------------------------------------------------
//
//      Self-contained DirectWrite 1.0 COM types & interfaces
//
//------------------------------------------------------------------------------
const
  SID_ID2D1SimplifiedGeometrySink = '{2CD9069E-12E2-11DC-9FED-001143A055F9}';
  SID_IDWriteFontFace             = '{5F49804D-7024-4D43-BFA9-D25984F53849}';
  SID_IDWriteFont                 = '{ACD16696-8C14-4F5D-877E-FE3FC1D32737}';
  SID_IDWriteTextAnalysisSource   = '{688E1A58-5094-47C8-ADC8-FBCEA60AE92B}';
  SID_IDWriteTextAnalysisSink     = '{5810CD44-0CA0-4701-B3FA-BEC5182AE4F6}';
  SID_IDWriteTextAnalyzer         = '{B7E6163E-7F46-43B4-84B3-E4E6249C365D}';
  SID_IDWriteGdiInterop           = '{1EDD9491-9853-4299-898F-6432983B6F3A}';
  SID_IDWriteFactory              = '{B859EE5A-D838-4B5B-A2E8-1ADC7D93DB48}';

  IID_IDWriteFactory: TGUID = SID_IDWriteFactory;

  DWRITE_FACTORY_TYPE_SHARED = 0;

  DWRITE_READING_DIRECTION_LEFT_TO_RIGHT = 0;
  DWRITE_READING_DIRECTION_RIGHT_TO_LEFT = 1;

  DWRITE_FIGURE_END_OPEN   = 0;
  DWRITE_FIGURE_END_CLOSED = 1;

  DWRITE_BREAK_CONDITION_NEUTRAL       = 0;
  DWRITE_BREAK_CONDITION_CAN_BREAK     = 1;
  DWRITE_BREAK_CONDITION_MAY_NOT_BREAK = 2;
  DWRITE_BREAK_CONDITION_MUST_BREAK    = 3;

  DWRITE_LINE_BREAKPOINT_BEFORE_MASK = $03;
  DWRITE_LINE_BREAKPOINT_AFTER_MASK  = $0C;
  DWRITE_LINE_BREAKPOINT_WHITESPACE  = $10;

  DWRITE_SHAPING_TEXT_SHAPED_ALONE = $0001;

  DWRITE_SHAPING_GLYPH_CLUSTER_START   = $0010;
  DWRITE_SHAPING_GLYPH_DIACRITIC       = $0020;
  DWRITE_SHAPING_GLYPH_ZERO_WIDTH      = $0040;

  D2DERR_INSUFFICIENT_BUFFER = HRESULT($8007007A);

type
  TD2D1Point2F = record
    x: Single;
    y: Single;
  end;
  PD2D1Point2F = ^TD2D1Point2F;

  TD2D1BezierSegment = record
    point1: TD2D1Point2F;
    point2: TD2D1Point2F;
    point3: TD2D1Point2F;
  end;
  PD2D1BezierSegment = ^TD2D1BezierSegment;

  TDWriteFontMetrics = record
    designUnitsPerEm: Word;
    ascent: Word;
    descent: Word;
    lineGap: SmallInt;
    capHeight: Word;
    xHeight: Word;
    underlinePosition: SmallInt;
    underlineThickness: Word;
    strikethroughPosition: SmallInt;
    strikethroughThickness: Word;
  end;
  PDWriteFontMetrics = ^TDWriteFontMetrics;

  TDWriteGlyphMetrics = record
    leftSideBearing: Integer;
    advanceWidth: Cardinal;
    rightSideBearing: Integer;
    topSideBearing: Integer;
    advanceHeight: Cardinal;
    bottomSideBearing: Integer;
    verticalOriginY: Integer;
  end;
  PDWriteGlyphMetrics = ^TDWriteGlyphMetrics;

  TDWriteGlyphOffset = record
    advanceOffset: Single;
    ascenderOffset: Single;
  end;
  PDWriteGlyphOffset = ^TDWriteGlyphOffset;

  TDWriteMatrix = record
    m11: Single;
    m12: Single;
    m21: Single;
    m22: Single;
    dx: Single;
    dy: Single;
  end;
  PDWriteMatrix = ^TDWriteMatrix;

  TDWriteFontFeature = record
    nameTag: Cardinal;
    parameter: Cardinal;
  end;
  PDWriteFontFeature = ^TDWriteFontFeature;

  TDWriteTypographicFeatures = record
    features: PDWriteFontFeature;
    featureCount: Cardinal;
  end;
  PDWriteTypographicFeatures = ^TDWriteTypographicFeatures;
  PPDWriteTypographicFeatures = ^PDWriteTypographicFeatures;

  TDWriteScriptAnalysis = record
    script: Word;
    shapes: Cardinal;
  end;
  PDWriteScriptAnalysis = ^TDWriteScriptAnalysis;

  TDWriteLineBreakpoint = Byte;
  PDWriteLineBreakpoint = ^TDWriteLineBreakpoint;

  TDWriteShapingTextProperties = Word;
  PDWriteShapingTextProperties = ^TDWriteShapingTextProperties;

  TDWriteShapingGlyphProperties = Word;
  PDWriteShapingGlyphProperties = ^TDWriteShapingGlyphProperties;

  ID2D1SimplifiedGeometrySink = interface(IUnknown)
    [SID_ID2D1SimplifiedGeometrySink]
    procedure SetFillMode(fillMode: Cardinal); stdcall;
    procedure SetSegmentFlags(vertexFlags: Cardinal); stdcall;
    procedure BeginFigure(startPoint: TD2D1Point2F; figureBegin: Cardinal); stdcall;
    procedure AddLines(points: PD2D1Point2F; pointsCount: Cardinal); stdcall;
    procedure AddBeziers(beziers: PD2D1BezierSegment; beziersCount: Cardinal); stdcall;
    procedure EndFigure(figureEnd: Cardinal); stdcall;
    function Close: HRESULT; stdcall;
  end;

  IDWriteGeometrySink = ID2D1SimplifiedGeometrySink;

  IDWriteFontFace = interface(IUnknown)
    [SID_IDWriteFontFace]
    function GetType: Cardinal; stdcall;
    function GetFiles(var numberOfFiles: Cardinal; out fontFiles: IUnknown): HRESULT; stdcall;
    function GetIndex: Cardinal; stdcall;
    function GetSimulations: Cardinal; stdcall;
    function IsSymbolFont: BOOL; stdcall;
    procedure GetMetrics(out fontFaceMetrics: TDWriteFontMetrics); stdcall;
    function GetGlyphCount: Word; stdcall;
    function GetDesignGlyphMetrics(glyphIndices: PWord; glyphCount: Cardinal;
      glyphMetrics: PDWriteGlyphMetrics; isSideways: BOOL): HRESULT; stdcall;
    function GetGlyphIndices(codePoints: PCardinal; codePointCount: Cardinal;
      glyphIndices: PWord): HRESULT; stdcall;
    function TryGetFontTable(openTypeTableTag: Cardinal; out tableData: Pointer;
      out tableSize: Cardinal; out tableContext: Pointer; out exists: BOOL): HRESULT; stdcall;
    procedure ReleaseFontTable(tableContext: Pointer); stdcall;
    function GetGlyphRunOutline(emSize: Single; glyphIndices: PWord;
      glyphAdvances: PSingle; glyphOffsets: PDWriteGlyphOffset;
      glyphCount: Cardinal; isSideways: BOOL; isRightToLeft: BOOL;
      const geometrySink: IDWriteGeometrySink): HRESULT; stdcall;
    function GetRecommendedRenderingMode(emSize: Single; pixelsPerDip: Single;
      measuringMode: Cardinal; const renderingParams: IUnknown;
      out renderingMode: Cardinal): HRESULT; stdcall;
    function GetGdiCompatibleMetrics(emSize: Single; pixelsPerDip: Single;
      transform: PDWriteMatrix; out fontFaceMetrics: TDWriteFontMetrics): HRESULT; stdcall;
    function GetGdiCompatibleGlyphMetrics(emSize: Single; pixelsPerDip: Single;
      transform: PDWriteMatrix; useGdiNatural: BOOL; glyphIndices: PWord;
      glyphCount: Cardinal; glyphMetrics: PDWriteGlyphMetrics;
      isSideways: BOOL): HRESULT; stdcall;
  end;

  IDWriteFont = interface(IUnknown)
    [SID_IDWriteFont]
    function GetFontFamily(out fontFamily: IUnknown): HRESULT; stdcall;
    function GetWeight: Cardinal; stdcall;
    function GetStretch: Cardinal; stdcall;
    function GetStyle: Cardinal; stdcall;
    function IsSymbolFont: BOOL; stdcall;
    function GetFaceNames(out names: IUnknown): HRESULT; stdcall;
    function GetInformationalStrings(informationalStringID: Cardinal;
      out informationalStrings: IUnknown; out exists: BOOL): HRESULT; stdcall;
    function GetSimulations: Cardinal; stdcall;
    procedure GetMetrics(out fontMetrics: TDWriteFontMetrics); stdcall;
    function HasCharacter(unicodeValue: Cardinal; out exists: BOOL): HRESULT; stdcall;
    function CreateFontFace(out fontFace: IDWriteFontFace): HRESULT; stdcall;
  end;

  IDWriteTextAnalysisSource = interface(IUnknown)
    [SID_IDWriteTextAnalysisSource]
    function GetTextAtPosition(textPosition: Cardinal; out textString: PWideChar;
      out textLength: Cardinal): HRESULT; stdcall;
    function GetTextBeforePosition(textPosition: Cardinal; out textString: PWideChar;
      out textLength: Cardinal): HRESULT; stdcall;
    function GetParagraphReadingDirection: Cardinal; stdcall;
    function GetLocaleName(textPosition: Cardinal; out textLength: Cardinal;
      out localeName: PWideChar): HRESULT; stdcall;
    function GetNumberSubstitution(textPosition: Cardinal; out textLength: Cardinal;
      out numberSubstitution: IUnknown): HRESULT; stdcall;
  end;

  IDWriteTextAnalysisSink = interface(IUnknown)
    [SID_IDWriteTextAnalysisSink]
    function SetScriptAnalysis(textPosition: Cardinal; textLength: Cardinal;
      scriptAnalysis: PDWriteScriptAnalysis): HRESULT; stdcall;
    function SetLineBreakpoints(textPosition: Cardinal; textLength: Cardinal;
      lineBreakpoints: PDWriteLineBreakpoint): HRESULT; stdcall;
    function SetBidiLevel(textPosition: Cardinal; textLength: Cardinal;
      explicitLevel: Byte; resolvedLevel: Byte): HRESULT; stdcall;
    function SetNumberSubstitution(textPosition: Cardinal; textLength: Cardinal;
      const numberSubstitution: IUnknown): HRESULT; stdcall;
  end;

  IDWriteTextAnalyzer = interface(IUnknown)
    [SID_IDWriteTextAnalyzer]
    function AnalyzeScript(const analysisSource: IDWriteTextAnalysisSource;
      textPosition: Cardinal; textLength: Cardinal;
      const analysisSink: IDWriteTextAnalysisSink): HRESULT; stdcall;
    function AnalyzeBidi(const analysisSource: IDWriteTextAnalysisSource;
      textPosition: Cardinal; textLength: Cardinal;
      const analysisSink: IDWriteTextAnalysisSink): HRESULT; stdcall;
    function AnalyzeNumberSubstitution(const analysisSource: IDWriteTextAnalysisSource;
      textPosition: Cardinal; textLength: Cardinal;
      const analysisSink: IDWriteTextAnalysisSink): HRESULT; stdcall;
    function AnalyzeLineBreakpoints(const analysisSource: IDWriteTextAnalysisSource;
      textPosition: Cardinal; textLength: Cardinal;
      const analysisSink: IDWriteTextAnalysisSink): HRESULT; stdcall;
    function GetGlyphs(textString: PWideChar; textLength: Cardinal;
      const fontFace: IDWriteFontFace; isSideways: BOOL; isRightToLeft: BOOL;
      scriptAnalysis: PDWriteScriptAnalysis; localeName: PWideChar;
      const numberSubstitution: IUnknown;
      features: PPDWriteTypographicFeatures; featureRangeLengths: PCardinal;
      featureRanges: Cardinal; maxGlyphCount: Cardinal;
      clusterMap: PWord; textProps: PDWriteShapingTextProperties;
      glyphIndices: PWord; glyphProps: PDWriteShapingGlyphProperties;
      out actualGlyphCount: Cardinal): HRESULT; stdcall;
    function GetGlyphPlacements(textString: PWideChar; clusterMap: PWord;
      textProps: PDWriteShapingTextProperties; textLength: Cardinal;
      glyphIndices: PWord; glyphProps: PDWriteShapingGlyphProperties;
      glyphCount: Cardinal; const fontFace: IDWriteFontFace; fontEmSize: Single;
      isSideways: BOOL; isRightToLeft: BOOL;
      scriptAnalysis: PDWriteScriptAnalysis; localeName: PWideChar;
      features: PPDWriteTypographicFeatures; featureRangeLengths: PCardinal;
      featureRanges: Cardinal; glyphAdvances: PSingle;
      glyphOffsets: PDWriteGlyphOffset): HRESULT; stdcall;
    function GetGdiCompatibleGlyphPlacements(textString: PWideChar; clusterMap: PWord;
      textProps: PDWriteShapingTextProperties; textLength: Cardinal;
      glyphIndices: PWord; glyphProps: PDWriteShapingGlyphProperties;
      glyphCount: Cardinal; const fontFace: IDWriteFontFace; fontEmSize: Single;
      pixelsPerDip: Single; transform: PDWriteMatrix; useGdiNatural: BOOL;
      isSideways: BOOL; isRightToLeft: BOOL;
      scriptAnalysis: PDWriteScriptAnalysis; localeName: PWideChar;
      features: PPDWriteTypographicFeatures; featureRangeLengths: PCardinal;
      featureRanges: Cardinal; glyphAdvances: PSingle;
      glyphOffsets: PDWriteGlyphOffset): HRESULT; stdcall;
  end;

  IDWriteGdiInterop = interface(IUnknown)
    [SID_IDWriteGdiInterop]
    function CreateFontFromLOGFONT(const logFont: TLogFontW;
      out font: IDWriteFont): HRESULT; stdcall;
    function ConvertFontToLOGFONT(const font: IDWriteFont; out logFont: TLogFontW;
      out isSystemFont: BOOL): HRESULT; stdcall;
    function ConvertFontFaceToLOGFONT(const fontFace: IDWriteFontFace;
      out logFont: TLogFontW): HRESULT; stdcall;
    function CreateFontFaceFromHdc(hdc: HDC; out fontFace: IDWriteFontFace): HRESULT; stdcall;
    function CreateBitmapRenderTarget(hdc: HDC; width: Cardinal; height: Cardinal;
      out renderTarget: IUnknown): HRESULT; stdcall;
  end;

  IDWriteFactory = interface(IUnknown)
    [SID_IDWriteFactory]
    function GetSystemFontCollection(out fontCollection: IUnknown;
      checkForUpdates: BOOL): HRESULT; stdcall;
    function CreateCustomFontCollection(const collectionLoader: IUnknown;
      collectionKey: Pointer; collectionKeySize: Cardinal;
      out fontCollection: IUnknown): HRESULT; stdcall;
    function RegisterFontCollectionLoader(const fontCollectionLoader: IUnknown): HRESULT; stdcall;
    function UnregisterFontCollectionLoader(const fontCollectionLoader: IUnknown): HRESULT; stdcall;
    function CreateFontFileReference(filePath: PWideChar; lpLastWriteTime: PFileTime;
      out fontFile: IUnknown): HRESULT; stdcall;
    function CreateCustomFontFileReference(fontFileReferenceKey: Pointer;
      fontFileReferenceKeySize: Cardinal; const fontFileLoader: IUnknown;
      out fontFile: IUnknown): HRESULT; stdcall;
    function CreateFontFace(fontFaceType: Cardinal; numberOfFiles: Cardinal;
      fontFiles: Pointer; faceIndex: Cardinal; fontFaceSimulationFlags: Cardinal;
      out fontFace: IDWriteFontFace): HRESULT; stdcall;
    function CreateRenderingParams(out renderingParams: IUnknown): HRESULT; stdcall;
    function CreateMonitorRenderingParams(monitor: THandle;
      out renderingParams: IUnknown): HRESULT; stdcall;
    function CreateCustomRenderingParams(gamma: Single; enhancedContrast: Single;
      clearTypeLevel: Single; pixelGeometry: Cardinal; renderingMode: Cardinal;
      out renderingParams: IUnknown): HRESULT; stdcall;
    function RegisterFontFileLoader(const fontFileLoader: IUnknown): HRESULT; stdcall;
    function UnregisterFontFileLoader(const fontFileLoader: IUnknown): HRESULT; stdcall;
    function CreateTextFormat(fontFamilyName: PWideChar; const fontCollection: IUnknown;
      fontWeight: Cardinal; fontStyle: Cardinal; fontStretch: Cardinal;
      fontSize: Single; localeName: PWideChar; out textFormat: IUnknown): HRESULT; stdcall;
    function CreateTypography(out typography: IUnknown): HRESULT; stdcall;
    function GetGdiInterop(out gdiInterop: IDWriteGdiInterop): HRESULT; stdcall;
    function CreateTextLayout(textString: PWideChar; stringLength: Cardinal;
      const textFormat: IUnknown; maxWidth: Single; maxHeight: Single;
      out textLayout: IUnknown): HRESULT; stdcall;
    function CreateGdiCompatibleTextLayout(textString: PWideChar; stringLength: Cardinal;
      const textFormat: IUnknown; layoutWidth: Single; layoutHeight: Single;
      pixelsPerDip: Single; transform: PDWriteMatrix; useGdiNatural: BOOL;
      out textLayout: IUnknown): HRESULT; stdcall;
    function CreateEllipsisTrimmingSign(const textFormat: IUnknown;
      out trimmingSign: IUnknown): HRESULT; stdcall;
    function CreateTextAnalyzer(out textAnalyzer: IDWriteTextAnalyzer): HRESULT; stdcall;
    function CreateNumberSubstitution(substitutionMethod: Cardinal;
      localeName: PWideChar; ignoreUserOverride: BOOL;
      out numberSubstitution: IUnknown): HRESULT; stdcall;
    function CreateGlyphRunAnalysis(glyphRun: Pointer; pixelsPerDip: Single;
      transform: PDWriteMatrix; renderingMode: Cardinal; measuringMode: Cardinal;
      baselineOriginX: Single; baselineOriginY: Single;
      out glyphRunAnalysis: IUnknown): HRESULT; stdcall;
  end;

  TDWriteCreateFactoryProc = function(factoryType: Cardinal; const iid: TGUID;
    out factory: IUnknown): HRESULT; stdcall;

//------------------------------------------------------------------------------
//
//      Internal DirectWrite singleton & font-face bridge
//
//------------------------------------------------------------------------------
type
  IDWriteFontItem = interface
    ['{7A3D9E41-5C18-4B22-9E07-1F4A8C6D2B93}']
    function GetFontFace: IDWriteFontFace;
    function GetMetrics: TDWriteFontMetrics;
    function GetWinMetrics(out AWinMetrics: TOutlineTextMetricW): Boolean;
  end;

var
  GDWriteLoaded: Boolean = False;
  GDWriteLib: HMODULE = 0;
  GDWriteFactory: IDWriteFactory = nil;
  GDWriteGdiInterop: IDWriteGdiInterop = nil;
  GDWriteTextAnalyzer: IDWriteTextAnalyzer = nil;

function EnsureDirectWriteLoaded: Boolean;
var
  CreateFactoryProc: TDWriteCreateFactoryProc;
  FactoryUnk: IUnknown;
begin
  if (not GDWriteLoaded) then
  begin
    GDWriteLoaded := True;
    GDWriteLib := LoadLibrary('dwrite.dll');
    if (GDWriteLib <> 0) then
    begin
      @CreateFactoryProc := GetProcAddress(GDWriteLib, 'DWriteCreateFactory');
      if Assigned(CreateFactoryProc) and
         Succeeded(CreateFactoryProc(DWRITE_FACTORY_TYPE_SHARED, IID_IDWriteFactory, FactoryUnk)) and
         Supports(FactoryUnk, IDWriteFactory, GDWriteFactory) then
      begin
        if Failed(GDWriteFactory.GetGdiInterop(GDWriteGdiInterop)) or
           Failed(GDWriteFactory.CreateTextAnalyzer(GDWriteTextAnalyzer)) then
        begin
          GDWriteTextAnalyzer := nil;
          GDWriteGdiInterop := nil;
          GDWriteFactory := nil;
        end;
      end;
    end;
  end;

  Result := (GDWriteFactory <> nil) and (GDWriteGdiInterop <> nil) and (GDWriteTextAnalyzer <> nil);
end;

procedure UnloadDirectWrite;
begin
  GDWriteTextAnalyzer := nil;
  GDWriteGdiInterop := nil;
  GDWriteFactory := nil;
  if (GDWriteLib <> 0) then
  begin
    FreeLibrary(GDWriteLib);
    GDWriteLib := 0;
  end;
  GDWriteLoaded := False;
end;

function IsDirectWriteAvailable: Boolean;
begin
  Result := EnsureDirectWriteLoaded;
end;

procedure SanitizeLogFontW(var ALogFont: TLogFontW); {$IFDEF USEINLINING} inline; {$ENDIF}
var
  i: Integer;
  Clear: Boolean;
begin
  Clear := False;
  for i := 0 to High(ALogFont.lfFaceName) do
  begin
    if (Clear) then
      ALogFont.lfFaceName[i] := #0
    else
      Clear := (ALogFont.lfFaceName[i] = #0);
  end;
end;


//------------------------------------------------------------------------------
//
//      TDWriteFontItem (size-independent cached IDWriteFontFace + metrics)
//
//------------------------------------------------------------------------------
type
  TDWriteFontItem = class(TInterfacedObject, IDWriteFontItem)
  private
    FFontFace: IDWriteFontFace;
    FMetrics: TDWriteFontMetrics;
    FHasWinMetrics: Boolean;
    FWinMetrics: TOutlineTextMetricW;

    // IDWriteFontItem
    function GetFontFace: IDWriteFontFace;
    function GetMetrics: TDWriteFontMetrics;
    function GetWinMetrics(out AWinMetrics: TOutlineTextMetricW): Boolean;
  public
    constructor Create(const AFontFace: IDWriteFontFace; ASourceFont: HFONT; const ALogFont: TLogFontW);
  end;

constructor TDWriteFontItem.Create(const AFontFace: IDWriteFontFace; ASourceFont: HFONT; const ALogFont: TLogFontW);
var
  DC: HDC;
  DesignLF: TLogFontW;
  DesignFont: HFONT;
  OldFont: HGDIOBJ;
begin
  inherited Create;
  FFontFace := AFontFace;
  FFontFace.GetMetrics(FMetrics);

  // Capture design-EM OUTLINETEXTMETRICW once per font face so vmWindows
  // and vmTypographic match GDI/OpenType OS/2 metrics identically.
  FHasWinMetrics := False;
  FillChar(FWinMetrics, SizeOf(FWinMetrics), 0);
  DC := CreateCompatibleDC(0);
  if (DC <> 0) then
  try
    DesignLF := ALogFont;
    DesignLF.lfHeight := -Integer(FMetrics.designUnitsPerEm);
    DesignLF.lfWidth := 0;
    DesignFont := CreateFontIndirectW(DesignLF);
    if (DesignFont <> 0) then
    try
      OldFont := SelectObject(DC, DesignFont);
      try
        FHasWinMetrics := (GetOutlineTextMetricsW(DC, SizeOf(FWinMetrics), @FWinMetrics) <> 0);
      finally
        SelectObject(DC, OldFont);
      end;
    finally
      DeleteObject(DesignFont);
    end;
  finally
    DeleteDC(DC);
  end;
end;

function TDWriteFontItem.GetFontFace: IDWriteFontFace;
begin
  Result := FFontFace;
end;

function TDWriteFontItem.GetMetrics: TDWriteFontMetrics;
begin
  Result := FMetrics;
end;

function TDWriteFontItem.GetWinMetrics(out AWinMetrics: TOutlineTextMetricW): Boolean;
begin
  AWinMetrics := FWinMetrics;
  Result := FHasWinMetrics;
end;


//------------------------------------------------------------------------------
//
//      TDWritePathGeometrySink (IDWriteGeometrySink -> TCustomPath)
//
//------------------------------------------------------------------------------
type
  TDWritePathGeometrySink = class(TInterfacedObject, ID2D1SimplifiedGeometrySink)
  private
    FPath: TCustomPath;
    FOffsetX: Single;
    FOffsetY: Single;
    FHasContours: Boolean;
  public
    constructor Create(APath: TCustomPath; AOffsetX, AOffsetY: Single);

    procedure SetFillMode(fillMode: Cardinal); stdcall;
    procedure SetSegmentFlags(vertexFlags: Cardinal); stdcall;
    procedure BeginFigure(startPoint: TD2D1Point2F; figureBegin: Cardinal); stdcall;
    procedure AddLines(points: PD2D1Point2F; pointsCount: Cardinal); stdcall;
    procedure AddBeziers(beziers: PD2D1BezierSegment; beziersCount: Cardinal); stdcall;
    procedure EndFigure(figureEnd: Cardinal); stdcall;
    function Close: HRESULT; stdcall;

    property HasContours: Boolean read FHasContours;
  end;

constructor TDWritePathGeometrySink.Create(APath: TCustomPath; AOffsetX, AOffsetY: Single);
begin
  inherited Create;
  FPath := APath;
  FOffsetX := AOffsetX;
  FOffsetY := AOffsetY;
  FHasContours := False;
end;

procedure TDWritePathGeometrySink.SetFillMode(fillMode: Cardinal);
begin
  // Not needed for TCustomPath
end;

procedure TDWritePathGeometrySink.SetSegmentFlags(vertexFlags: Cardinal);
begin
  // Not needed for TCustomPath
end;

procedure TDWritePathGeometrySink.BeginFigure(startPoint: TD2D1Point2F; figureBegin: Cardinal);
begin
  FHasContours := True;
  FPath.MoveTo(startPoint.x + FOffsetX, startPoint.y + FOffsetY);
end;

procedure TDWritePathGeometrySink.AddLines(points: PD2D1Point2F; pointsCount: Cardinal);
var
  i: Cardinal;
  P: PD2D1Point2F;
begin
  P := points;
  for i := 0 to pointsCount - 1 do
  begin
    FPath.LineTo(P.x + FOffsetX, P.y + FOffsetY);
    Inc(P);
  end;
end;

procedure TDWritePathGeometrySink.AddBeziers(beziers: PD2D1BezierSegment; beziersCount: Cardinal);
var
  i: Cardinal;
  B: PD2D1BezierSegment;
begin
  B := beziers;
  for i := 0 to beziersCount - 1 do
  begin
    FPath.CurveTo(
      B.point1.x + FOffsetX, B.point1.y + FOffsetY,
      B.point2.x + FOffsetX, B.point2.y + FOffsetY,
      B.point3.x + FOffsetX, B.point3.y + FOffsetY);
    Inc(B);
  end;
end;

procedure TDWritePathGeometrySink.EndFigure(figureEnd: Cardinal);
begin
  FPath.EndPath(figureEnd = DWRITE_FIGURE_END_CLOSED);
end;

function TDWritePathGeometrySink.Close: HRESULT;
begin
  Result := S_OK;
end;


//------------------------------------------------------------------------------
//
//      TDWriteFontFace32
//
//------------------------------------------------------------------------------
class constructor TDWriteFontFace32.Create;
begin
  FFontCache := TDictionary<TFontKey, IUnknown>.Create;
end;

class destructor TDWriteFontFace32.Destroy;
begin
  FFontCache.Free;
  FFontCache := nil;
end;

class procedure TDWriteFontFace32.ClearCache;
begin
  if (FFontCache <> nil) then
    FFontCache.Clear;
end;

class function TDWriteFontFace32.TryCreate(AFont: HFONT; out AFontFace: IFontFace32): Boolean;
begin
  AFontFace := nil;
  if (not EnsureDirectWriteLoaded) then
    Exit(False);

  try
    AFontFace := TDWriteFontFace32.Create(AFont);
    Result := True;
  except
    AFontFace := nil;
    Result := False;
  end;
end;

//------------------------------------------------------------------------------

constructor TDWriteFontFace32.Create(AFont: HFONT);
var
  LogFont: TLogFontW;
  Size: Integer;
  ItemUnk: IUnknown;
  Item: IDWriteFontItem;
  DWriteFont: IDWriteFont;
  DWriteFace: IDWriteFontFace;
  DC: HDC;
  OldFont: HGDIOBJ;
  hr: HRESULT;
  Metrics: TDWriteFontMetrics;
  CellHeight: Single;
begin
  inherited Create;

  if (not EnsureDirectWriteLoaded) then
    raise Exception.Create('DirectWrite (dwrite.dll) is not available');

  FillChar(LogFont, SizeOf(LogFont), 0);
  Size := GetObjectW(AFont, SizeOf(TLogFontW), @LogFont);
  if (Size <> SizeOf(TLogFontW)) then
    RaiseLastOSError;

  SanitizeLogFontW(LogFont);
  FFontKey := BuildFontKey(LogFont);

  if (not FFontCache.TryGetValue(FFontKey, ItemUnk)) then
  begin
    DWriteFace := nil;

    // Primary resolution: IDWriteGdiInterop.CreateFontFromLOGFONT
    hr := GDWriteGdiInterop.CreateFontFromLOGFONT(LogFont, DWriteFont);
    if Succeeded(hr) and (DWriteFont <> nil) then
      hr := DWriteFont.CreateFontFace(DWriteFace);

    // Fallback resolution: CreateFontFaceFromHdc (handles font aliases / DC-selected fonts)
    if Failed(hr) or (DWriteFace = nil) then
    begin
      DC := CreateCompatibleDC(0);
      if (DC <> 0) then
      try
        OldFont := SelectObject(DC, AFont);
        try
          hr := GDWriteGdiInterop.CreateFontFaceFromHdc(DC, DWriteFace);
        finally
          SelectObject(DC, OldFont);
        end;
      finally
        DeleteDC(DC);
      end;
    end;

    if Failed(hr) or (DWriteFace = nil) then
      raise Exception.CreateFmt('DirectWrite failed to create font face for "%s" (HRESULT $%.8x)', [string(LogFont.lfFaceName), Cardinal(hr)]);

    Item := TDWriteFontItem.Create(DWriteFace, AFont, LogFont);
    ItemUnk := Item;
    FFontCache.Add(FFontKey, ItemUnk);
  end else
    Item := ItemUnk as IDWriteFontItem;

  FFontItem := ItemUnk;
  FDWriteFontFace := Item.GetFontFace;
  Metrics := Item.GetMetrics;

  // Map GDI LOGFONT.lfHeight to DirectWrite EM size in pixels
  if (LogFont.lfHeight < 0) then
    FEmSizePx := -LogFont.lfHeight
  else
  if (LogFont.lfHeight > 0) then
  begin
    CellHeight := Metrics.ascent + Metrics.descent;
    if (CellHeight > 0) then
      FEmSizePx := LogFont.lfHeight * (Metrics.designUnitsPerEm / CellHeight)
    else
      FEmSizePx := LogFont.lfHeight;
  end else
    FEmSizePx := 16.0;

  if (Metrics.designUnitsPerEm > 0) then
    FScale := FEmSizePx / Metrics.designUnitsPerEm
  else
    FScale := 0.0;

  // Register font in shared glyph cache
  if (GlyphCache <> nil) then
  begin
    FGlyphCacheItem := GlyphCache.FindItem(FFontKey);
    if (FGlyphCacheItem = nil) then
      FGlyphCacheItem := GlyphCache.AddItem(FFontKey);

    FCacheToFontScale := FEmSizePx / CacheEMSize;
  end;
end;

function TDWriteFontFace32.BuildFontKey(const ALogFont: TLogFontW): TFontKey;
var
  Offset: NativeUInt;
  PayloadLen: NativeUInt;
begin
  // Prefix with 'DW' so DirectWrite glyph-cache entries never collide with GDI entries.
  Offset := NativeUInt(@TLogFontW(nil^).lfEscapement);
  PayloadLen := SizeOf(TLogFontW) - Offset;
  SetLength(Result, 2 + PayloadLen);
  Result[0] := Ord('D');
  Result[1] := Ord('W');
  CopyMemory(@Result[2], PByte(@ALogFont) + Offset, PayloadLen);
end;

function TDWriteFontFace32.GetDWriteFontFace: IUnknown;
begin
  Result := FDWriteFontFace;
end;

function TDWriteFontFace32.GetEmSizePx: Single;
begin
  Result := FEmSizePx;
end;

function TDWriteFontFace32.GetFontScale: Double;
begin
  Result := FScale;
end;

function TDWriteFontFace32.GetIsCaching: Boolean;
begin
  Result := (FGlyphCacheItem <> nil);
end;

procedure TDWriteFontFace32.BeginSession;
begin
  Inc(FSessionCount);
end;

procedure TDWriteFontFace32.EndSession;
begin
  Dec(FSessionCount);
end;

function TDWriteFontFace32.GetGlyphID(ACodePoint: Cardinal): Cardinal;
var
  Item: IDWriteFontItem;
  GlyphIdx: Word;
begin
  Item := FFontItem as IDWriteFontItem;
  GlyphIdx := 0;
  if Succeeded(Item.GetFontFace.GetGlyphIndices(@ACodePoint, 1, @GlyphIdx)) then
    Result := GlyphIdx
  else
    Result := 0;
end;

function TDWriteFontFace32.GetGlyphIDs(const ACodePoints: TCodepointString; out AGlyphs: TGlyphString): Boolean;
var
  Count, i: Integer;
  Item: IDWriteFontItem;
  Indices: TArray<Word>;
begin
  Count := Length(ACodePoints);
  SetLength(AGlyphs, Count);
  if (Count = 0) then
    Exit(True);

  Item := FFontItem as IDWriteFontItem;
  SetLength(Indices, Count);
  if Failed(Item.GetFontFace.GetGlyphIndices(@ACodePoints[0], Count, @Indices[0])) then
  begin
    FillChar(AGlyphs[0], Count * SizeOf(Cardinal), 0);
    Exit(False);
  end;

  for i := 0 to Count - 1 do
    AGlyphs[i] := Indices[i];

  Result := True;
end;

function TDWriteFontFace32.GetGlyphMetrics(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32): Boolean;
var
  GlyphCacheData: IGlyphCacheData;
  Item: IDWriteFontItem;
  GlyphIdx: Word;
  DWriteMetrics: TDWriteGlyphMetrics;
  EmMetrics: TGlyphMetrics32;
  BlackBoxW, BlackBoxH: Integer;
begin
  Result := False;

  if (IsCaching) then
  begin
    GlyphCacheData := FGlyphCacheItem.FindGlyphData(AGlyph);
    if (GlyphCacheData <> nil) then
    begin
      AGlyphMetrics.Valid := GlyphCacheData.GlyphMetrics.Valid;
      AGlyphMetrics.OffsetX := GlyphCacheData.GlyphMetrics.OffsetX * FScale;
      AGlyphMetrics.OffsetY := GlyphCacheData.GlyphMetrics.OffsetY * FScale;
      AGlyphMetrics.Width := GlyphCacheData.GlyphMetrics.Width * FScale;
      AGlyphMetrics.Height := GlyphCacheData.GlyphMetrics.Height * FScale;
      AGlyphMetrics.AdvanceX := GlyphCacheData.GlyphMetrics.AdvanceX * FScale;
      AGlyphMetrics.AdvanceY := GlyphCacheData.GlyphMetrics.AdvanceY * FScale;
      Exit(True);
    end;
  end;

  if (AGlyph > High(Word)) then
  begin
    AGlyphMetrics := Default(TGlyphMetrics32);
    Exit;
  end;

  Item := FFontItem as IDWriteFontItem;
  GlyphIdx := Word(AGlyph);
  FillChar(DWriteMetrics, SizeOf(DWriteMetrics), 0);
  if Failed(Item.GetFontFace.GetDesignGlyphMetrics(@GlyphIdx, 1, @DWriteMetrics, False)) then
  begin
    AGlyphMetrics := Default(TGlyphMetrics32);
    Exit;
  end;

  BlackBoxW := Integer(DWriteMetrics.advanceWidth) - DWriteMetrics.leftSideBearing - DWriteMetrics.rightSideBearing;
  if (BlackBoxW < 0) then
    BlackBoxW := 0;
  BlackBoxH := Integer(DWriteMetrics.advanceHeight) - DWriteMetrics.topSideBearing - DWriteMetrics.bottomSideBearing;
  if (BlackBoxH < 0) then
    BlackBoxH := 0;

  EmMetrics.Valid := True;
  EmMetrics.OffsetX := DWriteMetrics.leftSideBearing;
  EmMetrics.OffsetY := DWriteMetrics.verticalOriginY - DWriteMetrics.topSideBearing;
  EmMetrics.Width := BlackBoxW;
  EmMetrics.Height := BlackBoxH;
  EmMetrics.AdvanceX := DWriteMetrics.advanceWidth;
  EmMetrics.AdvanceY := 0.0;

  if (IsCaching) then
    FGlyphCacheItem.AddGlyphData(AGlyph, EmMetrics);

  AGlyphMetrics.Valid := True;
  AGlyphMetrics.OffsetX := EmMetrics.OffsetX * FScale;
  AGlyphMetrics.OffsetY := EmMetrics.OffsetY * FScale;
  AGlyphMetrics.Width := EmMetrics.Width * FScale;
  AGlyphMetrics.Height := EmMetrics.Height * FScale;
  AGlyphMetrics.AdvanceX := EmMetrics.AdvanceX * FScale;
  AGlyphMetrics.AdvanceY := 0.0;

  Result := True;
end;

function TDWriteFontFace32.GetGlyphOutline(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32;
  APath: TCustomPath; AOffsetX, AOffsetY: Single): Boolean;
var
  GlyphCacheData: IGlyphCacheData;
  FirstGlyphIndex: Integer;
  Item: IDWriteFontItem;
  GlyphIdx: Word;
  SinkObj: TDWritePathGeometrySink;
  SinkIntf: IDWriteGeometrySink;
  Path: TArrayOfArrayOfFloatPoint;
  i, j: Integer;
  pp: PFloatPoint;
  P: TFloatPoint;
  EmMetrics: TGlyphMetrics32;
  ScaleInv: Single;
begin
  if (APath = nil) then
    Exit(GetGlyphMetrics(AGlyph, AGlyphMetrics));

  if (AGlyph > High(Word)) then
    Exit(False);

  // Try glyph cache first
  if (IsCaching) then
  begin
    GlyphCacheData := FGlyphCacheItem.FindGlyphData(AGlyph);
    if (GlyphCacheData <> nil) and (GlyphCacheData.PathValid) then
    begin
      APath.BeginUpdate;
      try
        Path := GlyphCacheData.Path;
        for i := 0 to High(Path) do
        begin
          if (Length(Path[i]) = 0) then
            Continue;

          pp := @Path[i, 0];
          for j := 0 to High(Path[i]) do
          begin
            P.X := pp.X * FCacheToFontScale + AOffsetX;
            P.Y := pp.Y * FCacheToFontScale + AOffsetY;

            if (j = 0) then
              APath.MoveTo(P)
            else
              APath.LineTo(P);

            Inc(pp);
          end;

          APath.EndPath(GlyphCacheData.PathClosed[i]);
        end;
      finally
        APath.EndUpdate;
      end;

      Exit(True);
    end;
  end else
    GlyphCacheData := nil;

  // Populate metrics (also ensures glyph metrics entry exists if caching)
  if (not GetGlyphMetrics(AGlyph, AGlyphMetrics)) then
    Exit(False);

  Item := FFontItem as IDWriteFontItem;
  GlyphIdx := Word(AGlyph);

  APath.BeginUpdate;
  try
    FirstGlyphIndex := High(TFlattenedPath(APath).Path) + 1;

    if (IsCaching) then
    begin
      SinkObj := TDWritePathGeometrySink.Create(APath, 0.0, 0.0);
      SinkIntf := SinkObj;
      if Failed(Item.GetFontFace.GetGlyphRunOutline(CacheEMSize, @GlyphIdx, nil, nil, 1, False, False, SinkIntf)) then
        Exit(False);
    end else
    begin
      SinkObj := TDWritePathGeometrySink.Create(APath, AOffsetX, AOffsetY);
      SinkIntf := SinkObj;
      if Failed(Item.GetFontFace.GetGlyphRunOutline(FEmSizePx, @GlyphIdx, nil, nil, 1, False, False, SinkIntf)) then
        Exit(False);
    end;
  finally
    APath.EndUpdate;
  end;

  if (not SinkObj.HasContours) then
    Exit(False);

  if (IsCaching) then
  begin
    if (GlyphCacheData = nil) then
      GlyphCacheData := FGlyphCacheItem.FindGlyphData(AGlyph);
    if (GlyphCacheData = nil) then
    begin
      if (FScale <> 0) then
        ScaleInv := 1.0 / FScale
      else
        ScaleInv := 0.0;
      EmMetrics.Valid := AGlyphMetrics.Valid;
      EmMetrics.OffsetX := AGlyphMetrics.OffsetX * ScaleInv;
      EmMetrics.OffsetY := AGlyphMetrics.OffsetY * ScaleInv;
      EmMetrics.Width := AGlyphMetrics.Width * ScaleInv;
      EmMetrics.Height := AGlyphMetrics.Height * ScaleInv;
      EmMetrics.AdvanceX := AGlyphMetrics.AdvanceX * ScaleInv;
      EmMetrics.AdvanceY := AGlyphMetrics.AdvanceY * ScaleInv;
      GlyphCacheData := FGlyphCacheItem.AddGlyphData(AGlyph, EmMetrics);
    end;

    // Copy CacheEMSize vertices to glyph cache, then scale & offset in-place
    GlyphCacheData.LoadFromPath(TFlattenedPath(APath), FirstGlyphIndex, 0, 0, 1.0);

    for i := FirstGlyphIndex to High(TFlattenedPath(APath).Path) do
      for j := 0 to High(TFlattenedPath(APath).Path[i]) do
      begin
        TFlattenedPath(APath).Path[i, j].X := TFlattenedPath(APath).Path[i, j].X * FCacheToFontScale + AOffsetX;
        TFlattenedPath(APath).Path[i, j].Y := TFlattenedPath(APath).Path[i, j].Y * FCacheToFontScale + AOffsetY;
      end;
  end;

  Result := True;
end;

function TDWriteFontFace32.GetKerning(AFirstGlyph, ASecondGlyph: Cardinal): Single;
begin
  // DirectWrite performs OpenType GPOS + legacy kern table kerning during shaping
  // (TDWriteTextShaper32.ShapeText). Legacy pair queries are handled via the shaper.
  Result := 0.0;
end;

function TDWriteFontFace32.GetFontFaceMetrics(const ATextLayout: TTextLayout;
  var AFontFaceMetrics: TFontFaceMetrics32): Boolean;
var
  Item: IDWriteFontItem;
  Metrics: TDWriteFontMetrics;
  WinMetrics: TOutlineTextMetricW;
  HasWin: Boolean;
  GlyphID: Cardinal;
  GlyphMetrics: TGlyphMetrics32;
begin
  Item := FFontItem as IDWriteFontItem;
  Metrics := Item.GetMetrics;
  HasWin := Item.GetWinMetrics(WinMetrics);

  GlyphMetrics := Default(TGlyphMetrics32);
  GlyphID := GetGlyphID(Graphics32Unicode.cpEmSpace);
  if (GlyphID = 0) or (not GetGlyphMetrics(GlyphID, GlyphMetrics)) then
  begin
    GlyphID := GetGlyphID(32);
    if (GlyphID <> 0) then
      GetGlyphMetrics(GlyphID, GlyphMetrics);
  end;

  AFontFaceMetrics.Valid := True;

  if (ATextLayout.VerticalMetrics = vmTypographic) then
  begin
    if (HasWin) then
    begin
      AFontFaceMetrics.Ascent := WinMetrics.otmAscent * FScale;
      AFontFaceMetrics.Descent := WinMetrics.otmDescent * FScale;
      if (Integer(WinMetrics.otmLineGap) >= 0) then
        AFontFaceMetrics.LineGap := WinMetrics.otmLineGap * FScale
      else
        AFontFaceMetrics.LineGap := Integer(WinMetrics.otmLineGap) * FScale;
    end else
    begin
      AFontFaceMetrics.Ascent := Metrics.ascent * FScale;
      AFontFaceMetrics.Descent := -Metrics.descent * FScale;
      AFontFaceMetrics.LineGap := Metrics.lineGap * FScale;
    end;
  end else
  begin
    if (HasWin) then
    begin
      AFontFaceMetrics.Ascent := WinMetrics.otmTextMetrics.tmAscent * FScale;
      AFontFaceMetrics.Descent := -WinMetrics.otmTextMetrics.tmDescent * FScale;
      AFontFaceMetrics.LineGap := WinMetrics.otmTextMetrics.tmExternalLeading * FScale;
    end else
    begin
      AFontFaceMetrics.Ascent := Metrics.ascent * FScale;
      AFontFaceMetrics.Descent := -Metrics.descent * FScale;
      AFontFaceMetrics.LineGap := Metrics.lineGap * FScale;
    end;
  end;

  AFontFaceMetrics.EMSize := Metrics.designUnitsPerEm;

  if (GlyphMetrics.Valid) then
    AFontFaceMetrics.EMSpaceWidth := GlyphMetrics.AdvanceX
  else
    AFontFaceMetrics.EMSpaceWidth := FEmSizePx;

  AFontFaceMetrics.UnderlinePosition := Metrics.underlinePosition * FScale;
  AFontFaceMetrics.UnderlineThickness := Metrics.underlineThickness * FScale;
  AFontFaceMetrics.StrikeoutPosition := Metrics.strikethroughPosition * FScale;
  AFontFaceMetrics.StrikeoutThickness := Metrics.strikethroughThickness * FScale;

  Result := True;
end;


//------------------------------------------------------------------------------
//
//      TDWriteTextAnalysisContext (IDWriteTextAnalysisSource + Sink)
//
//------------------------------------------------------------------------------
type
  TDWriteScriptRun = record
    TextPosition: Cardinal;
    TextLength: Cardinal;
    Analysis: TDWriteScriptAnalysis;
    Level: integer;
  end;

  TDWriteTextAnalysisContext = class(TInterfacedObject, IDWriteTextAnalysisSource, IDWriteTextAnalysisSink)
  private type
    TDWriteBiDiRuns = record
      fRanges: TArray<integer>;
      fLevels: TArray<integer>;
      fPosition: integer;
      Count: integer;
      function AddRange(aLength, Level: integer):integer;
    end;
  private
    FText: PWideChar;
    FTextLength: Cardinal;
    FLocaleName: UnicodeString;
    FScriptRuns: TArray<TDWriteScriptRun>;
    FScriptRunCount: Integer;
    FBreakpoints: TArray<TDWriteLineBreakpoint>;
    FBidiRuns: TDWriteBiDiRuns;
    FDirection: integer;
    procedure BuildBidiRuns();

  public
    constructor Create(AText: PWideChar; ATextLength: Cardinal; ANeedBreakpoints: Boolean);

    // IDWriteTextAnalysisSource
    function GetTextAtPosition(textPosition: Cardinal; out textString: PWideChar;
      out textLength: Cardinal): HRESULT; stdcall;
    function GetTextBeforePosition(textPosition: Cardinal; out textString: PWideChar;
      out textLength: Cardinal): HRESULT; stdcall;
    function GetParagraphReadingDirection: Cardinal; stdcall;
    function GetLocaleName(textPosition: Cardinal; out textLength: Cardinal;
      out localeName: PWideChar): HRESULT; stdcall;
    function GetNumberSubstitution(textPosition: Cardinal; out textLength: Cardinal;
      out numberSubstitution: IUnknown): HRESULT; stdcall;

    // IDWriteTextAnalysisSink
    function SetScriptAnalysis(textPosition: Cardinal; textLength: Cardinal;
      scriptAnalysis: PDWriteScriptAnalysis): HRESULT; stdcall;
    function SetLineBreakpoints(textPosition: Cardinal; textLength: Cardinal;
      lineBreakpoints: PDWriteLineBreakpoint): HRESULT; stdcall;
    function SetBidiLevel(textPosition: Cardinal; textLength: Cardinal;
      explicitLevel: Byte; resolvedLevel: Byte): HRESULT; stdcall;
    function SetNumberSubstitution(textPosition: Cardinal; textLength: Cardinal;
      const numberSubstitution: IUnknown): HRESULT; stdcall;
  end;

//------------------------------------------------------------------------------

constructor TDWriteTextAnalysisContext.Create(AText: PWideChar; ATextLength: Cardinal; ANeedBreakpoints: Boolean);
begin
  inherited Create;
  FText := AText;
  FTextLength := ATextLength;
  FLocaleName := '';
  SetLength(FScriptRuns, 4);
  FScriptRunCount := 0;
  if ANeedBreakpoints and (ATextLength > 0) then
  begin
    SetLength(FBreakpoints, ATextLength);
    FillChar(FBreakpoints[0], ATextLength * SizeOf(TDWriteLineBreakpoint), 0);
  end;
end;

function TDWriteTextAnalysisContext.GetTextAtPosition(textPosition: Cardinal;
  out textString: PWideChar; out textLength: Cardinal): HRESULT;
begin
  if (textPosition >= FTextLength) then
  begin
    textString := nil;
    textLength := 0;
  end else
  begin
    textString := FText + textPosition;
    textLength := FTextLength - textPosition;
  end;
  Result := S_OK;
end;

function TDWriteTextAnalysisContext.GetTextBeforePosition(textPosition: Cardinal;
  out textString: PWideChar; out textLength: Cardinal): HRESULT;
begin
  if (textPosition = 0) or (textPosition > FTextLength) then
  begin
    textString := nil;
    textLength := 0;
  end else
  begin
    textString := FText;
    textLength := textPosition;
  end;
  Result := S_OK;
end;

function TDWriteTextAnalysisContext.GetParagraphReadingDirection: Cardinal;
begin
  Result := FDirection;
end;

function TDWriteTextAnalysisContext.GetLocaleName(textPosition: Cardinal;
  out textLength: Cardinal; out localeName: PWideChar): HRESULT;
begin
  if (textPosition >= FTextLength) then
    textLength := 0
  else
    textLength := FTextLength - textPosition;
  localeName := PWideChar(FLocaleName);
  Result := S_OK;
end;

function TDWriteTextAnalysisContext.GetNumberSubstitution(textPosition: Cardinal;
  out textLength: Cardinal; out numberSubstitution: IUnknown): HRESULT;
begin
  if (textPosition >= FTextLength) then
    textLength := 0
  else
    textLength := FTextLength - textPosition;
  numberSubstitution := nil;
  Result := S_OK;
end;

function TDWriteTextAnalysisContext.SetScriptAnalysis(textPosition: Cardinal;
  textLength: Cardinal; scriptAnalysis: PDWriteScriptAnalysis): HRESULT;
begin
  if (FScriptRunCount >= Length(FScriptRuns)) then
    SetLength(FScriptRuns, Length(FScriptRuns) * 2);
  FScriptRuns[FScriptRunCount].TextPosition := textPosition;
  FScriptRuns[FScriptRunCount].TextLength := textLength;
  FScriptRuns[FScriptRunCount].Analysis := scriptAnalysis^;
  Inc(FScriptRunCount);
  Result := S_OK;
end;

function TDWriteTextAnalysisContext.SetLineBreakpoints(textPosition: Cardinal;
  textLength: Cardinal; lineBreakpoints: PDWriteLineBreakpoint): HRESULT;
begin
  if (textPosition + textLength <= Cardinal(Length(FBreakpoints))) and (textLength > 0) then
    Move(lineBreakpoints^, FBreakpoints[textPosition], textLength * SizeOf(TDWriteLineBreakpoint));
  Result := S_OK;
end;

function TDWriteTextAnalysisContext.SetBidiLevel(textPosition: Cardinal;
  textLength: Cardinal; explicitLevel: Byte; resolvedLevel: Byte): HRESULT;
begin
  if FBidiRuns.fPosition < integer(textPosition) then
     FBidiRuns.AddRange(integer(textPosition)- FBidiRuns.fPosition,-1);

  FBidiRuns.AddRange(textLength, resolvedLevel);
  Result := S_OK;
end;

function TDWriteTextAnalysisContext.SetNumberSubstitution(textPosition: Cardinal;
  textLength: Cardinal; const numberSubstitution: IUnknown): HRESULT;
begin
  Result := S_OK;
end;


//------------------------------------------------------------------------------
//
//      TDWriteTextShaper32
//
//------------------------------------------------------------------------------
function TDWriteTextShaper32.ShapeText(const AFontFace: IFontFace32;
  const AText: UnicodeString; AStartIndex, ALength: Integer;
  const ATextLayout: TTextLayout; out ARun: TShapedGlyphRun32): Boolean;
var
  DWAccess: IDWriteFontFaceAccess;
  NominalShaper: ITextShaper32;
  DWFontFace: IDWriteFontFace;
  EmSizePx: Single;
  PText: PWideChar;
  DWFeatures: TArray<TDWriteFontFeature>;
  TypoFeatures: TDWriteTypographicFeatures;
  TypoFeaturesPtr: PDWriteTypographicFeatures;
  FeatureRangeLen: Cardinal;
  i: Integer;
  ContextObj: TDWriteTextAnalysisContext;
  SourceIntf: IDWriteTextAnalysisSource;
  SinkIntf: IDWriteTextAnalysisSink;
  hr: HRESULT;
  RunIdx: Integer;
  RunStart, RunLen: Integer;
  RunChars: PWideChar;
  ScriptAnalysis: TDWriteScriptAnalysis;
  ClusterMap: TArray<Word>;
  TextProps: TArray<TDWriteShapingTextProperties>;
  GlyphIndices: TArray<Word>;
  GlyphProps: TArray<TDWriteShapingGlyphProperties>;
  GlyphAdvances: TArray<Single>;
  GlyphOffsets: TArray<TDWriteGlyphOffset>;
  MaxGlyphs, ActualGlyphCount: Cardinal;
  OutGlyphs: TShapedGlyphs32;
  OutGlyphCount: Integer;
  OutClusters: TTextClusters32;
  OutClusterCount: Integer;
  c, cEnd, k: Integer;
  GlyphStart, GlyphEnd: Integer;
  WCh: Word;
  IsSpace, UnsafeToBreak, NeedBreakpoints: Boolean;
  BreakCat: TTextBreakCategory;
  BP, PrevBP: Byte;
  CondBefore, PrevCondAfter: Byte;
  ClusterFirstGlyph: Integer;
  ClusterAdvanceX: Single;
  Flags: TShapedGlyphFlags;
  EmptyLocale: UnicodeString;
  isRtl: boolean;

  procedure EnsureGlyphCapacity(ANeeded: Integer);
  var
    NewCap: Integer;
  begin
    if (ANeeded > Length(OutGlyphs)) then
    begin
      NewCap := Length(OutGlyphs) * 2;
      if (NewCap < ANeeded) then
        NewCap := ANeeded;
      SetLength(OutGlyphs, NewCap);
    end;
  end;

  procedure EnsureClusterCapacity(ANeeded: Integer);
  var
    NewCap: Integer;
  begin
    if (ANeeded > Length(OutClusters)) then
    begin
      NewCap := Length(OutClusters) * 2;
      if (NewCap < ANeeded) then
        NewCap := ANeeded;
      SetLength(OutClusters, NewCap);
    end;
  end;

var
  GlyphMetrics: TGlyphmetrics32;
  Features: TOpenTypeFeatures;
begin
  ARun := Default(TShapedGlyphRun32);
  ARun.FontFace := AFontFace;
  ARun.IsRightToLeft := False;

  if (AFontFace = nil) or (ALength <= 0) or (AStartIndex < 1) or (AStartIndex > Length(AText)) then
    Exit(True);

  if (AStartIndex + ALength - 1 > Length(AText)) then
    ALength := Length(AText) - AStartIndex + 1;

  if (not EnsureDirectWriteLoaded) or (not Supports(AFontFace, IDWriteFontFaceAccess, DWAccess)) then
  begin
    NominalShaper := TNominalTextShaper32.Create;
    Result := NominalShaper.ShapeText(AFontFace, AText, AStartIndex, ALength, ATextLayout, ARun);
    Exit;
  end;

  // Build effective OpenType feature list starting with deterministic defaults
  // matching OpenType / CSS / IDWriteTextLayout defaults:
  // - 'kern' explicitly set from ATextLayout.Kerning
  // - 'liga', 'clig', 'calt' enabled by default (low-level IDWriteTextAnalyzer.GetGlyphs
  //   does not enable 'liga' automatically for Latin unless requested)
  // Any matching tag in ATextLayout.DWFeatures overrides these defaults.
  Features := Default(TOpenTypeFeatures);
  Features[OT_TAG_LIGA] := True;
  Features[OT_TAG_CLIG] := True;
  Features[OT_TAG_CALT] := True;
  Features.Add(ATextLayout.Features);
  if (not Features.Contains(OT_TAG_KERN)) then
    Features[OT_TAG_KERN] := ATextLayout.Kerning;

  SetLength(DWFeatures, Features.Count);
  for i := 0 to Features.Count - 1 do
  begin
    DWFeatures[i].nameTag := Features.Tags[i].AsCardinal;
    DWFeatures[i].parameter := Features.Parameters[i];
  end;

  NeedBreakpoints := not ATextLayout.SingleLine;
  PText := @AText[AStartIndex];
  ContextObj := TDWriteTextAnalysisContext.Create(PText, Cardinal(ALength), NeedBreakpoints);

  if ATextLayout.RightToLeft then
    ContextObj.FDirection := DWRITE_READING_DIRECTION_RIGHT_TO_LEFT
  else
    ContextObj.FDirection := DWRITE_READING_DIRECTION_LEFT_TO_RIGHT;

  SourceIntf := ContextObj;
  SinkIntf := ContextObj;

  hr := GDWriteTextAnalyzer.AnalyzeScript(SourceIntf, 0, Cardinal(ALength), SinkIntf);
  if Failed(hr) then
  begin
    NominalShaper := TNominalTextShaper32.Create;
    Result := NominalShaper.ShapeText(AFontFace, AText, AStartIndex, ALength, ATextLayout, ARun);
    Exit;
  end;
   hr := GDWriteTextAnalyzer.AnalyzeBidi(SourceIntf, 0, Cardinal(ALength), SinkIntf);
   if hr = S_OK then
      ContextObj.BuildBidiRuns;

   Setlength(ARun.RunsDir, ContextObj.FScriptRunCount);

  if NeedBreakpoints then
    GDWriteTextAnalyzer.AnalyzeLineBreakpoints(SourceIntf, 0, Cardinal(ALength), SinkIntf);

  DWFontFace := IDWriteFontFace(DWAccess.GetDWriteFontFace);
  EmSizePx := DWAccess.GetEmSizePx;
  EmptyLocale := '';

  SetLength(OutGlyphs, ALength);
  SetLength(OutClusters, ALength);
  OutGlyphCount := 0;
  OutClusterCount := 0;

  AFontFace.BeginSession;
  try
    for RunIdx := 0 to ContextObj.FScriptRunCount - 1 do
    begin
      RunStart := Integer(ContextObj.FScriptRuns[RunIdx].TextPosition);
      RunLen := Integer(ContextObj.FScriptRuns[RunIdx].TextLength);
      ARun.RunsDir[RunIdx].spanStart := OutClusterCount;
      ARun.RunsDir[RunIdx].spanLevel := ContextObj.FScriptRuns[RunIdx].Level;
      if (RunLen <= 0) then
        Continue;

      RunChars := PText + RunStart;
      ScriptAnalysis := ContextObj.FScriptRuns[RunIdx].Analysis;

      TypoFeatures.features := @DWFeatures[0];
      TypoFeatures.featureCount := Cardinal(Length(DWFeatures));
      TypoFeaturesPtr := @TypoFeatures;
      FeatureRangeLen := Cardinal(RunLen);

      SetLength(ClusterMap, RunLen);
      SetLength(TextProps, RunLen);

      MaxGlyphs := Cardinal(Max(32, (RunLen * 3) div 2 + 16));
      ActualGlyphCount := 0;
      isRtl := odd(ContextObj.FScriptRuns[RunIdx].Level) ;
      repeat
        SetLength(GlyphIndices, MaxGlyphs);
        SetLength(GlyphProps, MaxGlyphs);
        hr := GDWriteTextAnalyzer.GetGlyphs(
          RunChars, Cardinal(RunLen),
          DWFontFace, False, isRtl,
          @ScriptAnalysis, PWideChar(EmptyLocale), nil,
          @TypoFeaturesPtr, @FeatureRangeLen, 1,
          MaxGlyphs,
          @ClusterMap[0], @TextProps[0],
          @GlyphIndices[0], @GlyphProps[0],
          ActualGlyphCount);
        if (hr = D2DERR_INSUFFICIENT_BUFFER) then
          MaxGlyphs := MaxGlyphs * 2;
      until (hr <> D2DERR_INSUFFICIENT_BUFFER);

      if Failed(hr) then
      begin
        NominalShaper := TNominalTextShaper32.Create;
        Result := NominalShaper.ShapeText(AFontFace, AText, AStartIndex, ALength, ATextLayout, ARun);
        Exit;
      end;

      if (ActualGlyphCount > 0) then
      begin
        SetLength(GlyphAdvances, ActualGlyphCount);
        SetLength(GlyphOffsets, ActualGlyphCount);
        hr := GDWriteTextAnalyzer.GetGlyphPlacements(
          RunChars, @ClusterMap[0], @TextProps[0], Cardinal(RunLen),
          @GlyphIndices[0], @GlyphProps[0], ActualGlyphCount,
          DWFontFace, EmSizePx, False, isRtl,
          @ScriptAnalysis, PWideChar(EmptyLocale),
          @TypoFeaturesPtr, @FeatureRangeLen, 1,
          @GlyphAdvances[0], @GlyphOffsets[0]);
        if Failed(hr) then
        begin
          NominalShaper := TNominalTextShaper32.Create;
          Result := NominalShaper.ShapeText(AFontFace, AText, AStartIndex, ALength, ATextLayout, ARun);
          Exit;
        end;
      end;

      // Group UTF-16 code units by ClusterMap into clusters and emit glyphs
      c := 0;
      while (c < RunLen) do
      begin
        GlyphStart := ClusterMap[c];
        cEnd := c + 1;
        while (cEnd < RunLen) and (ClusterMap[cEnd] = GlyphStart) do
          Inc(cEnd);

        if (cEnd < RunLen) then
          GlyphEnd := ClusterMap[cEnd]
        else
          GlyphEnd := Integer(ActualGlyphCount);

        if (GlyphStart < 0) then
          GlyphStart := 0;
        if (GlyphEnd > Integer(ActualGlyphCount)) then
          GlyphEnd := Integer(ActualGlyphCount);
        if (GlyphEnd < GlyphStart) then
          GlyphEnd := GlyphStart;

        WCh := Ord(RunChars[c]);
        case WCh of
          $00A0, // No-break space
          $2007, // Figure space
          $202F, // Narrow no-break space
          $2060, // Word joiner
          $FEFF: // Zero width no-break space
            begin
              IsSpace := False;
              BreakCat := TextBreakNoBreak;
            end;
        else
          if (not NeedBreakpoints) then
          begin
            IsSpace := (WCh = $0020) or (WCh = $0009) or (WCh = $1680) or
                       ((WCh >= $2000) and (WCh <= $200A)) or (WCh = $205F) or (WCh = $3000);
            if (IsSpace) then
              BreakCat := TextBreakBreakable
            else
              BreakCat := TextBreakNoBreak;
          end else
          begin
            BP := ContextObj.FBreakpoints[RunStart + c];
            IsSpace := ((BP and DWRITE_LINE_BREAKPOINT_WHITESPACE) <> 0);
            if (IsSpace) then
              BreakCat := TextBreakBreakable
            else
            if (RunStart + c > 0) then
            begin
              CondBefore := BP and DWRITE_LINE_BREAKPOINT_BEFORE_MASK;
              PrevBP := ContextObj.FBreakpoints[RunStart + c - 1];
              PrevCondAfter := (PrevBP and DWRITE_LINE_BREAKPOINT_AFTER_MASK) shr 2;
              if (CondBefore = DWRITE_BREAK_CONDITION_MUST_BREAK) or
                 (PrevCondAfter = DWRITE_BREAK_CONDITION_MUST_BREAK) or
                 (((CondBefore = DWRITE_BREAK_CONDITION_CAN_BREAK) or (PrevCondAfter = DWRITE_BREAK_CONDITION_CAN_BREAK)) and
                  (CondBefore <> DWRITE_BREAK_CONDITION_MAY_NOT_BREAK) and
                  (PrevCondAfter <> DWRITE_BREAK_CONDITION_MAY_NOT_BREAK)) then
                BreakCat := TextBreakBreakable
              else
                BreakCat := TextBreakNoBreak;
            end else
              BreakCat := TextBreakNoBreak;
          end;
        end;

        UnsafeToBreak := ((TextProps[c] and DWRITE_SHAPING_TEXT_SHAPED_ALONE) = 0);

        ClusterFirstGlyph := OutGlyphCount;
        ClusterAdvanceX := 0.0;
        EnsureGlyphCapacity(OutGlyphCount + (GlyphEnd - GlyphStart));

        for k := GlyphStart to GlyphEnd - 1 do
        begin
          Flags := [];
          if (k = GlyphStart) then
            Include(Flags, sgfClusterStart);
          if (UnsafeToBreak) then
            Include(Flags, sgfUnsafeToBreak);
          if (IsSpace) then
            Include(Flags, sgfWhitespace);
          if ((GlyphProps[k] and DWRITE_SHAPING_GLYPH_ZERO_WIDTH) <> 0) then
            Include(Flags, sgfZeroWidth);
          if isRtl then
             Include(Flags, sgfRightOrg);

          OutGlyphs[OutGlyphCount].GlyphID := GlyphIndices[k];
          OutGlyphs[OutGlyphCount].Cluster := RunStart + c;
          OutGlyphs[OutGlyphCount].AdvanceX := GlyphAdvances[k];
          OutGlyphs[OutGlyphCount].AdvanceY := 0.0;
          OutGlyphs[OutGlyphCount].AdvanceOffset := GlyphOffsets[k].advanceOffset;
          OutGlyphs[OutGlyphCount].AscenderOffset := GlyphOffsets[k].ascenderOffset;
          OutGlyphs[OutGlyphCount].Flags := Flags;

          // Adaptation for logical order some glyphs have both non-null advance and offset
          // Uniscribe handles them properly
          if isRtl then
          with OutGlyphs[OutGlyphCount] do
          begin
            AFontFace.GetGlyphMetrics(GlyphID, GlyphMetrics);
            AdvanceOffset := GlyphMetrics.AdvanceX + AdvanceOffset - AdvanceX;
          end;
          ClusterAdvanceX := ClusterAdvanceX + GlyphAdvances[k];
          Inc(OutGlyphCount);
        end;

        EnsureClusterCapacity(OutClusterCount + 1);
        OutClusters[OutClusterCount].TextIndex := RunStart + c;
        OutClusters[OutClusterCount].TextLength := cEnd - c;
        OutClusters[OutClusterCount].GlyphIndex := ClusterFirstGlyph;
        OutClusters[OutClusterCount].GlyphCount := GlyphEnd - GlyphStart;
        OutClusters[OutClusterCount].BreakCategory := BreakCat;
        OutClusters[OutClusterCount].IsWhitespace := IsSpace;
        OutClusters[OutClusterCount].UnsafeToBreak := UnsafeToBreak;
        OutClusters[OutClusterCount].AdvanceX := ClusterAdvanceX;
        Inc(OutClusterCount);

        c := cEnd;
      end;

      with ARun.RunsDir[RunIdx] do
         spanLength := OutClusterCount - spanStart;
    end;
  finally
    AFontFace.EndSession;
  end;

  SetLength(OutGlyphs, OutGlyphCount);
  SetLength(OutClusters, OutClusterCount);
  ARun.Glyphs := OutGlyphs;
  ARun.Clusters := OutClusters;
  Result := True;
end;

procedure TDWriteTextAnalysisContext.BuildBidiRuns;
var
  i, BidiRange, BidiLevel: integer;
  AvailableRange, cPos: integer;
  Index, Added, NewSpanSize: integer;
  NewSpans: TArray<TDWriteScriptRun>;
begin
 AvailableRange := 0;
 cPos  := 0;
 Index := 0;
 Added := 0;
 Setlength(NewSpans, FScriptRunCount+ FBidiRuns.Count);
 for i := 0 to FBidiRuns.Count-1 do
 begin
    BidiRange := FBidiRuns.fRanges[i];
    BidiLevel := FBidiRuns.fLevels[i];
    repeat
        NewSpanSize := AvailableRange - cPos;
        if (NewSpanSize = 0) and (Index < FScriptRunCount) then
        with FScriptRuns[Index] do
        begin
           NewSpanSize := textLength;
           AvailableRange := textPosition + textLength;
           inc(Index);
        end;
        if NewSpanSize > BidiRange then
           NewSpanSize := BidiRange;
        if NewSpanSize = 0 then
           break;
        with NewSpans[Added] do
        if BidiLevel <> -1 then
        begin
          TextPosition := cPos;
          TextLength := NewSpanSize;
          Analysis := FScriptRuns[Index-1].Analysis;
          Level := BidiLevel;
          inc(Added);
        end;
        Inc(cPos, NewSpanSize);
        Dec(BidiRange, NewSpanSize);
    until BidiRange = 0;
 end;
 SetLength(NewSpans, Added);
 FScriptRunCount := Added;
 FScriptRuns := NewSpans;
end;

{ TDWriteTextAnalysisContext.TDWriteBiDiRuns }

function TDWriteTextAnalysisContext.TDWriteBiDiRuns.AddRange(aLength,
  Level: integer): integer;
var
  NewCapacity: integer;
begin
  if (Count >= Length(fRanges)) then
  begin
    NewCapacity := Length(fRanges);
    if NewCapacity = 0 then
       NewCapacity := 2;
    SetLength(fRanges, NewCapacity * 2);
    SetLength(fLevels, NewCapacity * 2);
  end;
  fRanges[Count] := aLength;
  fLevels[Count] := Level;
  fPosition := fPosition + aLength;
  Inc(Count);
  Result := S_OK;
end;

initialization

finalization
  // Release cached IDWriteFontFace objects before releasing factory and unloading dwrite.dll
  TDWriteFontFace32.ClearCache;
  UnloadDirectWrite;

end.
