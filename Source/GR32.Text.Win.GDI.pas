unit GR32.Text.Win.GDI;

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
 * The Original Code is Delphi/Windows text vectorization utilities for Graphics32
 *
 * The Initial Developer of the Original Code is
 * Mattias Andersson <mattias@centaurix.com>
 *
 * Portions created by the Initial Developer are Copyright (C) 2012
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

//------------------------------------------------------------------------------
//
//      GDI & Uniscribe font face and text shaper provider for Windows
//
//------------------------------------------------------------------------------
//
//      This unit should be considered internal to Graphics32.
//
//      Use the corresponding functions in GR32.Text.Win or the backend instead.
//
//------------------------------------------------------------------------------

uses
  Generics.Defaults,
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
//      OpenType vertical font metrics
//
//------------------------------------------------------------------------------
// Typographic metrics
//------------------------------------------------------------------------------
//
// Ascender ...........................................................................
//
// em height ..........................................................................
//                                                                      ^^^
// Cap height . FFFFFFFFFFFFFFFFFFFFFF  iiii ......................... ^:::^ ..........
//              F::::::::::::::::::::F i::::i                         ^::^::^
//              F::::::::::::::::::::F  iiii                         ^::^ ^::^
//              FF::::::FFFFFFFFF::::F                              ^^^^   ^^^^
// X height ..... F:::::F ..... FFFFFFiiiiiii .. ggggggggg   ggggg aaaaaaaaaaaaa ......
//                F:::::F             i:::::i   g:::::::::ggg::::g a::::::::::::a
//                F::::::FFFFFFFFFF    i::::i  g:::::::::::::::::g aaaaaaaaa:::::a
//                F:::::::::::::::F    i::::i g::::::ggggg::::::gg          a::::a
//                F:::::::::::::::F    i::::i g:::::g     g:::::g    aaaaaaa:::::a
//                F::::::FFFFFFFFFF    i::::i g:::::g     g:::::g  aa::::::::::::a
//                F:::::F              i::::i g:::::g     g:::::g a::::aaaa::::::a
//                F:::::F              i::::i g::::::g    g:::::ga::::a    a:::::a
//              FF:::::::FF           i::::::ig:::::::ggggg:::::ga::::a    a:::::a
//              F::::::::FF           i::::::i g::::::::::::::::ga:::::aaaa::::::a
//              F::::::::FF           i::::::i  gg::::::::::::::g a::::::::::aa:::a
// Baseline ... FFFFFFFFFFF ......... iiiiiiii    gggggggg::::::g  aaaaaaaaaa  aaaa ...
//                                                        g:::::g
//                                            gggggg      g:::::g
//                                            g:::::gg   gg:::::g
//                                             g::::::ggg:::::::g
//                                              gg:::::::::::::g
//                                                ggg::::::ggg
//                                                   gggggg
//
//
// Descender ..........................................................................
//
//------------------------------------------------------------------------------
// Win metrics
//------------------------------------------------------------------------------
//
// .............................................................-....
//           ^        ^                           oooo          ^
//           |        | Internal leading        oo::::oo        |
//           |        v                        o:::oo:::o       |
// ..........|. FFFFFFFFFFFFFFFFFFFFFF ....... o::o  o::o ......|....
//           |  F::::::::::::::::::::F         o:::oo:::o       |
//           |  F::::::::::::::::::::F          oo::::oo      Height
//           |  FF::::::FFFFFFFFF::::F            oooo          |
//           |    F:::::F       FFFFFF      ggggggggg   ggggg   |
//           |    F:::::F                  g:::::::::ggg::::g   |
//        Ascent  F::::::FFFFFFFFFF       g:::::::::::::::::g   |
//           |    F:::::::::::::::F      g::::::ggggg::::::gg   |
//           |    F:::::::::::::::F      g:::::g     g:::::g    |
//           |    F::::::FFFFFFFFFF      g:::::g     g:::::g    |
//           |    F:::::F                g:::::g     g:::::g    |
//           |    F:::::F                g::::::g    g:::::g    |
//           |  FF:::::::FF              g:::::::ggggg:::::g    |
//           |  F::::::::FF               g::::::::::::::::g    |
//           |  F::::::::FF                gg::::::::::::::g    |
// Baseline .*. FFFFFFFFFFF ................ gggggggg::::::g ...|....
//           |                                       g:::::g    |
//           |                           gggggg      g:::::g    |
//           |                           g:::::gg   gg:::::g    |
//        Descent                         g::::::ggg:::::::g    |
//           |                             gg:::::::::::::g     |
//           v                               ggg::::::ggg       v
// ..........-................................. gggggg .........-....
//                    ^
//                    | External leading
//                    v
// ....................................................................................
//


//------------------------------------------------------------------------------
//
//      TGDIFontFace32
//
//------------------------------------------------------------------------------
//
// Implements IFontFace32 for Windows using GDI.
//
// Besides the basic IFontFace32 functionality, which is to get font data from
// Windows, the class employs a metadata cache. This avoids repeated calls to
// GDI to get font and glyph metrics resulting in a factor 10 speedup.
// The metadata cache is mandatory and data is never evicted from it but since
// cache entries are relatively small, and each entry represents a font, it
// shouldn't be necessary to limit the size.
// If need be the cache can be manually cleared with the TGDIFontFace32.ClearCache
// method.
//
// In addition, the generic glyph cache is also used.
// This reduces the impact of the second-most costly operation: Retrieving glyph
// outlines and converting them to polygons. The result is an additional factor
// 10 speedup. The glyph cache is optional but enabled by default. It can be
// enabled and disabled with EnableGlyphCache and DisableGlyphCache.
//
//------------------------------------------------------------------------------
type
  TScriptCache = Pointer;
  PScriptCache = ^TScriptCache;

  TFontData = record
    FontDC: HDC;
    Font: HFONT;

    LogFont: TLogFont;
    OutlineTextMetric: TOutlineTextMetric;
    Scale: Double; // Scale to get from EM size to font size
    ScaleInv: Double; // 1/Scale
  end;

  // Metadata cache item
  IFontItem = interface
    // Returns font metrics in AFontData. These metrics must be scaled
    // by the caller using the value returned in AFontData.Scale.
    // The desired font size is specified by AFontData.LogFont.lfHeight.
    // AFontData.LogFont is not modified.
    procedure GetFontData(var AFontData: TFontData);
    // Maps a supplementary-plane UCS-4 codepoint (> $FFFF) via OpenType cmap format 12.
    function GetNonBmpGlyphID(ACodePoint: Cardinal): Cardinal;
    // Returns pointer to the cached Uniscribe SCRIPT_CACHE handle for this font face.
    function GetScriptCache: PScriptCache;
    // Returns True if the font contains an OpenType GPOS table.
    function HasGPOSTable: Boolean;
  end;

  // Internal bridge allowing TUniscribeTextShaper32 to access GDI resources
  // on a TGDIFontFace32 instance without breaking IFontFace32 abstraction.
  IGDIFontFaceAccess = interface
    ['{9B4E2A17-6C3D-48E1-B5A2-7F1D8C3E4A60}']
    function GetFontDC: HDC;
    function GetFontScale: Double;
    function GetScriptCache: PScriptCache;
    function HasGPOSTable: Boolean;
  end;

type
  TGDIFontFace32 = class(TInterfacedObject, IFontFace32, IGDIFontFaceAccess)
  private class var
    // Font metadata cache
    FFontCache: TDictionary<TFontKey, IFontItem>;

  private
    class constructor Create;
    class destructor Destroy;

  private
    // Values copied from FFontItem
    FFontData: TFontData;

  private
    // Font metadata cache
    FFontItem: IFontItem;
    FFontKey: TFontKey;

    function GetFontKey: TFontKey;

  private
    // Obsolete stuff
    FSessionCount: integer;

  private
    // Outline cache
    FGlyphCacheItem: IGlyphCacheFontItem;
    FBezierToCacheScale: Single;
    FCacheToFontScale: Single;


  private type
    TKerningPairs = TArray<TKerningPair>;
  private
    // Kerning
    // TODO : Move to TFontItem
    FHasKerning: boolean;
    FKerningPairs: TKerningPairs;
{$ifndef FPC}
  private
    class var FKerningComparer: IComparer<TKerningPair>;
{$endif}

  private
    procedure AssignGlyphMetrics(const GlyphMetrics: TGlyphMetrics; var AGlyphMetrics: TGlyphMetrics32; AScale: Single = 1.0);
    procedure CopyGlyphMetrics(const ASource: TGlyphMetrics32; out ADest: TGlyphMetrics32; AScale: Single);
    function GetIsCaching: boolean; {$IFDEF USEINLINING} inline; {$ENDIF}
    property IsCaching: boolean read GetIsCaching;

  private
    // IFontFace32
    procedure BeginSession;
    procedure EndSession;

    function GetFontFaceMetrics(const ATextLayout: TTextLayout; var AFontFaceMetrics: TFontFaceMetrics32): boolean;
    function GetGlyphID(ACodePoint: Cardinal): Cardinal;
    function GetGlyphIDs(const ACodePoints: TCodepointString; out AGlyphs: TGlyphString): boolean;
    function GetGlyphMetrics(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32): boolean;
    function GetGlyphOutline(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32; APath: TCustomPath; AOffsetX: Single = 0; AOffsetY: Single = 0): boolean;
    function GetKerning(AFirstGlyph, ASecondGlyph: Cardinal): Single;

  private
    // IGDIFontFaceAccess
    function GetFontDC: HDC;
    function GetFontScale: Double;
    function GetScriptCache: PScriptCache;
    function HasGPOSTable: Boolean;

  public
    constructor Create(AFont: HFont);

    class procedure ClearCache;
  end;


//------------------------------------------------------------------------------
//
//      TUniscribeTextShaper32
//
//------------------------------------------------------------------------------
// Implements ITextShaper32 for Windows using Uniscribe (usp10.dll) OpenType
// shaping (ScriptItemizeOpenType / ScriptShapeOpenType / ScriptPlaceOpenType)
// with automatic fallback to legacy ScriptShape / ScriptPlace and GDI
// GetKerningPairs for fonts without a GPOS table.
//------------------------------------------------------------------------------
type
  TUniscribeTextShaper32 = class(TInterfacedObject, ITextShaper32)
  public
    function ShapeText(const AFontFace: IFontFace32; const AText: UnicodeString;
      AStartIndex, ALength: Integer; const ATextLayout: TTextLayout;
      out ARun: TShapedGlyphRun32): boolean;
  end;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  Classes,
  Math,
  SysUtils,
  GR32.BigEndian,
  GR32.Text.Unicode;

const
  VertFlip_mat2: TMat2 = (
    eM11: (Fract: 0; Value: 1);
    eM12: (Fract: 0; Value: 0);
    eM21: (Fract: 0; Value: 0);
    eM22: (Fract: 0; Value: -1); // Reversed Y axis
  );

const
{$if not declared(GGO_GLYPH_INDEX)}
  GGO_GLYPH_INDEX = $0080;
{$ifend}
  GGO_UNHINTED = $0100;
{$if not declared(GGI_MARK_NONEXISTING_GLYPHS)}
  GGI_MARK_NONEXISTING_GLYPHS = $0001;
{$ifend}
  CMAP_TABLE_TAG: TOpenTypeTag = (AsTableName: 'cmap');// = $70616D63; // 'cmap' in little-endian DWORD order
  GPOS_TABLE_TAG: TOpenTypeTag = (AsTableName: 'GPOS');// = $534F5047; // 'GPOS' in little-endian DWORD order

const
  TT_PRIM_CSPLINE = 3;

//------------------------------------------------------------------------------
//
//      Uniscribe (usp10.dll) bindings
//
//------------------------------------------------------------------------------
const
  USP_E_SCRIPT_NOT_IN_FONT = HRESULT($80040200);
  E_OUTOFMEMORY            = HRESULT($8007000E);
  E_PENDING                = HRESULT($8000000A);

  SCRIPT_UNDEFINED = 0;

  // SCRIPT_ANALYSIS bit masks (Flags: Word)
  SCRIPT_ANALYSIS_SCRIPT_MASK = $03FF; // eScript : 10
  SCRIPT_ANALYSIS_RTL         = $0400; // fRTL : 1
  SCRIPT_ANALYSIS_LAYOUT_RTL  = $0800; // fLayoutRTL : 1
  SCRIPT_ANALYSIS_LINK_BEFORE = $1000; // fLinkBefore : 1
  SCRIPT_ANALYSIS_LINK_AFTER  = $2000; // fLinkAfter : 1
  SCRIPT_ANALYSIS_LOGICAL     = $4000; // fLogicalOrder : 1
  SCRIPT_ANALYSIS_NO_GLYPHIDX = $8000; // fNoGlyphIndex : 1

  // SCRIPT_LOGATTR bit masks (Byte)
  SCRIPT_LOGATTR_SOFTBREAK  = $01; // fSoftBreak : 1
  SCRIPT_LOGATTR_WHITESPACE = $02; // fWhiteSpace : 1
  SCRIPT_LOGATTR_CHARSTOP   = $04; // fCharStop : 1
  SCRIPT_LOGATTR_WORDSTOP   = $08; // fWordStop : 1
  SCRIPT_LOGATTR_INVALID    = $10; // fInvalid : 1

  // SCRIPT_CHARPROP bit masks (Word)
  SCRIPT_CHARPROP_CAN_GLYPH_ALONE = $0001; // fCanGlyphAlone : 1

  // SCRIPT_VISATTR bit masks (Word)
  SCRIPT_VISATTR_JUSTIFICATION_MASK = $000F; // uJustification : 4
  SCRIPT_VISATTR_CLUSTER_START      = $0010; // fClusterStart : 1
  SCRIPT_VISATTR_DIACRITIC          = $0020; // fDiacritic : 1
  SCRIPT_VISATTR_ZERO_WIDTH         = $0040; // fZeroWidth : 1

type
  TScriptState = Word;
  PScriptState = ^TScriptState;

  TScriptControl = DWORD;
  PScriptControl = ^TScriptControl;

  TScriptAnalysis = record
    Flags: Word;
    s: TScriptState;
  end;
  PScriptAnalysis = ^TScriptAnalysis;

  TScriptItem = record
    iCharPos: Integer;
    a: TScriptAnalysis;
  end;
  PScriptItem = ^TScriptItem;

  TScriptLogAttr = Byte;
  PScriptLogAttr = ^TScriptLogAttr;

  TScriptCharProp = Word;
  PScriptCharProp = ^TScriptCharProp;

  TScriptVisAttr = Word;
  PScriptVisAttr = ^TScriptVisAttr;

  TScriptGlyphProp = record
    sva: TScriptVisAttr;
    reserved: Word;
  end;
  PScriptGlyphProp = ^TScriptGlyphProp;

  TOpenTypeFeatureRecord = record
    tagFeature: Cardinal;
    lParameter: LongInt;
  end;
  POpenTypeFeatureRecord = ^TOpenTypeFeatureRecord;

  TTextRangeProperties = record
    potfRecords: POpenTypeFeatureRecord;
    cotfRecords: Integer;
  end;
  PTextRangeProperties = ^TTextRangeProperties;
  PPTextRangeProperties = ^PTextRangeProperties;

  TGOffset = record
    du: LongInt;
    dv: LongInt;
  end;
  PGOffset = ^TGOffset;

  TScriptFreeCacheProc = function(psc: PScriptCache): HRESULT; stdcall;

  TScriptItemizeOpenTypeProc = function(pwcInChars: PWideChar; cInChars: Integer;
    cMaxItems: Integer; psControl: PScriptControl; psState: PScriptState;
    pItems: PScriptItem; pScriptTags: PCardinal; pcItems: PInteger): HRESULT; stdcall;

  TScriptItemizeProc = function(pwcInChars: PWideChar; cInChars: Integer;
    cMaxItems: Integer; psControl: PScriptControl; psState: PScriptState;
    pItems: PScriptItem; pcItems: PInteger): HRESULT; stdcall;

  TScriptBreakProc = function(pwcChars: PWideChar; cChars: Integer;
    psa: PScriptAnalysis; psla: PScriptLogAttr): HRESULT; stdcall;

  TScriptShapeOpenTypeProc = function(hdc: HDC; psc: PScriptCache;
    psa: PScriptAnalysis; tagScript: Cardinal; tagLangSys: Cardinal;
    rcRangeChars: PInteger; rpRangeProperties: PPTextRangeProperties;
    cRanges: Integer; pwcChars: PWideChar; cChars: Integer; cMaxGlyphs: Integer;
    pwLogClust: PWord; pCharProps: PScriptCharProp; pwOutGlyphs: PWord;
    pOutGlyphProps: PScriptGlyphProp; pcGlyphs: PInteger): HRESULT; stdcall;

  TScriptPlaceOpenTypeProc = function(hdc: HDC; psc: PScriptCache;
    psa: PScriptAnalysis; tagScript: Cardinal; tagLangSys: Cardinal;
    rcRangeChars: PInteger; rpRangeProperties: PPTextRangeProperties;
    cRanges: Integer; pwcChars: PWideChar; pwLogClust: PWord;
    pCharProps: PScriptCharProp; cChars: Integer; pwGlyphs: PWord;
    pGlyphProps: PScriptGlyphProp; cGlyphs: Integer; piAdvance: PInteger;
    pGoffset: PGOffset; pABC: PABC): HRESULT; stdcall;

  TScriptShapeProc = function(hdc: HDC; psc: PScriptCache; pwcChars: PWideChar;
    cChars: Integer; cMaxGlyphs: Integer; psa: PScriptAnalysis;
    pwOutGlyphs: PWord; pwLogClust: PWord; psva: PScriptVisAttr;
    pcGlyphs: PInteger): HRESULT; stdcall;

  TScriptPlaceProc = function(hdc: HDC; psc: PScriptCache; pwGlyphs: PWord;
    cGlyphs: Integer; psva: PScriptVisAttr; psa: PScriptAnalysis;
    piAdvance: PInteger; pGoffset: PGOffset; pABC: PABC): HRESULT; stdcall;

var
  GUniscribeLoaded: Boolean = False;
  GUniscribeLib: HMODULE = 0;
  GScriptFreeCache: TScriptFreeCacheProc = nil;
  GScriptItemizeOpenType: TScriptItemizeOpenTypeProc = nil;
  GScriptItemize: TScriptItemizeProc = nil;
  GScriptBreak: TScriptBreakProc = nil;
  GScriptShapeOpenType: TScriptShapeOpenTypeProc = nil;
  GScriptPlaceOpenType: TScriptPlaceOpenTypeProc = nil;
  GScriptShape: TScriptShapeProc = nil;
  GScriptPlace: TScriptPlaceProc = nil;

function EnsureUniscribeLoaded: Boolean;
begin
  if (not GUniscribeLoaded) then
  begin
    GUniscribeLoaded := True;
    GUniscribeLib := LoadLibrary('usp10.dll');
    if (GUniscribeLib <> 0) then
    begin
      @GScriptFreeCache := GetProcAddress(GUniscribeLib, 'ScriptFreeCache');
      @GScriptItemizeOpenType := GetProcAddress(GUniscribeLib, 'ScriptItemizeOpenType');
      @GScriptItemize := GetProcAddress(GUniscribeLib, 'ScriptItemize');
      @GScriptBreak := GetProcAddress(GUniscribeLib, 'ScriptBreak');
      @GScriptShapeOpenType := GetProcAddress(GUniscribeLib, 'ScriptShapeOpenType');
      @GScriptPlaceOpenType := GetProcAddress(GUniscribeLib, 'ScriptPlaceOpenType');
      @GScriptShape := GetProcAddress(GUniscribeLib, 'ScriptShape');
      @GScriptPlace := GetProcAddress(GUniscribeLib, 'ScriptPlace');
    end;
  end;

  Result := (GUniscribeLib <> 0) and
    Assigned(GScriptFreeCache) and
    Assigned(GScriptBreak) and
    ((Assigned(GScriptItemizeOpenType) and
      Assigned(GScriptShapeOpenType) and
      Assigned(GScriptPlaceOpenType)) or
     (Assigned(GScriptItemize) and
      Assigned(GScriptShape) and
      Assigned(GScriptPlace)));
end;

procedure UnloadUniscribe;
begin
  GScriptFreeCache := nil;
  GScriptItemizeOpenType := nil;
  GScriptItemize := nil;
  GScriptBreak := nil;
  GScriptShapeOpenType := nil;
  GScriptPlaceOpenType := nil;
  GScriptShape := nil;
  GScriptPlace := nil;
  if (GUniscribeLib <> 0) then
  begin
    FreeLibrary(GUniscribeLib);
    GUniscribeLib := 0;
  end;
  GUniscribeLoaded := False;
end;

procedure UniscribeScriptFreeCache(psc: PScriptCache);
begin
  if (psc <> nil) and (psc^ <> nil) and (GUniscribeLib <> 0) and Assigned(GScriptFreeCache) then
    GScriptFreeCache(psc);
end;

//------------------------------------------------------------------------------

// import GetKerningPairs and GetGlyphIndicesW from gdi32 library
function GetKerningPairs(DC: HDC; Count: DWORD; P: PKerningPair): DWORD; stdcall; external gdi32 name 'GetKerningPairs';
function GetGlyphIndicesW(DC: HDC; lpstr: LPCWSTR; c: Integer; pgi: PWord; fl: DWORD): DWORD; stdcall; external gdi32 name 'GetGlyphIndicesW';

//------------------------------------------------------------------------------

function PointFXtoPointF(const Point: tagPointFX): TFloatPoint; {$IFDEF UseInlining} inline; {$ENDIF}
begin
  Result.X := Point.X.Value + Point.X.Fract * FixedToFloat;
  Result.Y := Point.Y.Value + Point.Y.Fract * FixedToFloat;
end;

//------------------------------------------------------------------------------

procedure SanitizeLogFont(var LogFont: TLogFont); {$IFDEF UseInlining} inline; {$ENDIF}
var
  i: integer;
  Clear: boolean;
begin
  // Clear junk from LOGFONT so we can produce a consistent hash from it
  Clear := False;
  for i := 0 to High(LogFont.lfFaceName) do
  begin
    if (Clear) then
      LogFont.lfFaceName[i] := #0
    else
      Clear := (LogFont.lfFaceName[i] = #0);
  end;
end;


//------------------------------------------------------------------------------
//
//      TFontItem
//
//------------------------------------------------------------------------------
type
  TCmapFormat12Group = record
    StartCharCode: Cardinal;
    EndCharCode: Cardinal;
    StartGlyphID: Cardinal;
  end;

  TFontItem = class(TInterfacedObject, IFontItem)
  strict private
    FFontData: TFontData;
    FCmap12Loaded: Boolean;
    FCmap12Groups: TArray<TCmapFormat12Group>;
    FScriptCache: TScriptCache;
    FGPOSChecked: Boolean;
    FHasGPOS: Boolean;

    procedure LoadCmapFormat12;

  private
    // IFontItem
    procedure GetFontData(var AFontData: TFontData);
    function GetNonBmpGlyphID(ACodePoint: Cardinal): Cardinal;
    function GetScriptCache: PScriptCache;
    function HasGPOSTable: Boolean;

  public
    constructor Create(AFont: HFONT; var AFontData: TFontData);
    destructor Destroy; override;
  end;

//------------------------------------------------------------------------------

constructor TFontItem.Create(AFont: HFONT; var AFontData: TFontData);
var
  Size: integer;
  Height: integer;
begin
  inherited Create;

  // It is assumed that AFontData.LogFont contains a valid LOGFONT that
  // describes the desired metadata; It should be possible to create
  // a font based on the values.
  // The desired font size is specified in AFontData.LogFont.lfHeight.
  // On exit the cached metrics is returned in AFontData. These metrics must
  // be scaled by the caller using the value returned in AScale.

  FFontData.FontDC := CreateCompatibleDC(0);
  if (FFontData.FontDC = 0) then
    RaiseLastOSError;

  (*
  ** In order to get the most precise outline FFontData from the font, we use its
  ** design size and then scale all values back to the desired size.
  *)

  (*
  ** Fetch metrics for the source font so we can get the font design size (EMSquare).
  *)
  SelectObject(FFontData.FontDC, AFont);
  if (GetOutlineTextMetrics(FFontData.FontDC, SizeOf(FFontData.OutlineTextMetric), @FFontData.OutlineTextMetric) = 0) then
    RaiseLastOSError;


  // Return the scale that must be applied to the metrics to get to the
  // font size.
  Height := AFontData.LogFont.lfHeight;
  FFontData.Scale := Abs(Height / FFontData.OutlineTextMetric.otmEMSquare);
  if (FFontData.Scale <> 0) then
    FFontData.ScaleInv := 1 / FFontData.Scale
  else
    FFontData.ScaleInv := 0;


  (*
  ** Create a new internal font at the design size
  *)
  // Change the LOGFONT font size but keep everything else
  AFontData.LogFont.lfHeight := -FFontData.OutlineTextMetric.otmEMSquare;
  AFontData.LogFont.lfWidth := 0; // Use default width for the height

  // Create the new font, in the new size
  FFontData.Font := CreateFontIndirect(AFontData.LogFont);
  if (FFontData.Font = 0) then
    RaiseLastOSError;

  (*
  ** Fetch LOGFONT for the new internal font
  *)
  Size := GetObject(FFontData.Font, SizeOf(TLogFont), @FFontData.LogFont);
  if (Size <> SizeOf(TLogFont)) then
    RaiseLastOSError;

  // Clear junk so we can produce a consistent hash
  SanitizeLogFont(FFontData.LogFont);

  (*
  ** Fetch OTM for the new internal font
  *)
  SelectObject(FFontData.FontDC, FFontData.Font);
  if (GetOutlineTextMetrics(FFontData.FontDC, SizeOf(FFontData.OutlineTextMetric), @FFontData.OutlineTextMetric) = 0) then
    RaiseLastOSError;

  // Return font data
  AFontData := FFontData;
  // Restore height
  AFontData.LogFont.lfHeight := Height;
end;

//------------------------------------------------------------------------------

destructor TFontItem.Destroy;
begin
  UniscribeScriptFreeCache(@FScriptCache);

  DeleteDC(FFontData.FontDC);
  DeleteObject(FFontData.Font);

  inherited;
end;

//------------------------------------------------------------------------------

procedure TFontItem.GetFontData(var AFontData: TFontData);
var
  Height: integer;
begin
  // Desired font size
  Height := AFontData.LogFont.lfHeight;

  AFontData := FFontData;
  // Restore height
  AFontData.LogFont.lfHeight := Height;

  // Calculate scale to get from EM size to font size
  AFontData.Scale := Abs(Height / AFontData.OutlineTextMetric.otmEMSquare);
  if (AFontData.Scale <> 0) then
    AFontData.ScaleInv := 1 / AFontData.Scale
  else
    AFontData.ScaleInv := 0;
end;

procedure TFontItem.LoadCmapFormat12;
var
  TableSize: DWORD;
  Stream: TMemoryStream;
  NumTables: Word;
  i: Integer;
  PlatformID, EncodingID: Word;
  SubtableOffset: Cardinal;
  BestOffset: Cardinal;
  FormatVal: Word;
  NumGroups: Cardinal;
begin
  FCmap12Loaded := True;
  SetLength(FCmap12Groups, 0);

  TableSize := Windows.GetFontData(FFontData.FontDC, CMAP_TABLE_TAG.AsCardinal, 0, nil, 0);
  if (TableSize = GDI_ERROR) or (TableSize < 4) then
    Exit;

  Stream := TMemoryStream.Create;
  try
    Stream.SetSize(TableSize);
    if (Windows.GetFontData(FFontData.FontDC, CMAP_TABLE_TAG.AsCardinal, 0, Stream.Memory, TableSize) = GDI_ERROR) then
      Exit;

    // cmap header: version (UInt16), numTables (UInt16)
    Stream.Position := 2;
    NumTables := BigEndian.ReadWord(Stream);
    if (4 + Cardinal(NumTables) * 8 > TableSize) then
      Exit;

    // Prefer Windows UCS-4 (platform 3, encoding 10), else Unicode full (platform 0, encoding 4)
    BestOffset := 0;
    for i := 0 to NumTables - 1 do
    begin
      Stream.Position := 4 + Int64(i) * 8;
      PlatformID := BigEndian.ReadWord(Stream);
      EncodingID := BigEndian.ReadWord(Stream);
      SubtableOffset := BigEndian.ReadCardinal(Stream);

      if ((PlatformID = 3) and (EncodingID = 10)) or ((PlatformID = 0) and (EncodingID = 4)) then
      begin
        if (SubtableOffset + 16 <= TableSize) then
        begin
          Stream.Position := SubtableOffset;
          FormatVal := BigEndian.ReadWord(Stream);
          if (FormatVal = 12) then
          begin
            BestOffset := SubtableOffset;
            if (PlatformID = 3) then
              Break;
          end;
        end;
      end;
    end;

    if (BestOffset = 0) then
      Exit;

    // Format 12 header: format (2), reserved (2), length (4), language (4), numGroups (4)
    Stream.Position := BestOffset + 12;
    NumGroups := BigEndian.ReadCardinal(Stream);
    if (BestOffset + 16 + NumGroups * 12 > TableSize) then
      Exit;

    SetLength(FCmap12Groups, NumGroups);
    for i := 0 to Integer(NumGroups) - 1 do
    begin
      FCmap12Groups[i].StartCharCode := BigEndian.ReadCardinal(Stream);
      FCmap12Groups[i].EndCharCode := BigEndian.ReadCardinal(Stream);
      FCmap12Groups[i].StartGlyphID := BigEndian.ReadCardinal(Stream);
    end;
  finally
    Stream.Free;
  end;
end;

function TFontItem.GetNonBmpGlyphID(ACodePoint: Cardinal): Cardinal;
var
  L, H, Mid: Integer;
begin
  if (not FCmap12Loaded) then
    LoadCmapFormat12;

  Result := 0;
  if (Length(FCmap12Groups) = 0) then
    Exit;

  L := 0;
  H := High(FCmap12Groups);
  while (L <= H) do
  begin
    Mid := L + (H - L) div 2;
    if (ACodePoint < FCmap12Groups[Mid].StartCharCode) then
      H := Mid - 1
    else
    if (ACodePoint > FCmap12Groups[Mid].EndCharCode) then
      L := Mid + 1
    else
    begin
      Result := FCmap12Groups[Mid].StartGlyphID + (ACodePoint - FCmap12Groups[Mid].StartCharCode);
      Exit;
    end;
  end;
end;

function TFontItem.GetScriptCache: PScriptCache;
begin
  Result := @FScriptCache;
end;

function TFontItem.HasGPOSTable: Boolean;
begin
  if (not FGPOSChecked) then
  begin
    FGPOSChecked := True;
    FHasGPOS := (Windows.GetFontData(FFontData.FontDC, GPOS_TABLE_TAG.AsCardinal, 0, nil, 0) <> GDI_ERROR);
  end;
  Result := FHasGPOS;
end;


//------------------------------------------------------------------------------
//
//      TGDIFontFace32
//
//------------------------------------------------------------------------------

constructor TGDIFontFace32.Create(AFont: HFont);
var
  Size: integer;
begin

  // Temporarily reuse FFontData.LogFont. We will overwrite the value below
  Size := GetObject(AFont, SizeOf(TLogFont), @FFontData.LogFont);
  if (Size <> SizeOf(TLogFont)) then
    RaiseLastOSError;


  // Clear junk from LOGFONT so we can produce a consistent hash from it
  SanitizeLogFont(FFontData.LogFont);

  // Get data from metadata cache or add
  FFontKey := GetFontKey;

  if (not FFontCache.TryGetValue(FFontKey, FFontItem)) then
  begin
    FFontItem := TFontItem.Create(AFont, FFontData);
    FFontCache.Add(FFontKey, FFontItem);
  end else
    FFontItem.GetFontData(FFontData);


  // Register font in glyph cache
  if (GlyphCache <> nil) then
  begin

    FGlyphCacheItem := GlyphCache.FindItem(FFontKey);

    // Add to cache if not found there
    if (FGlyphCacheItem = nil) then
      FGlyphCacheItem := GlyphCache.AddItem(FFontKey);

    // We could store these values in TFontData but they don't really
    // belong there since TFontData is the meta data cache and these
    // values relate to the glyph cache.
    FBezierToCacheScale := CacheEMSize / FFontData.OutlineTextMetric.otmEMSquare;
    FCacheToFontScale := Abs(FFontData.LogFont.lfHeight / CacheEMSize);

  end;
end;

//------------------------------------------------------------------------------

class constructor TGDIFontFace32.Create;
begin
  FFontCache := TDictionary<TFontKey, IFontItem>.Create;

{$ifndef FPC}
  FKerningComparer := TComparer<TKerningPair>.Construct(
    function(const A, B: TKerningPair): integer
    begin
      Result := (A.wFirst - B.wFirst);
      if (Result = 0) then
        Result := (A.wSecond - B.wSecond);
    end);
{$endif}

end;

class destructor TGDIFontFace32.Destroy;
begin
  FFontCache.Free;
{$ifndef FPC}
  FKerningComparer := nil;
{$endif}
end;

//------------------------------------------------------------------------------

function TGDIFontFace32.GetIsCaching: boolean;
begin
  Result := (FGlyphCacheItem <> nil);
end;

//------------------------------------------------------------------------------

class procedure TGDIFontFace32.ClearCache;
begin
  if (FFontCache <> nil) then
    FFontCache.Clear;
end;

//------------------------------------------------------------------------------

function TGDIFontFace32.GetFontKey: TFontKey;
var
  Offset: NativeUInt;
begin
  // Both the metadata and glyph caches are size agnostic so we do not
  // include the font size fields in the key.
  Offset := NativeUInt(@TLogFont(nil^).lfEscapement); // OffsetOf(TLogFont, lfEscapement)
  SetLength(Result, SizeOf(TLogFont) - Offset);

  CopyMemory(@Result[0], PByte(@FFontData.LogFont) + Offset, Length(Result));
end;

//------------------------------------------------------------------------------

procedure TGDIFontFace32.AssignGlyphMetrics(const GlyphMetrics: TGlyphMetrics; var AGlyphMetrics: TGlyphMetrics32; AScale: Single);
begin
  AGlyphMetrics.Valid := True;

  AGlyphMetrics.OffsetX := GlyphMetrics.gmptGlyphOrigin.X * AScale;
  AGlyphMetrics.OffsetY := GlyphMetrics.gmptGlyphOrigin.Y * AScale;
  AGlyphMetrics.Width := GlyphMetrics.gmBlackBoxX * AScale;
  AGlyphMetrics.Height := GlyphMetrics.gmBlackBoxY * AScale;
  AGlyphMetrics.AdvanceX := GlyphMetrics.gmCellIncX * AScale;
  AGlyphMetrics.AdvanceY := GlyphMetrics.gmCellIncY * AScale;
end;

procedure TGDIFontFace32.CopyGlyphMetrics(const ASource: TGlyphMetrics32; out ADest: TGlyphMetrics32; AScale: Single);
begin
  ADest.Valid := ASource.Valid;

  ADest.OffsetX := ASource.OffsetX * AScale;
  ADest.OffsetY := ASource.OffsetY * AScale;
  ADest.Width := ASource.Width * AScale;
  ADest.Height := ASource.Height * AScale;
  ADest.AdvanceX := ASource.AdvanceX * AScale;
  ADest.AdvanceY := ASource.AdvanceY * AScale;
end;
//------------------------------------------------------------------------------

procedure TGDIFontFace32.BeginSession;
begin
  Inc(FSessionCount);
end;

procedure TGDIFontFace32.EndSession;
begin
  Dec(FSessionCount);
end;

//------------------------------------------------------------------------------

function TGDIFontFace32.GetGlyphID(ACodePoint: Cardinal): Cardinal;
var
  WCh: WideChar;
  GlyphIdx: Word;
begin
  if (ACodePoint > $FFFF) then
  begin
    if (FFontItem <> nil) then
      Result := FFontItem.GetNonBmpGlyphID(ACodePoint)
    else
      Result := 0;
    Exit;
  end;

  WCh := WideChar(ACodePoint);
  GlyphIdx := 0;
  if (GetGlyphIndicesW(FFontData.FontDC, @WCh, 1, @GlyphIdx, GGI_MARK_NONEXISTING_GLYPHS) = GDI_ERROR) or
     (GlyphIdx = $FFFF) then
    Result := 0
  else
    Result := GlyphIdx;
end;

//------------------------------------------------------------------------------

function TGDIFontFace32.GetGlyphIDs(const ACodePoints: TCodepointString; out AGlyphs: TGlyphString): boolean;
var
  Count, i: Integer;
  HasNonBmp: Boolean;
  WChars: TArray<WideChar>;
  GlyphIndices: TArray<Word>;
begin
  Count := Length(ACodePoints);
  SetLength(AGlyphs, Count);
  if (Count = 0) then
    Exit(True);

  HasNonBmp := False;
  for i := 0 to Count - 1 do
    if (ACodePoints[i] > $FFFF) then
    begin
      HasNonBmp := True;
      Break;
    end;

  if (not HasNonBmp) then
  begin
    SetLength(WChars, Count);
    SetLength(GlyphIndices, Count);
    for i := 0 to Count - 1 do
      WChars[i] := WideChar(ACodePoints[i]);

    if (GetGlyphIndicesW(FFontData.FontDC, @WChars[0], Count, @GlyphIndices[0], GGI_MARK_NONEXISTING_GLYPHS) = GDI_ERROR) then
    begin
      FillChar(AGlyphs[0], Count * SizeOf(Cardinal), 0);
      Exit(False);
    end;

    for i := 0 to Count - 1 do
      if (GlyphIndices[i] = $FFFF) then
        AGlyphs[i] := 0
      else
        AGlyphs[i] := GlyphIndices[i];
  end else
  begin
    for i := 0 to Count - 1 do
      AGlyphs[i] := GetGlyphID(ACodePoints[i]);
  end;

  Result := True;
end;

//------------------------------------------------------------------------------

function TGDIFontFace32.GetGlyphMetrics(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32): boolean;

  function ResolveFromGlyphCache: boolean;
  var
    GlyphCacheData: IGlyphCacheData;
  begin
    Result := False;
    if (not IsCaching) then
      exit;

    GlyphCacheData := FGlyphCacheItem.FindGlyphData(AGlyph);

    if (GlyphCacheData <> nil) then
    begin
      // Cached metrics are in EM size; Scale to font size
      CopyGlyphMetrics(GlyphCacheData.GlyphMetrics, AGlyphMetrics, FFontData.Scale);
      Result := True;
    end;
  end;

var
  GlyphMetrics: TGlyphMetrics;
  GlyphMetrics32: TGlyphMetrics32;
  Res: DWORD;
begin
  Result := False;

  (*
  ** Try glyph cache first
  *)
  if (ResolveFromGlyphCache) then
    Exit(True);


  BeginSession;
  try

    (*
    ** Get metrics from Windows (AGlyph is a font Glyph ID)
    *)
    GlyphMetrics := Default(TGlyphMetrics);
    Res := Windows.GetGlyphOutline(FFontData.FontDC, AGlyph, GGO_METRICS or GGO_GLYPH_INDEX, GlyphMetrics, 0, nil, VertFlip_mat2);

    if (Res = GDI_ERROR) then
    begin
      AGlyphMetrics := Default(TGlyphMetrics32);
      exit;
    end;

    if (IsCaching) then
    begin
      // Get the metrics in EM size
      AssignGlyphMetrics(GlyphMetrics, GlyphMetrics32);

      // Add to glyph cache
      FGlyphCacheItem.AddGlyphData(AGlyph, GlyphMetrics32);

      // Scale and return metrics
      CopyGlyphMetrics(GlyphMetrics32, AGlyphMetrics, FFontData.Scale);
    end else
      // Get the metrics in font size
      AssignGlyphMetrics(GlyphMetrics, AGlyphMetrics, FFontData.Scale);

    Result := True;

  finally
    EndSession;
  end;
end;

//------------------------------------------------------------------------------

function TGDIFontFace32.GetGlyphOutline(AGlyph: Cardinal; var AGlyphMetrics: TGlyphMetrics32; APath: TCustomPath; AOffsetX, AOffsetY: Single): boolean;
var
  GlyphCacheData: IGlyphCacheData;
  FirstGlyphIndex: integer;

  function ResolveFromGlyphCache: boolean;
  var
    Path: TArrayOfArrayOfFloatPoint;
    i, j: integer;
    pp: PFloatPoint;
    P: TFloatPoint;
  begin
    Result := False;

    if (not IsCaching) then
      exit;

    GlyphCacheData := FGlyphCacheItem.FindGlyphData(AGlyph);

    if (GlyphCacheData = nil) or (not GlyphCacheData.PathValid) then
      exit;

    APath.BeginUpdate;

    Path := GlyphCacheData.Path; // Avoid going through the getter repeatedly

    // Replay cache data
    for i := 0 to High(Path) do
    begin
      if (Length(Path[i]) = 0) then
        continue;

      // We use a pointer to avoid dynamic array overhead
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

    APath.EndUpdate;

    Result := True;
  end;

  procedure CopyToGlyphCache(const GlyphMetrics: TGlyphMetrics32);
  begin
    if (not IsCaching) then
      exit;

    // If we got to here we know that:
    //   1) The glyph wasn't in the cache
    // or
    //   2) The glyph was in the cache but without path data

    if (GlyphCacheData = nil) then
      // 1) Not in cache; Create a new entry
      GlyphCacheData := FGlyphCacheItem.AddGlyphData(AGlyph, GlyphMetrics);

    // 2) Copy path data to cache as-is
    GlyphCacheData.LoadFromPath(TFlattenedPath(APath), FirstGlyphIndex, 0, 0, 1.0);
  end;

  procedure TransformPointToCache(var APoint: TFloatPoint; AScale: Single);
  begin
    APoint.X := APoint.X * FBezierToCacheScale;
    APoint.Y := APoint.Y * FBezierToCacheScale;
  end;

  procedure TransformPoint(var APoint: TFloatPoint); overload;
  begin
    APoint.X := APoint.X * FFontData.Scale + AOffsetX;
    APoint.Y := APoint.Y * FFontData.Scale + AOffsetY;
  end;

  procedure TransformPoint(var APoint: TFloatPoint; AScale: Single); overload;
  begin
    APoint.X := APoint.X * AScale + AOffsetX;
    APoint.Y := APoint.Y * AScale + AOffsetY;
  end;

  procedure TransformGlyphFromCache;
  var
    i, j: integer;
  begin
    for i := FirstGlyphIndex to High(TFlattenedPath(APath).Path) do
      for j := 0 to High(TFlattenedPath(APath).Path[i]) do
        TransformPoint(TFlattenedPath(APath).Path[i, j], FCacheToFontScale);
  end;

var
  GlyphMetrics: TGlyphMetrics;
  GlyphMetrics32: TGlyphMetrics32;
  PolygonHeaderAlloc: PTTPolygonHeader;
  PolygonHeader: PTTPolygonHeader;
  PolygonHeaderSize: DWORD;
  CurvePtr: PTTPolyCurve;
  P1, P2, P3, PNext: TFloatPoint;
  i, k: Integer;
  Size: Integer;
const
  OneHalf: Single = 0.5; // Typed constant to avoid Double/Extended
begin
  (*

     We get the glyph's outline beziers in the design size of the font (the EM size)
     and then scale the beziers down to something reasonable before we flatten them
     to polypolygons.

     The reason we get the beziers in the EM size is because:
     a) It's faster.
     b) It's the only way to disable hinting and grid fitting of the glyph shape.
        Why don't we want hinting, you ask? Well...
        1) Hinting is an obsolete technology designed for aliased output. We always
           apply anti-aliasing.
        2) It's designed for a worse rasterizer than what we're using. Our rasterizer
           calculates and applies perfect coverage.
        3) The hinting and grid fitting applied is specific to the font size and
           makes assumptions about where and how we output the glyphs. We need to
           able to rescale the beziers to any desired font size.
        See also: https://agg.sourceforge.net/antigrain.com/research/font_rasterization/index.html

     The reason we scale before flattening instead of after is because flattening at
     the full resolution would produce far more vertices than what we need at the
     supposedly final smaller font sizes. Also the slowest part of text output is
     the rasterization of the polygons so the fewer vertices the better (really!).

     Strategy:

     1) Are we caching and does the cache contain the glyph polypolygon?

     2) Yes; Replay the polypolygon to the output path while scaling the vertices
        from the cache font size to the font size and offsetting to the specified
        offset.
        Done.

     3) No; Get the glyph metrics from Windows.

     4) Calculate the scale we need to apply to the retrieved bezier data; If we
        are caching then the destination size is the cache font size (MaxEMSize).
        Otherwise it's the font size.

     5) Get the glyph bezier data from Windows and convert the control points to
        path bezier curves. For each control point we apply the scale and, in the
        the case we aren't caching, the destination offset.

     6) Once all control points has been processed the path now contains the
        flattened bezier curves.

     7) If we aren't caching then we are done.

     8) If we are caching then we copy the vertices produces by flattening from
        the path to the cache as-is. We then scale and offset the vertices in
        the path from the cache font size to the font size.
        Done.

  *)

  BeginSession;
  try

    if (APath = nil) then
    begin
      Result := GetGlyphMetrics(AGlyph, AGlyphMetrics);
      exit;
    end;


    (*
    ** Try to resolve from glyph cache
    *)
    if (ResolveFromGlyphCache) then
      Exit(True);


    (*
    ** Get bezier data (and the glyph metrics) from Windows (AGlyph is a font Glyph ID)
    *)
    PolygonHeaderSize := Windows.GetGlyphOutline(FFontData.FontDC, AGlyph, GGO_NATIVE or GGO_UNHINTED or GGO_GLYPH_INDEX, GlyphMetrics, 0, nil, VertFlip_mat2);

    Result := (PolygonHeaderSize <> GDI_ERROR) and (PolygonHeaderSize <> 0);
    if (not Result) then
      exit;

    GetMem(PolygonHeaderAlloc, PolygonHeaderSize);
    try

      PolygonHeader := PolygonHeaderAlloc;
      PolygonHeaderSize := Windows.GetGlyphOutline(FFontData.FontDC, AGlyph, GGO_NATIVE or GGO_UNHINTED or GGO_GLYPH_INDEX, GlyphMetrics, PolygonHeaderSize, PolygonHeader, VertFlip_mat2);

      if (PolygonHeaderSize = GDI_ERROR) or (PolygonHeader.dwType <> TT_POLYGON_TYPE) then
        exit;

      // Get the metrics in EM size
      AssignGlyphMetrics(GlyphMetrics, GlyphMetrics32);

      // Batch each glyph to ensure that the polypolygons of the glyph are rendered
      // as one and not as individual independent polygons.
      // We're doing this here for completeness but since the path will also be
      // batched at an outer level it isn't really necessary here.
      APath.BeginUpdate;

      FirstGlyphIndex := High(TFlattenedPath(APath).Path) + 1;

      while (PolygonHeaderSize > 0) do
      begin
        Size := PolygonHeader.cb - SizeOf(TTTPolygonHeader);
        PByte(CurvePtr) := PByte(PolygonHeader) + SizeOf(TTTPolygonHeader);

        // First point is part of header
        P1 := PointFXtoPointF(PolygonHeader.pfxStart);
        if (not IsCaching) then
          TransformPoint(P1)
        else
          TransformPointToCache(P1, FBezierToCacheScale);
        APath.MoveTo(P1);

        while (Size > 0) do
        begin
          case CurvePtr.wType of
            TT_PRIM_LINE:
              for i := 0 to CurvePtr.cpfx-1 do
              begin
                P1 := PointFXtoPointF(CurvePtr.apfx[i]);
                if (not IsCaching) then
                  TransformPoint(P1)
                else
                  TransformPointToCache(P1, FBezierToCacheScale);
                APath.LineTo(P1);
              end;

            TT_PRIM_QSPLINE:
              if (CurvePtr.cpfx > 1) then
              begin
                PNext := PointFXtoPointF(CurvePtr.apfx[0]);
                if (not IsCaching) then
                  TransformPoint(PNext)
                else
                  TransformPointToCache(PNext, FBezierToCacheScale);

                for i := 0 to CurvePtr.cpfx-2 do
                begin
                  P1 := PNext;

                  P2 := PointFXtoPointF(CurvePtr.apfx[i+1]);
                  if (not IsCaching) then
                    TransformPoint(P2)
                  else
                    TransformPointToCache(P2, FBezierToCacheScale);

                  PNext := P2;

                  if (i < CurvePtr.cpfx-2) then
                  begin
                    P2.x := (P1.x + P2.x) * OneHalf;
                    P2.y := (P1.y + P2.y) * OneHalf;
                  end;

                  APath.ConicTo(P1, P2);
                end;
              end;

            TT_PRIM_CSPLINE:
              if (CurvePtr.cpfx > 2) then
              begin
                PNext := PointFXtoPointF(CurvePtr.apfx[0]);
                if (not IsCaching) then
                  TransformPoint(PNext)
                else
                  TransformPointToCache(PNext, FBezierToCacheScale);

                i := 0;
                while (i < CurvePtr.cpfx-2) do
                begin
                  P1 := PNext;

                  P2 := PointFXtoPointF(CurvePtr.apfx[i+1]);
                  if (not IsCaching) then
                    TransformPoint(P2)
                  else
                    TransformPointToCache(P2, FBezierToCacheScale);

                  P3 := PointFXtoPointF(CurvePtr.apfx[i+2]);
                  if (not IsCaching) then
                    TransformPoint(P3)
                  else
                    TransformPointToCache(P3, FBezierToCacheScale);

                  PNext := P3;

                  APath.CurveTo(P1, P2, P3);

                  Inc(i, 2);
                end;
              end;
          end;

          k := (CurvePtr.cpfx-1) * SizeOf(TPointFX) + SizeOf(TTPolyCurve);
          Dec(Size, k);

          Inc(PByte(CurvePtr), k);
        end;

        APath.EndPath(True);

        Dec(PolygonHeaderSize, PolygonHeader.cb);
        Inc(PByte(PolygonHeader), PolygonHeader.cb);
      end;

      APath.EndUpdate;

    finally
      FreeMem(PolygonHeaderAlloc);
    end;


    (*
    ** Update glyph cache
    *)
    if (IsCaching) then
    begin
      // The vertices we just produced are in cache font size; Copy them directly to the cache.
      CopyToGlyphCache(GlyphMetrics32);

      // Scale and offset the vertices in-place so they can be used by the caller.
      TransformGlyphFromCache;
    end;

    // Scale and return metrics
    CopyGlyphMetrics(GlyphMetrics32, AGlyphMetrics, FFontData.Scale);

  finally
    EndSession;
  end;

  Result := True;
end;

//------------------------------------------------------------------------------

{$ifdef FPC}

function CompareKerningPair(A, B: PKerningPair): integer;
begin
  Result := (A.wFirst - B.wFirst);
  if (Result = 0) then
    Result := (A.wSecond - B.wSecond);
end;

// Adapted from classes.pas
procedure SortKerningPairs(List: TGDIFontFace32.TKerningPairs);

  procedure QuickSortKerningPairs(L, R: integer);
  var
    I, J: integer;
    T: TKerningPair;
    P: PKerningPair;
  begin
    if L < R then
    begin
      repeat
        if (R - L) = 1 then
        begin
          if CompareKerningPair(@List[L], @List[R]) > 0 then
          begin
            T := List[L];
            List[L] := List[R];
            List[R] := T;
          end;
          break;
        end;
        I := L;
        J := R;
        P := @List[(L + R) shr 1];
        repeat
          while CompareKerningPair(@List[I], P) < 0 do
            Inc(I);
          while CompareKerningPair(@List[J], P) > 0 do
            Dec(J);
          if I <= J then
          begin
            if I <> J then
            begin
              T := List[I];
              List[I] := List[J];
              List[J] := T;
            end;
            Inc(I);
            Dec(J);
          end;
        until I > J;
        if (J - L) > (R - I) then
        begin
          if I < R then
            QuickSortKerningPairs(I, R);
          R := J;
        end
        else
        begin
          if L < J then
            QuickSortKerningPairs(L, J);
          L := I;
        end;
      until L >= R;
    end;
  end;

begin
  if Length(List) > 1 then
    QuickSortKerningPairs(0, High(List));
end;

function BinarySearchKerningPairs(List: TGDIFontFace32.TKerningPairs; const Item: TKerningPair; out FoundIndex: integer): boolean;
var
  L, H, mid: integer;
  cmp: integer;
begin
  if Length(List) = 0 then
  begin
    FoundIndex := 0;
    Exit(False);
  end;

  Result := False;
  L := 0;
  H := High(List);
  while L <= H do
  begin
    mid := L + (H - L) div 2;
    cmp := CompareKerningPair(@List[mid], @Item);
    if cmp < 0 then
      L := mid + 1
    else
    begin
      H := mid - 1;
      if cmp = 0 then
        Result := True;
    end;
  end;
  FoundIndex := L;
end;

{$endif}


function TGDIFontFace32.GetKerning(AFirstGlyph, ASecondGlyph: Cardinal): Single;
var
  Count: integer;
  KerningPair: TKerningPair;
  KerningIndex: integer;
begin
  Result := 0;

  if (AFirstGlyph > High(Word)) or (ASecondGlyph > High(Word)) then
    exit;

  if (not FHasKerning) then
  begin
    FHasKerning := True;

    Count := GetKerningPairs(FFontData.FontDC, 0, nil);

    if (Count > 0) then
    begin

      SetLength(FKerningPairs, Count);

      Count := GetKerningPairs(FFontData.FontDC, Count, @FKerningPairs[0]);

      // Second call might return a different number. This is undocumented :-/
      SetLength(FKerningPairs, Count);

      if (Count = 0) then
        RaiseLastOSError;

{$ifndef FPC}

      // The array returned by GetKerningPairs appears to be sorted on First but not
      // on Second so we have to sort it ourselves.
      TArray.Sort<TKerningPair>(FKerningPairs, FKerningComparer);

{$else}

      SortKerningPairs(FKerningPairs);

{$endif}

    end;
  end;

  if (Length(FKerningPairs) = 0) then
    exit;

  KerningPair.wFirst := AFirstGlyph;
  KerningPair.wSecond := ASecondGlyph;

{$ifndef FPC}
  if TArray.BinarySearch<TKerningPair>(FKerningPairs, KerningPair, KerningIndex, FKerningComparer) then
{$else}
  if BinarySearchKerningPairs(FKerningPairs, KerningPair, KerningIndex) then
{$endif}
    Result := FKerningPairs[KerningIndex].iKernAmount * FFontData.Scale;
end;

//------------------------------------------------------------------------------

function TGDIFontFace32.GetFontDC: HDC;
begin
  Result := FFontData.FontDC;
end;

function TGDIFontFace32.GetFontScale: Double;
begin
  Result := FFontData.Scale;
end;

function TGDIFontFace32.GetScriptCache: PScriptCache;
begin
  if (FFontItem <> nil) then
    Result := FFontItem.GetScriptCache
  else
    Result := nil;
end;

function TGDIFontFace32.HasGPOSTable: Boolean;
begin
  if (FFontItem <> nil) then
    Result := FFontItem.HasGPOSTable
  else
    Result := False;
end;

//------------------------------------------------------------------------------

function TGDIFontFace32.GetFontFaceMetrics(const ATextLayout: TTextLayout; var AFontFaceMetrics: TFontFaceMetrics32): boolean;
var
  GlyphID: Cardinal;
  GlyphMetrics: TGlyphMetrics32;
begin
  GlyphMetrics := Default(TGlyphMetrics32);
  BeginSession;
  try

    GlyphID := GetGlyphID(Graphics32Unicode.cpEmSpace);
    if (GlyphID = 0) or (not GetGlyphMetrics(GlyphID, GlyphMetrics)) then
    begin
      // Fall back to regular space
      GlyphID := GetGlyphID(32);
      if (GlyphID <> 0) then
        GetGlyphMetrics(GlyphID, GlyphMetrics);
    end;

  finally
    EndSession;
  end;

  AFontFaceMetrics.Valid := True;

  // Typographic metric come from the OpenType "OS/2" table
  if (ATextLayout.VerticalMetrics = vmTypographic) then
  begin
    AFontFaceMetrics.Ascent := FFontData.OutlineTextMetric.otmAscent * FFontData.Scale;
    AFontFaceMetrics.Descent := FFontData.OutlineTextMetric.otmDescent * FFontData.Scale;
    // otmLineGap is declared as an unsigned integer in the Win32 API but the field value
    // comes from the signed sTypoLineGap field in the OpenType OS/2 table so negative
    // values are technically permitted.
    // Negative values has been observed in the following fonts: "Viner Hand ITC",
    // "Tempus Sans ITC", "Lucida Handwriting".
    if (integer(FFontData.OutlineTextMetric.otmLineGap) >= 0) then
      AFontFaceMetrics.LineGap := FFontData.OutlineTextMetric.otmLineGap * FFontData.Scale
    else
      AFontFaceMetrics.LineGap := integer(FFontData.OutlineTextMetric.otmLineGap) * FFontData.Scale;
  end else
  // Windows metric come from the OpenType "hhea" or "OS/2" table
  begin
    AFontFaceMetrics.Ascent := FFontData.OutlineTextMetric.otmTextMetrics.tmAscent * FFontData.Scale;
    AFontFaceMetrics.Descent := -FFontData.OutlineTextMetric.otmTextMetrics.tmDescent * FFontData.Scale; // Descent is negative; See: OutlineTextMetric.otmDescent
    AFontFaceMetrics.LineGap := FFontData.OutlineTextMetric.otmTextMetrics.tmExternalLeading * FFontData.Scale;
  end;
  AFontFaceMetrics.EMSize := FFontData.OutlineTextMetric.otmEMSquare;

  if (GlyphMetrics.Valid) then
    AFontFaceMetrics.EMSpaceWidth := GlyphMetrics.AdvanceX
  else
    AFontFaceMetrics.EMSpaceWidth := FFontData.OutlineTextMetric.otmTextMetrics.tmAveCharWidth * FFontData.Scale; // Better than nothing :-/

  AFontFaceMetrics.UnderlinePosition := FFontData.OutlineTextMetric.otmsUnderscorePosition * FFontData.Scale;
  AFontFaceMetrics.UnderlineThickness := FFontData.OutlineTextMetric.otmsUnderscoreSize * FFontData.Scale;
  AFontFaceMetrics.StrikeoutPosition := FFontData.OutlineTextMetric.otmsStrikeoutPosition * FFontData.Scale;
  AFontFaceMetrics.StrikeoutThickness := FFontData.OutlineTextMetric.otmsStrikeoutSize * FFontData.Scale;

  Result := True;
end;


//------------------------------------------------------------------------------
//
//      TUniscribeTextShaper32
//
//------------------------------------------------------------------------------

function TUniscribeTextShaper32.ShapeText(const AFontFace: IFontFace32;
  const AText: UnicodeString; AStartIndex, ALength: Integer;
  const ATextLayout: TTextLayout; out ARun: TShapedGlyphRun32): boolean;
var
  GDIAccess: IGDIFontFaceAccess;
  NominalShaper: ITextShaper32;
  FontDC: HDC;
  Scale: Single;
  ScriptCache: PScriptCache;
  HasGPOS: Boolean;
  PText: PWideChar;
  Features: TArray<TOpenTypeFeatureRecord>;
  EffectiveKerning: Boolean;
  i, j: Integer;
  Found: Boolean;
  Control: TScriptControl;
  State: TScriptState;
  MaxItems, ItemCount: Integer;
  Items: TArray<TScriptItem>;
  ScriptTags: TArray<Cardinal>;
  HasOpenType: Boolean;
  hr: HRESULT;
  ItemIdx: Integer;
  RunStart, RunLen: Integer;
  RunChars: PWideChar;
  ItemAnalysis: TScriptAnalysis;
  LogAttr: TArray<TScriptLogAttr>;
  LogClust: TArray<Word>;
  CharProps: TArray<TScriptCharProp>;
  Glyphs: TArray<Word>;
  GlyphProps: TArray<TScriptGlyphProp>;
  VisAttr: TArray<TScriptVisAttr>;
  Advances: TArray<Integer>;
  Offsets: TArray<TGOffset>;
  RunABC: TABC;
  MaxGlyphs, GlyphCount: Integer;
  RangeChars: Integer;
  RangeProps: TTextRangeProperties;
  RangePropPtr: PTextRangeProperties;
  UsedOpenType: Boolean;
  OutGlyphs: TShapedGlyphs32;
  OutGlyphCount: Integer;
  OutClusters: TTextClusters32;
  OutClusterCount: Integer;
  IsRTL: Boolean;
  c, cEnd, g: Integer;
  GlyphStart, GlyphEnd, PrevGlyphEnd: Integer;
  WCh: Word;
  IsSpace, UnsafeToBreak, NeedBreakpoints: Boolean;
  BreakCat: TTextBreakCategory;
  ClusterFirstGlyph: Integer;
  ClusterAdvanceX: Single;
  FirstCode, SecondCode: Cardinal;
  Kern: Single;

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

  procedure EmitCluster(ACharStart, ACharEnd, AGlyphStart, AGlyphEnd: Integer);
  var
    k: Integer;
    Flags: TShapedGlyphFlags;
  begin
    if (AGlyphStart < 0) then
      AGlyphStart := 0;
    if (AGlyphEnd > GlyphCount) then
      AGlyphEnd := GlyphCount;
    if (AGlyphEnd < AGlyphStart) then
      AGlyphEnd := AGlyphStart;

    WCh := Ord(RunChars[ACharStart]);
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
        IsSpace := ((LogAttr[ACharStart] and SCRIPT_LOGATTR_WHITESPACE) <> 0);
        if (IsSpace) or ((LogAttr[ACharStart] and SCRIPT_LOGATTR_SOFTBREAK) <> 0) then
          BreakCat := TextBreakBreakable
        else
          BreakCat := TextBreakNoBreak;
      end;
    end;

    UnsafeToBreak := ((CharProps[ACharStart] and SCRIPT_CHARPROP_CAN_GLYPH_ALONE) = 0);

    ClusterFirstGlyph := OutGlyphCount;
    ClusterAdvanceX := 0.0;
    EnsureGlyphCapacity(OutGlyphCount + (AGlyphEnd - AGlyphStart));

    for k := AGlyphStart to AGlyphEnd - 1 do
    begin
      Flags := [];
      if (k = AGlyphStart) then
        Include(Flags, sgfClusterStart);
      if (UnsafeToBreak) then
        Include(Flags, sgfUnsafeToBreak);
      if (IsSpace) then
        Include(Flags, sgfWhitespace);
      if ((GlyphProps[k].sva and SCRIPT_VISATTR_ZERO_WIDTH) <> 0) then
        Include(Flags, sgfZeroWidth);

      OutGlyphs[OutGlyphCount].GlyphID := Glyphs[k];
      OutGlyphs[OutGlyphCount].Cluster := RunStart + ACharStart;
      OutGlyphs[OutGlyphCount].AdvanceX := Advances[k] * Scale;
      OutGlyphs[OutGlyphCount].AdvanceY := 0.0;
      OutGlyphs[OutGlyphCount].AdvanceOffset := Offsets[k].du * Scale;
      OutGlyphs[OutGlyphCount].AscenderOffset := Offsets[k].dv * Scale;
      OutGlyphs[OutGlyphCount].Flags := Flags;

      ClusterAdvanceX := ClusterAdvanceX + OutGlyphs[OutGlyphCount].AdvanceX;
      Inc(OutGlyphCount);
    end;

    EnsureClusterCapacity(OutClusterCount + 1);
    OutClusters[OutClusterCount].TextIndex := RunStart + ACharStart;
    OutClusters[OutClusterCount].TextLength := ACharEnd - ACharStart;
    OutClusters[OutClusterCount].GlyphIndex := ClusterFirstGlyph;
    OutClusters[OutClusterCount].GlyphCount := AGlyphEnd - AGlyphStart;
    OutClusters[OutClusterCount].BreakCategory := BreakCat;
    OutClusters[OutClusterCount].IsWhitespace := IsSpace;
    OutClusters[OutClusterCount].UnsafeToBreak := UnsafeToBreak;
    OutClusters[OutClusterCount].AdvanceX := ClusterAdvanceX;
    Inc(OutClusterCount);
  end;

begin
  ARun := Default(TShapedGlyphRun32);
  ARun.FontFace := AFontFace;
  ARun.IsRightToLeft := False;

  if (AFontFace = nil) or (ALength <= 0) or (AStartIndex < 1) or (AStartIndex > Length(AText)) then
    Exit(True);

  if (AStartIndex + ALength - 1 > Length(AText)) then
    ALength := Length(AText) - AStartIndex + 1;

  if (not EnsureUniscribeLoaded) or (not Supports(AFontFace, IGDIFontFaceAccess, GDIAccess)) then
  begin
    NominalShaper := TNominalTextShaper32.Create;
    Result := NominalShaper.ShapeText(AFontFace, AText, AStartIndex, ALength, ATextLayout, ARun);
    Exit;
  end;

  // Build effective OpenType feature list starting with deterministic defaults
  // matching DirectWrite / OpenType spec:
  // - 'kern' explicitly set from ATextLayout.Kerning (Uniscribe enables it by default)
  // - 'liga', 'clig', 'calt' enabled by default (Uniscribe does not enable 'liga'
  //   automatically for Latin, unlike DirectWrite)
  // Any matching tag in ATextLayout.Features overrides these defaults.
  SetLength(Features, 4);
  Features[0].tagFeature := OT_TAG_KERN.AsCardinal;
  Features[0].lParameter := Ord(ATextLayout.Kerning);
  Features[1].tagFeature := OT_TAG_LIGA.AsCardinal;
  Features[1].lParameter := 1;
  Features[2].tagFeature := OT_TAG_CLIG.AsCardinal;
  Features[2].lParameter := 1;
  Features[3].tagFeature := OT_TAG_CALT.AsCardinal;
  Features[3].lParameter := 1;
  EffectiveKerning := ATextLayout.Kerning;

  for i := 0 to High(ATextLayout.Features) do
  begin
    Found := False;
    // TODO : Keep ordered so we can binary search instead - or use TPascalTypeFeatures
    for j := 0 to High(Features) do
    begin
      if (Features[j].tagFeature = ATextLayout.Features[i].Tag.AsCardinal) then
      begin
        Features[j].lParameter := LongInt(ATextLayout.Features[i].Value);
        Found := True;
        Break;
      end;
    end;
    if (not Found) then
    begin
      j := Length(Features);
      SetLength(Features, j + 1);
      Features[j].tagFeature := ATextLayout.Features[i].Tag.AsCardinal;
      Features[j].lParameter := LongInt(ATextLayout.Features[i].Value);
    end;
    if (ATextLayout.Features[i].Tag = OT_TAG_KERN) then
      EffectiveKerning := (ATextLayout.Features[i].Value <> 0);
  end;

  PText := @AText[AStartIndex];
  Control := 0;
  State := 0;
  MaxItems := Max(16, ALength + 2);
  ItemCount := 0;
  HasOpenType := Assigned(GScriptItemizeOpenType) and Assigned(GScriptShapeOpenType) and Assigned(GScriptPlaceOpenType);

  if (HasOpenType) then
  begin
    repeat
      SetLength(Items, MaxItems);
      SetLength(ScriptTags, MaxItems);
      hr := GScriptItemizeOpenType(PText, ALength, MaxItems - 1, @Control, @State, @Items[0], @ScriptTags[0], @ItemCount);
      if (hr = E_OUTOFMEMORY) then
        MaxItems := MaxItems * 2;
    until (hr <> E_OUTOFMEMORY);

    if (Failed(hr)) then
      HasOpenType := False;
  end;

  if (not HasOpenType) then
  begin
    if (not Assigned(GScriptItemize)) then
    begin
      NominalShaper := TNominalTextShaper32.Create;
      Result := NominalShaper.ShapeText(AFontFace, AText, AStartIndex, ALength, ATextLayout, ARun);
      Exit;
    end;

    repeat
      SetLength(Items, MaxItems);
      hr := GScriptItemize(PText, ALength, MaxItems - 1, @Control, @State, @Items[0], @ItemCount);
      if (hr = E_OUTOFMEMORY) then
        MaxItems := MaxItems * 2;
    until (hr <> E_OUTOFMEMORY);

    if (Failed(hr)) then
    begin
      NominalShaper := TNominalTextShaper32.Create;
      Result := NominalShaper.ShapeText(AFontFace, AText, AStartIndex, ALength, ATextLayout, ARun);
      Exit;
    end;

    SetLength(ScriptTags, ItemCount);
    if (ItemCount > 0) then
      FillChar(ScriptTags[0], ItemCount * SizeOf(Cardinal), 0);
  end;

  FontDC := GDIAccess.GetFontDC;
  Scale := GDIAccess.GetFontScale;
  ScriptCache := GDIAccess.GetScriptCache;
  HasGPOS := GDIAccess.HasGPOSTable;

  SetLength(OutGlyphs, ALength);
  SetLength(OutClusters, ALength);
  OutGlyphCount := 0;
  OutClusterCount := 0;

  AFontFace.BeginSession;
  NeedBreakpoints := not ATextLayout.SingleLine;
  try
    for ItemIdx := 0 to ItemCount - 1 do
    begin
      RunStart := Items[ItemIdx].iCharPos;
      RunLen := Items[ItemIdx + 1].iCharPos - RunStart;
      if (RunLen <= 0) then
        Continue;

      RunChars := PText + RunStart;
      ItemAnalysis := Items[ItemIdx].a;

      if NeedBreakpoints then
      begin
        SetLength(LogAttr, RunLen);
        FillChar(LogAttr[0], RunLen * SizeOf(TScriptLogAttr), 0);
        GScriptBreak(RunChars, RunLen, @ItemAnalysis, @LogAttr[0]);
      end;

      SetLength(LogClust, RunLen);
      SetLength(CharProps, RunLen);
      MaxGlyphs := Max(32, (RunLen * 3) div 2 + 16);
      GlyphCount := 0;
      UsedOpenType := False;
      hr := E_FAIL;

      if (HasOpenType) then
      begin
        RangeChars := RunLen;
        RangeProps.potfRecords := @Features[0];
        RangeProps.cotfRecords := Length(Features);
        RangePropPtr := @RangeProps;

        repeat
          SetLength(Glyphs, MaxGlyphs);
          SetLength(GlyphProps, MaxGlyphs);
          hr := GScriptShapeOpenType(
            FontDC, ScriptCache, @ItemAnalysis,
            ScriptTags[ItemIdx], 0,
            @RangeChars, @RangePropPtr, 1,
            RunChars, RunLen, MaxGlyphs,
            @LogClust[0], @CharProps[0],
            @Glyphs[0], @GlyphProps[0], @GlyphCount);
          if (hr = E_OUTOFMEMORY) then
            MaxGlyphs := MaxGlyphs * 2;
        until (hr <> E_OUTOFMEMORY);

        if (Succeeded(hr)) and (GlyphCount > 0) then
        begin
          SetLength(Advances, GlyphCount);
          SetLength(Offsets, GlyphCount);
          hr := GScriptPlaceOpenType(
            FontDC, ScriptCache, @ItemAnalysis,
            ScriptTags[ItemIdx], 0,
            @RangeChars, @RangePropPtr, 1,
            RunChars, @LogClust[0], @CharProps[0], RunLen,
            @Glyphs[0], @GlyphProps[0], GlyphCount,
            @Advances[0], @Offsets[0], @RunABC);
          UsedOpenType := Succeeded(hr);
        end else
        if (Succeeded(hr)) then
          UsedOpenType := True;
      end;

      if (not UsedOpenType) then
      begin
        if (not Assigned(GScriptShape)) or (not Assigned(GScriptPlace)) then
        begin
          NominalShaper := TNominalTextShaper32.Create;
          Result := NominalShaper.ShapeText(AFontFace, AText, AStartIndex, ALength, ATextLayout, ARun);
          Exit;
        end;

        // If the font does not support the itemized script, fall back to SCRIPT_UNDEFINED
        if (hr = USP_E_SCRIPT_NOT_IN_FONT) then
          ItemAnalysis.Flags := ItemAnalysis.Flags and (not SCRIPT_ANALYSIS_SCRIPT_MASK);

        repeat
          SetLength(Glyphs, MaxGlyphs);
          SetLength(VisAttr, MaxGlyphs);
          hr := GScriptShape(FontDC, ScriptCache, RunChars, RunLen, MaxGlyphs,
            @ItemAnalysis, @Glyphs[0], @LogClust[0], @VisAttr[0], @GlyphCount);
          if (hr = USP_E_SCRIPT_NOT_IN_FONT) and ((ItemAnalysis.Flags and SCRIPT_ANALYSIS_SCRIPT_MASK) <> SCRIPT_UNDEFINED) then
          begin
            ItemAnalysis.Flags := ItemAnalysis.Flags and (not SCRIPT_ANALYSIS_SCRIPT_MASK);
            hr := E_OUTOFMEMORY; // Retry once with SCRIPT_UNDEFINED
          end else
          if (hr = E_OUTOFMEMORY) then
            MaxGlyphs := MaxGlyphs * 2;
        until (hr <> E_OUTOFMEMORY);

        if (Failed(hr)) then
        begin
          NominalShaper := TNominalTextShaper32.Create;
          Result := NominalShaper.ShapeText(AFontFace, AText, AStartIndex, ALength, ATextLayout, ARun);
          Exit;
        end;

        if (GlyphCount > 0) then
        begin
          SetLength(Advances, GlyphCount);
          SetLength(Offsets, GlyphCount);
          hr := GScriptPlace(FontDC, ScriptCache, @Glyphs[0], GlyphCount, @VisAttr[0],
            @ItemAnalysis, @Advances[0], @Offsets[0], @RunABC);
          if (Failed(hr)) then
          begin
            NominalShaper := TNominalTextShaper32.Create;
            Result := NominalShaper.ShapeText(AFontFace, AText, AStartIndex, ALength, ATextLayout, ARun);
            Exit;
          end;

          SetLength(GlyphProps, GlyphCount);
          for g := 0 to GlyphCount - 1 do
          begin
            GlyphProps[g].sva := VisAttr[g];
            GlyphProps[g].reserved := 0;
          end;
        end;

        for c := 0 to RunLen - 1 do
          CharProps[c] := SCRIPT_CHARPROP_CAN_GLYPH_ALONE;
      end;

      IsRTL := ((ItemAnalysis.Flags and SCRIPT_ANALYSIS_RTL) <> 0);

      if (not IsRTL) then
      begin
        c := 0;
        while (c < RunLen) do
        begin
          GlyphStart := LogClust[c];
          cEnd := c + 1;
          while (cEnd < RunLen) and (LogClust[cEnd] = GlyphStart) do
            Inc(cEnd);

          if (cEnd < RunLen) then
            GlyphEnd := LogClust[cEnd]
          else
            GlyphEnd := GlyphCount;

          EmitCluster(c, cEnd, GlyphStart, GlyphEnd);
          c := cEnd;
        end;
      end else
      begin
        // Defensive handling for RTL script items (visual glyph order runs right-to-left)
        c := 0;
        PrevGlyphEnd := GlyphCount;
        while (c < RunLen) do
        begin
          GlyphStart := LogClust[c];
          cEnd := c + 1;
          while (cEnd < RunLen) and (LogClust[cEnd] = GlyphStart) do
            Inc(cEnd);

          GlyphEnd := PrevGlyphEnd;
          EmitCluster(c, cEnd, GlyphStart, GlyphEnd);
          PrevGlyphEnd := GlyphStart;
          c := cEnd;
        end;
      end;
    end;

    // Legacy TrueType 'kern' table fallback when the font lacks an OpenType GPOS table
    // and kerning is effectively enabled.
    if (not HasGPOS) and EffectiveKerning and (OutClusterCount >= 2) then
    begin
      for i := 0 to OutClusterCount - 2 do
      begin
        if (OutClusters[i].TextLength = 1) and (OutClusters[i + 1].TextLength = 1) and
           (OutClusters[i].GlyphCount >= 1) then
        begin
          FirstCode := Ord(AText[AStartIndex + OutClusters[i].TextIndex]);
          SecondCode := Ord(AText[AStartIndex + OutClusters[i + 1].TextIndex]);
          Kern := AFontFace.GetKerning(FirstCode, SecondCode);
          if (Kern <> 0.0) then
          begin
            g := OutClusters[i].GlyphIndex + OutClusters[i].GlyphCount - 1;
            OutGlyphs[g].AdvanceX := OutGlyphs[g].AdvanceX + Kern;
            OutClusters[i].AdvanceX := OutClusters[i].AdvanceX + Kern;
          end;
        end;
      end;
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

initialization

finalization
  // Free cached SCRIPT_CACHE handles before unloading usp10.dll
  TGDIFontFace32.ClearCache;
  UnloadUniscribe;

end.
