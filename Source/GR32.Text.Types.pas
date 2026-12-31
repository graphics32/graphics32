unit GR32.Text.Types;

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
 * The Original Code is Text Layout Engine for Graphics32
 *
 * The Initial Developer of the Original Code is Anders Melander
 *
 * Portions created by the Initial Developer are Copyright (C) 2024
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}
{$ifdef FPC}
  // Required to allow TOpenTypeFeatures.Add operator overloads with dynamic array TTableNames
  {$modeswitch arrayoperators-}
{$endif}

uses
  GR32;

//------------------------------------------------------------------------------
//
//      TGlyphMetrics32
//
//------------------------------------------------------------------------------
// Glyph metrics - of a single glyph
//------------------------------------------------------------------------------
//
//
//                 |<------ Width ---->|       |<----- Width ---->|
//                 .                   .       .                  .
//                 .                   .       .                  .
//                 .  ffffffffffffffff .       .                  .
//                 . f::::::::::::::::f        .                  .
//                  f::::::::::::::::::f       .                  .
//                  f::::::fffffff:::::f       .                  .
//                  f:::::f       ffffff       .  ggggggggg   ggggg.....-
//                  f:::::f            .       . g:::::::::ggg::::g     ^
//                 f:::::::ffffff      .        g:::::::::::::::::g     |
//                 f::::::::::::f      .       g::::::ggggg::::::gg     |
//                 f::::::::::::f      .       g:::::g     g:::::g      |
//                 f:::::::ffffff      .       g:::::g     g:::::g      |
//                  f:::::f            .       g:::::g     g:::::g      |
//                  f:::::f            .       g::::::g    g:::::g      |
//                 f:::::::f           .       g:::::::ggggg:::::g      |
//                 f:::::::f           .        g::::::::::::::::g    Height
//                 f:::::::f           .         gg::::::::::::::g      |
//    Origin-->*   fffffffff           .   *       gggggggg::::::g      |
//             .   .                   .   .               g:::::g      |
//             .   .                   .   .   gggggg      g:::::g      |
//             |<->|                   |<->|   g:::::gg   gg:::::g      |
//             . |                       | .    g::::::ggg:::::::g      |
//             . OffsetX/LSB           RSB .     gg:::::::::::::g       |
//             .                           .       ggg::::::ggg         v
//             |<------- AdvanceX -------->|          gggggg ...........-
//
//
//
//
//
//------------------------------------------------------------------------------
type
  TGlyphMetrics32 = record
  private
    function GetLeftSideBearing: Single; {$ifdef UseInlining}inline;{$endif}
    function GetRightSideBearing: Single; {$ifdef UseInlining}inline;{$endif}

  public
    Valid: boolean;
    OffsetX: Single;            // X-offset from origin to visible start of glyph
    OffsetY: Single;            // Y-offset from origin to visible start of glyph
    Width: Single;              // Visible width of glyph
    Height: Single;             // Visible height of glyph
    AdvanceX: Single;           // X-offset from origin to origin of next glyph
    AdvanceY: Single;           // Y-offset from origin to origin of next glyph

  public

    // Left Side Bearing: Distance from origin to visible start of glyph. Same as OffsetX
    property LeftSideBearing: Single read GetLeftSideBearing;

    // Right Side Bearing: Distance from visible end of glyph to origin+AdvanceX
    property RightSideBearing: Single read GetRightSideBearing;

  end;

  TGlyphStringMetrics32 = TArray<TGlyphMetrics32>;
  TGlyphString = TArray<Cardinal>;
  TCodepointString = TArray<Cardinal>;
  TGlyphStringKerning = TArray<Single>;


//------------------------------------------------------------------------------
//
//      TTableName & TOpenTypeTag
//
//------------------------------------------------------------------------------
// 4-byte OpenType tag (adapted from TPascalTypeTag in PascalType2).
// Stored in little-endian memory order matching DirectWrite
// (DWRITE_MAKE_OPENTYPE_TAG) and Uniscribe (OPENTYPE_TAG).
//------------------------------------------------------------------------------
type
  TTableName = array[0..3] of AnsiChar;

  TTableNames = TArray<TTableName>;

type
  TOpenTypeTag = record
  private
    function GetAsString: string;
  public
    constructor Create(const Value: Integer); overload;
    constructor Create(const Value: UnicodeString); overload;
    constructor Create(const Value: AnsiString); overload;

    class operator Equal(const Lhs, Rhs: TOpenTypeTag): Boolean; {$ifdef UseInlining} inline; {$endif}
    class operator NotEqual(const Lhs, Rhs: TOpenTypeTag): Boolean; {$ifdef UseInlining} inline; {$endif}

    class operator Implicit(const Value: AnsiString): TOpenTypeTag; {$ifdef UseInlining} inline; {$endif}
    class operator Implicit(const Value: UnicodeString): TOpenTypeTag; {$ifdef UseInlining} inline; {$endif}
    class operator Implicit(const Value: TTableName): TOpenTypeTag; {$ifdef UseInlining} inline; {$endif}
    class operator Implicit(const Value: Integer): TOpenTypeTag; {$ifdef UseInlining} inline; {$endif}
    class operator Explicit(const Value: TOpenTypeTag): UnicodeString; {$ifdef UseInlining} inline; {$endif}
    class operator Explicit(const Value: TOpenTypeTag): AnsiString; {$ifdef UseInlining} inline; {$endif}
    class operator Explicit(const Value: TOpenTypeTag): Integer; {$ifdef UseInlining} inline; {$endif}
    class operator Explicit(const Value: TOpenTypeTag): Cardinal; {$ifdef UseInlining} inline; {$endif}
    class operator Explicit(const Value: TOpenTypeTag): TTableName; {$ifdef UseInlining} inline; {$endif}

    property AsString: string read GetAsString;
  case Integer of
    0: (AsCardinal : Cardinal);
    1: (AsInteger  : Integer);
    2: (AsTableName: TTableName);
  end;

  TOpenTypeTags = TArray<TOpenTypeTag>;


//------------------------------------------------------------------------------
//
//      TOpenTypeFeatures
//
//------------------------------------------------------------------------------
// An *unordered* collection of OpenType features (adapted from
// TPascalTypeFeatures in PascalType2).
//
// Each feature is associated with a Cardinal parameter value:
//   0    = Disabled (False)
//   1    = Enabled (True, default)
//   > 1  = Enabled with alternate index (e.g. 'salt', 'cv01'..'cv99', 'nalt')
//------------------------------------------------------------------------------
// Internally sorted by ordinal tag so the list can be searched with a binary
// search. This means that while the list /is/ ordered, it isn't ordered by tag.
// Hence the order returned by the enumerator, IndexOf, Tags[], etc. will appear
// random even though it isn't.
//------------------------------------------------------------------------------
type
  POpenTypeFeatures = ^TOpenTypeFeatures;

  TFeaturesChangedEvent = procedure of object;

  TOpenTypeFeatures = record
  private type
    TFeature = record
      Tag: TOpenTypeTag;
      Value: Cardinal;          // 0 = disabled, 1 = enabled, >1 = alternate index
    end;

    TFeatureEnumerator = record
    private
      FArray: TArray<TFeature>;
      FIndex: Integer;
      function GetCurrent: TOpenTypeTag; {$ifdef UseInlining} inline; {$endif}
    public
      constructor Create(const AArray: TArray<TFeature>);
      function MoveNext: Boolean; {$ifdef UseInlining} inline; {$endif}
      property Current: TOpenTypeTag read GetCurrent;
    end;

  private
    FTags: TArray<TFeature>;
    FOnChanged: TFeaturesChangedEvent;

  private
    function BinarySearch(const ATag: Cardinal; var AIndex: integer; ASize: integer): boolean;
    class function Compare(const A, B: TFeature): integer; static; {$ifdef UseInlining} inline; {$endif}
    function GetCount: integer; {$ifdef UseInlining} inline; {$endif}
    function GetTag(Index: integer): TOpenTypeTag; {$ifdef UseInlining} inline; {$endif}
    function GetParameter(const ATag: TOpenTypeTag): Cardinal; {$ifdef UseInlining} inline; {$endif}
    function GetParameterByIndex(Index: integer): Cardinal; {$ifdef UseInlining} inline; {$endif}
    function GetFeatureValue(const ATag: TOpenTypeTag): Variant; {$ifdef UseInlining} inline; {$endif}
    procedure SetEnabled(const ATag: TOpenTypeTag; const Value: boolean);
    procedure SetParameter(const ATag: TOpenTypeTag; const Value: Cardinal);
    procedure Changed;

  public
    // Features := 'abcd' + Features / Features + 'abcd'
    class operator Add(const ATag: TOpenTypeTag; const AFeatures: TOpenTypeFeatures): TOpenTypeFeatures; {$ifdef UseInlining} inline; {$endif}
    class operator Add(const AFeatures: TOpenTypeFeatures; const ATag: TOpenTypeTag): TOpenTypeFeatures; {$ifdef UseInlining} inline; {$endif}
    // Features := ['abcd', 'xyz '] + Features / Features + ['abcd', 'xyz ']
    class operator Add(const ATags: TTableNames; const AFeatures: TOpenTypeFeatures): TOpenTypeFeatures; {$ifdef UseInlining} inline; {$endif}
    class operator Add(const AFeatures: TOpenTypeFeatures; const ATags: TTableNames): TOpenTypeFeatures; {$ifdef UseInlining} inline; {$endif}
    // Features := FeaturesA + FeaturesB
    class operator Add(const ATags, AFeatures: TOpenTypeFeatures): TOpenTypeFeatures;
    // Features := ['abcd', 'xyz ']
    class operator Implicit(const ATags: TTableNames): TOpenTypeFeatures; {$ifdef UseInlining} inline; {$endif}
    // Features := 'abcd'
    class operator Implicit(const ATag: TTableName): TOpenTypeFeatures; {$ifdef UseInlining} inline; {$endif}
    // Tables: TArray<TTableName> := Features
    class operator Implicit(const AFeatures: TOpenTypeFeatures): TTableNames; {$ifdef UseInlining} inline; {$endif}
    // Tables: TArray<string> := Features
    class operator Implicit(const AFeatures: TOpenTypeFeatures): TArray<string>; {$ifdef UseInlining} inline; {$endif}
    // Match := ('abcd' in Features)
    class operator In(const ATag: TOpenTypeTag; const AFeatures: TOpenTypeFeatures): boolean; {$ifdef UseInlining} inline; {$endif}

    // Note: Add takes state into account when merging duplicates:
    // - Adding a disabled state (False / 0) with an existing enabled state disables the state
    // - Adding an enabled state with an existing disabled state keeps it disabled
    procedure Add(const ATag: TOpenTypeTag; AEnabled: boolean = True); overload; {$ifdef UseInlining} inline; {$endif}
    procedure Add(const ATag: TOpenTypeTag; AValue: Cardinal); overload; {$ifdef UseInlining} inline; {$endif}
    procedure Add(const ATag: Cardinal; AEnabled: boolean = True); overload; {$ifdef UseInlining} inline; {$endif}
    procedure Add(const ATag: Cardinal; AValue: Cardinal); overload;
    procedure Add(const ATags: TTableNames; AEnabled: boolean = True); overload;
    procedure Add(const AFeatures: TOpenTypeFeatures); overload;
    procedure Add(const AFeatures: POpenTypeFeatures); overload;

    // Remove: Removes the feature from the list.
    procedure Remove(const ATag: TOpenTypeTag); {$ifdef UseInlining} inline; {$endif}

    // Assign: Perform a binary copy from the source
    // Note: OnChanged delegate is not copied
    procedure Assign(const AFeatures: TOpenTypeFeatures); overload; {$ifdef UseInlining} inline; {$endif}
    procedure Assign(const AFeatures: POpenTypeFeatures); overload; {$ifdef UseInlining} inline; {$endif}

    // Contains: Determine if the feature is present in the list
    function Contains(const ATag: TOpenTypeTag): boolean; {$ifdef UseInlining} inline; {$endif}

    // Clear: Removes all features from the list
    procedure Clear; {$ifdef UseInlining} inline; {$endif}

    function IndexOf(const ATag: TOpenTypeTag): integer; {$ifdef UseInlining} inline; {$endif}
    property Count: integer read GetCount;
    property Tags[Index: integer]: TOpenTypeTag read GetTag;
    property Parameters[Index: integer]: Cardinal read GetParameterByIndex;

    // Returns an enumerator that iterates all features in the list, regardless
    // of their state.
    function GetEnumerator: TFeatureEnumerator; {$ifdef UseInlining} inline; {$endif}

  public
    (*
    ** The following properties and functions all take Enabled state into account
    *)

    // Intersects: Determines if there is an intersection between the two
    // feature sets. Disabled features are ignored.
    function Intersects(const AFeatures: TOpenTypeFeatures): boolean;

    // IsEnabled: Returns True if the specified feature is present in the list
    // and Enabled (Value <> 0). Otherwise returns False.
    function IsEnabled(const ATag: TOpenTypeTag): boolean;

    // IsDisabled: Returns True if the specified feature is present in the list
    // and Disabled (Value = 0). Otherwise returns False.
    function IsDisabled(const ATag: TOpenTypeTag): boolean;

    // Enabled[Tag]: Gets or sets the enabled state of the specified feature.
    // Reading returns True if the feature is present and enabled (Value <> 0),
    // otherwise False. Writing updates an existing entry or inserts a new one.
    property Enabled[const ATag: TOpenTypeTag]: boolean read IsEnabled write SetEnabled; default;

    // Parameter[Tag]: Gets or sets the Cardinal parameter value of the specified
    // feature (0 = disabled, 1 = enabled, >1 = alternate index).
    // Reading returns 0 if absent or disabled. Writing updates or inserts.
    property Parameter[const ATag: TOpenTypeTag]: Cardinal read GetParameter write SetParameter;

    // Values[Tag]: Returns the feature's state (True/False) if the
    // feature is present in the list. Otherwise returns Null.
    property Values[const ATag: TOpenTypeTag]: Variant read GetFeatureValue;

    property OnChanged: TFeaturesChangedEvent read FOnChanged write FOnChanged;
  end;

const
  // Common OpenType feature tags
  OT_TAG_KERN: TOpenTypeTag = (AsTableName: 'kern');
  OT_TAG_LIGA: TOpenTypeTag = (AsTableName: 'liga');
  OT_TAG_CLIG: TOpenTypeTag = (AsTableName: 'clig');
  OT_TAG_DLIG: TOpenTypeTag = (AsTableName: 'dlig');
  OT_TAG_CALT: TOpenTypeTag = (AsTableName: 'calt');
  OT_TAG_SMCP: TOpenTypeTag = (AsTableName: 'smcp');
  OT_TAG_TNUM: TOpenTypeTag = (AsTableName: 'tnum');
  OT_TAG_ONUM: TOpenTypeTag = (AsTableName: 'onum');


//------------------------------------------------------------------------------
//
//      TTextBreakCategory
//
//------------------------------------------------------------------------------
// Specifies the breakability of a character/cluster.
// Used by the word-break/word-wrap algorithm in LayoutEngine.
//------------------------------------------------------------------------------
type
  TTextBreakCategory = (
    TextBreakUnknown,           // The breakability hasn't been determined yet
    TextBreakNoBreak,           // The line can not be broken before the character/cluster
    TextBreakBreakable,         // The line can be broken before/at the character/cluster
    TextBreakLine,              // Line break; The line must be broken before the character/cluster
    TextBreakParagraph          // Paragraph break; The line must be broken before the character/cluster
  );


//------------------------------------------------------------------------------
//
//      Shaped glyph and cluster types
//
//------------------------------------------------------------------------------
// Represents the output of OpenType text shaping (GSUB/GPOS):
// - TShapedGlyph32 holds a positioned font glyph ID with contextual advance
//   and 2D GPOS placement offsets (distinct from intrinsic TGlyphMetrics32).
// - TTextClusterInfo32 maps a character cluster in UTF-16 source text to its
//   corresponding range of shaped glyphs.
// - TShapedGlyphRun32 bundles the shaped glyphs, clusters, and font face.
//------------------------------------------------------------------------------
type
  TShapedGlyphFlag = (
    sgfClusterStart,            // First glyph of a character cluster
    sgfUnsafeToBreak,           // Breaking at this cluster requires re-shaping adjacent sub-runs
    sgfWhitespace,              // Cluster represents breakable/stretchable whitespace
    sgfZeroWidth,                // Zero-width format/mark glyph
    sgfRightOrg
  );
  TShapedGlyphFlags = set of TShapedGlyphFlag;

  TShapedGlyph32 = record
    GlyphID: Cardinal;          // Font glyph index (0 = .notdef)
    Cluster: Integer;           // 0-based UTF-16 WideChar index within the shaped run/paragraph
    AdvanceX: Single;           // Contextual horizontal advance (includes GPOS kerning)
    AdvanceY: Single;           // Contextual vertical advance (0 for horizontal scripts)
    AdvanceOffset: Single;      // GPOS horizontal placement offset (du)
    AscenderOffset: Single;     // GPOS vertical placement offset (dv, positive = up)
    Flags: TShapedGlyphFlags;
  end;

  TShapedGlyphs32 = TArray<TShapedGlyph32>;

  TTextClusterInfo32 = record
    TextIndex: Integer;         // 0-based UTF-16 index of cluster start
    TextLength: Integer;        // Number of UTF-16 WideChars in this cluster (>= 1)
    GlyphIndex: Integer;        // Index into TShapedGlyphs32 of first glyph in cluster
    GlyphCount: Integer;        // Number of glyphs produced by this cluster (>= 1)
    BreakCategory: TTextBreakCategory;
    IsWhitespace: Boolean;
    UnsafeToBreak: Boolean;
    AdvanceX: Single;           // Sum of AdvanceX across glyphs in this cluster
  end;

  TShapedSpan=record
  private
     function GetspanIsRTL: boolean; inline;
  public
     spanStart: integer;
     spanLength: integer;
     spanLevel: integer;
     property spanIsRtl: boolean read GetspanIsRTL;
  end;
  TTextClusters32 = TArray<TTextClusterInfo32>;

  TShapedGlyphRun32 = record
    FontFace: IUnknown;         // IFontFace32 reference (allows future multi-font fallback runs)
    Glyphs: TShapedGlyphs32;
    Clusters: TTextClusters32;
    RunsDir: TArray<TShapedSpan>;
    IsRightToLeft: Boolean;     // Reserved for future BiDi support (False for LTR)
  end;



//------------------------------------------------------------------------------
//
//      TFontFaceMetrics32
//
//------------------------------------------------------------------------------
// Font face metrics
//------------------------------------------------------------------------------
//
//
//           ..-........................................................-....
//             ^                                                        ^
//             |      ffffffffffffffff                                  |
//             |     f::::::::::::::::f                                 |
//             |    f::::::::::::::::::f                                |
//             |    f::::::fffffff:::::f                                |
//             |    f:::::f       ffffff          ggggggggg   ggggg     |
//             |    f:::::f                      g:::::::::ggg::::g     |
//    Ascent---+   f:::::::ffffff               g:::::::::::::::::g     |
//             |   f::::::::::::f              g::::::ggggg::::::gg     |
//             |   f::::::::::::f              g:::::g     g:::::g      |
//             |   f:::::::ffffff              g:::::g     g:::::g      |
//             |    f:::::f                    g:::::g     g:::::g      |
//             |    f:::::f                    g::::::g    g:::::g      |
//             |   f:::::::f                   g:::::::ggggg:::::g      |
//             |   f:::::::f                    g::::::::::::::::g    Height
//             |   f:::::::f                     gg::::::::::::::g      |
//  Baseline-->*.. fffffffff ..................... gggggggg::::::g .....|....
//             |                                           g:::::g      |
//             |                               gggggg      g:::::g      |
//   Descent---+                               g:::::gg   gg:::::g      |
//  (negative) |                                g::::::ggg:::::::g      |
//             |                                 gg:::::::::::::g       |
//             v                                   ggg::::::ggg         v
//           ..-..................................... gggggg ...........-....
//             |
//  Line gap---+
//             |
//             v
//           ..-.............................................................
//
//
//------------------------------------------------------------------------------
type
  TFontFaceMetrics32 = record
  private
    function GetHeight: Single; {$ifdef UseInlining}inline;{$endif}

  public
    Valid: boolean;
    Ascent: Single;
    Descent: Single;
    LineGap: Single;
    EMSize: integer;
    EMSpaceWidth: Single;
    UnderlinePosition: Single;
    UnderlineThickness: Single;
    StrikeoutPosition: Single;
    StrikeoutThickness: Single;

  public
    property Height: Single read GetHeight;
  end;


//------------------------------------------------------------------------------
//
//      Text layout bit flags
//
//------------------------------------------------------------------------------
// Used by
// - ITextSupport.Textout
// - ITextToPathSupport.TextToPath
// - TBitmap32.TextToPath
// - TCanvas32.RenderText
//------------------------------------------------------------------------------
// If possible, use TTextLayout instead
//------------------------------------------------------------------------------
const
  // See also Window's DrawText() flags ...
  // http://msdn.microsoft.com/en-us/library/ms901121.aspx
  DT_LEFT               = $0000;
  DT_CENTER             = $0001;
  DT_RIGHT              = $0002;
  DT_TOP                = $0000;
  DT_VCENTER            = $0004;
  DT_BOTTOM             = $0008;
  DT_WORDBREAK          = $0010;
  DT_SINGLELINE         = $0020;
  DT_NOCLIP             = $0100;
  DT_RTLREADING         = $20000;
  {$NODEFINE DT_LEFT}
  {$NODEFINE DT_CENTER}
  {$NODEFINE DT_RIGHT}
  {$NODEFINE DT_TOP}
  {$NODEFINE DT_VCENTER}
  {$NODEFINE DT_BOTTOM}
  {$NODEFINE DT_WORDBREAK}
  {$NODEFINE DT_SINGLELINE}
  {$NODEFINE DT_NOCLIP}

  // Graphics32 additions ...
  DT_JUSTIFY            = $0003;
  DT_HORZ_ALIGN_MASK    = $0003;
  DT_VERT_ALIGN_MASK    = $000C;


//------------------------------------------------------------------------------
//
//      Text alignment flags
//
//------------------------------------------------------------------------------
type
  // Horizontal alignment
  TTextAlignmentHorizontal = (
    TextAlignHorLeft,           // Align left

    TextAlignHorCenter,         // Align center

    TextAlignHorRight,          // Align right

    TextAlignHorJustify         // Justify
  );

  // Vertical alignment
  TTextAlignmentVertical = (
    TextAlignVerTop,            // Align top

    TextAlignVerCenter,         // Align center

    TextAlignVerBottom          // Align bottom
  );

  // Horizontal alignment of last line.
  TTextAlignmentHorizontalLast = (
    TextAlignHorLastStart,      // Align LTR script left, RTL script right
                                // Note that start alignment relies on LTR/RTL
                                // support which hasn't yet been implemented.
                                // For now we only support LTR.

    TextAlignHorLastCenter,     // Align center

    TextAlignHorLastJustify     // Justify
  );


//------------------------------------------------------------------------------
//
//      Typeface vertical metrics
//
//------------------------------------------------------------------------------
// The Typeface vertical metrics are primarily used to determine the baseline,
// line height, and vertical alignment offsets when positioning text vertically.
//------------------------------------------------------------------------------
type
  TTextLayoutVerticalMetrics = (
    vmTypographic,      // Use the typographic metrics specified in the font.
                        // On Windows the metric values would come from
                        // the otmAscent, otmDescent, and otmLineGap fields of
                        // the OUTLINETEXTMETRIC structure.
                        // Typographic metrics should normally be used unless
                        // ExtTextOut compatibility is required.

    vmWindows           // Use classic Windows verical metrics.
                        // These are the metrics used by GDI ExtTextOut and
                        // friends. On Windows the metric values would come from
                        // the tmAscent, tmDescent, and tmHeight fields of the
                        // TEXTMETRIC structure.
  );

//------------------------------------------------------------------------------
//
//      Text layout settings
//
//------------------------------------------------------------------------------
// Used by
// - ITextToPathSupport2.TextToPath
// - TCanvas32.RenderText
//------------------------------------------------------------------------------
type
  TTextLayout = record
    (*
    ** Vertical typeface metrics
    *)
    VerticalMetrics: TTextLayoutVerticalMetrics;

    (*
    ** Vertical line spacing
    *)
    InterLineFactor: Single;
    InterParagraphFactor: Single;

    (*
    ** Alignment
    *)
    AlignmentHorizontal: TTextAlignmentHorizontal;
    AlignmentVertical: TTextAlignmentVertical;

    (*
    ** AlignmentHorizontal = TextAlignHorJustify
    *)
    // Horizontal alignment of last line
    AlignmentHorizontalLastLine: TTextAlignmentHorizontalLast;

    MinInterWordSpaceFactor: Single;    // Not implemented
    MaxInterWordSpaceFactor: Single;
    MaxInterCharSpaceFactor: Single;    // Space factor relative to em-space

    (*
    ** Misc. flags
    *)
    Kerning: boolean;
    WordWrap: boolean;
    SingleLine: boolean;

    LineBreakIsParagraph: boolean;      // Interpret CR or LF characters as paragraph breaks.
                                        // Explicit  Unicode linebreak are still interpreted as line breaks.

    DoubleLineBreakIsParagraph: boolean;// Interpret two consecutive CR or LF characters as paragraph breaks.
                                        // Ignore if LineBreakIsParagraph=True

    RemoveLeadingSpace: boolean;        // Remove leading whitespace after line/paragraph breaks.
                                        // The first line is considered to be after a line break.

    TrimSideBearings: boolean;          // Remove Left Side Bearing from the first glyph on a line and Right
                                        // Side Bearing from the last glyph on a line.
                                        // TrimSideBearings=False mimics the behavior of the Windows' APIs
                                        // (and even MS Word) which doesn't consider side bearings at all
                                        // when calculating text width or wrapping text. Pfft!

    (*
    ** Clipping
    *)
    ClipLayout: boolean;                // Clip lines/glyphs during layout
    ClipRaster: boolean;                // Clip during path rasterization

    (*
    ** OpenType features
    *)
    Features: TOpenTypeFeatures;        // Optional explicit OpenType feature overrides
    RightToLeft: boolean;

    // Not implemented
    // CharacterTracking: Single;
    // SpaceTracking: Single;
  end;

var
  DefaultTextLayout: TTextLayout = (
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
    Kerning:                    False;
    WordWrap:                   False;
    SingleLine:                 True;
    LineBreakIsParagraph:       False;
    DoubleLineBreakIsParagraph: False;
    RemoveLeadingSpace:         False;
    TrimSideBearings:           True;

    (*
    ** Clipping
    *)
    ClipLayout:                 True;
    ClipRaster:                 False;

    (*
    ** OpenType features
    *)
    Features:                   (FTags: nil; FOnChanged: nil);
  );


//------------------------------------------------------------------------------
//
//      TextFlagsToLayout and LayoutToTextFlags
//
//------------------------------------------------------------------------------
// Converts between Windows style DrawText bit flags and TTextLayout.
// TextFlagsToLayout Only modifies the values specified by the flags. The rest
// are left as-is.
//------------------------------------------------------------------------------
procedure TextFlagsToLayout(AFlags: Cardinal; var ALayout: TTextLayout);
function LayoutToTextFlags(const ALayout: TTextLayout): Cardinal;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  Math,
  Variants;


//------------------------------------------------------------------------------
//
//      TOpenTypeTag
//
//------------------------------------------------------------------------------
constructor TOpenTypeTag.Create(const Value: Integer);
begin
  Self.AsInteger := Value;
end;

constructor TOpenTypeTag.Create(const Value: AnsiString);
begin
  Self.AsTableName := '    ';
  case Length(Value) of
    0    : ;
    1..4 : Move(Value[1], Self.AsTableName[0], Length(Value));
  else
    Move(Value[1], Self.AsTableName[0], 4);
  end;
end;

constructor TOpenTypeTag.Create(const Value: UnicodeString);
begin
  Create(AnsiString(Value));
end;

function TOpenTypeTag.GetAsString: string;
begin
  Result := string(AsTableName);
end;

class operator TOpenTypeTag.Equal(const Lhs, Rhs: TOpenTypeTag): Boolean;
begin
  Result := Lhs.AsInteger = Rhs.AsInteger;
end;

class operator TOpenTypeTag.NotEqual(const Lhs, Rhs: TOpenTypeTag): Boolean;
begin
  Result := Lhs.AsInteger <> Rhs.AsInteger;
end;

class operator TOpenTypeTag.Explicit(const Value: TOpenTypeTag): UnicodeString;
begin
  Result := UnicodeString(Value.AsTableName);
end;

class operator TOpenTypeTag.Explicit(const Value: TOpenTypeTag): AnsiString;
begin
  Result := Value.AsTableName;
end;

class operator TOpenTypeTag.Explicit(const Value: TOpenTypeTag): Integer;
begin
  Result := Value.AsInteger;
end;

class operator TOpenTypeTag.Explicit(const Value: TOpenTypeTag): Cardinal;
begin
  Result := Value.AsCardinal;
end;

class operator TOpenTypeTag.Explicit(const Value: TOpenTypeTag): TTableName;
begin
  Result := Value.AsTableName;
end;

class operator TOpenTypeTag.Implicit(const Value: AnsiString): TOpenTypeTag;
begin
  Result.AsTableName := '    ';
  case Length(Value) of
    0    : ;
    1..4 : Move(Value[1], Result.AsTableName[0], Length(Value));
  else
    Move(Value[1], Result.AsTableName[0], 4);
  end;
end;

class operator TOpenTypeTag.Implicit(const Value: UnicodeString): TOpenTypeTag;
begin
  Result := AnsiString(Value);
end;

class operator TOpenTypeTag.Implicit(const Value: TTableName): TOpenTypeTag;
begin
  Move(Value[0], Result.AsTableName[0], 4);
end;

class operator TOpenTypeTag.Implicit(const Value: Integer): TOpenTypeTag;
begin
  Result.AsInteger := Value;
end;

//------------------------------------------------------------------------------
//
//      TOpenTypeFeatures
//
//------------------------------------------------------------------------------
class operator TOpenTypeFeatures.Implicit(const ATag: TTableName): TOpenTypeFeatures;
begin
  Result := Default(TOpenTypeFeatures);
  Result.Add(TOpenTypeTag(ATag));
end;

class operator TOpenTypeFeatures.Implicit(const ATags: TTableNames): TOpenTypeFeatures;
begin
  Result := Default(TOpenTypeFeatures);
  if (Length(ATags) > 0) then
    Result.Add(ATags);
end;

class operator TOpenTypeFeatures.Implicit(const AFeatures: TOpenTypeFeatures): TTableNames;
var
  i: Integer;
begin
  SetLength(Result, Length(AFeatures.FTags));
  for i := 0 to High(AFeatures.FTags) do
    Result[i] := AFeatures.FTags[i].Tag.AsTableName;
end;

class operator TOpenTypeFeatures.Implicit(const AFeatures: TOpenTypeFeatures): TArray<string>;
var
  i: Integer;
begin
  SetLength(Result, Length(AFeatures.FTags));
  for i := 0 to High(AFeatures.FTags) do
    Result[i] := string(AFeatures.FTags[i].Tag);
end;

procedure TOpenTypeFeatures.Add(const ATags: TTableNames; AEnabled: boolean);
var
  Size: Integer;
  Index: Integer;
  i: Integer;
  WasChanged: Boolean;
  NewValue: Cardinal;
begin
  if (Length(ATags) = 0) then
    exit;

  Size := Length(FTags);
  NewValue := Ord(AEnabled);

  // Make room for all new tags to reduce reallocations
  SetLength(FTags, Size + Length(ATags));

  WasChanged := False;

  for i := 0 to High(ATags) do
  begin
    if (BinarySearch(TOpenTypeTag(ATags[i]).AsCardinal, Index, Size)) then
    begin
      if (not AEnabled) and (FTags[Index].Value <> 0) then
      begin
        FTags[Index].Value := 0;
        WasChanged := True;
      end;
      continue;
    end;

    // Shift tail right to avoid reallocating the array on every insertion
    if (Index < Size) then
      Move(FTags[Index], FTags[Index + 1], (Size - Index) * SizeOf(TFeature));

    FTags[Index].Tag := ATags[i];
    FTags[Index].Value := NewValue;
    WasChanged := True;

    Inc(Size);
  end;

  // Trim to actual size
  SetLength(FTags, Size);

  if (WasChanged) then
    Changed;
end;

procedure TOpenTypeFeatures.Add(const AFeatures: TOpenTypeFeatures);
var
  Merged: TOpenTypeFeatures;
begin
  if (Length(AFeatures.FTags) = 0) then
    exit;
  Merged := Self + AFeatures;
  FTags := Merged.FTags;
  Changed;
end;

procedure TOpenTypeFeatures.Add(const AFeatures: POpenTypeFeatures);
begin
  Add(AFeatures^);
end;

procedure TOpenTypeFeatures.Assign(const AFeatures: TOpenTypeFeatures);
begin
  FTags := Copy(AFeatures.FTags);
  Changed;
end;

procedure TOpenTypeFeatures.Assign(const AFeatures: POpenTypeFeatures);
begin
  FTags := Copy(AFeatures.FTags);
  Changed;
end;

function TOpenTypeFeatures.BinarySearch(const ATag: Cardinal; var AIndex: integer; ASize: integer): boolean;
var
  L, H: Integer;
  Mid: Integer;
  MidTag: Cardinal;
begin
  Result := False;
  L := 0;
  H := ASize - 1;
  while L <= H do
  begin
    Mid := L + (H - L) shr 1;
    MidTag := FTags[Mid].Tag.AsCardinal;
    if MidTag < ATag then
      L := Mid + 1
    else
    if MidTag > ATag then
      H := Mid - 1
    else
    begin
      repeat
        Dec(Mid);
      until (Mid < 0) or (ATag <> FTags[Mid].Tag.AsCardinal);
      AIndex := Mid + 1;
      Exit(True);
    end;
  end;
  AIndex := L;
end;

class operator TOpenTypeFeatures.Add(const ATags, AFeatures: TOpenTypeFeatures): TOpenTypeFeatures;
var
  Index, TagIndex, FeatureIndex: integer;
  Cmp: integer;
begin
  Result := Default(TOpenTypeFeatures);

  if (Length(ATags.FTags) = 0) then
  begin
    Result.FTags := Copy(AFeatures.FTags);
    exit;
  end;

  if (Length(AFeatures.FTags) = 0) then
  begin
    Result.FTags := Copy(ATags.FTags);
    exit;
  end;

  // Assume that result will be no bigger than the largest set.
  // We will grow on demand if required.
  SetLength(Result.FTags, Max(Length(ATags.FTags), Length(AFeatures.FTags)));

  Index := 0;
  TagIndex := 0;
  FeatureIndex := 0;
  // Merge two sorted arrays, deduplicating matching tags
  while (TagIndex <= High(ATags.FTags)) or (FeatureIndex <= High(AFeatures.FTags)) do
  begin
    if (Index > High(Result.FTags)) then
      // Grow to max possible size
      SetLength(Result.FTags, Length(ATags.FTags) + Length(AFeatures.FTags));

    if (TagIndex > High(ATags.FTags)) then
      Cmp := 1
    else
    if (FeatureIndex > High(AFeatures.FTags)) then
      Cmp := -1
    else
      Cmp := Compare(ATags.FTags[TagIndex], AFeatures.FTags[FeatureIndex]);

    if (Cmp = 0) then
    begin
      // Duplicate; only add one of them. Disabled (0) wins over enabled.
      Result.FTags[Index].Tag := ATags.FTags[TagIndex].Tag;
      if (AFeatures.FTags[FeatureIndex].Value = 0) or (ATags.FTags[TagIndex].Value = 0) then
        Result.FTags[Index].Value := 0
      else
        Result.FTags[Index].Value := AFeatures.FTags[FeatureIndex].Value;
      Inc(TagIndex);
      Inc(FeatureIndex);
    end else
    if (Cmp < 0) then
    begin
      Result.FTags[Index] := ATags.FTags[TagIndex];
      Inc(TagIndex);
    end else
    begin
      Result.FTags[Index] := AFeatures.FTags[FeatureIndex];
      Inc(FeatureIndex);
    end;

    Inc(Index);
  end;

  // Trim to actual size
  SetLength(Result.FTags, Index);
end;

procedure TOpenTypeFeatures.Add(const ATag: Cardinal; AValue: Cardinal);
var
  Index: integer;
  Size: integer;
begin
  // Ignore duplicate, unless we're disabling or updating an enabled parameter
  if (BinarySearch(ATag, Index, Length(FTags))) then
  begin
    if (AValue = 0) then
    begin
      // Adding a disabled feature will disable an existing feature.
      // Adding an enabled feature will not enable an existing disabled feature.
      if (FTags[Index].Value <> 0) then
      begin
        FTags[Index].Value := 0;
        Changed;
      end;
    end else
    if (FTags[Index].Value <> 0) and (FTags[Index].Value <> AValue) then
    begin
      FTags[Index].Value := AValue;
      Changed;
    end;
    exit;
  end;

  Size := Length(FTags);
  SetLength(FTags, Size + 1);
  if (Index < Size) then
    Move(FTags[Index], FTags[Index + 1], (Size - Index) * SizeOf(TFeature));

  FTags[Index].Tag.AsCardinal := ATag;
  FTags[Index].Value := AValue;

  Changed;
end;

procedure TOpenTypeFeatures.Add(const ATag: Cardinal; AEnabled: boolean);
begin
  Add(ATag, Cardinal(Ord(AEnabled)));
end;

procedure TOpenTypeFeatures.Add(const ATag: TOpenTypeTag; AEnabled: boolean);
begin
  Add(ATag.AsCardinal, Cardinal(Ord(AEnabled)));
end;

procedure TOpenTypeFeatures.Add(const ATag: TOpenTypeTag; AValue: Cardinal);
begin
  Add(ATag.AsCardinal, AValue);
end;

class operator TOpenTypeFeatures.Add(const ATag: TOpenTypeTag; const AFeatures: TOpenTypeFeatures): TOpenTypeFeatures;
begin
  Result := Default(TOpenTypeFeatures);
  Result.FTags := Copy(AFeatures.FTags);
  Result.Add(ATag);
end;

class operator TOpenTypeFeatures.Add(const AFeatures: TOpenTypeFeatures; const ATag: TOpenTypeTag): TOpenTypeFeatures;
begin
  Result := Default(TOpenTypeFeatures);
  Result.FTags := Copy(AFeatures.FTags);
  Result.Add(ATag);
end;

class operator TOpenTypeFeatures.Add(const ATags: TTableNames; const AFeatures: TOpenTypeFeatures): TOpenTypeFeatures;
begin
  Result := Default(TOpenTypeFeatures);
  Result.FTags := Copy(AFeatures.FTags);
  if (Length(ATags) > 0) then
    Result.Add(ATags);
end;

class operator TOpenTypeFeatures.Add(const AFeatures: TOpenTypeFeatures; const ATags: TTableNames): TOpenTypeFeatures;
begin
  Result := Default(TOpenTypeFeatures);
  Result.FTags := Copy(AFeatures.FTags);
  if (Length(ATags) > 0) then
    Result.Add(ATags);
end;

procedure TOpenTypeFeatures.Changed;
begin
  if Assigned(FOnChanged) then
    FOnChanged;
end;

procedure TOpenTypeFeatures.Clear;
begin
  if (Length(FTags) = 0) then
    exit;
  SetLength(FTags, 0);
  Changed;
end;

class function TOpenTypeFeatures.Compare(const A, B: TFeature): integer;
begin
  if (A.Tag.AsCardinal < B.Tag.AsCardinal) then
    Result := -1
  else
  if (A.Tag.AsCardinal > B.Tag.AsCardinal) then
    Result := 1
  else
    Result := 0;
end;

function TOpenTypeFeatures.Contains(const ATag: TOpenTypeTag): boolean;
var
  Index: integer;
begin
  Result := (Length(FTags) > 0) and BinarySearch(ATag.AsCardinal, Index, Length(FTags));
end;

function TOpenTypeFeatures.GetCount: integer;
begin
  Result := Length(FTags);
end;

constructor TOpenTypeFeatures.TFeatureEnumerator.Create(const AArray: TArray<TFeature>);
begin
  FArray := AArray;
  FIndex := -1;
end;

function TOpenTypeFeatures.TFeatureEnumerator.GetCurrent: TOpenTypeTag;
begin
  Result := FArray[FIndex].Tag;
end;

function TOpenTypeFeatures.TFeatureEnumerator.MoveNext: Boolean;
begin
  if (FIndex < High(FArray)) then
  begin
    Inc(FIndex);
    Result := True;
  end else
    Result := False;
end;

function TOpenTypeFeatures.GetEnumerator: TFeatureEnumerator;
begin
  Result := TFeatureEnumerator.Create(FTags);
end;

class operator TOpenTypeFeatures.In(const ATag: TOpenTypeTag; const AFeatures: TOpenTypeFeatures): boolean;
begin
  Result := AFeatures.Contains(ATag);
end;

function TOpenTypeFeatures.IndexOf(const ATag: TOpenTypeTag): integer;
begin
  if (not BinarySearch(ATag.AsCardinal, Result, Length(FTags))) then
    Result := -1;
end;

function TOpenTypeFeatures.Intersects(const AFeatures: TOpenTypeFeatures): boolean;
var
  i: Integer;
  Index: Integer;
begin
  // Most common case first
  if (Length(FTags) = 1) and (Length(AFeatures.FTags) = 1) then
    Exit((FTags[0].Tag.AsCardinal = AFeatures.FTags[0].Tag.AsCardinal) and (FTags[0].Value <> 0) and (AFeatures.FTags[0].Value <> 0));

  if (Length(FTags) = 0) or (Length(AFeatures.FTags) = 0) then
    Exit(False);

  // Try to minimize the number of binary searches by iterating over
  // the smaller list.
  if (Length(FTags) >= Length(AFeatures.FTags)) then
  begin
    for i := 0 to High(AFeatures.FTags) do
    begin
      if (AFeatures.FTags[i].Value = 0) then
        continue;
      if (BinarySearch(AFeatures.FTags[i].Tag.AsCardinal, Index, Length(FTags))) and (FTags[Index].Value <> 0) then
        Exit(True);
    end;
  end else
  begin
    for i := 0 to High(FTags) do
    begin
      if (FTags[i].Value = 0) then
        continue;
      if (BinarySearch(FTags[i].Tag.AsCardinal, Index, Length(AFeatures.FTags))) and (AFeatures.FTags[Index].Value <> 0) then
        Exit(True);
    end;
  end;

  Result := False;
end;

function TOpenTypeFeatures.IsDisabled(const ATag: TOpenTypeTag): boolean;
var
  Index: integer;
begin
  Result := (BinarySearch(ATag.AsCardinal, Index, Length(FTags))) and (FTags[Index].Value = 0);
end;

function TOpenTypeFeatures.IsEnabled(const ATag: TOpenTypeTag): boolean;
var
  Index: integer;
begin
  Result := (BinarySearch(ATag.AsCardinal, Index, Length(FTags))) and (FTags[Index].Value <> 0);
end;

function TOpenTypeFeatures.GetFeatureValue(const ATag: TOpenTypeTag): Variant;
var
  Index: integer;
begin
  if (BinarySearch(ATag.AsCardinal, Index, Length(FTags))) then
    Result := (FTags[Index].Value <> 0)
  else
    Result := Null;
end;

function TOpenTypeFeatures.GetParameter(const ATag: TOpenTypeTag): Cardinal;
var
  Index: integer;
begin
  if (BinarySearch(ATag.AsCardinal, Index, Length(FTags))) then
    Result := FTags[Index].Value
  else
    Result := 0;
end;

function TOpenTypeFeatures.GetParameterByIndex(Index: integer): Cardinal;
begin
  Result := FTags[Index].Value;
end;

function TOpenTypeFeatures.GetTag(Index: integer): TOpenTypeTag;
begin
  Result := FTags[Index].Tag;
end;

procedure TOpenTypeFeatures.Remove(const ATag: TOpenTypeTag);
var
  Index: integer;
  TailCount: integer;
begin
  if (BinarySearch(ATag.AsCardinal, Index, Length(FTags))) then
  begin
    TailCount := High(FTags) - Index;
    if (TailCount > 0) then
      Move(FTags[Index + 1], FTags[Index], TailCount * SizeOf(TFeature));
    SetLength(FTags, Length(FTags) - 1);
    Changed;
  end;
end;

procedure TOpenTypeFeatures.SetEnabled(const ATag: TOpenTypeTag; const Value: boolean);
var
  Index: integer;
begin
  if (BinarySearch(ATag.AsCardinal, Index, Length(FTags))) then
  begin
    if Value then
    begin
      if (FTags[Index].Value = 0) then
      begin
        FTags[Index].Value := 1;
        Changed;
      end;
    end else
    begin
      if (FTags[Index].Value <> 0) then
      begin
        FTags[Index].Value := 0;
        Changed;
      end;
    end;
  end else
    Add(ATag.AsCardinal, Cardinal(Ord(Value)));
end;

procedure TOpenTypeFeatures.SetParameter(const ATag: TOpenTypeTag; const Value: Cardinal);
var
  Index: integer;
begin
  if (BinarySearch(ATag.AsCardinal, Index, Length(FTags))) then
  begin
    if (FTags[Index].Value <> Value) then
    begin
      FTags[Index].Value := Value;
      Changed;
    end;
  end else
    Add(ATag.AsCardinal, Value);
end;


//------------------------------------------------------------------------------
//
//      TGlyphMetrics32
//
//------------------------------------------------------------------------------
function TGlyphMetrics32.GetLeftSideBearing: Single;
begin
  Result := OffsetX;
end;

function TGlyphMetrics32.GetRightSideBearing: Single;
begin
  Result := AdvanceX - OffsetX - Width;
end;

//------------------------------------------------------------------------------
//
//      TFontFaceMetrics32
//
//------------------------------------------------------------------------------
function TFontFaceMetrics32.GetHeight: Single;
begin
  Result := Ascent - Descent; // Note: "-Descent" because Descent is negative
end;

//------------------------------------------------------------------------------
//
//      TextFlagsToLayout
//
//------------------------------------------------------------------------------
procedure TextFlagsToLayout(AFlags: Cardinal; var ALayout: TTextLayout);
begin
  case (AFlags and DT_HORZ_ALIGN_MASK) of
    DT_LEFT:
      ALayout.AlignmentHorizontal := TextAlignHorLeft;

    DT_CENTER:
      ALayout.AlignmentHorizontal := TextAlignHorCenter;

    DT_RIGHT:
      ALayout.AlignmentHorizontal := TextAlignHorRight;

    DT_JUSTIFY:
      ALayout.AlignmentHorizontal := TextAlignHorJustify;
  end;

  case (AFlags and DT_VERT_ALIGN_MASK) of
    DT_TOP:
      ALayout.AlignmentVertical := TextAlignVerTop;

    DT_VCENTER:
      ALayout.AlignmentVertical := TextAlignVerCenter;

    DT_BOTTOM:
      ALayout.AlignmentVertical := TextAlignVerBottom;
  else
    ALayout.AlignmentVertical := TextAlignVerTop;
  end;

  ALayout.WordWrap := (AFlags and DT_WORDBREAK <> 0);
  ALayout.SingleLine := (AFlags and DT_SINGLELINE <> 0);
  ALayout.RightToLeft := (AFlags and DT_RTLREADING <> 0);
end;

//------------------------------------------------------------------------------
//
//      TextFlagsToLayout
//
//------------------------------------------------------------------------------
function LayoutToTextFlags(const ALayout: TTextLayout): Cardinal;
const
  BitsAlignmentHorizontal: array[TTextAlignmentHorizontal] of Cardinal = (DT_LEFT, DT_CENTER, DT_RIGHT, DT_JUSTIFY);
  BitsAlignmentVertical: array[TTextAlignmentVertical] of Cardinal = (DT_TOP, DT_VCENTER, DT_BOTTOM);
begin
  Result := 0;

  Result := Result or BitsAlignmentHorizontal[ALayout.AlignmentHorizontal];
  Result := Result or BitsAlignmentVertical[ALayout.AlignmentVertical];

  if (ALayout.WordWrap) then
    Result := Result or DT_WORDBREAK;

  if (ALayout.SingleLine) then
    Result := Result or DT_SINGLELINE;

  if (ALayout.RightToLeft) then
    Result := Result or DT_RTLREADING;
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

{ TShapedSpan }

function TShapedSpan.GetspanIsRTL: boolean;
begin
  Result := Odd(spanLevel);
end;

end.
