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
    constructor Create(const Value: string); overload;
    constructor Create(const Value: AnsiString); overload;

    class operator Equal(const Lhs, Rhs: TOpenTypeTag): Boolean; {$ifdef UseInlining} inline; {$endif}
    class operator NotEqual(const Lhs, Rhs: TOpenTypeTag): Boolean; {$ifdef UseInlining} inline; {$endif}

    class operator Implicit(const Value: AnsiString): TOpenTypeTag; {$ifdef UseInlining} inline; {$endif}
    class operator Implicit(const Value: string): TOpenTypeTag; {$ifdef UseInlining} inline; {$endif}
    class operator Implicit(const Value: TTableName): TOpenTypeTag; {$ifdef UseInlining} inline; {$endif}
    class operator Implicit(const Value: Integer): TOpenTypeTag; {$ifdef UseInlining} inline; {$endif}
    class operator Explicit(const Value: TOpenTypeTag): string; {$ifdef UseInlining} inline; {$endif}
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

  TTextFontFeature = record
    Tag: TOpenTypeTag;          // 4-byte OpenType tag, e.g. 'kern', 'liga', OT_TAG_KERN
    Value: Cardinal;            // Feature parameter: 0 = disabled, 1 = enabled (or alternate index 1..N)
  end;

  TTextFontFeatures = TArray<TTextFontFeature>;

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

function TryParseOpenTypeTag(const ATagStr: string; out ATag: TOpenTypeTag): Boolean;
function MakeFontFeature(const ATag: TOpenTypeTag; AValue: Cardinal = 1): TTextFontFeature; {$ifdef UseInlining}inline;{$endif}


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
    sgfZeroWidth                // Zero-width format/mark glyph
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

  TTextClusters32 = TArray<TTextClusterInfo32>;

  TShapedGlyphRun32 = record
    FontFace: IUnknown;         // IFontFace32 reference (allows future multi-font fallback runs)
    Glyphs: TShapedGlyphs32;
    Clusters: TTextClusters32;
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
    Features: TTextFontFeatures;        // Optional explicit OpenType feature overrides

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
    Features:                   nil;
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

constructor TOpenTypeTag.Create(const Value: string);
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

class operator TOpenTypeTag.Explicit(const Value: TOpenTypeTag): string;
begin
  Result := string(Value.AsTableName);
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

class operator TOpenTypeTag.Implicit(const Value: string): TOpenTypeTag;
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
//      OpenType feature tag helpers
//
//------------------------------------------------------------------------------
function TryParseOpenTypeTag(const ATagStr: string; out ATag: TOpenTypeTag): Boolean;
var
  i: Integer;
  Ch: Word;
begin
  ATag.AsCardinal := 0;
  if (Length(ATagStr) <> 4) then
    Exit(False);

  for i := 1 to 4 do
  begin
    Ch := Ord(ATagStr[i]);
    // OpenType tags consist of 4 printable ASCII characters ($20..$7E)
    if (Ch < $20) or (Ch > $7E) then
      Exit(False);
    ATag.AsTableName[i - 1] := AnsiChar(Ch);
  end;

  Result := True;
end;

function MakeFontFeature(const ATag: TOpenTypeTag; AValue: Cardinal): TTextFontFeature;
begin
  Result.Tag := ATag;
  Result.Value := AValue;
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
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

end.
