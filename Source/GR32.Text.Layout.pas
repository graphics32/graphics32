unit GR32.Text.Layout;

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
 * Portions created by the Initial Developer are Copyright (C) 2025
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

// Define DEBUG_TEXT_CHAR to store characters as a "Char" in addition to the Unicode
// codepoint. This makes it easier to see what a glyphstring contains during debug.
{-$define DEBUG_TEXT_CHAR}

uses
  Character,
  GR32,
  GR32_Paths,
  GR32.Text.Types,
  GR32.Text.FontFace;

//------------------------------------------------------------------------------
//
//      TTextBreakCategory (re-exported from GR32.Text.Types)
//
//------------------------------------------------------------------------------
type
  TTextBreakCategory = GR32.Text.Types.TTextBreakCategory;


//------------------------------------------------------------------------------
//
//      TTextParagraph
//
//------------------------------------------------------------------------------
// Represents a single paragraph.
//------------------------------------------------------------------------------
type
  TTextParagraph = record
  private
    function GetLastIndex: integer; {$ifdef UseInlining}inline;{$endif}

  public
    ParagraphIndex: integer;    // Index in paragraph list before word wrap
    StartIndex: integer;        // Index in text string of first character in paragraph/line
    Count: integer;             // Number of characters in paragraph/line
    Width: Single;              // Width, in pixels, of line
    IsParagraph: boolean;       // Specifies if line terminates a paragraph

    property LastIndex: integer read GetLastIndex;
  end;

  PTextParagraph = ^TTextParagraph;

  TTextParagraphs = TArray<TTextParagraph>;


//------------------------------------------------------------------------------
//
//      TTextCharacter
//
//------------------------------------------------------------------------------
// Represents a single UCS4 character.
//------------------------------------------------------------------------------
type
  TTextCharacter = record
{$ifdef DEBUG_TEXT_CHAR}
    Char: Char;
{$endif DEBUG_TEXT_CHAR}
    CodePoint: Cardinal;
    GlyphID: Cardinal;
    UnicodeCategory: TUnicodeCategory;
    BreakCategory: TTextBreakCategory;
    Metrics: TGlyphMetrics32;
  end;

  TTextCharacterString = TArray<TTextCharacter>;


//------------------------------------------------------------------------------
//
//      TParagraphSlice / TShapedLine
//
//------------------------------------------------------------------------------
// Represents a logical UTF-16 paragraph slice and a shaped, wrapped display line
// operating on clusters and positioned glyphs.
//------------------------------------------------------------------------------
type
  TParagraphSlice = record
    Text: UnicodeString;        // Normalized UTF-16 paragraph text
    IsParagraph: Boolean;       // True if terminated by a paragraph break
  end;

  TParagraphSlices = TArray<TParagraphSlice>;

  TShapedLine = record
  private
    function GetLastCluster: Integer; {$ifdef UseInlining}inline;{$endif}
  public
    ParagraphIndex: Integer;    // Index in paragraph list before word wrap
    StartCluster: Integer;      // First cluster index in Run.Clusters
    ClusterCount: Integer;      // Number of clusters on this line
    Run: TShapedGlyphRun32;     // Shaped glyph run for this line
    Width: Single;              // Measured width of line in pixels
    IsParagraph: Boolean;       // Specifies if line terminates a paragraph

    property LastCluster: Integer read GetLastCluster;
  end;

  PShapedLine = ^TShapedLine;
  TShapedLines = TArray<TShapedLine>;


//------------------------------------------------------------------------------
//
//      LayoutEngine
//
//------------------------------------------------------------------------------
// The text layout engine
//------------------------------------------------------------------------------
type
  LayoutEngine = record

    //------------------------------------------------------------------------------
    //
    //      TextToParagraphs
    //
    //------------------------------------------------------------------------------
    // Convert a string to a list of paragraphs containing codepoint strings.
    //------------------------------------------------------------------------------
    class function TextToParagraphs(const AText: string; var AParagraphs: TTextParagraphs; const TextLayout: TTextLayout): TTextCharacterString; static;


    //------------------------------------------------------------------------------
    //
    //      GetGlyphMetrics
    //
    //------------------------------------------------------------------------------
    // Populate a codepoint string with character widths.
    //------------------------------------------------------------------------------
    class procedure GetGlyphMetrics(var AText: TTextCharacterString; const AFontFace: IFontFace32); static;


    //------------------------------------------------------------------------------
    //
    //      BreakParagraph
    //
    //------------------------------------------------------------------------------
    // Applies line breaking to a single paragraph so no line exceeds the specified
    // max line width.
    // The lines of the broken paragraph is appended to the paragraph list.
    // LineCount specifies the number of entries in the list both before and after.
    //------------------------------------------------------------------------------
    class procedure BreakParagraph(const AText: TTextCharacterString; const AParagraph: TTextParagraph; AMaxWidth: Single;
      var AParagraphs: TTextParagraphs; var ALineCount: integer; const ATextLayout: TTextLayout); static;

    //------------------------------------------------------------------------------
    //
    //      BreakParagraphs
    //
    //------------------------------------------------------------------------------
    // Apply line breaking to a list of paragraphs so no line exceeds the specified
    // max line width.
    //------------------------------------------------------------------------------
    class function BreakParagraphs(const AText: TTextCharacterString; const AParagraphs: TTextParagraphs; AMaxWidth: Single; const ATextLayout: TTextLayout): TTextParagraphs; static;


    //------------------------------------------------------------------------------
    //
    //      ApplyKerning
    //
    //------------------------------------------------------------------------------
    // Applies kerning to a codepoint string.
    //------------------------------------------------------------------------------
    class procedure ApplyKerning(const FontFace: IFontFace32; var TextCharacterString: TTextCharacterString); static;


    //------------------------------------------------------------------------------
    //
    //      SplitParagraphs
    //
    //------------------------------------------------------------------------------
    // Normalizes AText to UTF-16 and splits it into logical paragraph slices.
    //------------------------------------------------------------------------------
    class function SplitParagraphs(const AText: string; const ATextLayout: TTextLayout): TParagraphSlices; static;


    //------------------------------------------------------------------------------
    //
    //      TextToPath
    //
    //------------------------------------------------------------------------------
    // Layout text and return as a polygon path.
    //------------------------------------------------------------------------------
    class procedure TextToPath(const AFontFace: IFontFace32; APath: TCustomPath; var ARect: TFloatRect; const AText: string; ATextLayout: TTextLayout); overload; static;
    class procedure TextToPath(const AFontFace: IFontFace32; const AShaper: ITextShaper32; APath: TCustomPath; var ARect: TFloatRect; const AText: string; ATextLayout: TTextLayout); overload; static;

  end;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
{$ifdef UseInlining}
  Types,
{$endif}
  Math,
  GR32.Text.Unicode;


//------------------------------------------------------------------------------
// FPC compatibility
//------------------------------------------------------------------------------
{$ifndef FPC}

function DoGetUnicodeCategory(ACodePoint: Cardinal) : TUnicodeCategory; overload; {$ifdef UseInlining}inline;{$endif}
begin
  // TODO : Verify that this calls the UCS4Char overload
  Result := Char(ACodePoint).GetUnicodeCategory;
end;

function DoGetUnicodeCategory(AChar: char) : TUnicodeCategory; overload; {$ifdef UseInlining}inline;{$endif}
begin
  Result := AChar.GetUnicodeCategory;
end;

{$else}

function DoGetUnicodeCategory(ACodePoint: Cardinal) : TUnicodeCategory; overload; {$ifdef UseInlining}inline;{$endif}
begin
  Result := TCharacter.GetUnicodeCategory(UnicodeChar(ACodePoint));
end;

function DoGetUnicodeCategory(AChar: UnicodeChar) : TUnicodeCategory; overload; {$ifdef UseInlining}inline;{$endif}
begin
  Result := TCharacter.GetUnicodeCategory(AChar);
end;

{$endif}


//------------------------------------------------------------------------------
//
//      TextToParagraphs
//
//------------------------------------------------------------------------------
class function LayoutEngine.TextToParagraphs(const AText: string; var AParagraphs: TTextParagraphs; const TextLayout: TTextLayout): TTextCharacterString;

  procedure TextToSingleLine;
  var
    TextIndex: integer;
    Count: integer;
    CodePoint: TCodePoint;
    PrevCodePoint: TCodePoint;
    RawCodePoint: TCodePoint;
  begin
    Count := 0;
    TextIndex := 1;
    PrevCodePoint := 0;


    while (TextIndex <= Length(AText)) do
    begin

      // UTF16 to UCS4 conversion
      RawCodePoint := Graphics32Unicode.UTF16ToUTF32(AText, TextIndex);
      CodePoint := RawCodePoint;
      Result[Count].UnicodeCategory := DoGetUnicodeCategory(CodePoint);

{$ifdef DEBUG_TEXT_CHAR}
      Result[Count].Char := Char(CodePoint);
{$endif DEBUG_TEXT_CHAR}

      case RawCodePoint of

        $000A: // End of Line
          if (PrevCodePoint <> $000D) then
          begin
            PrevCodePoint := RawCodePoint;
            CodePoint := 32;
          end else
          begin
            PrevCodePoint := 0;
            continue;
          end;

        $000D: // Carriage Return
          if (PrevCodePoint <> $000A) then
          begin
            PrevCodePoint := RawCodePoint;
            CodePoint := 32;
          end else
          begin
            PrevCodePoint := 0;
            continue;
          end;

      else
        PrevCodePoint := RawCodePoint;

        case Result[Count].UnicodeCategory of

          TUnicodeCategory.ucControl:
            // Ignore control characters
            continue;

          TUnicodeCategory.ucLineSeparator,
          TUnicodeCategory.ucParagraphSeparator:
            CodePoint := 32;

        end;

      end;

      Result[Count].CodePoint := CodePoint;
      Result[Count].Metrics.Valid := False;
      Result[Count].BreakCategory := TextBreakNoBreak;

      Inc(Count);
      Inc(AParagraphs[0].Count);

    end;

    // Trim array
    SetLength(Result, Count);

  end;

  procedure TextToMultiLine;
  var
    TextIndex: integer;
    Count: integer;
    ParagraphIndex: integer;
    ParagraphCount: integer;
    CodePoint: TCodePoint;
    PrevCodePoint: TCodePoint;
    TrimWhitespace: boolean;
    SquashedLast: boolean;
  const
    // Map line break according to LineBreakIsParagraph setting
    LineBreakCategory: array[boolean] of TTextBreakCategory =
      (TextBreakLine, TextBreakParagraph);
  begin
    Count := 0;
    TextIndex := 1;
    CodePoint := 0;

    ParaGraphIndex := 0;
    ParagraphCount := 0;
    TrimWhitespace := TextLayout.RemoveLeadingSpace;
    SquashedLast := False;

    while (TextIndex <= Length(AText)) do
    begin

      // PrevCodePoint is used to handle mixed CR, LF, and CR/LF
      PrevCodePoint := CodePoint;

      // UTF16 to UCS4 conversion
      CodePoint := Graphics32Unicode.UTF16ToUTF32(AText, TextIndex);
      Result[Count].UnicodeCategory := DoGetUnicodeCategory(CodePoint);

{$ifdef DEBUG_TEXT_CHAR}
      Result[Count].Char := Char(CodePoint);
{$endif DEBUG_TEXT_CHAR}

      // Determine break category
      case CodePoint of

        $000A: // End of Line
            if (PrevCodePoint = $000D) and (not SquashedLast) then
            begin
              // Treat CR/FL as CR
              CodePoint := $000A;
              SquashedLast := True;
              continue;
            end else
            if (TextLayout.DoubleLineBreakIsParagraph) and (Result[Count].BreakCategory = TextBreakLine) and
              ((PrevCodePoint = $000A) or (PrevCodePoint = $000D)) then
            begin
              // Change break category from Line to Paragraph
              Result[Count].BreakCategory := TextBreakParagraph;
              AParagraphs[ParagraphIndex-1].IsParagraph := True;
              SquashedLast := False;
              continue;
            end else
              Result[Count].BreakCategory := LineBreakCategory[TextLayout.LineBreakIsParagraph];

        $000D: // Carriage Return
            if (PrevCodePoint = $000A) and (not SquashedLast) then
            begin
              // Treat LF/CR as LF
              CodePoint := $000D;
              SquashedLast := True;
              continue;
            end else
            if (TextLayout.DoubleLineBreakIsParagraph) and (Result[Count].BreakCategory = TextBreakLine) and
              ((PrevCodePoint = $000A) or (PrevCodePoint = $000D)) then
            begin
              // Change break category from Line to Paragraph
              Result[Count].BreakCategory := TextBreakParagraph;
              AParagraphs[ParagraphIndex-1].IsParagraph := True;
              SquashedLast := False;
              continue;
            end else
              Result[Count].BreakCategory := LineBreakCategory[TextLayout.LineBreakIsParagraph];

        $00A0, // No-break space
        $2007, // Figure space
        $202F, // Narrow no-break space
        $2060, // Word joiner (zero width no-break space)
        $FEFF: // Zero width no-break space
          Result[Count].BreakCategory := TextBreakNoBreak;

      else

        case Result[Count].UnicodeCategory of

          TUnicodeCategory.ucControl:
            // Ignore control characters
            continue;

          TUnicodeCategory.ucLineSeparator:
            Result[Count].BreakCategory := TextBreakLine;

          TUnicodeCategory.ucParagraphSeparator:
            Result[Count].BreakCategory := TextBreakParagraph;

          TUnicodeCategory.ucSpaceSeparator:
            // The "Space Separator" category contains both breakable and non-breakable
            // spaces but we handle the non-breakable above.
            Result[Count].BreakCategory := TextBreakBreakable;

        else
          Result[Count].BreakCategory := TextBreakNoBreak;
        end;

      end;

      SquashedLast := False;

      Result[Count].CodePoint := CodePoint;
      Result[Count].Metrics.Valid := False;

      case Result[Count].BreakCategory of
        TextBreakNoBreak:
          begin
            TrimWhitespace := False;
          end;

        TextBreakBreakable:
          begin
            if (TrimWhitespace) then
              // Ignore char
              continue;
          end;

        TextBreakLine,
        TextBreakParagraph:
          begin
            // Adjust type of current paragraph
            AParagraphs[ParagraphIndex].IsParagraph := (Result[Count].BreakCategory = TextBreakParagraph);

            // Start new paragraph
            Inc(ParagraphIndex);

            if (ParagraphIndex >= ParagraphCount) then
            begin
              Inc(ParagraphCount);
              if (ParagraphCount > Length(AParagraphs)) then
                SetLength(AParagraphs, ParagraphCount * 2);
            end;

            AParagraphs[ParagraphIndex].ParagraphIndex := ParagraphIndex;
            AParagraphs[ParagraphIndex].StartIndex := Count; // Index in codepoints, not in source string!
            AParagraphs[ParagraphIndex].Count := 0;
            AParagraphs[ParagraphIndex].IsParagraph := True;

            // Trim whitespace after break
            TrimWhitespace := TextLayout.RemoveLeadingSpace;

            // Do not store break char
            continue;
          end;
      end;

      if (ParagraphIndex >= ParagraphCount) then
      begin
        Inc(ParagraphCount);
        if (ParagraphCount > Length(AParagraphs)) then
          SetLength(AParagraphs, ParagraphCount * 2);
      end;

      Inc(Count);
      Inc(AParagraphs[ParagraphIndex].Count);

    end;

    // Trim arrays
    SetLength(Result, Count);
    SetLength(AParagraphs, ParagraphCount);
  end;

begin

  // Preallocate storage
  SetLength(Result, Length(AText));
  SetLength(AParagraphs, 1);

  AParagraphs[0].ParagraphIndex := 0;
  AParagraphs[0].StartIndex := 0;
  AParagraphs[0].Count := 0;
  AParagraphs[0].IsParagraph := True;

  (*
  ** Short-circuit single-line; No need to handle breaking.
  ** Single-line path is much faster than the multi-line path.
  *)
  if (TextLayout.SingleLine) then
    TextToSingleLine
  else
    TextToMultiLine;
end;


//------------------------------------------------------------------------------
//
//      GetGlyphMetrics
//
//------------------------------------------------------------------------------
class procedure LayoutEngine.GetGlyphMetrics(var AText: TTextCharacterString; const AFontFace: IFontFace32);
var
  i: integer;
begin
  for i := 0 to High(AText) do
  begin
    AText[i].GlyphID := AFontFace.GetGlyphID(AText[i].CodePoint);
    if (not AFontFace.GetGlyphMetrics(AText[i].GlyphID, AText[i].Metrics)) then
      AText[i].Metrics := Default(TGlyphMetrics32);
  end;
end;


//------------------------------------------------------------------------------
//
//      BreakParagraphs
//
//------------------------------------------------------------------------------
class procedure LayoutEngine.BreakParagraph(const AText: TTextCharacterString; const AParagraph: TTextParagraph; AMaxWidth: Single;
  var AParagraphs: TTextParagraphs; var ALineCount: integer; const ATextLayout: TTextLayout);
var
  Index: integer;
  Count: integer;
  Width: Single;
  Paragraph: PTextParagraph;
  BacktrackedCount: integer;
  n: integer;
  LeftSideBearing, RightSideBearing: Single;
begin
  Assert(ALineCount <= Length(AParagraphs));

  if (ALineCount > High(AParagraphs)) then
  begin
    if (ALineCount = 0) then
      // Single line is the most common; Optimize for that.
      SetLength(AParagraphs, 1)
    else
      SetLength(AParagraphs, Length(AParagraphs) * 2);
  end;

  // Current index in paragraph
  Index := AParagraph.StartIndex;

  // Remaining characters in paragraph
  Count := AParagraph.Count;

  Paragraph := @AParagraphs[ALineCount];

  Paragraph.ParagraphIndex := AParagraph.ParagraphIndex;
  Paragraph.StartIndex := AParagraph.StartIndex;
  Paragraph.Count := 0;
  Paragraph.IsParagraph := False;
  Width := 0;

  while (Count > 0) do
  begin

    Assert(AText[Index].Metrics.Valid);

    (* This was an attempt at implementing MinInterWordSpaceFactor;
       The idea was that if we start with all the spaces tracked tighter then
       we have a wider range of adjustment since we can only make the spaces
       tracking loser when justifying.
       However, since tracking tighter can affect where the line is broken,
       and we do not rewrap when we adjust the line, this will not work.

    if (ATextLayout.AlignmentHorizontal = TextAlignHorJustify) and (AText[Index].BreakCategory = TextBreakBreakable) then
      AdvanceX := AdvanceX * ATextLayout.MinInterWordSpaceFactor;
    *)

    // Note: We theoretically handle negative AdvanceWidthX which shouldn't really
    // occur since none of the glyphs should be unresolved combiners.

    Width := Width + AText[Index].Metrics.AdvanceX;

    if (ATextLayout.TrimSideBearings) then
    begin
      LeftSideBearing := AText[Index].Metrics.LeftSideBearing;
      RightSideBearing := AText[Index].Metrics.RightSideBearing;
    end else
    begin
      LeftSideBearing := 0;
      RightSideBearing := 0;
    end;

    // Skip left-side-bearing of first character on line
    if (Paragraph.Count = 0) then
      Width := Width - LeftSideBearing;

    // First char is mandatory. Otherwise, if the first character exceeds the limit, we will end
    // up in an endless loop trying to break the same character again and again.
    if (Paragraph.Count > 0) and (Width - RightSideBearing > AMaxWidth) then
    begin
      // Width exceeded; Step backward until we find a break opportunity.
      // If there is none, before we reach the start of the line, just break
      // unconditionally at the current position.
      BacktrackedCount := 0;
      n := 1;
      while (n < Paragraph.Count) do
      begin
        if (AText[Index-n].BreakCategory = TextBreakBreakable) then
        begin
          // Line can be broken here; Terminate line and start a new one.
          BacktrackedCount := n;
          break;
        end;

        Inc(n);
      end;

      Assert((BacktrackedCount = 0) or (BacktrackedCount < Paragraph.Count));

      // Give back what we backtracked
      Dec(Paragraph.Count, BacktrackedCount);
      Dec(Index, BacktrackedCount);
      Inc(Count, BacktrackedCount);

      // Trim trailing whitespace (i.e. the inter-word spacing we just broke on)
      n := Paragraph.StartIndex + Paragraph.Count - 1;
      while (Paragraph.Count > 0) and (AText[n].UnicodeCategory = TUnicodeCategory.ucSpaceSeparator) do
      begin
        Dec(Paragraph.Count);
        Dec(n);
      end;

      // Trim leading whitespace on next line
      while (Count > 0) and (AText[Index].UnicodeCategory = TUnicodeCategory.ucSpaceSeparator) do
      begin
        Inc(Index);
        Dec(Count);
      end;

      // Move on to next line
      Inc(ALineCount);
      if (ALineCount > High(AParagraphs)) then
        SetLength(AParagraphs, Length(AParagraphs) * 2);
      Paragraph := @AParagraphs[ALineCount];
      Paragraph.ParagraphIndex := AParagraph.ParagraphIndex;
      Paragraph.StartIndex := Index;
      Paragraph.Count := 0;
      Width := 0;

    end else
    begin
      Inc(Paragraph.Count);

      Inc(Index);
      Dec(Count);
    end;

  end;

  // Mark the last line with the paragraph type of the source paragraph
  AParagraphs[ALineCount].IsParagraph := AParagraph.IsParagraph;

  Inc(ALineCount);

end;


//------------------------------------------------------------------------------
//
//      BreakParagraphs
//
//------------------------------------------------------------------------------
class function LayoutEngine.BreakParagraphs(const AText: TTextCharacterString; const AParagraphs: TTextParagraphs; AMaxWidth: Single; const ATextLayout: TTextLayout): TTextParagraphs;
var
  LineCount: integer;
  Paragraph: integer;
begin
  // Preallocate to reduce reallocation
  SetLength(Result, Length(AParagraphs));

  // Actual number of elements in result
  LineCount := 0;

  for Paragraph := 0 to High(AParagraphs) do
    BreakParagraph(AText, AParagraphs[Paragraph], AMaxWidth, Result, LineCount, ATextLayout);

  SetLength(Result, LineCount);
end;


//------------------------------------------------------------------------------
//
//      Shaped cluster helpers
//
//------------------------------------------------------------------------------
function GetClusterLSB(const AFontFace: IFontFace32; const ARun: TShapedGlyphRun32; AClusterIndex: Integer): Single;
var
  Cluster: TTextClusterInfo32;
  g: Integer;
  Glyph: TShapedGlyph32;
  Metrics: TGlyphMetrics32;
  PenX: Single;
  MinInkLeft: Single;
  InkLeft: Single;
  HasInk: Boolean;
begin
  Cluster := ARun.Clusters[AClusterIndex];
  PenX := 0.0;
  MinInkLeft := 0.0;
  HasInk := False;

  for g := Cluster.GlyphIndex to Cluster.GlyphIndex + Cluster.GlyphCount - 1 do
  begin
    Glyph := ARun.Glyphs[g];
    if AFontFace.GetGlyphMetrics(Glyph.GlyphID, Metrics) and Metrics.Valid and (Metrics.Width > 0.0) then
    begin
      InkLeft := PenX + Glyph.AdvanceOffset + Metrics.OffsetX;
      if (not HasInk) or (InkLeft < MinInkLeft) then
      begin
        MinInkLeft := InkLeft;
        HasInk := True;
      end;
    end;
    PenX := PenX + Glyph.AdvanceX;
  end;

  if HasInk then
    Result := MinInkLeft
  else
    Result := 0.0;
end;

function GetClusterRSB(const AFontFace: IFontFace32; const ARun: TShapedGlyphRun32; AClusterIndex: Integer): Single;
var
  Cluster: TTextClusterInfo32;
  g: Integer;
  Glyph: TShapedGlyph32;
  Metrics: TGlyphMetrics32;
  PenX: Single;
  MaxInkRight: Single;
  InkRight: Single;
  HasInk: Boolean;
begin
  Cluster := ARun.Clusters[AClusterIndex];
  PenX := 0.0;
  MaxInkRight := 0.0;
  HasInk := False;

  for g := Cluster.GlyphIndex to Cluster.GlyphIndex + Cluster.GlyphCount - 1 do
  begin
    Glyph := ARun.Glyphs[g];
    if AFontFace.GetGlyphMetrics(Glyph.GlyphID, Metrics) and Metrics.Valid and (Metrics.Width > 0.0) then
    begin
      InkRight := PenX + Glyph.AdvanceOffset + Metrics.OffsetX + Metrics.Width;
      if (not HasInk) or (InkRight > MaxInkRight) then
      begin
        MaxInkRight := InkRight;
        HasInk := True;
      end;
    end;
    PenX := PenX + Glyph.AdvanceX;
  end;

  if HasInk then
    Result := PenX - MaxInkRight
  else
    Result := PenX;
end;

procedure FinalizeShapedLineRun(const AFontFace: IFontFace32; const AShaper: ITextShaper32; const AParagraphText: UnicodeString;
  const ATextLayout: TTextLayout; var ALine: TShapedLine; ANeedsReshape: Boolean);
var
  StartUTF16, EndUTF16, SliceLen: Integer;
  LastClusterRec: TTextClusterInfo32;
  ReshapedRun: TShapedGlyphRun32;
begin
  if (not ANeedsReshape) or (ALine.ClusterCount <= 0) then
    Exit;

  // Map cluster range back to 1-based UTF-16 slice in AParagraphText
  StartUTF16 := ALine.Run.Clusters[ALine.StartCluster].TextIndex + 1;
  LastClusterRec := ALine.Run.Clusters[ALine.LastCluster];
  EndUTF16 := LastClusterRec.TextIndex + LastClusterRec.TextLength;
  SliceLen := EndUTF16 - StartUTF16 + 1;

  if (SliceLen > 0) and AShaper.ShapeText(AFontFace, AParagraphText, StartUTF16, SliceLen, ATextLayout, ReshapedRun) then
  begin
    ALine.Run := ReshapedRun;
    ALine.StartCluster := 0;
    ALine.ClusterCount := Length(ReshapedRun.Clusters);
  end;
end;


//------------------------------------------------------------------------------
//
//      SplitParagraphs
//
//------------------------------------------------------------------------------
class function LayoutEngine.SplitParagraphs(const AText: string; const ATextLayout: TTextLayout): TParagraphSlices;
var
  TextUTF16: UnicodeString;
  Buffer: UnicodeString;
  BufLen: Integer;

  procedure AppendCodePoint(ACodePoint: TCodePoint);
  var
    Surrogate: Cardinal;
  begin
    if (ACodePoint <= Graphics32Unicode.MaximumUCS2) then
    begin
      Inc(BufLen);
      if (BufLen > Length(Buffer)) then
        SetLength(Buffer, BufLen * 2);
      Buffer[BufLen] := WideChar(ACodePoint);
    end else
    if (ACodePoint <= Graphics32Unicode.MaximumUTF16) then
    begin
      Surrogate := ACodePoint - $10000;
      Inc(BufLen, 2);
      if (BufLen > Length(Buffer)) then
        SetLength(Buffer, BufLen * 2);
      Buffer[BufLen - 1] := WideChar((Surrogate shr 10) or Graphics32Unicode.MinHighSurrogate);
      Buffer[BufLen] := WideChar((Surrogate and $03FF) or Graphics32Unicode.MinLowSurrogate);
    end;
  end;

  procedure SplitSingleLine;
  var
    TextIndex: Integer;
    RawCodePoint: TCodePoint;
    CodePoint: TCodePoint;
    PrevCodePoint: TCodePoint;
    Category: TUnicodeCategory;
  begin
    SetLength(Result, 1);
    SetLength(Buffer, Length(TextUTF16));
    BufLen := 0;
    TextIndex := 1;
    PrevCodePoint := 0;

    while (TextIndex <= Length(TextUTF16)) do
    begin
      RawCodePoint := Graphics32Unicode.UTF16ToUTF32(TextUTF16, TextIndex);
      CodePoint := RawCodePoint;
      Category := DoGetUnicodeCategory(CodePoint);

      case RawCodePoint of
        $000A: // LF
          if (PrevCodePoint <> $000D) then
          begin
            PrevCodePoint := RawCodePoint;
            CodePoint := 32;
          end else
          begin
            PrevCodePoint := 0;
            continue;
          end;

        $000D: // CR
          if (PrevCodePoint <> $000A) then
          begin
            PrevCodePoint := RawCodePoint;
            CodePoint := 32;
          end else
          begin
            PrevCodePoint := 0;
            continue;
          end;
      else
        PrevCodePoint := RawCodePoint;
        case Category of
          TUnicodeCategory.ucControl:
            continue;

          TUnicodeCategory.ucLineSeparator,
          TUnicodeCategory.ucParagraphSeparator:
            CodePoint := 32;
        end;
      end;

      AppendCodePoint(CodePoint);
    end;

    SetLength(Buffer, BufLen);
    Result[0].Text := Buffer;
    Result[0].IsParagraph := True;
  end;

  procedure SplitMultiLine;
  var
    TextIndex: Integer;
    ParagraphCount: Integer;
    CodePoint: TCodePoint;
    PrevCodePoint: TCodePoint;
    LastBreak: TTextBreakCategory;
    Category: TUnicodeCategory;
    BreakCat: TTextBreakCategory;
    TrimWhitespace: Boolean;
    SquashedLast: Boolean;

    procedure FlushParagraph(AIsParagraph: Boolean);
    begin
      if (ParagraphCount >= Length(Result)) then
      begin
        if (Length(Result) = 0) then
          SetLength(Result, 4)
        else
          SetLength(Result, Length(Result) * 2);
      end;
      SetLength(Buffer, BufLen);
      Result[ParagraphCount].Text := Buffer;
      Result[ParagraphCount].IsParagraph := AIsParagraph;
      Inc(ParagraphCount);

      Buffer := '';
      BufLen := 0;
    end;

  const
    LineBreakCategory: array[Boolean] of TTextBreakCategory = (TextBreakLine, TextBreakParagraph);
  begin
    SetLength(Result, 0);
    ParagraphCount := 0;
    Buffer := '';
    BufLen := 0;
    TextIndex := 1;
    CodePoint := 0;
    LastBreak := TextBreakUnknown;
    TrimWhitespace := ATextLayout.RemoveLeadingSpace;
    SquashedLast := False;

    while (TextIndex <= Length(TextUTF16)) do
    begin
      PrevCodePoint := CodePoint;
      CodePoint := Graphics32Unicode.UTF16ToUTF32(TextUTF16, TextIndex);
      Category := DoGetUnicodeCategory(CodePoint);

      case CodePoint of
        $000A: // LF
          if (PrevCodePoint = $000D) and (not SquashedLast) then
          begin
            SquashedLast := True;
            continue;
          end else
          if (ATextLayout.DoubleLineBreakIsParagraph) and (LastBreak = TextBreakLine) and
             ((PrevCodePoint = $000A) or (PrevCodePoint = $000D)) then
          begin
            LastBreak := TextBreakParagraph;
            if (ParagraphCount > 0) then
              Result[ParagraphCount - 1].IsParagraph := True;
            SquashedLast := False;
            continue;
          end else
            BreakCat := LineBreakCategory[ATextLayout.LineBreakIsParagraph];

        $000D: // CR
          if (PrevCodePoint = $000A) and (not SquashedLast) then
          begin
            SquashedLast := True;
            continue;
          end else
          if (ATextLayout.DoubleLineBreakIsParagraph) and (LastBreak = TextBreakLine) and
             ((PrevCodePoint = $000A) or (PrevCodePoint = $000D)) then
          begin
            LastBreak := TextBreakParagraph;
            if (ParagraphCount > 0) then
              Result[ParagraphCount - 1].IsParagraph := True;
            SquashedLast := False;
            continue;
          end else
            BreakCat := LineBreakCategory[ATextLayout.LineBreakIsParagraph];

        $00A0, // No-break space
        $2007, // Figure space
        $202F, // Narrow no-break space
        $2060, // Word joiner
        $FEFF: // Zero width no-break space
          BreakCat := TextBreakNoBreak;
      else
        case Category of
          TUnicodeCategory.ucControl:
            continue;

          TUnicodeCategory.ucLineSeparator:
            BreakCat := TextBreakLine;

          TUnicodeCategory.ucParagraphSeparator:
            BreakCat := TextBreakParagraph;

          TUnicodeCategory.ucSpaceSeparator:
            BreakCat := TextBreakBreakable;
        else
          BreakCat := TextBreakNoBreak;
        end;
      end;

      SquashedLast := False;
      LastBreak := BreakCat;

      case BreakCat of
        TextBreakNoBreak:
          begin
            TrimWhitespace := False;
            AppendCodePoint(CodePoint);
          end;

        TextBreakBreakable:
          begin
            if (not TrimWhitespace) then
              AppendCodePoint(CodePoint);
          end;

        TextBreakLine,
        TextBreakParagraph:
          begin
            FlushParagraph(BreakCat = TextBreakParagraph);
            TrimWhitespace := ATextLayout.RemoveLeadingSpace;
          end;
      end;
    end;

    // Emit final paragraph if we collected characters or had an explicit trailing break
    if (BufLen > 0) or (ParagraphCount > 0) then
      FlushParagraph(True);

    SetLength(Result, ParagraphCount);
  end;

begin
  TextUTF16 := Graphics32Unicode.ToUTF16(AText);

  if (ATextLayout.SingleLine) then
    SplitSingleLine
  else
    SplitMultiLine;
end;


//------------------------------------------------------------------------------
//
//      BreakShapedParagraph
//
//------------------------------------------------------------------------------
procedure BreakShapedParagraph(const AFontFace: IFontFace32; const AShaper: ITextShaper32; const AParagraphText: UnicodeString;
  const ARun: TShapedGlyphRun32; AParagraphIndex: Integer; AIsParagraph: Boolean; AMaxWidth: Single; var ALines: TShapedLines;
  var ALineCount: Integer; const ATextLayout: TTextLayout);
var
  ClusterIdx: Integer;
  Remaining: Integer;
  Width: Single;
  Line: PShapedLine;
  BacktrackedCount: Integer;
  n: Integer;
  LeftSideBearing, RightSideBearing: Single;
  LineNeedsReshape: Boolean;
  BreakUnsafe: Boolean;

  procedure EnsureLineCapacity;
  begin
    if (ALineCount > High(ALines)) then
    begin
      if (ALineCount = 0) then
        SetLength(ALines, 1)
      else
        SetLength(ALines, Length(ALines) * 2);
    end;
  end;

begin
  EnsureLineCapacity;

  Line := @ALines[ALineCount];
  Line.ParagraphIndex := AParagraphIndex;
  Line.StartCluster := 0;
  Line.ClusterCount := 0;
  Line.Run := ARun;
  Line.Width := 0.0;
  Line.IsParagraph := False;

  ClusterIdx := 0;
  Remaining := Length(ARun.Clusters);
  Width := 0.0;
  LineNeedsReshape := False;

  while (Remaining > 0) do
  begin
    Width := Width + ARun.Clusters[ClusterIdx].AdvanceX;
    // RTL text
    // Measuring is always done in logical order since the text of the current wrap
    // must be processed before the next one's, but without order it's not possibe
    // to visually determine first and last clustets, the trimming should
    // applied after computing and reordering the wrap.
    if (ATextLayout.TrimSideBearings) then
    begin
      if (Line.ClusterCount = 0) then
      begin
        LeftSideBearing := GetClusterLSB(AFontFace, ARun, ClusterIdx);
        Width := Width - LeftSideBearing;
      end;
      RightSideBearing := GetClusterRSB(AFontFace, ARun, ClusterIdx);
    end else
      RightSideBearing := 0.0;

    // First cluster on a line is mandatory to prevent infinite loops
    if (Line.ClusterCount > 0) and (Width - RightSideBearing > AMaxWidth) then
    begin
      // Search backward for a breakable cluster
      BacktrackedCount := 0;
      n := 1;
      while (n < Line.ClusterCount) do
      begin
        if (ARun.Clusters[ClusterIdx - n].BreakCategory = TextBreakBreakable) then
        begin
          BacktrackedCount := n;
          Break;
        end;
        Inc(n);
      end;

      // Return backtracked clusters to remaining stream
      Dec(Line.ClusterCount, BacktrackedCount);
      Dec(ClusterIdx, BacktrackedCount);
      Inc(Remaining, BacktrackedCount);

      // Check whether the break occurred at an unsafe-to-break boundary
      BreakUnsafe := False;
      if (ClusterIdx <= High(ARun.Clusters)) and ARun.Clusters[ClusterIdx].UnsafeToBreak then
        BreakUnsafe := True;
      if (Line.ClusterCount > 0) and ARun.Clusters[Line.LastCluster].UnsafeToBreak then
        BreakUnsafe := True;

      // Trim trailing whitespace clusters on current line
      n := Line.LastCluster;
      while (Line.ClusterCount > 0) and ARun.Clusters[n].IsWhitespace do
      begin
        Dec(Line.ClusterCount);
        Dec(n);
      end;

      // Re-shape finalized line if either start or end boundary was unsafe to break
      FinalizeShapedLineRun(AFontFace, AShaper, AParagraphText, ATextLayout, Line^, LineNeedsReshape or BreakUnsafe);

      // Trim leading whitespace clusters on next line
      while (Remaining > 0) and ARun.Clusters[ClusterIdx].IsWhitespace do
      begin
        Inc(ClusterIdx);
        Dec(Remaining);
      end;

      // Move to next line
      Inc(ALineCount);
      EnsureLineCapacity;
      Line := @ALines[ALineCount];
      Line.ParagraphIndex := AParagraphIndex;
      Line.StartCluster := ClusterIdx;
      Line.ClusterCount := 0;
      Line.Run := ARun;
      Line.Width := 0.0;
      Line.IsParagraph := False;
      Width := 0.0;
      LineNeedsReshape := BreakUnsafe or ((Remaining > 0) and ARun.Clusters[ClusterIdx].UnsafeToBreak);
    end else
    begin
      Inc(Line.ClusterCount);
      Inc(ClusterIdx);
      Dec(Remaining);
    end;
  end;

  FinalizeShapedLineRun(AFontFace, AShaper, AParagraphText, ATextLayout, Line^, LineNeedsReshape);
  ALines[ALineCount].IsParagraph := AIsParagraph;
  Inc(ALineCount);
end;

function VisualToLogical(const AShapedSpans: TArray<TShapedSpan>): TArray<Integer>;
const MAX_LEVEL = 32;
var
  Count, i, HiLevel, LowOdd: Integer;
  tmp, level, next, last: integer;
  state: boolean;
begin
  Count := Length(AShapedSpans);
  if Count = 0 then
    Exit(nil);
  SetLength(Result, Count);
  HiLevel := 0;
  LowOdd := MAX_LEVEL;

  for i := 0 to Count - 1 do
  with AShapedSpans[i] do
  begin
    Result[i] := i;
    if spanLevel > HiLevel then
      HiLevel := spanLevel;
    if Odd(spanLevel) and (spanLevel < LowOdd) then
      LowOdd := spanLevel;
  end;

  if LowOdd = MAX_LEVEL then
    Exit(nil);

  for level := HiLevel downto LowOdd do
  begin
    i := 0;
    while i < Count do
    begin
      state := (AShapedSpans[i].spanLevel >= level);
      next := i + 1;
      while (next < Count) and ((AShapedSpans[next].spanLevel >= level) = state) do
        Inc(next);

      if state then
      begin
         last := next - 1;
         while i < last do
         begin
           tmp := Result[i];
           Result[i] := Result[last];
           Result[last] := tmp;
           Inc(i);
           Dec(last);
         end;
      end;
      i := next;
    end;
  end;
end;

procedure ApplyOrder(var ARun: TShapedGlyphRun32);
var
  NewOutClusters: TTextClusters32;
  I, j, c, last: integer;
  V2LOrder: TArray<Integer>;
begin
    V2LOrder := VisualToLogical(ARun.RunsDir);
    if V2LOrder = nil then
       Exit;
    Setlength(NewOutClusters, Length(ARun.Clusters));
    c := 0;
    for i := 0 to Length(ARun.RunsDir)-1 do
    with ARun.RunsDir[V2LOrder[i]] do
    begin
        last := (spanStart + spanLength)-1;
        if spanIsRtl then
         for j := 0 to spanLength-1 do
             NewOutClusters[c+j] := ARun.Clusters[last-j]
        else
          for j := 0 to spanLength-1  do
             NewOutClusters[c+j] := ARun.Clusters[spanStart+j];
        inc(c, spanLength);
    end;
    ARun.Clusters := NewOutClusters;
end;
//------------------------------------------------------------------------------
//
//      TextToPath
//
//------------------------------------------------------------------------------
class procedure LayoutEngine.TextToPath(const AFontFace: IFontFace32; APath: TCustomPath; var ARect: TFloatRect; const AText: string; ATextLayout: TTextLayout);
var
  Shaper: ITextShaper32;
begin
  Shaper := TNominalTextShaper32.Create;
  TextToPath(AFontFace, Shaper, APath, ARect, AText, ATextLayout);
end;

class procedure LayoutEngine.TextToPath(const AFontFace: IFontFace32; const AShaper: ITextShaper32; APath: TCustomPath; var ARect: TFloatRect; const AText: string; ATextLayout: TTextLayout);
var
  FontFaceMetrics: TFontFaceMetrics32;
  TextPath: TFlattenedPath;
  Paragraphs: TParagraphSlices;
  Lines: TShapedLines;
  LineCount: Integer;
  ShapedRun: TShapedGlyphRun32;
  i, c, g: Integer;
  Skip: Boolean;
  X, Y, XMin, XMax, Height: Single;
  ClipRect: TFloatRect;
  OwnedPath: TFlattenedPath;
  GlyphMetrics: TGlyphMetrics32;
  SpaceWidth: Single;
  JustificationSpace: Single;
  InterWordSpaceFactor: Single;
  InterCharSpace: Single;
  LineAdvanceY: Single;
  ParagraphAdvanceY: Single;
  LineIndex: Integer;
  Line: PShapedLine;
  Cluster: TTextClusterInfo32;
  Glyph: TShapedGlyph32;
  ClusterAdvanceX: Single;
  ClusterLSB: Single;
  LastWidth: Single;
  AlignmentHorizontal: TTextAlignmentHorizontal;
  InterCharCount: Integer;
  ParagraphCount: Integer;
  Shaper: ITextShaper32;
const
  OneHalf: Single = 0.5; // Typed constant to avoid Double/Extended
begin

  (*
  ** Parameter validation
  *)
  if ((ATextLayout.AlignmentHorizontal <> TextAlignHorCenter) and (ARect.Left = ARect.Right)) or
    ((ATextLayout.AlignmentVertical <> TextAlignVerCenter) and (ARect.Top = ARect.Bottom)) then
    exit; // No room for anything; Nothing to do

  if (ARect.Left > ARect.Right) or (ARect.Top > ARect.Bottom) then
    exit; // Negative rect not allowed

  if (ATextLayout.SingleLine) then
  begin
    // Disallow horizontal justification with single-line
    if (ATextLayout.AlignmentHorizontal = TextAlignHorJustify) then
      ATextLayout.AlignmentHorizontal := TextAlignHorLeft;

    // Disallow wordwrap with single-line
    ATextLayout.WordWrap := False;
  end;

  if (AShaper <> nil) then
    Shaper := AShaper
  else
    Shaper := TNominalTextShaper32.Create;


  (*
  ** Normalize to UTF-16 and split into paragraphs
  *)
  Paragraphs := LayoutEngine.SplitParagraphs(AText, ATextLayout);


  (*
  ** Get font metrics
  *)
  AFontFace.GetFontFaceMetrics(ATextLayout, FontFaceMetrics);


  (*
  ** Shape each paragraph and apply word wrapping
  *)
  SetLength(Lines, Length(Paragraphs));
  LineCount := 0;

  for i := 0 to High(Paragraphs) do
  begin
    if (Length(Paragraphs[i].Text) > 0) then
      Shaper.ShapeText(AFontFace, Paragraphs[i].Text, 1, Length(Paragraphs[i].Text), ATextLayout, ShapedRun)
    else
    begin
      ShapedRun := Default(TShapedGlyphRun32);
      ShapedRun.FontFace := AFontFace;
    end;

    if (ATextLayout.WordWrap) then
      BreakShapedParagraph(AFontFace, Shaper, Paragraphs[i].Text, ShapedRun, i,
        Paragraphs[i].IsParagraph, ARect.Width, Lines, LineCount, ATextLayout)
    else
    begin
      if (LineCount > High(Lines)) then
        SetLength(Lines, Max(1, Length(Lines) * 2));
      Lines[LineCount].ParagraphIndex := i;
      Lines[LineCount].StartCluster := 0;
      Lines[LineCount].ClusterCount := Length(ShapedRun.Clusters);
      Lines[LineCount].Run := ShapedRun;
      Lines[LineCount].Width := 0.0;
      Lines[LineCount].IsParagraph := Paragraphs[i].IsParagraph;
      Inc(LineCount);
    end;
  end;

  SetLength(Lines, LineCount);
  Paragraphs := nil;


  OwnedPath := nil;
  try

    (*
    ** Setup output outline buffer
    *)
    if (APath <> nil) then
    begin

      if (APath is TFlattenedPath) then
      begin
        TextPath := TFlattenedPath(APath);
        // Issue 401: Do not clear path; It may already contain data
        // TextPath.Clear;
      end else
      begin
        OwnedPath := TFlattenedPath.Create;
        TextPath := OwnedPath;
      end

    end else
      TextPath := nil;


    // We want the returned rect to reflect the theoretical bounds
    // of the layout, not what we actually rendered.
    // Therefore we need to use a separate rect for clipping.
    ClipRect := ARect;

    (*
    ** Calculate vertical offsets
    *)
    // We know the number of lines so we can calculate the vertical size and
    // from that the vertical offset.
    // The vertical height of a line is Ascent + Descent = Height
    // The vertical space between lines is LineGap
    //
    // Total height of all lines, for Count > 0, is:
    //
    //   Count * (Ascent + Descent + LineGap) - LineGap = Count * (Height + LineGap) - LineGap
    //
    LineAdvanceY := FontFaceMetrics.Height + FontFaceMetrics.LineGap;
    ParagraphAdvanceY := LineAdvanceY;

    if (Length(Lines) > 0) then
    begin
      LineAdvanceY := LineAdvanceY * ATextLayout.InterLineFactor;
      ParagraphAdvanceY := ParagraphAdvanceY * ATextLayout.InterParagraphFactor;

      Height := Length(Lines) * LineAdvanceY - FontFaceMetrics.LineGap * ATextLayout.InterLineFactor;

      // If line- and paragraph-spacing differs then we need to first
      // count the number of paragraphs and adjust the height according
      // to the difference in line- and paragraph spacing
      ParagraphCount := 0;
      if (LineAdvanceY <> ParagraphAdvanceY) then
      begin
        // Note that the last line is always a paragraph but we treat it as a line.
        for i := 0 to High(Lines)-1 do
          if (Lines[i].IsParagraph) then
            Inc(ParagraphCount);

        if (ParagraphCount > 0) then
          Height := Height + ParagraphCount * (ParagraphAdvanceY - LineAdvanceY);
      end;
    end else
      Height := 0;

    case ATextLayout.AlignmentVertical of
      TextAlignVerTop:
        begin
          Y := ARect.Top;
          ARect.Bottom := ARect.Top + Height;
        end;

      TextAlignVerCenter:
        begin
          Y := ARect.Top + (ARect.Height - Height) * OneHalf;
          ARect.Top := Y;
          ARect.Bottom := Y + Height;
        end;

      TextAlignVerBottom:
        begin
          Y := ARect.Bottom - Height;
          ARect.Top := Y;
        end;

    else
      Y := 0; // Kills compiler warning
    end;

    GR32.IntersectRect(ClipRect, ClipRect, ARect);


    // Start at baseline
    Y := Y + FontFaceMetrics.Ascent;

    // Max line width can't be easily precalculated because of
    // justification, clipping, etc. (and it's easier to just
    // find it inside the loop).
    XMin := ARect.Right;
    XMax := ARect.Left;

    (*
    ** Align and output each line
    *)
    for LineIndex := 0 to High(Lines) do
    begin
      //For RTL text
      ApplyOrder(Lines[LineIndex].Run);
      // Advance vertically to next line
      // (Keep this here, at the top, so "continue" doesn't break everything :-)
      if (LineIndex > 0) then
      begin
        if (Lines[LineIndex-1].IsParagraph) then
          Y := Y + ParagraphAdvanceY
        else
          Y := Y + LineAdvanceY;
      end;


      if (ATextLayout.ClipLayout) then
      begin
        // Clip top (remember Y is baseline)
        if (ATextLayout.AlignmentVertical in [TextAlignVerBottom, TextAlignVerCenter]) and
           (Y - FontFaceMetrics.Ascent < ClipRect.Top-0.01) then // -0.01 to handle rounding errors
          continue;

        // Clip bottom (remember Descent is negative)
        if (ATextLayout.AlignmentVertical in [TextAlignVerTop, TextAlignVerCenter]) and
           (Y - FontFaceMetrics.Descent > ClipRect.Bottom+0.01) then // +0.01 to handle rounding errors
          break;
      end;

      Line := @Lines[LineIndex];

      // Calculate line width if we need it
      Line.Width := 0.0;
      if (ATextLayout.AlignmentHorizontal <> TextAlignHorLeft) and (Line.ClusterCount > 0) then
      begin
        for c := Line.StartCluster to Line.LastCluster do
          Line.Width := Line.Width + Line.Run.Clusters[c].AdvanceX;

        // Remove leftmost LSB and rightmost RSB
        if (ATextLayout.TrimSideBearings) then
        begin
          Line.Width := Line.Width - GetClusterLSB(AFontFace, Line.Run, Line.StartCluster);
          Line.Width := Line.Width - GetClusterRSB(AFontFace, Line.Run, Line.LastCluster);
        end;
      end;


      (*
      ** Horizontal alignment
      *)
      AlignmentHorizontal := ATextLayout.AlignmentHorizontal;

      if (AlignmentHorizontal = TextAlignHorJustify) then
      begin

        // For horizontal justification we apply an alignment override to the last line of the paragraph
        if (LineIndex = High(Lines)) or (Line.ParagraphIndex <> Lines[LineIndex+1].ParagraphIndex) then
        begin
          case ATextLayout.AlignmentHorizontalLastLine of
            TextAlignHorLastStart:
              // Start alignment relies on LTR/RTL but for now we only support LTR
              AlignmentHorizontal := TextAlignHorLeft;

            TextAlignHorLastCenter:
              AlignmentHorizontal := TextAlignHorCenter;

            TextAlignHorLastJustify:
              AlignmentHorizontal := TextAlignHorJustify;
          end;
        end;

      end;

      case AlignmentHorizontal of
        TextAlignHorLeft:
          X := ARect.Left;

        TextAlignHorCenter:
          X := ARect.Left + (ARect.Width - Line.Width) * OneHalf;

        TextAlignHorRight:
          X := ARect.Right - Line.Width;

        TextAlignHorJustify:
          X := ARect.Left;
      else
        X := 0.0; // Kills compiler warning
      end;


      (*
      ** Calculate horizontal justification factors (cluster-aware)
      *)
      InterWordSpaceFactor := 1.0;
      InterCharSpace := 0.0;

      if (AlignmentHorizontal = TextAlignHorJustify) and (Line.ClusterCount > 0) then
      begin
        // Count white-space, interchar spaces, and total white-space width
        SpaceWidth := 0.0;
        InterCharCount := 0;
        for c := Line.StartCluster to Line.LastCluster do
        begin
          if Line.Run.Clusters[c].IsWhitespace then
            SpaceWidth := SpaceWidth + Line.Run.Clusters[c].AdvanceX
          else
          if (c > Line.StartCluster) and (not Line.Run.Clusters[c - 1].IsWhitespace) then
            Inc(InterCharCount);
        end;

        JustificationSpace := ARect.Width - Line.Width + SpaceWidth;

        // Interword spacing
        if (SpaceWidth > 0.0) then
        begin
          // Ratio between desired space width and current space width
          InterWordSpaceFactor := JustificationSpace / SpaceWidth;

          // Limit interword spacing
          if (InterWordSpaceFactor > ATextLayout.MaxInterWordSpaceFactor) then
            InterWordSpaceFactor := ATextLayout.MaxInterWordSpaceFactor
          else
          if (InterWordSpaceFactor < ATextLayout.MinInterWordSpaceFactor) then
            InterWordSpaceFactor := ATextLayout.MinInterWordSpaceFactor;

          JustificationSpace := JustificationSpace - SpaceWidth * InterWordSpaceFactor;
        end;

        // Interchar spacing (between non-whitespace clusters only)
        if (InterCharCount > 0) and (ATextLayout.MaxInterCharSpaceFactor > 0.0) then
        begin

          // Remaining width not handled by interword spacing
          if (JustificationSpace > 0.0) then
          begin
            // How much extra space per cluster pair?
            InterCharSpace := JustificationSpace / InterCharCount;

            // Limit interchar spacing
            if (InterCharSpace > FontFaceMetrics.EMSpaceWidth * ATextLayout.MaxInterCharSpaceFactor) then
              InterCharSpace := FontFaceMetrics.EMSpaceWidth * ATextLayout.MaxInterCharSpaceFactor
            else
            if (InterCharSpace < 0.0) then
              InterCharSpace := 0.0;

            JustificationSpace := JustificationSpace - InterCharCount * InterCharSpace;
          end else
            InterCharSpace := 0.0;

        end;

        // If we can't justify then we might as well not try as it just makes the line
        // look bad.
        if (JustificationSpace > FontFaceMetrics.EMSpaceWidth * 0.01) then // Allow rounding errors
        begin
          InterWordSpaceFactor := 1.0;
          InterCharSpace := 0.0;
        end;
      end;

      // Batch whole line APath construction so we can be sure that the APath isn't rendered
      // while we're still building it.
      if (TextPath <> nil) then
        TextPath.BeginUpdate;

      // Remove LSB from first cluster so it aligns against the margin
      if (Line.ClusterCount > 0) then
      begin
        if (X < XMin) then
          XMin := X;

        if (ATextLayout.TrimSideBearings) then
          X := X - GetClusterLSB(AFontFace, Line.Run, Line.StartCluster);
      end;

      for c := Line.StartCluster to Line.LastCluster do
      begin
        Cluster := Line.Run.Clusters[c];
        ClusterAdvanceX := Cluster.AdvanceX;

        // Apply horizontal justification
        if (AlignmentHorizontal = TextAlignHorJustify) then
        begin
          if Cluster.IsWhitespace then
            ClusterAdvanceX := ClusterAdvanceX * InterWordSpaceFactor
          else
          if (c < Line.LastCluster) and (not Line.Run.Clusters[c + 1].IsWhitespace) then
            ClusterAdvanceX := ClusterAdvanceX + InterCharSpace;
        end;

        if (ATextLayout.ClipLayout) then
        begin
          // Clip to left side
          Skip := (X + ClusterAdvanceX < ClipRect.Left);

          // Clip to right side
          if (ATextLayout.TrimSideBearings) then
          begin
            ClusterLSB := GetClusterLSB(AFontFace, Line.Run, c);
            if (X - ClusterLSB > ClipRect.Right) then
              break;
          end else
          if (X > ClipRect.Right) then
            break;
        end else
          Skip := False;

        (*
        ** Output all shaped glyphs in this cluster
        *)
        if sgfRightOrg in Line.Run.Glyphs[Cluster.GlyphIndex].Flags then
          for g := Cluster.GlyphIndex + Cluster.GlyphCount - 1 downto Cluster.GlyphIndex  do
          begin
            Glyph := Line.Run.Glyphs[g];

            if (not Skip) and (TextPath <> nil) then
              AFontFace.GetGlyphOutline(Glyph.GlyphID, GlyphMetrics, TextPath, X - Glyph.AdvanceOffset, Y - Glyph.AscenderOffset);

            // Advance horizontally to next glyph
            if (AlignmentHorizontal = TextAlignHorJustify) and Cluster.IsWhitespace then
              X := X + Glyph.AdvanceX * InterWordSpaceFactor
            else
              X := X + Glyph.AdvanceX;
          end
        else
          for g := Cluster.GlyphIndex to Cluster.GlyphIndex + Cluster.GlyphCount - 1   do
          begin
            Glyph := Line.Run.Glyphs[g];

            if (not Skip) and (TextPath <> nil) then
              AFontFace.GetGlyphOutline(Glyph.GlyphID, GlyphMetrics, TextPath, X + Glyph.AdvanceOffset, Y - Glyph.AscenderOffset);

            // Advance horizontally to next glyph
            if (AlignmentHorizontal = TextAlignHorJustify) and Cluster.IsWhitespace then
              X := X + Glyph.AdvanceX * InterWordSpaceFactor
            else
              X := X + Glyph.AdvanceX;
          end;

        // Add inter-cluster justification space after the cluster's last glyph
        if (AlignmentHorizontal = TextAlignHorJustify) and
           (not Cluster.IsWhitespace) and
           (c < Line.LastCluster) and
           (not Line.Run.Clusters[c + 1].IsWhitespace) then
          X := X + InterCharSpace;

        // Calculate max X excluding RSB
        if (ATextLayout.TrimSideBearings) then
          LastWidth := X - GetClusterRSB(AFontFace, Line.Run, c)
        else
          LastWidth := X;

        if (LastWidth > XMax) then
          XMax := LastWidth;
      end;


      (*
      ** Output line
      *)
      if (TextPath <> nil) then
        TextPath.EndUpdate;

    end;


    (*
    ** Horizontally adjust returned output rect
    *)
    case ATextLayout.AlignmentHorizontal of

      TextAlignHorLeft,
      TextAlignHorJustify:
        ARect.Right := XMax;

      TextAlignHorCenter:
        begin
          ARect.Left := XMin;
          ARect.Right := XMax;
        end;

      TextAlignHorRight:
        ARect.Left := XMin;

    end;


    (*
    ** Return output buffer
    *)
    if (APath <> nil) and (APath <> TextPath) then
      APath.Assign(TextPath);

  finally
    OwnedPath.Free;
  end;
end;


//------------------------------------------------------------------------------
//
//      ApplyKerning
//
//------------------------------------------------------------------------------
class procedure LayoutEngine.ApplyKerning(const FontFace: IFontFace32; var TextCharacterString: TTextCharacterString);
var
  i: integer;
  First, Second: Cardinal;
  Kerning: Single;
begin
  if (Length(TextCharacterString) < 2) then
    Exit;

  Second := TextCharacterString[0].CodePoint;

  for i := 1 to High(TextCharacterString) do
  begin

    First := Second;
    Second := TextCharacterString[i].CodePoint;

    Kerning := FontFace.GetKerning(First, Second);

    if (Kerning <> 0) then
      TextCharacterString[i-1].Metrics.AdvanceX := TextCharacterString[i-1].Metrics.AdvanceX + Kerning;

  end;
end;

//------------------------------------------------------------------------------
//
//      TTextParagraph
//
//------------------------------------------------------------------------------
function TTextParagraph.GetLastIndex: integer;
begin
  Result := StartIndex + Count - 1;
end;

//------------------------------------------------------------------------------
//
//      TShapedLine
//
//------------------------------------------------------------------------------
function TShapedLine.GetLastCluster: Integer;
begin
  Result := StartCluster + ClusterCount - 1;
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

end.
