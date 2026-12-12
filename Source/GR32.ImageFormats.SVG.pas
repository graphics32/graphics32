unit GR32.ImageFormats.SVG;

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
 * The Original Code is Native SVG Image Format support for Graphics32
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

uses
  Classes,
  GR32,
  GR32.ImageFormats;

type
  TImageFormatAdapterSVG = class(TCustomImageFormat,
    IImageFormatFileInfo,
    IImageFormatReader)
  public const
    DefaultScanLimit = 4096;
  public class var
    // Maximum number of bytes to scan in CanLoadFromStream when searching for the <svg> root element.
    // Values <= 0 mean no limit (scan until the root element is found or invalid XML is encountered).
    ScanLimit: Integer;
  private
    class constructor Create;
  private
    // IImageFormatFileInfo
    function ImageFormatDescription: string;
    function ImageFormatFileTypes: TFileTypes;
  private
    // IImageFormatReader
    function CanLoadFromStream(AStream: TStream): Boolean;
    function LoadFromStream(ADest: TCustomBitmap32; AStream: TStream): Boolean;
  end;

implementation

uses
  Types,
  SysUtils,
  GR32.SVG;

resourcestring
  sImageFormatSVGName = 'Scalable Vector Graphics';

{ TImageFormatAdapterSVG }

class constructor TImageFormatAdapterSVG.Create;
begin
  ScanLimit := DefaultScanLimit;
end;

function TImageFormatAdapterSVG.ImageFormatDescription: string;
begin
  Result := sImageFormatSVGName;
end;

function TImageFormatAdapterSVG.ImageFormatFileTypes: TFileTypes;
begin
  Result := ['svg'];
end;

function TImageFormatAdapterSVG.CanLoadFromStream(AStream: TStream): Boolean;
const
  ChunkSize = 4096;
  DocTypeKeyword: array[0..6] of AnsiChar = 'DOCTYPE';
type
  TScanState = (
    stStart,               // Very first byte (check for optional UTF-8 BOM)
    stBom1,                // Saw $EF, expecting $BB
    stBom2,                // Saw $EF $BB, expecting $BF
    stProlog,              // Between prolog items, expecting XML whitespace or '<'
    stTagOpen,             // Saw '<', expecting '?', '!', or root element name start
    stPINameStart,         // Saw '<?', expecting processing instruction name start
    stPIName,              // Inside processing instruction name
    stPIBody,              // Inside processing instruction body, scanning for '?>'
    stPIEnd,               // Saw '?' inside PI, expecting '>'
    stBang,                // Saw '<!', expecting '-' (comment) or 'D'/'d' (DOCTYPE)
    stCommentOpen,         // Saw '<!-', expecting '-'
    stCommentBody,         // Inside comment, scanning for '-->'
    stCommentDash1,        // Saw '-' inside comment
    stCommentDash2,        // Saw '--' inside comment, expecting '>'
    stDocTypeKeyword,      // Matching 'DOCTYPE'
    stDocTypeAfterKeyword, // Expecting whitespace after 'DOCTYPE'
    stDocTypeBody,         // Inside DOCTYPE declaration, scanning for '>'
    stElementName,         // Scanning root element name (matching 'svg' or '<prefix>:svg')
    stSvgSlash             // Saw '<svg/', expecting '>'
  );

  function IsXmlWhitespace(C: AnsiChar): Boolean;
  begin
    Result := C in [#$09, #$0A, #$0D, #$20];
  end;

  function IsXmlNameStart(C: AnsiChar): Boolean;
  begin
    Result := (C in ['A'..'Z', 'a'..'z', '_', ':']) or (Byte(C) >= $80);
  end;

  function IsXmlNameChar(C: AnsiChar): Boolean;
  begin
    Result := (C in ['A'..'Z', 'a'..'z', '0'..'9', '_', '-', '.', ':']) or (Byte(C) >= $80);
  end;

  function IsSvgLocalName(const AName: array of AnsiChar; ALen: Integer): Boolean;
  begin
    Result := (ALen = 3) and
      (AName[0] in ['s', 'S']) and
      (AName[1] in ['v', 'V']) and
      (AName[2] in ['g', 'G']);
  end;

var
  SavedPos: Int64;
  Limit: Integer;
  TotalRead: Int64;
  ToRead: Integer;
  BytesRead: Integer;
  Buffer: array[0..ChunkSize - 1] of AnsiChar;
  i: Integer;
  C: AnsiChar;
  State: TScanState;
  MatchIndex: Integer;
  QuoteChar: AnsiChar;
  InSubset: Boolean;
  TagNameLen: Integer;
  LocalNameLen: Integer;
  LocalName: array[0..2] of AnsiChar;
begin
  Result := False;
  if (AStream = nil) then
    Exit;

  SavedPos := AStream.Position;
  try
    Limit := ScanLimit;
    TotalRead := 0;
    State := stStart;
    MatchIndex := 0;
    QuoteChar := #0;
    InSubset := False;
    TagNameLen := 0;
    LocalNameLen := 0;

    while True do
    begin
      if (Limit > 0) then
      begin
        if (TotalRead >= Limit) then
          Exit(False);
        if (Limit - TotalRead < ChunkSize) then
          ToRead := Integer(Limit - TotalRead)
        else
          ToRead := ChunkSize;
      end else
        ToRead := ChunkSize;

      BytesRead := AStream.Read(Buffer[0], ToRead);
      if (BytesRead <= 0) then
        Exit(False);

      Inc(TotalRead, BytesRead);

      i := 0;
      while (i < BytesRead) do
      begin
        C := Buffer[i];
        Inc(i);

        case State of
          stStart:
            if (Byte(C) = $EF) then
              State := stBom1
            else
            begin
              State := stProlog;
              Dec(i); // Re-process this byte in stProlog
            end;

          stBom1:
            if (Byte(C) = $BB) then
              State := stBom2
            else
              Exit(False);

          stBom2:
            if (Byte(C) = $BF) then
              State := stProlog
            else
              Exit(False);

          stProlog:
            if (C = '<') then
              State := stTagOpen
            else if not IsXmlWhitespace(C) then
              Exit(False);

          stTagOpen:
            if (C = '?') then
              State := stPINameStart
            else
            if (C = '!') then
              State := stBang
            else
            if IsXmlNameStart(C) and (C <> ':') then
            begin
              // Start of root element tag name
              LocalName[0] := C;
              LocalNameLen := 1;
              TagNameLen := 1;
              State := stElementName;
            end else
              Exit(False);

          stPINameStart:
            if IsXmlNameStart(C) then
              State := stPIName
            else
              Exit(False);

          stPIName:
            if (C = '?') then
              State := stPIEnd
            else
            if IsXmlWhitespace(C) then
              State := stPIBody
            else
            if not IsXmlNameChar(C) then
              Exit(False);

          stPIBody:
            begin
              if (C = '?') then
                State := stPIEnd
              else
              if (C = #0) then
                Exit(False)
              else
              begin
                // Tight inner loop to skip PI content within the current chunk
                while (i < BytesRead) do
                begin
                  C := Buffer[i];
                  if (C = '?') or (C = #0) then
                    Break;
                  Inc(i);
                end;
              end;
            end;

          stPIEnd:
            if (C = '>') then
              State := stProlog
            else
            if (C = '?') then
              // Stay in stPIEnd (handles '??>')
            else
            if (C = #0) then
              Exit(False)
            else
              State := stPIBody;

          stBang:
            if (C = '-') then
              State := stCommentOpen
            else
            if (C = 'D') or (C = 'd') then
            begin
              MatchIndex := 1;
              State := stDocTypeKeyword;
            end else
              Exit(False);

          stCommentOpen:
            if (C = '-') then
              State := stCommentBody
            else
              Exit(False);

          stCommentBody:
            begin
              if (C = '-') then
                State := stCommentDash1
              else
              if (C = #0) then
                Exit(False)
              else
              begin
                // Tight inner loop to skip comment content within the current chunk
                while (i < BytesRead) do
                begin
                  C := Buffer[i];
                  if (C = '-') or (C = #0) then
                    Break;
                  Inc(i);
                end;
              end;
            end;

          stCommentDash1:
            if (C = '-') then
              State := stCommentDash2
            else
            if (C = #0) then
              Exit(False)
            else
              State := stCommentBody;

          stCommentDash2:
            if (C = '>') then
              State := stProlog
            else
            if (C = '-') then
              // Stay in stCommentDash2 (handles '--->')
            else
            if (C = #0) then
              Exit(False)
            else
              State := stCommentBody;

          stDocTypeKeyword:
            if (C = DocTypeKeyword[MatchIndex]) or
               (Byte(C) = Byte(DocTypeKeyword[MatchIndex]) + 32) then
            begin
              Inc(MatchIndex);
              if (MatchIndex = Length(DocTypeKeyword)) then
                State := stDocTypeAfterKeyword;
            end else
              Exit(False);

          stDocTypeAfterKeyword:
            if IsXmlWhitespace(C) then
            begin
              QuoteChar := #0;
              InSubset := False;
              State := stDocTypeBody;
            end else
              Exit(False);

          stDocTypeBody:
            if (C = #0) then
              Exit(False)
            else
            if (QuoteChar <> #0) then
            begin
              if (C = QuoteChar) then
                QuoteChar := #0;
            end else
            if (C in ['"', '''']) then
              QuoteChar := C
            else
            if InSubset then
            begin
              if (C = ']') then
                InSubset := False;
            end else
            if (C = '[') then
              InSubset := True
            else
            if (C = '>') then
              State := stProlog;

          stElementName:
            if (C = ':') then
            begin
              if (LocalNameLen = 0) then
                Exit(False);
              // Namespace prefix separator: reset local name to match '<prefix>:svg'
              LocalNameLen := 0;
              Inc(TagNameLen);
              if (TagNameLen > 255) then
                Exit(False);
            end else
            if IsXmlNameChar(C) then
            begin
              if (LocalNameLen < Length(LocalName)) then
                LocalName[LocalNameLen] := C;
              Inc(LocalNameLen);
              Inc(TagNameLen);
              if (TagNameLen > 255) then
                Exit(False);
            end else
            if IsXmlWhitespace(C) or (C = '>') then
              Exit(IsSvgLocalName(LocalName, LocalNameLen))
            else
            if (C = '/') then
            begin
              if IsSvgLocalName(LocalName, LocalNameLen) then
                State := stSvgSlash
              else
                Exit(False);
            end else
              Exit(False);

          stSvgSlash:
            Exit(C = '>');
        end;
      end;
    end;
  finally
    AStream.Position := SavedPos;
  end;
end;

function TImageFormatAdapterSVG.LoadFromStream(ADest: TCustomBitmap32; AStream: TStream): Boolean;
var
  doc: TSvgDocument;
  w, h: Integer;
begin
  Result := False;
  if (ADest = nil) or (AStream = nil) then
    Exit;

  doc := TSvgDocument.Create;
  try
    doc.LoadFromStream(AStream);
    if doc.Root <> nil then
    begin
      w := Round(doc.Width.ToPixels(800));
      h := Round(doc.Height.ToPixels(600));

      if (w <= 0) and doc.ViewBox.IsValid then
        w := Round(doc.ViewBox.Width);
      if (h <= 0) and doc.ViewBox.IsValid then
        h := Round(doc.ViewBox.Height);

      if w <= 0 then
        w := 800;
      if h <= 0 then
        h := 600;

      ADest.SetSize(w, h);
      doc.Draw(ADest, FloatRect(0, 0, w, h));

      Result := True;
    end;
  finally
    doc.Free;
  end;
end;

var
  ImageFormatHandle: Integer = 0;

initialization
  ImageFormatHandle := ImageFormatManager.RegisterImageFormat(TImageFormatAdapterSVG.Create, ImageFormatPriorityBetter);

finalization
  if ImageFormatHandle <> 0 then
    ImageFormatManager.UnregisterImageFormat(ImageFormatHandle);

end.
