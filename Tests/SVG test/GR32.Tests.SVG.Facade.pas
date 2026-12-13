unit GR32.Tests.SVG.Facade;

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
 * The Original Code is Graphics32
 *
 * The Initial Developer of the Original Code is
 * Anders Melander <anders@melander.dk>
 *
 * Portions created by the Initial Developer are Copyright (C) 2008-2026
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$I GR32.inc}

uses
{$IFDEF FPC}
  fpcunit, testregistry,
{$ELSE}
  TestFramework,
{$ENDIF}
  SysUtils, Classes;

type
  TTestSvgFacade = class(TTestCase)
  published
    procedure TestSvgDocumentLoadAndDraw;
    procedure TestSvgImageFormatAdapter;
    procedure TestCanLoadFromStreamValidSvg;
    procedure TestCanLoadFromStreamInvalidAndNonSvg;
    procedure TestCanLoadFromStreamScanLimitAndChunkBoundaries;
  end;

implementation

uses
  GR32,
  GR32.SVG,
  GR32.ImageFormats,
  GR32.ImageFormats.SVG;

{ TTestSvgFacade }

procedure TTestSvgFacade.TestSvgDocumentLoadAndDraw;
var
  doc: TSvgDocument;
  bmp: TBitmap32;
const
  xmlStr = '<svg width="200" height="100" viewBox="0 0 200 100">' +
           '  <rect x="0" y="0" width="200" height="100" fill="blue"/>' +
           '</svg>';
begin

  doc := TSvgDocument.Create;
  try
    doc.LoadFromText(xmlStr);
    Check(doc.Root <> nil, 'Root should not be nil');
    CheckEquals(200.0, doc.Width.Value, 1E-4);
    CheckEquals(100.0, doc.Height.Value, 1E-4);

    bmp := TBitmap32.Create;
    try
      bmp.SetSize(200, 100);
      doc.Draw(bmp);
      CheckEquals(clBlue32, bmp.Pixel[100, 50], 'Center pixel should be rendered blue');
    finally
      bmp.Free;
    end;
  finally
    doc.Free;
  end;
end;

procedure TTestSvgFacade.TestSvgImageFormatAdapter;
var
  stream: TStringStream;
  bmp: TBitmap32;
const
  xmlStr = '<svg width="100" height="100">' +
           '  <rect x="0" y="0" width="100" height="100" fill="green"/>' +
           '</svg>';
begin

  stream := TStringStream.Create(xmlStr);
  try
    bmp := TBitmap32.Create;
    try
      bmp.LoadFromStream(stream);
      CheckEquals(clGreen32, bmp.Pixel[50, 50], 'Loaded bitmap center pixel should be green');
    finally
      bmp.Free;
    end;
  finally
    stream.Free;
  end;
end;

procedure TTestSvgFacade.TestCanLoadFromStreamValidSvg;

  function CanLoadRaw(const AData: RawByteString; AStartPos: Int64 = 0): Boolean;
  var
    Stream: TMemoryStream;
    Reader: IImageFormatReader;
  begin
    Stream := TMemoryStream.Create;
    try
      if Length(AData) > 0 then
        Stream.WriteBuffer(AData[1], Length(AData));
      Stream.Position := AStartPos;
      Reader := TImageFormatAdapterSVG.Create;
      Result := Reader.CanLoadFromStream(Stream);
      CheckEquals(AStartPos, Stream.Position, 'Stream position must be restored after CanLoadFromStream');
    finally
      Stream.Free;
    end;
  end;

var
  Utf8Bom: RawByteString;
begin
  Utf8Bom := AnsiChar($EF) + AnsiChar($BB) + AnsiChar($BF);
  CheckTrue(CanLoadRaw('<svg width="10" height="10"></svg>'), 'Simple <svg ...>');
  CheckTrue(CanLoadRaw('<svg/>'), 'Minimal self-closing <svg/>');
  CheckTrue(CanLoadRaw('<svg></svg>'), 'Minimal <svg></svg>');
  CheckTrue(CanLoadRaw('<SVG width="10"/>'), 'Case-insensitive <SVG>');
  CheckTrue(CanLoadRaw('<svg:svg xmlns:svg="http://www.w3.org/2000/svg"/>'), 'Namespaced <svg:svg>');
  CheckTrue(CanLoadRaw('   '#9#10#13'<svg/>'), 'Leading XML whitespace');
  CheckTrue(CanLoadRaw(Utf8Bom + '<svg/>'), 'UTF-8 BOM before <svg/>');
  CheckTrue(CanLoadRaw(Utf8Bom + '<?xml version="1.0" encoding="UTF-8"?>' +
    '<!-- comment with -- dashes and <notatag> --->' +
    '<?xml-stylesheet type="text/css" href="style.css"?>' +
    '<!DOCTYPE svg PUBLIC "-//W3C//DTD SVG 1.1//EN" "http://www.w3.org/Graphics/SVG/1.1/DTD/svg11.dtd" [' +
    '  <!ENTITY test "value with > and ] inside quotes">' +
    ']>' +
    '  <svg width="10" height="10"/>'), 'Full XML prolog with BOM, PI, comment, and DOCTYPE subset');
  CheckTrue(CanLoadRaw('PREFIXDATA<svg/>', 10), 'Non-zero initial stream position');
end;

procedure TTestSvgFacade.TestCanLoadFromStreamInvalidAndNonSvg;

  function CanLoadRaw(const AData: RawByteString; AStartPos: Int64 = 0): Boolean;
  var
    Stream: TMemoryStream;
    Reader: IImageFormatReader;
  begin
    Stream := TMemoryStream.Create;
    try
      if Length(AData) > 0 then
        Stream.WriteBuffer(AData[1], Length(AData));
      Stream.Position := AStartPos;
      Reader := TImageFormatAdapterSVG.Create;
      Result := Reader.CanLoadFromStream(Stream);
      CheckEquals(AStartPos, Stream.Position, 'Stream position must be restored after CanLoadFromStream');
    finally
      Stream.Free;
    end;
  end;

var
  Reader: IImageFormatReader;
begin
  Reader := TImageFormatAdapterSVG.Create;
  CheckFalse(Reader.CanLoadFromStream(nil), 'nil stream');
  CheckFalse(CanLoadRaw(''), 'Empty stream');
  CheckFalse(CanLoadRaw('   '#10#13), 'Whitespace-only stream');
  CheckFalse(CanLoadRaw('<?xml version="1.0"?><html></html>'), 'Valid XML but not SVG');
  CheckFalse(CanLoadRaw('<?xml version="1.0"?><root><svg/></root>'), 'Nested <svg> under non-svg root');
  CheckFalse(CanLoadRaw('<svga/>'), 'Tag name prefix match <svga>');
  CheckFalse(CanLoadRaw('<svg2/>'), 'Tag name <svg2>');
  CheckFalse(CanLoadRaw('<svg:rect/>'), 'Namespaced non-svg element');
  CheckFalse(CanLoadRaw('<svg:/>'), 'Empty local name after colon');
  CheckFalse(CanLoadRaw('<:svg/>'), 'Leading colon in tag name');
  CheckFalse(CanLoadRaw('<a::svg/>'), 'Double colon in tag name');
  CheckFalse(CanLoadRaw('<svg/invalid>'), 'Invalid slash inside <svg> tag');
  CheckFalse(CanLoadRaw('<svg'), 'Truncated <svg without delimiter');
  CheckFalse(CanLoadRaw('</svg>'), 'Closing tag in prolog');
  CheckFalse(CanLoadRaw('<!-- unclosed comment <svg/>'), 'Unclosed comment');
  CheckFalse(CanLoadRaw('<!-- nul'#0'byte --><svg/>'), 'NUL byte inside comment');
  CheckFalse(CanLoadRaw('<!invalid><svg/>'), 'Unsupported markup declaration');
  CheckFalse(CanLoadRaw('<??><svg/>'), 'Empty PI name');
  CheckFalse(CanLoadRaw('plain text <svg/>'), 'Non-whitespace text before root element');
  CheckFalse(CanLoadRaw(RawByteString(AnsiChar($EF) + AnsiChar($BB) + AnsiChar($00)) + RawByteString('<svg/>')), 'Corrupted UTF-8 BOM');
  CheckFalse(CanLoadRaw(RawByteString(AnsiChar($89)) + RawByteString('PNG'#$0D#$0A#$1A#$0A'some png data')), 'PNG header');
  CheckFalse(CanLoadRaw(#$00#$00#$01#$00'ico data'), 'ICO header starting with NUL');
end;

procedure TTestSvgFacade.TestCanLoadFromStreamScanLimitAndChunkBoundaries;

  function MakeCommentSvg(ACommentBodyLen: Integer): RawByteString;
  var
    Body: RawByteString;
  begin
    SetLength(Body, ACommentBodyLen);
    if ACommentBodyLen > 0 then
      FillChar(Body[1], ACommentBodyLen, Ord('x'));
    Result := '<?xml version="1.0"?><!--' + Body + '--><svg width="10" height="10"/>';
  end;

  function CanLoadRaw(const AData: RawByteString): Boolean;
  var
    Stream: TMemoryStream;
    Reader: IImageFormatReader;
  begin
    Stream := TMemoryStream.Create;
    try
      if Length(AData) > 0 then
        Stream.WriteBuffer(AData[1], Length(AData));
      Stream.Position := 0;
      Reader := TImageFormatAdapterSVG.Create;
      Result := Reader.CanLoadFromStream(Stream);
      CheckEquals(0, Stream.Position, 'Stream position must be restored');
    finally
      Stream.Free;
    end;
  end;

var
  SavedLimit: Integer;
  Data: RawByteString;
  Offset: Integer;
begin
  SavedLimit := TImageFormatAdapterSVG.ScanLimit;
  try
    CheckEquals(TImageFormatAdapterSVG.DefaultScanLimit, SavedLimit, 'Default ScanLimit should be 4096');

    // 2000-byte comment header fits within default 4096 limit
    CheckTrue(CanLoadRaw(MakeCommentSvg(2000)), '2000-byte comment should succeed with default limit');

    // 10000-byte comment header exceeds default 4096 limit
    Data := MakeCommentSvg(10000);
    CheckFalse(CanLoadRaw(Data), '10000-byte comment should fail with default 4096 limit');

    // ScanLimit = -1 (no limit)
    TImageFormatAdapterSVG.ScanLimit := -1;
    CheckTrue(CanLoadRaw(Data), '10000-byte comment should succeed with ScanLimit = -1');

    // ScanLimit = 0 (no limit)
    TImageFormatAdapterSVG.ScanLimit := 0;
    CheckTrue(CanLoadRaw(Data), '10000-byte comment should succeed with ScanLimit = 0');

    // Explicit large limit
    TImageFormatAdapterSVG.ScanLimit := 16384;
    CheckTrue(CanLoadRaw(Data), '10000-byte comment should succeed with ScanLimit = 16384');

    // Explicit small limit (< 4096)
    TImageFormatAdapterSVG.ScanLimit := 100;
    CheckFalse(CanLoadRaw(MakeCommentSvg(200)), '200-byte comment should fail with ScanLimit = 100');
    CheckTrue(CanLoadRaw(MakeCommentSvg(50)), '50-byte comment should succeed with ScanLimit = 100');

    // Test tokens split right across the 4096-byte chunk boundary
    TImageFormatAdapterSVG.ScanLimit := 8192;
    for Offset := -6 to 6 do
    begin
      // Positions '<svg' and '-->' across byte 4096
      Data := MakeCommentSvg(4096 - Length('<?xml version="1.0"?><!--') - Length('-->') + Offset);
      CheckTrue(CanLoadRaw(Data), Format('Chunk boundary split at offset %d should succeed', [Offset]));
    end;
  finally
    TImageFormatAdapterSVG.ScanLimit := SavedLimit;
  end;
end;

initialization
{$IFDEF FPC}
  RegisterTest('', TTestSvgFacade.Suite);
{$ELSE}
  RegisterTest(TTestSvgFacade.Suite);
{$ENDIF}

end.
