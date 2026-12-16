unit GR32.Tests.Text.Unicode;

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
 * Portions created by the Initial Developer are Copyright (C) 2026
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
  SysUtils,
  GR32.Text.Unicode;

type
  TTestTextUnicode = class(TTestCase)
  published
    procedure TestEmptyString;
    procedure TestAsciiAndBmpRoundTrip;
    procedure TestSurrogatePairsRoundTrip;
    procedure TestMalformedSurrogates;
    procedure TestOutOfRangeCodepoints;
    procedure TestToUTF16;
  end;

implementation

{ TTestTextUnicode }

procedure TTestTextUnicode.TestEmptyString;
var
  CodePoints: TCodePoints;
  Index: Integer;
begin
  CodePoints := Graphics32Unicode.UTF16ToUTF32('');
  CheckEquals(0, Length(CodePoints));
  CheckEquals('', Graphics32Unicode.UTF32ToUTF16(CodePoints));

  Index := 1;
  CheckEquals(Cardinal(0), Graphics32Unicode.UTF16ToUTF32('', Index));
  CheckEquals(1, Index);
end;

procedure TTestTextUnicode.TestAsciiAndBmpRoundTrip;
var
  Source: string;
  CodePoints: TCodePoints;
  RoundTrip: string;
begin
  Source := 'Hello'#$00E9#$20AC#$0416; // ASCII + e-acute + Euro + Cyrillic Zhe
  CodePoints := Graphics32Unicode.UTF16ToUTF32(Source);

  CheckEquals(8, Length(CodePoints));
  CheckEquals(Cardinal(Ord('H')), CodePoints[0]);
  CheckEquals(Cardinal($00E9), CodePoints[5]);
  CheckEquals(Cardinal($20AC), CodePoints[6]);
  CheckEquals(Cardinal($0416), CodePoints[7]);

  RoundTrip := Graphics32Unicode.UTF32ToUTF16(CodePoints);
  CheckEquals(Source, RoundTrip);
end;

procedure TTestTextUnicode.TestSurrogatePairsRoundTrip;
var
  InputCodePoints: TCodePoints;
  Encoded: string;
  Decoded: TCodePoints;
  i: Integer;
begin
  // Mix BMP and supplementary plane codepoints (Math Bold A, Grinning Face, Max UTF-16)
  SetLength(InputCodePoints, 5);
  InputCodePoints[0] := Ord('A');
  InputCodePoints[1] := $1D400; // U+1D400 -> D835 DC00
  InputCodePoints[2] := $1F600; // U+1F600 -> D83D DE00
  InputCodePoints[3] := $10FFFF; // Max valid Unicode codepoint -> DBFF DFFF
  InputCodePoints[4] := Ord('Z');

  Encoded := Graphics32Unicode.UTF32ToUTF16(InputCodePoints);
  // 2 BMP + 3 supplementary pairs = 2 + 6 = 8 UTF-16 code units
  CheckEquals(8, Length(Encoded));

  Decoded := Graphics32Unicode.UTF16ToUTF32(Encoded);
  CheckEquals(Length(InputCodePoints), Length(Decoded));
  for i := 0 to High(InputCodePoints) do
    CheckEquals(InputCodePoints[i], Decoded[i], Format('Codepoint mismatch at index %d', [i]));
end;

procedure TTestTextUnicode.TestMalformedSurrogates;
var
  Text: string;
  CodePoints: TCodePoints;
begin
  // Lone high surrogate followed by ASCII 'A'
  Text := Char($D83D) + 'A';
  CodePoints := Graphics32Unicode.UTF16ToUTF32(Text);
  CheckEquals(2, Length(CodePoints));
  CheckEquals(Cardinal(Graphics32Unicode.cpReplacementCharacter), CodePoints[0]);
  CheckEquals(Cardinal(Ord('A')), CodePoints[1]);

  // Lone high surrogate at end of string
  Text := 'A' + Char($D800);
  CodePoints := Graphics32Unicode.UTF16ToUTF32(Text);
  CheckEquals(2, Length(CodePoints));
  CheckEquals(Cardinal(Ord('A')), CodePoints[0]);
  CheckEquals(Cardinal(Graphics32Unicode.cpReplacementCharacter), CodePoints[1]);
end;

procedure TTestTextUnicode.TestOutOfRangeCodepoints;
var
  CodePoints: TCodePoints;
  Encoded: string;
begin
  // Surrogate codepoints and > U+10FFFF should emit U+FFFD replacement character
  SetLength(CodePoints, 3);
  CodePoints[0] := $D800;
  CodePoints[1] := $DFFF;
  CodePoints[2] := $110000;

  Encoded := Graphics32Unicode.UTF32ToUTF16(CodePoints);
  CheckEquals(3, Length(Encoded));
  CheckEquals(Ord(Graphics32Unicode.UCS4Replacement), Ord(Encoded[1]));
  CheckEquals(Ord(Graphics32Unicode.UCS4Replacement), Ord(Encoded[2]));
  CheckEquals(Ord(Graphics32Unicode.UCS4Replacement), Ord(Encoded[3]));
end;

procedure TTestTextUnicode.TestToUTF16;
var
  S: string;
  U: UnicodeString;
begin
  S := 'Hello'#$00E9#$20AC;
  U := Graphics32Unicode.ToUTF16(S);
  CheckEquals(7, Length(U));
  CheckEquals(Word(Ord('H')), Word(U[1]));
  CheckEquals(Word($00E9), Word(U[6]));
  CheckEquals(Word($20AC), Word(U[7]));

  CheckEquals(0, Length(Graphics32Unicode.ToUTF16('')));
end;

initialization
  RegisterTest(TTestTextUnicode.Suite);

end.
