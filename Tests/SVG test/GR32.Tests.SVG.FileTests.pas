unit GR32.Tests.SVG.FileTests;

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
  SysUtils, Classes, IOUtils, Math,
  IniFiles,
  GR32, GR32.SVG, GR32.ImageFormats.PNG32,
  FileTestFramework;

type
  { Record holding statistical comparison metrics between two bitmaps }
  TBitmapComparisonResult = record
    Match: Boolean;
    TotalPixels: Integer;
    MismatchPixels: Integer;
    MismatchFraction: Double;
    MaxDifference: Byte;
    AverageDifference: Double;
    RMSE: Double;
    ErrorMessage: string;
  end;

  { Comparison utility function that compares two TBitmap32 instances,
    accounting for small rasterization, filtering, and anti-aliasing variations. }
  function CompareBitmaps(const Actual, Expected: TBitmap32;
    TolerancePerChannel: Byte = 16;
    MaxMismatchFraction: Double = 0.05): TBitmapComparisonResult; overload;

  function CompareBitmaps(const Actual, Expected: TBitmap32;
    out ErrorMessage: string;
    TolerancePerChannel: Byte = 16;
    MaxMismatchFraction: Double = 0.05): Boolean; overload;

type
  { Unit test case for rendering SVG files and comparing the output against PNG reference images }
  TSvgCompareFileTest = class(TFileTestCase)
  private class var
    FResultIni: TMemIniFile;
    FHasResults: boolean;
    FFixes: integer;
    FRegressions: integer;
  protected
  public
    class function HandlesFiles(const AFilename: string): Boolean; override;
    procedure ResolveExternalFileHandler(Sender: TObject; const AFilename: string; Stream: TStream; var Allow: boolean);
  published
    procedure TestCompareSvgToPng;
  end;

  { Unit test case for parsing SVG files without errors }
  TSvgParseFileTest = class(TFileTestCase)
  public
    class function HandlesFiles(const AFilename: string): Boolean; override;
  published
    procedure TestParseSvg;
  end;

implementation

uses
  GR32.SVG.Renderer,
  GR32_Blend,
  GR32_PortableNetworkGraphic,
  GR32_PortableNetworkGraphic.Types;

{ CompareBitmaps }

function CompareBitmaps(const Actual, Expected: TBitmap32;
  TolerancePerChannel: Byte;
  MaxMismatchFraction: Double): TBitmapComparisonResult;
var
  PixelCount: Integer;
  ActualPtr, ExpectedPtr: PColor32Entry;
  ColorActual, ColorExpected: TColor32Entry;
  I: Integer;
  DiffA, DiffR, DiffG, DiffB: Integer;
  MaxPixDiff: Integer;
  SumDiffSq: Double;
  TotalDiffSum: Int64;
begin
  // Initialize result structure
  Result.Match := False;
  Result.TotalPixels := 0;
  Result.MismatchPixels := 0;
  Result.MismatchFraction := 0.0;
  Result.MaxDifference := 0;
  Result.AverageDifference := 0.0;
  Result.RMSE := 0.0;
  Result.ErrorMessage := '';

  // Validate that both bitmaps are provided
  if (Actual = nil) or (Expected = nil) then
  begin
    Result.ErrorMessage := 'One or both bitmaps are nil';
    Exit;
  end;

  // Validate that dimensions match
  if (Actual.Width <> Expected.Width) or (Actual.Height <> Expected.Height) then
  begin
    Result.ErrorMessage := Format('Bitmap dimension mismatch: Actual (%dx%d) vs Expected (%dx%d)',
      [Actual.Width, Actual.Height, Expected.Width, Expected.Height]);
    Exit;
  end;

  // Handle empty bitmaps
  PixelCount := Actual.Width * Actual.Height;
  Result.TotalPixels := PixelCount;
  if PixelCount = 0 then
  begin
    Result.Match := True;
    Exit;
  end;

  ActualPtr := PColor32Entry(Actual.Bits);
  ExpectedPtr := PColor32Entry(Expected.Bits);

  SumDiffSq := 0.0;
  TotalDiffSum := 0;

  // Scan through all pixels comparing ARGB color components
  for I := 0 to PixelCount - 1 do
  begin
    ColorActual := ActualPtr^;
    ColorExpected := ExpectedPtr^;

    // Test bitmaps often have alpha=0, RGB<>0, while GR32 bitmaps mostly have
    // RGB=0 when alpha=0.
    // We test the premultiplied color to work around this. If they match, then
    // we asssume that the unpremultiplied are okay as well.
    PremultiplyMem(@ColorActual, 1);
    PremultiplyMem(@ColorExpected, 1);

    DiffA := Abs(Integer(ColorActual.A) - Integer(ColorExpected.A));
    DiffR := Abs(Integer(ColorActual.R) - Integer(ColorExpected.R));
    DiffG := Abs(Integer(ColorActual.G) - Integer(ColorExpected.G));
    DiffB := Abs(Integer(ColorActual.B) - Integer(ColorExpected.B));

    MaxPixDiff := Max(Max(DiffA, DiffR), Max(DiffG, DiffB));
    if MaxPixDiff > Result.MaxDifference then
      Result.MaxDifference := MaxPixDiff;

    TotalDiffSum := TotalDiffSum + DiffA + DiffR + DiffG + DiffB;
    SumDiffSq := SumDiffSq + Sqr(DiffA) + Sqr(DiffR) + Sqr(DiffG) + Sqr(DiffB);

    // If any channel difference exceeds the tolerated threshold, count as mismatch
    if (DiffA > TolerancePerChannel) or
       (DiffR > TolerancePerChannel) or
       (DiffG > TolerancePerChannel) or
       (DiffB > TolerancePerChannel) then
    begin
      Inc(Result.MismatchPixels);
    end;

    Inc(ActualPtr);
    Inc(ExpectedPtr);
  end;

  Result.MismatchFraction := Result.MismatchPixels / PixelCount;
  Result.AverageDifference := TotalDiffSum / (PixelCount * 4.0);
  Result.RMSE := Sqrt(SumDiffSq / (PixelCount * 4.0));

  // Determine whether the image matches within accepted tolerance thresholds
  if Result.MismatchFraction <= MaxMismatchFraction then
    Result.Match := True
  else
    Result.ErrorMessage := Format(
      'Image mismatch exceeds tolerance: %.2f%% pixels differ (limit: %.2f%%), ' +
      'MaxDiff=%d (threshold: %d), RMSE=%.2f, AvgDiff=%.2f',
      [Result.MismatchFraction * 100.0, MaxMismatchFraction * 100.0,
       Result.MaxDifference, TolerancePerChannel, Result.RMSE, Result.AverageDifference]);
end;

function CompareBitmaps(const Actual, Expected: TBitmap32;
  out ErrorMessage: string;
  TolerancePerChannel: Byte;
  MaxMismatchFraction: Double): Boolean;
var
  CompRes: TBitmapComparisonResult;
begin
  CompRes := CompareBitmaps(Actual, Expected, TolerancePerChannel, MaxMismatchFraction);
  ErrorMessage := CompRes.ErrorMessage;
  Result := CompRes.Match;
end;

{ TSvgCompareFileTest }

class function TSvgCompareFileTest.HandlesFiles(const AFilename: string): Boolean;
begin
  // Only process .svg files
  Result := SameText(TPath.GetExtension(AFilename), '.svg');
end;

procedure TSvgCompareFileTest.ResolveExternalFileHandler(Sender: TObject; const AFilename: string; Stream: TStream;
  var Allow: boolean);
var
  FileType: string;
  DocumentFolder: string;
  ExternalFilename: string;
  FileStream: TFileStream;
begin
  FileType := TPath.GetExtension(AFilename);

  // Block 'svgz' so we avoid the exception in TPicture.LoadFromStream
  if (FileType = '.svgz') then
  begin
    Allow := False;
    exit;
  end;

  DocumentFolder := TPath.GetDirectoryName(TestFilename);
  DocumentFolder := TPath.Combine(TPath.GetDirectoryName(ParamStr(0)), DocumentFolder);
  ExternalFilename := TPath.Combine(DocumentFolder, AFilename, False);

  if (not TFile.Exists(ExternalFilename)) then
    exit;

  if (Stream is TMemoryStream) then
    TMemoryStream(Stream).LoadFromFile(ExternalFilename)
  else
  begin
    FileStream := TFileStream.Create(ExternalFilename, fmOpenRead or fmShareDenyWrite);
    try
      Stream.CopyFrom(FileStream, FileStream.Size);
    finally
      FileStream.Free;
    end;
  end;
  Allow := True;
end;

type
  TPortableNetworkGraphicCracker = class(TPortableNetworkGraphic);

procedure TSvgCompareFileTest.TestCompareSvgToPng;
var
  PngFileName: string;
  SvgDoc: TSvgDocument;
  ActualBmp: TBitmap32;
  ExpectedBmp: TBitmap32;
  Png: TPortableNetworkGraphic;
  CompRes: TBitmapComparisonResult;
  UndefinedBehavior: boolean;
begin
  var ResultKey := StringReplace(TestFileName, '=', '_', [rfReplaceAll]);
  var Expected := FResultIni.ReadString('results', ResultKey, 'new');
  if Expected.StartsWith('ignore') then
  begin
    Status('Ignored: '+TestFileName);
    exit;
  end;
  var n := Pos(' ', Expected);
  if (n > 0) then
    Setlength(Expected, n-1);

  try
    // Determine expected reference PNG path matching the SVG filename
    PngFileName := TPath.ChangeExtension(TestFileName, '.png');
    Check(TFile.Exists(PngFileName),
      Format('Corresponding PNG reference file not found for SVG: "%s"', [TestFileName]));

    ExpectedBmp := TBitmap32.Create;
    try
      // Load reference PNG image
      // ExpectedBmp.LoadFromFile(PngFileName);
      // We have to use TPortableNetworkGraphic directly in order to work around bugs in the resvg png files
      var OpaqueReference: boolean;
      Png := TPortableNetworkGraphic.Create;
      try
        Png.IgnoredChunks := ['sBIT'];
        Png.LoadFromFile(PngFileName);

        // Some reference PNGs from resvg-test-suite are opaque 8-bit palette images
        // generated by capturing output from a browser (because resvg didn't support
        // the features at the time the suite was generated). They are therefore
        // opaque with a white background.
        // The actual resvg integration test images doesn't have this problem.
        OpaqueReference := (Png.ColorType = TColorType.ctIndexedColor) and (TPortableNetworkGraphicCracker(Png).TransparencyChunk = nil);
        ExpectedBmp.Assign(Png);
      finally
        Png.Free;
      end;
      Check(not ExpectedBmp.Empty,
        Format('Loaded reference PNG is empty: "%s"', [PngFileName]));

      ActualBmp := TBitmap32.Create;
      try
        // Size destination bitmap to match expected image dimensions
        ActualBmp.SetSize(ExpectedBmp.Width, ExpectedBmp.Height, False);
        if (OpaqueReference) then
          ActualBmp.Clear(clWhite32)
        else
          ActualBmp.Clear;

        SvgDoc := TSvgDocument.Create;
        try
          // Load and render SVG document
          SvgDoc.LoadFromFile(TestFileName);
          Check(SvgDoc.Root <> nil,
            Format('Failed to parse SVG document: "%s"', [TestFileName]));

          SvgDoc.Renderer.ProcessingMode := pmStatic; // Allow external files
          SvgDoc.Renderer.OnResolveExternalFile := ResolveExternalFileHandler;

          // Render even though the result might be UB so we also verify that we don't crash on render
          SvgDoc.Draw(ActualBmp);

          UndefinedBehavior := (Pos('(UB)', SvgDoc.Root.Title) > 0);
          if UndefinedBehavior then
          begin

            Check(True, 'Undefined Behavior. Nothing to compare against');

          end else
          begin

            // Compare actual rendered SVG against expected reference PNG
            CompRes := CompareBitmaps(ActualBmp, ExpectedBmp);
            Check(CompRes.Match,
              Format('Comparison failure for "%s" (%s):'#13'%s', [TestFileName, SvgDoc.Root.Title, CompRes.ErrorMessage]));

          end;
        finally
          SvgDoc.Free;
        end;
      finally
        ActualBmp.Free;
      end;
    finally
      ExpectedBmp.Free;
    end;

    var Result: string;
    if (Expected.StartsWith('FAIL')) then
    begin
      Inc(FFixes);
      if UndefinedBehavior then
        Result := 'pass (Undefined Behavior)'
      else
        Result := 'pass (FIXED)';
    end else
    if UndefinedBehavior then
      Result := 'pass (Undefined Behavior)'
    else
      Result := 'pass';

    if (Expected <> Result) then
      FResultIni.WriteString('results', ResultKey, Result);
  except
    var Result: string;
    if (not Expected.StartsWith('FAIL')) then
    begin
      Inc(FRegressions);
      Result := 'FAIL (REGRESSION)';
    end else
      Result := 'FAIL';
    if (Expected <> Result) then
      FResultIni.WriteString('results', ResultKey, Result);
    raise;
  end;
end;

{ TSvgParseFileTest }

class function TSvgParseFileTest.HandlesFiles(const AFilename: string): Boolean;
begin
  // Only process .svg files
  Result := SameText(TPath.GetExtension(AFilename), '.svg');
end;

procedure TSvgParseFileTest.TestParseSvg;
var
  SvgDoc: TSvgDocument;
begin
  SvgDoc := TSvgDocument.Create;
  try
    // Verify that the SVG file can load and parse without error
    SvgDoc.LoadFromFile(TestFileName);
    Check(SvgDoc.Root <> nil,
      Format('SVG failed to parse valid root node: "%s"', [TestFileName]));
  finally
    SvgDoc.Free;
  end;
end;

{ TCompareFolderTestSuite }

type
  TCompareFolderTestSuite = class(TFolderTestSuite)
  protected
    procedure RunTest(testResult: TTestResult); override;
    procedure ProcessFolder(Suite: ITestSuite; TestClass: TFileTestCaseClass; const NameOfMethod, Path, FileMask: string;
        Recursive: Boolean); override;
  end;

procedure TCompareFolderTestSuite.ProcessFolder(Suite: ITestSuite; TestClass: TFileTestCaseClass; const NameOfMethod, Path,
  FileMask: string; Recursive: Boolean);
begin
  if TFile.Exists(TPath.Combine(Path, '.ignore')) then
    exit;
  inherited;
end;

procedure TCompareFolderTestSuite.RunTest(testResult: TTestResult);
begin
  TSvgCompareFileTest.FHasResults := True;
  TSvgCompareFileTest.FFixes := 0;
  TSvgCompareFileTest.FRegressions := 0;

  inherited;
end;

var
  CompareTestSuite: TFolderTestSuite;
  ParseTestSuite: TFolderTestSuite;

procedure SetupTestSuites;
begin
  (*
  ** Test suite 1: Iterates through and below ..\..\Data\Compare, rendering SVGs and comparing to PNGs
  *)
  if TDirectory.Exists('..\..\Data\Compare') then
  begin
    CompareTestSuite := TCompareFolderTestSuite.Create(
      'SVG Render Comparison',
      TSvgCompareFileTest,
      '..\..\Data\Compare',
      '*.svg',
      True
    );
    RegisterTest(CompareTestSuite);

    TSvgCompareFileTest.FResultIni := TMemIniFile.Create('..\..\Data\Compare\results.txt');

    TSvgCompareFileTest.FFixes := TSvgCompareFileTest.FResultIni.ReadInteger('status', 'Fixes', 0);
    TSvgCompareFileTest.FResultIni.WriteInteger('status', 'Fixes before', TSvgCompareFileTest.FFixes);

    TSvgCompareFileTest.FRegressions := TSvgCompareFileTest.FResultIni.ReadInteger('status', 'Regressions', 0);
    TSvgCompareFileTest.FResultIni.WriteInteger('status', 'Regressions before', TSvgCompareFileTest.FRegressions);
  end;

  (*
  ** Test suite 2: Iterates through and below ..\..\Data\Parse, verifying SVGs load and parse without error
  *)
  if TDirectory.Exists('..\..\Data\Parse') then
  begin
    //
    ParseTestSuite := TFolderTestSuite.Create(
      'SVG Parse Test',
      TSvgParseFileTest,
      '..\..\Data\Parse',
      '*.svg',
      True
    );
    RegisterTest(ParseTestSuite);
  end;
end;

procedure UpdateCompareResults;
begin
  if (TSvgCompareFileTest.FResultIni = nil) then
    exit;

  if TSvgCompareFileTest.FHasResults then
  begin
    TSvgCompareFileTest.FResultIni.WriteInteger('status', 'Fixes', TSvgCompareFileTest.FFixes);
    TSvgCompareFileTest.FResultIni.WriteInteger('status', 'Regressions', TSvgCompareFileTest.FRegressions);
    TSvgCompareFileTest.FResultIni.UpdateFile;
  end;

  TSvgCompareFileTest.FResultIni.Free;
end;

initialization
  // Ensure relative data paths (..\..\Data\...) resolve from the executable directory
  // regardless of the caller's working directory, while preserving the relative
  // ResultKey format in results.txt.
  SetCurrentDir(ExtractFilePath(ParamStr(0)));

  SetupTestSuites;

finalization

  UpdateCompareResults;

end.
