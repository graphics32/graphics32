unit GR32.Tests.Text.Cache;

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
  Types,
  GR32,
  GR32_Paths,
  GR32.Text.Types,
  GR32.Text.FontFace,
  GR32.Text.Cache;

type
  TTestGlyphCache = class(TTestCase)
  private
    function MakeFontKey(AId: Byte): TFontKey;
    function MakeGlyphMetrics(AAdvance: Single): TGlyphMetrics32;
    function MakeSquarePath(ASize: Single): TFlattenedPath;
  published
    procedure TestMetricsOnlyAccounting;
    procedure TestMetricsThenOutlineAccounting;
    procedure TestReloadPathAccounting;
    procedure TestLruEvictionOrder;
    procedure TestMetricsOnlyEviction;
  end;

implementation

{ TTestGlyphCache }

function TTestGlyphCache.MakeFontKey(AId: Byte): TFontKey;
begin
  SetLength(Result, 4);
  Result[0] := AId;
  Result[1] := 1;
  Result[2] := 2;
  Result[3] := 3;
end;

function TTestGlyphCache.MakeGlyphMetrics(AAdvance: Single): TGlyphMetrics32;
begin
  Result := Default(TGlyphMetrics32);
  Result.Valid := True;
  Result.OffsetX := 1;
  Result.OffsetY := 10;
  Result.Width := AAdvance - 2;
  Result.Height := 12;
  Result.AdvanceX := AAdvance;
  Result.AdvanceY := 0;
end;

function TTestGlyphCache.MakeSquarePath(ASize: Single): TFlattenedPath;
begin
  Result := TFlattenedPath.Create;
  Result.BeginPath;
  Result.MoveTo(0, 0);
  Result.LineTo(ASize, 0);
  Result.LineTo(ASize, ASize);
  Result.LineTo(0, ASize);
  Result.EndPath(True);
end;

procedure TTestGlyphCache.TestMetricsOnlyAccounting;
var
  CacheIntf: IGlyphCache;
  Cache: TGlyphCache;
  FontItem: IGlyphCacheFontItem;
  GlyphData: IGlyphCacheData;
begin
  Cache := TGlyphCache.Create(64 * 1024, 32 * 1024);
  CacheIntf := Cache;

  FontItem := CacheIntf.AddItem(MakeFontKey(1));
  GlyphData := FontItem.AddGlyphData(65, MakeGlyphMetrics(10));
  CheckFalse(GlyphData.PathValid);

  CheckEquals(UInt64(1), Cache.CacheCount);
  CheckEquals(UInt64(SizeOf(TGlyphMetrics32)), Cache.CacheSize);

  GlyphData := nil;
  FontItem := nil;
  Cache.Clear;

  CheckEquals(UInt64(0), Cache.CacheCount);
  CheckEquals(UInt64(0), Cache.CacheSize);
end;

procedure TTestGlyphCache.TestMetricsThenOutlineAccounting;
var
  CacheIntf: IGlyphCache;
  Cache: TGlyphCache;
  FontItem: IGlyphCacheFontItem;
  GlyphData: IGlyphCacheData;
  Path: TFlattenedPath;
  ExpectedSize: UInt64;
begin
  Cache := TGlyphCache.Create(64 * 1024, 32 * 1024);
  CacheIntf := Cache;

  FontItem := CacheIntf.AddItem(MakeFontKey(1));
  GlyphData := FontItem.AddGlyphData(65, MakeGlyphMetrics(10));

  Path := MakeSquarePath(10);
  try
    GlyphData.LoadFromPath(Path, 0, 0, 0, 1.0);
    CheckTrue(GlyphData.PathValid);
    CheckEquals(1, Length(GlyphData.Path));

    ExpectedSize := SizeOf(TGlyphMetrics32) + Length(Path.Path[0]) * SizeOf(TFloatPoint) + SizeOf(Boolean);
    CheckEquals(UInt64(1), Cache.CacheCount, 'CacheCount must not double-count after LoadFromPath');
    CheckEquals(ExpectedSize, Cache.CacheSize, 'CacheSize must equal metrics + path bytes');
  finally
    Path.Free;
  end;

  GlyphData := nil;
  FontItem := nil;
  Cache.Clear;

  CheckEquals(UInt64(0), Cache.CacheCount);
  CheckEquals(UInt64(0), Cache.CacheSize);
end;

procedure TTestGlyphCache.TestReloadPathAccounting;
var
  CacheIntf: IGlyphCache;
  Cache: TGlyphCache;
  FontItem: IGlyphCacheFontItem;
  GlyphData: IGlyphCacheData;
  Path1, Path2: TFlattenedPath;
  ExpectedSize2: UInt64;
begin
  Cache := TGlyphCache.Create(64 * 1024, 32 * 1024);
  CacheIntf := Cache;

  FontItem := CacheIntf.AddItem(MakeFontKey(1));
  GlyphData := FontItem.AddGlyphData(65, MakeGlyphMetrics(10));

  Path1 := MakeSquarePath(10);
  Path2 := TFlattenedPath.Create;
  try
    // Two contours in Path2
    Path2.BeginPath;
    Path2.MoveTo(0, 0);
    Path2.LineTo(5, 0);
    Path2.LineTo(5, 5);
    Path2.EndPath(True);
    Path2.BeginPath;
    Path2.MoveTo(10, 10);
    Path2.LineTo(20, 10);
    Path2.LineTo(20, 20);
    Path2.LineTo(10, 20);
    Path2.EndPath(True);

    GlyphData.LoadFromPath(Path1, 0, 0, 0, 1.0);
    GlyphData.LoadFromPath(Path2, 0, 0, 0, 1.0);

    ExpectedSize2 := SizeOf(TGlyphMetrics32) +
      (Length(Path2.Path[0]) * SizeOf(TFloatPoint) + SizeOf(Boolean)) +
      (Length(Path2.Path[1]) * SizeOf(TFloatPoint) + SizeOf(Boolean));

    CheckEquals(UInt64(1), Cache.CacheCount);
    CheckEquals(ExpectedSize2, Cache.CacheSize);
  finally
    Path2.Free;
    Path1.Free;
  end;

  GlyphData := nil;
  FontItem := nil;
  Cache.Clear;

  CheckEquals(UInt64(0), Cache.CacheCount);
  CheckEquals(UInt64(0), Cache.CacheSize);
end;

procedure TTestGlyphCache.TestLruEvictionOrder;
var
  CacheIntf: IGlyphCache;
  Cache: TGlyphCache;
  FontItem: IGlyphCacheFontItem;
  Path: TFlattenedPath;
  ItemSize: UInt64;
  G: IGlyphCacheData;
begin
  Path := MakeSquarePath(10);
  try
    ItemSize := SizeOf(TGlyphMetrics32) + Length(Path.Path[0]) * SizeOf(TFloatPoint) + SizeOf(Boolean);

    // Room for exactly 3 items
    Cache := TGlyphCache.Create(ItemSize * 3, ItemSize * 3);
    CacheIntf := Cache;

    FontItem := CacheIntf.AddItem(MakeFontKey(1));

    // Add 1, 2, 3 (LRU order: 3=MRU, 2, 1=LRU)
    G := FontItem.AddGlyphData(1, MakeGlyphMetrics(10));
    G.LoadFromPath(Path, 0, 0, 0, 1.0);
    G := FontItem.AddGlyphData(2, MakeGlyphMetrics(10));
    G.LoadFromPath(Path, 0, 0, 0, 1.0);
    G := FontItem.AddGlyphData(3, MakeGlyphMetrics(10));
    G.LoadFromPath(Path, 0, 0, 0, 1.0);
    G := nil;

    CheckEquals(UInt64(3), Cache.CacheCount);

    // Touch glyph 1 so it becomes MRU (LRU order: 1=MRU, 3, 2=LRU)
    CheckTrue(FontItem.FindGlyphData(1) <> nil);

    // Add glyph 4 -> must evict glyph 2 (the LRU item)
    G := FontItem.AddGlyphData(4, MakeGlyphMetrics(10));
    G.LoadFromPath(Path, 0, 0, 0, 1.0);
    G := nil;

    CheckEquals(UInt64(3), Cache.CacheCount);
    CheckEquals(ItemSize * 3, Cache.CacheSize);
    CheckTrue(FontItem.FindGlyphData(1) <> nil, 'Glyph 1 (MRU) should still be cached');
    CheckTrue(FontItem.FindGlyphData(2) = nil, 'Glyph 2 (LRU) should have been evicted');
    CheckTrue(FontItem.FindGlyphData(3) <> nil, 'Glyph 3 should still be cached');
    CheckTrue(FontItem.FindGlyphData(4) <> nil, 'Glyph 4 should be cached');

    FontItem := nil;
    Cache.Clear;
    CheckEquals(UInt64(0), Cache.CacheCount);
    CheckEquals(UInt64(0), Cache.CacheSize);
  finally
    Path.Free;
  end;
end;

procedure TTestGlyphCache.TestMetricsOnlyEviction;
var
  CacheIntf: IGlyphCache;
  Cache: TGlyphCache;
  FontItem: IGlyphCacheFontItem;
  MetricSize: UInt64;
  i: Cardinal;
begin
  MetricSize := SizeOf(TGlyphMetrics32);

  // Room for 2 metrics-only entries
  Cache := TGlyphCache.Create(MetricSize * 2, MetricSize * 2);
  CacheIntf := Cache;

  FontItem := CacheIntf.AddItem(MakeFontKey(2));

  for i := 1 to 10 do
    FontItem.AddGlyphData(i, MakeGlyphMetrics(10));

  CheckEquals(UInt64(2), Cache.CacheCount);
  CheckEquals(MetricSize * 2, Cache.CacheSize);
  CheckTrue(FontItem.FindGlyphData(1) = nil);
  CheckTrue(FontItem.FindGlyphData(9) <> nil);
  CheckTrue(FontItem.FindGlyphData(10) <> nil);

  FontItem := nil;
  Cache.Clear;
  CheckEquals(UInt64(0), Cache.CacheCount);
  CheckEquals(UInt64(0), Cache.CacheSize);
end;

initialization
  RegisterTest(TTestGlyphCache.Suite);

end.
