unit GR32.Controls.ColorScheme;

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
 * The Original Code is Control Color Schemes for Graphics32
 *
 * The Initial Developer of the Original Code is
 * Anders Melander, anders@melander.dk
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

uses
{$if (not defined(FPC))}
  UITypes, // TColor
{$else}
  Graphics,
{$ifend}
  Generics.Collections;

{$SCOPEDENUMS ON}

//------------------------------------------------------------------------------
//
//      ColorSchemeManager32
//      TCustomColorScheme32
//
//------------------------------------------------------------------------------
// Defines the colors used to paint the control and its elements.
//------------------------------------------------------------------------------
type
  TColorSchemeElement = (
    // Control colors
    Default, Text,
    // Track colors
    Track, TrackFill, TrackFlat, TrackHighlight, TrackShadow, TrackThemeHighlight, TrackThemeShadow,
    // Tick colors
    TickMajor, TickMinor,
    // Button colors
    ButtonFlat, ButtonHighlight, ButtonShadow, ButtonThemeHighlight, ButtonThemeShadow,
    Button, ButtonAccent, ButtonGrip, ButtonGripHighlight, ButtonFocusRect
  );

  TColorSchemeColors = record
    Default: TColor;
    Disabled: TColor;
    Focused: TColor;
    Active: TColor;
    Hot: TColor;
    Pressed: TColor;
  end;

  TColorSchemeTrait = (UseStyleService, MixWithBackground, Dark);
  TColorSchemeTraits = set of TColorSchemeTrait;

type
  TCustomColorScheme32 = class abstract
  protected
    function GetName: string; virtual; abstract;
    function GetDescription: string; virtual; abstract;
    function GetTraits: TColorSchemeTraits; virtual; abstract;
    function GetColor(Element: TColorSchemeElement): TColorSchemeColors; virtual; abstract;
  public
    property Name: string read GetName;
    property Description: string read GetDescription;
    property Traits: TColorSchemeTraits read GetTraits;
    property Colors[Element: TColorSchemeElement]: TColorSchemeColors read GetColor;
  end;

type
  TCustomColorSchemeManager32 = class abstract
  protected
    function GetDefaultColorScheme: TCustomColorScheme32; virtual; abstract;
  public
    procedure RegisterColorScheme(Scheme: TCustomColorScheme32); virtual; abstract;
    procedure UnregisterColorScheme(const Name: string); virtual; abstract;

    function GetEnumerator: TEnumerator<string>; virtual; abstract;

    // Lookup color scheme by name. Returns nil if not found.
    function FindColorScheme(const Name: string): TCustomColorScheme32; virtual; abstract;
    // Lookup color scheme by name. Returns default color scheme if not found.
    function GetColorScheme(const Name: string): TCustomColorScheme32; virtual; abstract;

    // Set the default color scheme
    procedure SetDefaultColorScheme(const Name: string); virtual; abstract;

    property ColorSchemes[const Name: string]: TCustomColorScheme32 read GetColorScheme; default;
    property DefaultColorScheme: TCustomColorScheme32 read GetDefaultColorScheme;
  end;

var
  ColorSchemeManager32: TCustomColorSchemeManager32;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  Generics.Defaults,
{$if (not defined(FPC))}
  Graphics,
{$ifend}
  SysUtils;

//------------------------------------------------------------------------------
//
// Standard static color schemes
//
//------------------------------------------------------------------------------
type
  TColorSchemeData = record
    Name: string;
    Description: string;
    Traits: TColorSchemeTraits;
    Colors: array[TColorSchemeElement] of TColorSchemeColors;
  end;

  PColorSchemeData = ^TColorSchemeData;

type
  TStaticColorScheme32 = class abstract(TCustomColorScheme32)
  protected
    function GetSchemeData: PColorSchemeData; virtual; abstract;
    property SchemeData: PColorSchemeData read GetSchemeData;
  protected
    function GetName: string; override;
    function GetDescription: string; override;
    function GetTraits: TColorSchemeTraits; override;
    function GetColor(Element: TColorSchemeElement): TColorSchemeColors; override;
  end;

function TStaticColorScheme32.GetColor(Element: TColorSchemeElement): TColorSchemeColors;
begin
  Result := SchemeData.Colors[Element];
end;

function TStaticColorScheme32.GetName: string;
begin
  Result := SchemeData.Name;
end;

function TStaticColorScheme32.GetDescription: string;
begin
  Result := SchemeData.Description;
end;

function TStaticColorScheme32.GetTraits: TColorSchemeTraits;
begin
  Result := SchemeData.Traits;
end;

//------------------------------------------------------------------------------
// System: Native system / VCL Styles colors
//------------------------------------------------------------------------------
type
  TColorSchemeSystem32 = class(TStaticColorScheme32)
  private const
    cSchemeData: TColorSchemeData =
      (Name: 'System';
       Description: 'Native system / Framework styles colors';
       Traits: [TColorSchemeTrait.UseStyleService, TColorSchemeTrait.MixWithBackground];
       Colors: (
        // Control colors
        // - Default
        (Default: clBtnFace;        Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - Text
        (Default: clWindowText;     Disabled: clGrayText;   Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Track colors
        // - Track (unfilled rail; softened toward clBtnFace in GetItemColor)
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackFill (active progress / range highlight)
        (Default: clHighlight;      Disabled: clNone;       Focused: clHighlight;   Active: clNone;         Hot: clHotLight;        Pressed: clHighlight),
        // - TrackFlat
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackHighlight
        (Default: clBtnHighlight;   Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackShadow
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeHighlight
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeShadow
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Tick colors
        // - TickMajor
        (Default: cl3DDkShadow;     Disabled: clGrayText;   Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TickMinor
        (Default: clBtnShadow;      Disabled: clGrayText;   Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Button colors
        // - ButtonFlat
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clHighlight;   Active: cl3DDkShadow;   Hot: clHotLight;        Pressed: clHighlight),
        // - ButtonHighlight
        (Default: clBtnHighlight;   Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clBtnHighlight;    Pressed: clBtnShadow),
        // - ButtonShadow
        (Default: clBtnShadow;      Disabled: clNone;       Focused: cl3DDkShadow;  Active: cl3DDkShadow;   Hot: cl3DDkShadow;      Pressed: clBtnHighlight),
        // - ButtonThemeHighlight
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clHighlight;   Active: cl3DDkShadow;   Hot: clHotLight;        Pressed: clHighlight),
        // - ButtonThemeShadow
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clHighlight;   Active: cl3DDkShadow;   Hot: clHotLight;        Pressed: clHighlight),
        // - Button (Hot/Pressed interpolated smoothly toward clHighlight in GetItemColor)
        (Default: clBtnFace;        Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - ButtonAccent (Round inner core, Pointer, RangeThumb, Triangle)
        (Default: clHighlight;      Disabled: clNone;       Focused: clHighlight;   Active: clHighlight;    Hot: clHotLight;        Pressed: clHighlight),
        // - ButtonGrip
        (Default: cl3DDkShadow;     Disabled: clGrayText;   Focused: clNone;        Active: clHighlight;    Hot: clWindowText;      Pressed: clHighlight),
        // - ButtonGripHighlight
        (Default: clBtnHighlight;   Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - ButtonFocusRect
        (Default: clHighlight;      Disabled: clNone;       Focused: clHighlight;   Active: clHighlight;    Hot: clHotLight;        Pressed: clHighlight)
       )
      );
  protected
    function GetSchemeData: PColorSchemeData; override;
  end;

function TColorSchemeSystem32.GetSchemeData: PColorSchemeData;
begin
  Result := @cSchemeData;
end;

//------------------------------------------------------------------------------
// FluentLight: Windows 11 Fluent Light palette
//------------------------------------------------------------------------------
type
  TColorSchemeFluentLight32 = class(TStaticColorScheme32)
  private const
    cSchemeData: TColorSchemeData =
      (Name: 'FluentLight';
       Description: 'Windows 11 Fluent Light palette';
       Colors: (
        // Control colors
        // - Default (#F3F3F3)
        (Default: $00F3F3F3;        Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - Text (#1A1A1A / Disabled #9E9E9E)
        (Default: $001A1A1A;        Disabled: $009E9E9E;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Track colors
        // - Track (#D1D1D1 / Hot #C2C2C2 / Disabled #E2E2E2)
        (Default: $00D1D1D1;        Disabled: $00E2E2E2;    Focused: clNone;        Active: clNone;         Hot: $00C2C2C2;         Pressed: $00C2C2C2),
        // - TrackFill (#005FB8 / Hot #196FBF / Pressed #004C94 / Disabled #C2C2C2)
        (Default: $00B85F00;        Disabled: $00C2C2C2;    Focused: $00B85F00;     Active: $00B85F00;      Hot: $00BF6F19;         Pressed: $00944C00),
        // - TrackFlat (#B8B8B8)
        (Default: $00B8B8B8;        Disabled: $00DCDCDC;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackHighlight (#FFFFFF)
        (Default: $00FFFFFF;        Disabled: $00EAEAEA;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackShadow (#B8B8B8)
        (Default: $00B8B8B8;        Disabled: $00DCDCDC;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeHighlight (#B8B8B8)
        (Default: $00B8B8B8;        Disabled: $00DCDCDC;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeShadow (#B8B8B8)
        (Default: $00B8B8B8;        Disabled: $00DCDCDC;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Tick colors
        // - TickMajor (#5C5C5C / Disabled #B8B8B8)
        (Default: $005C5C5C;        Disabled: $00B8B8B8;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TickMinor (#8A8A8A / Disabled #CCCCCC)
        (Default: $008A8A8A;        Disabled: $00CCCCCC;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Button colors
        // - ButtonFlat (#BFBFBF / Active #8A8A8A / Focused #005FB8 / Hot #8A8A8A / Pressed #004C94)
        (Default: $00BFBFBF;        Disabled: $00DCDCDC;    Focused: $00B85F00;     Active: $008A8A8A;      Hot: $008A8A8A;         Pressed: $00944C00),
        // - ButtonHighlight (#FFFFFF)
        (Default: $00FFFFFF;        Disabled: $00EAEAEA;    Focused: clNone;        Active: clNone;         Hot: $00FFFFFF;         Pressed: $00B0B0B0),
        // - ButtonShadow (#B0B0B0)
        (Default: $00B0B0B0;        Disabled: $00DCDCDC;    Focused: $008A8A8A;     Active: $008A8A8A;      Hot: $008A8A8A;         Pressed: $00FFFFFF),
        // - ButtonThemeHighlight (#BFBFBF)
        (Default: $00BFBFBF;        Disabled: $00DCDCDC;    Focused: $00B85F00;     Active: $008A8A8A;      Hot: $008A8A8A;         Pressed: $00944C00),
        // - ButtonThemeShadow (#BFBFBF)
        (Default: $00BFBFBF;        Disabled: $00DCDCDC;    Focused: $00B85F00;     Active: $008A8A8A;      Hot: $008A8A8A;         Pressed: $00944C00),
        // - Button (#FFFFFF / Hot #F6F6F6 / Pressed #EBEBEB / Disabled #F5F5F5)
        (Default: $00FFFFFF;        Disabled: $00F5F5F5;    Focused: $00FFFFFF;     Active: $00FFFFFF;      Hot: $00F6F6F6;         Pressed: $00EBEBEB),
        // - ButtonAccent (#005FB8 / Hot #196FBF / Pressed #004C94 / Disabled #BDBDBD)
        (Default: $00B85F00;        Disabled: $00BDBDBD;    Focused: $00B85F00;     Active: $00B85F00;      Hot: $00BF6F19;         Pressed: $00944C00),
        // - ButtonGrip (#5C5C5C / Active #005FB8 / Hot #1A1A1A / Pressed #004C94 / Disabled #C4C4C4)
        (Default: $005C5C5C;        Disabled: $00C4C4C4;    Focused: $00B85F00;     Active: $00B85F00;      Hot: $001A1A1A;         Pressed: $00944C00),
        // - ButtonGripHighlight (#FFFFFF)
        (Default: $00FFFFFF;        Disabled: $00F5F5F5;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - ButtonFocusRect (#005FB8)
        (Default: $00B85F00;        Disabled: clNone;       Focused: $00B85F00;     Active: $00B85F00;      Hot: $00BF6F19;         Pressed: $00944C00)
       )
      );
  protected
    function GetSchemeData: PColorSchemeData; override;
  end;

function TColorSchemeFluentLight32.GetSchemeData: PColorSchemeData;
begin
  Result := @cSchemeData;
end;

//------------------------------------------------------------------------------
// FluentDark: Windows 11 Fluent Dark palette
//------------------------------------------------------------------------------
type
  TColorSchemeFluentDark32 = class(TStaticColorScheme32)
  private const
    cSchemeData: TColorSchemeData =
      (Name: 'FluentDark';
       Description: 'Windows 11 Fluent Dark palette';
       Traits: [TColorSchemeTrait.Dark];
       Colors: (
        // Control colors
        // - Default (#202020)
        (Default: $00202020;        Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - Text (#F0F0F0 / Disabled #6B6B6B)
        (Default: $00F0F0F0;        Disabled: $006B6B6B;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Track colors
        // - Track (#555555 / Hot #666666 / Disabled #383838)
        (Default: $00555555;        Disabled: $00383838;    Focused: clNone;        Active: clNone;         Hot: $00666666;         Pressed: $00666666),
        // - TrackFill (#60CDFF / Hot #7CD6FF / Pressed #4CC2FF / Disabled #4A4A4A)
        (Default: $00FFCD60;        Disabled: $004A4A4A;    Focused: $00FFCD60;     Active: $00FFCD60;      Hot: $00FFD67C;         Pressed: $00FFC24C),
        // - TrackFlat (#404040)
        (Default: $00404040;        Disabled: $00303030;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackHighlight (#666666)
        (Default: $00666666;        Disabled: $00383838;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackShadow (#141414)
        (Default: $00141414;        Disabled: $00282828;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeHighlight (#404040)
        (Default: $00404040;        Disabled: $00303030;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeShadow (#404040)
        (Default: $00404040;        Disabled: $00303030;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Tick colors
        // - TickMajor (#B8B8B8 / Disabled #505050)
        (Default: $00B8B8B8;        Disabled: $00505050;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TickMinor (#808080 / Disabled #424242)
        (Default: $00808080;        Disabled: $00424242;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Button colors
        // - ButtonFlat (#666666 / Active #888888 / Focused #60CDFF / Hot #999999 / Pressed #4CC2FF)
        (Default: $00666666;        Disabled: $00424242;    Focused: $00FFCD60;     Active: $00888888;      Hot: $00999999;         Pressed: $00FFC24C),
        // - ButtonHighlight (#6E6E6E)
        (Default: $006E6E6E;        Disabled: $003E3E3E;    Focused: clNone;        Active: clNone;         Hot: $00808080;         Pressed: $001F1F1F),
        // - ButtonShadow (#1F1F1F)
        (Default: $001F1F1F;        Disabled: $002B2B2B;    Focused: $001F1F1F;     Active: $001F1F1F;      Hot: $00141414;         Pressed: $006E6E6E),
        // - ButtonThemeHighlight (#666666)
        (Default: $00666666;        Disabled: $00424242;    Focused: $00FFCD60;     Active: $00888888;      Hot: $00999999;         Pressed: $00FFC24C),
        // - ButtonThemeShadow (#666666)
        (Default: $00666666;        Disabled: $00424242;    Focused: $00FFCD60;     Active: $00888888;      Hot: $00999999;         Pressed: $00FFC24C),
        // - Button (#454545 / Hot #4F4F4F / Pressed #3A3A3A / Disabled #333333)
        (Default: $00454545;        Disabled: $00333333;    Focused: $00454545;     Active: $00454545;      Hot: $004F4F4F;         Pressed: $003A3A3A),
        // - ButtonAccent (#60CDFF / Hot #7CD6FF / Pressed #4CC2FF / Disabled #555555)
        (Default: $00FFCD60;        Disabled: $00555555;    Focused: $00FFCD60;     Active: $00FFCD60;      Hot: $00FFD67C;         Pressed: $00FFC24C),
        // - ButtonGrip (#CCCCCC / Active #60CDFF / Hot #FFFFFF / Pressed #4CC2FF / Disabled #555555)
        (Default: $00CCCCCC;        Disabled: $00555555;    Focused: $00FFCD60;     Active: $00FFCD60;      Hot: $00FFFFFF;         Pressed: $00FFC24C),
        // - ButtonGripHighlight (#5A5A5A)
        (Default: $005A5A5A;        Disabled: $003A3A3A;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - ButtonFocusRect (#60CDFF)
        (Default: $00FFCD60;        Disabled: clNone;       Focused: $00FFCD60;     Active: $00FFCD60;      Hot: $00FFD67C;         Pressed: $00FFC24C)
       )
      );
  protected
    function GetSchemeData: PColorSchemeData; override;
  end;

function TColorSchemeFluentDark32.GetSchemeData: PColorSchemeData;
begin
  Result := @cSchemeData;
end;

//------------------------------------------------------------------------------
// StudioDark: Color-neutral pro/imaging dark palette
//------------------------------------------------------------------------------
type
  TColorSchemeStudioDark32 = class(TStaticColorScheme32)
  private const
    cSchemeData: TColorSchemeData =
      (Name: 'StudioDark';
       Description: 'Color-neutral pro/imaging dark palette';
       Traits: [TColorSchemeTrait.Dark];
       Colors: (
        // Control colors
        // - Default (#2B2B2B)
        (Default: $002B2B2B;        Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - Text (#D8D8D8 / Disabled #686868)
        (Default: $00D8D8D8;        Disabled: $00686868;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Track colors
        // - Track (#454545 / Hot #525252 / Disabled #353535)
        (Default: $00454545;        Disabled: $00353535;    Focused: clNone;        Active: clNone;         Hot: $00525252;         Pressed: $00525252),
        // - TrackFill (#9A9A9A / Hot #B0B0B0 / Pressed #C8C8C8 / Disabled #4A4A4A)
        (Default: $009A9A9A;        Disabled: $004A4A4A;    Focused: $00A8A8A8;     Active: $00A8A8A8;      Hot: $00B0B0B0;         Pressed: $00C8C8C8),
        // - TrackFlat (#1C1C1C)
        (Default: $001C1C1C;        Disabled: $00242424;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackHighlight (#555555)
        (Default: $00555555;        Disabled: $00383838;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackShadow (#1A1A1A)
        (Default: $001A1A1A;        Disabled: $00242424;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeHighlight (#1C1C1C)
        (Default: $001C1C1C;        Disabled: $00242424;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeShadow (#1C1C1C)
        (Default: $001C1C1C;        Disabled: $00242424;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Tick colors
        // - TickMajor (#9E9E9E / Disabled #525252)
        (Default: $009E9E9E;        Disabled: $00525252;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TickMinor (#6E6E6E / Disabled #424242)
        (Default: $006E6E6E;        Disabled: $00424242;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Button colors
        // - ButtonFlat (#7A7A7A / Active #A8A8A8 / Focused #D8D8D8 / Hot #BDBDBD / Pressed #EFEFEF)
        (Default: $007A7A7A;        Disabled: $004A4A4A;    Focused: $00D8D8D8;     Active: $00A8A8A8;      Hot: $00BDBDBD;         Pressed: $00EFEFEF),
        // - ButtonHighlight (#787878)
        (Default: $00787878;        Disabled: $00444444;    Focused: clNone;        Active: clNone;         Hot: $008C8C8C;         Pressed: $00222222),
        // - ButtonShadow (#222222)
        (Default: $00222222;        Disabled: $002F2F2F;    Focused: $00222222;     Active: $00222222;      Hot: $00161616;         Pressed: $00787878),
        // - ButtonThemeHighlight (#7A7A7A)
        (Default: $007A7A7A;        Disabled: $004A4A4A;    Focused: $00D8D8D8;     Active: $00A8A8A8;      Hot: $00BDBDBD;         Pressed: $00EFEFEF),
        // - ButtonThemeShadow (#7A7A7A)
        (Default: $007A7A7A;        Disabled: $004A4A4A;    Focused: $00D8D8D8;     Active: $00A8A8A8;      Hot: $00BDBDBD;         Pressed: $00EFEFEF),
        // - Button (#585858 / Hot #6A6A6A / Pressed #4A4A4A / Disabled #3B3B3B)
        (Default: $00585858;        Disabled: $003B3B3B;    Focused: $005E5E5E;     Active: $005E5E5E;      Hot: $006A6A6A;         Pressed: $004A4A4A),
        // - ButtonAccent (#C0C0C0 / Hot #E0E0E0 / Pressed #FFFFFF / Disabled #555555)
        (Default: $00C0C0C0;        Disabled: $00555555;    Focused: $00D8D8D8;     Active: $00D0D0D0;      Hot: $00E0E0E0;         Pressed: $00FFFFFF),
        // - ButtonGrip (#B8B8B8 / Active #E0E0E0 / Hot #FFFFFF / Pressed #FFFFFF / Disabled #555555)
        (Default: $00B8B8B8;        Disabled: $00555555;    Focused: $00E0E0E0;     Active: $00E0E0E0;      Hot: $00FFFFFF;         Pressed: $00FFFFFF),
        // - ButtonGripHighlight (#6A6A6A)
        (Default: $006A6A6A;        Disabled: $00424242;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - ButtonFocusRect (#E0E0E0)
        (Default: $00E0E0E0;        Disabled: clNone;       Focused: $00E0E0E0;     Active: $00E0E0E0;      Hot: $00FFFFFF;         Pressed: $00FFFFFF)
       )
      );
  protected
    function GetSchemeData: PColorSchemeData; override;
  end;

function TColorSchemeStudioDark32.GetSchemeData: PColorSchemeData;
begin
  Result := @cSchemeData;
end;

//------------------------------------------------------------------------------
// HighContrast: High-contrast accessibility palette
//------------------------------------------------------------------------------
type
  TColorSchemeHighContrast32 = class(TStaticColorScheme32)
  private const
    cSchemeData: TColorSchemeData =
      (Name: 'HighContrast';
       Description: 'High-contrast accessibility palette';
       Traits: [TColorSchemeTrait.Dark];
       Colors: (
        // Control colors
        // - Default (#000000)
        (Default: clBlack;          Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - Text (#FFFFFF / Disabled #3FF23F)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Track colors
        // - Track (#333333 / Hot #555555 / Disabled #1A1A1A)
        (Default: $00333333;        Disabled: $001A1A1A;    Focused: clNone;        Active: clNone;         Hot: $00555555;         Pressed: $00555555),
        // - TrackFill (#1AEBFF / Hot #FFFF00 / Pressed #FFFFFF / Disabled #3FF23F)
        (Default: $00FFEB1A;        Disabled: $003FF23F;    Focused: $00FFEB1A;     Active: $00FFEB1A;      Hot: clYellow;          Pressed: clWhite),
        // - TrackFlat (#FFFFFF / Disabled #3FF23F)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackHighlight (#FFFFFF)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackShadow (#FFFFFF)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeHighlight (#FFFFFF)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeShadow (#FFFFFF)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Tick colors
        // - TickMajor (#FFFFFF / Disabled #3FF23F)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TickMinor (#CCCCCC / Disabled #3FF23F)
        (Default: $00CCCCCC;        Disabled: $003FF23F;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Button colors
        // - ButtonFlat (#FFFFFF / Active #1AEBFF / Focused #FFFF00 / Hot #FFFF00 / Pressed #FFFF00 / Disabled #3FF23F)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clYellow;      Active: $00FFEB1A;      Hot: clYellow;          Pressed: clYellow),
        // - ButtonHighlight (#FFFFFF)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clNone;        Active: clNone;         Hot: clYellow;          Pressed: $00FFEB1A),
        // - ButtonShadow (#FFFFFF)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clYellow;      Active: $00FFEB1A;      Hot: clYellow;          Pressed: clWhite),
        // - ButtonThemeHighlight (#FFFFFF)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clYellow;      Active: $00FFEB1A;      Hot: clYellow;          Pressed: clYellow),
        // - ButtonThemeShadow (#FFFFFF)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clYellow;      Active: $00FFEB1A;      Hot: clYellow;          Pressed: clYellow),
        // - Button (#000000 / Hot #333333 / Pressed #555555 / Disabled #000000)
        (Default: clBlack;          Disabled: clBlack;      Focused: clBlack;       Active: clBlack;        Hot: $00333333;         Pressed: $00555555),
        // - ButtonAccent (#1AEBFF / Active #FFFF00 / Focused #FFFF00 / Hot #FFFF00 / Pressed #FFFFFF / Disabled #3FF23F)
        (Default: $00FFEB1A;        Disabled: $003FF23F;    Focused: clYellow;      Active: clYellow;       Hot: clYellow;          Pressed: clWhite),
        // - ButtonGrip (#FFFFFF / Active #FFFF00 / Hot #FFFF00 / Pressed #1AEBFF / Disabled #3FF23F)
        (Default: clWhite;          Disabled: $003FF23F;    Focused: clYellow;      Active: clYellow;       Hot: clYellow;          Pressed: $00FFEB1A),
        // - ButtonGripHighlight (#000000)
        (Default: clBlack;          Disabled: clBlack;      Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - ButtonFocusRect (#FFFF00)
        (Default: clYellow;         Disabled: clNone;       Focused: clYellow;      Active: clYellow;       Hot: clYellow;          Pressed: clYellow)
       )
      );
  protected
    function GetSchemeData: PColorSchemeData; override;
  end;

function TColorSchemeHighContrast32.GetSchemeData: PColorSchemeData;
begin
  Result := @cSchemeData;
end;

//------------------------------------------------------------------------------
// MacOSLight: Apple macOS Light HIG palette
//------------------------------------------------------------------------------
type
  TColorSchemeMacOSLight32 = class(TStaticColorScheme32)
  private const
    cSchemeData: TColorSchemeData =
      (Name: 'MacOSLight';
       Description: 'Apple macOS Light HIG palette';
       Colors: (
        // Control colors
        // - Default (#ECECEC)
        (Default: $00ECECEC;        Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - Text (#1D1D1F / Disabled #9E9E9E)
        (Default: $001F1D1D;        Disabled: $009E9E9E;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Track colors
        // - Track (#D4D4D4 / Hot #C8C8C8 / Disabled #E3E3E3)
        (Default: $00D4D4D4;        Disabled: $00E3E3E3;    Focused: clNone;        Active: clNone;         Hot: $00C8C8C8;         Pressed: $00C8C8C8),
        // - TrackFill (#007AFF / Hot #268EFF / Pressed #0062CC / Disabled #C4C4C4)
        (Default: $00FF7A00;        Disabled: $00C4C4C4;    Focused: $00FF7A00;     Active: $00FF7A00;      Hot: $00FF8E26;         Pressed: $00CC6200),
        // - TrackFlat (#C4C4C4)
        (Default: $00C4C4C4;        Disabled: $00DCDCDC;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackHighlight (#FFFFFF)
        (Default: $00FFFFFF;        Disabled: $00EAEAEA;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackShadow (#BDBDBD)
        (Default: $00BDBDBD;        Disabled: $00DCDCDC;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeHighlight (#C4C4C4)
        (Default: $00C4C4C4;        Disabled: $00DCDCDC;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeShadow (#C4C4C4)
        (Default: $00C4C4C4;        Disabled: $00DCDCDC;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Tick colors
        // - TickMajor (#6E6E73 / Disabled #BDBDBD)
        (Default: $00736E6E;        Disabled: $00BDBDBD;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TickMinor (#9A9AA0 / Disabled #D2D2D2)
        (Default: $00A09A9A;        Disabled: $00D2D2D2;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Button colors
        // - ButtonFlat (#C2C2C2 / Active #8E8E93 / Focused #007AFF / Hot #9E9E9E / Pressed #0062CC)
        (Default: $00C2C2C2;        Disabled: $00DCDCDC;    Focused: $00FF7A00;     Active: $00938E8E;      Hot: $009E9E9E;         Pressed: $00CC6200),
        // - ButtonHighlight (#FFFFFF)
        (Default: $00FFFFFF;        Disabled: $00EAEAEA;    Focused: clNone;        Active: clNone;         Hot: $00FFFFFF;         Pressed: $00B5B5B5),
        // - ButtonShadow (#B5B5B5)
        (Default: $00B5B5B5;        Disabled: $00DCDCDC;    Focused: $00938E8E;     Active: $00938E8E;      Hot: $00938E8E;         Pressed: $00FFFFFF),
        // - ButtonThemeHighlight (#C2C2C2)
        (Default: $00C2C2C2;        Disabled: $00DCDCDC;    Focused: $00FF7A00;     Active: $00938E8E;      Hot: $009E9E9E;         Pressed: $00CC6200),
        // - ButtonThemeShadow (#C2C2C2)
        (Default: $00C2C2C2;        Disabled: $00DCDCDC;    Focused: $00FF7A00;     Active: $00938E8E;      Hot: $009E9E9E;         Pressed: $00CC6200),
        // - Button (#FFFFFF / Hot #FAFAFA / Pressed #E6E6E6 / Disabled #F5F5F5)
        (Default: $00FFFFFF;        Disabled: $00F5F5F5;    Focused: $00FFFFFF;     Active: $00FFFFFF;      Hot: $00FAFAFA;         Pressed: $00E6E6E6),
        // - ButtonAccent (#007AFF / Hot #268EFF / Pressed #0062CC / Disabled #C4C4C4)
        (Default: $00FF7A00;        Disabled: $00C4C4C4;    Focused: $00FF7A00;     Active: $00FF7A00;      Hot: $00FF8E26;         Pressed: $00CC6200),
        // - ButtonGrip (#6E6E73 / Active #007AFF / Hot #1D1D1F / Pressed #0062CC / Disabled #C4C4C4)
        (Default: $00736E6E;        Disabled: $00C4C4C4;    Focused: $00FF7A00;     Active: $00FF7A00;      Hot: $001F1D1D;         Pressed: $00CC6200),
        // - ButtonGripHighlight (#FFFFFF)
        (Default: $00FFFFFF;        Disabled: $00F5F5F5;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - ButtonFocusRect (#007AFF)
        (Default: $00FF7A00;        Disabled: clNone;       Focused: $00FF7A00;     Active: $00FF7A00;      Hot: $00FF8E26;         Pressed: $00CC6200)
       )
      );
  protected
    function GetSchemeData: PColorSchemeData; override;
  end;

function TColorSchemeMacOSLight32.GetSchemeData: PColorSchemeData;
begin
  Result := @cSchemeData;
end;

//------------------------------------------------------------------------------
// MacOSDark: Apple macOS Dark HIG palette
//------------------------------------------------------------------------------
type
  TColorSchemeMacOSDark32 = class(TStaticColorScheme32)
  private const
    cSchemeData: TColorSchemeData =
      (Name: 'MacOSDark';
       Description: 'Apple macOS Dark HIG palette';
       Traits: [TColorSchemeTrait.Dark];
       Colors: (
        // Control colors
        // - Default (#262626)
        (Default: $00262626;        Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - Text (#F2F2F7 / Disabled #6E6E73)
        (Default: $00F7F2F2;        Disabled: $00736E6E;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Track colors
        // - Track (#48484A / Hot #58585A / Disabled #363638)
        (Default: $004A4848;        Disabled: $00383636;    Focused: clNone;        Active: clNone;         Hot: $005A5858;         Pressed: $005A5858),
        // - TrackFill (#0A84FF / Hot #389BFF / Pressed #0066CC / Disabled #48484A)
        (Default: $00FF840A;        Disabled: $004A4848;    Focused: $00FF840A;     Active: $00FF840A;      Hot: $00FF9B38;         Pressed: $00CC6600),
        // - TrackFlat (#3A3A3C)
        (Default: $003C3A3A;        Disabled: $00302E2E;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackHighlight (#58585A)
        (Default: $005A5858;        Disabled: $00383636;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackShadow (#1A1A1C)
        (Default: $001C1A1A;        Disabled: $00282626;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeHighlight (#3A3A3C)
        (Default: $003C3A3A;        Disabled: $00302E2E;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeShadow (#3A3A3C)
        (Default: $003C3A3A;        Disabled: $00302E2E;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Tick colors
        // - TickMajor (#AEAEB2 / Disabled #545458)
        (Default: $00B2AEAE;        Disabled: $00585454;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TickMinor (#7C7C80 / Disabled #444446)
        (Default: $00807C7C;        Disabled: $00464444;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Button colors
        // - ButtonFlat (#68686C / Active #8E8E93 / Focused #0A84FF / Hot #9A9AA0 / Pressed #389BFF)
        (Default: $006C6868;        Disabled: $00464444;    Focused: $00FF840A;     Active: $00938E8E;      Hot: $00A09A9A;         Pressed: $00FF9B38),
        // - ButtonHighlight (#6E6E73)
        (Default: $00736E6E;        Disabled: $00424040;    Focused: clNone;        Active: clNone;         Hot: $00848080;         Pressed: $001E1C1C),
        // - ButtonShadow (#1E1C1C)
        (Default: $001C1C1E;        Disabled: $002A2828;    Focused: $001C1C1E;     Active: $001C1C1E;      Hot: $00141212;         Pressed: $00736E6E),
        // - ButtonThemeHighlight (#68686C)
        (Default: $006C6868;        Disabled: $00464444;    Focused: $00FF840A;     Active: $00938E8E;      Hot: $00A09A9A;         Pressed: $00FF9B38),
        // - ButtonThemeShadow (#68686C)
        (Default: $006C6868;        Disabled: $00464444;    Focused: $00FF840A;     Active: $00938E8E;      Hot: $00A09A9A;         Pressed: $00FF9B38),
        // - Button (#48484A / Hot #58585A / Pressed #38383A / Disabled #343436)
        (Default: $004A4848;        Disabled: $00363434;    Focused: $004A4848;     Active: $004A4848;      Hot: $005A5858;         Pressed: $003A3838),
        // - ButtonAccent (#0A84FF / Hot #389BFF / Pressed #0066CC / Disabled #545458)
        (Default: $00FF840A;        Disabled: $00585454;    Focused: $00FF840A;     Active: $00FF840A;      Hot: $00FF9B38;         Pressed: $00CC6600),
        // - ButtonGrip (#D1D1D6 / Active #0A84FF / Hot #FFFFFF / Pressed #389BFF / Disabled #545458)
        (Default: $00D6D1D1;        Disabled: $00585454;    Focused: $00FF840A;     Active: $00FF840A;      Hot: $00FFFFFF;         Pressed: $00FF9B38),
        // - ButtonGripHighlight (#5C5C60)
        (Default: $00605C5C;        Disabled: $003E3C3C;    Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - ButtonFocusRect (#0A84FF)
        (Default: $00FF840A;        Disabled: clNone;       Focused: $00FF840A;     Active: $00FF840A;      Hot: $00FF9B38;         Pressed: $00CC6600)
       )
      );
  protected
    function GetSchemeData: PColorSchemeData; override;
  end;

function TColorSchemeMacOSDark32.GetSchemeData: PColorSchemeData;
begin
  Result := @cSchemeData;
end;

//------------------------------------------------------------------------------
// Classic: Refined classic 3D Win32 appearance
//------------------------------------------------------------------------------
type
  TColorSchemeClassic32 = class(TStaticColorScheme32)
  private const
    cSchemeData: TColorSchemeData =
      (Name: 'Classic';
       Description: 'Refined classic 3D Win32 appearance';
       Colors: (
        // Control colors
        // - Default
        (Default: clBtnFace;        Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - Text
        (Default: clWindowText;     Disabled: clGrayText;   Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Track colors
        // - Track
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackFill
        (Default: clHighlight;      Disabled: clNone;       Focused: clHighlight;   Active: clNone;         Hot: clHotLight;        Pressed: clHighlight),
        // - TrackFlat
        (Default: cl3DDkShadow;     Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackHighlight
        (Default: clBtnHighlight;   Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackShadow
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeHighlight
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TrackThemeShadow
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Tick colors
        // - TickMajor
        (Default: cl3DDkShadow;     Disabled: clGrayText;   Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - TickMinor
        (Default: clBtnShadow;      Disabled: clGrayText;   Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),

        // Button colors
        // - ButtonFlat
        (Default: cl3DDkShadow;     Disabled: clBtnShadow;  Focused: clHighlight;   Active: cl3DDkShadow;   Hot: clHotLight;        Pressed: clHighlight),
        // - ButtonHighlight
        (Default: clBtnHighlight;   Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clBtnHighlight;    Pressed: clBtnShadow),
        // - ButtonShadow
        (Default: clBtnShadow;      Disabled: clNone;       Focused: cl3DDkShadow;  Active: cl3DDkShadow;   Hot: cl3DDkShadow;      Pressed: clBtnHighlight),
        // - ButtonThemeHighlight
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clHighlight;   Active: cl3DDkShadow;   Hot: clHotLight;        Pressed: clHighlight),
        // - ButtonThemeShadow
        (Default: clBtnShadow;      Disabled: clNone;       Focused: clHighlight;   Active: cl3DDkShadow;   Hot: clHotLight;        Pressed: clHighlight),
        // - Button
        (Default: clBtnFace;        Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - ButtonAccent
        (Default: clHighlight;      Disabled: clNone;       Focused: clHighlight;   Active: clHighlight;    Hot: clHotLight;        Pressed: clHighlight),
        // - ButtonGrip
        (Default: cl3DDkShadow;     Disabled: clBtnShadow;  Focused: clNone;        Active: clHighlight;    Hot: clWindowText;      Pressed: clHighlight),
        // - ButtonGripHighlight
        (Default: clBtnHighlight;   Disabled: clNone;       Focused: clNone;        Active: clNone;         Hot: clNone;            Pressed: clNone),
        // - ButtonFocusRect
        (Default: cl3DDkShadow;     Disabled: clNone;       Focused: cl3DDkShadow;  Active: cl3DDkShadow;   Hot: cl3DDkShadow;      Pressed: cl3DDkShadow)
       )
      );
  protected
    function GetSchemeData: PColorSchemeData; override;
  end;

function TColorSchemeClassic32.GetSchemeData: PColorSchemeData;
begin
  Result := @cSchemeData;
end;


//------------------------------------------------------------------------------
//
//      ColorSchemeManager32
//
//------------------------------------------------------------------------------
type
  TColorSchemeManager32 = class(TCustomColorSchemeManager32)
  private
    FColorSchemes: TObjectDictionary<string, TCustomColorScheme32>;
    FDefaultColorScheme: TCustomColorScheme32;
  protected
    function GetDefaultColorScheme: TCustomColorScheme32; override;
  public
    constructor Create;
    destructor Destroy; override;

    procedure RegisterColorScheme(Scheme: TCustomColorScheme32); override;
    procedure UnregisterColorScheme(const Name: string); override;
    function GetEnumerator: TEnumerator<string>; override;
    function FindColorScheme(const Name: string): TCustomColorScheme32; override;
    function GetColorScheme(const Name: string): TCustomColorScheme32; override;
    procedure SetDefaultColorScheme(const Name: string); override;
  end;

//------------------------------------------------------------------------------

{$ifdef FPC} // Copied from GR32.Blend.Modes
function KeyEquals(constref ALeft, ARight: string): boolean;
begin
  Result := SameText(ALeft, ARight);
end;

{$push}
{$Q-}
{$R-}
function KeyHash(constref AValue: string): UInt32;
var
  s: string;
  i: Integer;
begin
  s := Lowercase(AValue);
  Result := 2166136261;
  for i := 1 to Length(s) do
  begin
    Result := Result xor Ord(s[I]);
    Result := Result * 16777619;
  end;
end;
{$pop}
{$endif}

constructor TColorSchemeManager32.Create;
{$ifdef FPC}
var
  Comparer: IEqualityComparer<string>;
{$endif}
begin
  if (FColorSchemes = nil) then
  begin
{$ifndef FPC}
    FColorSchemes := TObjectDictionary<string, TCustomColorScheme32>.Create([doOwnsValues], TIStringComparer.Ordinal);
{$else}
    // Work around Lazarus' 10 year old KNOWN bug in TIStringComparer.Ordinal. Pathetic!
    Comparer := TEqualityComparer<string>.Construct(@KeyEquals, @KeyHash);
    FColorSchemes := TObjectDictionary<string, TCustomColorScheme32>.Create([doOwnsValues], Comparer);
{$endif}
  end;
end;

destructor TColorSchemeManager32.Destroy;
begin
  FDefaultColorScheme := nil;
  FreeAndNil(FColorSchemes);

  inherited;
end;

procedure TColorSchemeManager32.RegisterColorScheme(Scheme: TCustomColorScheme32);
begin
  FColorSchemes.Add(Scheme.Name, Scheme);

  if (FDefaultColorScheme = nil) then
    FDefaultColorScheme := Scheme;
end;

function TColorSchemeManager32.GetEnumerator: TEnumerator<string>;
begin
  Result := FColorSchemes.Keys.GetEnumerator;
end;

procedure TColorSchemeManager32.SetDefaultColorScheme(const Name: string);
var
  Scheme: TCustomColorScheme32;
begin
  Scheme := FindColorScheme(Name);
  if (Scheme <> nil) then
    FDefaultColorScheme := Scheme;
end;

procedure TColorSchemeManager32.UnregisterColorScheme(const Name: string);
begin
  if (FDefaultColorScheme <> nil) and (SameText(FDefaultColorScheme.Name, Name)) then
    FDefaultColorScheme := nil;
  FColorSchemes.Remove(Name);
end;

function TColorSchemeManager32.FindColorScheme(const Name: string): TCustomColorScheme32;
begin
  if (not FColorSchemes.TryGetValue(Name, Result)) then
    Result := nil;
end;

function TColorSchemeManager32.GetColorScheme(const Name: string): TCustomColorScheme32;
begin
  if (not FColorSchemes.TryGetValue(Name, Result)) then
    Result := FDefaultColorScheme;
end;

function TColorSchemeManager32.GetDefaultColorScheme: TCustomColorScheme32;
begin
  Result := FDefaultColorScheme;
end;

procedure FinalizeColorSchemeManager;
begin
  FreeAndNil(ColorSchemeManager32);
end;


procedure RegisterColorSchemes;
begin
  ColorSchemeManager32 := TColorSchemeManager32.Create;

  ColorSchemeManager32.RegisterColorScheme(TColorSchemeSystem32.Create); // First one becomes the default
  ColorSchemeManager32.RegisterColorScheme(TColorSchemeFluentLight32.Create);
  ColorSchemeManager32.RegisterColorScheme(TColorSchemeFluentDark32.Create);
  ColorSchemeManager32.RegisterColorScheme(TColorSchemeStudioDark32.Create);
  ColorSchemeManager32.RegisterColorScheme(TColorSchemeHighContrast32.Create);
  ColorSchemeManager32.RegisterColorScheme(TColorSchemeMacOSLight32.Create);
  ColorSchemeManager32.RegisterColorScheme(TColorSchemeMacOSDark32.Create);
  ColorSchemeManager32.RegisterColorScheme(TColorSchemeClassic32.Create);
end;

initialization
  RegisterColorSchemes;
finalization
  FinalizeColorSchemeManager;
end.
