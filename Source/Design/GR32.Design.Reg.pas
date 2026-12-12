unit GR32.Design.Reg;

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
 * Alex A. Denisov
 *
 * Portions created by the Initial Developer are Copyright (C) 2000-2009
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

//------------------------------------------------------------------------------
//
//      Design-time registration
//
//------------------------------------------------------------------------------
procedure Register;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

{$IFDEF FPC}
{$R 'GR32.Design.Reg.dcr'}
{$ENDIF}

uses
  SysUtils,

  Classes, TypInfo,
{$IFDEF FPC}
  LCLIntf, LResources, LazIDEIntf, PropEdits, ComponentEditors,
{$ELSE}
  DesignEditors,
  DesignIntf,
{$ENDIF}
  GR32,
  GR32.Design.Color32,
  GR32.Design.BitmapEditor,
  {$IFNDEF FPC}
  {$IF CompilerVersion >= 25.0}
  GR32.Design.DebugVisualizers,
  {$IFEND}
  {$ENDIF}
  GR32.Design.Misc,
  GR32_Image,
  {$ifdef MSWINDOWS}
  GR32_ExtImage,
{$endif}
{$if defined(FPC) or (CompilerVersion > 32.0)} // Dephi 10.3 or Lazarus required
  GR32.Controls.TrackBar,
{$ifend}
  GR32.Controls.ColorScheme,
  GR32_RangeBars,
  GR32_ColorPicker,
  GR32_ColorSwatch,
  GR32_Resamplers;


{$if declared(TTrackBar32)}
//------------------------------------------------------------------------------
//
//      TCustomTrackBar32 property editors
//
//------------------------------------------------------------------------------
type
  TCustomTrackBar32Cracker = class(TCustomTrackBar32);

//------------------------------------------------------------------------------
// TTrackBar32TrackStyleProperty
// Property editor for TCustomTrackBar32.Track class property.
//------------------------------------------------------------------------------
type
  TTrackBar32TrackStyleProperty = class(TClassProperty)
  public
    function GetAttributes: TPropertyAttributes; override;
    function GetValue: string; override;
    procedure GetValues(Proc: TGetStrProc); override;
    procedure SetValue(const Value: string); override;
  end;

function TTrackBar32TrackStyleProperty.GetAttributes: TPropertyAttributes;
begin
  Result := inherited GetAttributes;
  Result := Result - [paReadOnly] + [paValueList, paSortList, paRevertable, paVolatileSubProperties];
end;

function TTrackBar32TrackStyleProperty.GetValue: string;
var
  Style: TTrackBarTrackStyleClass;
begin
  Style := TTrackBar32(GetComponent(0)).TrackStyle;
  Result := Style.StyleName;
end;

procedure TTrackBar32TrackStyleProperty.GetValues(Proc: TGetStrProc);
var
  i: integer;
  StyleName: string;
begin
  for i := 0 to TTrackBarTrackStyle.TrackStyles.Count-1 do
  begin
    StyleName := TTrackBarTrackStyle.TrackStyles[i].StyleName;
    if (StyleName <> '') then
      Proc(StyleName);
  end;
end;

procedure TTrackBar32TrackStyleProperty.SetValue(const Value: string);
var
  Style: TTrackBarTrackStyleClass;
  i: Integer;
  Item: TTrackBar32;
begin
  Style := TTrackBarTrackStyle.TrackStyles.Find(Value);

  if (Style = nil) then
  begin
    for i := 0 to TTrackBarTrackStyle.TrackStyles.Count-1 do
      if (AnsiSameText(Value, TTrackBarTrackStyle.TrackStyles[i].StyleName)) then
      begin
        Style := TTrackBarTrackStyle.TrackStyles[i];
        break;
      end;
  end;

  for i := 0 to PropCount-1 do
  begin
    Item := TTrackBar32(GetComponent(i));

    if (Item.TrackStyle <> Style) and (csAncestor in Item.ComponentState) then
      raise Exception.Create('The selected property type doesn''t match the property type of the component introduced in an ancestor form');

    Item.TrackStyle := Style;
  end;

  Modified;
end;


//------------------------------------------------------------------------------
// TTrackBar32TicksStyleProperty
// Property editor for TCustomTrackBar32.Ticks property.
//------------------------------------------------------------------------------
type
  TTrackBar32TicksStyleProperty = class(TClassProperty)
  public
    function GetAttributes: TPropertyAttributes; override;
    function GetValue: string; override;
    procedure GetValues(Proc: TGetStrProc); override;
    procedure SetValue(const Value: string); override;
  end;

function TTrackBar32TicksStyleProperty.GetAttributes: TPropertyAttributes;
begin
  Result := inherited GetAttributes;
  Result := Result - [paReadOnly] + [paValueList, paSortList, paRevertable, paVolatileSubProperties];
end;

function TTrackBar32TicksStyleProperty.GetValue: string;
var
  Style: TTrackBarTicksStyleClass;
begin
  Style := TTrackBar32(GetComponent(0)).TicksStyle;
  Result := Style.StyleName;
end;

procedure TTrackBar32TicksStyleProperty.GetValues(Proc: TGetStrProc);
var
  i: integer;
  StyleName: string;
begin
  for i := 0 to TTrackBarTicksStyle.TicksStyles.Count-1 do
  begin
    StyleName := TTrackBarTicksStyle.TicksStyles[i].StyleName;
    if (StyleName <> '') then
      Proc(StyleName);
  end;
end;

procedure TTrackBar32TicksStyleProperty.SetValue(const Value: string);
var
  Style: TTrackBarTicksStyleClass;
  i: Integer;
  Item: TTrackBar32;
begin
  Style := TTrackBarTicksStyle.TicksStyles.Find(Value);

  if (Style = nil) then
  begin
    for i := 0 to TTrackBarTicksStyle.TicksStyles.Count-1 do
      if (AnsiSameText(Value, TTrackBarTicksStyle.TicksStyles[i].StyleName)) then
      begin
        Style := TTrackBarTicksStyle.TicksStyles[i];
        break;
      end;
  end;

  for i := 0 to PropCount-1 do
  begin
    Item := TTrackBar32(GetComponent(i));

    if (Item.TicksStyle <> Style) and (csAncestor in Item.ComponentState) then
      raise Exception.Create('The selected property type doesn''t match the property type of the component introduced in an ancestor form');

    Item.TicksStyle := Style;
  end;

  Modified;
end;


//------------------------------------------------------------------------------
// TTrackBar32TrackEventEditor
// Property editor for TCustomTrackBar32.Track events
//------------------------------------------------------------------------------
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
type
  TTrackBar32TrackEventEditor = class(TMethodPropertyProxy)
  protected
    function GetInstance: TPersistent; override;
  public
    function GetName: string; override;
  end;

function TTrackBar32TrackEventEditor.GetName: string;
begin
  Result := 'Track';
end;

function TTrackBar32TrackEventEditor.GetInstance: TPersistent;
begin
  Result := TCustomTrackBar32Cracker(GetComponent(0)).Track;
end;
{$endif DESIGN_SUBPROPERTY_EVENTS}


//------------------------------------------------------------------------------
// TTrackBar32TicksEventEditor
// Property editor for TCustomTrackBar32.Ticks events
//------------------------------------------------------------------------------
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
type
  TTrackBar32TicksEventEditor = class(TMethodPropertyProxy)
  protected
    function GetInstance: TPersistent; override;
  public
    function GetName: string; override;
  end;

function TTrackBar32TicksEventEditor.GetName: string;
begin
  Result := 'Ticks';
end;

function TTrackBar32TicksEventEditor.GetInstance: TPersistent;
begin
  Result := TCustomTrackBar32Cracker(GetComponent(0)).Ticks;
end;
{$endif DESIGN_SUBPROPERTY_EVENTS}


//------------------------------------------------------------------------------
// TTrackBar32CaptionsEventEditor
// Property editor for TCustomTrackBar32.Captions events
//------------------------------------------------------------------------------
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
type
  TTrackBar32CaptionsEventEditor = class(TMethodPropertyProxy)
  protected
    function GetInstance: TPersistent; override;
  public
    function GetName: string; override;
  end;

function TTrackBar32CaptionsEventEditor.GetName: string;
begin
  Result := 'Captions';
end;

function TTrackBar32CaptionsEventEditor.GetInstance: TPersistent;
begin
  Result := TCustomTrackBar32Cracker(GetComponent(0)).Captions;
end;
{$endif DESIGN_SUBPROPERTY_EVENTS}


//------------------------------------------------------------------------------
// TTrackBar32LabelsEventEditor
// Property editor for TCustomTrackBar32.Captions events
//------------------------------------------------------------------------------
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
type
  TTrackBar32LabelsEventEditor = class(TMethodPropertyProxy)
  protected
    function GetInstance: TPersistent; override;
  public
    function GetName: string; override;
  end;

function TTrackBar32LabelsEventEditor.GetName: string;
begin
  Result := 'Labels';
end;

function TTrackBar32LabelsEventEditor.GetInstance: TPersistent;
begin
  Result := TCustomTrackBar32Cracker(GetComponent(0)).Labels;
end;
{$endif DESIGN_SUBPROPERTY_EVENTS}


//------------------------------------------------------------------------------
// TButtonTrackBar32ButtonStyleProperty
// Base property editor for Button class properties.
// Derived classes must override GetButtonStyle and SetButtonStyle to manage the
// actual ButtonStyle property of the target component.
//------------------------------------------------------------------------------
type
  TButtonTrackBar32ButtonStyleProperty = class abstract(TClassProperty)
  protected
    function GetButtonStyle: TTrackBarButtonStyleClass; virtual; abstract;
    procedure SetButtonStyle(Value: TTrackBarButtonStyleClass); virtual; abstract;
    property ButtonStyle: TTrackBarButtonStyleClass read GetButtonStyle write SetButtonStyle;

  public
    function GetAttributes: TPropertyAttributes; override;
    function GetValue: string; override;
    procedure GetValues(Proc: TGetStrProc); override;
    procedure SetValue(const Value: string); override;
  end;

function TButtonTrackBar32ButtonStyleProperty.GetAttributes: TPropertyAttributes;
begin
  Result := inherited GetAttributes;
  Result := Result - [paReadOnly] + [paValueList, paSortList, paRevertable, paVolatileSubProperties];
end;

function TButtonTrackBar32ButtonStyleProperty.GetValue: string;
begin
  Result := ButtonStyle.StyleName;
end;

procedure TButtonTrackBar32ButtonStyleProperty.GetValues(Proc: TGetStrProc);
var
  i: integer;
  StyleName: string;
begin
  for i := 0 to TTrackBarButtonStyle.ButtonStyles.Count-1 do
  begin
    StyleName := TTrackBarButtonStyle.ButtonStyles[i].StyleName;
    if (StyleName <> '') then
      Proc(StyleName);
  end;
end;

procedure TButtonTrackBar32ButtonStyleProperty.SetValue(const Value: string);
var
  Style: TTrackBarButtonStyleClass;
  i: Integer;
  Item: TComponent;
begin
  Style := TTrackBarButtonStyle.ButtonStyles.Find(Value);

  if (Style = nil) then
  begin
    for i := 0 to TTrackBarButtonStyle.ButtonStyles.Count-1 do
      if (AnsiSameText(Value, TTrackBarButtonStyle.ButtonStyles[i].StyleName)) then
      begin
        Style := TTrackBarButtonStyle.ButtonStyles[i];
        break;
      end;
  end;

  for i := 0 to PropCount-1 do
  begin
    Item := TComponent(GetComponent(i));

    if (ButtonStyle <> Style) and (csAncestor in Item.ComponentState) then
      raise Exception.Create('The selected property type doesn''t match the property type of the component introduced in an ancestor form');

    ButtonStyle := Style;
  end;

  Modified;
end;


//------------------------------------------------------------------------------
//
//      TTrackBar32 property editors
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// TTrackBar32ButtonStyleProperty
// Property editor for TTrackBar32.Button class property.
//------------------------------------------------------------------------------
type
  TTrackBar32ButtonStyleProperty = class(TButtonTrackBar32ButtonStyleProperty)
  protected
    function GetButtonStyle: TTrackBarButtonStyleClass; override;
    procedure SetButtonStyle(Value: TTrackBarButtonStyleClass); override;
  end;

function TTrackBar32ButtonStyleProperty.GetButtonStyle: TTrackBarButtonStyleClass;
begin
  Result := TTrackBar32(GetComponent(0)).ButtonStyle;
end;

procedure TTrackBar32ButtonStyleProperty.SetButtonStyle(Value: TTrackBarButtonStyleClass);
begin
  TTrackBar32(GetComponent(0)).ButtonStyle := Value;
end;

//------------------------------------------------------------------------------
// TTrackBar32ButtonEventEditor
// Property editor for TTrackBar32.Button events
//------------------------------------------------------------------------------
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
type
  TTrackBar32ButtonEventEditor = class(TMethodPropertyProxy)
  protected
    function GetInstance: TPersistent; override;
  public
    function GetName: string; override;
  end;

function TTrackBar32ButtonEventEditor.GetName: string;
begin
  Result := 'Button';
end;

function TTrackBar32ButtonEventEditor.GetInstance: TPersistent;
begin
  Result := TTrackBar32(GetComponent(0)).Button;
end;
{$endif DESIGN_SUBPROPERTY_EVENTS}

//------------------------------------------------------------------------------
// TTrackBar32StepperStyleProperty
// Property editor for TTrackBar32.Steppers class property.
//------------------------------------------------------------------------------
type
  TTrackBar32StepperStyleProperty = class(TClassProperty)
  public
    function GetAttributes: TPropertyAttributes; override;
    function GetValue: string; override;
    procedure GetValues(Proc: TGetStrProc); override;
    procedure SetValue(const Value: string); override;
  end;

function TTrackBar32StepperStyleProperty.GetAttributes: TPropertyAttributes;
begin
  Result := inherited GetAttributes;
  Result := Result - [paReadOnly] + [paValueList, paSortList, paRevertable, paVolatileSubProperties];
end;

function TTrackBar32StepperStyleProperty.GetValue: string;
var
  Style: TTrackBarStepperStyleClass;
begin
  Style := TTrackBar32(GetComponent(0)).StepperStyle;
  Result := Style.StyleName;
end;

procedure TTrackBar32StepperStyleProperty.GetValues(Proc: TGetStrProc);
var
  i: integer;
  StyleName: string;
begin
  for i := 0 to TTrackBarStepperStyle.StepperStyles.Count-1 do
  begin
    StyleName := TTrackBarStepperStyle.StepperStyles[i].StyleName;
    if (StyleName <> '') then
      Proc(StyleName);
  end;
end;

procedure TTrackBar32StepperStyleProperty.SetValue(const Value: string);
var
  Style: TTrackBarStepperStyleClass;
  i: Integer;
  Item: TTrackBar32;
begin
  Style := TTrackBarStepperStyle.StepperStyles.Find(Value);

  if (Style = nil) then
  begin
    for i := 0 to TTrackBarStepperStyle.StepperStyles.Count-1 do
      if (AnsiSameText(Value, TTrackBarStepperStyle.StepperStyles[i].StyleName)) then
      begin
        Style := TTrackBarStepperStyle.StepperStyles[i];
        break;
      end;
  end;

  for i := 0 to PropCount-1 do
  begin
    Item := TTrackBar32(GetComponent(i));

    if (Item.StepperStyle <> Style) and (csAncestor in Item.ComponentState) then
      raise Exception.Create('The selected property type doesn''t match the property type of the component introduced in an ancestor form');

    Item.StepperStyle := Style;
  end;

  Modified;
end;

//------------------------------------------------------------------------------
// TTrackBar32StepperEventEditor
// Property editor for TTrackBar32.Steppers events
//------------------------------------------------------------------------------
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
type
  TTrackBar32StepperEventEditor = class(TMethodPropertyProxy)
  protected
    function GetInstance: TPersistent; override;
  public
    function GetName: string; override;
  end;

function TTrackBar32StepperEventEditor.GetName: string;
begin
  Result := 'Steppers';
end;

function TTrackBar32StepperEventEditor.GetInstance: TPersistent;
begin
  Result := TTrackBar32(GetComponent(0)).Steppers;
end;
{$endif DESIGN_SUBPROPERTY_EVENTS}


//------------------------------------------------------------------------------
//
//      TRangeBar32 property editors
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// TRangeBar32ButtonLowStyleProperty
// Property editor for TRangeBar32.ButtonLow class property.
//------------------------------------------------------------------------------
type
  TRangeBar32ButtonLowStyleProperty = class(TButtonTrackBar32ButtonStyleProperty)
  protected
    function GetButtonStyle: TTrackBarButtonStyleClass; override;
    procedure SetButtonStyle(Value: TTrackBarButtonStyleClass); override;
  end;

function TRangeBar32ButtonLowStyleProperty.GetButtonStyle: TTrackBarButtonStyleClass;
begin
  Result := TRangeBar32(GetComponent(0)).ButtonStyleLow;
end;

procedure TRangeBar32ButtonLowStyleProperty.SetButtonStyle(Value: TTrackBarButtonStyleClass);
begin
  TRangeBar32(GetComponent(0)).ButtonStyleLow := Value;
end;

//------------------------------------------------------------------------------
// TRangeBar32ButtonHighStyleProperty
// Property editor for TRangeBar32.ButtonHigh class property.
//------------------------------------------------------------------------------
type
  TRangeBar32ButtonHighStyleProperty = class(TButtonTrackBar32ButtonStyleProperty)
  protected
    function GetButtonStyle: TTrackBarButtonStyleClass; override;
    procedure SetButtonStyle(Value: TTrackBarButtonStyleClass); override;
  end;

function TRangeBar32ButtonHighStyleProperty.GetButtonStyle: TTrackBarButtonStyleClass;
begin
  Result := TRangeBar32(GetComponent(0)).ButtonStyleHigh;
end;

procedure TRangeBar32ButtonHighStyleProperty.SetButtonStyle(Value: TTrackBarButtonStyleClass);
begin
  TRangeBar32(GetComponent(0)).ButtonStyleHigh := Value;
end;

//------------------------------------------------------------------------------
// TRangeBar32ButtonLowEventEditor
// TRangeBar32ButtonHighEventEditor
// Property editor for TRangeBar32.Button events
//------------------------------------------------------------------------------
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
type
  TRangeBar32ButtonLowEventEditor = class(TMethodPropertyProxy)
  protected
    function GetInstance: TPersistent; override;
  public
    function GetName: string; override;
  end;

function TRangeBar32ButtonLowEventEditor.GetName: string;
begin
  Result := 'ButtonLow';
end;

function TRangeBar32ButtonLowEventEditor.GetInstance: TPersistent;
begin
  Result := TRangeBar32(GetComponent(0)).ButtonLow;
end;

type
  TRangeBar32ButtonHighEventEditor = class(TMethodPropertyProxy)
  protected
    function GetInstance: TPersistent; override;
  public
    function GetName: string; override;
  end;

function TRangeBar32ButtonHighEventEditor.GetName: string;
begin
  Result := 'ButtonHigh';
end;

function TRangeBar32ButtonHighEventEditor.GetInstance: TPersistent;
begin
  Result := TRangeBar32(GetComponent(0)).ButtonHigh;
end;
{$endif DESIGN_SUBPROPERTY_EVENTS}

{$ifend} // TTrackBar32


//------------------------------------------------------------------------------
//
//      Design-time registration
//
//------------------------------------------------------------------------------
procedure Register;
begin
  RegisterComponents('Graphics32', [
    TPaintBox32,
    TImage32,
    TBitmap32List,
    TRangeBar,
    TGaugeBar,
{$if declared(TTrackBar32)}
    TTrackBar32,
    TRangeBar32,
{$ifend}
    TImgView32,
{$ifdef MSWINDOWS}
    TSyntheticImage32,
{$ENDIF}
    TColorPickerComponent,
    TColorPickerRGBA,
    TColorPickerHS,
    TColorPickerHSV,
    TColorPickerGTK,
    TColorSwatch
  ]);

  RegisterComponentEditor(TCustomImage32, TImage32Editor);

  RegisterPropertyEditor(TypeInfo(TColor32), nil, '', TColor32Property);
  RegisterPropertyEditor(TypeInfo(TBitmap32), nil, '', TBitmap32Property);
  RegisterPropertyEditor(TypeInfo(string), TBitmap32, 'ResamplerClassName', nil); // Hide from OI
  RegisterPropertyEditor(TypeInfo(TCustomResampler), TBitmap32, 'Resampler', TResamplerClassProperty);
  RegisterPropertyEditor(TypeInfo(string), TKernelResampler, 'KernelClassName', nil); // Hide from OI
  RegisterPropertyEditor(TypeInfo(TCustomKernel), TKernelResampler, 'Kernel', TKernelClassProperty);
  RegisterPropertyEditor(TypeInfo(TCustomColorScheme32), nil, '', TColorScheme32Property);

  {$IFNDEF FPC}
  {$IF CompilerVersion >= 25.0}
  // Register debug visualizers for TCustomBitmap32 and TColor32 in the Delphi IDE
  RegisterDebugVisualizers;
  {$IFEND}
  {$ENDIF}

{$if declared(TTrackBar32)}
  RegisterPropertyEditor(TypeInfo(string), TCustomTrackBar32, 'TrackStyleName', nil); // Hide from OI
  RegisterPropertyEditor(TypeInfo(TTrackBarTrackStyle), TCustomTrackBar32, 'Track', TTrackBar32TrackStyleProperty);
  RegisterPropertyEditor(TypeInfo(string), TCustomTrackBar32, 'TicksStyleName', nil); // Hide from OI
  RegisterPropertyEditor(TypeInfo(TTrackBarTicksStyle), TCustomTrackBar32, 'Ticks', TTrackBar32TicksStyleProperty);
  RegisterPropertyEditor(TypeInfo(string), TTrackBar32, 'ButtonStyleName', nil); // Hide from OI
  RegisterPropertyEditor(TypeInfo(TTrackBarButtonStyle), TTrackBar32, 'Button', TTrackBar32ButtonStyleProperty);
  RegisterPropertyEditor(TypeInfo(string), TTrackBar32, 'StepperStyleName', nil); // Hide from OI
  RegisterPropertyEditor(TypeInfo(TTrackBarStepperStyle), TTrackBar32, 'Steppers', TTrackBar32StepperStyleProperty);
  RegisterPropertyEditor(TypeInfo(string), TRangeBar32, 'ButtonStyleNameLow', nil); // Hide from OI
  RegisterPropertyEditor(TypeInfo(string), TRangeBar32, 'ButtonStyleNameHigh', nil); // Hide from OI
  RegisterPropertyEditor(TypeInfo(TTrackBarButtonStyle), TRangeBar32, 'ButtonLow', TRangeBar32ButtonLowStyleProperty);
  RegisterPropertyEditor(TypeInfo(TTrackBarButtonStyle), TRangeBar32, 'ButtonHigh', TRangeBar32ButtonHighStyleProperty);
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
  RegisterPropertyEditor(TypeInfo(TNotifyEvent), TCustomTrackBar32, 'TrackEvents', TTrackBar32TrackEventEditor);
  RegisterPropertyEditor(TypeInfo(TNotifyEvent), TCustomTrackBar32, 'TicksEvents', TTrackBar32TicksEventEditor);
  RegisterPropertyEditor(TypeInfo(TNotifyEvent), TCustomTrackBar32, 'CaptionsEvents', TTrackBar32CaptionsEventEditor);
  RegisterPropertyEditor(TypeInfo(TNotifyEvent), TCustomTrackBar32, 'LabelsEvents', TTrackBar32LabelsEventEditor);
  RegisterPropertyEditor(TypeInfo(TNotifyEvent), TTrackBar32, 'ButtonEvents', TTrackBar32ButtonEventEditor);
  RegisterPropertyEditor(TypeInfo(TNotifyEvent), TTrackBar32, 'SteppersEvents', TTrackBar32StepperEventEditor);
  RegisterPropertyEditor(TypeInfo(TNotifyEvent), TRangeBar32, 'ButtonLowEvents', TRangeBar32ButtonLowEventEditor);
  RegisterPropertyEditor(TypeInfo(TNotifyEvent), TRangeBar32, 'ButtonHighEvents', TRangeBar32ButtonHighEventEditor);
{$endif DESIGN_SUBPROPERTY_EVENTS}
{$ifend}
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

end.

