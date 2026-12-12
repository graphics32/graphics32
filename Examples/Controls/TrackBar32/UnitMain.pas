unit UnitMain;

interface

{$include GR32.inc}

{$if defined(FPC)}
{$message fatal 'This example does not support Lazarus'}
{$ifend}

uses
  Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs, StdCtrls,
  ExtCtrls, Buttons,
  Vcl.Samples.Spin,
  Vcl.ComCtrls,
  GR32, GR32_Image,
  GR32.Controls.TrackBar,
  GR32_ColorSwatch,
  GR32.Controls.ColorScheme;

type

  { TFormMain }

  TFormMain = class(TForm)
    PanelTrackbar: TPanel;
    TrackBar: TTrackBar32;
    StatusBar: TStatusBar;
    PanelSectionTrack: TPanel;
    LabelTrackStyle: TLabel;
    ComboBoxTrackStyle: TComboBox;
    CheckBoxTrackVisible: TCheckBox;
    LabelTrackSize: TLabel;
    SpinEditTrackSize: TSpinEdit;
    LabelTrackBorder: TLabel;
    ComboBoxTrackBorder: TComboBox;
    ColorSwatchTrackColor1: TColorSwatch;
    LabelTrackColor: TLabel;
    ColorDialog: TColorDialog;
    ColorSwatchTrackColor2: TColorSwatch;
    PanelSectionTicks: TPanel;
    LabelTicksLevels: TLabel;
    CheckBoxTicksTopLeft: TCheckBox;
    SpinEditTicksLevels: TSpinEdit;
    CheckBoxTicksBottomRight: TCheckBox;
    ScrollBoxProperties: TScrollBox;
    PanelSectionGeneral: TPanel;
    LabelAlign: TLabel;
    LabelOrientation: TLabel;
    LabelToolTip: TLabel;
    ComboBoxAlign: TComboBox;
    CheckBoxAutoSize: TCheckBox;
    ComboBoxOrientation: TComboBox;
    CheckBoxEnabled: TCheckBox;
    CheckBoxReverse: TCheckBox;
    ComboBoxToolTip: TComboBox;
    PanelSectionButton: TPanel;
    LabelButtonStyle: TLabel;
    LabelButtonSize: TLabel;
    LabelButtonBorder: TLabel;
    ComboBoxButtonStyle: TComboBox;
    CheckBoxButtonEnabled: TCheckBox;
    SpinEditButtonSize1: TSpinEdit;
    ComboBoxButtonBorder: TComboBox;
    CheckBoxButtonFocusRect: TCheckBox;
    LabelButtonOrientation: TLabel;
    ComboBoxButtonOrientation: TComboBox;
    SpinEditButtonSize2: TSpinEdit;
    LabelButtonSizeX: TLabel;
    PanelSectionLabels: TPanel;
    LabelLabelsLevels: TLabel;
    CheckBoxLabelsTopLeft: TCheckBox;
    SpinEditLabelsLevels: TSpinEdit;
    CheckBoxLabelsBottomRight: TCheckBox;
    LabelLabelsDisplayFormat: TLabel;
    ComboBoxLabelsDisplayFormat: TComboBox;
    PanelSectionCaptions: TPanel;
    LabelCaptionsDisplayFormat: TLabel;
    RadioButtonCaptionsAboveLeft: TRadioButton;
    RadioButtonCaptionsBelowRight: TRadioButton;
    ComboBoxCaptionsDisplayFormat: TComboBox;
    CheckBoxCaptionsVisible: TCheckBox;
    Label1: TLabel;
    ComboBoxTickStyle: TComboBox;
    RangeBar: TRangeBar32;
    PanelRangebar: TPanel;
    PanelTest: TPanel;
    Splitter1: TSplitter;
    CheckBoxParentColor: TCheckBox;
    PanelTrackbarHeader: TPanel;
    PanelRangebarHeader: TPanel;
    Label2: TLabel;
    ComboBoxColorScheme: TComboBox;
    PanelTop: TPanel;
    PanelBottom: TPanel;
    PanelSectionHeaderGeneral: TPanel;
    ButtonSectionExpandGeneral: TSpeedButton;
    PanelSectionHeaderButton: TPanel;
    ButtonSectionExpandButton: TSpeedButton;
    PanelSectionHeaderTrack: TPanel;
    ButtonSectionExpandTrack: TSpeedButton;
    PanelSectionHeaderTicks: TPanel;
    ButtonSectionExpandTicks: TSpeedButton;
    PanelSectionHeaderLabels: TPanel;
    ButtonSectionExpandLabels: TSpeedButton;
    PanelSectionHeaderCaptions: TPanel;
    ButtonSectionExpandCaptions: TSpeedButton;
    PanelSectionSteppers: TPanel;
    Label3: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    ComboBoxSteppersStyle: TComboBox;
    ComboBoxSteppersSymbol: TComboBox;
    ComboBoxSteppersOrientation: TComboBox;
    PanelSectionHeaderSteppers: TPanel;
    ButtonSectionExpandSteppers: TSpeedButton;
    CheckBoxSteppersVisible: TCheckBox;
    Label8: TLabel;
    ComboBoxSteppersLayout: TComboBox;
    Bitmap32List: TBitmap32List;
    procedure FormCreate(Sender: TObject);
    procedure ComboBoxAlignChange(Sender: TObject);
    procedure CheckBoxAutoSizeClick(Sender: TObject);
    procedure ComboBoxOrientationChange(Sender: TObject);
    procedure CheckBoxEnabledClick(Sender: TObject);
    procedure CheckBoxReverseClick(Sender: TObject);
    procedure TrackBarChanging(Sender: TObject);
    procedure TrackBarChange(Sender: TObject);
    procedure ComboBoxToolTipChange(Sender: TObject);
    procedure CheckBoxTrackVisibleClick(Sender: TObject);
    procedure ComboBoxTrackStyleChange(Sender: TObject);
    procedure ComboBoxTrackBorderChange(Sender: TObject);
    procedure SpinEditTrackSizeChange(Sender: TObject);
    procedure ColorSwatchTrackColor1Click(Sender: TObject);
    procedure ColorSwatchTrackColor2Click(Sender: TObject);
    procedure CheckBoxTicksTopLeftClick(Sender: TObject);
    procedure CheckBoxTicksBottomRightClick(Sender: TObject);
    procedure SpinEditTicksLevelsChange(Sender: TObject);
    procedure CheckBoxButtonEnabledClick(Sender: TObject);
    procedure CheckBoxButtonFocusRectClick(Sender: TObject);
    procedure ComboBoxButtonOrientationChange(Sender: TObject);
    procedure ComboBoxButtonStyleChange(Sender: TObject);
    procedure SpinEditButtonSize1Change(Sender: TObject);
    procedure SpinEditButtonSize2Change(Sender: TObject);
    procedure CheckBoxLabelsTopLeftClick(Sender: TObject);
    procedure CheckBoxLabelsBottomRightClick(Sender: TObject);
    procedure SpinEditLabelsLevelsChange(Sender: TObject);
    procedure ComboBoxLabelsDisplayFormatChange(Sender: TObject);
    procedure LabelButtonSizeXClick(Sender: TObject);
    procedure ComboBoxButtonBorderChange(Sender: TObject);
    procedure CheckBoxCaptionsVisibleClick(Sender: TObject);
    procedure RadioButtonCaptionsAboveLeftClick(Sender: TObject);
    procedure RadioButtonCaptionsBelowRightClick(Sender: TObject);
    procedure ComboBoxCaptionsDisplayFormatChange(Sender: TObject);
    procedure ComboBoxTickStyleChange(Sender: TObject);
    procedure CheckBoxParentColorClick(Sender: TObject);
    procedure ComboBoxColorSchemeChange(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure Splitter1Moved(Sender: TObject);
    procedure PanelHeaderClick(Sender: TObject);
    procedure CheckBoxSteppersVisibleClick(Sender: TObject);
    procedure ComboBoxSteppersStyleChange(Sender: TObject);
    procedure ComboBoxSteppersSymbolChange(Sender: TObject);
    procedure ComboBoxSteppersOrientationChange(Sender: TObject);
    procedure ComboBoxSteppersLayoutChange(Sender: TObject);
  private
    FChangeCount: integer;
    procedure BeginChange;
    procedure EndChange;
    function IsChanging: boolean;

    procedure SyncProperties;
    procedure ResetTrackBarSize;
    procedure CenterTrackBar;
    procedure UpdateColors;
  public
  end;

var
  FormMain: TFormMain;

implementation

{$R *.dfm}

uses
  Math,
  TypInfo,
  IOUtils,
  GR32.Examples,
  GR32_Paths,
  GR32_Brushes;

type
  TTrackBarTrackCracker = class(TTrackBarTrackStyle);
  TTrackBarTicksCracker = class(TTrackBarTicksStyle);
  TTrackBarLabelsCracker = class(TCustomTrackBarLabels);
  TTrackBarButtonCracker = class(TTrackBarButtonStyle);
  TTrackBarButtonSimpleCracker = class(TCustomTrackBarButtonStyleSimple);

procedure TFormMain.FormCreate(Sender: TObject);

  procedure LoadEnumValues(Items: TStrings; TypInfo: PTypeInfo);
  var
    Value: integer;
  begin
    Items.Clear;
    for Value := TypInfo.TypeData.MinValue to TypInfo.TypeData.MaxValue do
      Items.Add(GetEnumName(TypInfo, Value));
  end;

  procedure LoadColorSchemes;
  var
    Name: string;
    Schemes: TStringList;
  begin
    ComboBoxColorScheme.Items.Clear;
    ComboBoxColorScheme.Items.AddObject('(default)', nil);
    Schemes := TStringList.Create;
    try
      for Name in ColorSchemeManager32 do
        Schemes.Add(Name);
      Schemes.Sort;

      for Name in Schemes do
      ComboBoxColorScheme.Items.AddObject(Name, ColorSchemeManager32.FindColorScheme(Name));
    finally
      Schemes.Free;
    end;
  end;

  procedure SetupSectionButton;
  var
    ButtonStyle: TTrackBarButtonStyleClass;
  begin
    ComboBoxButtonStyle.Items.Clear;
    for ButtonStyle in TTrackBarButtonStyle.ButtonStyles do
      ComboBoxButtonStyle.Items.AddObject(ButtonStyle.StyleName, TObject(ButtonStyle));
  end;

  procedure SetupSectionSteppers;
  var
    StepperStyle: TTrackBarStepperStyleClass;
  begin
    ComboBoxSteppersStyle.Items.Clear;
    for StepperStyle in TTrackBarStepperStyle.StepperStyles do
      ComboBoxSteppersStyle.Items.AddObject(StepperStyle.StyleName, TObject(StepperStyle));

    LoadEnumValues(ComboBoxSteppersSymbol.Items, TypeInfo(TTrackBarStepperSymbol));
    LoadEnumValues(ComboBoxSteppersOrientation.Items, TypeInfo(TTrackBarElementOrientation));
    LoadEnumValues(ComboBoxSteppersLayout.Items, TypeInfo(TTrackBarStepperLayout));
  end;

  procedure SetupSections;
  begin
    // Collapse all sections...
    ButtonSectionExpandGeneral.Click;
    ButtonSectionExpandButton.Click;
    ButtonSectionExpandTrack.Click;
    ButtonSectionExpandTicks.Click;
    ButtonSectionExpandLabels.Click;
    ButtonSectionExpandCaptions.Click;

    // ...and then expand the General section
    ButtonSectionExpandGeneral.Click;
  end;

begin
  BeginChange;
  try

    LoadColorSchemes;
    SetupSectionButton;
    SetupSectionSteppers;
    SetupSections;

    PanelBottom.Height := PanelTest.Height div 2;
    ResetTrackBarSize;
    CenterTrackBar;
    UpdateColors;

  finally
    EndChange;
  end;
end;

procedure TFormMain.FormResize(Sender: TObject);
begin
  CenterTrackBar;
end;

procedure TFormMain.BeginChange;
begin
  Inc(FChangeCount);
end;

procedure TFormMain.EndChange;
begin
  if (FChangeCount = 1) then
    SyncProperties;

  Dec(FChangeCount);
end;

function TFormMain.IsChanging: boolean;
begin
  Result := (FChangeCount > 0);
end;

procedure TFormMain.ResetTrackBarSize;
begin
  if (TrackBar.AutoSize) then
    exit;

  case TrackBar.Orientation of
    TTrackBarOrientation.Horizontal:
      begin
        TrackBar.Width := 200;
        TrackBar.Height := 60;

        RangeBar.Width := 200;
        RangeBar.Height := 60;
      end;

    TTrackBarOrientation.Vertical:
      begin
        TrackBar.Width := 60;
        TrackBar.Height := 200;

        RangeBar.Width := 60;
        RangeBar.Height := 200;
      end;
  end;
end;

procedure TFormMain.SyncProperties;

  function ResolveColor(Item: TColorSchemeElement; Color: TColor32): TColor32;
  begin
    if (Color = clDefault32) then
      Result := TrackBar.GetItemColor(Item)
    else
      Result := Color;
  end;

var
  PropInfo: PPropInfo;
begin
  BeginChange;
  try
    (*
    ** General
    *)
    CheckBoxAutoSize.Checked := TrackBar.AutoSize;
    CheckBoxEnabled.Checked := TrackBar.Enabled;
    CheckBoxReverse.Checked := TrackBar.Reverse;

    ComboBoxColorScheme.ItemIndex := ComboBoxColorScheme.Items.IndexOfObject(TrackBar.ColorScheme);
    ComboBoxAlign.ItemIndex := Ord(TrackBar.Align);
    ComboBoxOrientation.ItemIndex := Ord(TrackBar.Orientation);

    (*
    ** ToolTip
    *)
    if (TrackBar.ToolTip.Enabled) then
      ComboBoxToolTip.ItemIndex := Ord(TrackBar.ToolTip.DisplayFormat)+1
    else
      ComboBoxToolTip.ItemIndex := 0;

    (*
    ** TrackStyle
    *)
    CheckBoxTrackVisible.Checked := TrackBar.Track.Visible;
    if (TrackBar.TrackStyle = TTrackBarTrackStyleSimple) then
      ComboBoxTrackStyle.ItemIndex := 0
    else
    if (TrackBar.TrackStyle = TTrackBarTrackStyleGradient) then
      ComboBoxTrackStyle.ItemIndex := 1;
    ComboBoxTrackBorder.ItemIndex := Ord(TTrackBarTrackCracker(TrackBar.Track).BorderStyle);
    SpinEditTrackSize.Value := TTrackBarTrackCracker(TrackBar.Track).Size;
    ColorSwatchTrackColor1.Color := ResolveColor(TColorSchemeElement.Track, TTrackBarTrackCracker(TrackBar.Track).Color);
    ColorSwatchTrackColor2.Visible := (TrackBar.TrackStyle = TTrackBarTrackStyleGradient);
    if (ColorSwatchTrackColor2.Visible) then
      ColorSwatchTrackColor2.Color := ResolveColor(TColorSchemeElement.Track, TTrackBarTrackStyleGradient(TrackBar.Track).EndColor);

    (*
    ** Ticks
    *)
    CheckBoxTicksTopLeft.Checked := TrackBar.Ticks.Visible and (TTrackBarPosition.TopLeft in TTrackBarTicksCracker(TrackBar.Ticks).Position);
    CheckBoxTicksBottomRight.Checked := TrackBar.Ticks.Visible and (TTrackBarPosition.BottomRight in TTrackBarTicksCracker(TrackBar.Ticks).Position);
    if (TrackBar.TicksStyle = TTrackBarTicksStyleSimple) then
    begin
      SpinEditTicksLevels.Value := TTrackBarTicksStyleSimple(TrackBar.Ticks).Frequency;
      LabelTicksLevels.Caption := 'Freq.:';
    end else
    if (TrackBar.TicksStyle = TTrackBarTicksStyleAdvanced) then
    begin
      SpinEditTicksLevels.Value := TTrackBarTicksStyleAdvanced(TrackBar.Ticks).Levels;
      LabelTicksLevels.Caption := 'Levels:';
    end;

    (*
    ** Labels
    *)
    CheckBoxLabelsTopLeft.Checked := (TTrackBarPosition.TopLeft in TTrackBarLabelsCracker(TrackBar.Labels).Position);
    CheckBoxLabelsBottomRight.Checked := (TTrackBarPosition.BottomRight in TTrackBarLabelsCracker(TrackBar.Labels).Position);
    SpinEditLabelsLevels.Value := TTrackBarLabelsCracker(TrackBar.Labels).Levels;
    ComboBoxLabelsDisplayFormat.ItemIndex := Ord(TTrackBarLabelsCracker(TrackBar.Labels).DisplayFormat);

    (*
    ** Button
    *)
    ComboBoxButtonStyle.ItemIndex := ComboBoxButtonStyle.Items.IndexOfObject(TObject(TrackBar.ButtonStyle));
    CheckBoxButtonEnabled.Checked := TTrackBarButtonCracker(TrackBar.Button).Enabled;
    if (CheckBoxButtonFocusRect.Enabled) then
      CheckBoxButtonFocusRect.Checked := TTrackBarButtonCracker(TrackBar.Button).FocusRect;
    if (ComboBoxButtonOrientation.Enabled) then
      ComboBoxButtonOrientation.ItemIndex := Ord(TTrackBarButtonCracker(TrackBar.Button).Orientation);
    if (TrackBar.Button is TCustomTrackBarButtonStyleSimple) then
    begin
      SpinEditButtonSize1.Value := TCustomTrackBarButtonStyleSimple(TrackBar.Button).Width;
      SpinEditButtonSize2.Value := TCustomTrackBarButtonStyleSimple(TrackBar.Button).Height;
      SpinEditButtonSize2.Enabled := True;
      LabelButtonSizeX.Enabled := True;
    end else
    begin
      ComboBoxButtonBorder.ItemIndex := -1;
      PropInfo := GetPropInfo(TrackBar.Button, 'Size', []);
      if (PropInfo <> nil) then
        SpinEditButtonSize1.Value := GetPropValue(TrackBar.Button, PropInfo, False)
      else
        SpinEditButtonSize1.Text := '';
      SpinEditButtonSize2.Text := '';
      SpinEditButtonSize2.Enabled := False;
      LabelButtonSizeX.Enabled := False;
    end;
    PropInfo := GetPropInfo(TrackBar.Button, 'BorderStyle', []);
    if (PropInfo <> nil) then
      ComboBoxButtonBorder.ItemIndex := GetPropValue(TrackBar.Button, PropInfo, False)
    else
      ComboBoxButtonBorder.ItemIndex := -1;

    (*
    ** Steppers
    *)
    ComboBoxSteppersStyle.ItemIndex := ComboBoxSteppersStyle.Items.IndexOfObject(TObject(TrackBar.StepperStyle));
    CheckBoxSteppersVisible.Checked := TrackBar.Steppers.Visible;
    PropInfo := GetPropInfo(TrackBar.Steppers, 'Symbol', []);
    if (PropInfo <> nil) then
      ComboBoxSteppersSymbol.ItemIndex := GetPropValue(TrackBar.Steppers, PropInfo, False)
    else
      ComboBoxSteppersSymbol.ItemIndex := -1;
    PropInfo := GetPropInfo(TrackBar.Steppers, 'Orientation', []);
    if (PropInfo <> nil) then
      ComboBoxSteppersOrientation.ItemIndex := GetPropValue(TrackBar.Steppers, PropInfo, False)
    else
      ComboBoxSteppersOrientation.ItemIndex := -1;
    ComboBoxSteppersLayout.ItemIndex := Ord(TrackBar.Steppers.Layout);

    (*
    ** Captions
    *)
    CheckBoxCaptionsVisible.Checked := TrackBar.Captions.Visible;
    RadioButtonCaptionsAboveLeft.Checked := (TrackBar.Captions.Position = TTrackBarCaptionPosition.AboveLeft);
    RadioButtonCaptionsBelowRight.Checked := (TrackBar.Captions.Position = TTrackBarCaptionPosition.BelowRight);
    ComboBoxCaptionsDisplayFormat.ItemIndex := Ord(TTrackBarCaptions(TrackBar.Captions).CaptionValue.DisplayFormat);

  finally
    EndChange;
  end;
end;

procedure TFormMain.CenterTrackBar;
begin
  TrackBar.Left := (TrackBar.Parent.Width - TrackBar.Width) div 2;
  TrackBar.Top := (TrackBar.Parent.Height - TrackBar.Height) div 2;

  RangeBar.Left := (RangeBar.Parent.Width - RangeBar.Width) div 2;
  RangeBar.Top := (RangeBar.Parent.Height - RangeBar.Height) div 2;
end;

procedure TFormMain.UpdateColors;
var
  Color: TColor;
begin
  Color := TrackBar.CurrentColorScheme.Colors[TColorSchemeElement.Default].Default;
  PanelTrackbar.Color := Color;
  PanelRangebar.Color := Color;

  if (not CheckBoxParentColor.Checked) then
  begin
    // Give the control a color that has contrast against the background
    // so we can see the extent of the control.
    // TODO : Solve this algorithmically instead of hard-casing each scheme
    if (TColorSchemeTrait.Dark in TrackBar.CurrentColorScheme.Traits) then
      Color := $00383636
    else
      Color := clSilver;

    Trackbar.Color := Color;
    Rangebar.Color := Color;
  end;
end;

//------------------------------------------------------------------------------
//
//      TTrackBar event handlers
//
//------------------------------------------------------------------------------
procedure TFormMain.TrackBarChange(Sender: TObject);
begin
  if (Sender is TTrackBar32) then
    StatusBar.SimpleText := Format('Changed - Position: %d; Value: %.2n', [TTrackBar32(Sender).Position, TTrackBar32(Sender).Value])
  else
  if (Sender is TRangeBar32) then
    StatusBar.SimpleText := Format('Changed - Position: [%d - %d]; Value: [%.2n - %.2n]',
      [TRangeBar32(Sender).PositionLow, TRangeBar32(Sender).PositionHigh, TRangeBar32(Sender).ValueLow, TRangeBar32(Sender).ValueHigh]);
end;

procedure TFormMain.TrackBarChanging(Sender: TObject);
begin
  if (Sender is TTrackBar32) then
    StatusBar.SimpleText := Format('Changing - Position: %d; Value: %.2n', [TTrackBar32(Sender).Position, TTrackBar32(Sender).Value])
  else
  if (Sender is TRangeBar32) then
    StatusBar.SimpleText := Format('Changing - Position: [%d - %d]; Value: [%.2n - %.2n]',
      [TRangeBar32(Sender).PositionLow, TRangeBar32(Sender).PositionHigh, TRangeBar32(Sender).ValueLow, TRangeBar32(Sender).ValueHigh]);
end;

//------------------------------------------------------------------------------
//
//      TTrackBar properties
//
//------------------------------------------------------------------------------
procedure TFormMain.CheckBoxAutoSizeClick(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TrackBar.AutoSize := TCheckBox(Sender).Checked;
    RangeBar.AutoSize := TCheckBox(Sender).Checked;

    ResetTrackBarSize;

  finally
    EndChange;
  end;
end;

procedure TFormMain.CheckBoxEnabledClick(Sender: TObject);
begin
  TrackBar.Enabled := TCheckBox(Sender).Checked;
  RangeBar.Enabled := TCheckBox(Sender).Checked;
end;

procedure TFormMain.CheckBoxReverseClick(Sender: TObject);
begin
  TrackBar.Reverse := TCheckBox(Sender).Checked;
  RangeBar.Reverse := TCheckBox(Sender).Checked;
end;

procedure TFormMain.ComboBoxAlignChange(Sender: TObject);
var
  OldAlign: TAlign;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    OldAlign := TrackBar.Align;

    TrackBar.Align := TAlign(TComboBox(Sender).ItemIndex);
    RangeBar.Align := TAlign(TComboBox(Sender).ItemIndex);

    if (OldAlign = alClient) then
      ResetTrackBarSize;

    case TrackBar.Align of
      alNone:
        begin
          case TrackBar.Orientation of
            TTrackBarOrientation.Horizontal:
              begin
                if (not TrackBar.AutoSize) then
                  TrackBar.Height := 60;
                TrackBar.Width := 200;

                if (not RangeBar.AutoSize) then
                  RangeBar.Height := 60;
                RangeBar.Width := 200;
              end;

            TTrackBarOrientation.Vertical:
              begin
                if (not TrackBar.AutoSize) then
                  TrackBar.Width := 60;
                TrackBar.Height := 200;

                if (not RangeBar.AutoSize) then
                  RangeBar.Width := 60;
                RangeBar.Height := 200;
              end;
          end;

          CenterTrackBar;
        end;

      alLeft, alRight:
        begin
          TrackBar.Orientation := TTrackBarOrientation.Vertical;
          RangeBar.Orientation := TTrackBarOrientation.Vertical;
        end;

      alTop, alBottom:
        begin
          TrackBar.Orientation := TTrackBarOrientation.Horizontal;
          RangeBar.Orientation := TTrackBarOrientation.Horizontal;
        end;
    end;

  finally
    EndChange;
  end;
end;

procedure TFormMain.ComboBoxOrientationChange(Sender: TObject);
var
  OldWidth, OldHeight: integer;
  OldAlign: TAlign;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    OldWidth := TrackBar.Width;
    OldHeight := TrackBar.Height;
    OldAlign := TrackBar.Align;

    TrackBar.Orientation := TTrackBarOrientation(TComboBox(Sender).ItemIndex);
    RangeBar.Orientation := TTrackBarOrientation(TComboBox(Sender).ItemIndex);

    case TrackBar.Orientation of
      TTrackBarOrientation.Horizontal:
        begin
          if (TrackBar.Align = alLeft) then
            TrackBar.Align := alTop
          else
          if (TrackBar.Align = alRight) then
            TrackBar.Align := alBottom;

          if (OldAlign in [alNone, alLeft, alRight]) then
          begin
            TrackBar.Height := OldWidth;
            TrackBar.Width := OldHeight;
          end;

          if (RangeBar.Align = alLeft) then
            RangeBar.Align := alTop
          else
          if (RangeBar.Align = alRight) then
            RangeBar.Align := alBottom;

          if (OldAlign in [alNone, alLeft, alRight]) then
          begin
            RangeBar.Height := OldWidth;
            RangeBar.Width := OldHeight;
          end;
        end;

      TTrackBarOrientation.Vertical:
        begin
          if (TrackBar.Align = alTop) then
            TrackBar.Align := alLeft
          else
          if (TrackBar.Align = alBottom) then
            TrackBar.Align := alRight;

          if (OldAlign in [alNone, alTop, alBottom]) then
          begin
            TrackBar.Width := OldHeight;
            TrackBar.Height := OldWidth;
          end;

          if (RangeBar.Align = alTop) then
            RangeBar.Align := alLeft
          else
          if (RangeBar.Align = alBottom) then
            RangeBar.Align := alRight;

          if (OldAlign in [alNone, alTop, alBottom]) then
          begin
            RangeBar.Width := OldHeight;
            RangeBar.Height := OldWidth;
          end;
        end;
    end;

    if (TrackBar.Align = alNone) then
    begin
      TrackBar.Left := (TrackBar.Parent.Width - TrackBar.Width) div 2;
      TrackBar.Top := (TrackBar.Parent.Height - TrackBar.Height) div 2;
    end;
    if (RangeBar.Align = alNone) then
    begin
      RangeBar.Left := (RangeBar.Parent.Width - RangeBar.Width) div 2;
      RangeBar.Top := (RangeBar.Parent.Height - RangeBar.Height) div 2;
    end;

  finally
    EndChange;
  end;
end;

//------------------------------------------------------------------------------
//
//      TTrackBar.Button properties
//
//------------------------------------------------------------------------------
procedure TFormMain.CheckBoxButtonEnabledClick(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TrackBar.Button.Enabled := TCheckBox(Sender).Checked;

    RangeBar.ButtonLow.Enabled := TCheckBox(Sender).Checked;
    RangeBar.ButtonHigh.Enabled := TCheckBox(Sender).Checked;

  finally
    EndChange;
  end;
end;

procedure TFormMain.CheckBoxButtonFocusRectClick(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TTrackBarButtonCracker(TrackBar.Button).FocusRect := TCheckBox(Sender).Checked;

    TTrackBarButtonCracker(RangeBar.ButtonLow).FocusRect := TCheckBox(Sender).Checked;
    TTrackBarButtonCracker(RangeBar.ButtonHigh).FocusRect := TCheckBox(Sender).Checked;

  finally
    EndChange;
  end;
end;

procedure TFormMain.ComboBoxButtonStyleChange(Sender: TObject);
var
  Filename: string;
const
  sBitmap = 'sprite2.bmp';
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TrackBar.ButtonStyle := TTrackBarButtonStyleClass(TComboBox(Sender).Items.Objects[TComboBox(Sender).ItemIndex]);

    RangeBar.ButtonStyleLow := TrackBar.ButtonStyle;
    RangeBar.ButtonStyleHigh := TrackBar.ButtonStyle;

    CheckBoxButtonFocusRect.Enabled := IsPublishedProp(TrackBar.Button, 'FocusRect');
    ComboBoxButtonOrientation.Enabled := IsPublishedProp(TrackBar.Button, 'Orientation');
    ComboBoxButtonBorder.Enabled := IsPublishedProp(TrackBar.Button, 'BorderStyle');
    SpinEditButtonSize2.Enabled := IsPublishedProp(TrackBar.Button, 'Height');

    if (TrackBar.ButtonStyle = TTrackBarButtonStyleBitmap) then
    begin
      TTrackBarButtonStyleBitmap(TrackBar.Button).DrawMode := TButtonStyleBitmapDrawMode.AutoSize;

      if (Graphics32Examples.MediaFileExists(sBitmap)) then
      begin
        Filename := TPath.Combine(Graphics32Examples.MediaFolder, sBitmap);
        TTrackBarButtonStyleBitmap(TrackBar.Button).Bitmap.LoadFromFile(Filename);
        TTrackBarButtonStyleBitmap(TrackBar.Button).Transparent := True;
      end;
    end else
    if (TrackBar.ButtonStyle = TTrackBarButtonStylePeepHole) then
      TTrackBarButtonStylePeepHole(TrackBar.Button).Margin := 4
    else
    if (TrackBar.ButtonStyle = TTrackBarButtonStyleColor) or (TrackBar.ButtonStyle = TTrackBarButtonStyleColorRound) then
      SetOrdProp(TrackBar.Button, 'Color', NativeInt(clDeepPink32));

    RangeBar.ButtonLow.Assign(TrackBar.Button);
    RangeBar.ButtonHigh.Assign(TrackBar.Button);

    if (RangeBar.ButtonStyleLow = TTrackBarButtonStyleArrow) then
    begin
      TTrackBarButtonStyleArrow(RangeBar.ButtonLow).Direction := TArrowDirection.DownRight;
      TTrackBarButtonStyleArrow(RangeBar.ButtonHigh).Direction := TArrowDirection.UpLeft;
    end else
    if (RangeBar.ButtonStyleLow = TTrackBarButtonStyleRangeThumb) then
    begin
      TTrackBarButtonStyleRangeThumb(RangeBar.ButtonLow).RangeThumb := TRangeThumb.Lower;
      TTrackBarButtonStyleRangeThumb(RangeBar.ButtonHigh).RangeThumb := TRangeThumb.Upper;
    end;
  finally
    EndChange;
  end;
end;

procedure TFormMain.SpinEditButtonSize1Change(Sender: TObject);
var
  PropInfo: PPropInfo;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    if (TrackBar.Button is TCustomTrackBarButtonStyleSimple) then
    begin
      TCustomTrackBarButtonStyleSimple(TrackBar.Button).Width := TSpinEdit(Sender).Value;

      TCustomTrackBarButtonStyleSimple(RangeBar.ButtonLow).Width := TSpinEdit(Sender).Value;
      TCustomTrackBarButtonStyleSimple(RangeBar.ButtonHigh).Width := TSpinEdit(Sender).Value;
    end else
    begin
      PropInfo := GetPropInfo(TrackBar.Button, 'Size', []);
      if (PropInfo <> nil) then
      begin
        SetPropValue(TrackBar.Button, PropInfo, TSpinEdit(Sender).Value);

        SetPropValue(RangeBar.ButtonLow, PropInfo, TSpinEdit(Sender).Value);
        SetPropValue(RangeBar.ButtonHigh, PropInfo, TSpinEdit(Sender).Value);
      end;
    end;

  finally
    EndChange;
  end;
end;

procedure TFormMain.SpinEditButtonSize2Change(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    if (TrackBar.Button is TCustomTrackBarButtonStyleSimple) then
    begin
      TCustomTrackBarButtonStyleSimple(TrackBar.Button).Height := TSpinEdit(Sender).Value;

      TCustomTrackBarButtonStyleSimple(RangeBar.ButtonLow).Height := TSpinEdit(Sender).Value;
      TCustomTrackBarButtonStyleSimple(RangeBar.ButtonHigh).Height := TSpinEdit(Sender).Value;
    end;

  finally
    EndChange;
  end;
end;

procedure TFormMain.LabelButtonSizeXClick(Sender: TObject);
var
  n: integer;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    n := TCustomTrackBarButtonStyleSimple(TrackBar.Button).Width;
    TCustomTrackBarButtonStyleSimple(TrackBar.Button).Width := TCustomTrackBarButtonStyleSimple(TrackBar.Button).Height;
    TCustomTrackBarButtonStyleSimple(TrackBar.Button).Height := n;

    TCustomTrackBarButtonStyleSimple(RangeBar.ButtonLow).Width := TCustomTrackBarButtonStyleSimple(TrackBar.Button).Width;
    TCustomTrackBarButtonStyleSimple(RangeBar.ButtonLow).Height := TCustomTrackBarButtonStyleSimple(TrackBar.Button).Height;
    TCustomTrackBarButtonStyleSimple(RangeBar.ButtonHigh).Width := TCustomTrackBarButtonStyleSimple(TrackBar.Button).Width;
    TCustomTrackBarButtonStyleSimple(RangeBar.ButtonHigh).Height := TCustomTrackBarButtonStyleSimple(TrackBar.Button).Height;

  finally
    EndChange;
  end;
end;

procedure TFormMain.PanelHeaderClick(Sender: TObject);
var
  Panel: TPanel;
  GroupPanel: TPanel;
  Button: TSpeedButton;
begin
  if (Sender is TPanel) then
  begin
    Panel := TPanel(Sender);
    Button := Panel.Controls[0] as TSpeedButton;
  end else
  if (Sender is TSpeedButton) and (TControl(Sender).Parent is TPanel) then
  begin
    Button := TSpeedButton(Sender);
    Panel := TPanel(Button.Parent);
  end else
    exit;

  GroupPanel := TPanel(Panel.Parent);
  GroupPanel.AutoSize := not GroupPanel.AutoSize;

  if (not GroupPanel.AutoSize) then
  begin
    // Now expanded
    GroupPanel.Height := Panel.Height;
    Button.Caption := '▼';
  end else
    // Now collapsed
    Button.Caption := '▶';
end;

procedure TFormMain.ComboBoxButtonBorderChange(Sender: TObject);
var
  PropInfo: PPropInfo;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TTrackBarButtonSimpleCracker(TrackBar.Button).BorderStyle := TTrackBarBorderStyle(TComboBox(Sender).ItemIndex);
    TTrackBarButtonSimpleCracker(RangeBar.ButtonLow).BorderStyle := TTrackBarButtonSimpleCracker(TrackBar.Button).BorderStyle;
    TTrackBarButtonSimpleCracker(RangeBar.ButtonHigh).BorderStyle := TTrackBarButtonSimpleCracker(TrackBar.Button).BorderStyle;

    PropInfo := GetPropInfo(TrackBar.Button, 'InnerBorderStyle', []);
    if (PropInfo <> nil) then
    begin
      SetPropValue(TrackBar.Button, PropInfo, TComboBox(Sender).ItemIndex);

      SetPropValue(RangeBar.ButtonLow, PropInfo, TComboBox(Sender).ItemIndex);
      SetPropValue(RangeBar.ButtonHigh, PropInfo, TComboBox(Sender).ItemIndex);
    end;

  finally
    EndChange;
  end;
end;

procedure TFormMain.ComboBoxButtonOrientationChange(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TTrackBarButtonCracker(TrackBar.Button).Orientation := TTrackBarElementOrientation(TComboBox(Sender).ItemIndex);

    TTrackBarButtonCracker(RangeBar.ButtonLow).Orientation := TTrackBarButtonCracker(TrackBar.Button).Orientation;
    TTrackBarButtonCracker(RangeBar.ButtonHigh).Orientation := TTrackBarButtonCracker(TrackBar.Button).Orientation;

  finally
    EndChange;
  end;
end;

//------------------------------------------------------------------------------
//
//      TTrackBar.Steppers properties
//
//------------------------------------------------------------------------------
procedure TFormMain.CheckBoxSteppersVisibleClick(Sender: TObject);
begin
  TrackBar.Steppers.Visible := TCheckBox(Sender).Checked;
end;

procedure TFormMain.ComboBoxSteppersStyleChange(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TrackBar.StepperStyle := TTrackBarStepperStyleClass(TComboBox(Sender).Items.Objects[TComboBox(Sender).ItemIndex]);

    ComboBoxSteppersOrientation.Enabled := IsPublishedProp(TrackBar.Steppers, 'Orientation');
    ComboBoxSteppersSymbol.Enabled := IsPublishedProp(TrackBar.Steppers, 'Symbol');

    if (TrackBar.StepperStyle = TTrackBarStepperStyleBitmap) then
    begin
      TTrackBarStepperStyleBitmap(TrackBar.Steppers).DrawMode := TButtonStyleBitmapDrawMode.AutoSize;
      TTrackBarStepperStyleBitmap(TrackBar.Steppers).Transparent := True;

      TTrackBarStepperStyleBitmap(TrackBar.Steppers).BitmapDecrement.Assign(Bitmap32List.Bitmap[0]);
      TTrackBarStepperStyleBitmap(TrackBar.Steppers).BitmapIncrement.Assign(Bitmap32List.Bitmap[1]);
    end;
  finally
    EndChange;
  end;
end;

procedure TFormMain.ComboBoxSteppersSymbolChange(Sender: TObject);
var
  PropInfo: PPropInfo;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    PropInfo := GetPropInfo(TrackBar.Steppers, 'Symbol', []);
    if (PropInfo <> nil) then
      SetPropValue(TrackBar.Steppers, PropInfo, TComboBox(Sender).ItemIndex);

  finally
    EndChange;
  end;
end;

procedure TFormMain.ComboBoxSteppersOrientationChange(Sender: TObject);
var
  PropInfo: PPropInfo;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    PropInfo := GetPropInfo(TrackBar.Steppers, 'Orientation', []);
    if (PropInfo <> nil) then
      SetPropValue(TrackBar.Steppers, PropInfo, TComboBox(Sender).ItemIndex);

  finally
    EndChange;
  end;
end;

procedure TFormMain.ComboBoxSteppersLayoutChange(Sender: TObject);
var
  PropInfo: PPropInfo;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    PropInfo := GetPropInfo(TrackBar.Steppers, 'Layout', []);
    if (PropInfo <> nil) then
      SetPropValue(TrackBar.Steppers, PropInfo, TComboBox(Sender).ItemIndex);

  finally
    EndChange;
  end;
end;

//------------------------------------------------------------------------------
//
//      TTrackBar.Ticks properties
//
//------------------------------------------------------------------------------
procedure TFormMain.ComboBoxTickStyleChange(Sender: TObject);
var
  SavePosition: TTrackBarPositions;
  SaveVisible: boolean;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    SavePosition := TTrackBarTicksCracker(TrackBar.Ticks).Position;
    SaveVisible := TrackBar.Ticks.Visible;

    case ComboBoxTickStyle.ItemIndex of
      0: TrackBar.TicksStyle := TTrackBarTicksStyleSimple;
      1: TrackBar.TicksStyle := TTrackBarTicksStyleAdvanced;
    end;

    TTrackBarTicksCracker(TrackBar.Ticks).Position := SavePosition;
    TrackBar.Ticks.Visible := SaveVisible;

    RangeBar.TicksStyle := TrackBar.TicksStyle;
    RangeBar.Ticks.Assign(TrackBar.Ticks);

  finally
    EndChange;
  end;
end;

procedure TFormMain.CheckBoxTicksTopLeftClick(Sender: TObject);
var
  Positions: TTrackBarPositions;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    Positions := TTrackBarTicksCracker(TrackBar.Ticks).Position;

    if (TCheckBox(Sender).Checked) then
      Include(Positions, TTrackBarPosition.TopLeft)
    else
      Exclude(Positions, TTrackBarPosition.TopLeft);

    TTrackBarTicksCracker(TrackBar.Ticks).Position := Positions;
    TTrackBarTicksCracker(TrackBar.Ticks).Visible := (Positions <> []);

    RangeBar.Ticks.Assign(TrackBar.Ticks);

  finally
    EndChange;
  end;
end;

procedure TFormMain.CheckBoxTicksBottomRightClick(Sender: TObject);
var
  Positions: TTrackBarPositions;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    Positions := TTrackBarTicksCracker(TrackBar.Ticks).Position;

    if (TCheckBox(Sender).Checked) then
      Include(Positions, TTrackBarPosition.BottomRight)
    else
      Exclude(Positions, TTrackBarPosition.BottomRight);

    TTrackBarTicksCracker(TrackBar.Ticks).Position := Positions;
    TTrackBarTicksCracker(TrackBar.Ticks).Visible := (Positions <> []);

    RangeBar.Ticks.Assign(TrackBar.Ticks);

  finally
    EndChange;
  end;
end;

procedure TFormMain.SpinEditTicksLevelsChange(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    if (TrackBar.TicksStyle = TTrackBarTicksStyleSimple) then
      TTrackBarTicksStyleSimple(TrackBar.Ticks).Frequency := TSpinEdit(Sender).Value
    else
    if (TrackBar.TicksStyle = TTrackBarTicksStyleAdvanced) then
      TTrackBarTicksStyleAdvanced(TrackBar.Ticks).Levels := TSpinEdit(Sender).Value;

    RangeBar.Ticks.Assign(TrackBar.Ticks);

  finally
    EndChange;
  end;
end;

//------------------------------------------------------------------------------
//
//      TTrackBar.Labels properties
//
//------------------------------------------------------------------------------
procedure TFormMain.CheckBoxLabelsBottomRightClick(Sender: TObject);
var
  Positions: TTrackBarPositions;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    Positions := TTrackBarLabelsCracker(TrackBar.Labels).Position;

    if (TCheckBox(Sender).Checked) then
      Include(Positions, TTrackBarPosition.BottomRight)
    else
      Exclude(Positions, TTrackBarPosition.BottomRight);

    TTrackBarLabelsCracker(TrackBar.Labels).Position := Positions;
    TTrackBarLabelsCracker(TrackBar.Labels).Visible := (Positions <> []);

    RangeBar.Labels.Assign(TrackBar.Labels);

  finally
    EndChange;
  end;
end;

procedure TFormMain.CheckBoxLabelsTopLeftClick(Sender: TObject);
var
  Positions: TTrackBarPositions;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    Positions := TTrackBarLabelsCracker(TrackBar.Labels).Position;

    if (TCheckBox(Sender).Checked) then
      Include(Positions, TTrackBarPosition.TopLeft)
    else
      Exclude(Positions, TTrackBarPosition.TopLeft);

    TTrackBarLabelsCracker(TrackBar.Labels).Position := Positions;
    TTrackBarLabelsCracker(TrackBar.Labels).Visible := (Positions <> []);

    RangeBar.Labels.Assign(TrackBar.Labels);

  finally
    EndChange;
  end;
end;

procedure TFormMain.CheckBoxParentColorClick(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TrackBar.ParentColor := TCheckBox(Sender).Checked;
    RangeBar.ParentColor := TCheckBox(Sender).Checked;

    UpdateColors;

  finally
    EndChange;
  end;
end;

procedure TFormMain.SpinEditLabelsLevelsChange(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TTrackBarLabelsCracker(TrackBar.Labels).Levels := TSpinEdit(Sender).Value;

    RangeBar.Labels.Assign(TrackBar.Labels);

  finally
    EndChange;
  end;
end;

procedure TFormMain.ComboBoxLabelsDisplayFormatChange(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TTrackBarLabelsCracker(TrackBar.Labels).DisplayFormat := TTrackBarDisplayFormat(TComboBox(Sender).ItemIndex);

    if (TTrackBarLabelsCracker(TrackBar.Labels).DisplayFormat = TTrackBarDisplayFormat.Custom) then
      TTrackBarLabelsCracker(TrackBar.Labels).FormatString := '[%1:.*n]';

    RangeBar.Labels.Assign(TrackBar.Labels);

  finally
    EndChange;
  end;
end;

//------------------------------------------------------------------------------
//
//      TTrackBar.ToolTip properties
//
//------------------------------------------------------------------------------
procedure TFormMain.ComboBoxToolTipChange(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TrackBar.ToolTip.Enabled := (ComboBoxToolTip.ItemIndex <> 0);

    if (TrackBar.ToolTip.Enabled) then
    begin
      TrackBar.ToolTip.DisplayFormat := TTrackBarDisplayFormat(ComboBoxToolTip.ItemIndex-1);

      if (TrackBar.ToolTip.DisplayFormat = TTrackBarDisplayFormat.Custom) then
        TrackBar.ToolTip.FormatString := 'The value is: %1:.*n';
    end;

    RangeBar.ToolTip.Assign(TrackBar.ToolTip);

  finally
    EndChange;
  end;
end;

//------------------------------------------------------------------------------
//
//      TTrackBar.Track properties
//
//------------------------------------------------------------------------------
procedure TFormMain.CheckBoxTrackVisibleClick(Sender: TObject);
begin
  TrackBar.Track.Visible := TCheckBox(Sender).Checked;
  RangeBar.Track.Assign(TrackBar.Track);
end;

procedure TFormMain.ComboBoxTrackBorderChange(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TTrackBarTrackCracker(TrackBar.Track).BorderStyle := TTrackBarBorderStyle(TComboBox(Sender).ItemIndex);
    RangeBar.Track.Assign(TrackBar.Track);

  finally
    EndChange;
  end;
end;

procedure TFormMain.ComboBoxTrackStyleChange(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    case ComboBoxTrackStyle.ItemIndex of
      0: TrackBar.TrackStyle := TTrackBarTrackStyleSimple;
      1: TrackBar.TrackStyle := TTrackBarTrackStyleGradient;
    end;

    TrackBar.Track.Visible := CheckBoxTrackVisible.Checked;

    RangeBar.TrackStyle := TrackBar.TrackStyle;
    RangeBar.Track.Assign(TrackBar.Track);

  finally
    EndChange;
  end;
end;

procedure TFormMain.SpinEditTrackSizeChange(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TTrackBarTrackCracker(TrackBar.Track).Size := TSpinEdit(Sender).Value;
    RangeBar.Track.Assign(TrackBar.Track);

  finally
    EndChange;
  end;
end;

procedure TFormMain.Splitter1Moved(Sender: TObject);
begin
  CenterTrackBar;
end;

procedure TFormMain.ColorSwatchTrackColor1Click(Sender: TObject);
begin
  ColorDialog.Color := WinColor(TTrackBarTrackCracker(TrackBar.Track).Color);
  if (not ColorDialog.Execute(Handle)) then
    exit;

  BeginChange;
  try

    TTrackBarTrackCracker(TrackBar.Track).Color := Color32(ColorDialog.Color);
    RangeBar.Track.Assign(TrackBar.Track);

  finally
    EndChange;
  end;
end;

procedure TFormMain.ColorSwatchTrackColor2Click(Sender: TObject);
begin
  ColorDialog.Color := WinColor(TTrackBarTrackStyleGradient(TrackBar.Track).EndColor);
  if (not ColorDialog.Execute(Handle)) then
    exit;

  BeginChange;
  try

    TTrackBarTrackStyleGradient(TrackBar.Track).EndColor := Color32(ColorDialog.Color);
    RangeBar.Track.Assign(TrackBar.Track);

  finally
    EndChange;
  end;
end;

//------------------------------------------------------------------------------
//
//      TTrackBar.Captions properties
//
//------------------------------------------------------------------------------
procedure TFormMain.CheckBoxCaptionsVisibleClick(Sender: TObject);
begin
  TrackBar.Captions.Visible := TCheckBox(Sender).Checked;
  RangeBar.Captions.Assign(TrackBar.Captions);
end;

procedure TFormMain.RadioButtonCaptionsAboveLeftClick(Sender: TObject);
begin
  TrackBar.Captions.Position := TTrackBarCaptionPosition.AboveLeft;
  RangeBar.Captions.Assign(TrackBar.Captions);
end;

procedure TFormMain.RadioButtonCaptionsBelowRightClick(Sender: TObject);
begin
  TrackBar.Captions.Position := TTrackBarCaptionPosition.BelowRight;
  RangeBar.Captions.Assign(TrackBar.Captions);
end;

procedure TFormMain.ComboBoxCaptionsDisplayFormatChange(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TTrackBarCaptions(TrackBar.Captions).CaptionValue.DisplayFormat := TTrackBarDisplayFormat(TComboBox(Sender).ItemIndex);

    case TTrackBarCaptions(TrackBar.Captions).CaptionValue.DisplayFormat of

      TTrackBarDisplayFormat.Position:
        begin
          TTrackBarCaptions(TrackBar.Captions).CaptionMin.DisplayFormat := TTrackBarDisplayFormat.Custom;
          TTrackBarCaptions(TrackBar.Captions).CaptionMin.FormatString := '%4:d';

          TTrackBarCaptions(TrackBar.Captions).CaptionMax.DisplayFormat := TTrackBarDisplayFormat.Custom;
          TTrackBarCaptions(TrackBar.Captions).CaptionMax.FormatString := '%6:d';
        end;

      TTrackBarDisplayFormat.Value:
        begin
          TTrackBarCaptions(TrackBar.Captions).CaptionMin.DisplayFormat := TTrackBarDisplayFormat.Custom;
          TTrackBarCaptions(TrackBar.Captions).CaptionMin.FormatString := '%5:n';

          TTrackBarCaptions(TrackBar.Captions).CaptionMax.DisplayFormat := TTrackBarDisplayFormat.Custom;
          TTrackBarCaptions(TrackBar.Captions).CaptionMax.FormatString := '%7:n';
        end;

      TTrackBarDisplayFormat.Custom:
        begin
          TTrackBarCaptions(TrackBar.Captions).CaptionValue.FormatString := '[%0:d ; %1:.1n]';

          TTrackBarCaptions(TrackBar.Captions).CaptionMin.DisplayFormat := TTrackBarDisplayFormat.Text;
          TTrackBarCaptions(TrackBar.Captions).CaptionMin.FormatString := 'Min';

          TTrackBarCaptions(TrackBar.Captions).CaptionMax.DisplayFormat := TTrackBarDisplayFormat.Text;
          TTrackBarCaptions(TrackBar.Captions).CaptionMax.FormatString := 'Max';
        end;

    end;

    RangeBar.Captions.Assign(TrackBar.Captions);

  finally
    EndChange;
  end;
end;

procedure TFormMain.ComboBoxColorSchemeChange(Sender: TObject);
var
  Scheme: TCustomColorScheme32;
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    if (TComboBox(Sender).ItemIndex <> -1) then
      Scheme := TCustomColorScheme32(TComboBox(Sender).Items.Objects[TComboBox(Sender).ItemIndex])
    else
      Scheme := nil;
    TrackBar.ColorScheme := Scheme;
    RangeBar.ColorScheme := Scheme;

    UpdateColors;

  finally
    EndChange;
  end;
end;

end.
