unit UnitMain;

interface

{$include GR32.inc}

uses
  Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs, StdCtrls,
  ExtCtrls,
{$ifndef FPC}
  Vcl.Samples.Spin,
  Vcl.ComCtrls,
{$else}
  Spin,
{$endif}
  GR32, GR32_Image,
  GR32.Controls.TrackBar, GR32_ColorSwatch;

type

  { TFormMain }

  TFormMain = class(TForm)
    PanelTrackbar: TPanel;
    TrackBar: TTrackBar32;
    StatusBar: TStatusBar;
    GroupBoxTrack: TGroupBox;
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
    GroupBoxTicks: TGroupBox;
    LabelTicksLevels: TLabel;
    CheckBoxTicksTopLeft: TCheckBox;
    SpinEditTicksLevels: TSpinEdit;
    CheckBoxTicksBottomRight: TCheckBox;
    ScrollBoxProperties: TScrollBox;
    PanelGenral: TPanel;
    LabelAlign: TLabel;
    LabelOrientation: TLabel;
    LabelToolTip: TLabel;
    ComboBoxAlign: TComboBox;
    CheckBoxAutoSize: TCheckBox;
    ComboBoxOrientation: TComboBox;
    CheckBoxEnabled: TCheckBox;
    CheckBoxReverse: TCheckBox;
    ComboBoxToolTip: TComboBox;
    GroupBoxButton: TGroupBox;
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
    GroupBoxLabels: TGroupBox;
    LabelLabelsLevels: TLabel;
    CheckBoxLabelsTopLeft: TCheckBox;
    SpinEditLabelsLevels: TSpinEdit;
    CheckBoxLabelsBottomRight: TCheckBox;
    LabelLabelsDisplayFormat: TLabel;
    ComboBoxLabelsDisplayFormat: TComboBox;
    GroupBoxCaptions: TGroupBox;
    LabelCaptionsDisplayFormat: TLabel;
    RadioButtonCaptionsAboveLeft: TRadioButton;
    RadioButtonCaptionsBelowRight: TRadioButton;
    ComboBoxCaptionsDisplayFormat: TComboBox;
    CheckBoxCaptionsVisible: TCheckBox;
    Label1: TLabel;
    ComboBoxTickStyle: TComboBox;
    procedure FormCreate(Sender: TObject);
    procedure TrackBar325Click(Sender: TObject);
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
  private
    FChangeCount: integer;
    procedure BeginChange;
    procedure EndChange;
    function IsChanging: boolean;

    procedure SyncProperties;
    procedure ResetTrackBarSize;
    procedure CenterTrackBar;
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
var
  ButtonStyle: TTrackBarButtonStyleClass;
begin
  BeginChange;
  try

    ComboBoxButtonStyle.Items.Clear;
    for ButtonStyle in TTrackBarButtonStyle.ButtonStyles do
      ComboBoxButtonStyle.Items.AddObject(ButtonStyle.StyleName, TObject(ButtonStyle));

    ResetTrackBarSize;
    CenterTrackBar;

  finally
    EndChange;
  end;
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
  if (not TrackBar.AutoSize) then
  begin
    case TrackBar.Orientation of
      TTrackBarOrientation.Horizontal:
        begin
          TrackBar.Width := 200;
          TrackBar.Height := 60;
        end;

      TTrackBarOrientation.Vertical:
        begin
          TrackBar.Width := 60;
          TrackBar.Height := 200;
        end;
    end;
  end;
end;

procedure TFormMain.SyncProperties;

  function ResolveColor(Item: TTrackBarColor; Color: TColor32): TColor32;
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
    ColorSwatchTrackColor1.Color := ResolveColor(TTrackBarColor.Track, TTrackBarTrackCracker(TrackBar.Track).Color);
    ColorSwatchTrackColor2.Visible := (TrackBar.TrackStyle = TTrackBarTrackStyleGradient);
    if (ColorSwatchTrackColor2.Visible) then
      ColorSwatchTrackColor2.Color := ResolveColor(TTrackBarColor.Track, TTrackBarTrackStyleGradient(TrackBar.Track).EndColor);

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
    end else
    begin
      ComboBoxButtonBorder.ItemIndex := -1;
      PropInfo := GetPropInfo(TrackBar.Button, 'Size', []);
      if (PropInfo <> nil) then
        SpinEditButtonSize1.Value := GetPropValue(TrackBar.Button, PropInfo, False)
      else
        SpinEditButtonSize1.Text := '';
      SpinEditButtonSize2.Text := '';
    end;
    PropInfo := GetPropInfo(TrackBar.Button, 'BorderStyle', []);
    if (PropInfo <> nil) then
      ComboBoxButtonBorder.ItemIndex := GetPropValue(TrackBar.Button, PropInfo, False)
    else
      ComboBoxButtonBorder.ItemIndex := -1;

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
end;

//------------------------------------------------------------------------------
//
//      TTrackBar event handlers
//
//------------------------------------------------------------------------------
procedure TFormMain.TrackBarChange(Sender: TObject);
begin
  StatusBar.SimpleText := Format('Changed - Position: %d; Value: %.2n', [TrackBar.Position, TrackBar.Value]);
end;

procedure TFormMain.TrackBarChanging(Sender: TObject);
begin
  StatusBar.SimpleText := Format('Changing - Position: %d; Value: %.2n', [TrackBar.Position, TrackBar.Value]);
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

    ResetTrackBarSize;


  finally
    EndChange;
  end;
end;

procedure TFormMain.CheckBoxEnabledClick(Sender: TObject);
begin
  TrackBar.Enabled := TCheckBox(Sender).Checked;
end;

procedure TFormMain.CheckBoxReverseClick(Sender: TObject);
begin
  TrackBar.Reverse := TCheckBox(Sender).Checked;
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
              end;

            TTrackBarOrientation.Vertical:
              begin
                if (not TrackBar.AutoSize) then
                  TrackBar.Width := 60;
                TrackBar.Height := 200;

                if (TrackBar.Align = alLeft) then
                  TrackBar.Align := alTop
                else
                if (TrackBar.Align = alRight) then
                  TrackBar.Align := alBottom;
              end;
          end;

          CenterTrackBar;
        end;

      alLeft, alRight:
        begin
          TrackBar.Orientation := TTrackBarOrientation.Vertical;
        end;

      alTop, alBottom:
        begin
          TrackBar.Orientation := TTrackBarOrientation.Horizontal;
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
        end;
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

    TTrackBarButtonCracker(TrackBar.Button).Enabled := TCheckBox(Sender).Checked;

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
    if (TrackBar.ButtonStyle = TTrackBarButtonStyleColor) or (TrackBar.ButtonStyle = TTrackBarButtonStyleColorRound) then
      SetOrdProp(TrackBar.Button, 'Color', NativeInt(clDeepPink32));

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
      TCustomTrackBarButtonStyleSimple(TrackBar.Button).Width := TSpinEdit(Sender).Value
    else
    begin
      PropInfo := GetPropInfo(TrackBar.Button, 'Size', []);
      if (PropInfo <> nil) then
        SetPropValue(TrackBar.Button, PropInfo, TSpinEdit(Sender).Value);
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
      TCustomTrackBarButtonStyleSimple(TrackBar.Button).Height := TSpinEdit(Sender).Value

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

  finally
    EndChange;
  end;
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
    PropInfo := GetPropInfo(TrackBar.Button, 'InnerBorderStyle', []);
    if (PropInfo <> nil) then
      SetPropValue(TrackBar.Button, PropInfo, TComboBox(Sender).ItemIndex)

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
      0:
        begin
          TrackBar.TicksStyle := TTrackBarTicksStyleSimple;
        end;

      1:
        begin
          TrackBar.TicksStyle := TTrackBarTicksStyleAdvanced;
        end;
    end;

    TTrackBarTicksCracker(TrackBar.Ticks).Position := SavePosition;
    TrackBar.Ticks.Visible := SaveVisible;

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
    begin
      TTrackBarTicksStyleSimple(TrackBar.Ticks).Frequency := TSpinEdit(Sender).Value;
    end else
    if (TrackBar.TicksStyle = TTrackBarTicksStyleAdvanced) then
    begin
      TTrackBarTicksStyleAdvanced(TrackBar.Ticks).Levels := TSpinEdit(Sender).Value;
    end;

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
end;

procedure TFormMain.ComboBoxTrackBorderChange(Sender: TObject);
begin
  if (IsChanging) then
    exit;
  BeginChange;
  try

    TTrackBarTrackCracker(TrackBar.Track).BorderStyle := TTrackBarBorderStyle(TComboBox(Sender).ItemIndex);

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
      0:
        begin
          TrackBar.TrackStyle := TTrackBarTrackStyleSimple;
        end;

      1:
        begin
          TrackBar.TrackStyle := TTrackBarTrackStyleGradient;
        end;
    end;

    TrackBar.Track.Visible := CheckBoxTrackVisible.Checked;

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

  finally
    EndChange;
  end;
end;

procedure TFormMain.ColorSwatchTrackColor1Click(Sender: TObject);
begin
  ColorDialog.Color := WinColor(TTrackBarTrackCracker(TrackBar.Track).Color);
  if (not ColorDialog.Execute(Handle)) then
    exit;

  BeginChange;
  try

    TTrackBarTrackCracker(TrackBar.Track).Color := Color32(ColorDialog.Color);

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
end;

procedure TFormMain.RadioButtonCaptionsAboveLeftClick(Sender: TObject);
begin
  TrackBar.Captions.Position := TTrackBarCaptionPosition.AboveLeft;
end;

procedure TFormMain.RadioButtonCaptionsBelowRightClick(Sender: TObject);
begin
  TrackBar.Captions.Position := TTrackBarCaptionPosition.BelowRight;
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

  finally
    EndChange;
  end;

end;

procedure TFormMain.TrackBar325Click(Sender: TObject);
begin
(*
  if (TrackBar325.Captions.Position = TTrackBarCaptionPosition.AboveLeft) then
    TrackBar325.Captions.Position := TTrackBarCaptionPosition.BelowRight
  else
    TrackBar325.Captions.Position := TTrackBarCaptionPosition.AboveLeft;
*)
end;

end.
