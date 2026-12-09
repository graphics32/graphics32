object FormMain: TFormMain
  Left = 0
  Top = 0
  Caption = 'TTrackBar32 control example'
  ClientHeight = 514
  ClientWidth = 702
  Color = clBtnFace
  ParentFont = True
  Position = poScreenCenter
  ShowHint = True
  OnCreate = FormCreate
  TextHeight = 15
  object StatusBar: TStatusBar
    Left = 0
    Top = 495
    Width = 702
    Height = 19
    Panels = <>
    SimplePanel = True
  end
  object ScrollBoxProperties: TScrollBox
    Left = 504
    Top = 0
    Width = 198
    Height = 495
    HorzScrollBar.Visible = False
    VertScrollBar.Smooth = True
    Align = alRight
    BevelInner = bvNone
    BevelOuter = bvNone
    BorderStyle = bsNone
    Ctl3D = False
    ParentCtl3D = False
    TabOrder = 1
    UseWheelForScrolling = True
    object PanelGenral: TPanel
      Left = 0
      Top = 0
      Width = 181
      Height = 160
      Align = alTop
      AutoSize = True
      BevelOuter = bvNone
      Padding.Bottom = 10
      TabOrder = 0
      object LabelAlign: TLabel
        Left = 6
        Top = 3
        Width = 31
        Height = 15
        Caption = '&Align:'
        FocusControl = ComboBoxAlign
      end
      object LabelOrientation: TLabel
        Left = 6
        Top = 32
        Width = 63
        Height = 15
        Caption = '&Orientation:'
        FocusControl = ComboBoxOrientation
      end
      object LabelToolTip: TLabel
        Left = 6
        Top = 61
        Width = 39
        Height = 15
        Caption = '&Tooltip:'
        FocusControl = ComboBoxToolTip
      end
      object ComboBoxAlign: TComboBox
        Left = 76
        Top = 0
        Width = 101
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 0
        Text = 'alNone'
        OnChange = ComboBoxAlignChange
        Items.Strings = (
          'alNone'
          'alTop'
          'alBottom'
          'alLeft'
          'alRight'
          'alClient')
      end
      object CheckBoxAutoSize: TCheckBox
        Left = 6
        Top = 87
        Width = 78
        Height = 17
        Caption = 'A&utoSize'
        Checked = True
        State = cbChecked
        TabOrder = 1
        OnClick = CheckBoxAutoSizeClick
      end
      object ComboBoxOrientation: TComboBox
        Left = 75
        Top = 29
        Width = 102
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 2
        Text = 'Horizontal'
        OnChange = ComboBoxOrientationChange
        Items.Strings = (
          'Horizontal'
          'Vertical')
      end
      object CheckBoxEnabled: TCheckBox
        Left = 96
        Top = 87
        Width = 81
        Height = 17
        Caption = '&Enabled'
        Checked = True
        State = cbChecked
        TabOrder = 3
        OnClick = CheckBoxEnabledClick
      end
      object CheckBoxReverse: TCheckBox
        Left = 6
        Top = 110
        Width = 97
        Height = 17
        Caption = '&Reverse'
        TabOrder = 4
        OnClick = CheckBoxReverseClick
      end
      object ComboBoxToolTip: TComboBox
        Left = 75
        Top = 58
        Width = 102
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 5
        Text = 'None'
        OnChange = ComboBoxToolTipChange
        Items.Strings = (
          'None'
          'Custom'
          'Position'
          'Value')
      end
      object CheckBoxParentColor: TCheckBox
        Left = 6
        Top = 133
        Width = 95
        Height = 17
        Caption = 'Parent color'
        TabOrder = 6
        OnClick = CheckBoxParentColorClick
      end
    end
    object GroupBoxTrack: TGroupBox
      Left = 0
      Top = 366
      Width = 181
      Height = 165
      Align = alTop
      Caption = 'T&rack'
      TabOrder = 1
      object LabelTrackStyle: TLabel
        Left = 10
        Top = 47
        Width = 28
        Height = 15
        Caption = 'Style:'
        FocusControl = ComboBoxTrackStyle
      end
      object LabelTrackSize: TLabel
        Left = 10
        Top = 105
        Width = 23
        Height = 15
        Caption = 'Size:'
        FocusControl = SpinEditTrackSize
      end
      object LabelTrackBorder: TLabel
        Left = 10
        Top = 76
        Width = 38
        Height = 15
        Caption = 'Border:'
        FocusControl = ComboBoxTrackBorder
      end
      object LabelTrackColor: TLabel
        Left = 10
        Top = 137
        Width = 32
        Height = 15
        Caption = 'Color:'
        FocusControl = SpinEditTrackSize
      end
      object ComboBoxTrackStyle: TComboBox
        Left = 63
        Top = 44
        Width = 102
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 0
        Text = 'Simple'
        OnChange = ComboBoxTrackStyleChange
        Items.Strings = (
          'Simple'
          'Gradient')
      end
      object CheckBoxTrackVisible: TCheckBox
        Left = 10
        Top = 24
        Width = 97
        Height = 17
        Caption = 'Visible'
        TabOrder = 1
        OnClick = CheckBoxTrackVisibleClick
      end
      object SpinEditTrackSize: TSpinEdit
        Left = 63
        Top = 102
        Width = 38
        Height = 24
        MaxValue = 20
        MinValue = 1
        TabOrder = 2
        Value = 1
        OnChange = SpinEditTrackSizeChange
      end
      object ComboBoxTrackBorder: TComboBox
        Left = 63
        Top = 73
        Width = 102
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 3
        Text = 'None'
        OnChange = ComboBoxTrackBorderChange
        Items.Strings = (
          'None'
          'Flat'
          'Bevel'
          'Themed')
      end
      object ColorSwatchTrackColor1: TColorSwatch
        Left = 63
        Top = 132
        Width = 25
        Height = 25
        Cursor = crHandPoint
        Border = True
        Color = -12490271
        TabOrder = 4
        OnClick = ColorSwatchTrackColor1Click
      end
      object ColorSwatchTrackColor2: TColorSwatch
        Left = 94
        Top = 132
        Width = 25
        Height = 25
        Cursor = crHandPoint
        Border = True
        Color = -12490271
        TabOrder = 5
        OnClick = ColorSwatchTrackColor2Click
      end
    end
    object GroupBoxTicks: TGroupBox
      Left = 0
      Top = 531
      Width = 181
      Height = 134
      Align = alTop
      Caption = 'T&ick marks'
      TabOrder = 2
      object LabelTicksLevels: TLabel
        Left = 10
        Top = 102
        Width = 35
        Height = 15
        Caption = 'Levels:'
        FocusControl = SpinEditTicksLevels
      end
      object Label1: TLabel
        Left = 10
        Top = 27
        Width = 28
        Height = 15
        Caption = 'Style:'
        FocusControl = ComboBoxTickStyle
      end
      object CheckBoxTicksTopLeft: TCheckBox
        Left = 10
        Top = 53
        Width = 97
        Height = 17
        Caption = 'Top/Left'
        TabOrder = 0
        OnClick = CheckBoxTicksTopLeftClick
      end
      object SpinEditTicksLevels: TSpinEdit
        Left = 63
        Top = 99
        Width = 38
        Height = 24
        MaxValue = 20
        MinValue = 1
        TabOrder = 1
        Value = 1
        OnChange = SpinEditTicksLevelsChange
      end
      object CheckBoxTicksBottomRight: TCheckBox
        Left = 10
        Top = 76
        Width = 97
        Height = 17
        Caption = 'Bottom/Right'
        TabOrder = 2
        OnClick = CheckBoxTicksBottomRightClick
      end
      object ComboBoxTickStyle: TComboBox
        Left = 63
        Top = 24
        Width = 102
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 3
        Text = 'Simple'
        OnChange = ComboBoxTickStyleChange
        Items.Strings = (
          'Simple'
          'Advanced')
      end
    end
    object GroupBoxButton: TGroupBox
      Left = 0
      Top = 160
      Width = 181
      Height = 206
      Align = alTop
      Caption = '&Button'
      TabOrder = 3
      object LabelButtonStyle: TLabel
        Left = 10
        Top = 79
        Width = 28
        Height = 15
        Caption = 'Style:'
        FocusControl = ComboBoxButtonStyle
      end
      object LabelButtonSize: TLabel
        Left = 10
        Top = 168
        Width = 23
        Height = 15
        Caption = 'Size:'
        FocusControl = SpinEditButtonSize1
      end
      object LabelButtonBorder: TLabel
        Left = 10
        Top = 108
        Width = 38
        Height = 15
        Caption = 'Border:'
        FocusControl = ComboBoxButtonBorder
      end
      object LabelButtonOrientation: TLabel
        Left = 10
        Top = 137
        Width = 63
        Height = 15
        Caption = 'Orientation:'
        FocusControl = ComboBoxButtonOrientation
      end
      object LabelButtonSizeX: TLabel
        Left = 111
        Top = 168
        Width = 6
        Height = 15
        Cursor = crHandPoint
        Hint = 'Click to swap Height/Width'
        Caption = 'x'
        FocusControl = SpinEditButtonSize1
        OnClick = LabelButtonSizeXClick
      end
      object ComboBoxButtonStyle: TComboBox
        Left = 63
        Top = 76
        Width = 102
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 0
        Text = 'Simple'
        OnChange = ComboBoxButtonStyleChange
        Items.Strings = (
          'Simple'
          'Gradient')
      end
      object CheckBoxButtonEnabled: TCheckBox
        Left = 10
        Top = 24
        Width = 97
        Height = 17
        Caption = 'Enabled'
        TabOrder = 1
        OnClick = CheckBoxButtonEnabledClick
      end
      object SpinEditButtonSize1: TSpinEdit
        Left = 63
        Top = 166
        Width = 38
        Height = 24
        MaxValue = 30
        MinValue = 1
        TabOrder = 2
        Value = 1
        OnChange = SpinEditButtonSize1Change
      end
      object ComboBoxButtonBorder: TComboBox
        Left = 63
        Top = 105
        Width = 102
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 3
        Text = 'None'
        OnChange = ComboBoxButtonBorderChange
        Items.Strings = (
          'None'
          'Flat'
          'Bevel'
          'Themed')
      end
      object CheckBoxButtonFocusRect: TCheckBox
        Left = 10
        Top = 47
        Width = 97
        Height = 17
        Caption = 'FocusRect'
        TabOrder = 4
        OnClick = CheckBoxButtonFocusRectClick
      end
      object ComboBoxButtonOrientation: TComboBox
        Left = 79
        Top = 134
        Width = 86
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 5
        Text = 'Parallel'
        OnChange = ComboBoxButtonOrientationChange
        Items.Strings = (
          'Parallel'
          'Perpendicular'
          'Horizontal'
          'Vertical')
      end
      object SpinEditButtonSize2: TSpinEdit
        Left = 127
        Top = 166
        Width = 38
        Height = 24
        MaxValue = 30
        MinValue = 1
        TabOrder = 6
        Value = 1
        OnChange = SpinEditButtonSize2Change
      end
    end
    object GroupBoxLabels: TGroupBox
      Left = 0
      Top = 665
      Width = 181
      Height = 136
      Align = alTop
      Caption = '&Labels'
      TabOrder = 4
      object LabelLabelsLevels: TLabel
        Left = 10
        Top = 73
        Width = 35
        Height = 15
        Caption = 'Levels:'
        FocusControl = SpinEditLabelsLevels
      end
      object LabelLabelsDisplayFormat: TLabel
        Left = 10
        Top = 103
        Width = 41
        Height = 15
        Caption = 'Format:'
        FocusControl = ComboBoxLabelsDisplayFormat
      end
      object CheckBoxLabelsTopLeft: TCheckBox
        Left = 10
        Top = 24
        Width = 97
        Height = 17
        Caption = 'Top/Left'
        TabOrder = 0
        OnClick = CheckBoxLabelsTopLeftClick
      end
      object SpinEditLabelsLevels: TSpinEdit
        Left = 63
        Top = 70
        Width = 38
        Height = 24
        MaxValue = 5
        MinValue = 1
        TabOrder = 1
        Value = 1
        OnChange = SpinEditLabelsLevelsChange
      end
      object CheckBoxLabelsBottomRight: TCheckBox
        Left = 10
        Top = 47
        Width = 97
        Height = 17
        Caption = 'Bottom/Right'
        TabOrder = 2
        OnClick = CheckBoxLabelsBottomRightClick
      end
      object ComboBoxLabelsDisplayFormat: TComboBox
        Left = 63
        Top = 100
        Width = 102
        Height = 23
        Style = csDropDownList
        TabOrder = 3
        OnChange = ComboBoxLabelsDisplayFormatChange
        Items.Strings = (
          'Custom'
          'Position'
          'Value')
      end
    end
    object GroupBoxCaptions: TGroupBox
      Left = 0
      Top = 801
      Width = 181
      Height = 147
      Align = alTop
      Caption = '&Captions'
      TabOrder = 5
      object LabelCaptionsDisplayFormat: TLabel
        Left = 10
        Top = 98
        Width = 41
        Height = 15
        Caption = 'Format:'
        FocusControl = ComboBoxCaptionsDisplayFormat
      end
      object RadioButtonCaptionsAboveLeft: TRadioButton
        Left = 10
        Top = 49
        Width = 97
        Height = 17
        Caption = 'Above/Left'
        TabOrder = 0
        OnClick = RadioButtonCaptionsAboveLeftClick
      end
      object RadioButtonCaptionsBelowRight: TRadioButton
        Left = 10
        Top = 72
        Width = 97
        Height = 17
        Caption = 'Below/Right'
        TabOrder = 1
        OnClick = RadioButtonCaptionsBelowRightClick
      end
      object ComboBoxCaptionsDisplayFormat: TComboBox
        Left = 63
        Top = 95
        Width = 102
        Height = 23
        Style = csDropDownList
        TabOrder = 2
        OnChange = ComboBoxCaptionsDisplayFormatChange
        Items.Strings = (
          'Custom'
          'Position'
          'Value')
      end
      object CheckBoxCaptionsVisible: TCheckBox
        Left = 10
        Top = 26
        Width = 97
        Height = 17
        Caption = 'Visible'
        TabOrder = 3
        OnClick = CheckBoxCaptionsVisibleClick
      end
    end
  end
  object PanelTest: TPanel
    Left = 0
    Top = 0
    Width = 504
    Height = 495
    Align = alClient
    BevelOuter = bvNone
    TabOrder = 2
    ExplicitLeft = 40
    ExplicitTop = 64
    ExplicitWidth = 261
    ExplicitHeight = 189
    object Splitter1: TSplitter
      Left = 0
      Top = 249
      Width = 504
      Height = 3
      Cursor = crVSplit
      Align = alBottom
      ExplicitLeft = -6
      ExplicitTop = 198
    end
    object PanelTrackbar: TPanel
      Left = 0
      Top = 22
      Width = 504
      Height = 227
      Align = alClient
      TabOrder = 0
      ExplicitHeight = 224
      object TrackBar: TTrackBar32
        Left = 160
        Top = 48
        Width = 200
        Height = 35
        ParentColor = False
        Color = clWhite
        AutoSize = True
        TabOrder = 0
        Captions.Visible = True
        Captions.CaptionMin.Visible = True
        Captions.CaptionMax.Visible = True
        ToolTip.Enabled = False
        Ticks.Position = []
        ValueMin = -1.000000000000000000
        ValueMax = 1.000000000000000000
        ButtonStyleName = 'TTrackBarButtonStyleDots'
        OnChanging = TrackBarChanging
        OnChange = TrackBarChange
      end
    end
    object PanelRangebar: TPanel
      Left = 0
      Top = 274
      Width = 504
      Height = 221
      Align = alBottom
      TabOrder = 1
      object RangeBar: TRangeBar32
        Left = 160
        Top = 51
        Width = 200
        Height = 17
        ParentColor = False
        Color = clWhite
        AutoSize = True
        TabOrder = 0
        ValueMax = 1.000000000000000000
        ButtonLow.Direction = DownRight
        OnChanging = TrackBarChanging
        OnChange = TrackBarChange
      end
    end
    object PanelTrackbarHeader: TPanel
      Left = 0
      Top = 0
      Width = 504
      Height = 22
      Align = alTop
      BevelOuter = bvNone
      Caption = 'TTrackBar32'
      Color = clHotLight
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clHighlightText
      Font.Height = -12
      Font.Name = 'Segoe UI'
      Font.Style = [fsBold]
      ParentBackground = False
      ParentFont = False
      TabOrder = 2
      ExplicitLeft = 1
      ExplicitTop = 1
      ExplicitWidth = 502
    end
    object PanelRangebarHeader: TPanel
      Left = 0
      Top = 252
      Width = 504
      Height = 22
      Align = alBottom
      BevelOuter = bvNone
      Caption = 'TRangeBar32'
      Color = clHotLight
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clHighlightText
      Font.Height = -12
      Font.Name = 'Segoe UI'
      Font.Style = [fsBold]
      ParentBackground = False
      ParentFont = False
      TabOrder = 3
      ExplicitTop = 248
    end
  end
  object ColorDialog: TColorDialog
    Options = [cdFullOpen, cdPreventFullOpen]
    Left = 92
    Top = 388
  end
end
