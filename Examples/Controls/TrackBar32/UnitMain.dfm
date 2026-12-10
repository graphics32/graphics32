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
  OnResize = FormResize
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
      Height = 161
      Align = alTop
      AutoSize = True
      BevelOuter = bvNone
      Padding.Bottom = 10
      TabOrder = 0
      object LabelAlign: TLabel
        Left = 10
        Top = 32
        Width = 31
        Height = 15
        Caption = '&Align:'
        FocusControl = ComboBoxAlign
      end
      object LabelOrientation: TLabel
        Left = 10
        Top = 61
        Width = 63
        Height = 15
        Caption = '&Orientation:'
        FocusControl = ComboBoxOrientation
      end
      object LabelToolTip: TLabel
        Left = 10
        Top = 90
        Width = 39
        Height = 15
        Caption = '&Tooltip:'
        FocusControl = ComboBoxToolTip
      end
      object Label2: TLabel
        Left = 10
        Top = 3
        Width = 39
        Height = 15
        Caption = '&Theme:'
        FocusControl = ComboBoxColorScheme
      end
      object ComboBoxAlign: TComboBox
        Left = 80
        Top = 29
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
        Left = 10
        Top = 116
        Width = 76
        Height = 17
        Caption = 'A&utoSize'
        Checked = True
        State = cbChecked
        TabOrder = 1
        OnClick = CheckBoxAutoSizeClick
      end
      object ComboBoxOrientation: TComboBox
        Left = 79
        Top = 58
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
        Left = 92
        Top = 116
        Width = 89
        Height = 17
        Caption = '&Enabled'
        Checked = True
        State = cbChecked
        TabOrder = 3
        OnClick = CheckBoxEnabledClick
      end
      object CheckBoxReverse: TCheckBox
        Left = 10
        Top = 134
        Width = 76
        Height = 17
        Caption = '&Reverse'
        TabOrder = 4
        OnClick = CheckBoxReverseClick
      end
      object ComboBoxToolTip: TComboBox
        Left = 79
        Top = 87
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
        Left = 92
        Top = 134
        Width = 89
        Height = 17
        Caption = 'Parent color'
        TabOrder = 6
        OnClick = CheckBoxParentColorClick
      end
      object ComboBoxColorScheme: TComboBox
        Left = 80
        Top = 0
        Width = 101
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 7
        Text = 'System'
        OnChange = ComboBoxColorSchemeChange
        Items.Strings = (
          'System'
          'FluentLight'
          'FluentDark'
          'Classic')
      end
    end
    object GroupBoxTrack: TGroupBox
      Left = 0
      Top = 367
      Width = 181
      Height = 165
      Align = alTop
      Caption = 'T&rack'
      TabOrder = 1
      ExplicitTop = 366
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
      Top = 532
      Width = 181
      Height = 134
      Align = alTop
      Caption = 'T&ick marks'
      TabOrder = 2
      ExplicitTop = 531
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
      Top = 161
      Width = 181
      Height = 206
      Align = alTop
      Caption = '&Button'
      TabOrder = 3
      ExplicitTop = 160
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
      Top = 666
      Width = 181
      Height = 136
      Align = alTop
      Caption = '&Labels'
      TabOrder = 4
      ExplicitTop = 665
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
      Top = 802
      Width = 181
      Height = 147
      Align = alTop
      Caption = '&Captions'
      TabOrder = 5
      ExplicitTop = 801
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
    BevelKind = bkFlat
    BevelOuter = bvNone
    TabOrder = 2
    object Splitter1: TSplitter
      Left = 0
      Top = 230
      Width = 500
      Height = 3
      Cursor = crVSplit
      Align = alBottom
      ResizeStyle = rsUpdate
      OnMoved = Splitter1Moved
      ExplicitLeft = 12
      ExplicitTop = 249
      ExplicitWidth = 504
    end
    object PanelTrackbarHeader: TPanel
      Left = 0
      Top = 0
      Width = 500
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
      TabOrder = 0
      ExplicitWidth = 504
    end
    object PanelTop: TPanel
      Left = 0
      Top = 22
      Width = 500
      Height = 208
      Align = alClient
      BevelOuter = bvNone
      ParentBackground = False
      ShowCaption = False
      TabOrder = 1
      ExplicitWidth = 504
      ExplicitHeight = 212
      object PanelTrackbar: TPanel
        Left = 0
        Top = 0
        Width = 500
        Height = 208
        Align = alClient
        BevelOuter = bvNone
        ParentBackground = False
        TabOrder = 0
        ExplicitWidth = 504
        ExplicitHeight = 212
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
    end
    object PanelBottom: TPanel
      Left = 0
      Top = 233
      Width = 500
      Height = 258
      Align = alBottom
      BevelOuter = bvNone
      ParentBackground = False
      ShowCaption = False
      TabOrder = 2
      ExplicitTop = 237
      ExplicitWidth = 504
      object PanelRangebar: TPanel
        Left = 0
        Top = 22
        Width = 500
        Height = 236
        Align = alClient
        BevelOuter = bvNone
        ParentBackground = False
        TabOrder = 0
        ExplicitWidth = 504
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
      object PanelRangebarHeader: TPanel
        Left = 0
        Top = 0
        Width = 500
        Height = 22
        Align = alTop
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
        TabOrder = 1
        ExplicitWidth = 504
      end
    end
  end
  object ColorDialog: TColorDialog
    Options = [cdFullOpen, cdPreventFullOpen]
    Left = 92
    Top = 388
  end
end
