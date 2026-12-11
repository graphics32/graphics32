object FormMain: TFormMain
  Left = 0
  Top = 0
  Caption = 'TTrackBar32 control showcase'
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
    VertScrollBar.Position = 528
    VertScrollBar.Smooth = True
    Align = alRight
    BevelInner = bvNone
    BevelOuter = bvNone
    BorderStyle = bsNone
    Ctl3D = False
    ParentCtl3D = False
    TabOrder = 1
    UseWheelForScrolling = True
    object PanelSectionGeneral: TPanel
      Left = 0
      Top = -528
      Width = 181
      Height = 194
      Align = alTop
      AutoSize = True
      BevelOuter = bvNone
      Padding.Bottom = 10
      TabOrder = 0
      object LabelAlign: TLabel
        Left = 6
        Top = 60
        Width = 31
        Height = 15
        Caption = '&Align:'
        FocusControl = ComboBoxAlign
      end
      object LabelOrientation: TLabel
        Left = 6
        Top = 89
        Width = 63
        Height = 15
        Caption = '&Orientation:'
        FocusControl = ComboBoxOrientation
      end
      object LabelToolTip: TLabel
        Left = 6
        Top = 118
        Width = 39
        Height = 15
        Caption = '&Tooltip:'
        FocusControl = ComboBoxToolTip
      end
      object Label2: TLabel
        Left = 6
        Top = 31
        Width = 39
        Height = 15
        Caption = '&Theme:'
        FocusControl = ComboBoxColorScheme
      end
      object ComboBoxAlign: TComboBox
        Left = 76
        Top = 57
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
        Top = 144
        Width = 76
        Height = 17
        Caption = 'A&utoSize'
        Checked = True
        State = cbChecked
        TabOrder = 1
        OnClick = CheckBoxAutoSizeClick
      end
      object ComboBoxOrientation: TComboBox
        Left = 76
        Top = 86
        Width = 101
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
        Left = 88
        Top = 144
        Width = 89
        Height = 17
        Caption = '&Enabled'
        Checked = True
        State = cbChecked
        TabOrder = 3
        OnClick = CheckBoxEnabledClick
      end
      object CheckBoxReverse: TCheckBox
        Left = 6
        Top = 167
        Width = 76
        Height = 17
        Caption = '&Reverse'
        TabOrder = 4
        OnClick = CheckBoxReverseClick
      end
      object ComboBoxToolTip: TComboBox
        Left = 76
        Top = 115
        Width = 101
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
        Left = 88
        Top = 167
        Width = 89
        Height = 17
        Caption = 'Parent color'
        TabOrder = 6
        OnClick = CheckBoxParentColorClick
      end
      object ComboBoxColorScheme: TComboBox
        Left = 76
        Top = 28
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
      object PanelSectionHeaderGeneral: TPanel
        Left = 0
        Top = 0
        Width = 181
        Height = 21
        Align = alTop
        Alignment = taLeftJustify
        BevelOuter = bvNone
        Caption = ' General'
        Color = clActiveCaption
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Segoe UI'
        Font.Style = [fsBold]
        ParentBackground = False
        ParentFont = False
        TabOrder = 8
        OnDblClick = PanelHeaderClick
        object ButtonSectionExpandGeneral: TSpeedButton
          Left = 160
          Top = 0
          Width = 21
          Height = 21
          Align = alRight
          AllowAllUp = True
          Caption = #9660
          Flat = True
          OnClick = PanelHeaderClick
        end
      end
    end
    object PanelSectionTrack: TPanel
      Left = 0
      Top = -141
      Width = 181
      Height = 169
      Align = alTop
      AutoSize = True
      BevelOuter = bvNone
      Padding.Top = 2
      Padding.Bottom = 8
      ShowCaption = False
      TabOrder = 1
      object LabelTrackStyle: TLabel
        Left = 10
        Top = 51
        Width = 28
        Height = 15
        Caption = 'Style:'
        FocusControl = ComboBoxTrackStyle
      end
      object LabelTrackSize: TLabel
        Left = 10
        Top = 109
        Width = 23
        Height = 15
        Caption = 'Size:'
        FocusControl = SpinEditTrackSize
      end
      object LabelTrackBorder: TLabel
        Left = 10
        Top = 80
        Width = 38
        Height = 15
        Caption = 'Border:'
        FocusControl = ComboBoxTrackBorder
      end
      object LabelTrackColor: TLabel
        Left = 10
        Top = 141
        Width = 32
        Height = 15
        Caption = 'Color:'
        FocusControl = SpinEditTrackSize
      end
      object ComboBoxTrackStyle: TComboBox
        Left = 76
        Top = 48
        Width = 101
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
        Top = 28
        Width = 97
        Height = 17
        Caption = 'Visible'
        TabOrder = 1
        OnClick = CheckBoxTrackVisibleClick
      end
      object SpinEditTrackSize: TSpinEdit
        Left = 76
        Top = 106
        Width = 38
        Height = 24
        MaxValue = 20
        MinValue = 1
        TabOrder = 2
        Value = 1
        OnChange = SpinEditTrackSizeChange
      end
      object ComboBoxTrackBorder: TComboBox
        Left = 76
        Top = 77
        Width = 101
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
        Left = 76
        Top = 136
        Width = 25
        Height = 25
        Cursor = crHandPoint
        Border = True
        Color = -12490271
        TabOrder = 4
        OnClick = ColorSwatchTrackColor1Click
      end
      object ColorSwatchTrackColor2: TColorSwatch
        Left = 107
        Top = 136
        Width = 25
        Height = 25
        Cursor = crHandPoint
        Border = True
        Color = -12490271
        TabOrder = 5
        OnClick = ColorSwatchTrackColor2Click
      end
      object PanelSectionHeaderTrack: TPanel
        Left = 0
        Top = 2
        Width = 181
        Height = 21
        Align = alTop
        Alignment = taLeftJustify
        BevelOuter = bvNone
        Caption = ' Track'
        Color = clActiveCaption
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Segoe UI'
        Font.Style = [fsBold]
        ParentBackground = False
        ParentFont = False
        TabOrder = 6
        OnDblClick = PanelHeaderClick
        ExplicitTop = 0
        object ButtonSectionExpandTrack: TSpeedButton
          Left = 160
          Top = 0
          Width = 21
          Height = 21
          Align = alRight
          AllowAllUp = True
          Caption = #9660
          Flat = True
          OnClick = PanelHeaderClick
        end
      end
    end
    object PanelSectionTicks: TPanel
      Left = 0
      Top = 28
      Width = 181
      Height = 135
      Align = alTop
      AutoSize = True
      BevelOuter = bvNone
      Padding.Top = 2
      Padding.Bottom = 8
      ShowCaption = False
      TabOrder = 2
      object LabelTicksLevels: TLabel
        Left = 10
        Top = 106
        Width = 35
        Height = 15
        Caption = 'Levels:'
        FocusControl = SpinEditTicksLevels
      end
      object Label1: TLabel
        Left = 10
        Top = 31
        Width = 28
        Height = 15
        Caption = 'Style:'
        FocusControl = ComboBoxTickStyle
      end
      object CheckBoxTicksTopLeft: TCheckBox
        Left = 10
        Top = 57
        Width = 97
        Height = 17
        Caption = 'Top/Left'
        TabOrder = 0
        OnClick = CheckBoxTicksTopLeftClick
      end
      object SpinEditTicksLevels: TSpinEdit
        Left = 76
        Top = 103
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
        Top = 80
        Width = 97
        Height = 17
        Caption = 'Bottom/Right'
        TabOrder = 2
        OnClick = CheckBoxTicksBottomRightClick
      end
      object ComboBoxTickStyle: TComboBox
        Left = 76
        Top = 28
        Width = 101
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
      object PanelSectionHeaderTicks: TPanel
        Left = 0
        Top = 2
        Width = 181
        Height = 21
        Align = alTop
        Alignment = taLeftJustify
        BevelOuter = bvNone
        Caption = ' Ticks'
        Color = clActiveCaption
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Segoe UI'
        Font.Style = [fsBold]
        ParentBackground = False
        ParentFont = False
        TabOrder = 4
        OnDblClick = PanelHeaderClick
        ExplicitLeft = 2
        ExplicitTop = 5
        ExplicitWidth = 179
        object ButtonSectionExpandTicks: TSpeedButton
          Left = 160
          Top = 0
          Width = 21
          Height = 21
          Align = alRight
          AllowAllUp = True
          Caption = #9660
          Flat = True
          OnClick = PanelHeaderClick
        end
      end
    end
    object PanelSectionButton: TPanel
      Left = 0
      Top = -334
      Width = 181
      Height = 193
      Align = alTop
      AutoSize = True
      BevelOuter = bvNone
      Padding.Top = 2
      Padding.Bottom = 8
      ShowCaption = False
      TabOrder = 3
      object LabelButtonStyle: TLabel
        Left = 10
        Top = 77
        Width = 28
        Height = 15
        Caption = 'Style:'
        FocusControl = ComboBoxButtonStyle
      end
      object LabelButtonSize: TLabel
        Left = 10
        Top = 163
        Width = 23
        Height = 15
        Caption = 'Size:'
        FocusControl = SpinEditButtonSize1
      end
      object LabelButtonBorder: TLabel
        Left = 10
        Top = 106
        Width = 38
        Height = 15
        Caption = 'Border:'
        FocusControl = ComboBoxButtonBorder
      end
      object LabelButtonOrientation: TLabel
        Left = 10
        Top = 135
        Width = 63
        Height = 15
        Caption = 'Orientation:'
        FocusControl = ComboBoxButtonOrientation
      end
      object LabelButtonSizeX: TLabel
        Left = 123
        Top = 163
        Width = 6
        Height = 15
        Cursor = crHandPoint
        Hint = 'Click to swap Height/Width'
        Caption = 'x'
        FocusControl = SpinEditButtonSize1
        OnClick = LabelButtonSizeXClick
      end
      object ComboBoxButtonStyle: TComboBox
        Left = 76
        Top = 74
        Width = 101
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
        Top = 28
        Width = 97
        Height = 17
        Caption = 'Enabled'
        TabOrder = 1
        OnClick = CheckBoxButtonEnabledClick
      end
      object SpinEditButtonSize1: TSpinEdit
        Left = 76
        Top = 161
        Width = 38
        Height = 24
        MaxValue = 30
        MinValue = 1
        TabOrder = 2
        Value = 1
        OnChange = SpinEditButtonSize1Change
      end
      object ComboBoxButtonBorder: TComboBox
        Left = 76
        Top = 103
        Width = 101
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
        Top = 51
        Width = 97
        Height = 17
        Caption = 'FocusRect'
        TabOrder = 4
        OnClick = CheckBoxButtonFocusRectClick
      end
      object ComboBoxButtonOrientation: TComboBox
        Left = 76
        Top = 132
        Width = 101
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
        Left = 139
        Top = 161
        Width = 38
        Height = 24
        MaxValue = 30
        MinValue = 1
        TabOrder = 6
        Value = 1
        OnChange = SpinEditButtonSize2Change
      end
      object PanelSectionHeaderButton: TPanel
        Left = 0
        Top = 2
        Width = 181
        Height = 21
        Align = alTop
        Alignment = taLeftJustify
        BevelOuter = bvNone
        Caption = ' Button'
        Color = clActiveCaption
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Segoe UI'
        Font.Style = [fsBold]
        ParentBackground = False
        ParentFont = False
        TabOrder = 7
        OnDblClick = PanelHeaderClick
        ExplicitTop = 4
        object ButtonSectionExpandButton: TSpeedButton
          Left = 160
          Top = 0
          Width = 21
          Height = 21
          Align = alRight
          AllowAllUp = True
          Caption = #9660
          Flat = True
          OnClick = PanelHeaderClick
        end
      end
    end
    object PanelSectionLabels: TPanel
      Left = 0
      Top = 163
      Width = 181
      Height = 135
      Align = alTop
      AutoSize = True
      BevelOuter = bvNone
      Padding.Top = 2
      Padding.Bottom = 8
      ShowCaption = False
      TabOrder = 4
      object LabelLabelsLevels: TLabel
        Left = 10
        Top = 77
        Width = 35
        Height = 15
        Caption = 'Levels:'
        FocusControl = SpinEditLabelsLevels
      end
      object LabelLabelsDisplayFormat: TLabel
        Left = 10
        Top = 107
        Width = 41
        Height = 15
        Caption = 'Format:'
        FocusControl = ComboBoxLabelsDisplayFormat
      end
      object CheckBoxLabelsTopLeft: TCheckBox
        Left = 10
        Top = 28
        Width = 97
        Height = 17
        Caption = 'Top/Left'
        TabOrder = 0
        OnClick = CheckBoxLabelsTopLeftClick
      end
      object SpinEditLabelsLevels: TSpinEdit
        Left = 76
        Top = 74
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
        Top = 51
        Width = 97
        Height = 17
        Caption = 'Bottom/Right'
        TabOrder = 2
        OnClick = CheckBoxLabelsBottomRightClick
      end
      object ComboBoxLabelsDisplayFormat: TComboBox
        Left = 76
        Top = 104
        Width = 101
        Height = 23
        Style = csDropDownList
        TabOrder = 3
        OnChange = ComboBoxLabelsDisplayFormatChange
        Items.Strings = (
          'Custom'
          'Position'
          'Value')
      end
      object PanelSectionHeaderLabels: TPanel
        Left = 0
        Top = 2
        Width = 181
        Height = 21
        Align = alTop
        Alignment = taLeftJustify
        BevelOuter = bvNone
        Caption = ' Labels'
        Color = clActiveCaption
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Segoe UI'
        Font.Style = [fsBold]
        ParentBackground = False
        ParentFont = False
        TabOrder = 4
        OnDblClick = PanelHeaderClick
        ExplicitLeft = 2
        ExplicitTop = 5
        ExplicitWidth = 179
        object ButtonSectionExpandLabels: TSpeedButton
          Left = 160
          Top = 0
          Width = 21
          Height = 21
          Align = alRight
          AllowAllUp = True
          Caption = #9660
          Flat = True
          OnClick = PanelHeaderClick
        end
      end
    end
    object PanelSectionCaptions: TPanel
      Left = 0
      Top = 467
      Width = 181
      Height = 128
      Align = alTop
      AutoSize = True
      BevelOuter = bvNone
      Padding.Top = 2
      Padding.Bottom = 8
      ShowCaption = False
      TabOrder = 5
      object LabelCaptionsDisplayFormat: TLabel
        Left = 10
        Top = 100
        Width = 41
        Height = 15
        Caption = 'Format:'
        FocusControl = ComboBoxCaptionsDisplayFormat
      end
      object RadioButtonCaptionsAboveLeft: TRadioButton
        Left = 10
        Top = 51
        Width = 97
        Height = 17
        Caption = 'Above/Left'
        TabOrder = 0
        OnClick = RadioButtonCaptionsAboveLeftClick
      end
      object RadioButtonCaptionsBelowRight: TRadioButton
        Left = 10
        Top = 74
        Width = 97
        Height = 17
        Caption = 'Below/Right'
        TabOrder = 1
        OnClick = RadioButtonCaptionsBelowRightClick
      end
      object ComboBoxCaptionsDisplayFormat: TComboBox
        Left = 76
        Top = 97
        Width = 101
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
        Top = 28
        Width = 97
        Height = 17
        Caption = 'Visible'
        TabOrder = 3
        OnClick = CheckBoxCaptionsVisibleClick
      end
      object PanelSectionHeaderCaptions: TPanel
        Left = 0
        Top = 2
        Width = 181
        Height = 21
        Align = alTop
        Alignment = taLeftJustify
        BevelOuter = bvNone
        Caption = ' Captions'
        Color = clActiveCaption
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Segoe UI'
        Font.Style = [fsBold]
        ParentBackground = False
        ParentFont = False
        TabOrder = 4
        OnDblClick = PanelHeaderClick
        ExplicitLeft = 2
        ExplicitTop = 5
        ExplicitWidth = 179
        object ButtonSectionExpandCaptions: TSpeedButton
          Left = 160
          Top = 0
          Width = 21
          Height = 21
          Align = alRight
          AllowAllUp = True
          Caption = #9660
          Flat = True
          OnClick = PanelHeaderClick
        end
      end
    end
    object PanelSectionSteppers: TPanel
      Left = 0
      Top = 298
      Width = 181
      Height = 169
      Align = alTop
      AutoSize = True
      BevelOuter = bvNone
      Padding.Top = 2
      Padding.Bottom = 8
      ShowCaption = False
      TabOrder = 6
      object Label3: TLabel
        Left = 10
        Top = 54
        Width = 28
        Height = 15
        Caption = 'Style:'
        FocusControl = ComboBoxSteppersStyle
      end
      object Label5: TLabel
        Left = 10
        Top = 83
        Width = 43
        Height = 15
        Caption = 'Symbol:'
        FocusControl = ComboBoxSteppersSymbol
      end
      object Label6: TLabel
        Left = 10
        Top = 112
        Width = 63
        Height = 15
        Caption = 'Orientation:'
        FocusControl = ComboBoxSteppersOrientation
      end
      object Label8: TLabel
        Left = 10
        Top = 143
        Width = 39
        Height = 15
        Caption = 'Layout:'
        FocusControl = ComboBoxSteppersLayout
      end
      object ComboBoxSteppersStyle: TComboBox
        Left = 76
        Top = 51
        Width = 101
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 0
        Text = 'Round'
        OnChange = ComboBoxSteppersStyleChange
        Items.Strings = (
          'Round')
      end
      object ComboBoxSteppersSymbol: TComboBox
        Left = 76
        Top = 80
        Width = 101
        Height = 23
        Style = csDropDownList
        ItemIndex = 1
        TabOrder = 1
        Text = 'PlusMinus'
        OnChange = ComboBoxSteppersSymbolChange
        Items.Strings = (
          'None'
          'PlusMinus'
          'Arrow'
          'Chevron')
      end
      object ComboBoxSteppersOrientation: TComboBox
        Left = 76
        Top = 109
        Width = 101
        Height = 23
        Style = csDropDownList
        ItemIndex = 0
        TabOrder = 2
        Text = 'Parallel'
        OnChange = ComboBoxSteppersOrientationChange
        Items.Strings = (
          'Parallel'
          'Perpendicular'
          'Horizontal'
          'Vertical')
      end
      object PanelSectionHeaderSteppers: TPanel
        Left = 0
        Top = 2
        Width = 181
        Height = 21
        Align = alTop
        Alignment = taLeftJustify
        BevelOuter = bvNone
        Caption = ' Steppers'
        Color = clActiveCaption
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Segoe UI'
        Font.Style = [fsBold]
        ParentBackground = False
        ParentFont = False
        TabOrder = 3
        OnDblClick = PanelHeaderClick
        ExplicitTop = 4
        object ButtonSectionExpandSteppers: TSpeedButton
          Left = 160
          Top = 0
          Width = 21
          Height = 21
          Align = alRight
          AllowAllUp = True
          Caption = #9660
          Flat = True
          OnClick = PanelHeaderClick
        end
      end
      object CheckBoxSteppersVisible: TCheckBox
        Left = 10
        Top = 28
        Width = 97
        Height = 17
        Caption = 'Visible'
        TabOrder = 4
        OnClick = CheckBoxSteppersVisibleClick
      end
      object ComboBoxSteppersLayout: TComboBox
        Left = 76
        Top = 138
        Width = 101
        Height = 23
        Style = csDropDownList
        TabOrder = 5
        OnChange = ComboBoxSteppersLayoutChange
        Items.Strings = (
          'Foo')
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
      object PanelTrackbar: TPanel
        Left = 0
        Top = 0
        Width = 500
        Height = 208
        Align = alClient
        BevelOuter = bvNone
        ParentBackground = False
        TabOrder = 0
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
          Button.BorderStyle = Bevel
          StepperStyleName = 'TTrackBarStepperStyleRound'
          Steppers.Visible = True
          Steppers.Margin = 0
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
      object PanelRangebar: TPanel
        Left = 0
        Top = 22
        Width = 500
        Height = 236
        Align = alClient
        BevelOuter = bvNone
        ParentBackground = False
        TabOrder = 0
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
      end
    end
  end
  object ColorDialog: TColorDialog
    Options = [cdFullOpen, cdPreventFullOpen]
    Left = 92
    Top = 388
  end
  object Bitmap32List: TBitmap32List
    Bitmaps = <
      item
        Bitmap.DrawMode = dmBlend
        Bitmap.ResamplerClassName = 'TNearestResampler'
        Bitmap.Data = {
          1800000018000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000003E3E3E25434343FF
          434343FF434343FF434343FF434343FF434343FF434343FF434343FF434343FF
          434343FF434343FF434343FF434343FF434343FF434343FF434343FF434343FF
          000000000000000000000000000000000000000000000000434343FF434343FF
          434343FF434343FF434343FF434343FF434343FF434343FF434343FF434343FF
          434343FF434343FF434343FF434343FF434343FF434343FF434343FF434343FF
          000000000000000000000000000000000000000042424251434343FF434343F9
          0000000000000000000000000000000000000000000000000000000000000000
          00000000434343FF434343FF000000000000000000000000434343FF434343FF
          0000000000000000000000000000000000000000424242FE434343FF42424236
          0000000000000000000000000000000000000000000000000000000000000000
          00000000434343FF434343FF000000000000000000000000434343FF434343FF
          000000000000000000000000000000004444440F434343FF434343FF00000000
          0000000000000000000000000000000000000000000000000000000000000000
          00000000434343FF434343FF000000000000000000000000434343FF434343FF
          00000000000000000000000000000000424242DB434343FF4141418100000000
          0000000000000000000000000000000000000000000000000000000000000000
          00000000434343FF434343FF000000000000000000000000434343FF434343FF
          00000000000000000000000000000000434343FF434343FF0000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          00000000434343FF434343FF000000000000000000000000434343FF434343FF
          0000000000000000000000004242428F434343FF434343CA0000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          00000000434343FF434343FF000000000000000000000000434343FF434343FF
          000000000000000000000000434343FF434343FF333333050000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          00000000434343FF434343FF000000000000000000000000434343FF434343FF
          000000000000000000000000434343FF434343FF000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          00000000434343FF434343FF000000000000000000000000434343FF434343FF
          000000000000000000000000434343FF434343FF000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          00000000434343FF434343FF000000000000000000000000434343FF434343FF
          000000000000000000000000434343FF434343FF434343FF434343FF434343FF
          434343FF434343FF434343FF434343FF434343FF434343FF0000000000000000
          00000000434343FF434343FF434343FF434343FF434343FF434343FF434343FF
          00000000000000000000000042424223434343FF434343FF434343FF434343FF
          434343FF434343FF434343FF434343FF434343FF424242C20000000000000000
          43434345434343FF434343FF434343FF434343FF434343FF434343FF434343FF
          0000000000000000000000000000000000000000000000000000000000000000
          000000000000000000000000424242D9434343FF434343450000000040404044
          434343FF434343FF4242427F0000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          000000000000000000000000434343FF434343FF0000000042424242434343FF
          434343FF4242427F000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          000000000000000000000000434343FF434343FF4141413F434343FF434343FF
          4242427F00000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          00000000000000004343435C434343FF434343F1434343FF434343FF4242427F
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000434343CA434343FF434343FF434343FF4242427F00000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          00000000000000004141414E434343FF434343FF4242427F0000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          000000000000000000000000414141854242427F000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000}
      end
      item
        Bitmap.DrawMode = dmBlend
        Bitmap.ResamplerClassName = 'TNearestResampler'
        Bitmap.Data = {
          1800000018000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          000000000000000000000000000000000000000000000000000000004242427F
          4141417900000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000004242427F434343FF
          434343FF42424255000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          00000000000000000000000000000000000000004242427F434343FF434343FF
          434343FF434343C9000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          000000000000000000000000000000004242427F434343FF434343FF434343F1
          434343FF4040405B000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000004242427F434343FF434343FF4141413F434343FF
          434343FF00000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          00000000000000004242427F434343FF434343FF4343434100000000434343FF
          434343FF00000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          000000004242427F434343FF434343FF424242420000000042424246434343FF
          424242D800000000000000000000000000000000000000000000000000000000
          00000000000000000000000000000000434343FF434343FF434343FF434343FF
          434343FF434343FF434343FF434343450000000000000000434343C3434343FF
          434343FF434343FF434343FF434343FF434343FF434343FF434343FF434343FF
          3E3E3E25000000000000000000000000434343FF434343FF434343FF434343FF
          434343FF434343FF434343FF000000000000000000000000434343FF434343FF
          434343FF434343FF434343FF434343FF434343FF434343FF434343FF434343FF
          434343FF000000000000000000000000434343FF434343FF0000000000000000
          00000000434343FF434343FF0000000000000000000000000000000000000000
          00000000000000000000000000000000000000000000000000000000434343FF
          434343FF000000000000000000000000434343FF434343FF0000000000000000
          00000000434343FF434343FF0000000000000000000000000000000000000000
          00000000000000000000000000000000000000000000000000000000434343FF
          434343FF000000000000000000000000434343FF434343FF0000000000000000
          00000000434343FF434343FF0000000000000000000000000000000000000000
          00000000000000000000000000000000000000000000000033333305434343FF
          434343FF000000000000000000000000434343FF434343FF0000000000000000
          00000000434343FF434343FF0000000000000000000000000000000000000000
          000000000000000000000000000000000000000000000000424242C8434343FF
          4242428F000000000000000000000000434343FF434343FF0000000000000000
          00000000434343FF434343FF0000000000000000000000000000000000000000
          000000000000000000000000000000000000000000000000434343FF434343FF
          00000000000000000000000000000000434343FF434343FF0000000000000000
          00000000434343FF434343FF0000000000000000000000000000000000000000
          00000000000000000000000000000000000000004141417D434343FF424242DB
          00000000000000000000000000000000434343FF434343FF0000000000000000
          00000000434343FF434343FF0000000000000000000000000000000000000000
          0000000000000000000000000000000000000000434343FF434343FF4444440F
          00000000000000000000000000000000434343FF434343FF0000000000000000
          00000000434343FF434343FF0000000000000000000000000000000000000000
          0000000000000000000000000000000040404034434343FF424242FE00000000
          00000000000000000000000000000000434343FF434343FF0000000000000000
          00000000434343FF434343FF0000000000000000000000000000000000000000
          00000000000000000000000000000000434343F9434343FF4242425100000000
          00000000000000000000000000000000434343FF434343FF434343FF434343FF
          434343FF434343FF434343FF434343FF434343FF434343FF434343FF434343FF
          434343FF434343FF434343FF434343FF434343FF434343FF0000000000000000
          00000000000000000000000000000000434343FF434343FF434343FF434343FF
          434343FF434343FF434343FF434343FF434343FF434343FF434343FF434343FF
          434343FF434343FF434343FF434343FF434343FF4040402C0000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000000000000000000000000000000000000000000000000000
          0000000000000000}
      end>
    Left = 232
    Top = 383
  end
end
