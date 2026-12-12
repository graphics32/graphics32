unit GR32.Controls.TrackBar;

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
 * The Original Code is Trackbar control for Graphics32
 *
 * The Initial Developer of the Original Code is
 * Anders Melander, anders@melander.dk
 *
 * Portions created by the Initial Developer are Copyright (C) 2025
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

{-$define DEBUG_TRACKBAR32}

// For portability we need to override the GetCursor method On FPC instead
// of handling WM_SETCURSOR directly.
{$if (not defined(FPC))}
{$define USE_WM_SETCURSOR}
{$ifend}

{$SCOPEDENUMS ON}

uses
  Types,
  Classes,
  Generics.Collections,
  Graphics,
  Controls,
  ExtCtrls, // TTimer
  Messages,
  Forms, // Screen.Cursors, GetParentForm, THintWindow

  GR32,
  GR32_Image,
  GR32_ColorGradients,
  GR32_Containers;

  (*
  ** Position & Size dependencies:
  **
  **     - - - - - - - - - - - - - - - - - - -  <- - - - - - - Caption
  **     Min              1.5              Max
  **     - - - - - - - - - - - - - - - - - - -  <- - - - - - - Caption margin
  **
  **     - - - - - - - - - - - - - - - - - - -  <- - - - - - - Label
  **     0     1     2     3     4     5     6
  **     - - - - - - - - - - - - - - - - - - -  <- - - - - - - Label margin
  **     - - - - - - - - - - - - - - - - - - -  <- - - - - - - Tick
  **     | - - +-----+ - - | - - | - - | - - |  <- - - - - - - Button
  **     |     |     |     |     |     |     |
  **     - - - | ::: | - - - - - - - - - - - -  <- - - - - - - Tick margin
  **           |     |
  **     +-----+ ::: +-----------------------+  <- - - - - - - Track
  ** ----+ - - |     | - - - - - - - - - - - +  <- - - - - - - Center
  **     +-----+ ::: +-----------------------+  <- - - - - - - Track
  **           |     |
  **           | ::: |
  **           |     |
  **     - - - +-----+ - - - - - - - - - - - -  <- - - - - - - Button
  **
  *)

type
  TElementSize = record
  private
    function GetSize: integer;

  public
    Above: integer;
    Below: integer;

    property Size: integer read GetSize;

    class operator Add(const A, B: TElementSize): TElementSize;
    class function Max(const A, B: TElementSize): TElementSize; overload; static;
    class function Max(const A, B, C: TElementSize): TElementSize; overload; static;
  end;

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

  TColorSchemeOption = (UseStyleService, MixWithBackground, Dark);
  TColorSchemeOptions = set of TColorSchemeOption;

  TColorSchemeData = record
    Name: string;
    Options: TColorSchemeOptions;
    Colors: array[TColorSchemeElement] of TColorSchemeColors;
  end;
  PColorSchemeData = ^TColorSchemeData;

  ColorSchemeManager = record
  private class var
    FDefaultColorScheme: PColorSchemeData;
  public
    class procedure RegisterColorScheme(Scheme: PColorSchemeData); static;
    class procedure UnregisterColorScheme(Scheme: PColorSchemeData); static;

    class function Schemes: TArray<PColorSchemeData>; static;

    class function FindColorScheme(const Name: string): PColorSchemeData; static;
    class function GetColorScheme(const Name: string): PColorSchemeData; static;
    class procedure SetDefaultColorScheme(const Name: string); static;
    class property DefaultColorScheme: PColorSchemeData read FDefaultColorScheme;
  end;

type
  TCustomTrackBar32 = class;

  TTrackBarOrientation = (Horizontal, Vertical);

  TTrackBarPosition = (TopLeft, BottomRight);
  TTrackBarPositions = set of TTrackBarPosition;

  TTrackBarDisplayFormat = (
    Custom,             // Position/Value label is formatted using a custom format string
    Position,           // Show position
    Value,              // Show value
    Text                // Show format string as text
  );

  TTrackBarItemState = (
    Disabled,           // Either control or item is disabled

    Focused,            // Control is focused

    Active,             // Item is the active item.
                        // If control is focused then the active item is also the focused item.

    Hot,                // Item is "hot" - i.e. mouse is over item

    Pressed             // Item is being pressed - i.e. mouse button is down on item
  );
  TTrackBarItemStates = set of TTrackBarItemState;

  TTrackBarBorderStyle = (
    None,               // No border
    Flat,               // A single-color border
    Bevel,              // A beveled 3D border
    Themed              // Whatever the current theme thinks a border should look like (likely flat)
  );


  // PaintInfo          General size and position data
  // PaintData          Element specific paint data
  TTrackBarPaintInfoState = (
    ElementSize,                // TTrackBarPaintInfo.ElementSize
    ClientRect,                 // TTrackBarPaintInfo.ClientRect
    ButtonRects,                // TTrackBarPaintInfo.ButtonRects
    Track,                      // TTrackBarPaintInfo.TrackRect
    ButtonTracks,               // TTrackBarPaintInfo.ButtonTrackRects
    Ticks,                      // TTrackBarPaintInfo.*TicksRects
    Labels,                     // TTrackBarPaintInfo.LabelsRect
    Captions,                   // TTrackBarPaintInfo.CaptionRect
    Steppers                    // TTrackBarPaintInfo.StepperRects
  );
  TTrackBarPaintInfoStates = set of TTrackBarPaintInfoState;

  TTrackBarStepperRole = (Decrement, Increment);

  TTrackBarPaintInfo = record
    State: TTrackBarItemStates; // Not a metric, but it's just convenient to save the value here
    Valid: TTrackBarPaintInfoStates;
    ClientRect: TRect;          // Control client rect + Padding
    ElementSize: TElementSize;  // Perpendicular element size. Used to calculate the origin which all the elements are positioned relative to
    TrackRect: TRect;           // Track rect
    ButtonRects: TArray<TRect>; // Button rects
    ButtonTrackRects: TArray<TRect>; // Button track rects
    InnerTicksRect: TRect;      // Starting point of ticks, going outward = TrackRect + Ticks.Margin+1
    OuterTicksRect: TRect;      // Ending point of ticks, going outward = InnerTicksRect + Ticks.MajorSize
    TicksPixelRange: integer;   // InnerTicksRect.Width or Height, depending of orientation
    LabelsRect: TRect;          // Starting point of labels, going outward = OuterTicksRect + Labels.Margin
    OuterLabelsRect: TRect;     // Labels bounding box, going outward = LabelsRect + Labels.Size
    CaptionRect: TRect;         // Bounding box of captions. Positioned relative to LabelsRect
    StepperRects: array[TTrackBarStepperRole] of TRect; // Stepper button rects
  end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonOrientation
//
//------------------------------------------------------------------------------
// Specifies the orientation of an element, relative to the trackbar orientation
//------------------------------------------------------------------------------
  TTrackBarElementOrientation = (
    Parallel,                   // Element width/height, or direction, is
                                // oriented parallel to the trackbar.

    Perpendicular,              // Element width/height, or direction, is
                                // oriented perpendicular to the trackbar.

    Horizontal,                 // Element width/height, or direction, is
                                // oriented X/Y, parallel to the X-axis (normal)

    Vertical                    // Element width/height, or direction, is
                                // oriented Y/X, parallel to the Y-axis (swapped)
  );

//------------------------------------------------------------------------------
//
//      TTrackBarElement
//
//------------------------------------------------------------------------------
// Base class for track bar UI element.
//------------------------------------------------------------------------------
  TTrackBarElement = class abstract(TNotifiablePersistent)
  private
    FTrackBar: TCustomTrackBar32;
    FVisible: boolean;
    FOrientation: TTrackBarElementOrientation;
    FInvalidatingPaintInfo: boolean;

  protected
    function GetOwner: TPersistent; override;
    function GetVisible: boolean;
    procedure SetVisible(const Value: boolean); virtual;

  strict protected
    procedure DoChanged; override;

    // DimensionsChanged is used by the element to signal the trackbar that a
    // property which influences the element size has been changed.
    procedure Changed(ADimensionsChanged: boolean = False); reintroduce; virtual;

    function ResolveRelativeOrientation(AElementOrientation: TTrackBarElementOrientation): TTrackBarOrientation;
    function GetActualOrientation: TTrackBarOrientation; overload;
    procedure SetOrientation(const Value: TTrackBarElementOrientation); virtual;

  strict protected
    // InvalidatePaintInfo: Called by the class itself to invalidate its PaintInfo.
    // Forwards call to TrackBar.InvalidatePaintInfo
    procedure InvalidatePaintInfo(PaintInfoState: TTrackBarPaintInfoState); overload;
    procedure InvalidatePaintInfos(PaintInfoStates: TTrackBarPaintInfoStates); overload;

  protected
    // PaintInfoInvalidatedNotification: Called by TrackBar.InvalidatePaintInfo to notify that a PaintInfo has been invalidated
    procedure PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState); virtual;

  protected // To be published
    property Visible: boolean read GetVisible write SetVisible default True;
    // Orientation relative to the track bar orientation.
    property Orientation: TTrackBarElementOrientation read FOrientation write SetOrientation default TTrackBarElementOrientation.Parallel;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); virtual;
    destructor Destroy; override;

    procedure Assign(Source: TPersistent); override;

    // GetElementSize returns the size of the element, perpendicular to the trackbar.
    // The returned size measures the distance, below and above the trackbar, from
    // the end of the prior element to the end of the element itself, including
    // margins.
    function GetElementSize: TElementSize; virtual;

    // ApplyAutoSize is called by the control when its size changes.
    // If the element is auto sized then it should update its size and return True.
    function ApplyAutoSize: boolean;  virtual;

    // ScaleForPPI is called by the control when the control is adjusting its size
    // due to a DPI change.
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); virtual;

    // UpdatePaintInfo is called to have the element fill in any information that depends on it.
    procedure UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo); virtual;

    property Trackbar: TCustomTrackBar32 read FTrackBar;
    // ActualOrientation resolves the relative element orientation, specified by the
    // Orientation property, to an actual absolute horizon/vertical orientation.
    property ActualOrientation: TTrackBarOrientation read GetActualOrientation;

  end;


//------------------------------------------------------------------------------
//
//      TTrackBarElementWithDisplayFormat
//
//------------------------------------------------------------------------------
// Base class for track bar UI element with DisplayFormat property.
//------------------------------------------------------------------------------
  TTrackBarElementWithDisplayFormat = class abstract(TTrackBarElement)
  protected type
    TDisplayFormatStrings = array[TTrackBarDisplayFormat] of string;

  private
    FDisplayFormat: TTrackBarDisplayFormat;
    FFormatString: string;

  protected
    function GetDefaultDisplayFormats: TDisplayFormatStrings; virtual; abstract;
    function IsFormatStringStored: Boolean;
    procedure SetDisplayFormat(const Value: TTrackBarDisplayFormat); virtual;
    function GetFormatString: string;
    procedure SetFormatString(const Value: string); virtual;

    function DoResolveFormatString(const FormatString: string; MaxTicks: integer): string;
    function ResolveFormatString(MaxTicks: integer): string; overload;

  protected
    property DefaultDisplayFormats: TDisplayFormatStrings read GetDefaultDisplayFormats; // To remain protected

  protected // To be published
    property DisplayFormat: TTrackBarDisplayFormat read FDisplayFormat write SetDisplayFormat default TTrackBarDisplayFormat.Position;

    // For DisplayFormat=Custom, Value, or Position, the FormatString value is transformed
    // into a display text using the Format function.
    //
    // For Labels (per tick) and ToolTip (active button), only a single position/value
    // pair is supplied:
    //   0: Position
    //   1: Value
    //
    // For Captions, the full set of current and min/max values is supplied:
    //
    // Index  | TrackBar      | RangeBar
    // -------+---------------+-------------------------------------
    //    0   | Position      | PositionLow
    //    1   | Value         | ValueLow
    //    2   | Position      | PositionHigh
    //    3   | Value         | ValueHigh
    //    4   | PositionMin   | PositionMin
    //    5   | ValueMin      | ValueMin
    //    6   | PositionMax   | PositionMax
    //    7   | ValueMax      | ValueMax
    property FormatString: string read GetFormatString write SetFormatString stored IsFormatStringStored;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
  end;


//------------------------------------------------------------------------------
//
//      TTrackBarTrackStyle
//
//------------------------------------------------------------------------------
// Base class for track bar track styles.
//------------------------------------------------------------------------------
  TTrackBarTrackPaintData = record
  private type
    TTrackColors = record
      ColorFill: TColor32;
      ColorHighlight: TColor32;
      ColorShadow: TColor32;
    end;
  public
    TrackRect: TRect; // Copied from PaintInfo. Modified during paint
    TrackColors: TTrackColors;
  end;

  TTrackBarTrackStyle = class;
  TTrackBarTrackStyleClass = class of TTrackBarTrackStyle;

{$if defined(NO_GENERIC_METACLASS_LISTS)}
  TTrackBarTrackStyleList = class(TClassList)
  private
    function GetItem(Index: NativeInt): TTrackBarTrackStyleClass;
  public
    function Find(const AClassName: string): TTrackBarTrackStyleClass;
    property Items[Index: NativeInt]: TTrackBarTrackStyleClass read GetItem; default;
  end;
{$else}
  TTrackBarTrackStyleList = TCustomClassList<TTrackBarTrackStyleClass>;
{$ifend}

  TTrackBarTrackStyle = class(TTrackBarElement)
  private const
    DefaultSize = 3;

  private class var
    FTrackStyles: TTrackBarTrackStyleList;
    class destructor Destroy;

  public
    class procedure RegisterTrackStyle(ATrackStyle: TTrackBarTrackStyleClass);
    class procedure UnregisterTrackStyle(ATrackStyle: TTrackBarTrackStyleClass);
    class function StyleName: string; virtual;
    class property TrackStyles: TTrackBarTrackStyleList read FTrackStyles;

  private
    FSize: integer;
    FColor: TColor32;
    FSelectionColor: TColor32;
    FShowSelection: boolean;
    FCursor: TCursor;
    FBorderStyle: TTrackBarBorderStyle;

  protected type
     TTrackBarTrackPaintEvent = procedure(Sender: TTrackBarTrackStyle; ABuffer: TBitmap32; var APaintData: TTrackBarTrackPaintData; var Handled: boolean) of object;

  private
    FPaintHandler: TTrackBarTrackPaintEvent;

  protected
    procedure SetSize(Value: integer); virtual;
    function GetColor: TColor32;
    procedure SetColor(const Value: TColor32); virtual;
    procedure SetSelectionColor(const Value: TColor32); virtual;
    procedure SetShowSelection(const Value: boolean); virtual;
    procedure SetBorderStyle(const Value: TTrackBarBorderStyle); virtual;

  protected
    procedure Changed(ADimensionsChanged: boolean = False); override;
    procedure PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState); override;

    function DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarTrackPaintData): boolean; virtual;

    procedure Paint(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTrackPaintData);
    procedure PaintBorder(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTrackPaintData); virtual;
    procedure PaintFill(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTrackPaintData); virtual;
    procedure PaintSelection(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTrackPaintData); virtual;

  protected // To be published
    property BorderStyle: TTrackBarBorderStyle read FBorderStyle write SetBorderStyle default TTrackBarBorderStyle.Bevel;
    property Size: integer read FSize write SetSize default DefaultSize;
    property Color: TColor32 read FColor write SetColor default clDefault32;
    property SelectionColor: TColor32 read FSelectionColor write SetSelectionColor default clDefault32;
    property ShowSelection: boolean read FShowSelection write SetShowSelection default True;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;
    function GetElementSize: TElementSize; override;
    procedure UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo); override;

  published
    property Visible default True;
    property Cursor: TCursor read FCursor write FCursor default crHandPoint;
    property OnPaint: TTrackBarTrackPaintEvent read FPaintHandler write FPaintHandler;
  end;


//------------------------------------------------------------------------------
//
//      TTrackBarLabels
//
//------------------------------------------------------------------------------
// Track bar tick value labels.
// Created and owned by the trackbar. Used and painted by the
// TTrackBarTicksStyle class.
// TTrackBarTicksStyle.GetLabelsClass specifies the concrete labels class to
// use.
//------------------------------------------------------------------------------
  TTrackBarTick = record
    Position: integer;
    Level: integer;
    Ratio: Single;              // Ratio of full range: [0..1] or [1..0] (reverse)
    PixelPos: integer;          // Relative pixel position
    Text: string;
    TextSize: TSize;
  end;

  TTrackBarTicks = TArray<TTrackBarTick>;

  TTicksLevelInfo = record
    Size: integer;
    Color: TColor32;
  end;

  TTrackBarTicksPaintData = record
    Valid: boolean;
    ZeroIndex: integer;         // Tick index of position zero
    Ticks: TTrackBarTicks;
    LevelInfo: TArray<TTicksLevelInfo>;
  end;

  TCustomTrackBarLabels = class abstract(TTrackBarElementWithDisplayFormat)
  private const
    DefaultFormatStrings: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings = ('%0:d', '%0:d', '%1:.*n', '');
    DefaultMargin = 2;
    DefaultMinSpacing = 8;
    DefaultLevels = 1;

  private
    FPosition: TTrackBarPositions;
    FMargin: integer;
    FMinSpacing: integer;
    FLevels: integer;

  protected type
    TTrackBarLabelsPaintEvent = procedure(Sender: TCustomTrackBarLabels; ABuffer: TBitmap32; var APaintData: TTrackBarTicksPaintData; var Handled: boolean) of object;

  private
    FPaintHandler: TTrackBarLabelsPaintEvent;

  private const
    DefaultPosition = [];

  protected
    procedure Changed(ADimensionsChanged: boolean = False); override;
    procedure PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState); override;
    procedure GetPaintData(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData); virtual;
    function GetDefaultDisplayFormats: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings; override;

    function DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarTicksPaintData): boolean; virtual;

    procedure Paint(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);
    procedure PaintLabels(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData); virtual;

  protected
    procedure SetPosition(const Value: TTrackBarPositions); virtual;
    procedure SetMargin(Value: integer); virtual;
    procedure SetMinSpacing(Value: integer); virtual;
    procedure SetLevels(Value: integer); virtual;

    function ResolveFormatString(const APaintData: TTrackBarTicksPaintData): string; overload;

  protected // To be published
    property Position: TTrackBarPositions read FPosition write SetPosition default DefaultPosition;
    property Margin: integer read FMargin write SetMargin default DefaultMargin;
    property MinSpacing: integer read FMinSpacing write SetMinSpacing default DefaultMinSpacing;
    property Levels: integer read FLevels write SetLevels default DefaultLevels;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;
    function GetElementSize: TElementSize; override;
    procedure UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo); override;

    procedure GetSizes(var Sizes: TRect); virtual;

  published
    property Visible default False;
    property OnPaint: TTrackBarLabelsPaintEvent read FPaintHandler write FPaintHandler;
  end;

  TTrackBarLabelsClass = class of TCustomTrackBarLabels;

  TTrackBarLabels = class(TCustomTrackBarLabels)
  published
    // TODO : property Orientation;
    property Position;
    property Margin;
    property MinSpacing;
    property Levels;
    property DisplayFormat;
    property FormatString;
  end;


//------------------------------------------------------------------------------
//
//      TTrackBarTicksStyle
//
//------------------------------------------------------------------------------
// Base class for track bar ticks and label styles.
//------------------------------------------------------------------------------

  // TTrackBarTicksScaling specifies the scaling that will be applied to ticks
  // in order to satisfy the MinTickSpacing constraint.
  // Even though the enumeration is finite the scaling has no upper bound. The
  // following open ended sequence of scaling values are used:
  //   1, 2, 5, 10, 25, 50, 100, 250, 500, 1000, 2500, ...
  // or:
  //   [1, 2, 5], [1, 2.5, 5] * 10^n (for n > 0)
  // Note that a sequence will always be expanded regardless of the last scale
  // specified, so for example the set [Scale2, Scale5] implies a sequence of
  // [2, 5, 25, 50, 250, 500, ...]
  TTrackBarTicksScaling = (Scale2, Scale5, Scale10, Scale25, Scale50, Scale100);
  TTrackBarTicksScalings = set of TTrackBarTicksScaling;

  TTrackBarTicksStyle = class;
  TTrackBarTicksStyleClass = class of TTrackBarTicksStyle;

{$if defined(NO_GENERIC_METACLASS_LISTS)}
  TTrackBarTicksStyleList = class(TClassList)
  private
    function GetItem(Index: NativeInt): TTrackBarTicksStyleClass;
  public
    function Find(const AClassName: string): TTrackBarTicksStyleClass;
    property Items[Index: NativeInt]: TTrackBarTicksStyleClass read GetItem; default;
  end;
{$else}
  TTrackBarTicksStyleList = TCustomClassList<TTrackBarTicksStyleClass>;
{$ifend}

  TTrackBarTicksOption = (
    FractionalExtremes,         // Normally, if the MinPosition or MaxPosition tick
                                // doesn't lie on a whole increment, then no tick is
                                // shown at that position. Set FractionalExtremes
                                // to have these ticks shown as majors.

    ExtremesAreMajor            // Always display first and last ticks as major
                                // regardless of their calculated level.
  );
  TTrackBarTicksOptions = set of TTrackBarTicksOption;

  TTrackBarTicksStyle = class(TTrackBarElement)
  private class var
    FTicksStyles: TTrackBarTicksStyleList;
    class destructor Destroy;

  public
    class procedure RegisterTicksStyle(ATicksStyle: TTrackBarTicksStyleClass);
    class procedure UnregisterTicksStyle(ATicksStyle: TTrackBarTicksStyleClass);
    class function StyleName: string; virtual;
    class property TicksStyles: TTrackBarTicksStyleList read FTicksStyles;

  private const
    DefaultOptions = [TTrackBarTicksOption.FractionalExtremes];
    DefaultPosition = [TTrackBarPosition.TopLeft, TTrackBarPosition.BottomRight];
    DefaultScaling = [TTrackBarTicksScaling.Scale5, TTrackBarTicksScaling.Scale10];
    DefaultMargin = 2;
    DefaultMinSpacing = 8;

  protected type
    TTrackBarTicksPaintEvent = procedure(Sender: TTrackBarTicksStyle; ABuffer: TBitmap32; var APaintData: TTrackBarTicksPaintData; var Handled: boolean) of object;

  private
    FLabels: TCustomTrackBarLabels;
    FPosition: TTrackBarPositions;
    FMargin: integer;
    FMinSpacing: integer;
    FScaling: TTrackBarTicksScalings;

    FPaintHandler: TTrackBarTicksPaintEvent;
    FOptions: TTrackBarTicksOptions;

  protected
    procedure SetPosition(const Value: TTrackBarPositions); virtual;
    procedure SetMargin(Value: integer); virtual;
    procedure SetMinSpacing(Value: integer); virtual;
    procedure SetOptions(const Value: TTrackBarTicksOptions); virtual;
    procedure SetScaling(Value: TTrackBarTicksScalings); virtual;

  protected
    procedure Changed(ADimensionsChanged: boolean = False); override;
    procedure PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState); override;
    procedure GetPaintData(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData); virtual;
    procedure GetLevelInfo(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData); virtual;
    procedure GetTicks(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData); virtual;

    function DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarTicksPaintData): boolean; virtual;

    procedure Paint(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);
    procedure PaintTicks(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData); virtual;

  protected
    // SetLabels: Called by the trackbar to associate a labels object with the
    // ticks object. The labels object is owned by the trackbar.
    procedure SetLabels(Value: TCustomTrackBarLabels); virtual;
    property Labels: TCustomTrackBarLabels read FLabels;

  protected // To be published
    property Position: TTrackBarPositions read FPosition write SetPosition default DefaultPosition;
    property Margin: integer read FMargin write SetMargin default DefaultMargin;
    property MinSpacing: integer read FMinSpacing write SetMinSpacing default DefaultMinSpacing;
    property Scaling: TTrackBarTicksScalings read FScaling write SetScaling default DefaultScaling;
    property Options: TTrackBarTicksOptions read FOptions write SetOptions default DefaultOptions;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    function GetLabelsClass: TTrackBarLabelsClass; virtual;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;
    function GetElementSize: TElementSize; override;
    procedure UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo); override;

    procedure GetSizes(var Sizes: TRect); virtual;

  published
    property Visible default False;
    property OnPaint: TTrackBarTicksPaintEvent read FPaintHandler write FPaintHandler;
  end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStyle
//
//------------------------------------------------------------------------------
// Base class for track bar button styles.
//------------------------------------------------------------------------------

  TTrackBarButtonPaintData = record
    Index: integer;
    BoundsRect: TRect;
    State: TTrackBarItemStates;
  end;

  TTrackBarButtonStyle = class;
  TTrackBarButtonStyleClass = class of TTrackBarButtonStyle;

{$if defined(NO_GENERIC_METACLASS_LISTS)}
  TTrackBarButtonStyleList = class(TClassList)
  private
    function GetItem(Index: NativeInt): TTrackBarButtonStyleClass;
  public
    function Find(const AClassName: string): TTrackBarButtonStyleClass;
    property Items[Index: NativeInt]: TTrackBarButtonStyleClass read GetItem; default;
  end;
{$else}
  TTrackBarButtonStyleList = TCustomClassList<TTrackBarButtonStyleClass>;
{$ifend}

  TTrackBarButtonStyle = class abstract(TTrackBarElement)
  private class var
    FButtonStyles: TTrackBarButtonStyleList;
    class destructor Destroy;

  public
    class procedure RegisterButtonStyle(AButtonStyle: TTrackBarButtonStyleClass);
    class procedure UnregisterButtonStyle(AButtonStyle: TTrackBarButtonStyleClass);
    class function StyleName: string; virtual;
    class property ButtonStyles: TTrackBarButtonStyleList read FButtonStyles;

  private
    FEnabled: boolean;
    FFocusRect: boolean;
    FCursor: TCursor;

  protected type
    TTrackBarButtonPaintEvent = procedure(Sender: TTrackBarButtonStyle; ABuffer: TBitmap32; var APaintData: TTrackBarButtonPaintData; var Handled: boolean) of object;

  private
    FPaintHandler: TTrackBarButtonPaintEvent;

  protected
    procedure SetFocusRect(const Value: boolean); virtual;
    function GetHeight: integer; virtual; abstract;
    function GetWidth: integer; virtual; abstract;
    procedure SetEnabled(const Value: boolean); virtual;
    function GetCenterOffsetX: integer; virtual;
    function GetCenterOffsetY: integer; virtual;
    function GetCenterOffset: TPoint;
    function GetButtonSize: TSize; virtual;
    function GetActualButtonSize: TSize; virtual;

    property Width: integer read GetWidth;
    property Height: integer read GetHeight;

  protected
    function DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData): boolean; virtual;

    procedure Paint(Buffer: TBitmap32; const APaintData: TTrackBarButtonPaintData);
    procedure PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); virtual;
    procedure PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); virtual;
    procedure PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); virtual;
    procedure PaintFocusRect(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); virtual;

  protected // To be published
    property FocusRect: boolean read FFocusRect write SetFocusRect default True;

  protected
    // CenterOffset: Offset from center of button to tick-point/track center in horizontal orientation
    // CenterOffsetX moves the tick-points on the track but does not move the button.
    // CenterOffsetY moves the position of the button relative to the center of the track.
    property CenterOffsetX: integer read GetCenterOffsetX default 0;
    property CenterOffsetY: integer read GetCenterOffsetY default 0;
    property CenterOffset: TPoint read GetCenterOffset;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    function GetElementSize: TElementSize; override;

    // ButtonSize: Size if trackbar was horizontal and button wasn't rotated
    property ButtonSize: TSize read GetButtonSize;
    // ActualButtonSize: Size taking trackbar and button orientation into account
    property ActualButtonSize: TSize read GetActualButtonSize;

  published
    property Enabled: boolean read FEnabled write SetEnabled default True;
    property Cursor: TCursor read FCursor write FCursor default crHandPoint;
    property OnPaint: TTrackBarButtonPaintEvent read FPaintHandler write FPaintHandler;
  end;


//------------------------------------------------------------------------------
//
//      TCustomTrackBarCaptions
//
//------------------------------------------------------------------------------
// TrackBar captions abstract base class
//------------------------------------------------------------------------------
  TTrackBarCaptionsPaintData = record
    CaptionRect: TRect;
    CaptionValue: string;
    CaptionMin: string;
    CaptionMax: string;
  end;

  TTrackBarCaptionPosition = (AboveLeft, BelowRight);

  TCustomTrackBarCaptions = class;

  TCustomTrackBarCaption = class(TTrackBarElementWithDisplayFormat)
  private
    FCaptions: TCustomTrackBarCaptions;

  private
    function GetDisplayValue: string;

  protected
    function GetDefaultDisplayFormats: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings; override;

    property Captions: TCustomTrackBarCaptions read FCaptions;

  public
    constructor Create(ATrackBarCaptions: TCustomTrackBarCaptions); reintroduce; virtual;

    function GetElementSize: TElementSize; override;
    function GetSize: TSize;

    property DisplayValue: string read GetDisplayValue;

  published
    property FormatString;
  end;

  TValueTrackBarCaption = class(TCustomTrackBarCaption)
  published
    property Visible;
    property DisplayFormat;
  end;

  TMinMaxTrackBarCaption = class(TCustomTrackBarCaption)
  public
    constructor Create(ACaptions: TCustomTrackBarCaptions); override;
  published
    property Visible default False;
    property DisplayFormat default TTrackBarDisplayFormat.Text;
  end;


  TCustomTrackBarCaptions = class abstract(TTrackBarElement)
  private const
    DefaultMargin = 4;

  private
    FPosition: TTrackBarCaptionPosition;
    FMargin: integer;
    FTextWidth: integer;
    FCaptionValue: TValueTrackBarCaption;
    FCaptionMin: TMinMaxTrackBarCaption;
    FCaptionMax: TMinMaxTrackBarCaption;

  private
    procedure SetCaptionValue(const Value: TValueTrackBarCaption);
    procedure SetCaptionMin(const Value: TMinMaxTrackBarCaption);
    procedure SetCaptionMax(const Value: TMinMaxTrackBarCaption);
    procedure SetMargin(Value: integer);
    procedure SetPosition(const Value: TTrackBarCaptionPosition);
    procedure SetTextWidth(const Value: integer);

  protected type
    TTrackBarCaptionsPaintEvent = procedure(Sender: TCustomTrackBarCaptions; ABuffer: TBitmap32; var APaintData: TTrackBarCaptionsPaintData; var Handled: boolean) of object;

  private
    FPaintHandler: TTrackBarCaptionsPaintEvent;

  protected
    procedure Changed(ADimensionsChanged: boolean = False); override;
    procedure PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState); override;
    function DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarCaptionsPaintData): boolean; virtual;
    function GetDefaultDisplayFormats: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings; virtual; abstract;

  protected // To be published
    property CaptionValue: TValueTrackBarCaption read FCaptionValue write SetCaptionValue;
    property CaptionMin: TMinMaxTrackBarCaption read FCaptionMin write SetCaptionMin;
    property CaptionMax: TMinMaxTrackBarCaption read FCaptionMax write SetCaptionMax;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;
    destructor Destroy; override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;
    function GetElementSize: TElementSize; override;
    procedure UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo); override;

    procedure GetSizes(var Sizes: TRect); virtual;

    procedure Paint(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo);

  published
    property Visible default False;
    // TODO : property Orientation;
    property Position: TTrackBarCaptionPosition read FPosition write SetPosition default TTrackBarCaptionPosition.AboveLeft;
    property Margin: integer read FMargin write SetMargin default DefaultMargin;
    // Width of the text in the text direction. If zero, then the width is calculated based on the font and the FormatString
    property TextWidth: integer read FTextWidth write SetTextWidth default 0;
    property OnPaint: TTrackBarCaptionsPaintEvent read FPaintHandler write FPaintHandler;
  end;

  TTrackBarCaptionsClass = class of TCustomTrackBarCaptions;


//------------------------------------------------------------------------------
//
//      TTrackBarStepperStyle
//
//------------------------------------------------------------------------------
// Base class for track bar stepper (decrement/increment) button styles.
//------------------------------------------------------------------------------
  TTrackBarStepperSymbol = (
    None,                       // Blank button (e.g. for custom OnPaint)
    PlusMinus,                  // '-' and '+'
    Arrow,                      // Filled triangles, oriented along track axis
    Chevron                     // Stroke chevrons '<' / '>' or '^' / 'v'
  );

  TTrackBarStepperSymbolKind = (
    Semantic,                   // Meaning-based symbols (e.g. - / +, quiet / loud)
    Directional                 // Spatial direction symbols (e.g. arrows, chevrons)
  );

  TTrackBarStepperLayout = (
    Ends,                       // Decrement at min end, Increment at max end
    Near,                       // Both grouped at the near (top/left) end
    Far                         // Both grouped at the far (bottom/right) end
  );

  TTrackBarStepperAction = (
    SmallChange,                // Step by TrackBar.SmallChange
    LargeChange,                // Step by TrackBar.LargeChange
    Extremes                    // Jump directly to PositionMin / PositionMax
  );

  TTrackBarStepperPaintData = record
    Role: TTrackBarStepperRole;
    BoundsRect: TRect;
    State: TTrackBarItemStates;
  end;

  TTrackBarStepperClickEvent = procedure(Sender: TObject; Role: TTrackBarStepperRole; var Handled: boolean) of object;

  TTrackBarStepperStyle = class;
  TTrackBarStepperStyleClass = class of TTrackBarStepperStyle;

{$if defined(NO_GENERIC_METACLASS_LISTS)}
  TTrackBarStepperStyleList = class(TClassList)
  private
    function GetItem(Index: NativeInt): TTrackBarStepperStyleClass;
  public
    function Find(const AClassName: string): TTrackBarStepperStyleClass;
    property Items[Index: NativeInt]: TTrackBarStepperStyleClass read GetItem; default;
  end;
{$else}
  TTrackBarStepperStyleList = TCustomClassList<TTrackBarStepperStyleClass>;
{$ifend}

  TTrackBarStepperStyle = class abstract(TTrackBarElement)
  private const
    DefaultMargin = 4;

  private class var
    FStepperStyles: TTrackBarStepperStyleList;
    class destructor Destroy;

  public
    class procedure RegisterStepperStyle(AStepperStyle: TTrackBarStepperStyleClass);
    class procedure UnregisterStepperStyle(AStepperStyle: TTrackBarStepperStyleClass);
    class function StyleName: string; virtual;
    class property StepperStyles: TTrackBarStepperStyleList read FStepperStyles;

  protected type
    TTrackBarStepperPaintEvent = procedure(Sender: TTrackBarStepperStyle; ABuffer: TBitmap32; var APaintData: TTrackBarStepperPaintData; var Handled: boolean) of object;

  private
    FEnabled: boolean;
    FMargin: integer;
    FLayout: TTrackBarStepperLayout;
    FAction: TTrackBarStepperAction;
    FAutoDisable: boolean;
    FCursor: TCursor;
    FPaintHandler: TTrackBarStepperPaintEvent;

  protected
    procedure SetVisible(const Value: boolean); override;
    procedure SetEnabled(const Value: boolean); virtual;
    procedure SetMargin(Value: integer); virtual;
    procedure SetLayout(const Value: TTrackBarStepperLayout); virtual;
    procedure SetAction(const Value: TTrackBarStepperAction); virtual;
    procedure SetAutoDisable(const Value: boolean); virtual;
    function GetHeight: integer; virtual; abstract;
    function GetWidth: integer; virtual; abstract;
    function GetStepperSize: TSize; virtual;
    function GetActualStepperSize: TSize; virtual;
    function GetSymbolKind: TTrackBarStepperSymbolKind; virtual;

    property Width: integer read GetWidth;
    property Height: integer read GetHeight;

  protected
    procedure Changed(ADimensionsChanged: boolean = False); override;
    procedure PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState); override;

    function DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData): boolean; virtual;

    procedure Paint(Buffer: TBitmap32; const APaintData: TTrackBarStepperPaintData);
    procedure PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData); virtual;
    procedure PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData); virtual;
    procedure PaintGlyph(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData); virtual;

    procedure PaintSymbolGlyph(Buffer: TBitmap32; const ARect: TRect; ASymbol: TTrackBarStepperSymbol;
      ARole: TTrackBarStepperRole; AColor: TColor32; AMargin: integer);

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;
    function GetElementSize: TElementSize; override;
    procedure UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo); override;
    procedure GetInsets(var NearInset, FarInset: integer);

    // StepperSize: Size if trackbar was horizontal and stepper wasn't rotated
    property StepperSize: TSize read GetStepperSize;
    // ActualStepperSize: Size taking trackbar and stepper orientation into account
    property ActualStepperSize: TSize read GetActualStepperSize;
    // SymbolKind: Whether the stepper symbols are semantic (+/-) or directional (arrows/chevrons)
    property SymbolKind: TTrackBarStepperSymbolKind read GetSymbolKind;

  published
    property Visible default False;
    property Enabled: boolean read FEnabled write SetEnabled default True;
    property Margin: integer read FMargin write SetMargin default DefaultMargin;
    property Layout: TTrackBarStepperLayout read FLayout write SetLayout default TTrackBarStepperLayout.Ends;
    property Action: TTrackBarStepperAction read FAction write SetAction default TTrackBarStepperAction.SmallChange;
    property AutoDisable: boolean read FAutoDisable write SetAutoDisable default True;
    property Cursor: TCursor read FCursor write FCursor default crHandPoint;
    property OnPaint: TTrackBarStepperPaintEvent read FPaintHandler write FPaintHandler;
  end;

//------------------------------------------------------------------------------
//
//      TTrackBarToolTip
//
//------------------------------------------------------------------------------
// Position/Value tracking tool tip
//------------------------------------------------------------------------------
  TTrackBarToolTipPosition = (AboveLeft, BelowRight);

  TTrackBarToolTip = class(TTrackBarElementWithDisplayFormat)
  private const
    DefaultOffset = 10;
    DefaultFormatStrings: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings = ('%0:d (%1:.*n)', '%0:d', '%1:.*n', '');

  private
    FPosition: TTrackBarToolTipPosition;
    FOffset: integer;

  protected
    function GetDefaultDisplayFormats: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings; override;
    function CanShow: boolean;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;

  published
    property DisplayFormat;
    property FormatString;
    property Enabled: boolean read GetVisible write SetVisible default True;
    property Position: TTrackBarToolTipPosition read FPosition write FPosition default TTrackBarToolTipPosition.AboveLeft;
    property Offset: integer read FOffset write FOffset default DefaultOffset;
  end;


//------------------------------------------------------------------------------
//
//      Tooltip window
//
//------------------------------------------------------------------------------
  TTrackBarToolTipWindow = class(THintWindow)
{$if (not defined(FPC))}
  private
    procedure WMActivateApp(var Message: TWMActivateApp); message WM_ACTIVATEAPP;
{$ifend}
  end;


//------------------------------------------------------------------------------
//
//      TCustomTrackBar32
//
//------------------------------------------------------------------------------
// Track bar control base class
//------------------------------------------------------------------------------
  TCustomTrackBar32 = class abstract(TCustomPaintBox32)
  private
    class destructor Destroy;

{$ifdef FPC}
  protected type
    TPadding = class(TPersistent)
    private
      FTrackBar: TCustomTrackBar32;
      FValues: array[0..3] of Cardinal;
      function GetPadding(Index: Integer): Cardinal;
      procedure SetPadding(Index: Integer; Value: Cardinal);
    public
      constructor Create(ATrackBar: TCustomTrackBar32);
      procedure Assign(Source: TPersistent); override;
      procedure ScaleForPPI(CurrentPPI, NewPPI: Integer);
    published
      property Left: Cardinal index 0 read GetPadding write SetPadding default 0;
      property Top: Cardinal index 1 read GetPadding write SetPadding default 0;
      property Right: Cardinal index 2 read GetPadding write SetPadding default 0;
      property Bottom: Cardinal index 3 read GetPadding write SetPadding default 0;
    end;
{$endif}

  protected type
    TTrackBarValue = record
      Position: integer;
    end;

    TTrackBarHitTestElement = (None, Track, Scroll, Button, Stepper);

    TTrackBarHitTest = record
      MousePos: TPoint;
      Shift: TShiftState;
      Element: TTrackBarHitTestElement;
      case TTrackBarHitTestElement of
        TTrackBarHitTestElement.Button:
          (Button: record Index: integer; end);

        TTrackBarHitTestElement.Scroll:
          (Scroll: record Position: integer; end);

        TTrackBarHitTestElement.Track:
          (Track: record Position: integer; end);

        TTrackBarHitTestElement.Stepper:
          (Stepper: record Role: TTrackBarStepperRole; end);
    end;

  private type
    TElementsList = TList<TTrackBarElement>;

  private
    FElements: TElementsList;

  protected
    procedure AddElement(Element: TTrackBarElement);
    procedure RemoveElement(Element: TTrackBarElement);

  protected

{$ifndef DESIGN_SUBPROPERTY_EVENTS}
  protected
    FDummyEvent: TNotifyEvent;
{$endif DESIGN_SUBPROPERTY_EVENTS}

  private
    class var FToolTipWindow: THintWindow;

  protected
    procedure DisplayToolTip; virtual;
    procedure HideToolTip; virtual;
    function GetToolTipWindow: THintWindow;
    function GetToolTipWindowClass: THintWindowClass; virtual;

  protected
    function GetCaptionsClass: TTrackBarCaptionsClass; virtual; abstract;

  private
    FActiveButton: integer;
    FHotButton: integer;
    FTracking: boolean; // Are we inside BeginTracking/EndTracking
    FPositionChanged: boolean; // Changed inside BeginTracking/EndTracking
    FNeedAdjustBounds: boolean;
    procedure SetActiveButton(Index: integer);
    procedure SetHotButton(Index: integer);
    procedure BeginTracking;
    procedure EndTracking;
    procedure CancelTracking;

  protected
    property ActiveButton: integer read FActiveButton write SetActiveButton;
    property HotButton: integer read FHotButton write SetHotButton;

  private
    // Properties
    FColorScheme: PColorSchemeData;
    FOrientation: TTrackBarOrientation;
    FTrackStyle: TTrackBarTrackStyleClass;
    FTrack: TTrackBarTrackStyle;
    FTicksStyle: TTrackBarTicksStyleClass;
    FTicks: TTrackBarTicksStyle;
    FLabels: TCustomTrackBarLabels;
    FCaptions: TCustomTrackBarCaptions;
    FToolTip: TTrackBarToolTip;
    FValues: TArray<TTrackBarValue>;
    FValueMin: Double;
    FPositionMin: integer;
    FValueMax: Double;
    FPositionMax: integer;
    FSmallChange: integer;
    FLargeChange: integer;
    FReverse: boolean;
{$ifdef FPC}
    FPadding: TPadding;
    FAutoAdjustingLayout: boolean;
{$endif}
    FOnChanging: TNotifyEvent;
    FOnChange: TNotifyEvent;
  protected
    // State
    FHitTest: TTrackBarHitTest;
    FMouseTrackingOffset: TPoint;
    FFontIsValid: boolean;
    FPaintInfo: TTrackBarPaintInfo;
    FTicksPaintData: TTrackBarTicksPaintData;

  private type
    TScrollState = (None, Start, Scroll);

  private
    // Scroll
    FScrollHitTest: TTrackBarHitTest;
    FScrollTimer: TTimer;
    FScrollState: TScrollState;

    procedure StartScroll(Interval: integer);
    procedure StopScroll;
    function PerformScroll: boolean;
    procedure ScrollHandler(Sender: TObject);

  private
    function IsValueMaxStored: Boolean;
    function IsValueMinStored: Boolean;
    function GetIsScaled: boolean;
    function GetColorScheme: string;
    procedure SetColorScheme(const Value: string);

  protected
    class procedure DesaturateBlend(F: TColor32; var B: TColor32; M: Cardinal);

    procedure SetToolTip(const Value: TTrackBarToolTip);
    procedure SetCaptions(const Value: TCustomTrackBarCaptions);

    procedure SetTrack(const Value: TTrackBarTrackStyle);
    procedure SetTrackStyle(Value: TTrackBarTrackStyleClass);
    function GetTrackStyleName: string;
    procedure SetTrackStyleName(const Value: string);
    function DefaultTrackStyle: TTrackBarTrackStyleClass; virtual;
    function IsTrackStyleNameStored: Boolean;

    procedure SetTicks(const Value: TTrackBarTicksStyle);
    procedure SetTicksStyle(Value: TTrackBarTicksStyleClass);
    function GetTicksStyleName: string;
    procedure SetTicksStyleName(const Value: string);
    function DefaultTicksStyle: TTrackBarTicksStyleClass; virtual;
    function IsTicksStyleNameStored: Boolean;

    procedure SetLabels(Value: TCustomTrackBarLabels);

    function GetPosition(Index: integer): integer;
    procedure SetPosition(Index: integer; AValue: integer);
    function GetValue(Index: integer): Double;
    procedure SetValue(Index: integer; AValue: Double);
    procedure SetPositionMin(AValue: integer);
    procedure SetPositionMax(AValue: integer);
    procedure SetValueMin(AValue: Double);
    procedure SetValueMax(AValue: Double);
    procedure SetSmallChange(AValue: integer);
    procedure SetLargeChange(AValue: integer);

    procedure SetOrientation(const Value: TTrackBarOrientation);
    procedure SetReverse(const Value: boolean);
{$ifdef FPC}
    procedure SetPadding(Value: TPadding);
{$endif}

  protected
    procedure Loaded; override;
    procedure DoEnter; override;
    procedure DoExit; override;
    procedure DoChanged; override;
    procedure CreateBuffer; override;
    procedure DoPaintBuffer; override; // Main paint routine
    function CanAutoSize(var NewWidth, NewHeight: Integer): Boolean; override;
{$ifdef FPC}
    procedure CalculatePreferredSize(var PreferredWidth, PreferredHeight: integer; WithThemeSpace: Boolean); override;
{$endif FPC}
    procedure Resize; override;
{$ifdef FPC}
    procedure ChangeScale(Multiplier, Divider: Integer); override;
{$endif FPC}
    procedure DoChangeScale(Multiplier, Divider: Integer); virtual;
    procedure MouseEnter; override;
    procedure MouseLeave; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    function DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean; override;
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
    procedure CMEnabledChanged(var Msg: TMessage); message CM_ENABLEDCHANGED;
    procedure CMColorChanged(var Message: TMessage); message CM_COLORCHANGED;
    procedure CMFontChanged(var Message: TMessage); message CM_FONTCHANGED;
    procedure CMWantSpecialKey(var Msg: TWMKey); message CM_WANTSPECIALKEY;
    procedure CMCancelMode(var Message: TCMCancelMode); message CM_CANCELMODE;
{$if (not defined(FPC))}
    procedure WMCancelMode(var Message: TWMCancelMode); message WM_CANCELMODE;
    procedure WMCaptureChanged(var Message: TMessage); message WM_CAPTURECHANGED;
    procedure WMKillFocus(var Message: TWMKillFocus); message WM_KILLFOCUS;
{$ifend}
{$if defined(USE_WM_SETCURSOR)}
    procedure WMSetCursor(var Msg: TWMSetCursor); message WM_SETCURSOR;
{$else}
    function GetCursor: TCursor; override;
{$ifend}

  protected
    procedure InvalidateFont; virtual;
    procedure UpdateFont(Force: boolean = False); virtual;

    function GetButtonCount: integer; virtual; abstract;
    function GetButton(Index: integer): TTrackBarButtonStyle; virtual; abstract;
    function GetButtonSpace: integer; virtual;
    function GetFirstButton: TTrackBarButtonStyle;
    function GetLastButton: TTrackBarButtonStyle;

    procedure PaintTrack;
    procedure PaintTicksAndLabels;

    procedure PaintButtons; virtual;
    procedure PaintButton(Index: integer; const APaintData: TTrackBarButtonPaintData);

    procedure PaintCaptions; virtual;
    procedure PaintSteppers; virtual;

    // Stepper hooks (implemented by descendants that support steppers, e.g. TTrackBar32)
    procedure GetStepperInsets(var NearInset, FarInset: integer); virtual;
    procedure UpdateSteppersMetrics(var APaintInfo: TTrackBarPaintInfo); virtual;
    function HitTestStepper(const APoint: TPoint; var ARole: TTrackBarStepperRole; var AEnabled: boolean): boolean; virtual;
    function GetStepperCursor(ARole: TTrackBarStepperRole): TCursor; virtual;
    procedure StepperMouseDown(ARole: TTrackBarStepperRole; Shift: TShiftState); virtual;
    function StepperMouseMove(Shift: TShiftState; X, Y: Integer): boolean; virtual;
    function StepperMouseUp(Shift: TShiftState; X, Y: Integer): boolean; virtual;
    procedure StepperMouseLeave; virtual;
    procedure StepperCancelTracking; virtual;

    // ElementChanged: Called by child elements (button, track, etc) when they have changed
    procedure ElementChanged(Sender: TObject);
    // DoPositionChanging: Called when the position/value changes, before the button is released
    procedure DoPositionChanging;
    // DoPositionChanged: Called when the position/value has changed, after the button is released
    procedure DoPositionChanged;

    function GetElementSize: TElementSize; virtual;
    procedure InvalidateTicksPaintData;
    procedure InvalidatePaintInfo; overload;
    procedure InvalidatePaintInfo(PaintInfoState: TTrackBarPaintInfoState); overload; virtual;
    procedure UpdatePaintInfo(PaintInfoState: TTrackBarPaintInfoState); overload; virtual;
    procedure UpdateElementSizeMetrics(var APaintInfo: TTrackBarPaintInfo);
    procedure UpdateClientRectMetrics(var APaintInfo: TTrackBarPaintInfo);
    procedure UpdateButtonRectMetrics(var APaintInfo: TTrackBarPaintInfo);
    procedure UpdateButtonTrackRectsMetrics(var APaintInfo: TTrackBarPaintInfo);
    procedure GetTrackRectForButton(Index: integer; var APaintInfo: TTrackBarPaintInfo; var ARect: TRect); virtual;
    procedure CalculateButtonRect(Index: integer; var ARect: TRect);
    function GetHitTest(const APoint: TPoint; Shift: TShiftState; var AHitTest: TTrackBarHitTest): boolean; virtual;
    // Convert mouse position in client coordinates to a position/value
    function ClientToPosition(const APoint: TPoint): integer; overload;
    function ClientToPosition(Index: integer; const APoint: TPoint): integer; overload; virtual;
    // Convert position/value to button X/Y position in client coordinates
    function PositionToClient(Index: integer; AValue: integer): integer; virtual;
    procedure InvalidateButton(Index: integer);
    function FindButton(APosition: integer): integer;

    procedure SanitizePositions;
    function SanitizePosition(Index: integer; const Value: Double): integer; virtual;
    function ValueToPosition(Index: integer; const Value: Double): integer; virtual;
    function PositionToValue(Index: integer; const Position: integer): Double; virtual;

    procedure Invalidate; reintroduce;
    procedure DoAdjustBounds;
    // AdjustBounds is presently called by child objects (buttons, track, etc.) when
    // any property that affects auto sizing has been changed. Also called by Loaded.
    procedure AdjustBounds;

  protected
    property IsScaled: boolean read GetIsScaled;

    property ButtonCount: integer read GetButtonCount;
    property Buttons[Index: integer]: TTrackBarButtonStyle read GetButton;
    // FirstButton: First button, taking Reverse into account
    property FirstButton: TTrackBarButtonStyle read GetFirstButton;
    // LastButton: Last button, taking Reverse into account
    property LastButton: TTrackBarButtonStyle read GetLastButton;
    property ButtonSpace: integer read GetButtonSpace;
    property Positions[Index: integer]: integer read GetPosition write SetPosition;
    property Values[Index: integer]: Double read GetValue write SetValue stored False;

  protected
    property ColorSchemeColors: PColorSchemeData read FColorScheme;

  protected // To be public/published
    property ColorScheme: string read GetColorScheme write SetColorScheme;
    property Orientation: TTrackBarOrientation read FOrientation write SetOrientation default TTrackBarOrientation.Horizontal;
    property Reverse: boolean read FReverse write SetReverse default False;

    property ToolTip: TTrackBarToolTip read FToolTip write SetToolTip;

    property TrackStyle: TTrackBarTrackStyleClass read FTrackStyle write SetTrackStyle; // Promote as public
    property TrackStyleName: string read GetTrackStyleName write SetTrackStyleName stored IsTrackStyleNameStored; // Promote as published
    property Track: TTrackBarTrackStyle read FTrack write SetTrack; // Promote as published
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
    property TrackEvents: TNotifyEvent read FDummyEvent; // Promote as published
{$endif DESIGN_SUBPROPERTY_EVENTS}

    property TicksStyle: TTrackBarTicksStyleClass read FTicksStyle write SetTicksStyle; // Promote as public
    property TicksStyleName: string read GetTicksStyleName write SetTicksStyleName stored IsTicksStyleNameStored; // Promote as published
    property Ticks: TTrackBarTicksStyle read FTicks write SetTicks; // Promote as published
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
    property TicksEvents: TNotifyEvent read FDummyEvent; // Promote as published
{$endif DESIGN_SUBPROPERTY_EVENTS}

    property Labels: TCustomTrackBarLabels read FLabels write SetLabels; // Promote as published
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
    property LabelsEvents: TNotifyEvent read FDummyEvent; // Promote as published
{$endif DESIGN_SUBPROPERTY_EVENTS}

    property Captions: TCustomTrackBarCaptions read FCaptions write SetCaptions; // Promote as published
{$ifndef DESIGN_SUBPROPERTY_EVENTS}
    property CaptionsEvents: TNotifyEvent read FDummyEvent; // Promote as published
{$endif DESIGN_SUBPROPERTY_EVENTS}

    property SmallChange: integer read FSmallChange write SetSmallChange default 1;
    property LargeChange: integer read FLargeChange write SetLargeChange default 10;

    property PositionMin: integer read FPositionMin write SetPositionMin default 0;
    property PositionMax: integer read FPositionMax write SetPositionMax default 100;

    property ValueMin: Double read FValueMin write SetValueMin stored IsValueMinStored nodefault;
    property ValueMax: Double read FValueMax write SetValueMax stored IsValueMaxStored nodefault;

{$ifdef FPC}
    property Padding: TPadding read FPadding write SetPadding;
{$endif}

    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    property OnChanging: TNotifyEvent read FOnChanging write FOnChanging;

  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

{$ifndef FPC}
    procedure ScaleForPPI(NewPPI: Integer); override;
{$else}
    function ScaleValue(Value: integer): integer;
    procedure ShouldAutoAdjust(var AWidth, AHeight: Boolean); override;
    procedure AutoAdjustLayout(AMode: TLayoutAdjustmentPolicy;
      const AFromPPI, AToPPI, AOldFormWidth, ANewFormWidth: Integer); override;
{$endif FPC}

    function GetItemColor(Item: TColorSchemeElement; Default: TColor32 = clDefault32): TColor32; overload;
    function GetItemColor(Item: TColorSchemeElement; State: TTrackBarItemStates; Default: TColor32 = clDefault32): TColor32; overload;

    property Tracking: boolean read FTracking;

  published
    property Enabled;
    property Visible;
    property OnEnter;
    property OnExit;
    property OnKeyDown;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
  end;


//------------------------------------------------------------------------------
//
//      TCustomButtonTrackBar32
//
//------------------------------------------------------------------------------
// Base class for track bars with one or more buttons
//------------------------------------------------------------------------------
type
  TCustomButtonTrackBar32 = class abstract(TCustomTrackBar32)
  private
    FButtonStyles: TArray<TTrackBarButtonStyleClass>;
    FButtons: TArray<TTrackBarButtonStyle>;

  protected
    function GetButton(Index: integer): TTrackBarButtonStyle; override;
    procedure SetButton(Index: integer; const Value: TTrackBarButtonStyle);
    function GetButtonStyle(Index: integer): TTrackBarButtonStyleClass;
    procedure SetButtonStyle(Index: integer; Value: TTrackBarButtonStyleClass);
    function GetButtonStyleName(Index: integer): string;
    procedure SetButtonStyleName(Index: integer; const Value: string);
    function DefaultButtonStyle: TTrackBarButtonStyleClass; virtual;
    function IsButtonStyleNameStored(const Index: Integer): boolean; virtual;

  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  end;

//------------------------------------------------------------------------------
//
//      TTrackBar32
//
//------------------------------------------------------------------------------
// Track bar with a single button - and two optional "stepper" buttons
//------------------------------------------------------------------------------
type
  TTrackBar32 = class(TCustomButtonTrackBar32)
  private
    FStepperStyle: TTrackBarStepperStyleClass;
    FSteppers: TTrackBarStepperStyle;
    FHotStepper: integer;
    FPressedStepper: integer;
    FPressedStepperInside: boolean;
    FStepperShift: TShiftState;
    FStepperTimer: TTimer;
    FOnStepperClick: TTrackBarStepperClickEvent;

    procedure SetPosition(AValue: integer);
    procedure SetValue(AValue: Double);
    function GetPosition: integer;
    function GetValue: Double;

    procedure SetSteppers(const Value: TTrackBarStepperStyle);
    procedure SetStepperStyle(Value: TTrackBarStepperStyleClass);
    function GetStepperStyleName: string;
    procedure SetStepperStyleName(const Value: string);
    function IsStepperStyleNameStored: Boolean;
    procedure SetHotStepper(Index: integer);
    procedure StartStepperTimer(Interval: integer);
    procedure StopStepperTimer;
    procedure StepperTimerHandler(Sender: TObject);

  protected
    function DefaultStepperStyle: TTrackBarStepperStyleClass; virtual;
    function GetButtonCount: integer; override;
    function GetCaptionsClass: TTrackBarCaptionsClass; override;
    function GetElementSize: TElementSize; override;
    procedure Loaded; override;
    procedure DoChangeScale(Multiplier, Divider: Integer); override;

    function IsStepperRoleEnabled(ARole: TTrackBarStepperRole): boolean; virtual;
    procedure DoStepperStep(ARole: TTrackBarStepperRole; Shift: TShiftState); virtual;

    procedure GetStepperInsets(var NearInset, FarInset: integer); override;
    procedure UpdateSteppersMetrics(var APaintInfo: TTrackBarPaintInfo); override;
    procedure PaintSteppers; override;
    function HitTestStepper(const APoint: TPoint; var ARole: TTrackBarStepperRole; var AEnabled: boolean): boolean; override;
    function GetStepperCursor(ARole: TTrackBarStepperRole): TCursor; override;
    procedure StepperMouseDown(ARole: TTrackBarStepperRole; Shift: TShiftState); override;
    function StepperMouseMove(Shift: TShiftState; X, Y: Integer): boolean; override;
    function StepperMouseUp(Shift: TShiftState; X, Y: Integer): boolean; override;
    procedure StepperMouseLeave; override;
    procedure StepperCancelTracking; override;

  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    property TrackStyle;
    property TicksStyle;
    property ButtonStyle: TTrackBarButtonStyleClass index 0 read GetButtonStyle write SetButtonStyle;
    property StepperStyle: TTrackBarStepperStyleClass read FStepperStyle write SetStepperStyle;

  published
    property ParentColor;
    property Color;
    property ParentFont;
    property Font;
    property Padding;
    property Align;
    property Anchors;
    property AutoSize;
    property Constraints;
    property Hint;
    property ParentShowHint;
    property ShowHint;
    property PopupMenu;
    property TabStop default True;
    property TabOrder;

    property ColorScheme;
    property Orientation;
    property Reverse;
    property Captions;
    property ToolTip;
    property TrackStyleName;
    property Track;
    property TicksStyleName;
    property Ticks;
    property Labels;
    property SmallChange;
    property LargeChange;
    property PositionMin;
    property PositionMax;
    property ValueMin;
    property ValueMax;

    property ButtonStyleName: string index 0 read GetButtonStyleName write SetButtonStyleName stored IsButtonStyleNameStored;
    property Button: TTrackBarButtonStyle index 0 read GetButton write SetButton;

    property StepperStyleName: string read GetStepperStyleName write SetStepperStyleName stored IsStepperStyleNameStored;
    property Steppers: TTrackBarStepperStyle read FSteppers write SetSteppers;

    property Position: integer read GetPosition write SetPosition default 0;
    property Value: Double read GetValue write SetValue stored False;

    property OnChanging;
    property OnChange;
    property OnStepperClick: TTrackBarStepperClickEvent read FOnStepperClick write FOnStepperClick;
    property OnClick;
    property OnContextPopup;
    property OnDblClick;
    property OnKeyPress;
    property OnKeyUp;
    property OnMouseWheel;
    property OnMouseWheelDown;
    property OnMouseWheelUp;

{$ifndef DESIGN_SUBPROPERTY_EVENTS}
    property ButtonEvents: TNotifyEvent read FDummyEvent;
    property SteppersEvents: TNotifyEvent read FDummyEvent;
    property TrackEvents;
    property TicksEvents;
    property LabelsEvents;
    property CaptionsEvents;
{$endif DESIGN_SUBPROPERTY_EVENTS}
  end;

  TTrackBarCaptions = class(TCustomTrackBarCaptions)
  private const
    DefaultFormatStrings: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings = ('%0:d (%1:.*n)', 'Position: %0:d', 'Value: %1:.*n', '');

  protected
    function GetDefaultDisplayFormats: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings; override;

  published
    property CaptionValue;
    property CaptionMin;
    property CaptionMax;
  end;


//------------------------------------------------------------------------------
//
//      TRangeBar32
//
//------------------------------------------------------------------------------
// Range bar with two buttons for lower and upper limit
//------------------------------------------------------------------------------
type
  TRangeBar32 = class(TCustomButtonTrackBar32)
  private const
    DefaultButtonSpace = 2;

  private
    FButtonSpace: integer;

  protected
    procedure DoChangeScale(Multiplier, Divider: Integer); override;
    function GetButtonSpace: integer; override;
    function GetButtonCount: integer; override;
    procedure SetButtonSpace(Value: integer);
    function SanitizePosition(Index: integer; const Value: Double): integer; override;
    procedure GetTrackRectForButton(Index: integer; var APaintInfo: TTrackBarPaintInfo; var ARect: TRect); override;
    function DefaultButtonStyle: TTrackBarButtonStyleClass; override;
    function GetCaptionsClass: TTrackBarCaptionsClass; override;

  public
    constructor Create(AOwner: TComponent); override;

    property TrackStyle;
    property TicksStyle;
    property ButtonStyleLow: TTrackBarButtonStyleClass index 0 read GetButtonStyle write SetButtonStyle;
    property ButtonStyleHigh: TTrackBarButtonStyleClass index 1 read GetButtonStyle write SetButtonStyle;

  published
    property ParentColor;
    property Color;
    property Font;
    property ParentFont;
    property Padding;
    property Align;
    property Anchors;
    property AutoSize;
    property Constraints;
    property Hint;
    property ParentShowHint;
    property ShowHint;
    property PopupMenu;
    property TabStop default True;
    property TabOrder;

    property ColorScheme;
    property Orientation;
    property Reverse;
    property Captions;
    property ToolTip;
    property TrackStyleName;
    property Track;
    property TicksStyleName;
    property Ticks;
    property Labels;
    property SmallChange;
    property LargeChange;
    property PositionMin;
    property PositionMax;
    property ValueMin;
    property ValueMax;

    property PositionLow: integer index 0 read GetPosition write SetPosition default 25;
    property PositionHigh: integer index 1 read GetPosition write SetPosition default 75;
    property ValueLow: Double index 0 read GetValue write SetValue stored False;
    property ValueHigh: Double index 1 read GetValue write SetValue stored False;

    property ButtonStyleNameLow: string index 0 read GetButtonStyleName write SetButtonStyleName stored IsButtonStyleNameStored;
    property ButtonStyleNameHigh: string index 1 read GetButtonStyleName write SetButtonStyleName stored IsButtonStyleNameStored;
    property ButtonLow: TTrackBarButtonStyle index 0 read GetButton write SetButton;
    property ButtonHigh: TTrackBarButtonStyle index 1 read GetButton write SetButton;
    property ButtonSpace: integer read GetButtonSpace write SetButtonSpace default DefaultButtonSpace;

    property OnChanging;
    property OnChange;
    property OnClick;
    property OnContextPopup;
    property OnDblClick;
    property OnKeyPress;
    property OnKeyUp;
    property OnMouseWheel;
    property OnMouseWheelDown;
    property OnMouseWheelUp;

{$ifndef DESIGN_SUBPROPERTY_EVENTS}
    property ButtonLowEvents: TNotifyEvent read FDummyEvent;
    property ButtonHighEvents: TNotifyEvent read FDummyEvent;
    property TrackEvents;
    property TicksEvents;
    property LabelsEvents;
    property CaptionsEvents;
{$endif DESIGN_SUBPROPERTY_EVENTS}
  end;

  TRangeBarCaptions = class(TCustomTrackBarCaptions)
  private const
    DefaultFormatStrings: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings = ('...', '%0:d - %2:d', '%1:.*n - %3:.*n', '');

  protected
    function GetDefaultDisplayFormats: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings; override;

  published
    property CaptionValue;
    property CaptionMin;
    property CaptionMax;
  end;


//------------------------------------------------------------------------------
//
//      Track styles
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// TTrackBarTrackStyleSimple
//------------------------------------------------------------------------------
// A simple track with a solid color and optional border
//------------------------------------------------------------------------------
type
  TTrackBarTrackStyleSimple = class(TTrackBarTrackStyle)
  published
    property BorderStyle;
    property Size;
    property Color;
    property SelectionColor;
    property ShowSelection;
  end;


//------------------------------------------------------------------------------
// TTrackBarTrackStyleGradient
//------------------------------------------------------------------------------
// A gradient color track
//------------------------------------------------------------------------------
type
  TTrackBarTrackStyleGradient = class(TTrackBarTrackStyle)
  private
    FFiller: TCustomLinearGradientPolygonFiller;
    FFillerReverse: boolean;
    FFillerDisabled: boolean;

    FEndColor: TColor32;
  protected
    procedure SetColor(const Value: TColor32); override;
    procedure SetEndColor(const Value: TColor32); virtual;

  protected
    procedure PaintFill(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTrackPaintData); override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;
    destructor Destroy; override;

    procedure Assign(Source: TPersistent); override;

  published
    property BorderStyle;
    property Size;
    property StartColor: TColor32 read GetColor write SetColor default clBlack32;
    property EndColor: TColor32 read FEndColor write SetEndColor default clWhite32;
  end;


//------------------------------------------------------------------------------
//
//      Ticks styles
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// TTrackBarTicksStyleSimple
//------------------------------------------------------------------------------
// Simple tick marks top and/or bottom
//------------------------------------------------------------------------------
type
  TTrackBarTicksStyleSimple = class(TTrackBarTicksStyle)
  private
    FFrequency: integer;
    FSize: integer;
    FColor: TColor32;

  protected
    procedure SetFrequency(Value: integer);
    procedure SetTickSize(Value: integer); virtual;
    procedure SetColor(const Value: TColor32); virtual;

  private const
    DefaultFrequency = 10;
    DefaultSize = 5;
    DefaultColor = clDefault32;

  protected
    procedure GetTicks(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData); override;
    procedure GetLevelInfo(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);  override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;
    procedure UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo); override;

    procedure GetSizes(var Sizes: TRect); override;

  published
    property Frequency: integer read FFrequency write SetFrequency default DefaultFrequency;
    property Size: integer read FSize write SetTickSize default DefaultSize;
    property Color: TColor32 read FColor write SetColor default DefaultColor;
    property Position;
    property Margin;
    property Visible;
    property OnPaint;
  end;


//------------------------------------------------------------------------------
// TTrackBarTicksStyleAdvanced
//------------------------------------------------------------------------------
// Advanced tick marks top and/or bottom
//------------------------------------------------------------------------------
type
  TTrackBarTicksStyleAdvanced = class(TTrackBarTicksStyle)
  private const
    mmMajor = 0;
    mmMinor = 1;
    DefaultOptions = [TTrackBarTicksOption.FractionalExtremes];
    DefaultPosition = [TTrackBarPosition.TopLeft, TTrackBarPosition.BottomRight];
    DefaultScaling = [TTrackBarTicksScaling.Scale5, TTrackBarTicksScaling.Scale10];
    DefaultMargin = 2;
    DefaultMinSpacing = 8;
    DefaultLevels = 1;
    DefaultSizeMajor = 5;
    DefaultSizeMinor = 3;

  private
    FLevels: integer;
    FSize: array[mmMajor..mmMinor] of integer;
    FColor: array[mmMajor..mmMinor] of TColor32;

  protected
    procedure SetLevels(Value: integer); virtual;
    function GetTickSize(Index: integer): integer;
    procedure SetTickSize(Index: integer; Value: integer); virtual;
    function GetColor(Index: integer): TColor32;
    procedure SetColor(Index: integer; const Value: TColor32); virtual;

  protected
    procedure GetTicks(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData); override;
    procedure GetLevelInfo(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);  override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;
    procedure UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo); override;

    procedure GetSizes(var Sizes: TRect); override;

  published
    property Levels: integer read FLevels write SetLevels default DefaultLevels;
    property MajorSize: integer index mmMajor read GetTickSize write SetTickSize default DefaultSizeMajor;
    property MinorSize: integer index mmMinor read GetTickSize write SetTickSize default DefaultSizeMinor;
    property MajorColor: TColor32 index mmMajor read GetColor write SetColor default clDefault32;
    property MinorColor: TColor32 index mmMinor read GetColor write SetColor default clDefault32;
    property Position;
    property Margin;
    property MinSpacing;
    property Scaling;
    property Options;
    property Visible;
    property OnPaint;
  end;


//------------------------------------------------------------------------------
//
//      Button styles
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// TCustomTrackBarButtonStyleSimple
//------------------------------------------------------------------------------
// Base class for simple rectangular buttons with border
//------------------------------------------------------------------------------
type
  TCustomTrackBarButtonStyleSimple = class(TTrackBarButtonStyle)
  private const
    DefaultWidth = 17;
    DefaultHeight = 25;

  private
    FBorderStyle: TTrackBarBorderStyle;
    FWidth: integer;
    FHeight: integer;

  protected
    function GetActualButtonSize: TSize; override;
    function GetHeight: integer; override;
    function GetWidth: integer; override;
    procedure SetHeight(const Value: integer); virtual;
    procedure SetWidth(const Value: integer); virtual;
    procedure SetBorderStyle(const Value: TTrackBarBorderStyle); virtual;

  protected
    procedure PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;
    procedure PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;
    procedure PaintFocusRect(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;

    function GetBorderColors(ABorderStyle: TTrackBarBorderStyle; var ColorBottomRight, ColorTopLeft: TColor32; AState: TTrackBarItemStates = []): boolean;
    procedure PaintBorder(Buffer: TBitmap32; const ARect: TRect; ColorBottomRight, ColorTopLeft: TColor32);

  protected // To be published
    property BorderStyle: TTrackBarBorderStyle read FBorderStyle write SetBorderStyle default TTrackBarBorderStyle.Flat;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;

  published
    property Width: integer read GetWidth write SetWidth default DefaultWidth;
    property Height: integer read GetHeight write SetHeight default DefaultHeight;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStyleSimple
//------------------------------------------------------------------------------
// A simple rectangular button
//
//         +---+
//   +-----|   |--------------+
//   |     |   |              |
//   +-----|   |--------------+
//         +---+
//
//------------------------------------------------------------------------------
type
  TTrackBarButtonStyleSimple = class(TCustomTrackBarButtonStyleSimple)
  published
    property BorderStyle;
    property FocusRect;
    property Orientation;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStyleDots
//------------------------------------------------------------------------------
// A rectangular button with grip dots
//
//         +---+
//   +-----|...|--------------+
//   |     |...|              |
//   +-----|...|--------------+
//         +---+
//
//------------------------------------------------------------------------------
type
  TTrackBarButtonStyleDots = class(TCustomTrackBarButtonStyleSimple)
  protected
    procedure PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;

  published
    property BorderStyle;
    property FocusRect;
    property Orientation;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStyleLines
//------------------------------------------------------------------------------
// A rectangular button with grip lines
//
//         +---+
//   +-----|===|--------------+
//   |     |===|              |
//   +-----|===|--------------+
//         +---+
//
//------------------------------------------------------------------------------
type
  TTrackBarButtonStyleLines = class(TCustomTrackBarButtonStyleSimple)
  protected
    procedure PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;

  published
    property BorderStyle;
    property FocusRect;
    property Orientation;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStyleColor
//------------------------------------------------------------------------------
// A rectangular button with an inner color-filled rectangle
//
//         +---+
//   +-----|+-+|--------------+
//   |     ||#||              |
//   +-----|+-+|--------------+
//         +---+
//
//------------------------------------------------------------------------------
type
  TTrackBarButtonStyleColor = class(TCustomTrackBarButtonStyleSimple)
  private
    FColor: TColor32;

  private
    procedure SetColor(const Value: TColor32);

  protected
    procedure PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;
    procedure Assign(Source: TPersistent); override;

  published
    property BorderStyle;
    property FocusRect;
    property Orientation;
    property Color: TColor32 read FColor write SetColor default clNone32;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStyleBitmap
//------------------------------------------------------------------------------
// A button with a bitmap
//
//         .....
//   +-----.   .--------------+
//   |     . ? .              |
//   +-----.   .--------------+
//         .....
//
//------------------------------------------------------------------------------
type
  TButtonStyleBitmapDrawMode = (
    Center,             // Bitmap is drawn unscaled and centered in the button
    Fit,                // Bitmap is scaled proportionally to fit the button
    Stretch,            // Bitmap is stretched to fill the button
    Tile,               // Bitmap is tiled to fill the button
    AutoSize            // The button is resized to the size of the bitmap
  );

  TTrackBarButtonStyleBitmap = class(TCustomTrackBarButtonStyleSimple)
  private
    FBitmap: TBitmap32;
    FTransparent: boolean;
    FDrawMode: TButtonStyleBitmapDrawMode;
    FCenterOffset: TPoint;
    FApplyingAutoSize: boolean;

  private
    procedure SetBitmap(const Value: TBitmap32);
    function GetBitmap: TBitmap32;
    function IsBitmapStored: Boolean;
    procedure BitmapChanged(Sender: TObject);
    procedure SetTransparent(const Value: boolean);
    procedure SetDrawMode(const Value: TButtonStyleBitmapDrawMode);
    procedure SetCenterOffsetX(Value: integer);
    procedure SetCenterOffsetY(Value: integer);

  protected
    function GetButtonSize: TSize; override;
    function GetActualButtonSize: TSize; override;
    procedure SetFocusRect(const Value: boolean); override;
    procedure SetHeight(const Value: integer); override;
    procedure SetWidth(const Value: integer); override;
    function GetCenterOffsetX: integer; override;
    function GetCenterOffsetY: integer; override;

    procedure PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;
    procedure PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;
    procedure PaintFocusRect(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;

  public
    destructor Destroy; override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;
    function ApplyAutoSize: boolean; override;

  published
    property BorderStyle;
    property FocusRect;
    property Orientation;
    property CenterOffsetX: integer read GetCenterOffsetX write SetCenterOffsetX default 0;
    property CenterOffsetY: integer read GetCenterOffsetY write SetCenterOffsetY default 0;
    property Bitmap: TBitmap32 read GetBitmap write SetBitmap stored IsBitmapStored;
    property DrawMode: TButtonStyleBitmapDrawMode read FDrawMode write SetDrawMode default TButtonStyleBitmapDrawMode.Center;
    property Transparent: boolean read FTransparent write SetTransparent default False;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStyleRound
//------------------------------------------------------------------------------
// A circle-shaped button
//
//          /---\
//   +-----/     \------------+
//   |     |     |            |
//   +-----\     /------------+
//          \---/
//
//------------------------------------------------------------------------------
type
  TTrackBarButtonStyleRound = class(TTrackBarButtonStyle)
  private const
    DefaultSize = 16;
    DefaultBorderWidth: Single = 1.5;
    DefaultInnerMargin: Single = 2.5;

  private
    FSize: integer;
    FBorderWidth: Single;
    FInnerMargin: Single;

  private
    procedure SetBorderWidth(Value: Single);
    function IsBorderWidthStored: Boolean;
    procedure SetInnerMargin(Value: Single);
    function IsInnerMarginStored: Boolean;

  protected
    function GetButtonSize: TSize; override;
    function GetWidth: integer; override;
    function GetHeight: integer; override;
    procedure SetSize(Value: integer);
    function DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData): boolean; override;
    function GetFillColor(const APaintData: TTrackBarButtonPaintData): TColor32; virtual;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;

  published
    property Orientation;
    property Size: integer read FSize write SetSize default DefaultSize;
    property BorderWidth: Single read FBorderWidth write SetBorderWidth stored IsBorderWidthStored nodefault;
    property InnerMargin: Single read FInnerMargin write SetInnerMargin stored IsInnerMarginStored nodefault;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStyleColorRound
//------------------------------------------------------------------------------
// A circle-shaped button with an inner color-filled circle
//
//          /---\
//   +-----/  #  \------------+
//   |     | ### |            |
//   +-----\  #  /------------+
//          \---/
//
//------------------------------------------------------------------------------
type
  TTrackBarButtonStyleColorRound = class(TTrackBarButtonStyleRound)
  private
    FColor: TColor32;

  private
    procedure SetColor(const Value: TColor32);

  protected
    function GetFillColor(const APaintData: TTrackBarButtonPaintData): TColor32; override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;

  published
    property Color: TColor32 read FColor write SetColor default clNone32;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStylePeepHole
//------------------------------------------------------------------------------
// A rectangular button with a transparent hole in the middle
//
//         +---+
//   +-----|+-+|--------------+
//   |     || ||              |
//   +-----|+-+|--------------+
//         +---+
//
//------------------------------------------------------------------------------
type
  TTrackBarButtonStylePeepHole = class(TCustomTrackBarButtonStyleSimple)
  private const
    DefaultMargin = 1;

  private
    FMargin: integer;
    FInnerBorderStyle: TTrackBarBorderStyle;
  private
    procedure SetMargin(Value: integer);
    procedure SetInnerBorderStyle(const Value: TTrackBarBorderStyle);

  protected
    procedure PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;

  published
    property BorderStyle;
    property FocusRect;
    property Orientation;
    property Margin: integer read FMargin write SetMargin default DefaultMargin;
    property InnerBorderStyle: TTrackBarBorderStyle read FInnerBorderStyle write SetInnerBorderStyle default TTrackBarBorderStyle.Flat;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStyleTriangle
//------------------------------------------------------------------------------
// A triangle button - positioned outside track pointing toward track
//
//   +------------------------+
//   |                        |
//   +------------+-----------+
//               / \
//              +---+
//
//------------------------------------------------------------------------------
type
  TTrackBarButtonStyleTriangle = class(TTrackBarButtonStyle)
  private const
    DefaultSize = 15;
    DefaultMargin = 1;

  private
    FSize: integer;
    FMargin: integer;
    FColor: TColor32;
    FPosition: TTrackBarPosition;

  private
    procedure SetSize(Value: integer);
    procedure SetMargin(Value: integer);
    procedure SetColor(const Value: TColor32);
    procedure SetPosition(const Value: TTrackBarPosition);

  protected
    function GetButtonSize: TSize; override;
    function GetHeight: integer; override;
    function GetWidth: integer; override;
    function GetCenterOffsetY: integer; override;
    function DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData): boolean; override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;
    function GetElementSize: TElementSize; override;

  published
    property Orientation;
    property Size: integer read FSize write SetSize default DefaultSize;
    property Margin: integer read FMargin write SetMargin default DefaultMargin;
    property Color: TColor32 read FColor write SetColor default clDefault32;
    property Position: TTrackBarPosition read FPosition write SetPosition default TTrackBarPosition.BottomRight;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStylePointer
//------------------------------------------------------------------------------
// A pointer arrow button
//
//                +
//               / \
//   +-----------| |----------+
//   |           | |          |
//   +-----------| |----------+
//               | |
//               +-+
//
//------------------------------------------------------------------------------
type
  TArrowDirection = (UpLeft, DownRight);

  TTrackBarButtonStylePointer = class(TCustomTrackBarButtonStyleSimple)
  private const
    DefaultWidth = 7;
    DefaultHeight = 15;

  private
    FDirection: TArrowDirection;
    FColor: TColor32;

  private
    procedure SetDirection(const Value: TArrowDirection);
    procedure SetColor(const Value: TColor32);

  protected
    procedure PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;
    procedure PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;

  published
    property Width default DefaultWidth;
    property Height default DefaultHeight;
    property Color: TColor32 read FColor write SetColor default clDefault32;
    property Direction: TArrowDirection read FDirection write SetDirection default TArrowDirection.UpLeft;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStyleArrow
//------------------------------------------------------------------------------
// A triangle arrow-in-a-box button - Typically used with TRangeBar32
//
//             +-----+
//             |   + |
//   +---------|  /| |--------+
//   |         | + | |        |
//   +---------|  \| |--------+
//             |   + |
//             +-----+
//
//------------------------------------------------------------------------------
type
  TTrackBarButtonStyleArrow = class(TCustomTrackBarButtonStyleSimple)
  private const
    DefaultWidth = 17;
    DefaultHeight = 17;
    DefaultMargin = 2;

  private
    FDirection: TArrowDirection;
    FMargin: integer;
    FColor: TColor32;

  private
    procedure SetMargin(Value: integer);
    procedure SetDirection(const Value: TArrowDirection);
    procedure SetColor(const Value: TColor32);

  protected
    function GetCenterOffsetX: integer; override;
    procedure PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;

  published
    property BorderStyle;
    property FocusRect;
    property Orientation;
    property Width default DefaultWidth;
    property Height default DefaultHeight;
    property Margin: integer read FMargin write SetMargin default DefaultMargin;
    property Color: TColor32 read FColor write SetColor default clDefault32;
    property Direction: TArrowDirection read FDirection write SetDirection default TArrowDirection.UpLeft;
  end;


//------------------------------------------------------------------------------
// TTrackBarButtonStyleRangeThumb
//------------------------------------------------------------------------------
// A range thumb button - Typically used with TRangeBar32
//
//               +
//               |\
//   +-----------| \----------+
//   |           | |          |
//   +-----------| |----------+
//               +-+
//
//------------------------------------------------------------------------------
type
  TRangeThumb = (Lower, Upper);

  TTrackBarButtonStyleRangeThumb = class(TTrackBarButtonStylePointer)
  private const
    DefaultWidth = 5;
    DefaultHeight = 15;

  private
    FRangeThumb: TRangeThumb;

  private
    procedure SetRangeThumb(const Value: TRangeThumb);

  protected
    function GetCenterOffsetX: integer; override;
    procedure PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData); override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;

  published
    property Width default DefaultWidth;
    property Height default DefaultHeight;
    property RangeThumb: TRangeThumb read FRangeThumb write SetRangeThumb default TRangeThumb.Lower;
  end;


//------------------------------------------------------------------------------
//
//      Stepper styles
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// TCustomTrackBarStepperStyleSimple
//------------------------------------------------------------------------------
// Base class for simple rectangular stepper buttons with optional border
//------------------------------------------------------------------------------
type
  TCustomTrackBarStepperStyleSimple = class(TTrackBarStepperStyle)
  private const
    DefaultWidth = 17;
    DefaultHeight = 17;

  private
    FBorderStyle: TTrackBarBorderStyle;
    FWidth: integer;
    FHeight: integer;
    FColor: TColor32;

  protected
    function GetActualStepperSize: TSize; override;
    function GetHeight: integer; override;
    function GetWidth: integer; override;
    procedure SetHeight(const Value: integer); virtual;
    procedure SetWidth(const Value: integer); virtual;
    procedure SetBorderStyle(const Value: TTrackBarBorderStyle); virtual;
    procedure SetColor(const Value: TColor32); virtual;

  protected
    procedure PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData); override;
    procedure PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData); override;

    function GetBorderColors(ABorderStyle: TTrackBarBorderStyle; var ColorBottomRight, ColorTopLeft: TColor32; AState: TTrackBarItemStates = []): boolean;
    procedure PaintBorder(Buffer: TBitmap32; const ARect: TRect; ColorBottomRight, ColorTopLeft: TColor32);

  protected // To be published
    property BorderStyle: TTrackBarBorderStyle read FBorderStyle write SetBorderStyle default TTrackBarBorderStyle.Flat;
    property Color: TColor32 read FColor write SetColor default clDefault32;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;

  published
    property Width: integer read GetWidth write SetWidth default DefaultWidth;
    property Height: integer read GetHeight write SetHeight default DefaultHeight;
  end;


//------------------------------------------------------------------------------
// TTrackBarStepperStyleSimple
//------------------------------------------------------------------------------
// Rectangular stepper buttons with configurable symbol (- / +, arrows, chevrons)
//
//   +---+                      +---+
//   | - |  +----------------+  | + |
//   +---+                      +---+
//
//------------------------------------------------------------------------------
type
  TTrackBarStepperStyleSimple = class(TCustomTrackBarStepperStyleSimple)
  private const
    DefaultGlyphMargin = 4;

  private
    FSymbol: TTrackBarStepperSymbol;
    FGlyphColor: TColor32;
    FGlyphMargin: integer;

    procedure SetSymbol(const Value: TTrackBarStepperSymbol);
    procedure SetGlyphColor(const Value: TColor32);
    procedure SetGlyphMargin(Value: integer);

  protected
    function GetSymbolKind: TTrackBarStepperSymbolKind; override;
    procedure PaintGlyph(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData); override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;

  published
    property BorderStyle;
    property Color;
    property Orientation;
    property Symbol: TTrackBarStepperSymbol read FSymbol write SetSymbol default TTrackBarStepperSymbol.PlusMinus;
    property GlyphColor: TColor32 read FGlyphColor write SetGlyphColor default clDefault32;
    property GlyphMargin: integer read FGlyphMargin write SetGlyphMargin default DefaultGlyphMargin;
  end;


//------------------------------------------------------------------------------
// TTrackBarStepperStyleRound
//------------------------------------------------------------------------------
// Circle-shaped stepper buttons with configurable symbol
//
//    /---\                      /---\
//   |  -  |  +--------------+  |  +  |
//    \---/                      \---/
//
//------------------------------------------------------------------------------
type
  TTrackBarStepperStyleRound = class(TTrackBarStepperStyle)
  private const
    DefaultSize = 18;
    DefaultBorderWidth: Single = 1.5;
    DefaultGlyphMargin = 5;

  private
    FSize: integer;
    FBorderWidth: Single;
    FSymbol: TTrackBarStepperSymbol;
    FColor: TColor32;
    FGlyphColor: TColor32;
    FGlyphMargin: integer;

    procedure SetSize(Value: integer);
    procedure SetBorderWidth(Value: Single);
    function IsBorderWidthStored: Boolean;
    procedure SetSymbol(const Value: TTrackBarStepperSymbol);
    procedure SetColor(const Value: TColor32);
    procedure SetGlyphColor(const Value: TColor32);
    procedure SetGlyphMargin(Value: integer);

  protected
    function GetStepperSize: TSize; override;
    function GetWidth: integer; override;
    function GetHeight: integer; override;
    function GetSymbolKind: TTrackBarStepperSymbolKind; override;
    function DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData): boolean; override;

  public
    constructor Create(ATrackbar: TCustomTrackBar32); override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;

  published
    property Orientation;
    property Size: integer read FSize write SetSize default DefaultSize;
    property BorderWidth: Single read FBorderWidth write SetBorderWidth stored IsBorderWidthStored nodefault;
    property Symbol: TTrackBarStepperSymbol read FSymbol write SetSymbol default TTrackBarStepperSymbol.PlusMinus;
    property Color: TColor32 read FColor write SetColor default clDefault32;
    property GlyphColor: TColor32 read FGlyphColor write SetGlyphColor default clDefault32;
    property GlyphMargin: integer read FGlyphMargin write SetGlyphMargin default DefaultGlyphMargin;
  end;


//------------------------------------------------------------------------------
// TTrackBarStepperStyleBitmap
//------------------------------------------------------------------------------
// Stepper buttons painted with per-role custom bitmaps
//------------------------------------------------------------------------------
type
  TTrackBarStepperStyleBitmap = class(TCustomTrackBarStepperStyleSimple)
  private
    FBitmapDecrement: TBitmap32;
    FBitmapIncrement: TBitmap32;
    FTransparent: boolean;
    FDrawMode: TButtonStyleBitmapDrawMode;
    FSymbolKind: TTrackBarStepperSymbolKind;
    FApplyingAutoSize: boolean;

    function GetBitmapDecrement: TBitmap32;
    procedure SetBitmapDecrement(const Value: TBitmap32);
    function IsBitmapDecrementStored: Boolean;
    function GetBitmapIncrement: TBitmap32;
    procedure SetBitmapIncrement(const Value: TBitmap32);
    function IsBitmapIncrementStored: Boolean;
    procedure BitmapChanged(Sender: TObject);
    procedure SetTransparent(const Value: boolean);
    procedure SetDrawMode(const Value: TButtonStyleBitmapDrawMode);
    procedure SetSymbolKind(const Value: TTrackBarStepperSymbolKind);

  protected
    function GetStepperSize: TSize; override;
    function GetActualStepperSize: TSize; override;
    function GetSymbolKind: TTrackBarStepperSymbolKind; override;
    procedure SetHeight(const Value: integer); override;
    procedure SetWidth(const Value: integer); override;

    procedure PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData); override;
    procedure PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData); override;

  public
    destructor Destroy; override;

    procedure Assign(Source: TPersistent); override;
    procedure ScaleForPPI(CurrentPPI, NewPPI: Integer); override;
    function ApplyAutoSize: boolean; override;

  published
    property BorderStyle;
    property Color;
    property BitmapDecrement: TBitmap32 read GetBitmapDecrement write SetBitmapDecrement stored IsBitmapDecrementStored;
    property BitmapIncrement: TBitmap32 read GetBitmapIncrement write SetBitmapIncrement stored IsBitmapIncrementStored;
    property DrawMode: TButtonStyleBitmapDrawMode read FDrawMode write SetDrawMode default TButtonStyleBitmapDrawMode.Center;
    property Transparent: boolean read FTransparent write SetTransparent default False;
    property SymbolKind: TTrackBarStepperSymbolKind read GetSymbolKind write SetSymbolKind default TTrackBarStepperSymbolKind.Semantic;
  end;


//------------------------------------------------------------------------------
//
//      Stepper repeat timing globals
//
//------------------------------------------------------------------------------
var
  // Initial delay (in ms) before a held stepper button starts auto-repeating
  StepperRepeatDelay: integer = 400;
  // Repeat interval (in ms) while a stepper button is held down
  StepperRepeatInterval: integer = 100;


//------------------------------------------------------------------------------
//
// TrackBarDefaultColors
//
//------------------------------------------------------------------------------
// Defines the default colors used to paint the control and its elements.
//------------------------------------------------------------------------------
type
  TTrackBarColorScheme = (
    System,             // Native system / VCL Styles colors
    FluentLight,        // Windows 11 Fluent Light palette
    FluentDark,         // Windows 11 Fluent Dark palette
    StudioDark,         // Color-neutral pro/imaging editor dark palette
    HighContrast,       // High-contrast accessibility palette (WCAG AAA)
    MacOSLight,         // Apple macOS Light HIG palette
    MacOSDark,          // Apple macOS Dark HIG palette
    Classic             // Classic 3D Win32 appearance
  );

var
  TrackBarDefaultColors: array[TTrackBarColorScheme] of TColorSchemeData = (

    //--------------------------------------------------------------------------
    // TTrackBarColorScheme.System - Native system / VCL Styles colors
    //--------------------------------------------------------------------------
    (Name: 'System';
     Options: [TColorSchemeOption.UseStyleService, TColorSchemeOption.MixWithBackground];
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
    ),

    //--------------------------------------------------------------------------
    // TTrackBarColorScheme.FluentLight - Windows 11 Fluent Light palette
    //--------------------------------------------------------------------------
    (Name: 'FluentLight';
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
    ),

    //--------------------------------------------------------------------------
    // TTrackBarColorScheme.FluentDark - Windows 11 Fluent Dark palette
    //--------------------------------------------------------------------------
    (Name: 'FluentDark';
     Options: [TColorSchemeOption.Dark];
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
    ),

    //--------------------------------------------------------------------------
    // TTrackBarColorScheme.StudioDark - Color-neutral pro/imaging dark palette
    //--------------------------------------------------------------------------
    (Name: 'StudioDark';
     Options: [TColorSchemeOption.Dark];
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
    ),

    //--------------------------------------------------------------------------
    // TTrackBarColorScheme.HighContrast - High-contrast accessibility palette
    //--------------------------------------------------------------------------
    (Name: 'HighContrast';
     Options: [TColorSchemeOption.Dark];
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
    ),

    //--------------------------------------------------------------------------
    // TTrackBarColorScheme.MacOSLight - Apple macOS Light HIG palette
    //--------------------------------------------------------------------------
    (Name: 'MacOSLight';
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
    ),

    //--------------------------------------------------------------------------
    // TTrackBarColorScheme.MacOSDark - Apple macOS Dark HIG palette
    //--------------------------------------------------------------------------
    (Name: 'MacOSDark';
     Options: [TColorSchemeOption.Dark];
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
    ),

    //--------------------------------------------------------------------------
    // TTrackBarColorScheme.Classic - Refined classic 3D Win32 appearance
    //--------------------------------------------------------------------------
    (Name: 'Classic';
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
    )
  );

  DefaultColorScheme: string = 'System';

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
{$ifdef FPC}
  LCLType,
  LCLIntf,
{$else}
  Windows,
  Themes,
{$endif}
  Generics.Defaults,
  Math,
  SysUtils,
  StrUtils,
  GR32_LowLevel,
  GR32_Resamplers,
  GR32_Polygons,
  GR32_VectorUtils,
  GR32_Blend;

const
  ScrollDelayStart = 400;
  ScrollDelayRepeat = 100;

//------------------------------------------------------------------------------
//
//      Desaturate
//
//------------------------------------------------------------------------------
// Creates a "disabled" color
//------------------------------------------------------------------------------
function Desaturate(Color: TColor32): TColor32; overload;
(* Rec. 709 *)
// Y = 0.21 * R + 0.72 * G + 0.07 * B
const
  LuminanceMultR = 54;
  LuminanceMultG = 184;
  LuminanceMultB = 18;
var
  Luminance: byte;
begin
  Luminance := ((TColor32Entry(Color).R * LuminanceMultR +
                 TColor32Entry(Color).G * LuminanceMultG +
                 TColor32Entry(Color).B * LuminanceMultB) shr 8);
  Result := (Color and $FF000000) or (Luminance shl 16) or (Luminance shl 8) or Luminance;
end;

function Desaturate(Color: TColor): TColor32; overload;
begin
  Result := Desaturate(Color32(Color));
end;

// Creates a low-contrast "disabled" color by desaturating and blending toward
// Background (Weight ~40% foreground, ~60% background). Unlike Desaturate
// alone, this visibly dims neutral grays as well as chromatic colors.
function DimDisabledColor(Color, Background: TColor32; Weight: Byte = 102): TColor32;
begin
  Result := CombineReg(Desaturate(Color), Background, Weight);
  Result := (Color and $FF000000) or (Result and $00FFFFFF);
end;


//------------------------------------------------------------------------------
//
//      Ticks utilities
//
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
// MakeRuler - Nonrecursive ruler function
//------------------------------------------------------------------------------
// Based on:
// - Algorithms in C, Second edition, 1990, pp 51-58
//   Addison-Wesley
//   Robert Sedgewick, Princeton University
//------------------------------------------------------------------------------
// Count        Number of level values to generate.
//
// Levels       Number of different tick levels to produce.
//
// Ticks        The destination array.
//
// Offset       Offset of the first element in the array.
//
// Direction    The direction the level values are stored in the array;
//              Positive: +1, Negative: -1.
//              If direction is +1 then the ticks are stored from
//                Ticks[Offset] to Ticks[Offset+Count]
//              If direction is -1 then the ticks are stored from
//                Ticks[Offset] to Ticks[Offset-Count]
//------------------------------------------------------------------------------
procedure MakeRuler(Count, Levels: integer; var Ticks: TTrackBarTicks; Offset: integer = 0; Direction: integer = 1);
var
  Level: integer;
  i, j: integer;
begin
  Ticks[Offset].Level := 0; // Note that 0=major, 1+=minor

  j := 1;
  for Level := Levels-1 downto 0 do
  begin
    i := 0;
    while ((i + j) < Count) do
    begin
      Ticks[Offset + (i + j) * Direction].Level := Level;
      Inc(i, j * 2);
    end;

    Inc(j, j);
  end;
end;

//------------------------------------------------------------------------------
// TNiceScale
//------------------------------------------------------------------------------
// Based on:
//  - Nice Numbers for Graph Labels
//    Graphics Gems, Volume 1, August 1990, pp 61-63
//    Cambridge, MA: Academic Press.
//    Paul S. Heckbert
//------------------------------------------------------------------------------
type
  TNiceScale = record
  private
    FNiceMin: Single;
    FNiceMax: Single;
    FRange: Single;
    FTickSpacing: Single;

    function GetDecimals: integer;
  public
    class function New(AMinValue, AMaxValue: Single; AMaxTicks: integer = 10): TNiceScale; static;

    class function Nice(Value: Single; Round: boolean): Single; static;

    property NiceMin: Single read FNiceMin;
    property NiceMax: Single read FNiceMax;
    property Range: Single read FRange;
    property TickSpacing: Single read FTickSpacing;
    property Decimals: integer read GetDecimals;
  end;

class function TNiceScale.New(AMinValue, AMaxValue: Single; AMaxTicks: integer): TNiceScale;
begin
  // Guard against degenerate ranges (Min >= Max) or too few ticks to avoid
  // Log10(0) / EInvalidOp and divide-by-zero exceptions.
  if (AMaxValue <= AMinValue) then
  begin
    Result.FRange := 0;
    Result.FTickSpacing := 1;
    Result.FNiceMin := AMinValue;
    Result.FNiceMax := AMaxValue;
    exit;
  end;

  if (AMaxTicks < 2) then
    AMaxTicks := 2;

  Result.FRange := Nice(AMaxValue - AMinValue, False);
  Result.FTickSpacing := Nice(Result.FRange / (AMaxTicks - 1), True);
  // Note: Don't replace the divisions below with a multiplicative inverse; It causes
  // rounding errors that get significant because we use Floor/Ceil.
  Result.FNiceMin := Floor(AMinValue / Result.FTickSpacing) * Result.FTickSpacing;
  Result.FNiceMax := Ceil(AMaxValue / Result.FTickSpacing) * Result.FTickSpacing;
end;

class function TNiceScale.Nice(Value: Single; Round: boolean): Single;
var
  Exponent: Single;     // Exponent of Value
  Fraction: Single;     // Fractional part of Value
  NiceFraction: Single; // Nice, rounded fraction
begin
  // Log10 is undefined for non-positive values
  if (Value <= 0) then
    Exit(1);

  Exponent := Floor(Log10(Value));
  Fraction := Value / Power(10, Exponent);

  if (Round) then
  begin
    if (Fraction < 1.5) then
      NiceFraction := 1
    else
    if (Fraction < 3) then
      NiceFraction := 2
    else
    if (Fraction < 7) then
      NiceFraction := 5
    else
      NiceFraction := 10;
  end else
  begin
    if (Fraction <= 1) then
      NiceFraction := 1
    else
    if (Fraction <= 2) then
      NiceFraction := 2
    else
    if (Fraction <= 5) then
      NiceFraction := 5
    else
      NiceFraction := 10;
  end;

  Result := NiceFraction * Power(10, Exponent);
end;

function TNiceScale.GetDecimals: integer;
var
  LogTickSpacing: Single;
begin
  if (FTickSpacing <= 0) then
    Exit(0);

  LogTickSpacing := Log10(FTickSpacing);
  if (LogTickSpacing >= 0) then
    Result := 0
  else
    Result := Abs(Floor(LogTickSpacing));
end;


//------------------------------------------------------------------------------
//
//      NO_GENERIC_METACLASS_LISTS
//
//------------------------------------------------------------------------------
{$if defined(NO_GENERIC_METACLASS_LISTS)}
function TTrackBarButtonStyleList.Find(const AClassName: string): TTrackBarButtonStyleClass;
begin
  Result := TTrackBarButtonStyleClass(inherited Find(AClassName));
end;

function TTrackBarButtonStyleList.GetItem(Index: NativeInt): TTrackBarButtonStyleClass;
begin
  Result := TTrackBarButtonStyleClass(inherited Items[Index]);
end;

function TTrackBarTrackStyleList.Find(const AClassName: string): TTrackBarTrackStyleClass;
begin
  Result := TTrackBarTrackStyleClass(inherited Find(AClassName));
end;

function TTrackBarTrackStyleList.GetItem(Index: NativeInt): TTrackBarTrackStyleClass;
begin
  Result := TTrackBarTrackStyleClass(inherited Items[Index]);
end;

function TTrackBarTicksStyleList.Find(const AClassName: string): TTrackBarTicksStyleClass;
begin
  Result := TTrackBarTicksStyleClass(inherited Find(AClassName));
end;

function TTrackBarTicksStyleList.GetItem(Index: NativeInt): TTrackBarTicksStyleClass;
begin
  Result := TTrackBarTicksStyleClass(inherited Items[Index]);
end;
{$ifend}


//------------------------------------------------------------------------------
//
//      TCustomTrackBar32
//
//------------------------------------------------------------------------------
constructor TCustomTrackBar32.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

{$ifdef FPC}
  FPadding := TPadding.Create(Self);
{$endif}

  ControlStyle := ControlStyle - [csAcceptsControls, csSetCaption] + [csCaptureMouse, csClickEvents, csOpaque];
  inherited Options := [pboAutoFocus];

  Width := 200;
  Height := 30;

  FHotButton := -1;

  FElements := TElementsList.Create;

  FColorScheme := ColorSchemeManager.FindColorScheme(DefaultColorScheme);
  FCaptions := GetCaptionsClass.Create(Self);
  FToolTip := TTrackBarToolTip.Create(Self);
  SetTrackStyle(nil); // Use default
  SetTicksStyle(nil); // Use default
  SetLabels(nil); // Use labels type specified by ticks class

  FSmallChange := 1;
  FLargeChange := 10;
  FPositionMin := 0;
  FPositionMax := 100;

  FValueMin := 0;
  FValueMax := 100;

  SetLength(FValues, GetButtonCount);

  TabStop := True;
end;

destructor TCustomTrackBar32.Destroy;
begin
  HideToolTip;
{$ifdef FPC}
  FPadding.Free;
{$endif}
  FScrollTimer.Free;
  FCaptions.Free;
  FToolTip.Free;
  FTrack.Free;
  FTicks.Free;
  FLabels.Free;
  FElements.Free;
  inherited;
end;

class destructor TCustomTrackBar32.Destroy;
begin
  FToolTipWindow.Free;

end;

procedure TCustomTrackBar32.Loaded;
begin
  inherited;

{$if defined(DEBUG_TRACKBAR32)}
  Color := clRed;
{$ifend}

  // Validation was inhibited during load. Apply it now instead.
  FSmallChange := Max(1, FSmallChange);
  FLargeChange := Max(FSmallChange, FLargeChange);
  FPositionMax := Max(FPositionMin, FPositionMax);
  FValueMax := Max(FValueMin, FValueMax);
  SanitizePositions;

  if (Visible) then
    AdjustBounds;
end;

class procedure TCustomTrackBar32.DesaturateBlend(F: TColor32; var B: TColor32; M: Cardinal);
begin
  F := Desaturate(F);
  BlendMemEx(F, B, M);
end;

procedure TCustomTrackBar32.AddElement(Element: TTrackBarElement);
begin
  FElements.Add(Element);
end;

procedure TCustomTrackBar32.RemoveElement(Element: TTrackBarElement);
begin
  if (FElements <> nil) then
    FElements.Remove(Element);
end;

function TCustomTrackBar32.GetItemColor(Item: TColorSchemeElement; State: TTrackBarItemStates; Default: TColor32): TColor32;

  function ResolveColor(AColor: TColor): TColor32;
  begin
{$ifndef FPC}
    if (TColorSchemeOption.UseStyleService in FColorScheme.Options) and (StyleServices.Enabled) then
      Result := Color32(StyleServices.GetSystemColor(AColor))
    else
{$endif}
      Result := Color32(AColor);
  end;

  function GetBackgroundColor: TColor32;
  begin
    if (Self.Color <> clDefault) then
      Result := ResolveColor(Self.Color)
    else
      Result := ResolveColor(FColorScheme.Colors[TColorSchemeElement.Default].Default);
  end;

  function GetSchemeColor(const AColorItem: TColorSchemeColors; AState: TTrackBarItemStates = []): TColor32;
  begin
    if (TTrackBarItemState.Disabled in AState) then
    begin
      if (AColorItem.Disabled <> clNone) and (AColorItem.Disabled <> clDefault) then
        Result := ResolveColor(AColorItem.Disabled)
      else
        Result := DimDisabledColor(ResolveColor(AColorItem.Default), GetBackgroundColor);
    end else
    if (TTrackBarItemState.Pressed in AState) and (AColorItem.Pressed <> clNone) and (AColorItem.Pressed <> clDefault) then
      Result := ResolveColor(AColorItem.Pressed)
    else
    if (TTrackBarItemState.Hot in AState) and (AColorItem.Hot <> clNone) and (AColorItem.Hot <> clDefault) then
      Result := ResolveColor(AColorItem.Hot)
    else
    if (TTrackBarItemState.Focused in AState) and (AColorItem.Focused <> clNone) and (AColorItem.Focused <> clDefault) then
      Result := ResolveColor(AColorItem.Focused)
    else
    if (TTrackBarItemState.Active in AState) and (AColorItem.Active <> clNone) and (AColorItem.Active <> clDefault) then
      Result := ResolveColor(AColorItem.Active)
    else
      Result := ResolveColor(AColorItem.Default);
  end;

var
  ColorItem: TColorSchemeColors;
  BgColor: TColor32;
  FaceColor: TColor32;
  AccentColor: TColor32;
begin
  if (FColorScheme = nil) then
    Exit(0); // Called during construction, before we need any real colors

  if (Default <> clDefault32) then
  begin
    // Default is user-supplied custom color; apply subtle state feedback
    if (TTrackBarItemState.Disabled in State) then
      Result := DimDisabledColor(Default, GetBackgroundColor)
    else
    if (Item in [TColorSchemeElement.Button, TColorSchemeElement.ButtonAccent, TColorSchemeElement.ButtonGrip]) then
    begin
      if (TTrackBarItemState.Pressed in State) then
        Result := (Default and $FF000000) or (CombineReg(clBlack32, Default, 56) and $00FFFFFF)
      else
      if (TTrackBarItemState.Hot in State) then
        Result := (Default and $FF000000) or (CombineReg(clWhite32, Default, 48) and $00FFFFFF)
      else
        Result := Default;
    end else
      Result := Default;

    exit;
  end;

  ColorItem := FColorScheme.Colors[Item];

  case Item of
    TColorSchemeElement.Default:
      Result := GetBackgroundColor;

    TColorSchemeElement.Track:
      begin
        Result := GetSchemeColor(ColorItem, State);
        // In System scheme, soften clBtnShadow toward the background for a refined neutral rail
        if (TColorSchemeOption.MixWithBackground in FColorScheme.Options) and (not (TTrackBarItemState.Disabled in State)) then
          Result := CombineReg(Result, GetBackgroundColor, 140);
      end;

    TColorSchemeElement.Button:
      begin
        if (TTrackBarItemState.Disabled in State) then
        begin
          if (ColorItem.Disabled <> clNone) and (ColorItem.Disabled <> clDefault) then
            Result := ResolveColor(ColorItem.Disabled)
          else
          begin
            BgColor := GetBackgroundColor;
            Result := DimDisabledColor(ResolveColor(ColorItem.Default), BgColor, 150);
          end;
          exit;
        end;

        // If the scheme specifies explicit Hot/Pressed colors, use them directly
        if (TTrackBarItemState.Pressed in State) and (ColorItem.Pressed <> clNone) and (ColorItem.Pressed <> clDefault) then
          Exit(ResolveColor(ColorItem.Pressed));
        if (TTrackBarItemState.Hot in State) and (ColorItem.Hot <> clNone) and (ColorItem.Hot <> clDefault) then
          Exit(ResolveColor(ColorItem.Hot));

        FaceColor := GetSchemeColor(ColorItem, State);

        if ([TTrackBarItemState.Pressed, TTrackBarItemState.Hot] * State = []) then
          Exit(FaceColor);

        // Smoothly interpolate toward the scheme's accent color for Hot / Pressed
        AccentColor := GetSchemeColor(FColorScheme.Colors[TColorSchemeElement.ButtonAccent], State);
        if (TTrackBarItemState.Pressed in State) then
          Result := CombineReg(AccentColor, FaceColor, 76)
        else
          Result := CombineReg(AccentColor, FaceColor, 38);
      end;

    TColorSchemeElement.ButtonGrip:
      begin
        if (not Enabled) then
          Include(State, TTrackBarItemState.Disabled);
        Result := GetSchemeColor(ColorItem, State);
      end;

    TColorSchemeElement.ButtonHighlight,
    TColorSchemeElement.ButtonShadow:
      begin
        Result := GetSchemeColor(ColorItem, State);
{$ifndef FPC}
        // Some VCL Styles (including modern flat IDE themes) map clBtnHighlight
        // and clBtnShadow to the same neutral gray, collapsing 3D bevels into
        // flat borders. Synthesize monochrome highlight/shadow from the button
        // face color in that case.
        if (TColorSchemeOption.UseStyleService in FColorScheme.Options) and (StyleServices.Enabled) and
          (StyleServices.GetSystemColor(clBtnHighlight) = StyleServices.GetSystemColor(clBtnShadow)) then
        begin
          FaceColor := ResolveColor(FColorScheme.Colors[TColorSchemeElement.Button].Default);
          if (Item = TColorSchemeElement.ButtonHighlight) xor (TTrackBarItemState.Pressed in State) then
            Result := (FaceColor and $FF000000) or (CombineReg(clWhite32, FaceColor, 180) and $00FFFFFF)
          else
          if ([TTrackBarItemState.Focused, TTrackBarItemState.Active, TTrackBarItemState.Hot] * State <> []) then
            Result := (FaceColor and $FF000000) or (CombineReg(clBlack32, FaceColor, 128) and $00FFFFFF)
          else
            Result := (FaceColor and $FF000000) or (CombineReg(clBlack32, FaceColor, 88) and $00FFFFFF);

          if (TTrackBarItemState.Disabled in State) then
            Result := DimDisabledColor(Result, GetBackgroundColor);
        end;
{$endif}
      end;

    TColorSchemeElement.Text,
    TColorSchemeElement.TrackFill,
    TColorSchemeElement.TrackFlat,
    TColorSchemeElement.TrackHighlight,
    TColorSchemeElement.TrackShadow,
    TColorSchemeElement.TrackThemeHighlight,
    TColorSchemeElement.TrackThemeShadow,
    TColorSchemeElement.TickMajor,
    TColorSchemeElement.TickMinor,
    TColorSchemeElement.ButtonFlat,
    TColorSchemeElement.ButtonThemeHighlight,
    TColorSchemeElement.ButtonThemeShadow,
    TColorSchemeElement.ButtonAccent,
    TColorSchemeElement.ButtonGripHighlight,
    TColorSchemeElement.ButtonFocusRect:
      Result := GetSchemeColor(ColorItem, State);

  else
    Result := clRed32; // Error!
  end;
end;

function TCustomTrackBar32.GetItemColor(Item: TColorSchemeElement; Default: TColor32): TColor32;
var
  State: TTrackBarItemStates;
begin
  State := [];

  if (not Enabled) then
    Include(State, TTrackBarItemState.Disabled);

  if (Focused) then
    Include(State, TTrackBarItemState.Focused);

  if (MouseInControl) then
    Include(State, TTrackBarItemState.Hot);

  if (FTracking) then
    Include(State, TTrackBarItemState.Pressed);

  Result := GetItemColor(Item, State, Default);
end;

procedure TCustomTrackBar32.CMCancelMode(var Message: TCMCancelMode);
begin
  inherited;

  if (Message.Sender = Self) then
    exit;

  CancelTracking;
end;

procedure TCustomTrackBar32.CMColorChanged(var Message: TMessage);
begin
  inherited;
  InvalidateTicksPaintData;
  InvalidateFont;
  Invalidate;
end;

procedure TCustomTrackBar32.CMEnabledChanged(var Msg: TMessage);
begin
  inherited;
  InvalidateTicksPaintData;
  InvalidateFont;
  Invalidate;
end;

procedure TCustomTrackBar32.CMFontChanged(var Message: TMessage);
begin
  inherited;

  InvalidateFont;
end;

procedure TCustomTrackBar32.CMWantSpecialKey(var Msg: TWMKey);
begin
  case Msg.CharCode of
    VK_HOME, VK_END,
    VK_PRIOR, VK_NEXT:
      Msg.Result := 1;

    VK_LEFT, VK_RIGHT:
      if (Orientation = TTrackBarOrientation.Horizontal) then
        Msg.Result := 1;

    VK_UP, VK_DOWN:
      if (Orientation = TTrackBarOrientation.Vertical) then
        Msg.Result := 1;
  end;

  if (Msg.Result <> 1) then
    inherited;
end;

{$if (not defined(FPC))}
procedure TCustomTrackBar32.WMCancelMode(var Message: TWMCancelMode);
begin
  inherited;

  // Sent by Windows when modal dialogs, menus, or task switching cancel capture
  CancelTracking;
end;

procedure TCustomTrackBar32.WMCaptureChanged(var Message: TMessage);
begin
  inherited;

  // Sent by Windows whenever mouse capture is lost (e.g. Alt+Tab while dragging)
  if (FTracking) and (HWND(Message.LParam) <> Handle) then
    CancelTracking;
end;

procedure TCustomTrackBar32.WMKillFocus(var Message: TWMKillFocus);
begin
  inherited;

  // Also cancel tracking/tooltip when focus leaves the control
  CancelTracking;
end;
{$ifend}

procedure TCustomTrackBar32.DoPositionChanged;
begin
  if (Assigned(FOnChange)) then
    FOnChange(Self);
end;

procedure TCustomTrackBar32.DoPositionChanging;
begin
  if (Assigned(FOnChanging)) then
    FOnChanging(Self);
end;

procedure TCustomTrackBar32.DoEnter;
begin
  inherited;

  // Got focus
  Invalidate;
end;

procedure TCustomTrackBar32.DoExit;
begin
  inherited;

  // Lost focus
  Invalidate;
end;

function TCustomTrackBar32.DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean;
var
  Steps: integer;
  LastPosition: integer;
  Delta: integer;
begin
  Result := inherited DoMouseWheel(Shift, WheelDelta, MousePos);

  if (FActiveButton = -1) then
    exit;

  if (not Buttons[FActiveButton].Enabled) then
    exit;

  if (ssShift in Shift) then
    Delta := LargeChange
  else
    Delta := SmallChange;
  Delta := Delta * Sign(WheelDelta);

  // Horizontal: scroll-up -> Move thumb left to right
  // Vertical: scroll-up -> Move thumb bottom to top

  if (Orientation = TTrackBarOrientation.Vertical) xor (Reverse) then
    Delta := -Delta;

  // WheelDelta is normall expressed as 120 per step, but can be lower
  // on high-precision devices.
  Steps := Max(1, Abs(WheelDelta) div 120);

  // TODO : Iterating fires the OnChanging/OnChange event once per iteration.
  // I think this is by design, but I can't remember anymore...
  // Positions[FActiveButton] := Positions[FActiveButton] + Delta * Steps

  while (Steps > 0) do
  begin
    LastPosition := Positions[FActiveButton];
    Positions[FActiveButton] := LastPosition + Delta;

    if (Positions[FActiveButton] = LastPosition) then
      break;

    Dec(Steps);
  end;

  Result := True;
end;

procedure TCustomTrackBar32.InvalidateFont;
begin
  FFontIsValid := False;
  InvalidatePaintInfo(TTrackBarPaintInfoState.ElementSize);
  Realign;
end;

procedure TCustomTrackBar32.UpdateFont(Force: boolean);
var
  TextState: TTrackBarItemStates;
  CustomColor: TColor32;
  ResolvedColor: TColor32;
begin
  // Update backend font with control font and scheme/disabled text color
  if (not FFontIsValid) or (Force) then
  begin
    Buffer.Font.Assign(Font);

    TextState := [];
    if (not Enabled) then
      Include(TextState, TTrackBarItemState.Disabled);

    if (Font.Color = clWindowText) or (Font.Color = clDefault) then
      CustomColor := clDefault32
    else
      CustomColor := Color32(Font.Color);

    ResolvedColor := GetItemColor(TColorSchemeElement.Text, TextState, CustomColor);
    Buffer.Font.Color := WinColor(ResolvedColor);

    FFontIsValid := True;
  end;
end;

procedure TCustomTrackBar32.CreateBuffer;
begin
  inherited;
  // Buffer has been recreated; Ensure it has the correct font associated
  UpdateFont(True);
end;

procedure TCustomTrackBar32.DoPaintBuffer;
begin
  FPaintInfo.State := [];

  if (Enabled) then
  begin
    if (Focused) then
      Include(FPaintInfo.State, TTrackBarItemState.Focused);
    if (MouseInControl) then
      Include(FPaintInfo.State, TTrackBarItemState.Hot);
    if (FTracking) then
      Include(FPaintInfo.State, TTrackBarItemState.Pressed);
  end else
    Include(FPaintInfo.State, TTrackBarItemState.Disabled);

  Buffer.Clear(GetItemColor(TColorSchemeElement.Default));

  PaintTrack;
  PaintTicksAndLabels;
  PaintCaptions;
  PaintButtons;
  PaintSteppers;

  // Validate the buffer
  inherited;
end;

procedure TCustomTrackBar32.PaintButton(Index: integer; const APaintData: TTrackBarButtonPaintData);
var
  PaintData: TTrackBarButtonPaintData;
begin
  PaintData := APaintData;

  PaintData.Index := Index;
  PaintData.State := [];

  if (Enabled) then
  begin
    if (FActiveButton = Index) then
      Include(PaintData.State, TTrackBarItemState.Active);

    if (Focused) then
      Include(PaintData.State, TTrackBarItemState.Focused);

    if (FHotButton = Index) then
      Include(PaintData.State, TTrackBarItemState.Hot);

    if (FTracking) and (FHitTest.Element = TTrackBarHitTestElement.Button) and (FHitTest.Button.Index = Index) then
      Include(PaintData.State, TTrackBarItemState.Pressed);
  end else
    Include(PaintData.State, TTrackBarItemState.Disabled);

  Buttons[Index].Paint(Buffer, PaintData);
end;

procedure TCustomTrackBar32.PaintButtons;
var
  i: integer;
  PaintData: TTrackBarButtonPaintData;
begin
  UpdatePaintInfo(TTrackBarPaintInfoState.ButtonRects);

  for i := 0 to High(FPaintInfo.ButtonRects) do
  begin
    PaintData.BoundsRect := FPaintInfo.ButtonRects[i];
    PaintButton(i, PaintData);
  end;
end;

procedure TCustomTrackBar32.PaintTrack;
var
  PaintData: TTrackBarTrackPaintData;
begin
  UpdatePaintInfo(TTrackBarPaintInfoState.Track);

  Track.Paint(Buffer, FPaintInfo, PaintData);
end;

procedure TCustomTrackBar32.PaintTicksAndLabels;
begin
  // Short-circuit if both ticks and labels are hidden
  if ((not Ticks.Visible) or (Ticks.Position = [])) and ((not Labels.Visible) or (Labels.Position = [])) then
    exit;

  UpdatePaintInfo(TTrackBarPaintInfoState.Ticks);
  UpdatePaintInfo(TTrackBarPaintInfoState.Labels);

  // Cache tick/label paint data across frames so thumb dragging (which only
  // invalidates ButtonRects) does not recompute NiceScale, Format, and TextExtent.
  if (not FTicksPaintData.Valid) then
  begin
    // Ticks and labels share the paintdata stucture.
    // Labels.GetPaintData rely on the data from Ticks.GetPaintData.
    FTicksPaintData := Default(TTrackBarTicksPaintData);

    Ticks.GetPaintData(FPaintInfo, FTicksPaintData);
    Labels.GetPaintData(FPaintInfo, FTicksPaintData);

    FTicksPaintData.Valid := True;
  end;

  Ticks.Paint(Buffer, FPaintInfo, FTicksPaintData);
  Labels.Paint(Buffer, FPaintInfo, FTicksPaintData);
end;

procedure TCustomTrackBar32.PaintCaptions;
begin
  UpdatePaintInfo(TTrackBarPaintInfoState.Captions);

  FCaptions.Paint(Buffer, FPaintInfo);
(* TODO
*)
end;

procedure TCustomTrackBar32.PaintSteppers;
begin
end;

procedure TCustomTrackBar32.GetStepperInsets(var NearInset, FarInset: integer);
begin
  NearInset := 0;
  FarInset := 0;
end;

procedure TCustomTrackBar32.UpdateSteppersMetrics(var APaintInfo: TTrackBarPaintInfo);
begin
  APaintInfo.StepperRects[TTrackBarStepperRole.Decrement] := Default(TRect);
  APaintInfo.StepperRects[TTrackBarStepperRole.Increment] := Default(TRect);
  Include(APaintInfo.Valid, TTrackBarPaintInfoState.Steppers);
end;

function TCustomTrackBar32.HitTestStepper(const APoint: TPoint; var ARole: TTrackBarStepperRole; var AEnabled: boolean): boolean;
begin
  Result := False;
  AEnabled := False;
end;

function TCustomTrackBar32.GetStepperCursor(ARole: TTrackBarStepperRole): TCursor;
begin
  Result := Cursor;
end;

procedure TCustomTrackBar32.StepperMouseDown(ARole: TTrackBarStepperRole; Shift: TShiftState);
begin
end;

function TCustomTrackBar32.StepperMouseMove(Shift: TShiftState; X, Y: Integer): boolean;
begin
  Result := False;
end;

function TCustomTrackBar32.StepperMouseUp(Shift: TShiftState; X, Y: Integer): boolean;
begin
  Result := False;
end;

procedure TCustomTrackBar32.StepperMouseLeave;
begin
end;

procedure TCustomTrackBar32.StepperCancelTracking;
begin
end;

function TCustomTrackBar32.GetPosition(Index: integer): integer;
begin
  Result := FValues[Index].Position;
end;

function TCustomTrackBar32.GetValue(Index: integer): Double;
begin
  Result := PositionToValue(Index, FValues[Index].Position);
end;

procedure TCustomTrackBar32.BeginTracking;
begin
  FTracking := True;
  InvalidateButton(FActiveButton);
end;

procedure TCustomTrackBar32.EndTracking;
begin
  if (not FTracking) then
    exit;

  FTracking := False;
  InvalidateButton(FActiveButton);

  if (FPositionChanged) then
  begin
    // Fire pending OnChanged event
    DoPositionChanged;
    FPositionChanged := False;
  end;
end;

procedure TCustomTrackBar32.CancelTracking;
begin
  // Reset hit-test state, release mouse capture, stop auto-scroll timer, hide tooltip, and end tracking
  FHitTest := Default(TTrackBarHitTest);
  if (MouseCapture) then
    MouseCapture := False;
  StepperCancelTracking;
  StopScroll;
  HideToolTip;
  EndTracking;
end;

procedure TCustomTrackBar32.CalculateButtonRect(Index: integer; var ARect: TRect);
var
  ButtonSize: TSize;
  TrackRect: TRect;
  Offset: integer;
begin
  UpdatePaintInfo(TTrackBarPaintInfoState.ButtonTracks);

  ButtonSize := Buttons[Index].ActualButtonSize;
  TrackRect := FPaintInfo.ButtonTrackRects[Index];

  ARect := GR32.MakeRect(0, 0, ButtonSize.cx, ButtonSize.cy);

  Offset := PositionToClient(Index, FValues[Index].Position);

  // Shift to position and center around track
  if (FOrientation = TTrackBarOrientation.Horizontal) then
    GR32.OffsetRect(ARect, Offset, (TrackRect.Top + TrackRect.Bottom - ButtonSize.cy) div 2)
  else
    GR32.OffsetRect(ARect, (TrackRect.Left + TrackRect.Right - ButtonSize.cx) div 2, Offset);

  // Offset for button center
  Offset := Buttons[Index].CenterOffsetY;

  if (Offset <> 0) then
  begin
    if (FOrientation = TTrackBarOrientation.Horizontal) then
      GR32.OffsetRect(ARect, 0, Buttons[Index].CenterOffsetY)
    else
      GR32.OffsetRect(ARect, Buttons[Index].CenterOffsetY, 0);
  end;
end;

function TCustomTrackBar32.GetButtonSpace: integer;
begin
  Result := 0;
end;

function TCustomTrackBar32.GetFirstButton: TTrackBarButtonStyle;
begin
  if (Reverse) then
    Result := Buttons[ButtonCount-1]
  else
    Result := Buttons[0];
end;

function TCustomTrackBar32.GetLastButton: TTrackBarButtonStyle;
begin
  if (Reverse) then
    Result := Buttons[0]
  else
    Result := Buttons[ButtonCount-1];
end;

procedure TCustomTrackBar32.UpdateElementSizeMetrics(var APaintInfo: TTrackBarPaintInfo);
begin
  APaintInfo.ElementSize := GetElementSize;

  Include(APaintInfo.Valid, TTrackBarPaintInfoState.ElementSize);
end;

procedure TCustomTrackBar32.UpdateClientRectMetrics(var APaintInfo: TTrackBarPaintInfo);
begin
  // Note: It is assumed that control has already been sized, if
  // AutoSize=True (i.e. TCustomTrackBar32.ClientRect is valid).

  APaintInfo.ClientRect := ClientRect;

  // Apply padding
  Inc(APaintInfo.ClientRect.Left, Padding.Left);
  Dec(APaintInfo.ClientRect.Right, Padding.Right);
  Inc(APaintInfo.ClientRect.Top, Padding.Top);
  Dec(APaintInfo.ClientRect.Bottom, Padding.Bottom);

  Include(APaintInfo.Valid, TTrackBarPaintInfoState.ClientRect);
end;

procedure TCustomTrackBar32.UpdateButtonRectMetrics(var APaintInfo: TTrackBarPaintInfo);
var
  i: integer;
begin
  SetLength(APaintInfo.ButtonRects, ButtonCount);

  for i := 0 to High(APaintInfo.ButtonRects) do
    CalculateButtonRect(i, APaintInfo.ButtonRects[i]);

  Include(APaintInfo.Valid, TTrackBarPaintInfoState.ButtonRects);
end;

procedure TCustomTrackBar32.UpdateButtonTrackRectsMetrics(var APaintInfo: TTrackBarPaintInfo);
var
  i: integer;
begin
  SetLength(APaintInfo.ButtonTrackRects, ButtonCount);

  for i := 0 to High(APaintInfo.ButtonTrackRects) do
    GetTrackRectForButton(i, APaintInfo, APaintInfo.ButtonTrackRects[i]);

  Include(APaintInfo.Valid, TTrackBarPaintInfoState.ButtonTracks);
end;

procedure TCustomTrackBar32.InvalidateTicksPaintData;
begin
  FTicksPaintData.Valid := False;
end;

procedure TCustomTrackBar32.InvalidatePaintInfo;
begin
  FPaintInfo.Valid := [];
  InvalidateTicksPaintData;
end;

procedure TCustomTrackBar32.InvalidatePaintInfo(PaintInfoState: TTrackBarPaintInfoState);
var
  Element: TTrackBarElement;
begin
  if (PaintInfoState in [TTrackBarPaintInfoState.ElementSize, TTrackBarPaintInfoState.ClientRect,
    TTrackBarPaintInfoState.Track, TTrackBarPaintInfoState.Ticks, TTrackBarPaintInfoState.Labels]) then
    InvalidateTicksPaintData;

  if (not (PaintInfoState in FPaintInfo.Valid)) then
    exit;

  Exclude(FPaintInfo.Valid, PaintInfoState);

  // Notify elements. These will recurse to invalidate dependencies
  for Element in FElements do
    Element.PaintInfoInvalidatedNotification(PaintInfoState);

  // Handle dependencies on non-element metrics
  case PaintInfoState of
    TTrackBarPaintInfoState.ElementSize:
      begin
        InvalidatePaintInfo(TTrackBarPaintInfoState.ClientRect);
        InvalidatePaintInfo(TTrackBarPaintInfoState.ButtonRects);
        InvalidatePaintInfo(TTrackBarPaintInfoState.ButtonTracks);
        if (AutoSize) then
          AdjustBounds;
      end;

    TTrackBarPaintInfoState.ClientRect:
      begin
        InvalidatePaintInfo(TTrackBarPaintInfoState.ButtonRects);
        InvalidatePaintInfo(TTrackBarPaintInfoState.ButtonTracks);
      end;

    TTrackBarPaintInfoState.Track:
      begin
        InvalidatePaintInfo(TTrackBarPaintInfoState.ButtonRects);
        InvalidatePaintInfo(TTrackBarPaintInfoState.ButtonTracks);
      end;

    TTrackBarPaintInfoState.ButtonTracks:
      InvalidatePaintInfo(TTrackBarPaintInfoState.ButtonRects);
  end;
end;

procedure TCustomTrackBar32.UpdatePaintInfo(PaintInfoState: TTrackBarPaintInfoState);
begin
  if (PaintInfoState in FPaintInfo.Valid) then
    exit;

  case PaintInfoState of
    TTrackBarPaintInfoState.ElementSize:
      UpdateElementSizeMetrics(FPaintInfo);

    TTrackBarPaintInfoState.ClientRect:
      UpdateClientRectMetrics(FPaintInfo);

    TTrackBarPaintInfoState.Track:
      Track.UpdatePaintInfo(FPaintInfo);

    TTrackBarPaintInfoState.ButtonRects:
      UpdateButtonRectMetrics(FPaintInfo);

    TTrackBarPaintInfoState.ButtonTracks:
      UpdateButtonTrackRectsMetrics(FPaintInfo);

    TTrackBarPaintInfoState.Ticks:
      Ticks.UpdatePaintInfo(FPaintInfo);

    TTrackBarPaintInfoState.Labels:
      Labels.UpdatePaintInfo(FPaintInfo);

    TTrackBarPaintInfoState.Captions:
      Captions.UpdatePaintInfo(FPaintInfo);

    TTrackBarPaintInfoState.Steppers:
      UpdateSteppersMetrics(FPaintInfo);
  end;
end;

procedure TCustomTrackBar32.GetTrackRectForButton(Index: integer; var APaintInfo: TTrackBarPaintInfo; var ARect: TRect);
begin
  UpdatePaintInfo(TTrackBarPaintInfoState.Track);
  ARect := FPaintInfo.TrackRect;
end;

function TCustomTrackBar32.GetHitTest(const APoint: TPoint; Shift: TShiftState; var AHitTest: TTrackBarHitTest): boolean;
var
  i: integer;
  StepperRole: TTrackBarStepperRole;
  StepperEnabled: boolean;
begin
  AHitTest := Default(TTrackBarHitTest);
  AHitTest.MousePos := APoint;
  AHitTest.Shift := Shift;

  if (HitTestStepper(APoint, StepperRole, StepperEnabled)) then
  begin
    if (StepperEnabled) then
    begin
      AHitTest.Element := TTrackBarHitTestElement.Stepper;
      AHitTest.Stepper.Role := StepperRole;
    end;
    // Even if the stepper is disabled (e.g. AutoDisable at min/max), do not
    // fall through to Track or Scroll hit-testing.
    Result := (AHitTest.Element <> TTrackBarHitTestElement.None);
    exit;
  end;

  for i := 0 to ButtonCount-1 do
    if (Buttons[i].Visible) and (Buttons[i].Enabled) then
    begin
      UpdatePaintInfo(TTrackBarPaintInfoState.ButtonRects);

      if (GR32.PtInRect(FPaintInfo.ButtonRects[i], APoint)) then
      begin
        AHitTest.Element := TTrackBarHitTestElement.Button;
        AHitTest.Button.Index := i;
        break;
      end;
    end;

  if (AHitTest.Element = TTrackBarHitTestElement.None) then
  begin
    UpdatePaintInfo(TTrackBarPaintInfoState.Track);

    if (GR32.PtInRect(FPaintInfo.TrackRect, APoint)) then
    begin
      AHitTest.Element := TTrackBarHitTestElement.Track;
      AHitTest.Track.Position := ClientToPosition(AHitTest.MousePos);
    end;
  end;

  if (AHitTest.Element = TTrackBarHitTestElement.None) then
  begin
    UpdatePaintInfo(TTrackBarPaintInfoState.ClientRect);

    if (GR32.PtInRect(FPaintInfo.ClientRect, APoint)) then
    begin
      AHitTest.Element := TTrackBarHitTestElement.Scroll;
      AHitTest.Scroll.Position := ClientToPosition(AHitTest.MousePos);
    end;
  end;

  Result := (AHitTest.Element <> TTrackBarHitTestElement.None);
end;

function TCustomTrackBar32.FindButton(APosition: integer): integer;
var
  i: integer;
  Distance, SmallestDistance: integer;
begin
  Result := -1;
  SmallestDistance := MaxInt;
  for i := 0 to ButtonCount-1 do
    if (Buttons[i].Visible) and (Buttons[i].Enabled) then
    begin
      Distance := Abs(APosition - Positions[i]);

      if (Result = -1) or (Distance < SmallestDistance) then
      begin
        SmallestDistance := Distance;
        Result := i;
      end;
    end;
end;

procedure TCustomTrackBar32.Invalidate;
begin
  inherited Invalidate;
end;

procedure TCustomTrackBar32.InvalidateButton(Index: integer);
begin
  if (Index = -1) then
    exit;

  Invalidate;
end;

function TCustomTrackBar32.IsValueMaxStored: Boolean;
begin
  Result := (ValueMax <> 100.0);
end;

function TCustomTrackBar32.IsValueMinStored: Boolean;
begin
  Result := (ValueMin <> 0.0);
end;

procedure TCustomTrackBar32.KeyDown(var Key: Word; Shift: TShiftState);
var
  Delta: integer;
  NewPosition: integer;
  Step, NextButton, i: integer;
begin
  inherited; // Give event handler a chance first

  // Allow keyboard users to cycle between visible, enabled buttons with Space
  // (e.g. switching between ButtonLow and ButtonHigh in TRangeBar32).
  if (Key = VK_SPACE) and (ButtonCount > 1) then
  begin
    if (ssShift in Shift) then
      Step := -1
    else
      Step := 1;

    NextButton := FActiveButton;
    for i := 1 to ButtonCount do
    begin
      NextButton := (NextButton + Step + ButtonCount) mod ButtonCount;
      if (Buttons[NextButton].Visible) and (Buttons[NextButton].Enabled) then
      begin
        SetActiveButton(NextButton);
        break;
      end;
    end;

    Key := 0;
    exit;
  end;

  if (FActiveButton = -1) then
    exit;

  if (not Buttons[FActiveButton].Enabled) then
    exit;

  if (ssShift in Shift) then
    Delta := LargeChange
  else
    Delta := SmallChange;

  NewPosition := Positions[FActiveButton];

  case Key of
    VK_LEFT:
      if (Orientation = TTrackBarOrientation.Horizontal) then
        Delta := - Delta
      else
        exit;

    VK_RIGHT:
      if (Orientation <> TTrackBarOrientation.Horizontal) then
        exit;

    VK_UP:
      if (Orientation <> TTrackBarOrientation.Vertical) then
        exit;

    VK_DOWN:
      if (Orientation = TTrackBarOrientation.Vertical) then
        Delta := - Delta
      else
        exit;

    VK_HOME:
      begin
        if (Reverse) then
          NewPosition := PositionMax
        else
          NewPosition := PositionMin;
        Delta := 0;
      end;

    VK_END:
      begin
        if (Reverse) then
          NewPosition := PositionMin
        else
          NewPosition := PositionMax;
        Delta := 0;
      end;

    VK_PRIOR: // Page up
      begin
        Delta := -LargeChange;
        if (Orientation = TTrackBarOrientation.Vertical) then
          Delta := -Delta;
      end;

    VK_NEXT: // Page down
      begin
        Delta := LargeChange;
        if (Orientation = TTrackBarOrientation.Vertical) then
          Delta := -Delta;
      end;
  else
    exit;
  end;

  if (Delta <> 0) then
  begin
    if (Orientation = TTrackBarOrientation.Vertical) xor (Reverse) then
      Delta := -Delta;

    NewPosition := NewPosition + Delta;
  end;

  Positions[FActiveButton] := NewPosition;

  Key := 0;
end;

procedure TCustomTrackBar32.MouseEnter;
begin
  inherited;
  Invalidate;
end;

procedure TCustomTrackBar32.MouseLeave;
begin
  inherited;
  HotButton := -1;
  StepperMouseLeave;
  Invalidate;
end;

procedure TCustomTrackBar32.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  ButtonIndex: integer;
  r: TRect;
begin
  inherited;

  if (Button <> mbLeft) then
    exit;

  GetHitTest(GR32.Point(X, Y), Shift, FHitTest);

  case FHitTest.Element of
    TTrackBarHitTestElement.Button:
      begin
        // Save the offset from the mouse to the center of the button.
        // We maintain this offset when the button is moved.
        UpdatePaintInfo(TTrackBarPaintInfoState.ButtonRects);
        r := FPaintInfo.ButtonRects[FHitTest.Button.Index];
        FMouseTrackingOffset.X := (r.Left + r.Right) div 2 - X;
        FMouseTrackingOffset.Y := (r.Top + r.Bottom) div 2 - Y;

        SetActiveButton(FHitTest.Button.Index);
        BeginTracking;
        DisplayToolTip;
      end;

    TTrackBarHitTestElement.Track:
      begin
        // Find the nearest enabled button and move it
        ButtonIndex := FindButton(FHitTest.Track.Position);
        if (ButtonIndex <> -1) then
        begin
          FActiveButton := ButtonIndex;
          BeginTracking;
          SetPosition(FActiveButton, FHitTest.Track.Position);
        end;
      end;

    TTrackBarHitTestElement.Scroll:
      begin
        // Find the nearest enabled button and scroll it
        ButtonIndex := FindButton(FHitTest.Scroll.Position);
        if (ButtonIndex <> -1) then
        begin
          FActiveButton := ButtonIndex;
          FScrollHitTest := FHitTest;
          BeginTracking;
          StartScroll(ScrollDelayStart);
        end;
      end;

    TTrackBarHitTestElement.Stepper:
      StepperMouseDown(FHitTest.Stepper.Role, Shift);
  end;
end;

procedure TCustomTrackBar32.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  Position: integer;
begin
  inherited;

  // Handle active stepper press tracking and stepper hover state
  if (StepperMouseMove(Shift, X, Y)) then
    exit;

  // If we are tracking then just continue doing that
  if (MouseCapture) and (FActiveButton <> -1) and (FHitTest.Element = TTrackBarHitTestElement.Button) then
  begin
    FHitTest.MousePos := GR32.Point(X + FMouseTrackingOffset.X, Y + FMouseTrackingOffset.Y);
    FHitTest.Shift := Shift;
    FHitTest.Button.Index := FActiveButton;
  end else
    GetHitTest(GR32.Point(X, Y), Shift, FHitTest);

  if (FScrollState <> TScrollState.None) then
    exit;

  case FHitTest.Element of
    TTrackBarHitTestElement.Button:
      begin
        // Only drag and display the tooltip while actively tracking; otherwise a
        // stray WM_MOUSEMOVE with ssLeft still down after CancelTracking (e.g.
        // during Alt+Tab) would immediately re-show the tooltip.
        if (FTracking) and (ssLeft in FHitTest.Shift) then
        begin
          // Move with mouse button down = Move button position
          Position := ClientToPosition(FHitTest.Button.Index, FHitTest.MousePos);
          SetPosition(FHitTest.Button.Index, Position);
          DisplayToolTip;
        end else
          // Move with mouse button up = Hot button
          SetHotButton(FHitTest.Button.Index);
      end;

  else
    // "Unhot" buttons
    SetHotButton(-1);
  end;
end;

procedure TCustomTrackBar32.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  ClickScroll: boolean;
begin
  inherited;

  if (Button <> mbLeft) then
    exit;

  if (StepperMouseUp(Shift, X, Y)) then
  begin
    FHitTest := Default(TTrackBarHitTest);
    HideToolTip;
    EndTracking;
    exit;
  end;

  FHitTest := Default(TTrackBarHitTest);
  HideToolTip;

  if (FScrollState <> TScrollState.None) then
  begin
    // Mouse down+up within initial scroll period -> Click
    ClickScroll := (FScrollState = TScrollState.Start);
    StopScroll;

    if (ClickScroll) then
      PerformScroll;
  end;

  EndTracking;
end;

procedure TCustomTrackBar32.StartScroll(Interval: integer);
begin
  if (FScrollTimer = nil) then
  begin
    FScrollTimer := TTimer.Create(nil);
    FScrollTimer.OnTimer := ScrollHandler;
  end;
  FScrollTimer.Interval := Interval;
  FScrollTimer.Enabled := True;
  FScrollState := TScrollState.Start;
end;

procedure TCustomTrackBar32.StopScroll;
begin
  if (FScrollTimer <> nil) then
    FScrollTimer.Enabled := False;
  FScrollState := TScrollState.None;
end;

function TCustomTrackBar32.PerformScroll: boolean;
var
  Delta: integer;
  Direction: integer;
begin
  // Calculate remaining scroll amount and direction
  Delta := FScrollHitTest.Scroll.Position - Positions[FActiveButton];
  Direction := Sign(Delta);

  // Scroll LargeChange but no more than what we need to reach destination
  Delta := Min(LargeChange, Abs(Delta)) * Direction;

  Positions[FActiveButton] := Positions[FActiveButton] + Delta;

  Result := (Positions[FActiveButton] <> FScrollHitTest.Scroll.Position);
end;

procedure TCustomTrackBar32.ScrollHandler(Sender: TObject);
begin
  StopScroll;

  FScrollState := TScrollState.Scroll;

  if (PerformScroll) then
    StartScroll(ScrollDelayRepeat);
end;

procedure TCustomTrackBar32.ElementChanged(Sender: TObject);
begin
  // Any property change on ticks or labels (including non-dimensional ones
  // like color, frequency, or levels) invalidates the cached ticks paint data.
  if (Sender = FTicks) or (Sender = FLabels) then
    InvalidateTicksPaintData;

  Invalidate;
end;

procedure TCustomTrackBar32.DoAdjustBounds;
var
  NewWidth, NewHeight: integer;
begin
  InvalidatePaintInfo(TTrackBarPaintInfoState.ElementSize);

  if (AutoSize) then
  begin
    NewWidth := Width;
    NewHeight := Height;
    if (CanAutoSize(NewWidth, NewHeight)) and ((NewWidth <> Width) or (NewHeight <> Height)) then
      SetBounds(Left, Top, NewWidth, NewHeight);
  end;

  FNeedAdjustBounds := False;
end;

procedure TCustomTrackBar32.AdjustBounds;
begin
  InvalidatePaintInfo(TTrackBarPaintInfoState.ElementSize);

  if (csLoading in ComponentState) then
    exit;

  if (UpdateCount > 0) then
  begin
    // We're inside BeginUpdate/EndUpdate; Defer AdjustBounds handling
    FNeedAdjustBounds := True;
    Changed; // This will cause DoChanged to be called on final EndUpdate
    exit;
  end;

  DoAdjustBounds;
end;

function TCustomTrackBar32.CanAutoSize(var NewWidth, NewHeight: Integer): Boolean;
var
  i: integer;
begin
  Result := True;

  for i := 0 to ButtonCount-1 do
    Buttons[i].ApplyAutoSize;

  UpdatePaintInfo(TTrackBarPaintInfoState.ElementSize);

  if (FOrientation = TTrackBarOrientation.Horizontal) then
  begin

    if (Align in [alNone, alTop, alBottom]) then
      NewHeight := FPaintInfo.ElementSize.Size + Padding.Top + Padding.Bottom;

  end else
  begin

    if Align in [alNone, alLeft, alRight] then
      NewWidth := FPaintInfo.ElementSize.Size + Padding.Left + Padding.Right;

  end;
end;

{$ifdef FPC}
procedure TCustomTrackBar32.CalculatePreferredSize(var PreferredWidth,
  PreferredHeight: integer; WithThemeSpace: Boolean);
begin
  inherited CalculatePreferredSize(PreferredWidth, PreferredHeight, WithThemeSpace);
  CanAutoSize(PreferredWidth, PreferredHeight);
end;
{$endif FPC}

function TCustomTrackBar32.ClientToPosition(const APoint: TPoint): integer;
begin
  Result := ClientToPosition(-1, APoint);
end;

function TCustomTrackBar32.ClientToPosition(Index: integer; const APoint: TPoint): integer;
var
  TrackRect: TRect;
  PositionRange: integer;
  TrackSize: integer;
begin
  (*

     |<-------------Client width---------------->|
   ->|  |<- - - - - - - Padding - - - - - - ->|  |<-
      ->|  |<- - - -Half button width- - ->|  |<-

           |<--------Track width---------->|
                 |<-->| Button width
     +-------------------------------------------+
     |           +----+                          |
     |     +-----| :: |--------------------+     |
     |     |#####| :: |####################|     |
     |     +-----| :: |--------------------+     |
     |           +----+                          |
     +-------------------------------------------+
           ^---Min value       Max value---^
     +-------------------------------------------+
     |  +----+ Min position                      |
     |  | :: |-----------------------------+     |
     |  | :: |#############################|     |
     |  | :: |-----------------------------+     |
     |  +----+                                   |
     +-------------------------------------------+

     +-------------------------------------------+
     |                      Max position +----+  |
     |     +-----------------------------| :: |  |
     |     |#############################| :: |  |
     |     +-----------------------------| :: |  |
     |                                   +----+  |
     +-------------------------------------------+
           |<---------TrackSize----------->|
           |<-------PositionRange--------->|


     +---------------TRangeBar32-----------------+
     |  +----+                           +----+  |
     |  | :: |---------------------------| :: |  |
     |  | :: |###########################| :: |  |
     |  | :: |---------------------------| :: |  |
     |  +----+                           +----+  |
     +-------------------------------------------+
              |<------TrackSize-------->|
           |<-------PositionRange--------->|
  *)

  PositionRange := FPositionMax - FPositionMin;

  if (PositionRange = 0) then
    Exit(FPositionMin);

  if (Index <> -1) then
  begin
    UpdatePaintInfo(TTrackBarPaintInfoState.ButtonTracks);
    TrackRect := FPaintInfo.ButtonTrackRects[Index];
  end else
  begin
    UpdatePaintInfo(TTrackBarPaintInfoState.Track);
    TrackRect := FPaintInfo.TrackRect;
  end;

  if (FOrientation = TTrackBarOrientation.Horizontal) then
  begin
    TrackSize := TrackRect.Width;
    // Mirror the odd button-size adjustment from PositionToClient so client<->position
    // mapping stays symmetrical when dragging a button.
    if (Index <> -1) then
      Dec(TrackSize, Buttons[Index].ActualButtonSize.cx and 1);
    if (TrackSize <= 0) then
      Exit(FPositionMin);

    Result := Round((APoint.X - TrackRect.Left) / TrackSize * PositionRange);
  end else
  begin
    TrackSize := TrackRect.Height;
    // Mirror the odd button-size adjustment from PositionToClient
    if (Index <> -1) then
      Dec(TrackSize, Buttons[Index].ActualButtonSize.cy and 1);
    if (TrackSize <= 0) then
      Exit(FPositionMin);

    Result := Round((APoint.Y - TrackRect.Top) / TrackSize * PositionRange);
  end;

  if (FReverse) then
    Result := FPositionMax - Result
  else
    Result := FPositionMin + Result;

  Result := EnsureRange(Result, FPositionMin, FPositionMax);
end;

function TCustomTrackBar32.PositionToClient(Index: integer; AValue: integer): integer;
var
  ButtonSize: TSize;
  TrackRect: TRect;
  PositionRange: integer;
  TrackSize: integer;
  PositionValue: integer;
begin
  PositionRange := FPositionMax - FPositionMin;

  if (PositionRange = 0) then
    Exit(0);

  (*
        >| |<------ ButtonSize div 2 --->| |<
         | |                             |>|  |<-- ButtonSize - ButtonSize div 2
         v v                             v v  v
     +-------------------------------------------+
     |   +----+                          +----+  |
     |   | +--|--------------------------|-+  |  |
     |   | |  |                          | |  |  |
     |   | +--|--------------------------|-+  |  |
     |   +----+                          +----+  |
     +-------------------------------------------+
           |<---------TrackSize----------->|
           |<-------PositionRange--------->|
  *)
  ButtonSize := Buttons[Index].ActualButtonSize;
  UpdatePaintInfo(TTrackBarPaintInfoState.ButtonTracks);
  TrackRect := FPaintInfo.ButtonTrackRects[Index];

  // Adjust for difference between the two halves of the button when its size
  // along the track axis is odd (cx for horizontal, cy for vertical).
  if (Orientation = TTrackBarOrientation.Horizontal) then
    TrackSize := TrackRect.Width - (ButtonSize.cx and 1)
  else
    TrackSize := TrackRect.Height - (ButtonSize.cy and 1);

  if (TrackSize < 0) then
    TrackSize := 0;

  PositionValue := AValue - FPositionMin;
  if (FReverse) then
    PositionValue := FPositionMax - AValue;

  Result := Round(PositionValue * TrackSize / PositionRange);

  if (Orientation = TTrackBarOrientation.Horizontal) then
    Inc(Result, TrackRect.Left - ButtonSize.cx div 2)
  else
    Inc(Result, TrackRect.Top - ButtonSize.cy div 2);
end;

procedure TCustomTrackBar32.SetReverse(const Value: boolean);
begin
  if (Reverse = Value) then
    exit;

  FReverse := Value;

  InvalidatePaintInfo; // Almost everything; Might as well do it all

  Invalidate;
end;

function TCustomTrackBar32.SanitizePosition(Index: integer; const Value: Double): integer;
begin
  Result := Round(Value / SmallChange) * SmallChange;
  Result := EnsureRange(Result, PositionMin, PositionMax);
end;

procedure TCustomTrackBar32.SanitizePositions;
var
  i: integer;
begin
  for i := 0 to ButtonCount-1 do
    Positions[i] := SanitizePosition(i, Positions[i]);
end;

function TCustomTrackBar32.GetIsScaled: boolean;
{$ifdef FPC}
var
  ParentForm: TCustomForm;
{$endif}
begin
{$ifndef FPC}
  Result := (ScaleFactor <> 1);
{$else}
  ParentForm := GetParentForm(Self, False);
  Result := (ParentForm <> nil) and (ParentForm.PixelsPerInch <> ParentForm.DesignTimePPI);
{$endif}
end;

procedure TCustomTrackBar32.DoChanged;
begin
  if (FNeedAdjustBounds) then
    AdjustBounds;

  inherited;
end;

procedure TCustomTrackBar32.DoChangeScale(Multiplier, Divider: Integer);
var
  i: integer;
begin
  if (not ParentFont) then
{$if (not defined(FPC)) and (CompilerVersion >= 36.0)} // TFont.ChangeScale introduced in Delphi 12.0
    Font.ChangeScale(Multiplier, Divider, True);
{$else}
  begin
    if (Font.PixelsPerInch = Divider) then
      Font.PixelsPerInch := Multiplier
    else
      Font.Height := MulDiv(Font.Height, Multiplier, Divider);
  end;
{$ifend}

{$ifdef FPC}
  // VCL scales TControl.Padding automatically, but under FPC we own a custom TPadding
  FPadding.ScaleForPPI(Divider, Multiplier);
{$endif}

  FToolTip.ScaleForPPI(Divider, Multiplier);

  for i := 0 to ButtonCount-1 do
    Buttons[i].ScaleForPPI(Divider, Multiplier);

  FTrack.ScaleForPPI(Divider, Multiplier);
  FTicks.ScaleForPPI(Divider, Multiplier);
  FLabels.ScaleForPPI(Divider, Multiplier);
  FCaptions.ScaleForPPI(Divider, Multiplier);
end;

{$ifndef FPC}
procedure TCustomTrackBar32.ScaleForPPI(NewPPI: Integer);
var
  CurrentPPI: Integer;
begin
  if (NewPPI = 0) then
    NewPPI := GetCurrentPPIScreen;

  // inherited ScaleForPPI changes FCurrentPPI so we need to save it
  CurrentPPI := FCurrentPPI;
  if (NewPPI = CurrentPPI) then
    exit;

  inherited ScaleForPPI(NewPPI);

  DoChangeScale(NewPPI, CurrentPPI);
end;
{$else}
function TCustomTrackBar32.ScaleValue(Value: integer): integer;
begin
  Result := ScaleDesignToForm(Value);
end;

procedure TCustomTrackBar32.ChangeScale(Multiplier, Divider: Integer);
begin
  inherited;

  // Skip if already scaling inside AutoAdjustLayout to prevent double-scaling on LCL
  if (not FAutoAdjustingLayout) and (Multiplier <> Divider) and (Divider <> 0) then
    DoChangeScale(Multiplier, Divider);
end;

procedure TCustomTrackBar32.ShouldAutoAdjust(var AWidth, AHeight: Boolean);
begin
  AWidth := (not AutoSize) or ((FOrientation = TTrackBarOrientation.Horizontal) and (Align in [alNone, alLeft, alRight]));
  AHeight := (not AutoSize) or ((FOrientation = TTrackBarOrientation.Vertical) and (Align in [alNone, alTop, alBottom]));
end;

procedure TCustomTrackBar32.AutoAdjustLayout(AMode: TLayoutAdjustmentPolicy; const AFromPPI, AToPPI, AOldFormWidth, ANewFormWidth: Integer);
begin
  // Guard against LCL calling ChangeScale inside inherited AutoAdjustLayout
  FAutoAdjustingLayout := True;
  try
    inherited;
  finally
    FAutoAdjustingLayout := False;
  end;

  if (AMode in [lapAutoAdjustForDPI, lapAutoAdjustWithoutHorizontalScrolling]) and
     (AFromPPI <> AToPPI) and (AFromPPI > 0) then
    DoChangeScale(AToPPI, AFromPPI);
end;
{$endif FPC}

function TCustomTrackBar32.ValueToPosition(Index: integer; const Value: Double): integer;
var
  FloatPosition: Double;
begin
  if (ValueMin <> ValueMax) then
    FloatPosition := (Value - ValueMin) / (ValueMax - ValueMin) * (PositionMax - PositionMin) + PositionMin
  else
    FloatPosition := PositionMin;
  Result := SanitizePosition(Index, FloatPosition);
end;

function TCustomTrackBar32.PositionToValue(Index: integer; const Position: integer): Double;
begin
  if (PositionMin <> PositionMax) then
    Result := (Position - PositionMin) / (PositionMax - PositionMin) * (ValueMax - ValueMin) + ValueMin
  else
    Result := ValueMin;
end;

procedure TCustomTrackBar32.Resize;
begin
  inherited;

  InvalidatePaintInfo(TTrackBarPaintInfoState.ClientRect);

  // Resize due to AutoSize=True doesn't call SetBounds so we have to
  // resize the buffer manually here.
  if (not (csLoading in ComponentState)) then
  begin
    ResizeBuffer;
    Invalidate;
  end;
end;

{$ifdef FPC}
procedure TCustomTrackBar32.SetPadding(Value: TPadding);
begin
  FPadding.Assign(Value);
end;
{$endif}

procedure TCustomTrackBar32.SetPosition(Index: integer; AValue: integer);
begin
  if (not (csLoading in ComponentState)) then
  begin
    AValue := SanitizePosition(Index, AValue);

    if (FValues[Index].Position = AValue) then
      exit;
  end;

  FValues[Index].Position := AValue;

  Invalidate;
  InvalidatePaintInfo(TTrackBarPaintInfoState.ButtonRects);

  DoPositionChanging;

  if (FTracking) then
    // Queue pending OnChanged event
    FPositionChanged := True
  else
    DoPositionChanged;
end;

procedure TCustomTrackBar32.SetValue(Index: integer; AValue: Double);
var
  Position: integer;
begin
  Position := ValueToPosition(Index, AValue);
  SetPosition(Index, Position);
end;

procedure TCustomTrackBar32.SetSmallChange(AValue: integer);
begin
  if (not (csLoading in ComponentState)) then
  begin
    if (AValue < 1) then
      AValue := 1;

    if (FSmallChange = AValue) then
      exit;
  end;

  FSmallChange := AValue;
  FLargeChange := Max(FSmallChange, FLargeChange);
  // TTrackBarTicksStyleAdvanced derives its tick interval from SmallChange
  InvalidateTicksPaintData;
end;

procedure TCustomTrackBar32.SetLargeChange(AValue: integer);
begin
  if (not (csLoading in ComponentState)) then
  begin
    if (AValue < FSmallChange) then
      AValue := FSmallChange;

    if (FLargeChange = AValue) then
      exit;
  end;

  FLargeChange := AValue;
end;

procedure TCustomTrackBar32.SetPositionMax(AValue: integer);
begin
  if (FPositionMax = AValue) then
    exit;

  FPositionMax := AValue;

  if (not (csLoading in ComponentState)) then
  begin
    if (FPositionMax < FPositionMin) then
      FPositionMin := FPositionMax;
  end;

  SanitizePositions;

  // Range changes affect button placement, ticks, and label/caption widths (and AutoSize)
  InvalidatePaintInfo(TTrackBarPaintInfoState.ElementSize);
  Invalidate;
end;

procedure TCustomTrackBar32.SetValueMax(AValue: Double);
begin
  if (FValueMax = AValue) then
    exit;

  FValueMax := AValue;

  if (not (csLoading in ComponentState)) then
  begin
    if (FValueMax < FValueMin) then
      FValueMin := FValueMax;
  end;

  // Value range changes can affect label/caption formatted widths (and AutoSize)
  InvalidatePaintInfo(TTrackBarPaintInfoState.ElementSize);
  Invalidate;
end;

procedure TCustomTrackBar32.SetPositionMin(AValue: integer);
begin
  if (FPositionMin = AValue) then
    exit;

  FPositionMin := AValue;

  if (not (csLoading in ComponentState)) then
  begin
    if (FPositionMin > FPositionMax) then
      FPositionMax := FPositionMin;
  end;

  SanitizePositions;

  // Range changes affect button placement, ticks, and label/caption widths (and AutoSize)
  InvalidatePaintInfo(TTrackBarPaintInfoState.ElementSize);
  Invalidate;
end;

procedure TCustomTrackBar32.SetValueMin(AValue: Double);
begin
  if (FValueMin = AValue) then
    exit;

  FValueMin := AValue;

  if (not (csLoading in ComponentState)) then
  begin
    if (FValueMin > FValueMax) then
      FValueMax := FValueMin;
  end;

  // Value range changes can affect label/caption formatted widths (and AutoSize)
  InvalidatePaintInfo(TTrackBarPaintInfoState.ElementSize);
  Invalidate;
end;

function TCustomTrackBar32.GetColorScheme: string;
begin
  if (FColorScheme <> nil) then
    Result := FColorScheme.Name
  else
    Result := '';
end;

procedure TCustomTrackBar32.SetColorScheme(const Value: string);
var
  NewColorScheme: PColorSchemeData;
begin
  NewColorScheme := ColorSchemeManager.FindColorScheme(Value);
  if (NewColorScheme = FColorScheme) then
    exit;

  FColorScheme := NewColorScheme;

  InvalidateTicksPaintData;
  InvalidateFont;
  Invalidate;
end;

procedure TCustomTrackBar32.SetOrientation(const Value: TTrackBarOrientation);
begin
  if (Orientation = Value) then
    exit;

  FOrientation := Value;

  InvalidatePaintInfo; // Almost everything; Might as well do it all

  if ([csDesigning, csLoading] * ComponentState = [csDesigning]) then
    // Swap width/height at design-time since that is most likely what the user wants (and expect)
    SetBounds(Left, Top, Height, Width);

  if (AutoSize) then
    AdjustBounds;

  Invalidate;
end;

procedure TCustomTrackBar32.SetActiveButton(Index: integer);
begin
  if (Index = FActiveButton) then
    exit;

  if (FActiveButton <> -1) then
    InvalidateButton(FActiveButton);

  FActiveButton := Index;

  if (FActiveButton <> -1) then
    InvalidateButton(FActiveButton);
end;

procedure TCustomTrackBar32.SetHotButton(Index: integer);
begin
  if (Index = FHotButton) then
    exit;

  if (FHotButton <> -1) then
    InvalidateButton(FHotButton);

  FHotButton := Index;

  if (FHotButton <> -1) then
    InvalidateButton(FHotButton);
end;

procedure TCustomTrackBar32.SetCaptions(const Value: TCustomTrackBarCaptions);
begin
  InvalidatePaintInfo(TTrackBarPaintInfoState.Captions);
  FCaptions.Assign(Value);
end;

procedure TCustomTrackBar32.SetToolTip(const Value: TTrackBarToolTip);
begin
  FToolTip.Assign(Value);
end;

procedure TCustomTrackBar32.SetTrack(const Value: TTrackBarTrackStyle);
begin
  BeginUpdate;
  try
    if (Value = nil) then
      SetTrackStyle(nil)
    else
    if (FTrack.ClassType <> Value.ClassType) then
      SetTrackStyle(TTrackBarTrackStyleClass(Value.ClassType));

    if (Value <> nil) then
      FTrack.Assign(Value);

    Changed;
    InvalidatePaintInfo(TTrackBarPaintInfoState.Track);
  finally
    EndUpdate;
  end;
end;

function TCustomTrackBar32.IsTrackStyleNameStored: Boolean;
begin
  Result := (FTrackStyle <> DefaultTrackStyle);
end;

function TCustomTrackBar32.DefaultTrackStyle: TTrackBarTrackStyleClass;
begin
  Result := TTrackBarTrackStyleSimple;
end;

procedure TCustomTrackBar32.SetTrackStyle(Value: TTrackBarTrackStyleClass);
begin
  if (Value = nil) then
    Value := DefaultTrackStyle;

  if (Value = FTrackStyle) then
    exit;

  BeginUpdate;
  try

    if (FTrack <> nil) then
    begin
      FTrack.Free;
      FTrack := nil;
    end;

    FTrackStyle := Value;
    FTrack := FTrackStyle.Create(Self);

    Changed;
    InvalidatePaintInfo(TTrackBarPaintInfoState.Track);

  finally
    EndUpdate;
  end;

  AdjustBounds;
end;

procedure TCustomTrackBar32.SetTrackStyleName(const Value: string);
begin
  TrackStyle := TTrackBarTrackStyle.TrackStyles.Find(Value);
end;

function TCustomTrackBar32.GetTrackStyleName: string;
begin
  Result := FTrackStyle.ClassName;
end;

procedure TCustomTrackBar32.SetTicks(const Value: TTrackBarTicksStyle);
begin
  BeginUpdate;
  try
    if (Value = nil) then
      SetTicksStyle(nil)
    else
    if (FTicks.ClassType <> Value.ClassType) then
      SetTicksStyle(TTrackBarTicksStyleClass(Value.ClassType));

    if (Value <> nil) then
      FTicks.Assign(Value);

    Changed;
    InvalidatePaintInfo(TTrackBarPaintInfoState.Ticks);
  finally
    EndUpdate;
  end;
end;

function TCustomTrackBar32.IsTicksStyleNameStored: Boolean;
begin
  Result := (FTicksStyle <> DefaultTicksStyle);
end;

function TCustomTrackBar32.DefaultTicksStyle: TTrackBarTicksStyleClass;
begin
  Result := TTrackBarTicksStyleSimple;
end;

procedure TCustomTrackBar32.SetTicksStyle(Value: TTrackBarTicksStyleClass);
begin
  if (Value = nil) then
    Value := DefaultTicksStyle;

  if (Value = FTicksStyle) then
    exit;

  BeginUpdate;
  try

    if (FTicks <> nil) then
    begin
      FTicks.Free;
      FTicks := nil;
    end;

    FTicksStyle := Value;
    FTicks := FTicksStyle.Create(Self);

    // Reassociate labels with the new ticks
    FTicks.SetLabels(FLabels);

    Changed;
    InvalidatePaintInfo(TTrackBarPaintInfoState.Ticks);

  finally
    EndUpdate;
  end;

  AdjustBounds;
end;

procedure TCustomTrackBar32.SetTicksStyleName(const Value: string);
begin
  TicksStyle := TTrackBarTicksStyle.TicksStyles.Find(Value);
end;

function TCustomTrackBar32.GetTicksStyleName: string;
begin
  Result := FTicksStyle.ClassName;
end;

procedure TCustomTrackBar32.SetLabels(Value: TCustomTrackBarLabels);
var
  LabelsClass: TTrackBarLabelsClass;
begin
  if (Value = nil) then
    LabelsClass := FTicks.GetLabelsClass
  else
    LabelsClass := TTrackBarLabelsClass(Value.ClassType); // Dangerous! Ticks might not know how to handle any labels class other than its own

  BeginUpdate;
  try

    if (FLabels <> nil) and (FLabels.ClassType <> LabelsClass) then
    begin
      // Existing labels is wrong type; Free it so we can create a new one.
      FTicks.SetLabels(nil);
      FLabels.Free;
      FLabels := nil;
    end;

    if (FLabels = nil) then
    begin
      FLabels := LabelsClass.Create(Self);
      FTicks.SetLabels(FLabels);
    end else
    if (Value = FLabels) then
      exit;

    if (Value <> nil) then
      FLabels.Assign(Value);

    Changed;

  finally
    EndUpdate;
  end;

  InvalidatePaintInfo(TTrackBarPaintInfoState.Labels);
end;

function TCustomTrackBar32.GetToolTipWindow: THintWindow;
begin
  if (FToolTipWindow = nil) then
  begin
    FToolTipWindow := GetToolTipWindowClass.Create(nil);
    FToolTipWindow.Visible := False;
  end;
  Result := FToolTipWindow;
end;

function TCustomTrackBar32.GetToolTipWindowClass: THintWindowClass;
begin
  Result := TTrackBarToolTipWindow;
end;

procedure TCustomTrackBar32.DisplayToolTip;

  function GetToolTipPoint(Position: TTrackBarToolTipPosition; const ButtonRect, ToolTipRect: TRect; Swap: boolean): TPoint;
  begin
    if (FOrientation = TTrackBarOrientation.Horizontal) then
    begin
      Result.X := (ButtonRect.Left + ButtonRect.Right - ToolTipRect.Width) div 2;

      if (Position = TTrackBarToolTipPosition.AboveLeft) xor (Swap) then
        Result.Y := ButtonRect.Top - FToolTip.Offset - ToolTipRect.Height
      else
        Result.Y := ButtonRect.Bottom + FToolTip.Offset;
    end else
    begin
      Result.Y := (ButtonRect.Top + ButtonRect.Bottom - ToolTipRect.Height) div 2;

      if (Position = TTrackBarToolTipPosition.AboveLeft) xor (Swap) then
        Result.X := ButtonRect.Left - FToolTip.Offset - ToolTipRect.Width
      else
        Result.X := ButtonRect.Right + FToolTip.Offset;
    end;
  end;

  function GetToolTipRect(ToolTipWindow: THintWindow; const Msg: string): TRect;

    procedure ClampToMonitor(var ARect: TRect);
    var
      Monitor: TMonitor;
      Width, Height: integer;
    begin
      // Ensure rect is within screen.
      // The following logic was adapted from THintWindow.ActivateHint
      Monitor := Screen.MonitorFromPoint(Types.Point(ARect.Left, ARect.Top));
      if (Monitor = nil) then
        exit;
      Width := Min(ARect.Width, Monitor.Width);
      Height := Min(ARect.Height, Monitor.Height);
      if ARect.Top + Height > Monitor.Top + Monitor.Height then
        ARect.Top := (Monitor.Top + Monitor.Height) - Height;
      if ARect.Left + Width > Monitor.Left + Monitor.Width then
        ARect.Left := (Monitor.Left + Monitor.Width) - Width;
      if ARect.Left < Monitor.Left then
        ARect.Left := Monitor.Left;
      if ARect.Top < Monitor.Top then
        ARect.Top := Monitor.Top;
      ARect.Right := ARect.Left + Width;
      ARect.Bottom := ARect.Top + Height;
    end;

  var
    HintRect: TRect;
    ToolTipPoint: TPoint;
    r: TRect;
  begin
    HintRect := ToolTipWindow.CalcHintRect(ScaleValue(200), Msg, nil);
    HintRect := ClientToScreen(HintRect);

    UpdatePaintInfo(TTrackBarPaintInfoState.ButtonRects);
    r := ClientToScreen(FPaintInfo.ButtonRects[FActiveButton]);

    ToolTipPoint := GetToolTipPoint(FToolTip.Position, FPaintInfo.ButtonRects[FActiveButton], HintRect, False);
    Result := HintRect;
    GR32.OffsetRect(Result, ToolTipPoint.X, ToolTipPoint.Y);

    ClampToMonitor(Result);

    // If tool tip overlaps button (likely because trackbar is edge-aligned) then swap it to the other side and try again.
    if (GR32.IntersectRect(r, Result, r)) then
    begin
      ToolTipPoint := GetToolTipPoint(FToolTip.Position, FPaintInfo.ButtonRects[FActiveButton], HintRect, True);
      Result := HintRect;
      GR32.OffsetRect(Result, ToolTipPoint.X, ToolTipPoint.Y);
      // Re-clamp after swapping so the tooltip cannot extend off-screen on the opposite side
      ClampToMonitor(Result);
    end;
  end;

  function GetToolTipText: string;
  var
    NiceScale: TNiceScale;
    p: integer;
    v: Single;
    s, FormatText: string;
  begin
    if (FToolTip.DisplayFormat = TTrackBarDisplayFormat.Text) then
      Exit(FToolTip.FormatString);

    // Get Position and Value values
    p := Positions[FActiveButton];
    v := Values[FActiveButton];

    FormatText := FToolTip.FormatString;

    // Handle default number of decimals for Value
    // Format() is unable to handle positional parameters for the precision parameter
    // so we have to handle that externally.
    if (Pos('.*', FormatText) > 0) then
    begin
      UpdatePaintInfo(TTrackBarPaintInfoState.Ticks);

      // We don't look at the actual number of ticks. Instead we calculate the max possible ticks;
      // one per position or one per pixel, whichever is smaller.
      NiceScale := TNiceScale.New(ValueMin, ValueMax, Min(PositionMax-PositionMin, FPaintInfo.TicksPixelRange));

      s := Format('.%d', [NiceScale.Decimals]);
      FormatText := StringReplace(FormatText, '.*', s, [rfReplaceAll]);
    end;

    try

      Result := Format(FormatText, [p, v]);

    except
      // Since the user can specify an invalid format string, which will cause an
      // exception, we need to handle that semi-gracefully.
      ToolTip.Enabled := False;
      if (FToolTip.DisplayFormat <> TTrackBarDisplayFormat.Custom) then
        raise; // it's a bug
      Result := FormatText; // Better than nothing
    end;
  end;

var
  ToolTipWindow: THintWindow;
  ToolTipText: string;
  ToolTipRect: TRect;
begin
  if (not ToolTip.CanShow) then
    exit;

  if (FActiveButton = -1) then
    exit;

  ToolTipWindow := GetToolTipWindow;
  if (not ToolTipWindow.Visible) then
    ToolTipWindow.Visible := True;

  ToolTipText := GetToolTipText;
  ToolTipRect := GetToolTipRect(ToolTipWindow, ToolTipText);

  ToolTipWindow.ActivateHint(ToolTipRect, ToolTipText);
  ToolTipWindow.Update;
end;

procedure TCustomTrackBar32.HideToolTip;
begin
  if (FToolTipWindow <> nil) and (FToolTipWindow.Visible or FToolTipWindow.HandleAllocated) then
  begin
    FToolTipWindow.Visible := False;
    FToolTipWindow.ReleaseHandle;
  end;
end;

{$if (not defined(FPC))}
procedure TTrackBarToolTipWindow.WMActivateApp(var Message: TWMActivateApp);
begin
  inherited;

  // Hide the top-most tooltip window when the application is deactivated
  // (e.g. Alt+Tab while dragging a trackbar button).
  if (not Message.Active) and (Visible or HandleAllocated) then
  begin
    Visible := False;
    ReleaseHandle;
  end;
end;
{$ifend}

{$if defined(USE_WM_SETCURSOR)}
procedure TCustomTrackBar32.WMSetCursor(var Msg: TWMSetCursor);
begin
  if (FHitTest.Element = TTrackBarHitTestElement.Stepper) then
    SetCursor(Screen.Cursors[GetStepperCursor(FHitTest.Stepper.Role)])
  else
  if (FHitTest.Element = TTrackBarHitTestElement.Button) then
    SetCursor(Screen.Cursors[Buttons[FHitTest.Button.Index].Cursor])
  else
  if (FHitTest.Element = TTrackBarHitTestElement.Track) then
    SetCursor(Screen.Cursors[FTrack.Cursor])
  else
    inherited;
end;
{$else}
function TCustomTrackBar32.GetCursor: TCursor;
begin
  if (FHitTest.Element = TTrackBarHitTestElement.Stepper) then
    Result := GetStepperCursor(FHitTest.Stepper.Role)
  else
  if (FHitTest.Element = TTrackBarHitTestElement.Button) then
    Result := Buttons[FHitTest.Button.Index].Cursor
  else
  if (FHitTest.Element = TTrackBarHitTestElement.Track) then
    Result := FTrack.Cursor
  else
    Result := inherited;
end;
{$ifend}

function TCustomTrackBar32.GetElementSize: TElementSize;
var
  i: integer;
begin
  Result := FTrack.GetElementSize + FTicks.GetElementSize + FLabels.GetElementSize + FCaptions.GetElementSize;

  for i := 0 to ButtonCount-1 do
    Result := TElementSize.Max(Result, Buttons[i].GetElementSize);
end;



//------------------------------------------------------------------------------
//
//      TCustomTrackBar32.TPadding
//
//------------------------------------------------------------------------------
{$ifdef FPC}
procedure TCustomTrackBar32.TPadding.Assign(Source: TPersistent);
begin
  if (Source is TPadding) then
  begin
    FValues := TPadding(Source).FValues;
    FTrackBar.AdjustBounds;
  end else
    inherited;
end;

constructor TCustomTrackBar32.TPadding.Create(ATrackBar: TCustomTrackBar32);
begin
  inherited Create;
  FTrackBar := ATrackBar;
end;

function TCustomTrackBar32.TPadding.GetPadding(Index: Integer): Cardinal;
begin
  Result := FValues[Index];
end;

procedure TCustomTrackBar32.TPadding.ScaleForPPI(CurrentPPI, NewPPI: Integer);
var
  i: Integer;
begin
  for i := Low(FValues) to High(FValues) do
    FValues[i] := MulDiv(FValues[i], NewPPI, CurrentPPI);
  FTrackBar.AdjustBounds;
end;

procedure TCustomTrackBar32.TPadding.SetPadding(Index: Integer; Value: Cardinal);
begin
  if (FValues[Index] = Value) then
    exit;
  FValues[Index] := Value;
  FTrackBar.AdjustBounds;
end;
{$endif}


//------------------------------------------------------------------------------
//
//      TCustomButtonTrackBar32
//
//------------------------------------------------------------------------------
constructor TCustomButtonTrackBar32.Create(AOwner: TComponent);
var
  i: integer;
begin
  inherited;

  SetLength(FButtonStyles, ButtonCount);
  SetLength(FButtons, Length(FButtonStyles));

  for i := 0 to High(FButtonStyles) do
    SetButtonStyle(i, nil); // Use default style
end;

destructor TCustomButtonTrackBar32.Destroy;
var
  i: integer;
begin
  for i := 0 to High(FButtons) do
    FButtons[i].Free;

  inherited;
end;

function TCustomButtonTrackBar32.DefaultButtonStyle: TTrackBarButtonStyleClass;
begin
  Result := TTrackBarButtonStyleSimple;
end;

function TCustomButtonTrackBar32.GetButton(Index: integer): TTrackBarButtonStyle;
begin
  Result := FButtons[Index];
end;

function TCustomButtonTrackBar32.GetButtonStyle(Index: integer): TTrackBarButtonStyleClass;
begin
  Result := FButtonStyles[Index];
end;

function TCustomButtonTrackBar32.GetButtonStyleName(Index: integer): string;
begin
  Result := FButtonStyles[Index].ClassName;
end;

function TCustomButtonTrackBar32.IsButtonStyleNameStored(const Index: Integer): boolean;
begin
  Result := (GetButtonStyle(Index) <> DefaultButtonStyle);
end;

procedure TCustomButtonTrackBar32.SetButton(Index: integer; const Value: TTrackBarButtonStyle);
begin
  BeginUpdate;
  try
    if (Value = nil) then
      SetButtonStyle(Index, nil)
    else
    if (FButtons[Index].ClassType <> Value.ClassType) then
      SetButtonStyle(Index, TTrackBarButtonStyleClass(Value.ClassType));

    if (Value <> nil) then
      FButtons[Index].Assign(Value);

    Changed;
  finally
    EndUpdate;
  end;
end;

procedure TCustomButtonTrackBar32.SetButtonStyle(Index: integer; Value: TTrackBarButtonStyleClass);
begin
  if (Value = FButtonStyles[Index]) and (Value <> nil) then
    exit;

  BeginUpdate;
  try

    if (FButtons[Index] <> nil) then
    begin
      FButtons[Index].Free;
      FButtons[Index] := nil;
    end;

    if (Value = nil) then
      Value := DefaultButtonStyle;

    FButtonStyles[Index] := Value;
    FButtons[Index] := FButtonStyles[Index].Create(Self);

    InvalidatePaintInfo(TTrackBarPaintInfoState.ButtonRects);

    Changed;

    // Calling AdjustBounds has no effect since we're inside BeginUpdate/EndUpdate
    DoAdjustBounds;

  finally
    EndUpdate;
  end;
end;

procedure TCustomButtonTrackBar32.SetButtonStyleName(Index: integer; const Value: string);
begin
  SetButtonStyle(Index, TTrackBarButtonStyle.ButtonStyles.Find(Value));
end;


//------------------------------------------------------------------------------
//
//      TTrackBar32
//
//------------------------------------------------------------------------------
constructor TTrackBar32.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FHotStepper := -1;
  FPressedStepper := -1;
  FStepperStyle := DefaultStepperStyle;
  FSteppers := FStepperStyle.Create(Self);
end;

destructor TTrackBar32.Destroy;
begin
  FStepperTimer.Free;
  FSteppers.Free;

  inherited Destroy;
end;

function TTrackBar32.DefaultStepperStyle: TTrackBarStepperStyleClass;
begin
  Result := TTrackBarStepperStyleSimple;
end;

procedure TTrackBar32.Loaded;
begin
  inherited;

  if (FSteppers <> nil) then
    FSteppers.ApplyAutoSize;
end;

procedure TTrackBar32.DoChangeScale(Multiplier, Divider: Integer);
begin
  inherited;

  if (FSteppers <> nil) then
    FSteppers.ScaleForPPI(Divider, Multiplier);
end;

function TTrackBar32.GetElementSize: TElementSize;
begin
  Result := inherited GetElementSize;

  if (FSteppers <> nil) then
    Result := TElementSize.Max(Result, FSteppers.GetElementSize);
end;

procedure TTrackBar32.SetSteppers(const Value: TTrackBarStepperStyle);
begin
  BeginUpdate;
  try
    if (Value = nil) then
      SetStepperStyle(nil)
    else
    if (FSteppers.ClassType <> Value.ClassType) then
      SetStepperStyle(TTrackBarStepperStyleClass(Value.ClassType));

    if (Value <> nil) then
      FSteppers.Assign(Value);

    Changed;
    InvalidatePaintInfo(TTrackBarPaintInfoState.Steppers);
  finally
    EndUpdate;
  end;
end;

procedure TTrackBar32.SetStepperStyle(Value: TTrackBarStepperStyleClass);
var
  WasVisible: boolean;
  OldLayout: TTrackBarStepperLayout;
  OldAction: TTrackBarStepperAction;
  OldAutoDisable: boolean;
  OldMargin: integer;
begin
  if (Value = nil) then
    Value := DefaultStepperStyle;

  if (Value = FStepperStyle) then
    exit;

  BeginUpdate;
  try
    if (FSteppers <> nil) then
    begin
      // Preserve common stepper behavior properties across style switches
      WasVisible := FSteppers.Visible;
      OldLayout := FSteppers.Layout;
      OldAction := FSteppers.Action;
      OldAutoDisable := FSteppers.AutoDisable;
      OldMargin := FSteppers.Margin;

      FSteppers.Free;
      FSteppers := nil;
    end else
    begin
      WasVisible := False;
      OldLayout := TTrackBarStepperLayout.Ends;
      OldAction := TTrackBarStepperAction.SmallChange;
      OldAutoDisable := True;
      OldMargin := 4;
    end;

    FStepperStyle := Value;
    FSteppers := FStepperStyle.Create(Self);
    FSteppers.Visible := WasVisible;
    FSteppers.Layout := OldLayout;
    FSteppers.Action := OldAction;
    FSteppers.AutoDisable := OldAutoDisable;
    FSteppers.Margin := OldMargin;

    Changed;
    InvalidatePaintInfo(TTrackBarPaintInfoState.Track);
    InvalidatePaintInfo(TTrackBarPaintInfoState.Steppers);
  finally
    EndUpdate;
  end;

  AdjustBounds;
end;

function TTrackBar32.GetStepperStyleName: string;
begin
  Result := FStepperStyle.ClassName;
end;

procedure TTrackBar32.SetStepperStyleName(const Value: string);
begin
  StepperStyle := TTrackBarStepperStyle.StepperStyles.Find(Value);
end;

function TTrackBar32.IsStepperStyleNameStored: Boolean;
begin
  Result := (FStepperStyle <> DefaultStepperStyle);
end;

function TTrackBar32.IsStepperRoleEnabled(ARole: TTrackBarStepperRole): boolean;
begin
  Result := Enabled and (FSteppers <> nil) and FSteppers.Visible and FSteppers.Enabled;
  if (not Result) then
    exit;

  if (FSteppers.AutoDisable) then
  begin
    case ARole of
      TTrackBarStepperRole.Decrement:
        Result := (Position > PositionMin);

      TTrackBarStepperRole.Increment:
        Result := (Position < PositionMax);
    end;
  end;
end;

procedure TTrackBar32.SetHotStepper(Index: integer);
begin
  if (Index = FHotStepper) then
    exit;

  FHotStepper := Index;
  Invalidate;
end;

procedure TTrackBar32.StartStepperTimer(Interval: integer);
begin
  if (FStepperTimer = nil) then
  begin
    FStepperTimer := TTimer.Create(nil);
    FStepperTimer.OnTimer := StepperTimerHandler;
  end;
  FStepperTimer.Interval := Max(1, Interval);
  FStepperTimer.Enabled := True;
end;

procedure TTrackBar32.StopStepperTimer;
begin
  if (FStepperTimer <> nil) then
    FStepperTimer.Enabled := False;
end;

procedure TTrackBar32.StepperTimerHandler(Sender: TObject);
var
  Role: TTrackBarStepperRole;
begin
  if (FPressedStepper = -1) or (not FPressedStepperInside) then
  begin
    StopStepperTimer;
    exit;
  end;

  Role := TTrackBarStepperRole(FPressedStepper);
  if (not IsStepperRoleEnabled(Role)) then
  begin
    StopStepperTimer;
    Invalidate;
    exit;
  end;

  // Switch from initial delay to steady repeat interval
  if (FStepperTimer <> nil) and (FStepperTimer.Interval <> Cardinal(Max(1, StepperRepeatInterval))) then
    FStepperTimer.Interval := Cardinal(Max(1, StepperRepeatInterval));

  DoStepperStep(Role, FStepperShift);

  if (not IsStepperRoleEnabled(Role)) then
  begin
    StopStepperTimer;
    Invalidate;
  end;
end;

procedure TTrackBar32.DoStepperStep(ARole: TTrackBarStepperRole; Shift: TShiftState);
var
  Handled: boolean;
  EffectiveAction: TTrackBarStepperAction;
  Direction: integer;
  NewPosition: integer;
begin
  Handled := False;
  if (Assigned(FOnStepperClick)) then
    FOnStepperClick(Self, ARole, Handled);

  if (Handled) then
    exit;

  if (ssCtrl in Shift) then
    EffectiveAction := TTrackBarStepperAction.Extremes
  else
  if (ssShift in Shift) then
  begin
    // Shift+click performs the opposite change action from Action
    case FSteppers.Action of
      TTrackBarStepperAction.SmallChange:
        EffectiveAction := TTrackBarStepperAction.LargeChange;

      TTrackBarStepperAction.LargeChange:
        EffectiveAction := TTrackBarStepperAction.SmallChange;

    else
      EffectiveAction := TTrackBarStepperAction.SmallChange;
    end;
  end else
    EffectiveAction := FSteppers.Action;

  if (ARole = TTrackBarStepperRole.Decrement) then
    Direction := -1
  else
    Direction := 1;

  case EffectiveAction of
    TTrackBarStepperAction.SmallChange:
      NewPosition := Position + Direction * SmallChange;

    TTrackBarStepperAction.LargeChange:
      NewPosition := Position + Direction * LargeChange;

    TTrackBarStepperAction.Extremes:
      if (ARole = TTrackBarStepperRole.Decrement) then
        NewPosition := PositionMin
      else
        NewPosition := PositionMax;
  else
    NewPosition := Position;
  end;

  Position := NewPosition;
  DisplayToolTip;
end;

procedure TTrackBar32.GetStepperInsets(var NearInset, FarInset: integer);
begin
  if (FSteppers <> nil) then
    FSteppers.GetInsets(NearInset, FarInset)
  else
  begin
    NearInset := 0;
    FarInset := 0;
  end;
end;

procedure TTrackBar32.UpdateSteppersMetrics(var APaintInfo: TTrackBarPaintInfo);
begin
  if (FSteppers <> nil) then
    FSteppers.UpdatePaintInfo(APaintInfo)
  else
    inherited;
end;

procedure TTrackBar32.PaintSteppers;
var
  Role: TTrackBarStepperRole;
  PaintData: TTrackBarStepperPaintData;
begin
  if (FSteppers = nil) or (not FSteppers.Visible) then
    exit;

  UpdatePaintInfo(TTrackBarPaintInfoState.Steppers);

  for Role := Low(TTrackBarStepperRole) to High(TTrackBarStepperRole) do
  begin
    PaintData.Role := Role;
    PaintData.BoundsRect := FPaintInfo.StepperRects[Role];
    PaintData.State := [];

    if (IsStepperRoleEnabled(Role)) then
    begin
      if (Focused) then
        Include(PaintData.State, TTrackBarItemState.Focused);

      if (FHotStepper = Ord(Role)) then
        Include(PaintData.State, TTrackBarItemState.Hot);

      if (FPressedStepper = Ord(Role)) and (FPressedStepperInside) then
        Include(PaintData.State, TTrackBarItemState.Pressed);
    end else
      Include(PaintData.State, TTrackBarItemState.Disabled);

    FSteppers.Paint(Buffer, PaintData);
  end;
end;

function TTrackBar32.HitTestStepper(const APoint: TPoint; var ARole: TTrackBarStepperRole; var AEnabled: boolean): boolean;
var
  Role: TTrackBarStepperRole;
begin
  Result := False;
  AEnabled := False;

  if (FSteppers = nil) or (not FSteppers.Visible) then
    exit;

  UpdatePaintInfo(TTrackBarPaintInfoState.Steppers);

  for Role := Low(TTrackBarStepperRole) to High(TTrackBarStepperRole) do
  begin
    if (GR32.PtInRect(FPaintInfo.StepperRects[Role], APoint)) then
    begin
      ARole := Role;
      AEnabled := IsStepperRoleEnabled(Role);
      Result := True;
      exit;
    end;
  end;
end;

function TTrackBar32.GetStepperCursor(ARole: TTrackBarStepperRole): TCursor;
begin
  if (FSteppers <> nil) and (IsStepperRoleEnabled(ARole)) then
    Result := FSteppers.Cursor
  else
    Result := inherited;
end;

procedure TTrackBar32.StepperMouseDown(ARole: TTrackBarStepperRole; Shift: TShiftState);
begin
  if (not IsStepperRoleEnabled(ARole)) then
    exit;

  if (CanFocus) and (TabStop) and (not Focused) then
    SetFocus;

  FPressedStepper := Ord(ARole);
  FPressedStepperInside := True;
  FStepperShift := Shift;
  FHotStepper := Ord(ARole);

  BeginTracking;
  Invalidate;

  // Step immediately on mouse down for crisp responsiveness
  DoStepperStep(ARole, Shift);

  // Start auto-repeat timer unless this is a single-shot Extremes jump or we hit the limit
  if (IsStepperRoleEnabled(ARole)) and
    (not (ssCtrl in Shift)) and
    ((FSteppers.Action <> TTrackBarStepperAction.Extremes) or (ssShift in Shift)) then
    StartStepperTimer(StepperRepeatDelay);
end;

function TTrackBar32.StepperMouseMove(Shift: TShiftState; X, Y: Integer): boolean;
var
  Role: TTrackBarStepperRole;
  RoleEnabled: boolean;
  Inside: boolean;
begin
  if (FPressedStepper <> -1) then
  begin
    Result := True;
    FStepperShift := Shift;

    UpdatePaintInfo(TTrackBarPaintInfoState.Steppers);
    Role := TTrackBarStepperRole(FPressedStepper);
    Inside := IsStepperRoleEnabled(Role) and
      GR32.PtInRect(FPaintInfo.StepperRects[Role], GR32.Point(X, Y));

    if (Inside <> FPressedStepperInside) then
    begin
      FPressedStepperInside := Inside;
      if (Inside) then
      begin
        if (not (ssCtrl in Shift)) and
          ((FSteppers.Action <> TTrackBarStepperAction.Extremes) or (ssShift in Shift)) then
          StartStepperTimer(StepperRepeatInterval);
      end else
        StopStepperTimer;

      Invalidate;
    end;
    exit;
  end;

  Result := False;

  if (Tracking) then
  begin
    SetHotStepper(-1);
    exit;
  end;

  if (HitTestStepper(GR32.Point(X, Y), Role, RoleEnabled)) and (RoleEnabled) then
    SetHotStepper(Ord(Role))
  else
    SetHotStepper(-1);
end;

function TTrackBar32.StepperMouseUp(Shift: TShiftState; X, Y: Integer): boolean;
var
  Role: TTrackBarStepperRole;
  RoleEnabled: boolean;
begin
  if (FPressedStepper = -1) then
    Exit(False);

  Result := True;
  StopStepperTimer;
  FPressedStepper := -1;
  FPressedStepperInside := False;

  // Refresh hot state for the current cursor position
  if (HitTestStepper(GR32.Point(X, Y), Role, RoleEnabled)) and (RoleEnabled) then
    FHotStepper := Ord(Role)
  else
    FHotStepper := -1;

  Invalidate;
end;

procedure TTrackBar32.StepperMouseLeave;
begin
  SetHotStepper(-1);
end;

procedure TTrackBar32.StepperCancelTracking;
begin
  if (FPressedStepper <> -1) then
  begin
    StopStepperTimer;
    FPressedStepper := -1;
    FPressedStepperInside := False;
    Invalidate;
  end;
end;

function TTrackBar32.GetButtonCount: integer;
begin
  Result := 1;
end;

function TTrackBar32.GetCaptionsClass: TTrackBarCaptionsClass;
begin
  Result := TTrackBarCaptions;
end;

function TTrackBar32.GetPosition: integer;
begin
  Result := inherited GetPosition(0);
end;

function TTrackBar32.GetValue: Double;
begin
  Result := inherited GetValue(0);
end;

procedure TTrackBar32.SetPosition(AValue: integer);
begin
  inherited SetPosition(0, AValue);
end;

procedure TTrackBar32.SetValue(AValue: Double);
begin
  inherited SetValue(0, AValue);
end;

{ TTrackBarCaptions }

function TTrackBarCaptions.GetDefaultDisplayFormats: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings;
begin
  Result := DefaultFormatStrings;
end;


//------------------------------------------------------------------------------
//
//      TRangeBar32
//
//------------------------------------------------------------------------------
constructor TRangeBar32.Create(AOwner: TComponent);
begin
  inherited;

  FButtonSpace := DefaultButtonSpace;

  // Use some sensible defaults so the user has something nice to look at
  TTrackBarButtonStyleArrow(ButtonLow).Direction := TArrowDirection.DownRight;
  TTrackBarButtonStyleArrow(ButtonHigh).Direction := TArrowDirection.UpLeft;
  PositionHigh := 75;
  PositionLow := 25;
end;

function TRangeBar32.DefaultButtonStyle: TTrackBarButtonStyleClass;
begin
  Result := TTrackBarButtonStyleArrow;
end;

procedure TRangeBar32.DoChangeScale(Multiplier, Divider: Integer);
begin
  inherited;
  ButtonSpace := MulDiv(ButtonSpace, Multiplier, Divider);
end;

function TRangeBar32.GetButtonCount: integer;
begin
  Result := 2;
end;

function TRangeBar32.GetButtonSpace: integer;
begin
  Result := FButtonSpace;
end;

function TRangeBar32.GetCaptionsClass: TTrackBarCaptionsClass;
begin
  Result := TRangeBarCaptions;
end;

procedure TRangeBar32.GetTrackRectForButton(Index: integer; var APaintInfo: TTrackBarPaintInfo; var ARect: TRect);
var
  ButtonSize: TSize;
  OtherButton: TTrackBarButtonStyle;
begin
  inherited;

  OtherButton := Buttons[1 - Index];

  if (Reverse) then
    Index := -Index + 1; // 0 <-> 1

  // Adjust each button's track size to take the other button into
  // account so the buttons doesn't overlap.
  // Note that we aren't adjusting the physical (visible) track; We are
  // adjusting the logical track that maps onto the physical track.

  case Index of
    0:
      begin
        ButtonSize := OtherButton.ActualButtonSize;
        if (FOrientation = TTrackBarOrientation.Horizontal) then
          Dec(ARect.Right, ButtonSize.cx + FButtonSpace)
        else
          Dec(ARect.Bottom, ButtonSize.cy + FButtonSpace)
      end;

    1:
      begin
        ButtonSize := OtherButton.ActualButtonSize;
        if (FOrientation = TTrackBarOrientation.Horizontal) then
          Inc(ARect.Left, ButtonSize.cx + FButtonSpace)
        else
          Inc(ARect.Top, ButtonSize.cy + FButtonSpace);
      end;
  end;
end;

function TRangeBar32.SanitizePosition(Index: integer; const Value: Double): integer;
begin
  Result := inherited SanitizePosition(Index, Value);

  case Index of
    0: Result := EnsureRange(Result, PositionMin, Positions[1]);
    1: Result := EnsureRange(Result, Positions[0], PositionMax);
  end;
end;

procedure TRangeBar32.SetButtonSpace(Value: integer);
begin
  if (Value < 0) then
    Value := 0;
  if (FButtonSpace = Value) then
    exit;

  FButtonSpace := Value;

  InvalidatePaintInfo(TTrackBarPaintInfoState.ButtonTracks);
  InvalidatePaintInfo(TTrackBarPaintInfoState.Ticks);
  Invalidate;
end;

{ TRangeBarCaptions }

function TRangeBarCaptions.GetDefaultDisplayFormats: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings;
begin
  Result := DefaultFormatStrings;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarElement
//
//------------------------------------------------------------------------------
constructor TTrackBarElement.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create;

  FTrackBar := ATrackbar;
  FTrackBar.AddElement(Self);

  FVisible := True;
  FOrientation := TTrackBarElementOrientation.Parallel;
end;

destructor TTrackBarElement.Destroy;
begin
  FTrackBar.RemoveElement(Self);

  inherited;
end;

procedure TTrackBarElement.Changed(ADimensionsChanged: boolean);
begin
  if (ADimensionsChanged) then
    InvalidatePaintInfo(TTrackBarPaintInfoState.ElementSize);

  inherited Changed;
end;

procedure TTrackBarElement.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    if (Source is TTrackBarElement) then
    begin
      Visible := TTrackBarElement(Source).Visible;
      Orientation := TTrackBarElement(Source).Orientation;
    end else
      inherited;
  finally
    EndUpdate;
  end;
end;

function TTrackBarElement.ApplyAutoSize: boolean;
begin
  Result := False;
end;

procedure TTrackBarElement.DoChanged;
begin
  inherited;
  FTrackBar.ElementChanged(Self);
end;

function TTrackBarElement.ResolveRelativeOrientation(AElementOrientation: TTrackBarElementOrientation): TTrackBarOrientation;
const
  Perpendicular: array[TTrackBarOrientation] of TTrackBarOrientation = (TTrackBarOrientation.Vertical, TTrackBarOrientation.Horizontal); // Just the reverse
begin
  case AElementOrientation of
    TTrackBarElementOrientation.Parallel:
      Result := Trackbar.Orientation;

    TTrackBarElementOrientation.Perpendicular:
      Result := Perpendicular[Trackbar.Orientation];

    TTrackBarElementOrientation.Horizontal:
      Result := TTrackBarOrientation.Horizontal;

    TTrackBarElementOrientation.Vertical:
      Result := TTrackBarOrientation.Vertical;
  else
    Result := TTrackBarOrientation.Horizontal;
  end;
end;

function TTrackBarElement.GetActualOrientation: TTrackBarOrientation;
begin
  Result := ResolveRelativeOrientation(FOrientation);
end;

function TTrackBarElement.GetElementSize: TElementSize;
begin
  Result := Default(TElementSize);
end;

function TTrackBarElement.GetOwner: TPersistent;
begin
  Result := FTrackBar;
end;

function TTrackBarElement.GetVisible: boolean;
begin
  Result := FVisible;
end;

procedure TTrackBarElement.InvalidatePaintInfo(PaintInfoState: TTrackBarPaintInfoState);
begin
  if (FInvalidatingPaintInfo) then
    exit;
  FInvalidatingPaintInfo := True;

  TrackBar.InvalidatePaintInfo(PaintInfoState);

  FInvalidatingPaintInfo := False;
end;

procedure TTrackBarElement.InvalidatePaintInfos(PaintInfoStates: TTrackBarPaintInfoStates);
var
  PaintInfoState: TTrackBarPaintInfoState;
begin
  if (FInvalidatingPaintInfo) then
    exit;
  FInvalidatingPaintInfo := True;

  for PaintInfoState in PaintInfoStates do
    TrackBar.InvalidatePaintInfo(PaintInfoState);

  FInvalidatingPaintInfo := False;
end;

procedure TTrackBarElement.PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState);
begin
end;

procedure TTrackBarElement.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
end;

procedure TTrackBarElement.SetOrientation(const Value: TTrackBarElementOrientation);
var
  OldOrientation, NewOrientation: TTrackBarOrientation;
begin
  if (FOrientation = Value) then
    exit;

  OldOrientation := ActualOrientation;

  FOrientation := Value;

  NewOrientation := ActualOrientation;

  Changed(OldOrientation <> NewOrientation);
end;

procedure TTrackBarElement.SetVisible(const Value: boolean);
begin
  if (FVisible = Value) then
    exit;

  FVisible := Value;

  // TODO : Delegate DimensionsChanged decision to sub-class?
  Changed(True);
end;

procedure TTrackBarElement.UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo);
begin
end;


//------------------------------------------------------------------------------
//
//      TTrackBarElementWithDisplayFormat
//
//------------------------------------------------------------------------------
constructor TTrackBarElementWithDisplayFormat.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;

  FDisplayFormat := TTrackBarDisplayFormat.Position;
  FFormatString := '';
end;

procedure TTrackBarElementWithDisplayFormat.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarElementWithDisplayFormat) then
    begin
      DisplayFormat := TTrackBarElementWithDisplayFormat(Source).DisplayFormat;
      FFormatString := TTrackBarElementWithDisplayFormat(Source).FFormatString;
    end;
  finally
    EndUpdate;
  end;
end;

function TTrackBarElementWithDisplayFormat.GetFormatString: string;
begin
  if (FDisplayFormat in [TTrackBarDisplayFormat.Text, TTrackBarDisplayFormat.Custom]) then
    Result := FFormatString
  else
    Result := DefaultDisplayFormats[FDisplayFormat];
end;

function TTrackBarElementWithDisplayFormat.IsFormatStringStored: Boolean;
begin
  Result := (GetFormatString <> DefaultDisplayFormats[FDisplayFormat]);
end;

function TTrackBarElementWithDisplayFormat.DoResolveFormatString(const FormatString: string; MaxTicks: integer): string;
var
  NiceScale: TNiceScale;
  s: string;
begin
  NiceScale := TNiceScale.New(TrackBar.ValueMin, TrackBar.ValueMax, MaxTicks);

  s := Format('.%d', [NiceScale.Decimals]);
  Result := StringReplace(FormatString, '.*', s, [rfReplaceAll]);
end;

function TTrackBarElementWithDisplayFormat.ResolveFormatString(MaxTicks: integer): string;
begin
  Result := FormatString;

  if (FDisplayFormat <> TTrackBarDisplayFormat.Text) then
  begin
    // Handle default number of decimals for Value
    // Format() is unable to handle positional parameters for the precision parameter
    // so we have to handle that externally.
    if (Pos('.*', Result) > 0) then
      Result := DoResolveFormatString(Result, MaxTicks);
  end;
end;

procedure TTrackBarElementWithDisplayFormat.SetDisplayFormat(const Value: TTrackBarDisplayFormat);
begin
  if (FDisplayFormat = Value) then
    exit;

  FDisplayFormat := Value;

  Changed(True);
end;

procedure TTrackBarElementWithDisplayFormat.SetFormatString(const Value: string);
begin
  if (FFormatString = Value) then
    exit;

  FFormatString := Value;

  if (FDisplayFormat in [TTrackBarDisplayFormat.Position, TTrackBarDisplayFormat.Value]) and (FFormatString <> GetFormatString) then
    FDisplayFormat := TTrackBarDisplayFormat.Custom;

  Changed(True);
end;


//------------------------------------------------------------------------------
//
//      TTrackBarTrackStyle
//
//------------------------------------------------------------------------------
constructor TTrackBarTrackStyle.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create(ATrackbar);

  FBorderStyle := TTrackBarBorderStyle.Bevel;
  FColor := clDefault32;
  FSelectionColor := clDefault32;
  FShowSelection := True;
  FSize := DefaultSize;
  FCursor := crHandPoint;
end;

class destructor TTrackBarTrackStyle.Destroy;
begin
  FTrackStyles.Free;
end;

procedure TTrackBarTrackStyle.Changed(ADimensionsChanged: boolean);
begin
  if (ADimensionsChanged) then
    TrackBar.InvalidatePaintInfo(TTrackBarPaintInfoState.Track);

  inherited;
end;

class procedure TTrackBarTrackStyle.RegisterTrackStyle(ATrackStyle: TTrackBarTrackStyleClass);
begin
  if (FTrackStyles = nil) then
    FTrackStyles := TTrackBarTrackStyleList.Create;
  if (FTrackStyles.IndexOf(ATrackStyle) = -1) then
    FTrackStyles.Add(ATrackStyle);
end;

class procedure TTrackBarTrackStyle.UnregisterTrackStyle(ATrackStyle: TTrackBarTrackStyleClass);
begin
  if (FTrackStyles <> nil) then
    FTrackStyles.Remove(ATrackStyle);
end;

class function TTrackBarTrackStyle.StyleName: string;
const
  sCommonPrefix = 'TTrackBarTrackStyle';
begin
  if StartsText(sCommonPrefix, ClassName) then
    Result := Copy(ClassName, 1+Length(sCommonPrefix), MaxInt)
  else
    Result := ClassName;
end;

procedure TTrackBarTrackStyle.UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo);
var
  FirstButton, LastButton: TTrackBarButtonStyle;
  FirstButtonSize, LastButtonSize: TSize;
//  TicksSize, LabelsSize, CaptionsSize: TRect;
  TrackSize, HalfTrackSize: integer;
  Center: integer;
  NearInset, FarInset: integer;
begin
  inherited;

  TrackBar.UpdatePaintInfo(TTrackBarPaintInfoState.ElementSize);
  TrackBar.UpdatePaintInfo(TTrackBarPaintInfoState.ClientRect);

  (*
     +-------------------------------------------+
     |                                           |
     |     |       |       |       |       |     |
     |     |     +----+    |       |       |     |
     |     +-----| :: |--------------------+     |
     |     |#####| :: |####################|     |
     |     +-----| :: |--------------------+     |
     |           +----+                          |
     +-------------------------------------------+
  *)

  FirstButton := TrackBar.GetFirstButton;
  LastButton := TrackBar.GetLastButton;

  FirstButtonSize := FirstButton.ActualButtonSize;
  LastButtonSize := LastButton.ActualButtonSize;

  TrackBar.GetStepperInsets(NearInset, FarInset);

(*
  TrackBar.Ticks.GetSizes(TicksSize);
  TrackBar.Labels.GetSizes(LabelsSize);
  TrackBar.Captions.GetSizes(CaptionsSize);
*)

  PaintInfo.TrackRect := PaintInfo.ClientRect;

  if (Visible) then
    TrackSize := FSize
  else
    TrackSize := 0;

  HalfTrackSize := TrackSize div 2;

  if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
  begin
    // Position track relative to element origin
    if (TrackBar.AutoSize) or (TrackBar.Align in [alNone, alLeft, alRight]) then
    begin
      Inc(PaintInfo.TrackRect.Top, PaintInfo.ElementSize.Above);
      Dec(PaintInfo.TrackRect.Bottom, PaintInfo.ElementSize.Below);
      Center := (PaintInfo.TrackRect.Top + PaintInfo.TrackRect.Bottom) div 2;
      PaintInfo.TrackRect.Top := Center - HalfTrackSize;
    end else
    begin
      case TrackBar.Align of
        alTop:
          Inc(PaintInfo.TrackRect.Top, PaintInfo.ElementSize.Above - HalfTrackSize);

        alBottom:
          PaintInfo.TrackRect.Top := PaintInfo.TrackRect.Bottom - PaintInfo.ElementSize.Below - HalfTrackSize;
      end;
    end;
    PaintInfo.TrackRect.Bottom := PaintInfo.TrackRect.Top + TrackSize;

    // Reserve space for optional stepper buttons at the ends of the control
    Inc(PaintInfo.TrackRect.Left, NearInset);
    Dec(PaintInfo.TrackRect.Right, FarInset);

    // Track starts at center of first button, in its min position, and ends at
    // center of last button, in max position.
    Inc(PaintInfo.TrackRect.Left, FirstButtonSize.cx div 2);
    Dec(PaintInfo.TrackRect.Right, {LastButtonSize.cx -} LastButtonSize.cx div 2);
    if (PaintInfo.TrackRect.Right < PaintInfo.TrackRect.Left) then
      PaintInfo.TrackRect.Right := PaintInfo.TrackRect.Left;
  end else
  begin
    if (TrackBar.AutoSize) or (TrackBar.Align in [alNone, alTop, alBottom]) then
    begin
      Inc(PaintInfo.TrackRect.Left, PaintInfo.ElementSize.Above);
      Dec(PaintInfo.TrackRect.Right, PaintInfo.ElementSize.Below);
      Center := (PaintInfo.TrackRect.Left + PaintInfo.TrackRect.Right) div 2;
      PaintInfo.TrackRect.Left := Center - HalfTrackSize;
    end else
    begin
      case TrackBar.Align of
        alLeft:
          Inc(PaintInfo.TrackRect.Left, PaintInfo.ElementSize.Above - HalfTrackSize);

        alRight:
          PaintInfo.TrackRect.Left := PaintInfo.TrackRect.Right - PaintInfo.ElementSize.Below - HalfTrackSize;
      end;
    end;
    PaintInfo.TrackRect.Right := PaintInfo.TrackRect.Left + TrackSize;

    // Reserve space for optional stepper buttons at the ends of the control
    Inc(PaintInfo.TrackRect.Top, NearInset);
    Dec(PaintInfo.TrackRect.Bottom, FarInset);

    // Track starts at center of first button, in its min position, and ends at
    // center of last button, in max position.
    Inc(PaintInfo.TrackRect.Top, FirstButtonSize.cy div 2);
    Dec(PaintInfo.TrackRect.Bottom, {LastButtonSize.cy -} LastButtonSize.cy div 2);
    if (PaintInfo.TrackRect.Bottom < PaintInfo.TrackRect.Top) then
      PaintInfo.TrackRect.Bottom := PaintInfo.TrackRect.Top;
  end;

  Include(PaintInfo.Valid, TTrackBarPaintInfoState.Track);
end;

function TTrackBarTrackStyle.GetColor: TColor32;
begin
  Result := FColor;
end;

function TTrackBarTrackStyle.GetElementSize: TElementSize;
begin
  Result := Default(TElementSize);

  if (not Visible) then
    exit;

  Result.Above := Size div 2;
  Result.Below := Size - Result.Above;
end;

procedure TTrackBarTrackStyle.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarTrackStyle) then
    begin
      BorderStyle := TTrackBarTrackStyle(Source).BorderStyle;
      Color := TTrackBarTrackStyle(Source).Color;
      SelectionColor := TTrackBarTrackStyle(Source).SelectionColor;
      ShowSelection := TTrackBarTrackStyle(Source).ShowSelection;
      Size := TTrackBarTrackStyle(Source).Size;
      Cursor := TTrackBarTrackStyle(Source).Cursor;
      OnPaint := TTrackBarTrackStyle(Source).OnPaint;
    end;
  finally
    EndUpdate;
  end;
end;

function TTrackBarTrackStyle.DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarTrackPaintData): boolean;
begin
  Result := False;
  if (Assigned(FPaintHandler)) then
    FPaintHandler(Self, Buffer, APaintData, Result);
end;

procedure TTrackBarTrackStyle.Paint(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTrackPaintData);
begin
  if (not FVisible) then
    exit;

  if (APaintInfo.TrackRect.Width < 0) or (APaintInfo.TrackRect.Height < 0) then
    exit;

  APaintData.TrackColors.ColorFill := FColor;
  APaintData.TrackColors.ColorHighlight := clDefault32;
  APaintData.TrackColors.ColorShadow := clDefault32;

  // Note that we paint on the rectangle edge; A 1x1 rect is a TRect with Width=Height=0
  APaintData.TrackRect := APaintInfo.TrackRect;

  if (DoPaint(Buffer, APaintData)) then
    exit;

  PaintBorder(Buffer, APaintInfo, APaintData);
  PaintFill(Buffer, APaintInfo, APaintData);
end;

procedure TTrackBarTrackStyle.PaintBorder(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTrackPaintData);

  procedure BevelRect(ARect: TRect; ColorShadow, ColorHighlight: TColor32);
  begin
    Dec(ARect.Bottom);
    Dec(ARect.Right);
    Buffer.HorzLineS(ARect.Left, ARect.Top, ARect.Right, ColorShadow);

    if ARect.Bottom > ARect.Top then
      Buffer.HorzLineS(ARect.Left, ARect.Bottom, ARect.Right, ColorHighlight);

    if ARect.Height > 1 then
    begin
      Buffer.VertLineS(ARect.Left, ARect.Top + 1, ARect.Bottom - 1, ColorShadow);

      if ARect.Right > ARect.Left then
        Buffer.VertLineS(ARect.Right, ARect.Top + 1, ARect.Bottom - 1, ColorHighlight);
    end;
  end;

  procedure FlatRect(ARect: TRect; Color: TColor32);
  begin
    Buffer.FrameRectS(ARect, Color);
  end;

begin
  if (FBorderStyle = TTrackBarBorderStyle.None) then
    exit;

  // Fill is more important than border, so leave at least 1 pixel for fill.
  // This means that we do not paint the border unless there's 3 or more pixels.
  if (APaintData.TrackRect.Height < 3) or (APaintData.TrackRect.Width < 3) then
    exit;

  case FBorderStyle of
    TTrackBarBorderStyle.Flat:
      begin
        APaintData.TrackColors.ColorHighlight := FTrackBar.GetItemColor(TColorSchemeElement.TrackFlat, APaintInfo.State, APaintData.TrackColors.ColorHighlight);
        APaintData.TrackColors.ColorShadow := APaintData.TrackColors.ColorHighlight;
      end;

    TTrackBarBorderStyle.Bevel:
      begin
        APaintData.TrackColors.ColorHighlight := FTrackBar.GetItemColor(TColorSchemeElement.TrackHighlight, APaintInfo.State, APaintData.TrackColors.ColorHighlight);
        APaintData.TrackColors.ColorShadow := FTrackBar.GetItemColor(TColorSchemeElement.TrackShadow, APaintInfo.State, APaintData.TrackColors.ColorShadow);
      end;

    TTrackBarBorderStyle.Themed:
      begin
        APaintData.TrackColors.ColorHighlight := FTrackBar.GetItemColor(TColorSchemeElement.TrackThemeHighlight, APaintInfo.State, APaintData.TrackColors.ColorHighlight);
        APaintData.TrackColors.ColorShadow := FTrackBar.GetItemColor(TColorSchemeElement.TrackThemeShadow, APaintInfo.State, APaintData.TrackColors.ColorShadow);
      end;
  else
    exit;
  end;

  if (APaintData.TrackColors.ColorHighlight <> APaintData.TrackColors.ColorShadow) then
    BevelRect(APaintData.TrackRect, APaintData.TrackColors.ColorShadow, APaintData.TrackColors.ColorHighlight)
  else
    FlatRect(APaintData.TrackRect, APaintData.TrackColors.ColorHighlight);

  // Adjust rect for fill
  GR32.InflateRect(APaintData.TrackRect, -1, -1);
end;

procedure TTrackBarTrackStyle.PaintFill(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTrackPaintData);
var
  Color: TColor32;
begin
  if (APaintData.TrackRect.Height <= 0) or (APaintData.TrackRect.Width <= 0) then
    exit;

  Color := FTrackBar.GetItemColor(TColorSchemeElement.Track, APaintInfo.State, APaintData.TrackColors.ColorFill);
  if (TColor32Entry(Color).A <> 0) then
    // Note: FillRect doesn't paint the right/bottom edge of the specified rect
    Buffer.FillRectS(APaintData.TrackRect, Color);

  if (FShowSelection) then
    PaintSelection(Buffer, APaintInfo, APaintData);
end;

procedure TTrackBarTrackStyle.PaintSelection(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTrackPaintData);
var
  SelectionRect: TRect;
  SelectionColor: TColor32;
  ButtonCount: integer;
  Center1, Center2: integer;
  FirstRect, LastRect: TRect;
begin
  if (APaintData.TrackRect.Height <= 0) or (APaintData.TrackRect.Width <= 0) then
    exit;

  // Ensure button rects are up to date so we can align the active fill to the thumb center(s)
  FTrackBar.UpdatePaintInfo(TTrackBarPaintInfoState.ButtonRects);
  ButtonCount := Length(FTrackBar.FPaintInfo.ButtonRects);
  if (ButtonCount = 0) then
    exit;

  SelectionColor := FTrackBar.GetItemColor(TColorSchemeElement.TrackFill, APaintInfo.State, FSelectionColor);
  if (TColor32Entry(SelectionColor).A = 0) then
    exit;

  SelectionRect := APaintData.TrackRect;
  FirstRect := FTrackBar.FPaintInfo.ButtonRects[0];

  if (ButtonCount = 1) then
  begin
    // Single-thumb trackbar: fill from min end of track to thumb center
    if (FTrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    begin
      Center1 := (FirstRect.Left + FirstRect.Right) div 2;
      if (FTrackBar.Reverse) then
        SelectionRect.Left := Max(SelectionRect.Left, Min(SelectionRect.Right, Center1))
      else
        SelectionRect.Right := Max(SelectionRect.Left, Min(SelectionRect.Right, Center1));
    end else
    begin
      Center1 := (FirstRect.Top + FirstRect.Bottom) div 2;
      if (FTrackBar.Reverse) then
        SelectionRect.Top := Max(SelectionRect.Top, Min(SelectionRect.Bottom, Center1))
      else
        SelectionRect.Bottom := Max(SelectionRect.Top, Min(SelectionRect.Bottom, Center1));
    end;
  end else
  begin
    // Multi-thumb rangebar: fill between first and last thumb centers
    LastRect := FTrackBar.FPaintInfo.ButtonRects[ButtonCount - 1];
    if (FTrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    begin
      Center1 := (FirstRect.Left + FirstRect.Right) div 2;
      Center2 := (LastRect.Left + LastRect.Right) div 2;
      SelectionRect.Left := Max(SelectionRect.Left, Min(Center1, Center2));
      SelectionRect.Right := Min(SelectionRect.Right, Max(Center1, Center2));
    end else
    begin
      Center1 := (FirstRect.Top + FirstRect.Bottom) div 2;
      Center2 := (LastRect.Top + LastRect.Bottom) div 2;
      SelectionRect.Top := Max(SelectionRect.Top, Min(Center1, Center2));
      SelectionRect.Bottom := Min(SelectionRect.Bottom, Max(Center1, Center2));
    end;
  end;

  if (SelectionRect.Right > SelectionRect.Left) and (SelectionRect.Bottom > SelectionRect.Top) then
    Buffer.FillRectS(SelectionRect, SelectionColor);
end;

procedure TTrackBarTrackStyle.PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState);
begin
  inherited;

  case PaintInfoState of
    TTrackBarPaintInfoState.ElementSize,
    TTrackBarPaintInfoState.ClientRect:
      InvalidatePaintInfo(TTrackBarPaintInfoState.Track);
  end;
end;

procedure TTrackBarTrackStyle.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  Size := MulDiv(FSize, NewPPI, CurrentPPI);
end;

procedure TTrackBarTrackStyle.SetBorderStyle(const Value: TTrackBarBorderStyle);
begin
  if (FBorderStyle = Value) then
    exit;

  FBorderStyle := Value;

  Changed;
end;

procedure TTrackBarTrackStyle.SetColor(const Value: TColor32);
begin
  if (FColor = Value) then
    exit;

  FColor := Value;

  Changed;
end;

procedure TTrackBarTrackStyle.SetSelectionColor(const Value: TColor32);
begin
  if (FSelectionColor = Value) then
    exit;

  FSelectionColor := Value;

  Changed;
end;

procedure TTrackBarTrackStyle.SetShowSelection(const Value: boolean);
begin
  if (FShowSelection = Value) then
    exit;

  FShowSelection := Value;

  Changed;
end;

procedure TTrackBarTrackStyle.SetSize(Value: integer);
begin
  if (Value < 1) then
    Value := 1;

  if (FSize = Value) then
    exit;

  FSize := Value;

  Changed(True);
end;

procedure TTrackBarTrackStyleGradient.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarTrackStyleGradient) then
    begin
      EndColor := TTrackBarTrackStyleGradient(Source).EndColor;
    end;
  finally
    EndUpdate;
  end;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarTrackStyleGradient
//
//------------------------------------------------------------------------------
constructor TTrackBarTrackStyleGradient.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;
  StartColor := clBlack32;
  FEndColor := clWhite32;
end;

destructor TTrackBarTrackStyleGradient.Destroy;
begin
  FFiller.Free;

  inherited;
end;

procedure TTrackBarTrackStyleGradient.PaintFill(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTrackPaintData);
var
  Color1, Color2: TColor32;
  NeedFreshGradient: boolean;
  Disabled: boolean;
begin
  if (APaintData.TrackRect.Height <= 0) or (APaintData.TrackRect.Width <= 0) then
    exit;

  Disabled := (TTrackBarItemState.Disabled in APaintInfo.State);
  NeedFreshGradient := (FFillerReverse <> Trackbar.Reverse) or (FFillerDisabled <> Disabled);

  if (FFiller = nil) then
  begin
    NeedFreshGradient := True;
    FFiller := TLinearGradientPolygonFiller.Create;
  end;

  if (Trackbar.Reverse) then
  begin
    Color1 := EndColor;
    Color2 := StartColor;
  end else
  begin
    Color1 := StartColor;
    Color2 := EndColor;
  end;

  if (Disabled) then
  begin
    Color1 := DimDisabledColor(Color1, Trackbar.GetItemColor(TColorSchemeElement.Default));
    Color2 := DimDisabledColor(Color2, Trackbar.GetItemColor(TColorSchemeElement.Default));
  end;

  if (Trackbar.Orientation = TTrackBarOrientation.Horizontal) then
  begin
    if (NeedFreshGradient) or (FFiller.StartPoint.X <> APaintData.TrackRect.Left) or (FFiller.EndPoint.X <> APaintData.TrackRect.Right) then
      FFiller.SimpleGradientX(APaintData.TrackRect.Left, Color1, APaintData.TrackRect.Right, Color2);
  end else
  begin
    if (NeedFreshGradient) or (FFiller.StartPoint.Y <> APaintData.TrackRect.Top) or (FFiller.EndPoint.Y <> APaintData.TrackRect.Bottom) then
      FFiller.SimpleGradientY(APaintData.TrackRect.Top, Color1, APaintData.TrackRect.Bottom, Color2);
  end;

  FFillerReverse := Trackbar.Reverse;
  FFillerDisabled := Disabled;

  PolygonFS(Buffer, Rectangle(APaintData.TrackRect), FFiller);
end;

procedure TTrackBarTrackStyleGradient.SetColor(const Value: TColor32);
begin
  FreeAndNil(FFiller);
  inherited;
end;

procedure TTrackBarTrackStyleGradient.SetEndColor(const Value: TColor32);
begin
  if (FEndColor = Value) then
    exit;

  FreeAndNil(FFiller);
  FEndColor := Value;

  Changed;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStyle
//
//------------------------------------------------------------------------------
constructor TTrackBarButtonStyle.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create(ATrackbar);

  FCursor := crHandPoint;
  FFocusRect := True;
  FEnabled := True;
end;

class destructor TTrackBarButtonStyle.Destroy;
begin
  FButtonStyles.Free;
end;

class procedure TTrackBarButtonStyle.RegisterButtonStyle(AButtonStyle: TTrackBarButtonStyleClass);
begin
  if (FButtonStyles = nil) then
    FButtonStyles := TTrackBarButtonStyleList.Create;
  if (FButtonStyles.IndexOf(AButtonStyle) = -1) then
    FButtonStyles.Add(AButtonStyle);
end;

class procedure TTrackBarButtonStyle.UnregisterButtonStyle(AButtonStyle: TTrackBarButtonStyleClass);
begin
  if (FButtonStyles <> nil) then
    FButtonStyles.Remove(AButtonStyle);
end;

class function TTrackBarButtonStyle.StyleName: string;
const
  sCommonPrefix = 'TTrackBarButtonStyle';
begin
  if StartsText(sCommonPrefix, ClassName) then
    Result := Copy(ClassName, 1+Length(sCommonPrefix), MaxInt)
  else
    Result := ClassName;
end;

function TTrackBarButtonStyle.GetCenterOffsetX: integer;
begin
  Result := 0;
end;

function TTrackBarButtonStyle.GetCenterOffsetY: integer;
begin
  Result := 0;
end;

function TTrackBarButtonStyle.GetActualButtonSize: TSize;
begin
  Result := ButtonSize;
end;

function TTrackBarButtonStyle.GetButtonSize: TSize;
begin
  Result.cx := Width;
  Result.cy := Height;
end;

function TTrackBarButtonStyle.GetCenterOffset: TPoint;
begin
  Result.X := GetCenterOffsetX;
  Result.Y := GetCenterOffsetY;
end;

function TTrackBarButtonStyle.GetElementSize: TElementSize;
var
  Size: TSize;
  Height: integer;
  Offset: integer;
begin
  Result := Default(TElementSize);

  if (not Visible) then
    exit;

  Size := ActualButtonSize;

  // This reverses the orientation logic in TCustomTrackBarButtonStyleSimple.GetActualButtonSize
  if not((TrackBar.Orientation = ActualOrientation) xor (ActualOrientation = TTrackBarOrientation.Horizontal)) then
    Height := Size.cy
  else
    Height := Size.cx;

  Result.Above := Height div 2;
  Result.Below := Height - Result.Above;


  // Perpendicular offset
  Offset := CenterOffsetY;

  if (Offset <> 0) then
  begin
    Result.Above := Max(0, Result.Above - Offset);
    Result.Below := Max(0, Result.Below + Offset);
  end;
end;

procedure TTrackBarButtonStyle.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarButtonStyle) then
    begin
      Enabled := TTrackBarButtonStyle(Source).Enabled;
      Cursor := TTrackBarButtonStyle(Source).Cursor;
      FocusRect := TTrackBarButtonStyle(Source).FocusRect;
      OnPaint := TTrackBarButtonStyle(Source).OnPaint;
    end;
  finally
    EndUpdate;
  end;
end;

function TTrackBarButtonStyle.DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData): boolean;
begin
  Result := False;
  if (Assigned(FPaintHandler)) then
    FPaintHandler(Self, Buffer, APaintData, Result);
end;

procedure TTrackBarButtonStyle.Paint(Buffer: TBitmap32; const APaintData: TTrackBarButtonPaintData);
var
  PaintData: TTrackBarButtonPaintData;
begin
  if (not FVisible) then
    exit;

  PaintData := APaintData;

  if (not FEnabled) then
    PaintData.State := PaintData.State + [TTrackBarItemState.Disabled] - [TTrackBarItemState.Focused, TTrackBarItemState.Hot];

  if (DoPaint(Buffer, PaintData)) then
    exit;

  if (APaintData.BoundsRect.Height <= 0) or (APaintData.BoundsRect.Width <= 0) then
    exit;

  PaintFrame(Buffer, PaintData);
{$if not defined(DEBUG_TRACKBAR32)}
  PaintFace(Buffer, PaintData);
  PaintGrip(Buffer, PaintData);
{$ifend}
  PaintFocusRect(Buffer, PaintData);
end;

procedure TTrackBarButtonStyle.PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
begin
end;

procedure TTrackBarButtonStyle.PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
begin
end;

procedure TTrackBarButtonStyle.PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
begin
end;

procedure TTrackBarButtonStyle.PaintFocusRect(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
begin
end;

procedure TTrackBarButtonStyle.SetEnabled(const Value: boolean);
begin
  if (FEnabled = Value) then
    exit;

  FEnabled := Value;

  Changed;
end;

procedure TTrackBarButtonStyle.SetFocusRect(const Value: boolean);
begin
  if (FFocusRect = Value) then
    exit;

  FFocusRect := Value;

  Changed;
end;


//------------------------------------------------------------------------------
//
//      TCustomTrackBarButtonStyleSimple
//
//------------------------------------------------------------------------------
constructor TCustomTrackBarButtonStyleSimple.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create(ATrackbar);

  FBorderStyle := TTrackBarBorderStyle.Flat;
  FFocusRect := True;
  FWidth := DefaultWidth;
  FHeight := DefaultHeight;
end;

procedure TCustomTrackBarButtonStyleSimple.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TCustomTrackBarButtonStyleSimple) then
    begin
      Width := TTrackBarButtonStyle(Source).Width;
      Height := TTrackBarButtonStyle(Source).Height;
      BorderStyle := TCustomTrackBarButtonStyleSimple(Source).BorderStyle;
    end;
  finally
    EndUpdate;
  end;
end;

function TCustomTrackBarButtonStyleSimple.GetActualButtonSize: TSize;
begin
  if (ActualOrientation = TTrackBarOrientation.Horizontal) then
  begin
    Result.cx := Width;
    Result.cy := Height;
  end else
  begin
    Result.cx := Height;
    Result.cy := Width;
  end;
end;

function TCustomTrackBarButtonStyleSimple.GetBorderColors(ABorderStyle: TTrackBarBorderStyle; var ColorBottomRight,
  ColorTopLeft: TColor32; AState: TTrackBarItemStates): boolean;
begin
  Result := True;

  case ABorderStyle of
    TTrackBarBorderStyle.Flat:
      begin
        ColorBottomRight := FTrackBar.GetItemColor(TColorSchemeElement.ButtonFlat, AState);
        ColorTopLeft := ColorBottomRight;
      end;

    TTrackBarBorderStyle.Bevel:
      begin
        ColorBottomRight := FTrackBar.GetItemColor(TColorSchemeElement.ButtonShadow, AState);
        ColorTopLeft := FTrackBar.GetItemColor(TColorSchemeElement.ButtonHighlight, AState);
      end;

    TTrackBarBorderStyle.Themed:
      begin
        ColorBottomRight := FTrackBar.GetItemColor(TColorSchemeElement.ButtonThemeShadow, AState);
        ColorTopLeft := FTrackBar.GetItemColor(TColorSchemeElement.ButtonThemeHighlight, AState);
      end;

  else
    ColorBottomRight := clNone32;
    ColorTopLeft := clNone32;
    Result := False;
  end;
end;

function TCustomTrackBarButtonStyleSimple.GetHeight: integer;
begin
  Result := FHeight;
end;

function TCustomTrackBarButtonStyleSimple.GetWidth: integer;
begin
  Result := FWidth;
end;

procedure TCustomTrackBarButtonStyleSimple.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  Width := MulDiv(Width, NewPPI, CurrentPPI);
  Height := MulDiv(Height, NewPPI, CurrentPPI);
end;

procedure TCustomTrackBarButtonStyleSimple.SetBorderStyle(const Value: TTrackBarBorderStyle);
begin
  if (FBorderStyle = Value) then
    exit;

  FBorderStyle := Value;

  Changed(True);
end;

procedure TCustomTrackBarButtonStyleSimple.SetHeight(const Value: integer);
var
  NewValue: integer;
begin
  // Clamp to at least 1 pixel to avoid inverted button rectangles
  NewValue := Max(1, Value);
  if (FHeight = NewValue) then
    exit;

  FHeight := NewValue;

  Changed(True);
end;

procedure TCustomTrackBarButtonStyleSimple.SetWidth(const Value: integer);
var
  NewValue: integer;
begin
  // Clamp to at least 1 pixel to avoid inverted button rectangles
  NewValue := Max(1, Value);
  if (FWidth = NewValue) then
    exit;

  FWidth := NewValue;

  Changed(True);
end;

procedure TCustomTrackBarButtonStyleSimple.PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
// Pretty much the same as TTrackBarTrackStyle.PaintBorder
var
  ColorBottomRight: TColor32;
  ColorTopLeft: TColor32;
begin
  if (FBorderStyle = TTrackBarBorderStyle.None) then
    exit;

  // Fill is more important than border, so leave at least 1 pixel for fill.
  // This means that we do not paint the border unless there's 3 or more pixels.
  if (APaintData.BoundsRect.Height < 3) or (APaintData.BoundsRect.Width < 3) then
    exit;

  if (not GetBorderColors(FBorderStyle, ColorBottomRight, ColorTopLeft, APaintData.State)) then
    exit;

  PaintBorder(Buffer, APaintData.BoundsRect, ColorBottomRight, ColorTopLeft);
  GR32.InflateRect(APaintData.BoundsRect, -1, -1);
end;

procedure TCustomTrackBarButtonStyleSimple.PaintBorder(Buffer: TBitmap32; const ARect: TRect; ColorBottomRight, ColorTopLeft: TColor32);
begin
  if (ColorBottomRight <> ColorTopLeft) then
  begin
    //
    //          +-----+
    //          |
    //          +
    //
    Buffer.HorzLineS(ARect.Left, ARect.Top, ARect.Right-1, ColorTopLeft);
    Buffer.VertLineS(ARect.Left, ARect.Top+1, ARect.Bottom-1, ColorTopLeft);

    //
    //                |
    //           -----+
    //
    Buffer.HorzLineS(ARect.Left+1, ARect.Bottom-1, ARect.Right-1, ColorBottomRight);
    Buffer.VertLineS(ARect.Right-1, ARect.Top+1, ARect.Bottom-1, ColorBottomRight);
  end else
    // FrameRect internally does the same as above so nothing is saved here :-/
    Buffer.FrameRectS(ARect, ColorBottomRight);
end;

procedure TCustomTrackBarButtonStyleSimple.PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
var
  Color: TColor32;
begin
  Color := FTrackBar.GetItemColor(TColorSchemeElement.Button, APaintData.State);
  Buffer.FillRectS(APaintData.BoundsRect, Color);
end;

procedure TCustomTrackBarButtonStyleSimple.PaintFocusRect(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
var
  r: TRect;
  ColorFocusRect: TColor32;
  SegmentSize: integer;
begin
  if (not FFocusRect) then
    exit;

  if ([TTrackBarItemState.Focused, TTrackBarItemState.Active] * APaintData.State <> [TTrackBarItemState.Focused, TTrackBarItemState.Active]) then
    exit;

  ColorFocusRect := FTrackBar.GetItemColor(TColorSchemeElement.ButtonFocusRect, APaintData.State);

  r := APaintData.BoundsRect;
  GR32.InflateRect(r, -1, -1);
  Dec(r.Right);
  Dec(r.Bottom);
  if (r.Right <= r.Left) or (r.Bottom <= r.Top) then
    exit;

  Buffer.StippleCounter := 0;
  Buffer.StippleStep := 1;
  Buffer.SetStipple([ColorFocusRect, 0]);

  // Note: We have to reset the stipple counter after each segment due to a
  // bug in the stippling; Continuing a stippled line doesn't start exactly
  // where the last one left of...
  Buffer.LineFSP(r.Left, r.Top, r.Right, r.Top, True);
  SegmentSize := r.Width + 1;

  Buffer.StippleCounter := SegmentSize and 1;
  Buffer.LineFSP(r.Right, r.Top+1, r.Right, r.Bottom, True);
  Inc(SegmentSize, r.Height);

  Buffer.StippleCounter := SegmentSize and 1;
  Buffer.LineFSP(r.Right-1, r.Bottom, r.Left, r.Bottom, True);
  Inc(SegmentSize, r.Width-1);

  Buffer.StippleCounter := SegmentSize and 1;
  // Stop at r.Top+1 so the left edge does not overshoot into the border above r.Top
  Buffer.LineFSP(r.Left, r.Bottom, r.Left, r.Top+1, True);

(*
  Buffer.MoveToF(r.Left, r.Top);
  Buffer.LineToFSP(r.Right, r.Top);
  Buffer.LineToFSP(r.Right, r.Bottom);
  Buffer.LineToFSP(r.Left, r.Bottom);
  Buffer.LineToFSP(r.Left, r.Top);
*)
end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStyleDots
//
//------------------------------------------------------------------------------
procedure TTrackBarButtonStyleDots.PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
var
  r: TRect;
  SaveLeft: integer;
  ColorGrip: TColor32;
  InnerMargin: integer;
  DotSpace: integer;
begin
  r := APaintData.BoundsRect;

  ColorGrip := FTrackBar.GetItemColor(TColorSchemeElement.ButtonGrip, APaintData.State);

  InnerMargin := -5;
  DotSpace := 2;
  if (Trackbar.IsScaled) then
  begin
    InnerMargin := Trackbar.ScaleValue(InnerMargin);
    DotSpace := Trackbar.ScaleValue(DotSpace);
  end;

  GR32.InflateRect(r, InnerMargin, InnerMargin);

  SaveLeft := r.Left;

  while (r.Top <= r.Bottom) do
  begin
    r.Left := SaveLeft;

    while (r.Left <= r.Right) do
    begin
      Buffer.PixelS[r.Left, r.Top] := ColorGrip;
      Inc(r.Left, DotSpace);
    end;

    Inc(r.Top, DotSpace);
  end;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStyleLines
//
//------------------------------------------------------------------------------
procedure TTrackBarButtonStyleLines.PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
var
  r: TRect;
  ColorGrip: TColor32;
  ColorHighlight: TColor32;
  InnerMargin: integer;
  LineSpace: integer;
begin
  r := APaintData.BoundsRect;

  ColorGrip := FTrackBar.GetItemColor(TColorSchemeElement.ButtonGrip, APaintData.State);

  InnerMargin := -4;
  LineSpace := 3;
  if (Trackbar.IsScaled) then
  begin
    InnerMargin := Trackbar.ScaleValue(InnerMargin);
    LineSpace := Trackbar.ScaleValue(LineSpace);
  end;

  GR32.InflateRect(r, InnerMargin, InnerMargin);
  ColorHighlight := FTrackBar.GetItemColor(TColorSchemeElement.ButtonGripHighlight, APaintData.State);

  if (ActualOrientation = TTrackBarOrientation.Horizontal) then
  begin
    // Center
    InnerMargin := ((r.Height + LineSpace - 2) mod LineSpace) div 2;
    // See below
    if (LineSpace > 3) then
      Inc(r.Top, InnerMargin);

    while (r.Top < r.Bottom) do
    begin
      Buffer.HorzLineS(r.Left, r.Top, r.Right-1, ColorGrip);
      Buffer.HorzLineS(r.Left, r.Top+1, r.Right-1, ColorHighlight);

      Inc(r.Top, LineSpace);
    end;
  end else
  begin
    // Center
    InnerMargin := ((r.Width + LineSpace - 2) mod LineSpace) div 2;
    // We ignore the centering margin for small values to compensate
    // for the fact that the line colors skews the lines visually to
    // the left
    if (LineSpace > 3) then
      Inc(r.Left, InnerMargin);

    while (r.Left < r.Right) do
    begin
      Buffer.VertLineS(r.Left, r.Top, r.Bottom-1, ColorGrip);
      Buffer.VertLineS(r.Left+1, r.Top, r.Bottom-1, ColorHighlight);

      Inc(r.Left, LineSpace);
    end;
  end;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStyleColor
//
//------------------------------------------------------------------------------
constructor TTrackBarButtonStyleColor.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;
  FColor := clNone32;
end;

procedure TTrackBarButtonStyleColor.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarButtonStyleColor) then
    begin
      Color := TTrackBarButtonStyleColor(Source).Color;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarButtonStyleColor.PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
var
  r: TRect;
  Color: TColor32;
begin
  inherited;

  if (TColor32Entry(FColor).A = 0) then
    exit;

  r := APaintData.BoundsRect;

  GR32.InflateRect(r, -3, -3);

  if (TTrackBarItemState.Disabled in APaintData.State) then
    Color := DimDisabledColor(FColor, FTrackBar.GetItemColor(TColorSchemeElement.Default))
  else
    Color := FColor;

  Buffer.FillRectS(r, Color);
end;

procedure TTrackBarButtonStyleColor.SetColor(const Value: TColor32);
begin
  if (FColor = Value) then
    exit;

  FColor := Value;

  Changed;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStyleBitmap
//
//------------------------------------------------------------------------------
destructor TTrackBarButtonStyleBitmap.Destroy;
begin
  FBitmap.Free;
  inherited;
end;

procedure TTrackBarButtonStyleBitmap.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarButtonStyleBitmap) then
    begin
      if (TTrackBarButtonStyleBitmap(Source).IsBitmapStored) then
        Bitmap.Assign(TTrackBarButtonStyleBitmap(Source).Bitmap)
      else
      if (FBitmap <> nil) then
        FBitmap.Assign(nil);
      DrawMode := TTrackBarButtonStyleBitmap(Source).DrawMode;
      Transparent := TTrackBarButtonStyleBitmap(Source).Transparent;
      CenterOffsetX := TTrackBarButtonStyleBitmap(Source).CenterOffsetX;
      CenterOffsetY := TTrackBarButtonStyleBitmap(Source).CenterOffsetY;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarButtonStyleBitmap.BitmapChanged(Sender: TObject);
begin
  BeginUpdate;
  try

    ApplyAutoSize;
    Changed;

  finally
    EndUpdate;
  end;
end;

function TTrackBarButtonStyleBitmap.GetBitmap: TBitmap32;
begin
  if (FBitmap = nil) then
  begin
    FBitmap := TBitmap32.Create;
    FBitmap.OnChange := BitmapChanged;
    // Note: Bitmap takes ownership of the resampler
    FBitmap.Resampler := TLinearResampler.Create(FBitmap);
  end;

  Result := FBitmap;
end;

function TTrackBarButtonStyleBitmap.GetActualButtonSize: TSize;
begin
  // We don't rotate the bitmap
  Result := ButtonSize;
end;

function TTrackBarButtonStyleBitmap.GetButtonSize: TSize;
begin
  if (FDrawMode <> TButtonStyleBitmapDrawMode.AutoSize) or (FBitmap = nil) or (FBitmap.Empty) then
    Result := inherited
  else
  begin
    Result.cx := FBitmap.Width;
    Result.cy := FBitmap.Height;

    if (Trackbar.IsScaled) then
    begin
      Result.cx := Trackbar.ScaleValue(Result.cx);
      Result.cy := Trackbar.ScaleValue(Result.cy);
    end;

    if (not Transparent) and (BorderStyle <> TTrackBarBorderStyle.None) then
    begin
      // Make room for frame
      Inc(Result.cx, 2);
      Inc(Result.cy, 2);
    end;

    if (FocusRect) then
    begin
      // Make room for focusrect
      Inc(Result.cx , 4);
      Inc(Result.cy, 4);
    end;
  end;
end;

function TTrackBarButtonStyleBitmap.GetCenterOffsetX: integer;
begin
  Result := FCenterOffset.X;
end;

function TTrackBarButtonStyleBitmap.GetCenterOffsetY: integer;
begin
  Result := FCenterOffset.Y;
end;

procedure TTrackBarButtonStyleBitmap.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  // Scale custom center offsets proportionally with DPI
  FCenterOffset.X := MulDiv(FCenterOffset.X, NewPPI, CurrentPPI);
  FCenterOffset.Y := MulDiv(FCenterOffset.Y, NewPPI, CurrentPPI);
end;

procedure TTrackBarButtonStyleBitmap.SetBitmap(const Value: TBitmap32);
begin
  if (FBitmap = Value) then
    exit;

  if (Value = nil) then
  begin
    FreeAndNil(FBitmap);
    ApplyAutoSize;
    Changed;
    exit;
  end;

  // Must go through GetBitmap to ensure bitmap has been created
  Value.CopyMapTo(GetBitmap);
  // Assign will call Changed via TBitmap32.OnChanged
end;

procedure TTrackBarButtonStyleBitmap.SetCenterOffsetX(Value: integer);
begin
  if (FCenterOffset.X = Value) then
    exit;

  FCenterOffset.X := Value;

  Changed(True);
end;

procedure TTrackBarButtonStyleBitmap.SetCenterOffsetY(Value: integer);
begin
  if (FCenterOffset.Y = Value) then
    exit;

  FCenterOffset.Y := Value;

  Changed(True);
end;

procedure TTrackBarButtonStyleBitmap.SetDrawMode(const Value: TButtonStyleBitmapDrawMode);
begin
  if (FDrawMode = Value) then
    exit;

  FDrawMode := Value;

  BeginUpdate;
  try

    ApplyAutoSize;
    Changed;

  finally
    EndUpdate;
  end;
end;

procedure TTrackBarButtonStyleBitmap.SetFocusRect(const Value: boolean);
begin
  BeginUpdate;
  try

    inherited;
    ApplyAutoSize;

  finally
    EndUpdate;
  end;
end;

procedure TTrackBarButtonStyleBitmap.SetHeight(const Value: integer);
begin
  BeginUpdate;
  try

    if (not ApplyAutoSize) then
      inherited;

  finally
    EndUpdate;
  end;
end;

procedure TTrackBarButtonStyleBitmap.SetWidth(const Value: integer);
begin
  BeginUpdate;
  try

    if (not ApplyAutoSize) then
      inherited;

  finally
    EndUpdate;
  end;
end;

procedure TTrackBarButtonStyleBitmap.SetTransparent(const Value: boolean);
begin
  if (FTransparent = Value) then
    exit;

  FTransparent := Value;

  BeginUpdate;
  try

    ApplyAutoSize;
    Changed;

  finally
    EndUpdate;
  end;
end;

function TTrackBarButtonStyleBitmap.IsBitmapStored: Boolean;
begin
  Result := (FBitmap <> nil) and (not FBitmap.Empty);
end;

procedure TTrackBarButtonStyleBitmap.PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
var
  r: TRect;
  DrawMode: TDrawMode;
  Blender: TPixelCombineEvent;
  x, y: integer;
  ResizeScaleX, ResizeScaleY: Single;
  PaintRect: TRect;
  BitmapWidth, BitmapHeight: integer;
begin
  if (not Transparent) then
    inherited;

  if (FBitmap = nil) or (FBitmap.Empty) then
    exit;

  r := APaintData.BoundsRect;

  if (FocusRect) then
    GR32.InflateRect(r, -2, -2);

  if (TTrackBarItemState.Disabled in APaintData.State) then
  begin
    DrawMode := dmCustom;
    Blender := TCustomTrackBar32.DesaturateBlend;
  end else
  begin
    DrawMode := dmBlend;
    Blender := nil;
  end;

  case FDrawMode of
    TButtonStyleBitmapDrawMode.AutoSize,
    TButtonStyleBitmapDrawMode.Center:
      begin
        if (Trackbar.IsScaled) then
        begin
          BitmapWidth := Trackbar.ScaleValue(FBitmap.Width);
          BitmapHeight := Trackbar.ScaleValue(FBitmap.Height);
          PaintRect := GR32.MakeRect(0, 0, BitmapWidth, BitmapHeight);
          GR32.OffsetRect(PaintRect, r.Left + (r.Width - BitmapWidth) div 2, r.Top + (r.Height - BitmapHeight) div 2);
          StretchTransfer(Buffer, PaintRect, r, FBitmap, FBitmap.BoundsRect, FBitmap.Resampler, DrawMode, Blender);
        end else
          BlockTransfer(Buffer, r.Left + (r.Width - FBitmap.Width) div 2, r.Top + (r.Height - FBitmap.Height) div 2,
            r, FBitmap, FBitmap.BoundsRect, DrawMode, Blender);
      end;

    TButtonStyleBitmapDrawMode.Fit:
      begin
        PaintRect := r;
        ResizeScaleX := r.Width / FBitmap.Width;
        ResizeScaleY := r.Height / FBitmap.Height;
        if (ResizeScaleX >= ResizeScaleY) then
        begin
          x := Round(FBitmap.Width * ResizeScaleY);
          PaintRect.Left := r.Left + (PaintRect.Width - x) div 2;
          PaintRect.Right := PaintRect.Left + x;
        end else
        begin
          y := Round(FBitmap.Height * ResizeScaleX);
          PaintRect.Top := r.Top + (PaintRect.Height - y) div 2;
          PaintRect.Bottom := PaintRect.Top + y;
        end;
        StretchTransfer(Buffer, PaintRect, r, FBitmap, FBitmap.BoundsRect, FBitmap.Resampler, DrawMode, Blender);
      end;

    TButtonStyleBitmapDrawMode.Stretch:
      StretchTransfer(Buffer, r, r, FBitmap, FBitmap.BoundsRect, FBitmap.Resampler, DrawMode, Blender);

    TButtonStyleBitmapDrawMode.Tile:
      begin
        if (Trackbar.IsScaled) then
        begin
          BitmapWidth := Trackbar.ScaleValue(FBitmap.Width);
          BitmapHeight := Trackbar.ScaleValue(FBitmap.Height);
          PaintRect := GR32.MakeRect(0, 0, BitmapWidth, BitmapHeight);

          PaintRect.Top := r.Top;
          PaintRect.Bottom := PaintRect.Top + BitmapHeight;
          while (PaintRect.Top < r.Bottom) do
          begin
            PaintRect.Left := r.Left;
            PaintRect.Right := PaintRect.Left + BitmapWidth;
            while (PaintRect.Left < r.Right) do
            begin
              StretchTransfer(Buffer, PaintRect, r, FBitmap, FBitmap.BoundsRect, FBitmap.Resampler, DrawMode, Blender);
              GR32.OffsetRect(PaintRect, BitmapWidth, 0);
            end;
            GR32.OffsetRect(PaintRect, 0, BitmapHeight);
          end;
        end else
        begin
          BitmapWidth := FBitmap.Width;
          BitmapHeight := FBitmap.Height;

          y := r.Top;
          while (y < r.Bottom) do
          begin
            x := r.Left;
            while (x < r.Right) do
            begin
              BlockTransfer(Buffer, x, y, r, FBitmap, FBitmap.BoundsRect, DrawMode, Blender);
              Inc(x, BitmapWidth);
            end;
            Inc(y, BitmapHeight);
          end;
        end;
      end;
  end;

end;

procedure TTrackBarButtonStyleBitmap.PaintFocusRect(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
begin
  if (Transparent) then
    InflateRect(APaintData.BoundsRect, 1, 1);

  inherited;

  if (Transparent) then
    InflateRect(APaintData.BoundsRect, -1, -1);
end;

procedure TTrackBarButtonStyleBitmap.PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
begin
  if (not Transparent) then
    inherited;
end;

function TTrackBarButtonStyleBitmap.ApplyAutoSize: boolean;
var
  NewWidth, NewHeight: integer;
  Size: TSize;
begin
  Result := False;

  if (FDrawMode <> TButtonStyleBitmapDrawMode.AutoSize) or (FBitmap = nil) or (FBitmap.Empty) then
    exit;

  if (FApplyingAutoSize) then
    exit;

  FApplyingAutoSize := True;
  try
    BeginUpdate;
    try
      Size := ActualButtonSize;

      NewWidth := Size.cx;
      NewHeight := Size.cy;

      Result := (NewWidth <> Width) or (NewHeight <> Height);

      if (Result) then
      begin
        Width := NewWidth;
        Height := NewHeight;
      end;

    finally
      EndUpdate;
    end;
  finally
    FApplyingAutoSize := False;
  end;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStyleRound
//
//------------------------------------------------------------------------------
constructor TTrackBarButtonStyleRound.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;

  FSize := DefaultSize;
  FBorderWidth := DefaultBorderWidth;
  FInnerMargin := DefaultInnerMargin;
end;

procedure TTrackBarButtonStyleRound.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarButtonStyleRound) then
    begin
      Size := TTrackBarButtonStyleRound(Source).Size;
      BorderWidth := TTrackBarButtonStyleRound(Source).BorderWidth;
      InnerMargin := TTrackBarButtonStyleRound(Source).InnerMargin;
    end;
  finally
    EndUpdate;
  end;
end;

function TTrackBarButtonStyleRound.DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData): boolean;
var
  r: TRect;
  InnerRadius, OuterRadius: Single;
  Center: TFloatPoint;
  OuterCircle: TArrayOfFloatPoint;
  FillColor, BorderColor, Color: TColor32;
begin
  Result := inherited;

  if (Result) then
    exit;

  r := APaintData.BoundsRect;

  if (r.IsEmpty) then
    exit;

  FillColor := Trackbar.GetItemColor(TColorSchemeElement.Button, APaintData.State);
  BorderColor := Trackbar.GetItemColor(TColorSchemeElement.ButtonThemeHighlight, APaintData.State);

  Center := GR32.FloatPoint((r.Left + r.Right) * 0.5, (r.Top + r.Bottom) * 0.5);
  OuterRadius := (Size - FBorderWidth) * 0.5 - 0.5; // 0.5 for AA
  InnerRadius := OuterRadius - FInnerMargin;

  // WinUI 3 / Fluent tactile feedback: expand inner core on Hot, contract on Pressed
  if (InnerRadius > 0) and (not (TTrackBarItemState.Disabled in APaintData.State)) then
  begin
    if (TTrackBarItemState.Pressed in APaintData.State) then
      InnerRadius := Max(1.0, InnerRadius * 0.78)
    else
    if (TTrackBarItemState.Hot in APaintData.State) then
      InnerRadius := Min(OuterRadius - FBorderWidth * 0.5, InnerRadius * 1.15);
  end;

  if (OuterRadius > 0) and ((FInnerMargin > 0) or (FBorderWidth > 0)) then
  begin
    OuterCircle := Circle(Center, OuterRadius);

    // First: Paint the outer filled circle and (if non-overlapping) the border
    if (FInnerMargin > 0) then
    begin
      PolygonFS(Buffer, OuterCircle, FillColor);
      if (FBorderWidth > 0) then
        PolylineFS(Buffer, OuterCircle, BorderColor, True, FBorderWidth);
    end;
  end;

  // The inner filled circle
  Color := GetFillColor(APaintData);
  if (Color <> clNone32) and (InnerRadius > 0) then
    PolygonFS(Buffer, Circle(Center, InnerRadius), Color);

  // Last: Paint the outer border in case it overlaps the inner circle
  if (OuterRadius > 0) and (FBorderWidth > 0) and (FInnerMargin = 0) then
    PolylineFS(Buffer, OuterCircle, BorderColor, True, FBorderWidth);

  // Focus ring around outer circle when focused and active
  if (FFocusRect) and (OuterRadius > 0) and
    ([TTrackBarItemState.Focused, TTrackBarItemState.Active] * APaintData.State = [TTrackBarItemState.Focused, TTrackBarItemState.Active]) then
  begin
    if (Length(OuterCircle) = 0) then
      OuterCircle := Circle(Center, OuterRadius);
    PolylineFS(Buffer, OuterCircle, Trackbar.GetItemColor(TColorSchemeElement.ButtonFocusRect, APaintData.State), True, Max(1.5, FBorderWidth));
  end;

  Result := True;
end;

function TTrackBarButtonStyleRound.GetFillColor(const APaintData: TTrackBarButtonPaintData): TColor32;
begin
  Result := Trackbar.GetItemColor(TColorSchemeElement.ButtonAccent, APaintData.State);
end;

function TTrackBarButtonStyleRound.GetButtonSize: TSize;
begin
  Result.cx := FSize;
  Result.cy := FSize;
end;

function TTrackBarButtonStyleRound.GetHeight: integer;
begin
  Result := Size;
end;

function TTrackBarButtonStyleRound.GetWidth: integer;
begin
  Result := Size;
end;

function TTrackBarButtonStyleRound.IsBorderWidthStored: Boolean;
begin
  Result := (FBorderWidth <> DefaultBorderWidth);
end;

function TTrackBarButtonStyleRound.IsInnerMarginStored: Boolean;
begin
  Result := (FInnerMargin <> DefaultInnerMargin);
end;

procedure TTrackBarButtonStyleRound.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;

  Size := MulDiv(FSize, NewPPI, CurrentPPI);
  BorderWidth := FBorderWidth * NewPPI / CurrentPPI;
  InnerMargin := FInnerMargin * NewPPI / CurrentPPI;
end;

procedure TTrackBarButtonStyleRound.SetBorderWidth(Value: Single);
begin
  if (Value < 0) then
    Value := 0;

  if (FBorderWidth = Value) then
    exit;

  FBorderWidth := Value;

  Changed;
end;

procedure TTrackBarButtonStyleRound.SetInnerMargin(Value: Single);
begin
  if (Value < 0) then
    Value := 0;

  if (FInnerMargin = Value) then
    exit;

  FInnerMargin := Value;

  Changed;
end;

procedure TTrackBarButtonStyleRound.SetSize(Value: integer);
begin
  if (Value < 3) then
    Value := 3;

  if (FSize = Value) then
    exit;

  FSize := Value;

  Changed(True);
end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStyleColorRound
//
//------------------------------------------------------------------------------
constructor TTrackBarButtonStyleColorRound.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;
  FColor := clNone32;
end;

procedure TTrackBarButtonStyleColorRound.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarButtonStyleColorRound) then
    begin
      Color := TTrackBarButtonStyleColorRound(Source).Color;
    end;
  finally
    EndUpdate;
  end;
end;

function TTrackBarButtonStyleColorRound.GetFillColor(const APaintData: TTrackBarButtonPaintData): TColor32;
begin
  Result := FColor;

  if (Result <> clNone32) and (TTrackBarItemState.Disabled in APaintData.State) then
    Result := DimDisabledColor(Result, Trackbar.GetItemColor(TColorSchemeElement.Default));
end;

procedure TTrackBarButtonStyleColorRound.SetColor(const Value: TColor32);
begin
  if (FColor = Value) then
    exit;

  FColor := Value;

  Changed;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStylePeepHole
//
//------------------------------------------------------------------------------
constructor TTrackBarButtonStylePeepHole.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;

  FMargin := DefaultMargin;
  FInnerBorderStyle := TTrackBarBorderStyle.Flat;
end;

procedure TTrackBarButtonStylePeepHole.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarButtonStylePeepHole) then
    begin
      Margin := TTrackBarButtonStylePeepHole(Source).Margin;
      InnerBorderStyle := TTrackBarButtonStylePeepHole(Source).InnerBorderStyle;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarButtonStylePeepHole.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;

  Margin := MulDiv(Margin, NewPPI, CurrentPPI);
end;

procedure TTrackBarButtonStylePeepHole.SetInnerBorderStyle(const Value: TTrackBarBorderStyle);
begin
  if (FInnerBorderStyle = Value) then
    exit;

  FInnerBorderStyle := Value;

  Changed;
end;

procedure TTrackBarButtonStylePeepHole.SetMargin(Value: integer);
begin
  if (Value < 0) then
    Value := 0;
  if (FMargin = Value) then
    exit;

  FMargin := Value;

  Changed;
end;

procedure TTrackBarButtonStylePeepHole.PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
var
  OuterRect, HoleRect: TRect;
  ColorFace: TColor32;
  ColorBottomRight: TColor32;
  ColorTopLeft: TColor32;
begin
  OuterRect := APaintData.BoundsRect;
  HoleRect := OuterRect;

  GR32.InflateRect(HoleRect, -FMargin, -FMargin);
  if (HoleRect.IsEmpty) then
  begin
    // Margin leaves no room for a peep hole; fall back to painting a solid button face
    inherited;
    exit;
  end;

  // Fill the four rectangular strips around the hole directly instead of allocating
  // a temporary TBitmap32 to save and restore the hole area.
  if (FMargin > 0) then
  begin
    ColorFace := FTrackBar.GetItemColor(TColorSchemeElement.Button, APaintData.State);
    // Top strip
    Buffer.FillRectS(OuterRect.Left, OuterRect.Top, OuterRect.Right, HoleRect.Top, ColorFace);
    // Bottom strip
    Buffer.FillRectS(OuterRect.Left, HoleRect.Bottom, OuterRect.Right, OuterRect.Bottom, ColorFace);
    // Left strip
    Buffer.FillRectS(OuterRect.Left, HoleRect.Top, HoleRect.Left, HoleRect.Bottom, ColorFace);
    // Right strip
    Buffer.FillRectS(HoleRect.Right, HoleRect.Top, OuterRect.Right, HoleRect.Bottom, ColorFace);
  end;

  if (GetBorderColors(FInnerBorderStyle, ColorBottomRight, ColorTopLeft, APaintData.State)) then
  begin
    GR32.InflateRect(HoleRect, 1, 1);
    PaintBorder(Buffer, HoleRect, ColorTopLeft, ColorBottomRight); // Note: Colors are reversed on purpose
  end;
end;


//------------------------------------------------------------------------------
// TTrackBarButtonStyleTriangle
//------------------------------------------------------------------------------
constructor TTrackBarButtonStyleTriangle.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;

  FColor := clDefault32;
  FPosition := TTrackBarPosition.BottomRight;
  FSize := DefaultSize;
  FMargin := DefaultMargin;
end;

procedure TTrackBarButtonStyleTriangle.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarButtonStyleTriangle) then
    begin
      Position := TTrackBarButtonStyleTriangle(Source).Position;
      Size := TTrackBarButtonStyleTriangle(Source).Size;
      Margin := TTrackBarButtonStyleTriangle(Source).Margin;
      Color := TTrackBarButtonStyleTriangle(Source).Color;
    end;
  finally
    EndUpdate;
  end;
end;

function TTrackBarButtonStyleTriangle.DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData): boolean;
var
  r: TRect;
  FillColor: TColor32;
  Triangle: TArrayOfFloatPoint;
begin
  Result := inherited;

  if (Result) then
    exit;

  r := APaintData.BoundsRect;

  if (r.IsEmpty) then
    exit;

  case Trackbar.Orientation of

    TTrackBarOrientation.Horizontal:
      case FPosition of

        //   +---+
        //    \ /
        //     +
        TTrackBarPosition.TopLeft:
          Triangle := BuildPolygonF([
            r.Left, r.Top,
            r.Right, r.Top,
            (r.Left + r.Right) / 2, r.Bottom
          ]);

        //     +
        //    / \
        //   +---+
        TTrackBarPosition.BottomRight:
          Triangle := BuildPolygonF([
            (r.Left + r.Right) / 2, r.Top,
            r.Left, r.Bottom,
            r.Right, r.Bottom
          ]);

      end;

    TTrackBarOrientation.Vertical:
      case FPosition of

        //   |\
        //   | +
        //   |/
        TTrackBarPosition.TopLeft:
          Triangle := BuildPolygonF([
            r.Left, r.Top,
            r.Left, r.Bottom,
            r.Right, (r.Top + r.Bottom) / 2
          ]);

        //    /|
        //   + |
        //    \|
        TTrackBarPosition.BottomRight:
          Triangle := BuildPolygonF([
            r.Right, r.Top,
            r.Right, r.Bottom,
            r.Left, (r.Top + r.Bottom) / 2
          ]);

      end;

  end;

  FillColor := FTrackBar.GetItemColor(TColorSchemeElement.ButtonAccent, APaintData.State, FColor);

  // Render directly with PolygonFS to avoid per-frame TCanvas32/brush allocations
  PolygonFS(Buffer, Triangle, FillColor);

  Result := True;
end;

function TTrackBarButtonStyleTriangle.GetButtonSize: TSize;
begin
  case Trackbar.Orientation of

    TTrackBarOrientation.Horizontal:
      begin
        Result.cx := FSize;
        Result.cy := Ceil(FSize / 2);
      end;

    TTrackBarOrientation.Vertical:
      begin
        Result.cy := FSize;
        Result.cx := Ceil(FSize / 2);
      end;

  end;
end;

function TTrackBarButtonStyleTriangle.GetCenterOffsetY: integer;
var
  Size, HalfSize: integer;
  TrackSize, HalfTrack: integer;
begin
  // Offset is half of track + half of button

  Size := Ceil(FSize / 2);
  HalfSize := Size div 2;
  if (FTrackBar.Track.Visible) then
    TrackSize := FTrackBar.Track.Size
  else
    TrackSize := 0;
  HalfTrack := TrackSize div 2;

  case FPosition of
    //   +---+
    //    \ /
    //     +
    TTrackBarPosition.TopLeft:
      Result := - HalfSize - HalfTrack - Margin;

    //     +
    //    / \
    //   +---+
    TTrackBarPosition.BottomRight:
      Result := (Size - HalfSize) + (TrackSize - HalfTrack) + Margin;

  else
    Result := 0; // Silence compiler hint
  end;
end;

function TTrackBarButtonStyleTriangle.GetElementSize: TElementSize;
var
  TrackSize: integer;
begin
  Result := Default(TElementSize);

  if (not Visible) then
    exit;

  if (Trackbar.Track.Visible) then
    TrackSize := Trackbar.Track.Size
  else
    TrackSize := 0;

  case FPosition of

    TTrackBarPosition.TopLeft:
      Result.Above := Ceil(FSize / 2) + (TrackSize div 2) + Margin;

    TTrackBarPosition.BottomRight:
      Result.Below := Ceil(FSize / 2) + TrackSize - (TrackSize div 2) + Margin;

  end;
end;

function TTrackBarButtonStyleTriangle.GetHeight: integer;
begin
  case Trackbar.Orientation of

    TTrackBarOrientation.Horizontal:
      Result := Ceil(FSize / 2);

    TTrackBarOrientation.Vertical:
        Result := FSize;

  else
    Result := 0; // Silence compiler hint
  end;
end;

function TTrackBarButtonStyleTriangle.GetWidth: integer;
begin
  case Trackbar.Orientation of

    TTrackBarOrientation.Horizontal:
      Result := FSize;

    TTrackBarOrientation.Vertical:
      Result := Ceil(FSize / 2);

  else
    Result := 0; // Silence compiler hint
  end;
end;

procedure TTrackBarButtonStyleTriangle.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;

  Size := MulDiv(Size, NewPPI, CurrentPPI);
  Margin := MulDiv(Margin, NewPPI, CurrentPPI);
end;

procedure TTrackBarButtonStyleTriangle.SetColor(const Value: TColor32);
begin
  if (FColor = Value) then
    exit;

  FColor := Value;

  Changed;
end;

procedure TTrackBarButtonStyleTriangle.SetMargin(Value: integer);
begin
  if (Value < 0) then
    Value := 0;
  if (FMargin = Value) then
    exit;

  FMargin := Value;

  Changed(True);
end;

procedure TTrackBarButtonStyleTriangle.SetPosition(const Value: TTrackBarPosition);
begin
  if (FPosition = Value) then
    exit;

  FPosition := Value;

  Changed(True);
end;

procedure TTrackBarButtonStyleTriangle.SetSize(Value: integer);
begin
  if (Value < 0) then
    Value := 0;

  if (FSize = Value) then
    exit;

  FSize := Value;

  Changed(True);
end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStyleArrow
//
//------------------------------------------------------------------------------
constructor TTrackBarButtonStyleArrow.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;

  Width := DefaultWidth;
  Height := DefaultHeight;
  FMargin := DefaultMargin;
  FColor := clDefault32;
end;

procedure TTrackBarButtonStyleArrow.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarButtonStyleArrow) then
    begin
      Direction := TTrackBarButtonStyleArrow(Source).Direction;
      Color := TTrackBarButtonStyleArrow(Source).Color;
      Margin := TTrackBarButtonStyleArrow(Source).Margin;
    end;
  finally
    EndUpdate;
  end;
end;

function TTrackBarButtonStyleArrow.GetCenterOffsetX: integer;
var
  Size: TSize;
begin
  Size := ButtonSize;

  (* Center-point is on edge in arrow direction, parallel to track.

                +-----+
                |   + |
                |  /| |
     Center --> * + | |
                |  \| |
                |   + |
                +-----+
  *)

  if (FDirection = TArrowDirection.DownRight) xor (TrackBar.Reverse) then
    Result := Size.cx div 2
  else
    Result := -(Size.cx - (Size.cx div 2));
end;

procedure TTrackBarButtonStyleArrow.PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
var
  r: TRect;
  Margin: integer;
  Size: Single;
  x, y: Single;
  ColorArrow: TColor32;
  Arrow: TArrayOfFloatPoint;
begin
  r := APaintData.BoundsRect;

  Margin := -FMargin; // Note: Already scaled by ScaleForPPI
  GR32.InflateRect(r, Margin, Margin);

  // Size = Arrow.Height/2 = Arrow.Width
  Size := Min(r.Height / 2, r.Width);

  if (Size < 2) then
    exit;

  if (ActualOrientation = TTrackBarOrientation.Horizontal) then
  begin
    y := (r.Top + r.Bottom) / 2 - Size;
    x := (r.Left + r.Right - Size) / 2;
    // Tweak for improved visual balance
    if (FDirection = TArrowDirection.DownRight) xor (Trackbar.Reverse) then
      x := x + 0.5
    else
      x := x - 0.5;
  end else
  begin
    y := (r.Top + r.Bottom - Size) / 2;
    x := (r.Left + r.Right) / 2 - Size;
    // Tweak for improved visual balance
    if (FDirection = TArrowDirection.DownRight) xor (Trackbar.Reverse) then
      y := y + 0.5
    else
      y := y - 0.5;
  end;

  ColorArrow := FTrackBar.GetItemColor(TColorSchemeElement.ButtonGrip, APaintData.State, FColor);

  if (ActualOrientation = TTrackBarOrientation.Horizontal) then
  begin
    // Note: Only reverse direction if arrow points along track

    if (FDirection = TArrowDirection.DownRight) xor (Trackbar.Reverse and (ActualOrientation = TrackBar.Orientation)) then
    begin
      (*
        +
        |\
        |/
        +
      *)
      Arrow := BuildPolygonF([
        x, y,
        x, y + 2*Size,
        x + Size, y + Size
      ]);
    end else
    begin
      (*
         +
        /|
        \|
         +
      *)
      Arrow := BuildPolygonF([
        x + Size, y,
        x + Size, y + 2*Size,
        x, y + Size
      ]);
    end;
  end else
  begin
    // Note: Only reverse direction if arrow points along track

    if (FDirection = TArrowDirection.DownRight) xor (Trackbar.Reverse and (ActualOrientation = TrackBar.Orientation)) then
    begin
      (*
        +--+
         \/
      *)
      Arrow := BuildPolygonF([
        x, y,
        x + 2*Size, y,
        x + Size, y + Size
      ]);
    end else
    begin
      (*
         /\
        +--+
      *)
      Arrow := BuildPolygonF([
        x, y + Size,
        x + 2*Size, y + Size,
        x + Size, y
      ]);
    end;
  end;

  // Render directly with PolygonFS to avoid per-frame TCanvas32/brush allocations
  PolygonFS(Buffer, Arrow, ColorArrow);
end;

procedure TTrackBarButtonStyleArrow.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  FMargin := MulDiv(FMargin, NewPPI, CurrentPPI);
end;

procedure TTrackBarButtonStyleArrow.SetColor(const Value: TColor32);
begin
  if (FColor = Value) then
    exit;

  FColor := Value;

  Changed;
end;

procedure TTrackBarButtonStyleArrow.SetDirection(const Value: TArrowDirection);
begin
  if (FDirection = Value) then
    exit;

  FDirection := Value;

  Changed;
end;

procedure TTrackBarButtonStyleArrow.SetMargin(Value: integer);
begin
  if (Value < 0) then
    Value := 0;
  if (FMargin = Value) then
    exit;

  FMargin := Value;

  Changed;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStylePointer
//
//------------------------------------------------------------------------------
constructor TTrackBarButtonStylePointer.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;
  Color := clDefault32;
  Width := DefaultWidth;
  Height := DefaultHeight;
  FocusRect := False;
  BorderStyle := TTrackBarBorderStyle.None;
end;

procedure TTrackBarButtonStylePointer.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarButtonStylePointer) then
    begin
      Direction := TTrackBarButtonStylePointer(Source).Direction;
      Color := TTrackBarButtonStylePointer(Source).Color;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarButtonStylePointer.PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
begin
  // None
end;

procedure TTrackBarButtonStylePointer.PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
var
  r: TRect;
  HalfSize: Single;
  ColorArrow: TColor32;
  PointerPoly: TArrayOfFloatPoint;
begin
  r := APaintData.BoundsRect;

  if (ActualOrientation = TTrackBarOrientation.Horizontal) then
  begin
    HalfSize := r.Width / 2;
  end else
  begin
    HalfSize := r.Height / 2;
  end;

  ColorArrow := FTrackBar.GetItemColor(TColorSchemeElement.ButtonAccent, APaintData.State, FColor);

  if (ActualOrientation = TTrackBarOrientation.Horizontal) then
  begin
    // Note: Only reverse direction if arrow points along track

    if (FDirection = TArrowDirection.DownRight) xor (Trackbar.Reverse and (ActualOrientation <> TrackBar.Orientation)) then
    begin
      (*
        ||
        \/
      *)
      PointerPoly := BuildPolygonF([
        r.Left, r.Top,
        r.Left, r.Bottom - HalfSize,
        r.Left + HalfSize, r.Bottom,
        r.Right, r.Bottom - HalfSize,
        r.Right, r.Top
      ]);
    end else
    begin
      (*
        /\
        ||
      *)
      PointerPoly := BuildPolygonF([
        r.Left, r.Bottom,
        r.Left, r.Top + HalfSize,
        r.Left + HalfSize, r.Top,
        r.Right, r.Top + HalfSize,
        r.Right, r.Bottom
      ]);
    end;
  end else
  begin
    // Note: Only reverse direction if arrow points along track

    if (FDirection = TArrowDirection.DownRight) xor (Trackbar.Reverse and (ActualOrientation <> TrackBar.Orientation)) then
    begin
      (*
        ---\
        ---/
      *)
      PointerPoly := BuildPolygonF([
        r.Left, r.Top,
        r.Right - HalfSize, r.Top,
        r.Right, r.Top + HalfSize,
        r.Right - HalfSize, r.Bottom,
        r.Left, r.Bottom
      ]);
    end else
    begin
      (*
        /---
        \---
      *)
      PointerPoly := BuildPolygonF([
        r.Right, r.Top,
        r.Left + HalfSize, r.Top,
        r.Left, r.Top + HalfSize,
        r.Left + HalfSize, r.Bottom,
        r.Right, r.Bottom
      ]);
    end;
  end;

  // Render directly with PolygonFS to avoid per-frame TCanvas32/brush allocations
  PolygonFS(Buffer, PointerPoly, ColorArrow);
end;


procedure TTrackBarButtonStylePointer.SetColor(const Value: TColor32);
begin
  if (FColor = Value) then
    exit;

  FColor := Value;

  Changed;
end;

procedure TTrackBarButtonStylePointer.SetDirection(const Value: TArrowDirection);
begin
  if (FDirection = Value) then
    exit;

  FDirection := Value;

  Changed;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarButtonStyleRangeThumb
//
//------------------------------------------------------------------------------
constructor TTrackBarButtonStyleRangeThumb.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;

  Width := DefaultWidth;
  Height := DefaultHeight;
end;

procedure TTrackBarButtonStyleRangeThumb.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarButtonStyleRangeThumb) then
    begin
      RangeThumb := TTrackBarButtonStyleRangeThumb(Source).RangeThumb;
    end;
  finally
    EndUpdate;
  end;
end;

function TTrackBarButtonStyleRangeThumb.GetCenterOffsetX: integer;
var
  Size: TSize;
begin
  Size := ButtonSize;

  (* Center-point is on long edge perpendicular to arrow direction

                +
                |\
                | \
     Center --> *  \
                |  |
                |  |
                +--+
  *)

  if (FRangeThumb = TRangeThumb.Lower) xor (Trackbar.Reverse) then
    Result := Size.cx - (Size.cx div 2)
  else
    Result := -Size.cx div 2;
end;

procedure TTrackBarButtonStyleRangeThumb.PaintGrip(Buffer: TBitmap32; var APaintData: TTrackBarButtonPaintData);
var
  r: TRect;
  Size: Single;
  MinSize, MaxSize: Single;
  ColorArrow: TColor32;
  ThumbPoly: TArrayOfFloatPoint;
begin
  r := APaintData.BoundsRect;

  if (ActualOrientation = TTrackBarOrientation.Horizontal) then
    Size := r.Width
  else
    Size := r.Height;

  ColorArrow := FTrackBar.GetItemColor(TColorSchemeElement.ButtonAccent, APaintData.State, FColor);

  MinSize := 0;
  MaxSize := 0;
  if (FRangeThumb = TRangeThumb.Lower) xor (Trackbar.Reverse) then
    MinSize := Size
  else
    MaxSize := Size;

  if (ActualOrientation = TTrackBarOrientation.Horizontal) then
  begin
    if (FDirection = TArrowDirection.DownRight) then
    begin
      (*
        | |  | |
        \ |  | /
         \|  |/
      *)
      ThumbPoly := BuildPolygonF([
        r.Left, r.Top,
        r.Left, r.Bottom - MinSize,
        r.Right, r.Bottom - MaxSize,
        r.Right, r.Top
      ]);
    end else
    begin
      (*
         /|  |\
        / |  | \
        | |  | |
      *)
      ThumbPoly := BuildPolygonF([
        r.Right, r.Bottom,
        r.Right, r.Top + MaxSize,
        r.Left, r.Top + MinSize,
        r.Left, r.Bottom
      ]);
    end;
  end else
  begin
    if (FDirection = TArrowDirection.DownRight) then
    begin
      (*
        ---+       +---
            \     /
        -----+   +-----
      *)
      ThumbPoly := BuildPolygonF([
        r.Left, r.Top,
        r.Right - MinSize, r.Top,
        r.Right - MaxSize, r.Bottom,
        r.Left, r.Bottom
      ]);
    end else
    begin
      (*
         +---   ---+
        /           \
       +-----   -----+
      *)
      ThumbPoly := BuildPolygonF([
        r.Right, r.Top,
        r.Left + MinSize, r.Top,
        r.Left + MaxSize, r.Bottom,
        r.Right, r.Bottom
      ]);
    end;
  end;

  // Render directly with PolygonFS to avoid per-frame TCanvas32/brush allocations
  PolygonFS(Buffer, ThumbPoly, ColorArrow);
end;


procedure TTrackBarButtonStyleRangeThumb.SetRangeThumb(const Value: TRangeThumb);
begin
  if (FRangeThumb = Value) then
    exit;

  FRangeThumb := Value;

  Changed;
end;

//------------------------------------------------------------------------------
//
//      TCustomTrackBarLabels
//
//------------------------------------------------------------------------------
constructor TCustomTrackBarLabels.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create(ATrackbar);

  Visible := False;

  FPosition := DefaultPosition;
  FMargin := DefaultMargin;
  FMinSpacing := DefaultMinSpacing;
  FLevels := DefaultLevels;
end;

procedure TCustomTrackBarLabels.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TCustomTrackBarLabels) then
    begin
      Position := TCustomTrackBarLabels(Source).Position;
      Margin := TCustomTrackBarLabels(Source).Margin;
      MinSpacing := TCustomTrackBarLabels(Source).MinSpacing;
      Levels := TCustomTrackBarLabels(Source).Levels;
      OnPaint := TCustomTrackBarLabels(Source).OnPaint;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TCustomTrackBarLabels.UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo);
var
  Sizes: TRect;
begin
  inherited;

  TrackBar.UpdatePaintInfo(TTrackBarPaintInfoState.Ticks);
  PaintInfo.LabelsRect := PaintInfo.OuterTicksRect;

  Include(PaintInfo.Valid, TTrackBarPaintInfoState.Labels);

  if (FVisible) and (FPosition <> []) then
  begin

    // Apply margin
    if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    begin
      if (TTrackBarPosition.TopLeft in FPosition) then
        Dec(PaintInfo.LabelsRect.Top, FMargin);

      if (TTrackBarPosition.BottomRight in FPosition) then
        Inc(PaintInfo.LabelsRect.Bottom, FMargin);
    end else
    begin
      if (TTrackBarPosition.TopLeft in FPosition) then
        Dec(PaintInfo.LabelsRect.Left, FMargin);

      if (TTrackBarPosition.BottomRight in FPosition) then
        Inc(PaintInfo.LabelsRect.Right, FMargin);
    end;

  end;

  PaintInfo.OuterLabelsRect := PaintInfo.LabelsRect;

  if (FVisible) and (FPosition <> []) then
  begin

    // Apply size
    GetSizes(Sizes);
    if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    begin
      if (TTrackBarPosition.TopLeft in FPosition) then
        Dec(PaintInfo.OuterLabelsRect.Top, Sizes.Top);

      if (TTrackBarPosition.BottomRight in FPosition) then
        Inc(PaintInfo.OuterLabelsRect.Bottom, Sizes.Bottom);
    end else
    begin
      if (TTrackBarPosition.TopLeft in FPosition) then
        Dec(PaintInfo.OuterLabelsRect.Left, Sizes.Left);

      if (TTrackBarPosition.BottomRight in FPosition) then
        Inc(PaintInfo.OuterLabelsRect.Right, Sizes.Right);
    end;

  end;
end;

function TCustomTrackBarLabels.GetDefaultDisplayFormats: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings;
begin
  Result := DefaultFormatStrings;
end;

function TCustomTrackBarLabels.GetElementSize: TElementSize;
var
  Sizes: TRect;
begin
  GetSizes(Sizes);

  if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
  begin
    Result.Above := Sizes.Top + FMargin;
    Result.Below := Sizes.Bottom + FMargin;
  end else
  begin
    Result.Above := Sizes.Left + Margin;
    Result.Below := Sizes.Right + FMargin;
  end;
end;

procedure TCustomTrackBarLabels.GetPaintData(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);

  function GetTextSize(const Size: TSize): integer;
  begin
    if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
      Result := Size.cx
    else
      Result := Size.cy;
  end;

  procedure ClearEveryTwo(Direction: integer; var Collision: boolean);
  var
    DoClear: boolean;
    PrevPixelPos: integer;
    PrevTextSize, CurTextSize: integer;
    i: integer;
  begin
    DoClear := True;
    PrevPixelPos := APaintData.Ticks[APaintData.ZeroIndex].PixelPos;
    PrevTextSize := GetTextSize(APaintData.Ticks[APaintData.ZeroIndex].TextSize);
    i := APaintData.ZeroIndex + Direction;
    while (i >= 0) and (i <= High(APaintData.Ticks)) do
    begin
      if (APaintData.Ticks[i].Level = 0) and (APaintData.Ticks[i].Text <> '') then
      begin
        if (DoClear) then
          APaintData.Ticks[i].Text := ''
        else
        if (not Collision) then
        begin
          CurTextSize := GetTextSize(APaintData.Ticks[i].TextSize);
          // Compare center-to-center distance against the sum of both half-widths
          if (Abs(PrevPixelPos - APaintData.Ticks[i].PixelPos) - ((PrevTextSize + CurTextSize + 1) div 2) < FMinSpacing) then // Abs() to handle Reverse
            Collision := True;
          PrevPixelPos := APaintData.Ticks[i].PixelPos;
          PrevTextSize := CurTextSize;
        end;

        DoClear := not DoClear;
      end;

      Inc(i, Direction);
    end;
  end;

var
  FormatText: string;
  i: integer;
  Level, MaxLevel: integer;
  Done: boolean;
  Position: integer;
  Value: Single;
  HasPrev: boolean;
  PrevPixelPos: integer;
  PrevTextSize, CurTextSize: integer;
  Collision: boolean;
begin
  if (not FVisible) or (FPosition = []) or (Length(APaintData.Ticks) = 0) then
    exit;

  if (APaintInfo.LabelsRect.Width <= 0) or (APaintInfo.LabelsRect.Height <= 0) then
    exit;

  // Build label texts
  Trackbar.UpdateFont;

  // Yet another chicken/egg problem here:
  // 1) For DisplayFormat with auto-decimals, the number of decimals is calculated
  //    based on the number of levels.
  // 2) Ideally, we would like to use the number of levels actually used.
  // 3) The number of levels actually used depends on the width of the label text
  //    which, when we are using auto-decimals, depends on the number of levels.
  // 4) Goto 1.
  FormatText := ResolveFormatString(APaintData);

  MaxLevel := FLevels - 1;
  Collision := False;
  Done := True;

  // Process one level at a time.
  // If we get a label collision then:
  //   1a) If we got a collision on level 0 then complete the level.
  //   1b) If we got a collision on level 1+ then discard that level.
  //   2) Ignore all later levels.
  //   3) If max level is 0 then iteratively clear every 2 labels until we no longer have collisions.
  for Level := 0 to FLevels-1 do
  begin
    HasPrev := False;
    PrevPixelPos := 0;
    PrevTextSize := 0;

    for i := 0 to High(APaintData.Ticks) do
    begin
      if (APaintData.Ticks[i].Level >= FLevels) then
        // We will not handle that level
        continue;

      if (APaintData.Ticks[i].Level > Level) then
      begin
        // Not yet; Process that level later.
        Done := False;
        continue;
      end;

      if (APaintData.Ticks[i].Level < Level) then
      begin
        // We have already handled that level
        PrevPixelPos := APaintData.Ticks[i].PixelPos;
        PrevTextSize := GetTextSize(APaintData.Ticks[i].TextSize);
        HasPrev := True;
        continue;
      end;

      if (APaintData.Ticks[i].Text = '') then
      begin
        if (DisplayFormat <> TTrackBarDisplayFormat.Text) then
        begin
          Position := APaintData.Ticks[i].Position;
          Value := Trackbar.PositionToValue(0, Position);
          try

            APaintData.Ticks[i].Text := Format(FormatText, [Position, Value]);

          except
            Visible := False;
            raise;
          end;
        end else
          APaintData.Ticks[i].Text := FormatText;
      end;

      APaintData.Ticks[i].TextSize := TrackBar.Buffer.TextExtent(APaintData.Ticks[i].Text);
      CurTextSize := GetTextSize(APaintData.Ticks[i].TextSize);

      // Compare center-to-center distance against the sum of both half-widths so
      // adjacent labels of different widths (e.g. "-100" and "0") do not overlap.
      if (HasPrev) and (Abs(PrevPixelPos - APaintData.Ticks[i].PixelPos) - ((PrevTextSize + CurTextSize + 1) div 2) < FMinSpacing) then // Abs() to handle Reverse
      begin
        // Label collision on this level; Don't go to next level
        MaxLevel := Level-1;
        Collision := True;
        if (Level > 0) then
          break;
      end;

      PrevPixelPos := APaintData.Ticks[i].PixelPos;
      PrevTextSize := CurTextSize;
      HasPrev := True;
    end;

    if (Done or Collision) then
      break;
  end;

  // If we had a collision then clear every two labels until we no longer have collisions
  if (MaxLevel <= 0) and (Collision) then
  begin
    while (Collision) do
    begin
      Collision := False;

      // Move from zero outward so we get symmetry around zero
      ClearEveryTwo(1, Collision);
      ClearEveryTwo(-1, Collision);
    end;

    MaxLevel := 0; // So we don't clear level 0 below
  end;

  for i := 0 to High(APaintData.Ticks) do
    if (APaintData.Ticks[i].Level > MaxLevel) then
      APaintData.Ticks[i].Text := '';
end;

procedure TCustomTrackBarLabels.Paint(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);
begin
  if (not FVisible) or (FPosition = []) then
    exit;

  if (APaintInfo.LabelsRect.Width <= 0) or (APaintInfo.LabelsRect.Height <= 0) then
    exit;

  if (Length(APaintData.Ticks) = 0) then
    exit;

  Trackbar.UpdateFont;

  if (DoPaint(Buffer, APaintData)) then
    exit;

  PaintLabels(Buffer, APaintInfo, APaintData);
end;

procedure TCustomTrackBarLabels.PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState);
begin
  inherited;

  case PaintInfoState of
    TTrackBarPaintInfoState.Ticks:
      InvalidatePaintInfo(TTrackBarPaintInfoState.Labels);
  end;
end;

procedure TCustomTrackBarLabels.PaintLabels(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);

  procedure PaintLabel(Index: integer);
  var
    r: TRect;
    n: integer;
    PixelPos: integer;
  begin
    PixelPos := APaintData.Ticks[Index].PixelPos;

    if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    begin
      Inc(PixelPos, APaintInfo.LabelsRect.Left);

      if (APaintData.Ticks[Index].Text <> '') then
      begin
        // Center horizontally
        n := APaintData.Ticks[Index].TextSize.cx div 2;
        r.Left := PixelPos - n;
        r.Right := PixelPos + APaintData.Ticks[Index].TextSize.cx - n;

        if (TTrackBarPosition.TopLeft in FPosition) then
        begin
          r.Bottom := APaintInfo.LabelsRect.Top;
          r.Top := r.Bottom - APaintData.Ticks[Index].TextSize.cy;
          Buffer.Textout(r, DT_SINGLELINE or DT_NOPREFIX or DT_CENTER or DT_VCENTER, APaintData.Ticks[Index].Text);
        end;

        if (TTrackBarPosition.BottomRight in FPosition) then
        begin
          r.Top := APaintInfo.LabelsRect.Bottom;
          r.Bottom := r.Top + APaintData.Ticks[Index].TextSize.cy;
          Buffer.Textout(r, DT_SINGLELINE or DT_NOPREFIX or DT_CENTER or DT_VCENTER, APaintData.Ticks[Index].Text);
        end;
      end;
    end else
    begin
      // TODO : Rotated text :-(
      Inc(PixelPos, APaintInfo.InnerTicksRect.Top);

      if (APaintData.Ticks[Index].Text <> '') then
      begin
        // Center vertically
        n := APaintData.Ticks[Index].TextSize.cy div 2;
        r.Top := PixelPos - n;
        r.Bottom := PixelPos + APaintData.Ticks[Index].TextSize.cy - n;

        if (TTrackBarPosition.TopLeft in FPosition) then
        begin
          r.Right := APaintInfo.LabelsRect.Left;
          r.Left := r.Right - APaintData.Ticks[Index].TextSize.cx;
          Buffer.Textout(r, DT_SINGLELINE or DT_NOPREFIX or DT_CENTER or DT_VCENTER, APaintData.Ticks[Index].Text);
        end;

        if (TTrackBarPosition.BottomRight in FPosition) then
        begin
          r.Left := APaintInfo.LabelsRect.Right;
          r.Right := r.Left + APaintData.Ticks[Index].TextSize.cx;
          Buffer.Textout(r, DT_SINGLELINE or DT_NOPREFIX or DT_CENTER or DT_VCENTER, APaintData.Ticks[Index].Text);
        end;
      end;
    end;
  end;

var
  i: integer;
begin
  for i := 0 to High(APaintData.Ticks) do
    PaintLabel(i);
end;

procedure TCustomTrackBarLabels.GetSizes(var Sizes: TRect);
var
  MinTextSize: TSize;
  MaxTextSize: TSize;
  TextSize: TSize;
  FormatText: string;
  s: string;
begin
  Sizes := Default(TRect);

  if (Visible) then
  begin
    // Auto-sizing based on text width is problematic;
    // 1) The trackbar width depends on the width of the text.
    // 2) For floating point values, the width of the text depends on the
    //    number of decimals shown.
    // 3) The number of decimals depends on the tick count.
    // 4) The tick count depends on the trackbar width.
    // 5) Goto 1 :-(

    TrackBar.UpdateFont;

    // We don't know the actual number of ticks at this point and they are
    // too costly to calculate (see above), so we just assume the typical
    // value of 21 (0-100, ticks every 5).
    FormatText := ResolveFormatString(21);

    // Create sample texts for min and max values
    if (DisplayFormat <> TTrackBarDisplayFormat.Text) then
    begin
      try

        s := Format(FormatText, [TrackBar.PositionMin, TrackBar.ValueMin]);
        MinTextSize := TrackBar.Buffer.TextExtent(s);

        s := Format(FormatText, [TrackBar.PositionMax, TrackBar.ValueMax]);
        MaxTextSize := TrackBar.Buffer.TextExtent(s);

      except
        Visible := False; // Prevent exception flood
        raise;
      end;
    end else
    begin
      MinTextSize := TrackBar.Buffer.TextExtent(FormatText);
      MaxTextSize := MinTextSize;
    end;

    TextSize.cx := Max(MinTextSize.cx, MaxTextSize.cx);
    TextSize.cy := Max(MinTextSize.cy, MaxTextSize.cy);

    // Note: Pure size; Margin is added in GetElementSize and UpdatePaintInfo
    if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    begin
      if (TTrackBarPosition.TopLeft in Position) then
        Sizes.Top := {Margin +} TextSize.cy;

      if (TTrackBarPosition.BottomRight in Position) then
        Sizes.Bottom := {Margin +} TextSize.cy;
    end else
    begin
      if (TTrackBarPosition.TopLeft in Position) then
        Sizes.Left := {Margin +} TextSize.cx;

      if (TTrackBarPosition.BottomRight in Position) then
        Sizes.Right := {Margin +} TextSize.cx;
    end;
  end;
end;

procedure TCustomTrackBarLabels.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  Margin := MulDiv(FMargin, NewPPI, CurrentPPI);
  MinSpacing := MulDiv(MinSpacing, NewPPI, CurrentPPI);
end;

procedure TCustomTrackBarLabels.SetLevels(Value: integer);
begin
  if (Value < 1) then
    Value := 1;

  if (FLevels = Value) then
    exit;

  FLevels := Value;

  Changed;
end;

procedure TCustomTrackBarLabels.SetMargin(Value: integer);
begin
  if (Value < 0) then
    Value := 0;

  if (FMargin = Value) then
    exit;

  FMargin := Value;

  Changed(True);
end;

procedure TCustomTrackBarLabels.SetMinSpacing(Value: integer);
begin
  if (Value < 0) then
    Value := 0;

  if (FMinSpacing = Value) then
    exit;

  FMinSpacing := Value;

  Changed;
end;

procedure TCustomTrackBarLabels.SetPosition(const Value: TTrackBarPositions);
begin
  if (FPosition = Value) then
    exit;

  FPosition := Value;

  Changed(True);
end;

procedure TCustomTrackBarLabels.Changed(ADimensionsChanged: boolean);
begin
  if (ADimensionsChanged) then
    TrackBar.InvalidatePaintInfo(TTrackBarPaintInfoState.Labels);

  inherited;
end;

function TCustomTrackBarLabels.DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarTicksPaintData): boolean;
begin
  Result := False;
  if (Assigned(FPaintHandler)) then
    FPaintHandler(Self, Buffer, APaintData, Result);
end;

function TCustomTrackBarLabels.ResolveFormatString(const APaintData: TTrackBarTicksPaintData): string;
var
  MaxTicks: integer;
  i: integer;
begin
  Result := FormatString;

  if (FDisplayFormat <> TTrackBarDisplayFormat.Text) then
  begin
    // Handle default number of decimals for Value
    // Format() is unable to handle positional parameters for the precision parameter
    // so we have to handle that externally.
    if (Pos('.*', Result) > 0) then
    begin
      MaxTicks := 0;
      for i := 0 to High(APaintData.Ticks) do
        if (APaintData.Ticks[i].Level < FLevels) then
          Inc(MaxTicks);

      Result := DoResolveFormatString(Result, MaxTicks);
    end;
  end;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarTicksStyle
//
//------------------------------------------------------------------------------
constructor TTrackBarTicksStyle.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create(ATrackbar);

  Visible := False;

  FPosition := DefaultPosition;
  FMargin := DefaultMargin;
  FMinSpacing := DefaultMinSpacing;
  FScaling := DefaultScaling;
  FOptions := DefaultOptions;
end;

class destructor TTrackBarTicksStyle.Destroy;
begin
  FTicksStyles.Free;
end;

class procedure TTrackBarTicksStyle.RegisterTicksStyle(ATicksStyle: TTrackBarTicksStyleClass);
begin
  if (FTicksStyles = nil) then
    FTicksStyles := TTrackBarTicksStyleList.Create;
  if (FTicksStyles.IndexOf(ATicksStyle) = -1) then
    FTicksStyles.Add(ATicksStyle);
end;

class procedure TTrackBarTicksStyle.UnregisterTicksStyle(ATicksStyle: TTrackBarTicksStyleClass);
begin
  if (FTicksStyles <> nil) then
    FTicksStyles.Remove(ATicksStyle);
end;

class function TTrackBarTicksStyle.StyleName: string;
const
  sCommonPrefix = 'TTrackBarTicksStyle';
begin
  if StartsText(sCommonPrefix, ClassName) then
    Result := Copy(ClassName, 1+Length(sCommonPrefix), MaxInt)
  else
    Result := ClassName;
end;

procedure TTrackBarTicksStyle.Changed(ADimensionsChanged: boolean);
begin
  if (ADimensionsChanged) then
    TrackBar.InvalidatePaintInfo(TTrackBarPaintInfoState.Ticks);

  inherited;
end;

procedure TTrackBarTicksStyle.UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo);
var
  FirstButton, LastButton: TTrackBarButtonStyle;
  ButtonSpace, HalfButtonSpace: integer;
begin
  inherited;

  TrackBar.UpdatePaintInfo(TTrackBarPaintInfoState.Track);
  PaintInfo.InnerTicksRect := PaintInfo.TrackRect;

  FirstButton := TrackBar.FirstButton;
  LastButton := TrackBar.LastButton;
  // Account for inter-button spacing (e.g. TRangeBar32.ButtonSpace) so ticks
  // align with the midpoint between rangebar thumbs across the full range.
  ButtonSpace := TrackBar.ButtonSpace;
  HalfButtonSpace := ButtonSpace div 2;

  // Physical range
  if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
  begin
    // TrackRect specifies top/left corner of pixel (i.e. bottom/right exclusive), while
    // TicksRect specifies center of pixel (i.e. bottom/right inclusive).
    Dec(PaintInfo.InnerTicksRect.Right);

    Inc(PaintInfo.InnerTicksRect.Left, FirstButton.CenterOffsetX + HalfButtonSpace);
    Inc(PaintInfo.InnerTicksRect.Right, LastButton.CenterOffsetX - (ButtonSpace - HalfButtonSpace));

    if (Visible) then
    begin
      if (TTrackBarPosition.TopLeft in FPosition) then
        Dec(PaintInfo.InnerTicksRect.Top, FMargin);

      if (TTrackBarPosition.BottomRight in FPosition) then
        Inc(PaintInfo.InnerTicksRect.Bottom, FMargin);

      PaintInfo.OuterTicksRect := PaintInfo.InnerTicksRect;

      // Derived classes will adjust OuterTicksRect for tick size
    end else
      PaintInfo.OuterTicksRect := PaintInfo.InnerTicksRect;

    PaintInfo.TicksPixelRange := PaintInfo.InnerTicksRect.Width;
  end else
  begin
    Dec(PaintInfo.InnerTicksRect.Bottom);

    Inc(PaintInfo.InnerTicksRect.Top, FirstButton.CenterOffsetX + HalfButtonSpace);
    Inc(PaintInfo.InnerTicksRect.Bottom, LastButton.CenterOffsetX - (ButtonSpace - HalfButtonSpace));

    if (Visible) then
    begin
      if (TTrackBarPosition.TopLeft in FPosition) then
        Dec(PaintInfo.InnerTicksRect.Left, FMargin);

      if (TTrackBarPosition.BottomRight in FPosition) then
        Inc(PaintInfo.InnerTicksRect.Right, FMargin);

      PaintInfo.OuterTicksRect := PaintInfo.InnerTicksRect;

      // Derived classes will adjust OuterTicksRect for tick size
    end else
      PaintInfo.OuterTicksRect := PaintInfo.InnerTicksRect;

    PaintInfo.TicksPixelRange := PaintInfo.InnerTicksRect.Height;
  end;

  Include(PaintInfo.Valid, TTrackBarPaintInfoState.Ticks);
end;

procedure TTrackBarTicksStyle.GetSizes(var Sizes: TRect);
begin
  Sizes := Default(TRect);

  if (Visible) then
  begin
    if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    begin
      if (TTrackBarPosition.TopLeft in Position) then
        Sizes.Top := Margin;

      if (TTrackBarPosition.BottomRight in Position) then
        Sizes.Bottom := Margin;
    end else
    begin
      if (TTrackBarPosition.TopLeft in Position) then
        Sizes.Left := Margin;

      if (TTrackBarPosition.BottomRight in Position) then
        Sizes.Right := Margin;
    end;

    // Derived classes will adjust Sizea for tick size
  end;
end;

procedure TTrackBarTicksStyle.GetTicks(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);
begin
  SetLength(APaintData.Ticks, 0);
end;

function TTrackBarTicksStyle.GetLabelsClass: TTrackBarLabelsClass;
begin
  Result := TTrackBarLabels;
end;

procedure TTrackBarTicksStyle.GetLevelInfo(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);
begin
  SetLength(APaintData.LevelInfo, 0);
end;

function TTrackBarTicksStyle.GetElementSize: TElementSize;
var
  Sizes: TRect;
begin
  GetSizes(Sizes);

  if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
  begin
    Result.Above := Sizes.Top;
    Result.Below := Sizes.Bottom;
  end else
  begin
    Result.Above := Sizes.Left;
    Result.Below := Sizes.Right;
  end;
end;

procedure TTrackBarTicksStyle.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarTicksStyle) then
    begin
      Position := TTrackBarTicksStyle(Source).Position;
      Margin := TTrackBarTicksStyle(Source).Margin;
      MinSpacing := TTrackBarTicksStyle(Source).MinSpacing;
      Scaling := TTrackBarTicksStyle(Source).Scaling;
      Options := TTrackBarTicksStyle(Source).Options;
      OnPaint := TTrackBarTicksStyle(Source).OnPaint;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarTicksStyle.GetPaintData(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);
begin
  // Note: Since labels rely on tick data we need to calculate levels and ticks even
  // if the ticks aren't being shown. The caller can choose not to call this method if
  // neither ticks nor labels are visible.

  if (APaintInfo.InnerTicksRect.Width < 0) or (APaintInfo.InnerTicksRect.Height < 0) then
    exit;

  GetLevelInfo(APaintInfo, APaintData);

  if (Length(APaintData.LevelInfo) = 0) then
    exit;

  GetTicks(APaintInfo, APaintData);
end;

function TTrackBarTicksStyle.DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarTicksPaintData): boolean;
begin
  Result := False;
  if (Assigned(FPaintHandler)) then
    FPaintHandler(Self, Buffer, APaintData, Result);
end;

procedure TTrackBarTicksStyle.Paint(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);
begin
  if (not FVisible) or (FPosition = []) then
    exit;

  if (TrackBar.Width <= 0) or (TrackBar.Height <= 0) then
    exit;

  if (Length(APaintData.LevelInfo) = 0) then
    exit;

  if (Length(APaintData.Ticks) = 0) then
    exit;

  if (DoPaint(Buffer, APaintData)) then
    exit;

  PaintTicks(Buffer, APaintInfo, APaintData);
end;

procedure TTrackBarTicksStyle.PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState);
begin
  inherited;

  case PaintInfoState of
    TTrackBarPaintInfoState.Track:
      InvalidatePaintInfo(TTrackBarPaintInfoState.Ticks);
  end;
end;

procedure TTrackBarTicksStyle.PaintTicks(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);

  procedure PaintTick(Index: integer);
  var
    PixelPos: integer;
    LevelInfo: TTicksLevelInfo;
  begin
    PixelPos := APaintData.Ticks[Index].PixelPos;
    LevelInfo := APaintData.LevelInfo[APaintData.Ticks[Index].Level];

    if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    begin
      Inc(PixelPos, APaintInfo.InnerTicksRect.Left);


      if (TTrackBarPosition.TopLeft in FPosition) then
        // If Track.Size=0 then Top=Bottom and the two tick segments will overlap vertically
        // unless we move one of them 1 pixel. We do this with Top-1
        Buffer.VertLineS(PixelPos, APaintInfo.InnerTicksRect.Top-1, APaintInfo.InnerTicksRect.Top-1 - (LevelInfo.Size - 1), LevelInfo.Color);

      if (TTrackBarPosition.BottomRight in FPosition) then
        Buffer.VertLineS(PixelPos, APaintInfo.InnerTicksRect.Bottom, APaintInfo.InnerTicksRect.Bottom + (LevelInfo.Size - 1), LevelInfo.Color);
    end else
    begin
      Inc(PixelPos, APaintInfo.InnerTicksRect.Top);

      if (TTrackBarPosition.TopLeft in FPosition) then
        Buffer.HorzLineS(APaintInfo.InnerTicksRect.Left-1, PixelPos, APaintInfo.InnerTicksRect.Left-1 - (LevelInfo.Size - 1), LevelInfo.Color);

      if (TTrackBarPosition.BottomRight in FPosition) then
        Buffer.HorzLineS(APaintInfo.InnerTicksRect.Right, PixelPos, APaintInfo.InnerTicksRect.Right + (LevelInfo.Size - 1), LevelInfo.Color);
    end;
  end;

var
  i: integer;
begin
  for i := 0 to High(APaintData.Ticks) do
    PaintTick(i);
end;

procedure TTrackBarTicksStyle.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  Margin := MulDiv(FMargin, NewPPI, CurrentPPI);
  MinSpacing := MulDiv(MinSpacing, NewPPI, CurrentPPI);
end;

procedure TTrackBarTicksStyle.SetOptions(const Value: TTrackBarTicksOptions);
begin
  if (FOptions = Value) then
    exit;

  FOptions := Value;

  Changed;
end;

procedure TTrackBarTicksStyle.SetMargin(Value: integer);
begin
  if (Value < 0) then
    Value := 0;

  if (FMargin = Value) then
    exit;

  FMargin := Value;

  Changed(True);
end;

procedure TTrackBarTicksStyle.SetMinSpacing(Value: integer);
begin
  if (Value < 0) then
    Value := 0;

  if (FMinSpacing = Value) then
    exit;

  FMinSpacing := Value;

  Changed;
end;

procedure TTrackBarTicksStyle.SetPosition(const Value: TTrackBarPositions);
begin
  if (FPosition = Value) then
    exit;

  FPosition := Value;

  Changed(True);
end;

procedure TTrackBarTicksStyle.SetScaling(Value: TTrackBarTicksScalings);
begin
  if (Value = []) then
     Value := DefaultScaling;

  if (FScaling = Value) then
    exit;

  FScaling := Value;

  Changed;
end;

procedure TTrackBarTicksStyle.SetLabels(Value: TCustomTrackBarLabels);
begin
  FLabels := Value;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarTicksStyleSimple
//
//------------------------------------------------------------------------------
constructor TTrackBarTicksStyleSimple.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;
  FFrequency := DefaultFrequency;
  FSize := DefaultSize;
  FColor := DefaultColor;
end;

procedure TTrackBarTicksStyleSimple.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarTicksStyleSimple) then
    begin
      Frequency := TTrackBarTicksStyleSimple(Source).Frequency;
      Size := TTrackBarTicksStyleSimple(Source).Size;
      Color := TTrackBarTicksStyleSimple(Source).Color;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarTicksStyleSimple.GetLevelInfo(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);
begin
  if (Size > 0) then
  begin
    SetLength(APaintData.LevelInfo, 1);
    APaintData.LevelInfo[0].Size := Size;
    APaintData.LevelInfo[0].Color := FTrackBar.GetItemColor(TColorSchemeElement.TickMajor, APaintInfo.State, FColor);
  end else
    SetLength(APaintData.LevelInfo, 0);
end;

procedure TTrackBarTicksStyleSimple.GetSizes(var Sizes: TRect);
begin
  inherited;

  if (Visible) then
  begin
    if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    begin
      if (TTrackBarPosition.TopLeft in Position) then
        Sizes.Top := Sizes.Top + Size;

      if (TTrackBarPosition.BottomRight in Position) then
        Sizes.Bottom := Sizes.Bottom + Size;
    end else
    begin
      if (TTrackBarPosition.TopLeft in Position) then
        Sizes.Left := Sizes.Left + Size;

      if (TTrackBarPosition.BottomRight in Position) then
        Sizes.Right := Sizes.Right + Size;
    end;
  end;
end;

procedure TTrackBarTicksStyleSimple.GetTicks(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);
var
  i: integer;
  PositionRange: integer;
  TickCount: Cardinal;
  Tick: integer;
  ActualFrequency: integer;
begin
  PositionRange := Trackbar.PositionMax - Trackbar.PositionMin;
  if (PositionRange = 0) then
  begin
    SetLength(APaintData.Ticks, 0);
    exit;
  end;

  ActualFrequency := FFrequency;
  if (ActualFrequency <= 0) then
    ActualFrequency := PositionRange;

  TickCount := (PositionRange div ActualFrequency) + 1;
  if (PositionRange mod ActualFrequency <> 0) then
    Inc(TickCount);

  SetLength(APaintData.Ticks, TickCount);

  for i := 0 to TickCount - 2 do
  begin
    Tick := Trackbar.PositionMin + i * ActualFrequency;
    APaintData.Ticks[i].Position := Tick;
    APaintData.Ticks[i].Level := 0;
    APaintData.Ticks[i].Ratio := (Tick - Trackbar.PositionMin) / PositionRange;
    if (TrackBar.Reverse) then
      APaintData.Ticks[i].Ratio := 1 - APaintData.Ticks[i].Ratio;
    APaintData.Ticks[i].PixelPos := Round(APaintInfo.TicksPixelRange * APaintData.Ticks[i].Ratio);
  end;

  // Last tick is always PositionMax
  APaintData.Ticks[TickCount - 1].Position := Trackbar.PositionMax;
  APaintData.Ticks[TickCount - 1].Level := 0;
  APaintData.Ticks[TickCount - 1].Ratio := 1.0;
  if (TrackBar.Reverse) then
    APaintData.Ticks[TickCount - 1].Ratio := 0.0;
  APaintData.Ticks[TickCount - 1].PixelPos := Round(APaintInfo.TicksPixelRange * APaintData.Ticks[TickCount - 1].Ratio);

  APaintData.ZeroIndex := 0;
  for i := 0 to TickCount - 1 do
    if (APaintData.Ticks[i].Position = 0) then
    begin
      APaintData.ZeroIndex := i;
      break;
    end;
end;

procedure TTrackBarTicksStyleSimple.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;

  SetTickSize(MulDiv(FSize, NewPPI, CurrentPPI));
end;

procedure TTrackBarTicksStyleSimple.SetColor(const Value: TColor32);
begin
  if (FColor = Value) then
    exit;

  FColor := Value;
  Changed;
end;

procedure TTrackBarTicksStyleSimple.SetFrequency(Value: integer);
begin
  if (FFrequency = Value) then
    exit;

  FFrequency := Value;
  Changed;
end;


procedure TTrackBarTicksStyleSimple.SetTickSize(Value: integer);
begin
  if (Value < 0) then
    Value := 0;

  if (FSize = Value) then
    exit;

  FSize := Value;
  Changed(True);
end;

procedure TTrackBarTicksStyleSimple.UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo);
begin
  inherited;

  if (not Visible) then
    exit;

  if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
  begin
    if (TTrackBarPosition.TopLeft in FPosition) then
      Dec(PaintInfo.OuterTicksRect.Top, Size);

    if (TTrackBarPosition.BottomRight in FPosition) then
      Inc(PaintInfo.OuterTicksRect.Bottom, Size);
  end else
  begin
    if (TTrackBarPosition.TopLeft in FPosition) then
      Dec(PaintInfo.OuterTicksRect.Left, Size);

    if (TTrackBarPosition.BottomRight in FPosition) then
      Inc(PaintInfo.OuterTicksRect.Right, Size);
  end;
end;

//------------------------------------------------------------------------------
//
//      TTrackBarTicksStyleAdvanced
//
//------------------------------------------------------------------------------
procedure TTrackBarTicksStyleAdvanced.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarTicksStyleAdvanced) then
    begin
      MinSpacing := TTrackBarTicksStyleAdvanced(Source).MinSpacing;
      Levels := TTrackBarTicksStyleAdvanced(Source).Levels;
      Scaling := TTrackBarTicksStyleAdvanced(Source).Scaling;
      Options := TTrackBarTicksStyleAdvanced(Source).Options;
      MinorColor := TTrackBarTicksStyleAdvanced(Source).MinorColor;
      MajorColor := TTrackBarTicksStyleAdvanced(Source).MajorColor;
      MinorSize := TTrackBarTicksStyleAdvanced(Source).MinorSize;
      MajorSize := TTrackBarTicksStyleAdvanced(Source).MajorSize;
    end;
  finally
    EndUpdate;
  end;
end;

constructor TTrackBarTicksStyleAdvanced.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited;

  FLevels := DefaultLevels;
  FColor[mmMajor] := clDefault32;
  FColor[mmMinor] := clDefault32;
  FSize[mmMajor] := DefaultSizeMajor;
  FSize[mmMinor] := DefaultSizeMinor;
end;

function TTrackBarTicksStyleAdvanced.GetColor(Index: integer): TColor32;
begin
  Result := FColor[Index];
end;

procedure TTrackBarTicksStyleAdvanced.GetLevelInfo(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);
var
  PaintMajor, PaintMinor: boolean;
  Size: integer;
  i: integer;
  ResolvedMajor, ResolvedMinor: TColor32;
begin
  // The size specifies the ending point relative to InnerRect, going outward.
  // Both major and minor ticks are optional.
  PaintMajor := (FSize[mmMajor] > 0);
  PaintMinor := (FSize[mmMinor] > 0);

  ResolvedMajor := FTrackBar.GetItemColor(TColorSchemeElement.TickMajor, APaintInfo.State, FColor[mmMajor]);
  ResolvedMinor := FTrackBar.GetItemColor(TColorSchemeElement.TickMinor, APaintInfo.State, FColor[mmMinor]);

  // If we have both a major and a minor size then we can use the
  // tick levels to interpolate between them. Correspondingly, we
  // also use it to interpolate between the major and minor colors.
  //
  // The level values goes from 0 to FLevels-1 where 0 corresponds to the
  // major size and FLevels-1 corresponds to the minor size.
  if (PaintMajor and PaintMinor) and (FLevels > 1) then
  begin
    SetLength(APaintData.LevelInfo, FLevels);
    Size := FSize[mmMajor] - FSize[mmMinor];
    for i := 0 to FLevels-1 do
    begin
      APaintData.LevelInfo[i].Size := FSize[mmMinor] + MulDiv(Size, FLevels - 1 - i, FLevels - 1);
      APaintData.LevelInfo[i].Color := CombineReg(ResolvedMajor, ResolvedMinor, MulDiv(255, FLevels - 1 - i, FLevels - 1));
    end;
  end else
  if (PaintMajor or PaintMinor) then
  begin
    SetLength(APaintData.LevelInfo, 1);
    if (PaintMajor) then
    begin
      APaintData.LevelInfo[0].Size := FSize[mmMajor];
      APaintData.LevelInfo[0].Color := ResolvedMajor;
    end else
    begin
      APaintData.LevelInfo[0].Size := FSize[mmMinor];
      APaintData.LevelInfo[0].Color := ResolvedMinor;
    end;
  end else
    SetLength(APaintData.LevelInfo, 0);
end;

procedure TTrackBarTicksStyleAdvanced.GetSizes(var Sizes: TRect);
begin
  inherited;

  if (Visible) then
  begin
    if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    begin
      if (TTrackBarPosition.TopLeft in Position) then
        Sizes.Top := Sizes.Top + MajorSize;

      if (TTrackBarPosition.BottomRight in Position) then
        Sizes.Bottom := Sizes.Bottom + MajorSize;
    end else
    begin
      if (TTrackBarPosition.TopLeft in Position) then
        Sizes.Left := Sizes.Left + MajorSize;

      if (TTrackBarPosition.BottomRight in Position) then
        Sizes.Right := Sizes.Right + MajorSize;
    end;
  end;
end;

procedure TTrackBarTicksStyleAdvanced.GetTicks(const APaintInfo: TTrackBarPaintInfo; var APaintData: TTrackBarTicksPaintData);
var
  i: integer;
  PositionRange: integer;
  Scale: Int64; // Int64 to guard against overflows in the while loop
  ScaleFactor: Int64; // ditto
  TickInterval: Int64; // ditto
  TickCount: Cardinal;
  PixelsPerPosition: Single;
  NegativeTickCount, PositiveTickCount: integer;
  NegativeRemainder, PositiveRemainder: integer;
  FirstTick, LastTick: integer;
  ExtremeMin, ExtremeMax: boolean;
  Tick: integer;
  Scaling: TTrackBarTicksScaling;
  NextScaleFactorFactor: integer;
const
  Scales: array[TTrackBarTicksScaling] of Single = (2.5, 5, 10, 25, 50, 100);
begin
  SetLength(APaintData.Ticks, 0);

  (*
  ** Find the optimal tick interval;
  **
  ** Scale SmallChange by 1, 2, 5, 10, 25, etc. until the distance
  ** between ticks is at least MinSpacing.
  *)
  PositionRange := Trackbar.PositionMax - Trackbar.PositionMin;
  if (PositionRange = 0) then
    exit;

  PixelsPerPosition := APaintInfo.TicksPixelRange / PositionRange;
  if (PixelsPerPosition <= 0) then
    exit;

  TickInterval := Max(1, Abs(TrackBar.SmallChange));
  ScaleFactor := 1;

  while (PixelsPerPosition * TickInterval < FMinSpacing) do
  begin
    NextScaleFactorFactor := 10;

    for Scaling in FScaling do
    begin
      Scale := Trunc(Scales[Scaling] * ScaleFactor);

      if (PixelsPerPosition * TickInterval * Scale >= FMinSpacing) then
      begin
        TickInterval := Max(1, TickInterval * Scale);
        if (TickInterval >= PositionRange) then
          exit; // No ticks possible
        break;
      end;

      if (Scaling > TTrackBarTicksScaling.Scale10) then
        NextScaleFactorFactor := 100;
    end;

    ScaleFactor := ScaleFactor * NextScaleFactorFactor;
  end;


  (*
  ** Determine number of ticks.
  **
  ** This has been generalized to handle both the case where
  ** PositionMin is negative and PositionMax is positive, and
  ** the cases where they have the same sign.
  *)
  NegativeTickCount := Trackbar.PositionMin div TickInterval;
  NegativeRemainder := Trackbar.PositionMin - NegativeTickCount * TickInterval;

  PositiveTickCount := Trackbar.PositionMax div TickInterval;
  PositiveRemainder := Trackbar.PositionMax - PositiveTickCount * TickInterval;

  TickCount := PositiveTickCount - NegativeTickCount + 1;

  // If PositionMin doesn't lie on a tick interval then we add it as a separate tick.
  ExtremeMin := (TTrackBarTicksOption.FractionalExtremes in FOptions) and (NegativeRemainder <> 0);
  if (ExtremeMin) then
    Inc(TickCount); // Make room for extra PositionMin tick

  // If PositionMax doesn't lie on a tick interval then we add it as a separate tick.
  ExtremeMax := (TTrackBarTicksOption.FractionalExtremes in FOptions) and (PositiveRemainder <> 0);
  if (ExtremeMax) then
    Inc(TickCount); // Make room for extra PositionMax tick


  (*
  ** Populate tick list.
  **
  ** First and last tick is mandatory.
  ** If we cross from negative to positive, then the zero is mandatory too.
  *)
  SetLength(APaintData.Ticks, TickCount);
  FirstTick := 0;
  LastTick := High(APaintData.Ticks);

  if (ExtremeMin) then
  begin
    ExtremeMin := True;
    APaintData.Ticks[FirstTick].Position := Trackbar.PositionMin;
    APaintData.Ticks[FirstTick].Level := 0; // Major
    Inc(FirstTick);
  end;

  if (ExtremeMax) then
  begin
    APaintData.Ticks[LastTick].Position := Trackbar.PositionMax;
    APaintData.Ticks[LastTick].Level := 0; // Major
    Dec(LastTick);
  end;

  // Save index of position zero tick
  APaintData.ZeroIndex := EnsureRange(FirstTick - NegativeTickCount, 0, High(APaintData.Ticks));

  // Add all the ticks that lie on an interval
  Tick := NegativeTickCount * TickInterval;

  for i := FirstTick to LastTick do
  begin
    APaintData.Ticks[i].Position := Tick;
    Inc(Tick, TickInterval);
  end;

  // Apply levels
  if (FLevels > 1) then
  begin
    // If we have both a negative and a positive part then we need
    // to ensure that the levels are symmetrical around zero. We do
    // this by only generating levels for the largest part and then
    // mirror those levels onto the smaller part.
    if (NegativeTickCount < 0) and (PositiveTickCount > 0) then
    begin
      NegativeTickCount := -NegativeTickCount; // Just to make the following less confusing; Trust me

      if (PositiveTickCount >= NegativeTickCount) then
      begin
        // Create positive ticks
        MakeRuler(PositiveTickCount+1, FLevels, APaintData.Ticks, FirstTick + NegativeTickCount);

        // Mirror to negative
        for i := 1 to NegativeTickCount do
          APaintData.Ticks[FirstTick + NegativeTickCount - i].Level := APaintData.Ticks[FirstTick + NegativeTickCount + i].Level;
      end else
      begin
        // Create negative ticks
        MakeRuler(NegativeTickCount+1, FLevels, APaintData.Ticks, FirstTick + NegativeTickCount, -1);

        // Mirror to positive
        for i := 1 to PositiveTickCount do
          APaintData.Ticks[FirstTick + NegativeTickCount + i].Level := APaintData.Ticks[FirstTick + NegativeTickCount - i].Level;
      end;

      // Don't show extreme majors if we already added a fractional major
      if (TTrackBarTicksOption.ExtremesAreMajor in FOptions) then
      begin
        if (not ExtremeMin) then
          APaintData.Ticks[0].Level := 0;

        if (not ExtremeMax) then
          APaintData.Ticks[High(APaintData.Ticks)].Level := 0;
      end;
    end else
    begin
      MakeRuler(LastTick-FirstTick+1, FLevels, APaintData.Ticks, FirstTick);

      // Don't show extreme majors if we already added a fractional major
      if (TTrackBarTicksOption.ExtremesAreMajor in FOptions) and (not ExtremeMax) then
        APaintData.Ticks[High(APaintData.Ticks)].Level := 0;
    end;
  end;

  // Calculate ratio and PixelPos
  for i := 0 to High(APaintData.Ticks) do
  begin
    APaintData.Ticks[i].Ratio := (APaintData.Ticks[i].Position - TrackBar.PositionMin) / PositionRange;

    if (TrackBar.Reverse) then
      APaintData.Ticks[i].Ratio := 1 - APaintData.Ticks[i].Ratio;

    APaintData.Ticks[i].PixelPos := Round(APaintInfo.TicksPixelRange * APaintData.Ticks[i].Ratio);
  end;
end;

function TTrackBarTicksStyleAdvanced.GetTickSize(Index: integer): integer;
begin
  Result := FSize[Index];
end;

procedure TTrackBarTicksStyleAdvanced.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  SetTickSize(0, MulDiv(FSize[0], NewPPI, CurrentPPI));
  SetTickSize(1, MulDiv(FSize[1], NewPPI, CurrentPPI));
end;

procedure TTrackBarTicksStyleAdvanced.SetColor(Index: integer; const Value: TColor32);
begin
  if (FColor[Index] = Value) then
    exit;

  FColor[Index] := Value;

  Changed;
end;

procedure TTrackBarTicksStyleAdvanced.SetLevels(Value: integer);
begin
  if (Value < 1) then
    Value := 1;

  if (FLevels = Value) then
    exit;

  FLevels := Value;

  Changed;
end;

procedure TTrackBarTicksStyleAdvanced.SetTickSize(Index, Value: integer);
begin
  if (Value < 0) then
    Value := 0;

  if (FSize[Index] = Value) then
    exit;

  FSize[Index] := Value;

  Changed(True);
end;


procedure TTrackBarTicksStyleAdvanced.UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo);
begin
  inherited;

  if (not Visible) then
    exit;

  if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
  begin
    if (TTrackBarPosition.TopLeft in FPosition) then
      Dec(PaintInfo.OuterTicksRect.Top, MajorSize);

    if (TTrackBarPosition.BottomRight in FPosition) then
      Inc(PaintInfo.OuterTicksRect.Bottom, MajorSize);
  end else
  begin
    if (TTrackBarPosition.TopLeft in FPosition) then
      Dec(PaintInfo.OuterTicksRect.Left, MajorSize);

    if (TTrackBarPosition.BottomRight in FPosition) then
      Inc(PaintInfo.OuterTicksRect.Right, MajorSize);
  end;
end;

//------------------------------------------------------------------------------
//
//      TCustomTrackBarCaption
//
//------------------------------------------------------------------------------
// A single caption. Owned and managed by TCustomTrackBarCaptions.
//------------------------------------------------------------------------------
constructor TCustomTrackBarCaption.Create(ATrackBarCaptions: TCustomTrackBarCaptions);
begin
  inherited Create(ATrackBarCaptions.Trackbar);

  FCaptions := ATrackBarCaptions;
end;

function TCustomTrackBarCaption.GetDefaultDisplayFormats: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings;
begin
  Result := FCaptions.GetDefaultDisplayFormats;
end;

function TCustomTrackBarCaption.GetDisplayValue: string;
var
  FormatText: string;
  Position1, Position2: integer;
  Value1, Value2: Single;
begin
  Result := '';

  if (not Visible) then
    exit;

  if (DisplayFormat <> TTrackBarDisplayFormat.Text) then
  begin

    FormatText := ResolveFormatString(21);

    if (TrackBar.ButtonCount >= 1) then
    begin
      Position1 := TrackBar.Positions[0];
      Value1 := Trackbar.Values[0];

      if (TrackBar.ButtonCount > 1) then // Handle range values
      begin
        Position2 := TrackBar.Positions[1];
        Value2 := Trackbar.Values[1];
      end else
      begin
        Position2 := Position1;
        Value2 := Value1;
      end;
      try

        Result := Format(FormatText, [Position1, Value1, Position2, Value2, TrackBar.PositionMin, TrackBar.ValueMin, TrackBar.PositionMax, TrackBar.ValueMax]);

      except
        Visible := False;
        raise;
      end;
    end else
      Result := FormatText;

  end else
    Result := FormatString;
end;

function TCustomTrackBarCaption.GetElementSize: TElementSize;
var
  Size: integer;
begin
  Result := Default(TElementSize);

  if (not Visible) then
    exit;

  if (Trackbar.Orientation = TTrackBarOrientation.Horizontal) then
    Size := GetSize.cy
  else
    Size := GetSize.cx;

  if (FCaptions.Position = TTrackBarCaptionPosition.AboveLeft) then
    Result.Above := Size
  else
    Result.Below := Size;
end;

function TCustomTrackBarCaption.GetSize: TSize;
var
  FormatText: string;
  SampleText: string;
  SampleSize: TSize;
begin
  Result := Default(TSize);

  if (not Visible) or (FormatString = '') then
    exit;

  Trackbar.UpdateFont;

  if (DisplayFormat = TTrackBarDisplayFormat.Text) then
  begin
    Result := Trackbar.Buffer.TextExtent(FormatString);
    exit;
  end;

  // Measure formatted min, max, and current display strings rather than the
  // raw FormatString so vertical auto-sizing accurately reflects actual text width.
  FormatText := ResolveFormatString(21);
  try
    SampleText := Format(FormatText, [
      TrackBar.PositionMin, TrackBar.ValueMin,
      TrackBar.PositionMin, TrackBar.ValueMin,
      TrackBar.PositionMin, TrackBar.ValueMin,
      TrackBar.PositionMax, TrackBar.ValueMax]);
    Result := Trackbar.Buffer.TextExtent(SampleText);

    SampleText := Format(FormatText, [
      TrackBar.PositionMax, TrackBar.ValueMax,
      TrackBar.PositionMax, TrackBar.ValueMax,
      TrackBar.PositionMin, TrackBar.ValueMin,
      TrackBar.PositionMax, TrackBar.ValueMax]);
    SampleSize := Trackbar.Buffer.TextExtent(SampleText);
    Result.cx := Max(Result.cx, SampleSize.cx);
    Result.cy := Max(Result.cy, SampleSize.cy);
  except
    Visible := False;
    raise;
  end;

  SampleText := GetDisplayValue;
  if (SampleText <> '') then
  begin
    SampleSize := Trackbar.Buffer.TextExtent(SampleText);
    Result.cx := Max(Result.cx, SampleSize.cx);
    Result.cy := Max(Result.cy, SampleSize.cy);
  end;
end;

{ TMinMaxTrackBarCaption }

constructor TMinMaxTrackBarCaption.Create(ACaptions: TCustomTrackBarCaptions);
begin
  inherited;
  Visible := False;
  DisplayFormat := TTrackBarDisplayFormat.Text;
  FormatString := '';
end;

//------------------------------------------------------------------------------
//
//      TCustomTrackBarCaptions
//
//------------------------------------------------------------------------------
constructor TCustomTrackBarCaptions.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create(ATrackbar);

  Visible := False;

  FPosition := TTrackBarCaptionPosition.AboveLeft;
  FMargin := DefaultMargin;

  FCaptionValue := TValueTrackBarCaption.Create(Self);
  FCaptionMin := TMinMaxTrackBarCaption.Create(Self);
  FCaptionMax := TMinMaxTrackBarCaption.Create(Self);
end;

destructor TCustomTrackBarCaptions.Destroy;
begin
  FCaptionValue.Free;
  FCaptionMin.Free;
  FCaptionMax.Free;

  inherited;
end;

procedure TCustomTrackBarCaptions.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TCustomTrackBarCaptions) then
    begin
      CaptionValue.Assign(TCustomTrackBarCaptions(Source).CaptionValue);
      CaptionMin.Assign(TCustomTrackBarCaptions(Source).CaptionMin);
      CaptionMax.Assign(TCustomTrackBarCaptions(Source).CaptionMax);
      Position := TCustomTrackBarCaptions(Source).Position;
      Margin := TCustomTrackBarCaptions(Source).Margin;
      TextWidth := TCustomTrackBarCaptions(Source).TextWidth;
      OnPaint := TCustomTrackBarCaptions(Source).OnPaint;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TCustomTrackBarCaptions.Changed(ADimensionsChanged: boolean);
begin
  if (ADimensionsChanged) then
    TrackBar.InvalidatePaintInfo(TTrackBarPaintInfoState.Captions);

  inherited;
end;

function TCustomTrackBarCaptions.DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarCaptionsPaintData): boolean;
begin
  Result := False;
  if (Assigned(FPaintHandler)) then
    FPaintHandler(Self, Buffer, APaintData, Result);
end;

function TCustomTrackBarCaptions.GetElementSize: TElementSize;
begin
  Result := Default(TElementSize);

  if (not Visible) or ((not FCaptionValue.Visible) and (not FCaptionMin.Visible) and (not FCaptionMax.Visible)) then
    exit;

  Result := TElementSize.Max(FCaptionValue.GetElementSize, FCaptionMin.GetElementSize, FCaptionMax.GetElementSize);

  if (Trackbar.Orientation = TTrackBarOrientation.Vertical) then
  begin
    if (Result.Above <> 0) and (FTextWidth <> 0) then
      Result.Above := FTextWidth;

    if (Result.Below <> 0) and (FTextWidth <> 0) then
      Result.Below := FTextWidth;
  end;

  if (FPosition = TTrackBarCaptionPosition.AboveLeft) then
    Inc(Result.Above, Margin)
  else
    Inc(Result.Below, Margin);
end;

procedure TCustomTrackBarCaptions.GetSizes(var Sizes: TRect);
var
  TextSizeValue: TSize;
  TextSizeMin: TSize;
  TextSizeMax: TSize;
  TextSize: integer;
begin
  Sizes := Default(TRect);

  if (not Visible) or ((not FCaptionValue.Visible) and (not FCaptionMin.Visible) and (not FCaptionMax.Visible)) then
    exit;

  TextSizeValue := FCaptionValue.GetSize;
  TextSizeMin := FCaptionMin.GetSize;
  TextSizeMax := FCaptionMax.GetSize;

  // Note: Pure size; Margin is added in GetElementSize and UpdatePaintInfo
    if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
  begin
    TextSize := GR32_LowLevel.Max(TextSizeMin.cy, TextSizeMax.cy, TextSizeValue.cy);

    // TODO : Rotate
    if (Position = TTrackBarCaptionPosition.AboveLeft) then
      Inc(Sizes.Top, TextSize {+ Margin})
    else
      Inc(Sizes.Bottom, TextSize {+ Margin});
  end else
  begin
    if (FTextWidth <> 0) then
      TextSize := FTextWidth
    else
      TextSize := GR32_LowLevel.Max(TextSizeMin.cx, TextSizeMax.cx, TextSizeValue.cx);

    if (Position = TTrackBarCaptionPosition.AboveLeft) then
      Inc(Sizes.Left, TextSize {+ Margin})
    else
      Inc(Sizes.Right, TextSize {+ Margin});
  end;
end;

procedure TCustomTrackBarCaptions.Paint(Buffer: TBitmap32; const APaintInfo: TTrackBarPaintInfo);
type
  THorAlign = (Left, Center, Right);
  TVerAlign = (Top, Center, Bottom);

const
  HorFlags: array[boolean, THorAlign] of Cardinal = ( // First dimension is TrackBar.Reversed
    (DT_LEFT, DT_CENTER, DT_RIGHT),
    (DT_RIGHT, DT_CENTER, DT_LEFT));

  VerFlags: array[boolean, TVerAlign] of Cardinal = ( // First dimension is TrackBar.Reversed
    (DT_TOP, DT_VCENTER, DT_BOTTOM),
    (DT_BOTTOM, DT_VCENTER, DT_TOP));

  procedure DrawText(var r: TRect; HorAlign: THorAlign; HorReverse: boolean; VerAlign: TVerAlign; VerReverse: boolean; const s: string);
  var
    Flags: Cardinal;
  begin
    if (s = '') then
      exit;

    Flags := DT_SINGLELINE or DT_NOPREFIX;

    Flags := Flags or HorFlags[HorReverse, HorAlign];
    Flags := Flags or VerFlags[VerReverse, VerAlign];

    Buffer.Textout(r, Flags, s);
  end;

var
  PaintData: TTrackBarCaptionsPaintData;
  r: TRect;
  HorAlign: THorAlign;
begin
  if (not FVisible) then
    exit;

  if (APaintInfo.CaptionRect.Width <= 0) or (APaintInfo.CaptionRect.Height <= 0) then
    exit;

  Trackbar.UpdateFont;

  PaintData.CaptionRect := APaintInfo.CaptionRect;

  PaintData.CaptionValue := FCaptionValue.DisplayValue;
  PaintData.CaptionMin := FCaptionMin.DisplayValue;
  PaintData.CaptionMax := FCaptionMax.DisplayValue;

  if (DoPaint(Buffer, PaintData)) then
    exit;

  r := PaintData.CaptionRect;

  if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
  begin
    DrawText(r, THorAlign.Left, TrackBar.Reverse, TVerAlign.Center, False, PaintData.CaptionMin);
    DrawText(r, THorAlign.Center, TrackBar.Reverse, TVerAlign.Center, False, PaintData.CaptionValue);
    DrawText(r, THorAlign.Right, TrackBar.Reverse, TVerAlign.Center, False, PaintData.CaptionMax);
  end else
  begin
    if (Position = TTrackBarCaptionPosition.AboveLeft) then
      HorAlign := THorAlign.Right
    else
      HorAlign := THorAlign.Left;
    DrawText(r, HorAlign, False, TVerAlign.Top, TrackBar.Reverse, PaintData.CaptionMin);
    DrawText(r, HorAlign, False, TVerAlign.Center, TrackBar.Reverse, PaintData.CaptionValue);
    DrawText(r, HorAlign, False, TVerAlign.Bottom, TrackBar.Reverse, PaintData.CaptionMax);
  end;
end;

procedure TCustomTrackBarCaptions.PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState);
begin
  inherited;

  case PaintInfoState of
    TTrackBarPaintInfoState.Labels:
      InvalidatePaintInfo(TTrackBarPaintInfoState.Captions);
  end;
end;

procedure TCustomTrackBarCaptions.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  Margin := MulDiv(Margin, NewPPI, CurrentPPI);
  TextWidth := MulDiv(TextWidth, NewPPI, CurrentPPI);
end;

procedure TCustomTrackBarCaptions.SetCaptionMax(const Value: TMinMaxTrackBarCaption);
begin
  FCaptionMax.Assign(Value);
  Changed;
end;

procedure TCustomTrackBarCaptions.SetCaptionMin(const Value: TMinMaxTrackBarCaption);
begin
  FCaptionMin.Assign(Value);
  Changed;
end;

procedure TCustomTrackBarCaptions.SetCaptionValue(const Value: TValueTrackBarCaption);
begin
  FCaptionValue.Assign(Value);
  Changed;
end;

procedure TCustomTrackBarCaptions.SetMargin(Value: integer);
begin
  if (Value < 0) then
    Value := 0;

  if (FMargin = Value) then
    exit;

  FMargin := Value;

  Changed(True);
end;

procedure TCustomTrackBarCaptions.SetTextWidth(const Value: integer);
begin
  if (FTextWidth = Value) then
    exit;

  FTextWidth := Max(0, Value);

  Changed(True);
end;

procedure TCustomTrackBarCaptions.SetPosition(const Value: TTrackBarCaptionPosition);
begin
  if (FPosition = Value) then
    exit;

  FPosition := Value;

  Changed(True);
end;

procedure TCustomTrackBarCaptions.UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo);
var
  Sizes: TRect;
  ActualMargin: integer;
begin
  inherited;

  TrackBar.UpdatePaintInfo(TTrackBarPaintInfoState.Labels);

  GetSizes(Sizes);

  if (Visible) then
    ActualMargin := Margin
  else
    ActualMargin := 0;

  // Position captions relative to labels
  PaintInfo.CaptionRect := PaintInfo.OuterLabelsRect;

  if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
  begin
    if (Position = TTrackBarCaptionPosition.AboveLeft) then
    begin
      PaintInfo.CaptionRect.Bottom := PaintInfo.OuterLabelsRect.Top - ActualMargin;
      PaintInfo.CaptionRect.Top := PaintInfo.CaptionRect.Bottom - Sizes.Top;
    end else
    begin
      PaintInfo.CaptionRect.Top := PaintInfo.OuterLabelsRect.Bottom + ActualMargin;
      PaintInfo.CaptionRect.Bottom := PaintInfo.CaptionRect.Top + Sizes.Bottom;
    end;
  end else
  begin
    if (Position = TTrackBarCaptionPosition.AboveLeft) then
    begin
      PaintInfo.CaptionRect.Right := PaintInfo.OuterLabelsRect.Left - ActualMargin;
      PaintInfo.CaptionRect.Left := PaintInfo.CaptionRect.Right - Sizes.Left;
    end else
    begin
      PaintInfo.CaptionRect.Left := PaintInfo.OuterLabelsRect.Right + ActualMargin;
      PaintInfo.CaptionRect.Right := PaintInfo.CaptionRect.Left + Sizes.Right;
    end;
  end;

  Include(PaintInfo.Valid, TTrackBarPaintInfoState.Captions);
end;


//------------------------------------------------------------------------------
//
//      TTrackBarToolTip
//
//------------------------------------------------------------------------------
constructor TTrackBarToolTip.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create(ATrackbar);

  FPosition := TTrackBarToolTipPosition.AboveLeft;
  FOffset := DefaultOffset;
end;

function TTrackBarToolTip.GetDefaultDisplayFormats: TTrackBarElementWithDisplayFormat.TDisplayFormatStrings;
begin
  Result := DefaultFormatStrings;
end;

procedure TTrackBarToolTip.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarToolTip) then
    begin
      Enabled := TTrackBarToolTip(Source).Enabled;
      Position := TTrackBarToolTip(Source).Position;
      Offset := TTrackBarToolTip(Source).Offset;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarToolTip.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  Offset := MulDiv(Offset, NewPPI, CurrentPPI);
end;

function TTrackBarToolTip.CanShow: boolean;
begin
  Result := (Enabled) and (FormatString <> '');
end;


//------------------------------------------------------------------------------
//
//      TElementSize
//
//------------------------------------------------------------------------------
class operator TElementSize.Add(const A, B: TElementSize): TElementSize;
begin
  Result.Above := A.Above + B.Above;
  Result.Below := A.Below + B.Below;
end;

function TElementSize.GetSize: integer;
begin
  Result := Above + Below;
end;

class function TElementSize.Max(const A, B, C: TElementSize): TElementSize;
begin
  Result.Above := GR32_LowLevel.Max(A.Above, B.Above, C.Above);
  Result.Below := GR32_LowLevel.Max(A.Below, B.Below, C.Below);
end;

class function TElementSize.Max(const A, B: TElementSize): TElementSize;
begin
  Result.Above := Math.Max(A.Above, B.Above);
  Result.Below := Math.Max(A.Below, B.Below);
end;


//------------------------------------------------------------------------------
//
//      TTrackBarStepperStyleList
//
//------------------------------------------------------------------------------
{$if defined(NO_GENERIC_METACLASS_LISTS)}
function TTrackBarStepperStyleList.Find(const AClassName: string): TTrackBarStepperStyleClass;
var
  i: integer;
begin
  for i := 0 to Count-1 do
    if (SameText(Items[i].ClassName, AClassName)) or (SameText(Items[i].StyleName, AClassName)) then
      Exit(Items[i]);
  Result := nil;
end;

function TTrackBarStepperStyleList.GetItem(Index: NativeInt): TTrackBarStepperStyleClass;
begin
  Result := TTrackBarStepperStyleClass(inherited Items[Index]);
end;
{$ifend}


//------------------------------------------------------------------------------
//
//      TTrackBarStepperStyle
//
//------------------------------------------------------------------------------
constructor TTrackBarStepperStyle.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create(ATrackbar);

  FVisible := False;
  FEnabled := True;
  FMargin := DefaultMargin;
  FLayout := TTrackBarStepperLayout.Ends;
  FAction := TTrackBarStepperAction.SmallChange;
  FAutoDisable := True;
  FCursor := crHandPoint;
end;

class destructor TTrackBarStepperStyle.Destroy;
begin
  FStepperStyles.Free;
end;

class procedure TTrackBarStepperStyle.RegisterStepperStyle(AStepperStyle: TTrackBarStepperStyleClass);
begin
  if (FStepperStyles = nil) then
    FStepperStyles := TTrackBarStepperStyleList.Create;
  if (FStepperStyles.IndexOf(AStepperStyle) = -1) then
    FStepperStyles.Add(AStepperStyle);
end;

class procedure TTrackBarStepperStyle.UnregisterStepperStyle(AStepperStyle: TTrackBarStepperStyleClass);
begin
  if (FStepperStyles <> nil) then
    FStepperStyles.Remove(AStepperStyle);
end;

class function TTrackBarStepperStyle.StyleName: string;
const
  sCommonPrefix = 'TTrackBarStepperStyle';
begin
  if StartsText(sCommonPrefix, ClassName) then
    Result := Copy(ClassName, 1 + Length(sCommonPrefix), MaxInt)
  else
    Result := ClassName;
end;

procedure TTrackBarStepperStyle.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarStepperStyle) then
    begin
      Enabled := TTrackBarStepperStyle(Source).Enabled;
      Margin := TTrackBarStepperStyle(Source).Margin;
      Layout := TTrackBarStepperStyle(Source).Layout;
      Action := TTrackBarStepperStyle(Source).Action;
      AutoDisable := TTrackBarStepperStyle(Source).AutoDisable;
      Cursor := TTrackBarStepperStyle(Source).Cursor;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarStepperStyle.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  FMargin := MulDiv(FMargin, NewPPI, CurrentPPI);
end;

procedure TTrackBarStepperStyle.SetVisible(const Value: boolean);
begin
  if (GetVisible = Value) then
    exit;

  inherited SetVisible(Value);
  Changed(True);
end;

procedure TTrackBarStepperStyle.SetEnabled(const Value: boolean);
begin
  if (FEnabled = Value) then
    exit;

  FEnabled := Value;
  Changed;
end;

procedure TTrackBarStepperStyle.SetMargin(Value: integer);
begin
  if (Value < 0) then
    Value := 0;

  if (FMargin = Value) then
    exit;

  FMargin := Value;
  Changed(True);
end;

procedure TTrackBarStepperStyle.SetLayout(const Value: TTrackBarStepperLayout);
begin
  if (FLayout = Value) then
    exit;

  FLayout := Value;
  Changed(True);
end;

procedure TTrackBarStepperStyle.SetAction(const Value: TTrackBarStepperAction);
begin
  if (FAction = Value) then
    exit;

  FAction := Value;
  Changed;
end;

procedure TTrackBarStepperStyle.SetAutoDisable(const Value: boolean);
begin
  if (FAutoDisable = Value) then
    exit;

  FAutoDisable := Value;
  Changed;
end;

procedure TTrackBarStepperStyle.Changed(ADimensionsChanged: boolean);
begin
  if (ADimensionsChanged) then
  begin
    InvalidatePaintInfo(TTrackBarPaintInfoState.Track);
    InvalidatePaintInfo(TTrackBarPaintInfoState.Steppers);
  end;

  inherited Changed(ADimensionsChanged);
end;

procedure TTrackBarStepperStyle.PaintInfoInvalidatedNotification(PaintInfoState: TTrackBarPaintInfoState);
begin
  inherited;

  if (PaintInfoState in [TTrackBarPaintInfoState.ClientRect, TTrackBarPaintInfoState.Track]) then
    InvalidatePaintInfo(TTrackBarPaintInfoState.Steppers);
end;

function TTrackBarStepperStyle.GetStepperSize: TSize;
begin
  Result.cx := Width;
  Result.cy := Height;
end;

function TTrackBarStepperStyle.GetActualStepperSize: TSize;
begin
  if (ActualOrientation = TTrackBarOrientation.Horizontal) then
    Result := StepperSize
  else
  begin
    Result.cx := StepperSize.cy;
    Result.cy := StepperSize.cx;
  end;
end;

function TTrackBarStepperStyle.GetSymbolKind: TTrackBarStepperSymbolKind;
begin
  Result := TTrackBarStepperSymbolKind.Semantic;
end;

function TTrackBarStepperStyle.GetElementSize: TElementSize;
var
  Size: integer;
begin
  Result := Default(TElementSize);

  if (not Visible) then
    exit;

  if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    Size := ActualStepperSize.cy
  else
    Size := ActualStepperSize.cx;

  Result.Above := Size div 2;
  Result.Below := Size - Result.Above;
end;

procedure TTrackBarStepperStyle.GetInsets(var NearInset, FarInset: integer);
var
  Size: TSize;
  AxisSize: integer;
  GroupGap: integer;
begin
  NearInset := 0;
  FarInset := 0;

  if (not Visible) then
    exit;

  Size := ActualStepperSize;
  if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
    AxisSize := Size.cx
  else
    AxisSize := Size.cy;

  if (TrackBar.IsScaled) then
    GroupGap := Max(1, TrackBar.ScaleValue(2))
  else
    GroupGap := 2;

  case FLayout of
    TTrackBarStepperLayout.Ends:
      begin
        NearInset := AxisSize + FMargin;
        FarInset := AxisSize + FMargin;
      end;

    TTrackBarStepperLayout.Near:
      NearInset := AxisSize * 2 + GroupGap + FMargin;

    TTrackBarStepperLayout.Far:
      FarInset := AxisSize * 2 + GroupGap + FMargin;
  end;
end;

procedure TTrackBarStepperStyle.UpdatePaintInfo(var PaintInfo: TTrackBarPaintInfo);
var
  Size: TSize;
  Center: integer;
  GroupGap: integer;
  NearRole, FarRole: TTrackBarStepperRole;
  FirstRect, SecondRect: TRect;
begin
  inherited;

  PaintInfo.StepperRects[TTrackBarStepperRole.Decrement] := Default(TRect);
  PaintInfo.StepperRects[TTrackBarStepperRole.Increment] := Default(TRect);

  if (not Visible) then
  begin
    Include(PaintInfo.Valid, TTrackBarPaintInfoState.Steppers);
    exit;
  end;

  TrackBar.UpdatePaintInfo(TTrackBarPaintInfoState.ClientRect);
  TrackBar.UpdatePaintInfo(TTrackBarPaintInfoState.Track);

  Size := ActualStepperSize;

  if (TrackBar.IsScaled) then
    GroupGap := Max(1, TrackBar.ScaleValue(2))
  else
    GroupGap := 2;

  // Respect TrackBar.Reverse so Decrement stays on the PositionMin side
  if (TrackBar.Reverse) then
  begin
    NearRole := TTrackBarStepperRole.Increment;
    FarRole := TTrackBarStepperRole.Decrement;
  end else
  begin
    NearRole := TTrackBarStepperRole.Decrement;
    FarRole := TTrackBarStepperRole.Increment;
  end;

  if (TrackBar.Orientation = TTrackBarOrientation.Horizontal) then
  begin
    Center := (PaintInfo.TrackRect.Top + PaintInfo.TrackRect.Bottom) div 2;

    case FLayout of
      TTrackBarStepperLayout.Ends:
        begin
          FirstRect := GR32.MakeRect(
            PaintInfo.ClientRect.Left,
            Center - Size.cy div 2,
            PaintInfo.ClientRect.Left + Size.cx,
            Center - Size.cy div 2 + Size.cy);
          SecondRect := GR32.MakeRect(
            PaintInfo.ClientRect.Right - Size.cx,
            Center - Size.cy div 2,
            PaintInfo.ClientRect.Right,
            Center - Size.cy div 2 + Size.cy);
        end;

      TTrackBarStepperLayout.Near:
        begin
          FirstRect := GR32.MakeRect(
            PaintInfo.ClientRect.Left,
            Center - Size.cy div 2,
            PaintInfo.ClientRect.Left + Size.cx,
            Center - Size.cy div 2 + Size.cy);
          SecondRect := GR32.MakeRect(
            FirstRect.Right + GroupGap,
            FirstRect.Top,
            FirstRect.Right + GroupGap + Size.cx,
            FirstRect.Bottom);
        end;

      TTrackBarStepperLayout.Far:
        begin
          SecondRect := GR32.MakeRect(
            PaintInfo.ClientRect.Right - Size.cx,
            Center - Size.cy div 2,
            PaintInfo.ClientRect.Right,
            Center - Size.cy div 2 + Size.cy);
          FirstRect := GR32.MakeRect(
            SecondRect.Left - GroupGap - Size.cx,
            SecondRect.Top,
            SecondRect.Left - GroupGap,
            SecondRect.Bottom);
        end;
    end;
  end else
  begin
    Center := (PaintInfo.TrackRect.Left + PaintInfo.TrackRect.Right) div 2;

    case FLayout of
      TTrackBarStepperLayout.Ends:
        begin
          FirstRect := GR32.MakeRect(
            Center - Size.cx div 2,
            PaintInfo.ClientRect.Top,
            Center - Size.cx div 2 + Size.cx,
            PaintInfo.ClientRect.Top + Size.cy);
          SecondRect := GR32.MakeRect(
            Center - Size.cx div 2,
            PaintInfo.ClientRect.Bottom - Size.cy,
            Center - Size.cx div 2 + Size.cx,
            PaintInfo.ClientRect.Bottom);
        end;

      TTrackBarStepperLayout.Near:
        begin
          FirstRect := GR32.MakeRect(
            Center - Size.cx div 2,
            PaintInfo.ClientRect.Top,
            Center - Size.cx div 2 + Size.cx,
            PaintInfo.ClientRect.Top + Size.cy);
          SecondRect := GR32.MakeRect(
            FirstRect.Left,
            FirstRect.Bottom + GroupGap,
            FirstRect.Right,
            FirstRect.Bottom + GroupGap + Size.cy);
        end;

      TTrackBarStepperLayout.Far:
        begin
          SecondRect := GR32.MakeRect(
            Center - Size.cx div 2,
            PaintInfo.ClientRect.Bottom - Size.cy,
            Center - Size.cx div 2 + Size.cx,
            PaintInfo.ClientRect.Bottom);
          FirstRect := GR32.MakeRect(
            SecondRect.Left,
            SecondRect.Top - GroupGap - Size.cy,
            SecondRect.Right,
            SecondRect.Top - GroupGap);
        end;
    end;
  end;

  PaintInfo.StepperRects[NearRole] := FirstRect;
  PaintInfo.StepperRects[FarRole] := SecondRect;

  Include(PaintInfo.Valid, TTrackBarPaintInfoState.Steppers);
end;

function TTrackBarStepperStyle.DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData): boolean;
begin
  Result := False;
  if (Assigned(FPaintHandler)) then
    FPaintHandler(Self, Buffer, APaintData, Result);
end;

procedure TTrackBarStepperStyle.Paint(Buffer: TBitmap32; const APaintData: TTrackBarStepperPaintData);
var
  PaintData: TTrackBarStepperPaintData;
begin
  if (not Visible) then
    exit;

  PaintData := APaintData;

  if (PaintData.BoundsRect.IsEmpty) then
    exit;

  if (DoPaint(Buffer, PaintData)) then
    exit;

  PaintFrame(Buffer, PaintData);
  PaintFace(Buffer, PaintData);
  PaintGlyph(Buffer, PaintData);
end;

procedure TTrackBarStepperStyle.PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData);
begin
end;

procedure TTrackBarStepperStyle.PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData);
begin
end;

procedure TTrackBarStepperStyle.PaintGlyph(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData);
begin
end;

procedure TTrackBarStepperStyle.PaintSymbolGlyph(Buffer: TBitmap32; const ARect: TRect;
  ASymbol: TTrackBarStepperSymbol; ARole: TTrackBarStepperRole; AColor: TColor32; AMargin: integer);
var
  r: TRect;
  cx, cy: Single;
  HalfW, HalfH, HalfLen: Single;
  StrokeWidth: Single;
  Points: TArrayOfFloatPoint;
  PointTowardNear: boolean;
begin
  if (ASymbol = TTrackBarStepperSymbol.None) or (AColor = clNone32) then
    exit;

  r := ARect;
  GR32.InflateRect(r, -AMargin, -AMargin);

  if (r.Width < 2) or (r.Height < 2) then
    exit;

  cx := (r.Left + r.Right) * 0.5;
  cy := (r.Top + r.Bottom) * 0.5;
  HalfW := r.Width * 0.5;
  HalfH := r.Height * 0.5;
  HalfLen := Min(HalfW, HalfH);
  StrokeWidth := Max(1.5, HalfLen * 0.36);

  // Determine arrow/chevron direction:
  // - Horizontal arrows: follow track direction on horizontal trackbars (Reverse flips);
  //   on vertical trackbars, Left always decreases and Right always increases.
  // - Vertical arrows: follow track direction on vertical trackbars (Reverse flips);
  //   on horizontal trackbars, Up always increases and Down always decreases.
  if (ActualOrientation = TTrackBarOrientation.Horizontal) then
    PointTowardNear := (ARole = TTrackBarStepperRole.Decrement) xor
      (TrackBar.Reverse and (TrackBar.Orientation = TTrackBarOrientation.Horizontal))
  else
  if (TrackBar.Orientation = TTrackBarOrientation.Vertical) then
    PointTowardNear := (ARole = TTrackBarStepperRole.Decrement) xor TrackBar.Reverse
  else
    PointTowardNear := (ARole = TTrackBarStepperRole.Increment);

  case ASymbol of
    TTrackBarStepperSymbol.PlusMinus:
      begin
        // Horizontal bar (both '-' and '+')
        SetLength(Points, 2);
        Points[0] := GR32.FloatPoint(cx - HalfLen, cy);
        Points[1] := GR32.FloatPoint(cx + HalfLen, cy);
        PolylineFS(Buffer, Points, AColor, False, StrokeWidth, jsMiter, esButt);

        if (ARole = TTrackBarStepperRole.Increment) then
        begin
          // Vertical bar for '+'
          Points[0] := GR32.FloatPoint(cx, cy - HalfLen);
          Points[1] := GR32.FloatPoint(cx, cy + HalfLen);
          PolylineFS(Buffer, Points, AColor, False, StrokeWidth, jsMiter, esButt);
        end;
      end;

    TTrackBarStepperSymbol.Arrow:
      begin
        SetLength(Points, 3);
        if (ActualOrientation = TTrackBarOrientation.Horizontal) then
        begin
          // Tweaked with +/- 0.5 for improved visual center with Round style
          if (PointTowardNear) then
          begin
            cx := cx - 0.5;
            // Left-pointing filled triangle
            Points[0] := GR32.FloatPoint(cx - HalfLen * 0.7, cy);
            Points[1] := GR32.FloatPoint(cx + HalfLen * 0.7, cy - HalfLen);
            Points[2] := GR32.FloatPoint(cx + HalfLen * 0.7, cy + HalfLen);
          end else
          begin
            cx := cx + 0.5;
            // Right-pointing filled triangle
            Points[0] := GR32.FloatPoint(cx + HalfLen * 0.7 + 0.5, cy);
            Points[1] := GR32.FloatPoint(cx - HalfLen * 0.7 + 0.5, cy - HalfLen);
            Points[2] := GR32.FloatPoint(cx - HalfLen * 0.7 + 0.5, cy + HalfLen);
          end;
        end else
        begin
          if (PointTowardNear) then
          begin
            // Up-pointing filled triangle
            Points[0] := GR32.FloatPoint(cx, cy - HalfLen * 0.7);
            Points[1] := GR32.FloatPoint(cx - HalfLen, cy + HalfLen * 0.7);
            Points[2] := GR32.FloatPoint(cx + HalfLen, cy + HalfLen * 0.7);
          end else
          begin
            // Down-pointing filled triangle
            Points[0] := GR32.FloatPoint(cx, cy + HalfLen * 0.7);
            Points[1] := GR32.FloatPoint(cx - HalfLen, cy - HalfLen * 0.7);
            Points[2] := GR32.FloatPoint(cx + HalfLen, cy - HalfLen * 0.7);
          end;
        end;
        PolygonFS(Buffer, Points, AColor);
      end;

    TTrackBarStepperSymbol.Chevron:
      begin
        SetLength(Points, 3);
        if (ActualOrientation = TTrackBarOrientation.Horizontal) then
        begin
          if (PointTowardNear) then
          begin
            cx := cx - 0.5;
            // Left chevron '<'
            Points[0] := GR32.FloatPoint(cx + HalfLen * 0.45, cy - HalfLen * 0.85);
            Points[1] := GR32.FloatPoint(cx - HalfLen * 0.45, cy);
            Points[2] := GR32.FloatPoint(cx + HalfLen * 0.45, cy + HalfLen * 0.85);
          end else
          begin
            cx := cx + 0.5;
            // Right chevron '>'
            Points[0] := GR32.FloatPoint(cx - HalfLen * 0.45, cy - HalfLen * 0.85);
            Points[1] := GR32.FloatPoint(cx + HalfLen * 0.45, cy);
            Points[2] := GR32.FloatPoint(cx - HalfLen * 0.45, cy + HalfLen * 0.85);
          end;
        end else
        begin
          if (PointTowardNear) then
          begin
            cy := cy - 0.5;
            // Up chevron '^'
            Points[0] := GR32.FloatPoint(cx - HalfLen * 0.85, cy + HalfLen * 0.45);
            Points[1] := GR32.FloatPoint(cx, cy - HalfLen * 0.45);
            Points[2] := GR32.FloatPoint(cx + HalfLen * 0.85, cy + HalfLen * 0.45);
          end else
          begin
            cy := cy + 0.5;
            // Down chevron 'v'
            Points[0] := GR32.FloatPoint(cx - HalfLen * 0.85, cy - HalfLen * 0.45);
            Points[1] := GR32.FloatPoint(cx, cy + HalfLen * 0.45);
            Points[2] := GR32.FloatPoint(cx + HalfLen * 0.85, cy - HalfLen * 0.45);
          end;
        end;
        PolylineFS(Buffer, Points, AColor, False, StrokeWidth, jsMiter, esSquare);
      end;
  end;
end;


//------------------------------------------------------------------------------
//
//      TCustomTrackBarStepperStyleSimple
//
//------------------------------------------------------------------------------
constructor TCustomTrackBarStepperStyleSimple.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create(ATrackbar);

  FBorderStyle := TTrackBarBorderStyle.Flat;
  FWidth := DefaultWidth;
  FHeight := DefaultHeight;
  FColor := clDefault32;
end;

procedure TCustomTrackBarStepperStyleSimple.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TCustomTrackBarStepperStyleSimple) then
    begin
      Width := TCustomTrackBarStepperStyleSimple(Source).Width;
      Height := TCustomTrackBarStepperStyleSimple(Source).Height;
      BorderStyle := TCustomTrackBarStepperStyleSimple(Source).BorderStyle;
      Color := TCustomTrackBarStepperStyleSimple(Source).Color;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TCustomTrackBarStepperStyleSimple.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  Width := MulDiv(Width, NewPPI, CurrentPPI);
  Height := MulDiv(Height, NewPPI, CurrentPPI);
end;

function TCustomTrackBarStepperStyleSimple.GetActualStepperSize: TSize;
begin
  if (ActualOrientation = TTrackBarOrientation.Horizontal) then
  begin
    Result.cx := Width;
    Result.cy := Height;
  end else
  begin
    Result.cx := Height;
    Result.cy := Width;
  end;
end;

function TCustomTrackBarStepperStyleSimple.GetHeight: integer;
begin
  Result := FHeight;
end;

function TCustomTrackBarStepperStyleSimple.GetWidth: integer;
begin
  Result := FWidth;
end;

procedure TCustomTrackBarStepperStyleSimple.SetHeight(const Value: integer);
var
  NewValue: integer;
begin
  NewValue := Max(1, Value);
  if (FHeight = NewValue) then
    exit;

  FHeight := NewValue;
  Changed(True);
end;

procedure TCustomTrackBarStepperStyleSimple.SetWidth(const Value: integer);
var
  NewValue: integer;
begin
  NewValue := Max(1, Value);
  if (FWidth = NewValue) then
    exit;

  FWidth := NewValue;
  Changed(True);
end;

procedure TCustomTrackBarStepperStyleSimple.SetBorderStyle(const Value: TTrackBarBorderStyle);
begin
  if (FBorderStyle = Value) then
    exit;

  FBorderStyle := Value;
  Changed(True);
end;

procedure TCustomTrackBarStepperStyleSimple.SetColor(const Value: TColor32);
begin
  if (FColor = Value) then
    exit;

  FColor := Value;
  Changed;
end;

function TCustomTrackBarStepperStyleSimple.GetBorderColors(ABorderStyle: TTrackBarBorderStyle;
  var ColorBottomRight, ColorTopLeft: TColor32; AState: TTrackBarItemStates): boolean;
begin
  Result := True;

  case ABorderStyle of
    TTrackBarBorderStyle.Flat:
      begin
        ColorBottomRight := FTrackBar.GetItemColor(TColorSchemeElement.ButtonFlat, AState);
        ColorTopLeft := ColorBottomRight;
      end;

    TTrackBarBorderStyle.Bevel:
      begin
        ColorBottomRight := FTrackBar.GetItemColor(TColorSchemeElement.ButtonShadow, AState);
        ColorTopLeft := FTrackBar.GetItemColor(TColorSchemeElement.ButtonHighlight, AState);
      end;

    TTrackBarBorderStyle.Themed:
      begin
        ColorBottomRight := FTrackBar.GetItemColor(TColorSchemeElement.ButtonThemeShadow, AState);
        ColorTopLeft := FTrackBar.GetItemColor(TColorSchemeElement.ButtonThemeHighlight, AState);
      end;

  else
    ColorBottomRight := clNone32;
    ColorTopLeft := clNone32;
    Result := False;
  end;
end;

procedure TCustomTrackBarStepperStyleSimple.PaintBorder(Buffer: TBitmap32; const ARect: TRect;
  ColorBottomRight, ColorTopLeft: TColor32);
begin
  if (ColorBottomRight <> ColorTopLeft) then
  begin
    Buffer.HorzLineS(ARect.Left, ARect.Top, ARect.Right - 1, ColorTopLeft);
    Buffer.VertLineS(ARect.Left, ARect.Top + 1, ARect.Bottom - 1, ColorTopLeft);

    Buffer.HorzLineS(ARect.Left + 1, ARect.Bottom - 1, ARect.Right - 1, ColorBottomRight);
    Buffer.VertLineS(ARect.Right - 1, ARect.Top + 1, ARect.Bottom - 2, ColorBottomRight);
  end else
    Buffer.FrameRectS(ARect, ColorTopLeft);
end;

procedure TCustomTrackBarStepperStyleSimple.PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData);
var
  ColorBottomRight: TColor32;
  ColorTopLeft: TColor32;
begin
  if (FBorderStyle = TTrackBarBorderStyle.None) then
    exit;

  if (APaintData.BoundsRect.Height < 3) or (APaintData.BoundsRect.Width < 3) then
    exit;

  if (not GetBorderColors(FBorderStyle, ColorBottomRight, ColorTopLeft, APaintData.State)) then
    exit;

  PaintBorder(Buffer, APaintData.BoundsRect, ColorBottomRight, ColorTopLeft);
  GR32.InflateRect(APaintData.BoundsRect, -1, -1);
end;

procedure TCustomTrackBarStepperStyleSimple.PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData);
var
  FillColor: TColor32;
begin
  FillColor := FTrackBar.GetItemColor(TColorSchemeElement.Button, APaintData.State, FColor);
  if (FillColor <> clNone32) then
    Buffer.FillRectTS(APaintData.BoundsRect, FillColor);
end;


//------------------------------------------------------------------------------
//
//      TTrackBarStepperStyleSimple
//
//------------------------------------------------------------------------------
constructor TTrackBarStepperStyleSimple.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create(ATrackbar);

  FSymbol := TTrackBarStepperSymbol.PlusMinus;
  FGlyphColor := clDefault32;
  FGlyphMargin := DefaultGlyphMargin;
end;

procedure TTrackBarStepperStyleSimple.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarStepperStyleSimple) then
    begin
      Symbol := TTrackBarStepperStyleSimple(Source).Symbol;
      GlyphColor := TTrackBarStepperStyleSimple(Source).GlyphColor;
      GlyphMargin := TTrackBarStepperStyleSimple(Source).GlyphMargin;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarStepperStyleSimple.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  FGlyphMargin := MulDiv(FGlyphMargin, NewPPI, CurrentPPI);
end;

procedure TTrackBarStepperStyleSimple.SetSymbol(const Value: TTrackBarStepperSymbol);
begin
  if (FSymbol = Value) then
    exit;

  FSymbol := Value;
  Changed;
end;

procedure TTrackBarStepperStyleSimple.SetGlyphColor(const Value: TColor32);
begin
  if (FGlyphColor = Value) then
    exit;

  FGlyphColor := Value;
  Changed;
end;

procedure TTrackBarStepperStyleSimple.SetGlyphMargin(Value: integer);
begin
  if (Value < 0) then
    Value := 0;

  if (FGlyphMargin = Value) then
    exit;

  FGlyphMargin := Value;
  Changed;
end;

function TTrackBarStepperStyleSimple.GetSymbolKind: TTrackBarStepperSymbolKind;
begin
  if (FSymbol in [TTrackBarStepperSymbol.Arrow, TTrackBarStepperSymbol.Chevron]) then
    Result := TTrackBarStepperSymbolKind.Directional
  else
    Result := TTrackBarStepperSymbolKind.Semantic;
end;

procedure TTrackBarStepperStyleSimple.PaintGlyph(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData);
var
  GlyphColor: TColor32;
  r: TRect;
begin
  if (FGlyphColor = clDefault32) then
    GlyphColor := FTrackBar.GetItemColor(TColorSchemeElement.Text, APaintData.State)
  else
  begin
    GlyphColor := FGlyphColor;
    if (TTrackBarItemState.Disabled in APaintData.State) then
      GlyphColor := DimDisabledColor(GlyphColor, FTrackBar.GetItemColor(TColorSchemeElement.Button, APaintData.State));
  end;

  r := APaintData.BoundsRect;

  // Subtle 1px press shift when using Bevel border
  if (BorderStyle = TTrackBarBorderStyle.Bevel) and (TTrackBarItemState.Pressed in APaintData.State) then
    GR32.OffsetRect(r, 1, 1);

  PaintSymbolGlyph(Buffer, r, FSymbol, APaintData.Role, GlyphColor, FGlyphMargin);
end;


//------------------------------------------------------------------------------
//
//      TTrackBarStepperStyleRound
//
//------------------------------------------------------------------------------
constructor TTrackBarStepperStyleRound.Create(ATrackbar: TCustomTrackBar32);
begin
  inherited Create(ATrackbar);

  FSize := DefaultSize;
  FBorderWidth := DefaultBorderWidth;
  FSymbol := TTrackBarStepperSymbol.PlusMinus;
  FColor := clDefault32;
  FGlyphColor := clDefault32;
  FGlyphMargin := DefaultGlyphMargin;
end;

procedure TTrackBarStepperStyleRound.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarStepperStyleRound) then
    begin
      Size := TTrackBarStepperStyleRound(Source).Size;
      BorderWidth := TTrackBarStepperStyleRound(Source).BorderWidth;
      Symbol := TTrackBarStepperStyleRound(Source).Symbol;
      Color := TTrackBarStepperStyleRound(Source).Color;
      GlyphColor := TTrackBarStepperStyleRound(Source).GlyphColor;
      GlyphMargin := TTrackBarStepperStyleRound(Source).GlyphMargin;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarStepperStyleRound.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  inherited;
  Size := MulDiv(Size, NewPPI, CurrentPPI);
  FGlyphMargin := MulDiv(FGlyphMargin, NewPPI, CurrentPPI);
  FBorderWidth := FBorderWidth * NewPPI / CurrentPPI;
end;

function TTrackBarStepperStyleRound.GetStepperSize: TSize;
begin
  Result.cx := FSize;
  Result.cy := FSize;
end;

function TTrackBarStepperStyleRound.GetWidth: integer;
begin
  Result := FSize;
end;

function TTrackBarStepperStyleRound.GetHeight: integer;
begin
  Result := FSize;
end;

function TTrackBarStepperStyleRound.GetSymbolKind: TTrackBarStepperSymbolKind;
begin
  if (FSymbol in [TTrackBarStepperSymbol.Arrow, TTrackBarStepperSymbol.Chevron]) then
    Result := TTrackBarStepperSymbolKind.Directional
  else
    Result := TTrackBarStepperSymbolKind.Semantic;
end;

procedure TTrackBarStepperStyleRound.SetSize(Value: integer);
begin
  if (Value < 4) then
    Value := 4;

  if (FSize = Value) then
    exit;

  FSize := Value;
  Changed(True);
end;

procedure TTrackBarStepperStyleRound.SetBorderWidth(Value: Single);
begin
  if (Value < 0) then
    Value := 0;

  if (FBorderWidth = Value) then
    exit;

  FBorderWidth := Value;
  Changed;
end;

function TTrackBarStepperStyleRound.IsBorderWidthStored: Boolean;
begin
  Result := (FBorderWidth <> DefaultBorderWidth);
end;

procedure TTrackBarStepperStyleRound.SetSymbol(const Value: TTrackBarStepperSymbol);
begin
  if (FSymbol = Value) then
    exit;

  FSymbol := Value;
  Changed;
end;

procedure TTrackBarStepperStyleRound.SetColor(const Value: TColor32);
begin
  if (FColor = Value) then
    exit;

  FColor := Value;
  Changed;
end;

procedure TTrackBarStepperStyleRound.SetGlyphColor(const Value: TColor32);
begin
  if (FGlyphColor = Value) then
    exit;

  FGlyphColor := Value;
  Changed;
end;

procedure TTrackBarStepperStyleRound.SetGlyphMargin(Value: integer);
begin
  if (Value < 0) then
    Value := 0;

  if (FGlyphMargin = Value) then
    exit;

  FGlyphMargin := Value;
  Changed;
end;

function TTrackBarStepperStyleRound.DoPaint(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData): boolean;
var
  r: TRect;
  Radius: Single;
  Center: TFloatPoint;
  OuterCircle: TArrayOfFloatPoint;
  FillColor, BorderColor, GlyphColor: TColor32;
begin
  Result := inherited;

  if (Result) then
    exit;

  r := APaintData.BoundsRect;
  if (r.IsEmpty) then
    exit;

  FillColor := TrackBar.GetItemColor(TColorSchemeElement.Button, APaintData.State, FColor);

  BorderColor := TrackBar.GetItemColor(TColorSchemeElement.ButtonThemeHighlight, APaintData.State);

  if (FGlyphColor = clDefault32) then
    GlyphColor := TrackBar.GetItemColor(TColorSchemeElement.Text, APaintData.State)
  else
  begin
    GlyphColor := FGlyphColor;
    if (TTrackBarItemState.Disabled in APaintData.State) then
      GlyphColor := DimDisabledColor(GlyphColor, FillColor);
  end;

  Center := GR32.FloatPoint((r.Left + r.Right) * 0.5, (r.Top + r.Bottom) * 0.5);
  Radius := (Min(r.Width, r.Height) - FBorderWidth) * 0.5 - 0.5; // 0.5 for AA

  if (Radius > 0) then
  begin
    OuterCircle := Circle(Center, Radius);
    if (FillColor <> clNone32) then
      PolygonFS(Buffer, OuterCircle, FillColor);
    if (FBorderWidth > 0) and (BorderColor <> clNone32) then
      PolylineFS(Buffer, OuterCircle, BorderColor, True, FBorderWidth);
  end;

  PaintSymbolGlyph(Buffer, r, FSymbol, APaintData.Role, GlyphColor, FGlyphMargin);

  Result := True;
end;


//------------------------------------------------------------------------------
//
//      TTrackBarStepperStyleBitmap
//
//------------------------------------------------------------------------------
destructor TTrackBarStepperStyleBitmap.Destroy;
begin
  FBitmapDecrement.Free;
  FBitmapIncrement.Free;

  inherited;
end;

procedure TTrackBarStepperStyleBitmap.Assign(Source: TPersistent);
begin
  BeginUpdate;
  try
    inherited;

    if (Source is TTrackBarStepperStyleBitmap) then
    begin
      if (TTrackBarStepperStyleBitmap(Source).FBitmapDecrement <> nil) then
        BitmapDecrement := TTrackBarStepperStyleBitmap(Source).FBitmapDecrement
      else
        FreeAndNil(FBitmapDecrement);

      if (TTrackBarStepperStyleBitmap(Source).FBitmapIncrement <> nil) then
        BitmapIncrement := TTrackBarStepperStyleBitmap(Source).FBitmapIncrement
      else
        FreeAndNil(FBitmapIncrement);

      DrawMode := TTrackBarStepperStyleBitmap(Source).DrawMode;
      Transparent := TTrackBarStepperStyleBitmap(Source).Transparent;
      SymbolKind := TTrackBarStepperStyleBitmap(Source).SymbolKind;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarStepperStyleBitmap.BitmapChanged(Sender: TObject);
begin
  BeginUpdate;
  try
    ApplyAutoSize;
    Changed;
  finally
    EndUpdate;
  end;
end;

function TTrackBarStepperStyleBitmap.GetBitmapDecrement: TBitmap32;
begin
  if (FBitmapDecrement = nil) then
  begin
    FBitmapDecrement := TBitmap32.Create;
    FBitmapDecrement.OnChange := BitmapChanged;
  end;
  Result := FBitmapDecrement;
end;

procedure TTrackBarStepperStyleBitmap.SetBitmapDecrement(const Value: TBitmap32);
begin
  BeginUpdate;
  try
    if (Value = nil) then
      FreeAndNil(FBitmapDecrement)
    else
      BitmapDecrement.Assign(Value);

    ApplyAutoSize;
    Changed;
  finally
    EndUpdate;
  end;
end;

function TTrackBarStepperStyleBitmap.IsBitmapDecrementStored: Boolean;
begin
  Result := (FBitmapDecrement <> nil) and (not FBitmapDecrement.Empty);
end;

function TTrackBarStepperStyleBitmap.GetBitmapIncrement: TBitmap32;
begin
  if (FBitmapIncrement = nil) then
  begin
    FBitmapIncrement := TBitmap32.Create;
    FBitmapIncrement.OnChange := BitmapChanged;
  end;
  Result := FBitmapIncrement;
end;

procedure TTrackBarStepperStyleBitmap.SetBitmapIncrement(const Value: TBitmap32);
begin
  BeginUpdate;
  try
    if (Value = nil) then
      FreeAndNil(FBitmapIncrement)
    else
      BitmapIncrement.Assign(Value);

    ApplyAutoSize;
    Changed;
  finally
    EndUpdate;
  end;
end;

function TTrackBarStepperStyleBitmap.IsBitmapIncrementStored: Boolean;
begin
  Result := (FBitmapIncrement <> nil) and (not FBitmapIncrement.Empty);
end;

function TTrackBarStepperStyleBitmap.GetActualStepperSize: TSize;
begin
  Result := GetStepperSize;
end;

function TTrackBarStepperStyleBitmap.GetStepperSize: TSize;
var
  HasDec, HasInc: boolean;
  BmpW, BmpH: integer;
begin
  HasDec := (FBitmapDecrement <> nil) and (not FBitmapDecrement.Empty);
  HasInc := (FBitmapIncrement <> nil) and (not FBitmapIncrement.Empty);

  if (FDrawMode = TButtonStyleBitmapDrawMode.AutoSize) and (HasDec or HasInc) then
  begin
    BmpW := 0;
    BmpH := 0;
    if (HasDec) then
    begin
      BmpW := Max(BmpW, FBitmapDecrement.Width);
      BmpH := Max(BmpH, FBitmapDecrement.Height);
    end;
    if (HasInc) then
    begin
      BmpW := Max(BmpW, FBitmapIncrement.Width);
      BmpH := Max(BmpH, FBitmapIncrement.Height);
    end;

    Result.cx := BmpW;
    Result.cy := BmpH;

    if (TrackBar.IsScaled) then
    begin
      Result.cx := TrackBar.ScaleValue(Result.cx);
      Result.cy := TrackBar.ScaleValue(Result.cy);
    end;

    if (not Transparent) and (BorderStyle <> TTrackBarBorderStyle.None) then
    begin
      Inc(Result.cx, 2);
      Inc(Result.cy, 2);
    end;
  end else
    Result := inherited;
end;

procedure TTrackBarStepperStyleBitmap.ScaleForPPI(CurrentPPI, NewPPI: Integer);
begin
  if (FDrawMode = TButtonStyleBitmapDrawMode.AutoSize) then
    ApplyAutoSize
  else
    inherited;
end;

procedure TTrackBarStepperStyleBitmap.SetDrawMode(const Value: TButtonStyleBitmapDrawMode);
begin
  if (FDrawMode = Value) then
    exit;

  FDrawMode := Value;

  BeginUpdate;
  try
    ApplyAutoSize;
    Changed;
  finally
    EndUpdate;
  end;
end;

procedure TTrackBarStepperStyleBitmap.SetHeight(const Value: integer);
begin
  if (not ApplyAutoSize) then
    inherited;
end;

procedure TTrackBarStepperStyleBitmap.SetWidth(const Value: integer);
begin
  if (not ApplyAutoSize) then
    inherited;
end;

procedure TTrackBarStepperStyleBitmap.SetTransparent(const Value: boolean);
begin
  if (FTransparent = Value) then
    exit;

  FTransparent := Value;

  BeginUpdate;
  try
    ApplyAutoSize;
    Changed;
  finally
    EndUpdate;
  end;
end;

function TTrackBarStepperStyleBitmap.GetSymbolKind: TTrackBarStepperSymbolKind;
begin
  Result := FSymbolKind;
end;

procedure TTrackBarStepperStyleBitmap.SetSymbolKind(const Value: TTrackBarStepperSymbolKind);
begin
  if (FSymbolKind = Value) then
    exit;

  FSymbolKind := Value;
  Changed;
end;

function TTrackBarStepperStyleBitmap.ApplyAutoSize: boolean;
var
  Size: TSize;
begin
  Result := False;

  if (FDrawMode <> TButtonStyleBitmapDrawMode.AutoSize) then
    exit;

  if ((FBitmapDecrement = nil) or FBitmapDecrement.Empty) and
     ((FBitmapIncrement = nil) or FBitmapIncrement.Empty) then
    exit;

  if (FApplyingAutoSize) then
    exit;

  FApplyingAutoSize := True;
  try
    Size := GetStepperSize;

    if (Width <> Size.cx) or (Height <> Size.cy) then
    begin
      BeginUpdate;
      try
        inherited SetWidth(Size.cx);
        inherited SetHeight(Size.cy);
        Changed(True);
      finally
        EndUpdate;
      end;

      Result := True;
    end;
  finally
    FApplyingAutoSize := False;
  end;
end;

procedure TTrackBarStepperStyleBitmap.PaintFrame(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData);
begin
  if (not FTransparent) then
    inherited;
end;

procedure TTrackBarStepperStyleBitmap.PaintFace(Buffer: TBitmap32; var APaintData: TTrackBarStepperPaintData);
var
  Bitmap: TBitmap32;
  UseDecrementBitmap: boolean;
  r: TRect;
  DrawMode: TDrawMode;
  Blender: TPixelCombineEvent;
  x, y: integer;
  ResizeScaleX, ResizeScaleY: Single;
  PaintRect: TRect;
  BitmapWidth, BitmapHeight: integer;
begin
  if (not FTransparent) then
    inherited;

  UseDecrementBitmap := (APaintData.Role = TTrackBarStepperRole.Decrement);
  // For directional bitmaps on a reversed trackbar, keep the left/top
  // bitmap on the left/top button and the right/bottom bitmap on the right/bottom button.
  if (FSymbolKind = TTrackBarStepperSymbolKind.Directional) and (TrackBar.Reverse) then
    UseDecrementBitmap := not UseDecrementBitmap;

  if (UseDecrementBitmap) then
    Bitmap := FBitmapDecrement
  else
    Bitmap := FBitmapIncrement;

  if (Bitmap = nil) or (Bitmap.Empty) then
    exit;

  r := APaintData.BoundsRect;
  if (r.IsEmpty) then
    exit;

  if (TTrackBarItemState.Disabled in APaintData.State) then
  begin
    DrawMode := dmCustom;
    Blender := TCustomTrackBar32.DesaturateBlend;
  end else
  begin
    DrawMode := dmBlend;
    Blender := nil;
  end;

  case FDrawMode of
    TButtonStyleBitmapDrawMode.AutoSize,
    TButtonStyleBitmapDrawMode.Center:
      begin
        if (TrackBar.IsScaled) then
        begin
          BitmapWidth := TrackBar.ScaleValue(Bitmap.Width);
          BitmapHeight := TrackBar.ScaleValue(Bitmap.Height);
          PaintRect := GR32.MakeRect(0, 0, BitmapWidth, BitmapHeight);
          GR32.OffsetRect(PaintRect, r.Left + (r.Width - BitmapWidth) div 2, r.Top + (r.Height - BitmapHeight) div 2);
          StretchTransfer(Buffer, PaintRect, r, Bitmap, Bitmap.BoundsRect, Bitmap.Resampler, DrawMode, Blender);
        end else
          BlockTransfer(Buffer, r.Left + (r.Width - Bitmap.Width) div 2, r.Top + (r.Height - Bitmap.Height) div 2,
            r, Bitmap, Bitmap.BoundsRect, DrawMode, Blender);
      end;

    TButtonStyleBitmapDrawMode.Fit:
      begin
        PaintRect := r;
        ResizeScaleX := r.Width / Bitmap.Width;
        ResizeScaleY := r.Height / Bitmap.Height;
        if (ResizeScaleX >= ResizeScaleY) then
        begin
          x := Round(Bitmap.Width * ResizeScaleY);
          PaintRect.Left := r.Left + (PaintRect.Width - x) div 2;
          PaintRect.Right := PaintRect.Left + x;
        end else
        begin
          y := Round(Bitmap.Height * ResizeScaleX);
          PaintRect.Top := r.Top + (PaintRect.Height - y) div 2;
          PaintRect.Bottom := PaintRect.Top + y;
        end;
        StretchTransfer(Buffer, PaintRect, r, Bitmap, Bitmap.BoundsRect, Bitmap.Resampler, DrawMode, Blender);
      end;

    TButtonStyleBitmapDrawMode.Stretch:
      StretchTransfer(Buffer, r, r, Bitmap, Bitmap.BoundsRect, Bitmap.Resampler, DrawMode, Blender);

    TButtonStyleBitmapDrawMode.Tile:
      begin
        if (TrackBar.IsScaled) then
        begin
          BitmapWidth := TrackBar.ScaleValue(Bitmap.Width);
          BitmapHeight := TrackBar.ScaleValue(Bitmap.Height);
          PaintRect := GR32.MakeRect(0, 0, BitmapWidth, BitmapHeight);

          PaintRect.Top := r.Top;
          PaintRect.Bottom := PaintRect.Top + BitmapHeight;
          while (PaintRect.Top < r.Bottom) do
          begin
            PaintRect.Left := r.Left;
            PaintRect.Right := PaintRect.Left + BitmapWidth;
            while (PaintRect.Left < r.Right) do
            begin
              StretchTransfer(Buffer, PaintRect, r, Bitmap, Bitmap.BoundsRect, Bitmap.Resampler, DrawMode, Blender);
              GR32.OffsetRect(PaintRect, BitmapWidth, 0);
            end;
            GR32.OffsetRect(PaintRect, 0, BitmapHeight);
          end;
        end else
        begin
          BitmapWidth := Bitmap.Width;
          BitmapHeight := Bitmap.Height;

          y := r.Top;
          while (y < r.Bottom) do
          begin
            x := r.Left;
            while (x < r.Right) do
            begin
              BlockTransfer(Buffer, x, y, r, Bitmap, Bitmap.BoundsRect, DrawMode, Blender);
              Inc(x, BitmapWidth);
            end;
            Inc(y, BitmapHeight);
          end;
        end;
      end;
  end;
end;

//------------------------------------------------------------------------------
//
//      ColorSchemeManager
//
//------------------------------------------------------------------------------
var
  FColorSchemes: TDictionary<string, PColorSchemeData> = nil;

{$ifdef FPC} // Copied from GR32.Blend.Modes
function KeyEquals(constref ALeft, ARight: string): boolean;
begin
  Result := SameText(ALeft, ARight);
end;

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
{$endif}

class procedure ColorSchemeManager.RegisterColorScheme(Scheme: PColorSchemeData);
{$ifdef FPC}
  Comparer: IEqualityComparer<string>;
{$endif}
begin
  if (FColorSchemes = nil) then
  begin
{$ifndef FPC}
    FColorSchemes := TDictionary<string, PColorSchemeData>.Create(TIStringComparer.Ordinal);
{$else}
    // Work around Lazarus' 10 year old KNOWN bug in TIStringComparer.Ordinal. Pathetic!
    Comparer := TEqualityComparer<string>.Construct(@KeyEquals, @KeyHash);
    FColorSchemes := TDictionary<string, PColorSchemeData>.Create(Comparer);
{$endif}
  end;

  FColorSchemes.Add(Scheme.Name, Scheme);

  if (FDefaultColorScheme = nil) then
    FDefaultColorScheme := Scheme;
end;

class function ColorSchemeManager.Schemes: TArray<PColorSchemeData>;
begin
  if (FColorSchemes <> nil) then
    Result := FColorSchemes.Values.ToArray
  else
    Result := nil;
end;

class procedure ColorSchemeManager.SetDefaultColorScheme(const Name: string);
var
  Scheme: PColorSchemeData;
begin
  Scheme := FindColorScheme(Name);
  if (Scheme <> nil) then
    FDefaultColorScheme := Scheme;
end;

class procedure ColorSchemeManager.UnregisterColorScheme(Scheme: PColorSchemeData);
begin
  if (FColorSchemes <> nil) then
    FColorSchemes.Remove(Scheme.Name);
end;

class function ColorSchemeManager.FindColorScheme(const Name: string): PColorSchemeData;
begin
  if (FColorSchemes = nil) or (not FColorSchemes.TryGetValue(Name, Result)) then
    Result := nil;
end;

class function ColorSchemeManager.GetColorScheme(const Name: string): PColorSchemeData;
begin
  if (FColorSchemes = nil) or (not FColorSchemes.TryGetValue(Name, Result)) then
    Result := FDefaultColorScheme;
end;

procedure FinalizeColorSchemeManager;
begin
  ColorSchemeManager.FDefaultColorScheme := nil;
  FreeAndNil(FColorSchemes);
end;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

procedure RegisterTrackStyles;
begin
  TTrackBarTrackStyle.RegisterTrackStyle(TTrackBarTrackStyleSimple);
  TTrackBarTrackStyle.RegisterTrackStyle(TTrackBarTrackStyleGradient);
end;

procedure RegisterTicksStyles;
begin
  TTrackBarTicksStyle.RegisterTicksStyle(TTrackBarTicksStyleSimple);
  TTrackBarTicksStyle.RegisterTicksStyle(TTrackBarTicksStyleAdvanced);
end;

procedure RegisterButtonStyles;
begin
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStyleSimple);
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStyleDots);
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStyleLines);
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStyleColor);
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStyleBitmap);
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStyleRound);
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStyleColorRound);
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStylePeepHole);
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStyleTriangle);
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStyleArrow);
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStylePointer);
  TTrackBarButtonStyle.RegisterButtonStyle(TTrackBarButtonStyleRangeThumb);
end;

procedure RegisterStepperStyles;
begin
  TTrackBarStepperStyle.RegisterStepperStyle(TTrackBarStepperStyleSimple);
  TTrackBarStepperStyle.RegisterStepperStyle(TTrackBarStepperStyleRound);
  TTrackBarStepperStyle.RegisterStepperStyle(TTrackBarStepperStyleBitmap);
end;

procedure RegisterColorSchemes;
var
  ColorScheme: TTrackBarColorScheme;
begin
  for ColorScheme := Low(TTrackBarColorScheme) to High(TTrackBarColorScheme) do
    ColorSchemeManager.RegisterColorScheme(@TrackBarDefaultColors[ColorScheme]);
end;

initialization
  RegisterTrackStyles;
  RegisterTicksStyles;
  RegisterButtonStyles;
  RegisterStepperStyles;
  RegisterColorSchemes;
finalization
  FinalizeColorSchemeManager;
end.
