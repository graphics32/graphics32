unit GR32.Design.Misc;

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
 * The Initial Developers of the Original Code are
 * Mattias Andersson <mattias@centaurix.com>
 * Andre Beckedorf <andre@metaexception.de>
 *
 * Portions created by the Initial Developer are Copyright (C) 2005-2009
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

uses
{$IFDEF FPC}
  LCLIntf, LazIDEIntf, PropEdits,
{$ELSE}
  Windows, DesignIntf, DesignEditors, ToolsAPI,
{$ENDIF}
  Classes, TypInfo, GR32_Containers;


{$ifndef DESIGN_SUBPROPERTY_EVENTS}
//------------------------------------------------------------------------------
//
//      TMethodPropertyProxy
//
//------------------------------------------------------------------------------
// Base class for sub-property event property editors.
// Must be registered against a dummy property on the base component.
// Only required for Delphi.
//------------------------------------------------------------------------------
type
  TMethodPropertyProxy = class abstract(TMethodProperty)
  protected
    function GetInstance: TPersistent; virtual; abstract;

  public
    function GetAttributes: TPropertyAttributes; override;
    function GetName: string; override;
    procedure GetProperties(Proc: TGetPropProc); override;
    function GetValue: string; override;

    property Instance: TPersistent read GetInstance;
  end;
{$endif DESIGN_SUBPROPERTY_EVENTS}


//------------------------------------------------------------------------------
//
//      TCustomClassProperty
//
//------------------------------------------------------------------------------
// Base class for class type properties.
//------------------------------------------------------------------------------
type
  TCustomClassProperty = class(TClassProperty)
  private
    function HasSubProperties: Boolean;
  protected
    class function GetClassList: TClassList; virtual;
    procedure SetClassName(const CustomClass: string); virtual; {$IFNDEF BCB} abstract; {$ENDIF}
    function GetObject: TObject; virtual; {$IFNDEF BCB} abstract; {$ENDIF}
  public
    function GetAttributes: TPropertyAttributes; override;
    procedure GetValues(Proc: TGetStrProc); override;
    procedure SetValue(const Value: string); override;
    function GetValue: string; override;
  end;


//------------------------------------------------------------------------------
//
//      TKernelClassProperty
//
//------------------------------------------------------------------------------
// Property editor for TKernelResampler.Kernel
//------------------------------------------------------------------------------
type
  TKernelClassProperty = class(TCustomClassProperty)
  protected
    class function GetClassList: TClassList; override;
    procedure SetClassName(const CustomClass: string); override;
    function GetObject: TObject; override;
  end;


//------------------------------------------------------------------------------
//
//      TResamplerClassProperty
//
//------------------------------------------------------------------------------
// Property editor for TBitmap32.Resampler
//------------------------------------------------------------------------------
type
  TResamplerClassProperty = class(TCustomClassProperty)
  protected
    class function GetClassList: TClassList; override;
    procedure SetClassName(const CustomClass: string); override;
    function GetObject: TObject; override;
  end;


//------------------------------------------------------------------------------
//
//      TColorScheme32Property
//
//------------------------------------------------------------------------------
// Property editor for ColorScheme:TCustomColorScheme32 properties.
// Allows selection among registered color schemes.
//------------------------------------------------------------------------------
type
  TColorScheme32Property = class(TPropertyEditor)
  public
    function AllEqual: Boolean; override;
    function GetAttributes: TPropertyAttributes; override;
    function GetValue: string; override;
    procedure GetValues(Proc: TGetStrProc); override;
    procedure SetValue(const Value: string); override;
  end;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

{$if (not defined(FPC)) and declared(IOTAAboutBoxServices120)}

{$define BRANDING}

{$if declared(IOTASplashScreenServices280) or declared(IOTAAboutBoxServices280)}
{$define BRANDING_EX}
{$ifend}

{$ifend}

uses
  SysUtils,
{$if defined(BRANDING_EX)}
  Vcl.Graphics,
  Vcl.Imaging.pngimage,
{$ifend}
  GR32,
  GR32.Controls.ColorScheme,
  GR32_Resamplers;

{$ifndef DESIGN_SUBPROPERTY_EVENTS}
const
  sCannotCreateName = 'Cannot create a method for an unnamed component';

//------------------------------------------------------------------------------
//
//      NestedEventPropertyHelper
//
//------------------------------------------------------------------------------
// Utilities for sub-property event property editors.
//------------------------------------------------------------------------------
type
  NestedEventPropertyHelper = record
    const PropertyAttributes: TPropertyAttributes = [paMultiSelect, paSubProperties, paReadOnly, paRevertable];
  public
    class procedure GetProperties(APropertyEditor: TPropertyEditor; AInstance: TPersistent; Proc: TGetPropProc); static;
    class function GetValue(AInstance: TPersistent): string; static;
  end;

//------------------------------------------------------------------------------
//
//      TNestedMethodProperty
//
//------------------------------------------------------------------------------
// Property editor for events on sub-properties.
// Based on TMethodProperty
//------------------------------------------------------------------------------
type
  TNestedMethodProperty = class(TNestedProperty)
  private
    FParent: TPropertyEditor;
    FPropInfo: PPropInfo;

  private
    function GetTrimmedEventName: string;
    function GetParentPath: string;
    function GetInstance: TPersistent;

  protected
    constructor Create(AParent: TPropertyEditor; APropInfo: PPropInfo); reintroduce;

    function GetFormMethodName: string; virtual;
    property Instance: TPersistent read GetInstance;

  public
    function AllEqual: Boolean; override;
    procedure Edit; override;
    function GetAttributes: TPropertyAttributes; override;
    function GetEditLimit: Integer; override;
    function GetName: string; override;
    function GetValue: string; override;
    procedure GetValues(Proc: TGetStrProc); override;
    procedure SetValue(const AValue: string); override;
  end;

//------------------------------------------------------------------------------
//
//      TNestedParentMethodProperty
//
//------------------------------------------------------------------------------
// Property editor for events on sub-properties.
//------------------------------------------------------------------------------
type
  TNestedParentMethodProperty = class(TNestedProperty)
  private
    FOwner: TPersistent;
    FPropInfo: PPropInfo;
    FParent: TPropertyEditor;

  private
    function GetInstance: TPersistent;

  protected
    constructor Create(AParent: TPropertyEditor; AOwner: TPersistent; APropInfo: PPropInfo); reintroduce;

  public
    function GetAttributes: TPropertyAttributes; override;
    procedure GetProperties(Proc: TGetPropProc); override;
    function GetValue: string; override;
    function GetName: string; override;

    property Instance: TPersistent read GetInstance;
  end;


//------------------------------------------------------------------------------
//
//      TNestedMethodProperty
//
//------------------------------------------------------------------------------
constructor TNestedMethodProperty.Create(AParent: TPropertyEditor; APropInfo: PPropInfo);
begin
  inherited Create(AParent);
  FParent := AParent;
  FPropInfo := APropInfo;
end;

//------------------------------------------------------------------------------

function TNestedMethodProperty.AllEqual: Boolean;
var
  Value, Method: TMethod;
  i: integer;
begin
  Result := True;

  if PropCount <= 1 then
    Exit;

  Value := GetMethodValue;

  for i := 1 to PropCount-1 do
  begin
    Method := GetMethodValueAt(i);

    if (Method.Code <> Value.Code) or (Method.Data <> Value.Data) then
      Exit(False);
  end;
end;

//------------------------------------------------------------------------------

procedure TNestedMethodProperty.Edit;
var
  FormMethodName: string;
  CurDesigner: IDesigner;
begin
  CurDesigner := Designer; // Keep designer alive

  FormMethodName := GetValue;

  if (FormMethodName = '') or CurDesigner.MethodFromAncestor(GetMethodValue) then
  begin
    if (FormMethodName = '') then
      FormMethodName := GetFormMethodName;

    if (FormMethodName = '') then
      raise EPropertyError.Create(sCannotCreateName);

    SetValue(FormMethodName);
  end;

  CurDesigner.ShowMethod(FormMethodName);
end;

//------------------------------------------------------------------------------

function TNestedMethodProperty.GetAttributes: TPropertyAttributes;
begin
  Result := [paMultiSelect, paValueList, paSortList, paRevertable];
end;

//------------------------------------------------------------------------------

function TNestedMethodProperty.GetEditLimit: Integer;
begin
  Result := MaxIdentLength;
end;

//------------------------------------------------------------------------------

function TNestedMethodProperty.GetName: string;
begin
  Result := string(FPropInfo.Name);
end;

//------------------------------------------------------------------------------

function TNestedMethodProperty.GetValue: string;
begin
  Result := Designer.GetMethodName(GetMethodProp(Instance, FPropInfo));
end;

//------------------------------------------------------------------------------

procedure TNestedMethodProperty.GetValues(Proc: TGetStrProc);
begin
  Designer.GetMethods(GetTypeData(FPropInfo.PropType^), Proc);
end;

//------------------------------------------------------------------------------

procedure TNestedMethodProperty.SetValue(const AValue: string);
var
  CurDesigner: IDesigner;

  procedure CheckChainCall(const MethodName: string; Method: TMethod);
  var
    Persistent: TPersistent;
    Component: TComponent;
    Instance: TComponent;
    InstanceMethod: string;
  begin
    Persistent := GetComponent(0);

    if not(Persistent is TComponent) then
      exit;

    Component := TComponent(Persistent);

    if (Component.Name = '') or (Method.Data = CurDesigner.GetRoot) or not(TObject(Method.Data) is TComponent) then
      exit;

    Instance := TComponent(Method.Data);
    InstanceMethod := Instance.MethodName(Method.Code);

    if (InstanceMethod <> '') then
      CurDesigner.ChainCall(MethodName, Instance.Name, InstanceMethod, GetTypeData(GetPropType));
  end;

var
  NewMethod: Boolean;
  CurValue: string;
  OldMethod: TMethod;
begin
  CurDesigner := Designer; // Keep designer alive

  CurValue:= GetValue;

  if (CurValue <> '') and (AValue <> '') and
    (SameText(CurValue, AValue) or not CurDesigner.MethodExists(AValue)) and
    (not CurDesigner.MethodFromAncestor(GetMethodValue)) then
  begin
    CurDesigner.RenameMethod(CurValue, AValue);
    exit;
  end;

  NewMethod := (AValue <> '') and (not CurDesigner.MethodExists(AValue));
  OldMethod := GetMethodValue;

  SetMethodProp(Instance, FPropInfo, CurDesigner.CreateMethod(AValue, GetTypeData(FPropInfo.PropType^)));

  if NewMethod then
  begin
    { Designer may have been nil'ed out this point when the code editor
      recieved focus. This fixes an AV by using a local variable which
      keeps a reference to the designer }

    if (PropCount = 1) and (OldMethod.Data <> nil) and (OldMethod.Code <> nil) then
      CheckChainCall(AValue, OldMethod);

    CurDesigner.ShowMethod(AValue);
  end;

  CurDesigner.Modified;
end;

//------------------------------------------------------------------------------

function TNestedMethodProperty.GetFormMethodName: string;
var
  i: Integer;
begin
  if (GetComponent(0) = Designer.GetRoot) then
  begin

    Result := Designer.GetRootClassName;

    if (Result <> '') and (Result[1] = 'T') then
      Delete(Result, 1, 1);

  end else
  begin

    Result := Designer.GetObjectName(GetComponent(0));

    for i := Length(Result) downto 1 do
      if CharInSet(Result[i], ['.','[',']','-','>']) then
        Delete(Result, i, 1);

  end;

  if Result = '' then
    raise EPropertyError.Create(sCannotCreateName);

  Result := Result + GetParentPath + GetTrimmedEventName;
end;

//------------------------------------------------------------------------------

function TNestedMethodProperty.GetTrimmedEventName: string;
begin
  Result := GetName;

  if (Length(Result) >= 2) and CharInSet(Result[1], ['O', 'o']) and CharInSet(Result[2], ['N', 'n']) then
    Delete(Result, 1, 2);
end;

//------------------------------------------------------------------------------

function TNestedMethodProperty.GetParentPath: string;
var
  PropertyEditor: TPropertyEditor;
begin
  Result := '';
  PropertyEditor := Self;

  while (PropertyEditor <> nil) do
  begin
    if (PropertyEditor is TNestedParentMethodProperty) then
      PropertyEditor := TNestedParentMethodProperty(PropertyEditor).FParent
    else
    if (PropertyEditor is TNestedMethodProperty) then
      PropertyEditor := TNestedMethodProperty(PropertyEditor).FParent
    else
      PropertyEditor := nil;

    if (PropertyEditor <> nil) then
      Result := PropertyEditor.GetName + Result;
  end;
end;

//------------------------------------------------------------------------------

function TNestedMethodProperty.GetInstance: TPersistent;
begin
  if (FParent is TMethodPropertyProxy) then
    Result := TMethodPropertyProxy(FParent).Instance
  else
  if (FParent is TNestedParentMethodProperty) then
    Result := TNestedParentMethodProperty(FParent).Instance
  else
    Result := nil;
end;


//------------------------------------------------------------------------------
//
//      TNestedParentMethodProperty
//
//------------------------------------------------------------------------------
constructor TNestedParentMethodProperty.Create(AParent: TPropertyEditor;
  AOwner: TPersistent; APropInfo: PPropInfo);
begin
  inherited Create(AParent);
  FParent := AParent;
  FOwner := AOwner;
  FPropInfo := APropInfo;
end;

//------------------------------------------------------------------------------

function TNestedParentMethodProperty.GetInstance: TPersistent;
begin
  Result := TPersistent(GetObjectProp(FOwner, FPropInfo));
end;

//------------------------------------------------------------------------------

function TNestedParentMethodProperty.GetAttributes: TPropertyAttributes;
begin
  Result := NestedEventPropertyHelper.PropertyAttributes;
end;

//------------------------------------------------------------------------------

procedure TNestedParentMethodProperty.GetProperties(Proc: TGetPropProc);
begin
  NestedEventPropertyHelper.GetProperties(Self, Instance, Proc);
end;

//------------------------------------------------------------------------------

function TNestedParentMethodProperty.GetValue: string;
begin
  Result := NestedEventPropertyHelper.GetValue(Instance);
end;

//------------------------------------------------------------------------------

function TNestedParentMethodProperty.GetName: string;
begin
  Result := string(FPropInfo.Name);
end;


//------------------------------------------------------------------------------
//
//      NestedEventPropertyHelper
//
//------------------------------------------------------------------------------
class procedure NestedEventPropertyHelper.GetProperties(APropertyEditor: TPropertyEditor;
  AInstance: TPersistent; Proc: TGetPropProc);
var
  Count: Integer;
  PropList: TPropList;
  i: Integer;
  ClassType: TClass;
begin
  if (AInstance = nil) then
    Exit;

  (*
  ** Create property editors for all the instance's method properties
  *)
  Count := GetPropList(AInstance.ClassInfo, [tkMethod], @PropList);

  for i := 0 to Count-1 do
    Proc(TNestedMethodProperty.Create(APropertyEditor, PropList[i]));


  (*
  ** Create property editors for all the instance's method properties
  *)
  Count := GetPropList(AInstance.ClassInfo, [tkClass], @PropList);

  for i := 0 to Count-1 do
  begin
    ClassType := GetTypeData(PropList[i].PropType^).ClassType;

    if ClassType.InheritsFrom(TPersistent) and (not ClassType.InheritsFrom(TComponent)) then
    begin
      if (GetPropList(ClassType.ClassInfo, [tkMethod], nil) <> 0) then
        Proc(TNestedParentMethodProperty.Create(APropertyEditor, AInstance, PropList[i]));
    end;
  end;
end;

//------------------------------------------------------------------------------

class function NestedEventPropertyHelper.GetValue(AInstance: TPersistent): string;
begin
  if (AInstance <> nil) then
    Result := '(' + AInstance.ClassName + ')'
  else
    Result := '(None)';
end;


//------------------------------------------------------------------------------
//
//      TMethodPropertyProxy
//
//------------------------------------------------------------------------------
function TMethodPropertyProxy.GetAttributes: TPropertyAttributes;
begin
  Result := NestedEventPropertyHelper.PropertyAttributes;
end;

//------------------------------------------------------------------------------

function TMethodPropertyProxy.GetName: string;
var
  n: integer;
begin
  Result := inherited GetName;

  n := Pos('Events', Result);

  if (n <> 0) then
    Result := Copy(Result, 1, n-1);
end;

//------------------------------------------------------------------------------

procedure TMethodPropertyProxy.GetProperties(Proc: TGetPropProc);
begin
  NestedEventPropertyHelper.GetProperties(Self, Instance, Proc);
end;

//------------------------------------------------------------------------------

function TMethodPropertyProxy.GetValue: string;
begin
  Result := NestedEventPropertyHelper.GetValue(Instance);
end;
{$endif DESIGN_SUBPROPERTY_EVENTS}


//------------------------------------------------------------------------------
//
//      TCustomClassProperty
//
//------------------------------------------------------------------------------
function TCustomClassProperty.GetAttributes: TPropertyAttributes;
begin
  Result := inherited GetAttributes - [paReadOnly] +
    [paValueList, paRevertable, paVolatileSubProperties];
  if not HasSubProperties then Exclude(Result, paSubProperties);
end;

class function TCustomClassProperty.GetClassList: TClassList;
begin
  Result := nil;
end;

function TCustomClassProperty.GetValue: string;
begin
  if PropCount > 0 then
    Result := GetObject.ClassName
  else
    Result := '';
end;

procedure TCustomClassProperty.GetValues(Proc: TGetStrProc);
var
  I: Integer;
  L: TClassList;
begin
  L := GetClassList;
  if Assigned(L) then
    for I := 0 to L.Count - 1 do
      Proc(L.Items[I].ClassName);
end;

function TCustomClassProperty.HasSubProperties: Boolean;
begin
  if PropCount > 0 then
    Result := GetTypeData(GetObject.ClassInfo)^.PropCount > 0
  else
    Result := False;
end;

procedure TCustomClassProperty.SetValue(const Value: string);
var
  L: TClassList;
begin
  L := GetClassList;
  if Assigned(L) and Assigned(L.Find(Value)) then
    SetClassName(Value)
  else SetStrValue('');
  Modified;
end;

{$IFDEF BCB}

procedure TCustomClassProperty.SetClassName(const CustomClass: string);
begin
end;

function TCustomClassProperty.GetObject: TObject;
begin
  Result := nil;
end;
{$ENDIF}


//------------------------------------------------------------------------------
//
//      TKernelClassProperty
//
//------------------------------------------------------------------------------
class function TKernelClassProperty.GetClassList: TClassList;
begin
  Result := TClassList(KernelList);
end;

function TKernelClassProperty.GetObject: TObject;
begin
  Result := TKernelResampler(GetComponent(0)).Kernel;
end;

procedure TKernelClassProperty.SetClassName(const CustomClass: string);
begin
  TKernelResampler(GetComponent(0)).KernelClassName := CustomClass;
end;


//------------------------------------------------------------------------------
//
//      TResamplerClassProperty
//
//------------------------------------------------------------------------------
class function TResamplerClassProperty.GetClassList: TClassList;
begin
  Result := TClassList(ResamplerList);
end;

function TResamplerClassProperty.GetObject: TObject;
begin
  Result := TBitmap32(GetComponent(0)).Resampler;
end;

procedure TResamplerClassProperty.SetClassName(
  const CustomClass: string);
begin
  TBitmap32(GetComponent(0)).ResamplerClassName := CustomClass;
end;


//------------------------------------------------------------------------------
//
//      Branding
//
//------------------------------------------------------------------------------
{$if defined(BRANDING)}
const
  sProductName = 'Graphics32';
  sProductVersion = GR32.Graphics32Version;
  sProductCopyright = 'Copyright '#$00A9' 1997-%s'#13#10'Alex A. Denisov and the GR32 team'#13#10'All rights reserved.';
  sProductLogo = 'GR32';
  sProductLogos: array of string = ['GR32_24x24', 'GR32_48x48', 'GR32_64x64'];
  sProductLicense = 'Open Source: MPL 1.1 or LGPL 2.1 with linking exception';
  sProductSKU = ''; // Will be appended, with a space before, to the product name on the splash
  sProductRegistered = True;

type
  BrandingInfo = record
  private
{$if defined(BRANDING_EX)}
    class var FLogoBitmaps: TGraphicArray;
{$ifend}
    class var FLogoBitmap: HBITMAP;
    class function GetProductName: string; static;
    class function GetProductCopyright: string; static;
  public
    class procedure Initialize; static;
    class procedure Finalize; static;

    class property ProductName: string read GetProductName;
    class property ProductCopyright: string read GetProductCopyright;
{$if defined(BRANDING_EX)}
    class property LogoBitmaps: TGraphicArray read FLogoBitmaps;
{$ifend}
    class property LogoBitmap: HBITMAP read FLogoBitmap;
  end;

class procedure BrandingInfo.Initialize;
begin
{$if defined(BRANDING_EX)}
  SetLength(FLogoBitmaps, Length(sProductLogos));
  for var i := 0 to High(FLogoBitmaps) do
  begin
    FLogoBitmaps[i] := TPngImage.Create;
    TPngImage(FLogoBitmaps[i]).LoadFromResourceName(hInstance, sProductLogos[i]);
  end;
{$ifend}
  FLogoBitmap := LoadBitmap(hInstance, sProductLogo);
end;

class procedure BrandingInfo.Finalize;
begin
{$if defined(BRANDING_EX)}
  for var i := 0 to High(FLogoBitmaps) do
    FLogoBitmaps[i].Free;
{$ifend}
  DeleteObject(FLogoBitmap);
end;

class function BrandingInfo.GetProductName: string;
begin
  if (sProductVersion <> '') then
    Result := Format('%s %s', [sProductName, sProductVersion])
  else
    Result := sProductName;
end;

class function BrandingInfo.GetProductCopyright: string;
begin
  Result := Format(sProductCopyright, [FormatDateTime('YYYY', Now)]);
end;
{$ifend}


//------------------------------------------------------------------------------
//
//      IDE splash screen
//
//------------------------------------------------------------------------------
{$if defined(BRANDING)}
type
  SplashInfo = record
  public
    class procedure Initialize; static;
    class procedure Finalize; static;
  end;

// IOTASplashScreenServices270 is not declared in the
// ToolsAPI of Delphi 10.2, 10.3 and 10.4
{$if not declared(IOTASplashScreenServices270)}
type
  IOTASplashScreenServices270 = IOTASplashScreenServices;
{$ifend}

class procedure SplashInfo.Initialize;
var
  SplashScreenServices270: IOTASplashScreenServices270;
  Bitmap: THandle;
begin
{$if defined(BRANDING_EX)}
  var SplashScreenServices280: IOTASplashScreenServices280;
  if Supports(SplashScreenServices, IOTASplashScreenServices280, SplashScreenServices280) then
  begin
    SplashScreenServices280.AddPluginBitmap(BrandingInfo.ProductName, BrandingInfo.LogoBitmaps, not sProductRegistered, sProductLicense, sProductSKU);
    exit;
  end else
{$ifend}
  if Supports(SplashScreenServices, IOTASplashScreenServices270, SplashScreenServices270) then
  begin
    // The service will delete the bitmap, so we need to hand it a copy
    Bitmap := CopyImage(BrandingInfo.LogoBitmap, IMAGE_BITMAP, 0, 0, 0);
    SplashScreenServices270.AddPluginBitmap(BrandingInfo.ProductName, Bitmap, not sProductRegistered, sProductLicense, sProductSKU);
    exit;
  end;

  // Apparently Embarcadero doesn't understand how inherited interfaces work...
  // They don't appear to have declared support for the versioned base interfaces
  // on the implementing object. This means that it's pointless to query the
  // service for the interfaces; They only support the unversioned one.

{$if defined(BRANDING_EX)}
  SplashScreenServices.AddPluginBitmap(BrandingInfo.ProductName, BrandingInfo.LogoBitmaps, not sProductRegistered, sProductLicense, sProductSKU)
{$else}
  // The service will delete the bitmap, so we need to hand it a copy
  Bitmap := CopyImage(BrandingInfo.LogoBitmap, IMAGE_BITMAP, 0, 0, 0);
  SplashScreenServices.AddPluginBitmap(BrandingInfo.ProductName, Bitmap, not sProductRegistered, sProductLicense, sProductSKU);
{$ifend}
end;

class procedure SplashInfo.Finalize;
begin
end;
{$ifend}


//------------------------------------------------------------------------------
//
//      IDE about box
//
//------------------------------------------------------------------------------
{$if defined(BRANDING)}
type
  AboutInfo = record
  private
    class var FAboutInfoIndex: integer;
  public
    class procedure Initialize; static;
    class procedure Finalize; static;
  end;

class procedure AboutInfo.Initialize;
var
  AboutBoxServices120: IOTAAboutBoxServices120;
  Info: string;
  Bitmap: THandle;
begin
  FAboutInfoIndex := -1;

  Info := Format('%s'#13#10#13#10'%s', [BrandingInfo.ProductName, BrandingInfo.ProductCopyright]);

{$if defined(BRANDING_EX)}
  var AboutBoxServices280: IOTAAboutBoxServices280;
  if Supports(BorlandIDEServices, IOTAAboutBoxServices280, AboutBoxServices280) then
  begin
    FAboutInfoIndex := AboutBoxServices280.AddPluginInfo(BrandingInfo.ProductName, Info, BrandingInfo.LogoBitmaps, not sProductRegistered, sProductLicense, sProductSKU);
    exit;
  end else
{$ifend}
  if Supports(BorlandIDEServices, IOTAAboutBoxServices120, AboutBoxServices120) then
  begin
    // The service will delete the bitmap, so we need to hand it a copy
    Bitmap := CopyImage(BrandingInfo.LogoBitmap, IMAGE_BITMAP, 0, 0, 0);
    FAboutInfoIndex := AboutBoxServices120.AddPluginInfo(BrandingInfo.ProductName, Info, Bitmap, not sProductRegistered, sProductLicense, sProductSKU);
    exit;
  end;

{$if defined(BRANDING_EX)}
  FAboutInfoIndex := (BorlandIDEServices as IOTAAboutBoxServices).AddPluginInfo(BrandingInfo.ProductName, Info, BrandingInfo.LogoBitmaps, not sProductRegistered, sProductLicense, sProductSKU);
{$else}
  // The service will delete the bitmap, so we need to hand it a copy
  Bitmap := CopyImage(BrandingInfo.LogoBitmap, IMAGE_BITMAP, 0, 0, 0);
  FAboutInfoIndex := (BorlandIDEServices as IOTAAboutBoxServices).AddPluginInfo(BrandingInfo.ProductName, Info, Bitmap, not sProductRegistered, sProductLicense, sProductSKU);
{$ifend}
end;

class procedure AboutInfo.Finalize;
var
  AboutBoxServices120: IOTAAboutBoxServices120;
begin
  if (FAboutInfoIndex <> -1) then
  begin
    if Supports(BorlandIDEServices, IOTAAboutBoxServices120, AboutBoxServices120) then
      AboutBoxServices120.RemovePluginInfo(FAboutInfoIndex)
    else
      (BorlandIDEServices as IOTAAboutBoxServices).RemovePluginInfo(FAboutInfoIndex);
  end;
end;
{$ifend}

//------------------------------------------------------------------------------
//
//      TColorScheme32Property
//
//------------------------------------------------------------------------------
function TColorScheme32Property.AllEqual: Boolean;
var
  i: Integer;
  Scheme: TObject;
begin
  if (PropCount > 1) then
  begin
    Scheme := GetObjectProp(GetComponent(0), GetPropInfo);
    for i := 1 to PropCount - 1 do
      if (GetObjectProp(GetComponent(i), GetPropInfo) <> Scheme) then
        Exit(False);
  end;
  Result := True;
end;

function TColorScheme32Property.GetAttributes: TPropertyAttributes;
begin
  // Sort the list so we don't get the name in dictionary order
  Result := [paValueList, paSortList, paMultiSelect];
end;

function TColorScheme32Property.GetValue: string;
var
  Scheme: TCustomColorScheme32;
begin
  Scheme := TCustomColorScheme32(GetObjectProp(GetComponent(0), GetPropInfo));
  if (Scheme = nil) then
  begin
    Scheme := ColorSchemeManager32.DefaultColorScheme;
    if (Scheme <> nil) then
      Result := Format('(default: %s)', [Scheme.Name])
    else
      Result := '(none)';
  end else
    Result := Scheme.Name;
end;

procedure TColorScheme32Property.GetValues(Proc: TGetStrProc);
var
  Name: string;
begin
  for Name in ColorSchemeManager32 do
    Proc(Name);
end;

procedure TColorScheme32Property.SetValue(const Value: string);
var
  Scheme: TCustomColorScheme32;
  i: Integer;
begin
  Scheme := ColorSchemeManager32.FindColorScheme(Value);
  for i := 0 to PropCount - 1 do
    SetObjectProp(GetComponent(i), GetPropInfo, Scheme);
  Modified;
end;


//------------------------------------------------------------------------------

initialization
{$if defined(BRANDING)}
  BrandingInfo.Initialize;
  SplashInfo.Initialize;
  AboutInfo.Initialize;
{$ifend}

finalization
{$if defined(BRANDING)}
  SplashInfo.Finalize;
  AboutInfo.Finalize;
  BrandingInfo.Finalize;
{$ifend}

end.
