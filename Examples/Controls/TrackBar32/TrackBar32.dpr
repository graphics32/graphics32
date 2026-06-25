program TrackBar32;

{$IFNDEF FPC}
{$R 'mainicon.res' 'mainicon.rc'}
{$ENDIF}

uses
  {$IFDEF FPC}
  Interfaces,
  {$ENDIF }
  Forms,
  UnitMain in 'UnitMain.pas' {FormMain};

{$R '..\..\manifest.res'}
{-$R *.res}

begin
{$IFDEF FPC}
  Application.Scaled:=True; // HighDPI
{$ENDIF}
  Application.Initialize;
{$IFNDEF FPC}
  Application.MainFormOnTaskbar := True;
{$ENDIF}
  Application.CreateForm(TFormMain, FormMain);
  Application.Run;
end.
