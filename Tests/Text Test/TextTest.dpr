program TextTest;

{$IFDEF CONSOLE_TESTRUNNER}
{$APPTYPE CONSOLE}
{$ENDIF}

uses
  Winapi.Windows,
  System.SysUtils,
  TestFramework,
  GUITestRunner,
  TextTestRunner,
  Forms,
  GR32.Tests.Text.Unicode in 'GR32.Tests.Text.Unicode.pas',
  GR32.Tests.Text.Cache in 'GR32.Tests.Text.Cache.pas',
  GR32.Tests.Text.Layout in 'GR32.Tests.Text.Layout.pas',
  GR32.Tests.Text.Shaping in 'GR32.Tests.Text.Shaping.pas',
  GR32.Tests.Text.Render in 'GR32.Tests.Text.Render.pas';

procedure SetAllEnabled(const ATest: ITest; AEnabled: Boolean);
var
  i: Integer;
begin
  ATest.Enabled := AEnabled;
  for i := 0 to ATest.Tests.Count - 1 do
    SetAllEnabled(ATest.Tests[i] as ITest, AEnabled);
end;

function ApplyFilter(const ATest: ITest; const AFilter: string): Boolean;
var
  i: Integer;
  Child: ITest;
  ChildMatched: Boolean;
begin
  if (AFilter <> '') and (Pos(AFilter, LowerCase(ATest.Name)) > 0) then
  begin
    SetAllEnabled(ATest, True);
    Exit(True);
  end;

  if ATest.Tests.Count = 0 then
  begin
    Result := (AFilter = '');
    ATest.Enabled := Result;
    Exit;
  end;

  Result := False;
  for i := 0 to ATest.Tests.Count - 1 do
  begin
    Child := ATest.Tests[i] as ITest;
    ChildMatched := ApplyFilter(Child, AFilter);
    if ChildMatched then
      Result := True;
  end;
  ATest.Enabled := Result;
end;

procedure RunConsoleTests;
var
  Filter: string;
  NoPause: Boolean;
  Wait: Boolean;
  TestResult: TTestResult;
begin
  NoPause := FindCmdLineSwitch('nopause', True);
  Wait := FindCmdLineSwitch('wait', True) or FindCmdLineSwitch('pause', True);
  if not FindCmdLineSwitch('filter', Filter, True, [clstValueNextParam, clstValueAppended]) then
    Filter := '';
  Filter := LowerCase(Filter);

  if Filter <> '' then
    ApplyFilter(RegisteredTests, Filter);

  TestResult := TextTestRunner.RunRegisteredTests(rxbContinue);
  try
    if not TestResult.WasSuccessful then
      ExitCode := 1
    else
      ExitCode := 0;
  finally
    TestResult.Free;
  end;

  if Wait or ((not NoPause) and (GetFileType(GetStdHandle(STD_INPUT_HANDLE)) = FILE_TYPE_CHAR)) then
    ReadLn;
end;

begin
  Application.Initialize;
  if IsConsole then
    RunConsoleTests
  else
    GUITestRunner.RunRegisteredTests;
end.
