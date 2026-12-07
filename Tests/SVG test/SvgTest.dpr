program SvgTest;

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
  GR32.Tests.SVG.Xml in 'GR32.Tests.SVG.Xml.pas',
  GR32.Tests.SVG.Types in 'GR32.Tests.SVG.Types.pas',
  GR32.Tests.SVG.Path in 'GR32.Tests.SVG.Path.pas',
  GR32.Tests.SVG.Tree in 'GR32.Tests.SVG.Tree.pas',
  GR32.Tests.SVG.Css in 'GR32.Tests.SVG.Css.pas',
  GR32.Tests.SVG.Gradients in 'GR32.Tests.SVG.Gradients.pas',
  GR32.Tests.SVG.Renderer in 'GR32.Tests.SVG.Renderer.pas',
  GR32.Tests.SVG.Facade in 'GR32.Tests.SVG.Facade.pas',
  GR32.Tests.SVG.Fixtures in 'GR32.Tests.SVG.Fixtures.pas',
  GR32.Tests.SVG.FileTests in 'GR32.Tests.SVG.FileTests.pas';

{$R *.RES}

procedure SetAllEnabled(const ATest: ITest; AEnabled: Boolean);
var
  i: Integer;
begin
  ATest.Enabled := AEnabled;
  for i := 0 to ATest.Tests.Count - 1 do
    SetAllEnabled(ATest.Tests[i] as ITest, AEnabled);
end;

function ApplyFilter(const ATest: ITest; const AFilter: string; ANoFiles: Boolean): Boolean;
var
  i: Integer;
  Child: ITest;
  ChildMatched: Boolean;
begin
  if ANoFiles and (SameText(ATest.Name, 'SVG Render Comparison') or SameText(ATest.Name, 'SVG Parse Test')) then
  begin
    SetAllEnabled(ATest, False);
    Exit(False);
  end;

  if (AFilter <> '') and (Pos(AFilter, LowerCase(ATest.Name)) > 0) then
  begin
    if ANoFiles then
    begin
      // Still respect -nofiles for children if root matched
      if ATest.Tests.Count = 0 then
      begin
        ATest.Enabled := True;
        Exit(True);
      end;
      Result := False;
      for i := 0 to ATest.Tests.Count - 1 do
      begin
        Child := ATest.Tests[i] as ITest;
        if ApplyFilter(Child, '', ANoFiles) then
          Result := True;
      end;
      ATest.Enabled := Result;
      Exit;
    end;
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
    ChildMatched := ApplyFilter(Child, AFilter, ANoFiles);
    if ChildMatched then
      Result := True;
  end;
  ATest.Enabled := Result;
end;

procedure RunConsoleTests;
var
  Filter: string;
  NoFiles: Boolean;
  NoPause: Boolean;
  Wait: Boolean;
  TestResult: TTestResult;
begin
  NoFiles := FindCmdLineSwitch('nofiles', True);
  NoPause := FindCmdLineSwitch('nopause', True);
  Wait := FindCmdLineSwitch('wait', True) or FindCmdLineSwitch('pause', True);
  if not FindCmdLineSwitch('filter', Filter, True, [clstValueNextParam, clstValueAppended]) then
    Filter := '';
  Filter := LowerCase(Filter);

  if (Filter <> '') or NoFiles then
    ApplyFilter(RegisteredTests, Filter, NoFiles);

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
