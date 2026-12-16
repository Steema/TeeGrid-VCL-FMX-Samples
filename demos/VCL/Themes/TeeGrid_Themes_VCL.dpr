program TeeGrid_Themes_VCL;

uses
  Vcl.Forms,
  DemoEditors in '..\..\DemoEditors.pas',
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Themes in 'Unit_Themes.pas' {FormGridThemes},
  Unit_MyData in '..\..\VirtualData\Unit_MyData.pas',
  Vcl.Themes,
  Vcl.Styles;

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
var N:Integer;
begin
  with FormGridThemes do
  begin
    N:=Font.Size;
    Button2.Click;
    Check(Font.Size<>N,'Change font size');
    LBTheme.ItemIndex:=3;
    LBTheme.OnClick(LBTheme);
    Check(LBVCLThemes.ItemIndex=-1,'Apply grid theme');
    CheckEditor(Button1,'TTeeGridEditor');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.Title := 'TeeGrid - VCL Themes Example';
  TStyleManager.TrySetStyle('Aqua Graphite');
  Application.CreateForm(TFormGridThemes, FormGridThemes);
  RunDemo(ExerciseDemo);
end.
