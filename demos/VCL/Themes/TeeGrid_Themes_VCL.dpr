program TeeGrid_Themes_VCL;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Themes in 'Unit_Themes.pas' {FormGridThemes},
  Unit_MyData in '..\..\VirtualData\Unit_MyData.pas',
  Vcl.Themes,
  Vcl.Styles;

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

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
  RunDemo;
end.
