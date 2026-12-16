program TeeChart_in_TeeGrid;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Chart_and_Grid in 'Unit_Chart_and_Grid.pas' {Chart_in_Grid},
  TeeChart_Grid_Render in 'TeeChart_Grid_Render.pas';

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TChart_in_Grid, Chart_in_Grid);
  RunDemo;
end.
