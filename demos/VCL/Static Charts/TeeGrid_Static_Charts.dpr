program TeeGrid_Static_Charts;

uses
  Vcl.Forms,
  DemoEditors in '..\..\DemoEditors.pas',
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Grid_Charts in 'Unit_Grid_Charts.pas' {FormGridCharts};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with FormGridCharts do
  begin
    TeeGrid1.OnClickedHeader(TeeGrid1.Columns[0]);
    Check(Pos(TeeGrid1.Columns[0].Header.Text,PanelBottom.Caption)>0,'Header caption');
    CheckEditor(Button1,'TChartEditForm');
    CheckEditor(Button2,'TTeeGridEditor');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}

  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormGridCharts, FormGridCharts);
  RunDemo(ExerciseDemo);
end.
