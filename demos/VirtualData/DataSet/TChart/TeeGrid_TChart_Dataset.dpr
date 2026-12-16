program TeeGrid_TChart_Dataset;

uses
  Vcl.Forms,
  DemoOptions in '..\..\..\DemoOptions.pas',
  Vcl.Controls, System.SysUtils, VCLTee.Grid,
  Unit_TeeGrid_TChart_Dataset in 'Unit_TeeGrid_TChart_Dataset.pas' {Form224};

{$R *.res}
{$I ..\..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with Form224 do
  begin
    Chart1.OnClickSeries(Chart1,Series1,1,mbLeft,[],0,0);
    Check(TeeGrid1.Selected.Row=1,'Chart point selection');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TForm224, Form224);
  RunDemo(ExerciseDemo);
end.
