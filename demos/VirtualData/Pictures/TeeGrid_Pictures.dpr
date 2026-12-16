program TeeGrid_Pictures;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Pictures in 'Unit_Pictures.pas' {Form4};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with Form4 do
  begin
    Check(TeeGrid1.Data.Count=2,'Picture rows');
    TeeGrid1.Selected.Row:=1;
    TeeGrid1.Grid.Paint;
    Check(TeeGrid1.Selected.Row=1,'Second picture');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TForm4, Form4);
  RunDemo(ExerciseDemo);
end.
