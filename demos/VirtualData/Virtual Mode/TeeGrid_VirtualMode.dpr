program TeeGrid_VirtualMode;

uses
  System.StartUpCopy,
  FMX.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, FMXTee.Grid,
  Unit_VirtualMode in 'Unit_VirtualMode.pas' {FormVirtualMode};

{$R *.res}
{$DEFINE DEMO_FMX}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with FormVirtualMode do
  begin
    TeeGrid1.Selected.Row:=19999;
    Check(TeeGrid1.Data.AsString(TeeGrid1.Columns[9],19999)='9 x 19999','Last virtual cell');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.CreateForm(TFormVirtualMode, FormVirtualMode);
  RunDemo(ExerciseDemo);
end.
