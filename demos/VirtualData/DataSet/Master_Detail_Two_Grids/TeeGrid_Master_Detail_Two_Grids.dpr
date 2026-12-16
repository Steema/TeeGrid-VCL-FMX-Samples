program TeeGrid_Master_Detail_Two_Grids;

uses
  System.StartUpCopy,
  FMX.Forms,
  DemoOptions in '..\..\..\DemoOptions.pas',
  System.SysUtils, FMXTee.Grid,
  Unit_Master_Detail_Two_Grids in 'Unit_Master_Detail_Two_Grids.pas' {Form54};

{$R *.res}
{$DEFINE DEMO_FMX}
{$I ..\..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.CreateForm(TForm54, Form54);
  RunDemo;
end.
