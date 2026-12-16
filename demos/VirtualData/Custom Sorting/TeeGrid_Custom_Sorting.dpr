program TeeGrid_Custom_Sorting;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Custom_Sorting in 'Unit_Custom_Sorting.pas' {Form1},
  Unit_MyData in '..\Unit_MyData.pas';

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TForm1, Form1);
  RunDemo;
end.
