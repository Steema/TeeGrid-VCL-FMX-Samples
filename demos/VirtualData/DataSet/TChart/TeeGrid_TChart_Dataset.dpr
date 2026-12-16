program TeeGrid_TChart_Dataset;

uses
  Vcl.Forms,
  DemoOptions in '..\..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_TeeGrid_TChart_Dataset in 'Unit_TeeGrid_TChart_Dataset.pas' {Form224};

{$R *.res}
{$I ..\..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TForm224, Form224);
  RunDemo;
end.
