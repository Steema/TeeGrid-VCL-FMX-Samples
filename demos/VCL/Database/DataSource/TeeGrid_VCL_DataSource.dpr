program TeeGrid_VCL_DataSource;

uses
  Vcl.Forms,
  DemoOptions in '..\..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_DataSource in 'Unit_DataSource.pas' {Form43};

{$R *.res}
{$I ..\..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TForm43, Form43);
  RunDemo;
end.
