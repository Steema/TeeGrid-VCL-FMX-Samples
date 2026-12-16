program VCL_TeeGrid_DataSet;

uses
  Vcl.Forms,
  DemoOptions in '..\..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Dataset in 'Unit_Dataset.pas' {FormGridDataset};

{$R *.res}
{$I ..\..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormGridDataset, FormGridDataset);
  RunDemo;
end.
