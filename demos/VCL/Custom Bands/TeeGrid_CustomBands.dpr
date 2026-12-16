program TeeGrid_CustomBands;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Custom_Bands in 'Unit_Custom_Bands.pas' {CustomBandForm};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TCustomBandForm, CustomBandForm);
  RunDemo;
end.
