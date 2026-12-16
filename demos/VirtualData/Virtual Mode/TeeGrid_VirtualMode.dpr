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

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.CreateForm(TFormVirtualMode, FormVirtualMode);
  RunDemo;
end.
