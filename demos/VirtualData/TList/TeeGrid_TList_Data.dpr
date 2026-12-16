program TeeGrid_TList_Data;

uses
  System.StartUpCopy,
  FMX.Types,
  FMX.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, FMXTee.Grid,
  Unit_TList in 'Unit_TList.pas' {FormGridTList},
  Unit_MyData in '..\Unit_MyData.pas';

{$R *.res}
{$DEFINE DEMO_FMX}
{$I ..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}

//  GlobalUseGPUCanvas:=True;
  Application.Initialize;
  PrepareDemo;
  Application.CreateForm(TFormGridTList, FormGridTList);
  RunDemo;
end.
