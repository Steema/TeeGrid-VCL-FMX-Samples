program TeeGrid_as_TStringGrid;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_StringGrid in 'Unit_StringGrid.pas' {StringGridForm1};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TStringGridForm, StringGridForm1);
  RunDemo;
end.
