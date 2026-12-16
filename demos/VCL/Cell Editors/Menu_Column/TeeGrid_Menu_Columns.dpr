program TeeGrid_Menu_Columns;

uses
  Vcl.Forms,
  DemoOptions in '..\..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Menu_Column in 'Unit_Menu_Column.pas' {Form27},
  Tee.Grid.OptionRender in 'Tee.Grid.OptionRender.pas';

{$R *.res}
{$I ..\..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TForm27, Form27);
  RunDemo;
end.
