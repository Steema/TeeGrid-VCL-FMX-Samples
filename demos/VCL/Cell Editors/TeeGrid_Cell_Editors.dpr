program TeeGrid_Cell_Editors;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Editors in 'Unit_Editors.pas' {FormCellEditors},
  Unit_Utils in 'Unit_Utils.pas',
  Unit_Example_Data in 'Unit_Example_Data.pas';

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormCellEditors, FormCellEditors);
  RunDemo;
end.
