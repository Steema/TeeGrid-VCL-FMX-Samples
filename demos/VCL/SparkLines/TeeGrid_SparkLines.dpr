program TeeGrid_SparkLines;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  UnitMain in 'UnitMain.pas' {MainForm};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

begin
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TMainForm, MainForm);
  RunDemo;
end.
