program TeeGrid_Join_Two_Tables;

uses
  Vcl.Forms,
  DemoOptions in '..\..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Join_Two_Tables in 'Unit_Join_Two_Tables.pas' {Form1};

{$R *.res}
{$I ..\..\..\DemoAutoRun.inc}

begin
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TForm1, Form1);
  RunDemo;
end.
