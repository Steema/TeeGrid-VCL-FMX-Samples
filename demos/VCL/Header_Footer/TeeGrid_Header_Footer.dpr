program TeeGrid_Header_Footer;

uses
 // FastMM4,
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Header_Footer in 'Unit_Header_Footer.pas' {FormHeaderFooter};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormHeaderFooter, FormHeaderFooter);
  RunDemo;
end.
