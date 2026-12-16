program TeeGrid_Header_Footer;

uses
 // FastMM4,
  Vcl.Forms,
  DemoEditors in '..\..\DemoEditors.pas',
  DemoOptions in '..\..\DemoOptions.pas',
  Tee.Grid.Bands.Columns, System.SysUtils, VCLTee.Grid,
  Unit_Header_Footer in 'Unit_Header_Footer.pas' {FormHeaderFooter};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
var Band:TColumnsBand;
begin
  with FormHeaderFooter do
  begin
    Button1.Click;
    CheckEditor(Button2,'TGridBandsEditor');
    CheckEditor(Button3,'TGridBandsEditor');
    Button4.Click;
    Check(not TeeGrid1.Grid.Root.Header.Visible,'Hide default header');
    Band:=TeeGrid1.Headers[TeeGrid1.Headers.Count-1] as TColumnsBand;
    Check((Band.Texts[0]='Street') and (Band.Texts[1]='Level'),'Custom header labels');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormHeaderFooter, FormHeaderFooter);
  RunDemo(ExerciseDemo);
end.
