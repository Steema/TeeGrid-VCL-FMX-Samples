program TeeGrid_CustomBands;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Custom_Bands in 'Unit_Custom_Bands.pas' {CustomBandForm};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with CustomBandForm do
  begin
    Check(TeeGrid1.Footer.Count>0,'Missing custom footer');
    TeeGrid1.Footer.Floating:=False;
    TeeGrid1.Grid.Paint;
    TeeGrid1.Footer.Floating:=True;
    Check(TeeGrid1.Footer.Floating,'Floating footer');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TCustomBandForm, CustomBandForm);
  RunDemo(ExerciseDemo);
end.
