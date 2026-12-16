program TeeGrid_VCL_Row_Heights;

uses
  Vcl.Forms,
  DemoEditors in '..\..\DemoEditors.pas',
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Row_Heights in 'Unit_Row_Heights.pas' {FormRowHeights};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with FormRowHeights do
  begin
    CBMultiLine.Checked:=not CBMultiLine.Checked;
    Check(TeeGrid1.Rows.Height.Automatic=CBMultiLine.Checked,'Multiline height');
    Button2.Click;
    Check(StrToIntDef(Caption,-1)>=0,'Row height benchmark');
    CheckEditor(Button1,'TTeeGridEditor');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormRowHeights, FormRowHeights);
  RunDemo(ExerciseDemo);
end.
