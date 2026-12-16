program TeeGrid_VCL_DataSource;

uses
  Vcl.Forms,
  DemoEditors in '..\..\..\DemoEditors.pas',
  DemoOptions in '..\..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_DataSource in 'Unit_DataSource.pas' {Form43};

{$R *.res}
{$I ..\..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with Form43 do
  begin
    cbRowSelect.Checked:=not cbRowSelect.Checked;
    Check(TeeGrid1.Selected.FullRow=cbRowSelect.Checked,'Row selection');
    CheckBox1.Checked:=False;
    Check(not ClientDataSet1.Active,'Close dataset');
    CheckBox1.Checked:=True;
    Check(ClientDataSet1.Active,'Reopen dataset');
    CheckEditor(Button2,'TTeeGridEditor');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TForm43, Form43);
  RunDemo(ExerciseDemo);
end.
