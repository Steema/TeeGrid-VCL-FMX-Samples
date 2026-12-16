program VCL_TeeGrid_Benchmark;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Test_Speed in 'Unit_Test_Speed.pas' {FormSpeed};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
var N:Integer;
begin
  with FormSpeed do
  begin
    N:=TeeGrid1.Data.Count;
    TeeGrid1.Selected.Column:=TeeGrid1.Columns[0];
    Button2.Click;
    Check((TeeGrid1.Data.Count=N+1) and (TeeGrid1.Selected.Row=N),'Append row');
    TeeGrid1.Selected.Column:=TeeGrid1.Columns[1];
    TeeGrid1.Selected.Row:=1;
    Check(ButtonInsertRow.Enabled,'Insert disabled');
    ButtonInsertRow.Click;
    Check(TeeGrid1.Data.Count=N+2,'Insert row');
    Check(ButtonDeleteRow.Enabled,'Delete disabled');
    ButtonDeleteRow.Click;
    Check(TeeGrid1.Data.Count=N+1,'Delete row');
    CBFormatting.Checked:=False;
    Check(TeeGrid1.Columns[8].ParentFormat,'Clear custom formats');
    CBFormatting.Checked:=True;
    Check(not TeeGrid1.Columns[8].ParentFormat,'Restore custom formats');
    LabelResult.Caption:='';
    Button1.Click;
    Check((Pos('Time:',LabelResult.Caption)=1) and ComboGraphics.Enabled and
          (TeeGrid1.Selected.Row=TeeGrid1.Data.Count-1),'Selection benchmark');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormSpeed, FormSpeed);
  RunDemo(ExerciseDemo);
end.
