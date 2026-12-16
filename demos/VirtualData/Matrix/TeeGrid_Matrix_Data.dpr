program TeeGrid_Matrix_Data;

uses
  Vcl.Forms,
  DemoEditors in '..\..\DemoEditors.pas',
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Matrix_Data in 'Unit_Matrix_Data.pas' {FormMatrixGrid};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with FormMatrixGrid do
  begin
    RGMode.ItemIndex:=1;
    RGMode.OnClick(RGMode);
    Check(TeeGrid1.Data.Count=1000,'RTTI matrix');
    RGMode.ItemIndex:=0;
    RGMode.OnClick(RGMode);
    TeeGrid1.Data.SetValue(TeeGrid1.Columns[3],7,'42');
    Check(TeeGrid1.Data.AsString(TeeGrid1.Columns[3],7)='42','Virtual matrix edit');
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
  Application.CreateForm(TFormMatrixGrid, FormMatrixGrid);
  RunDemo(ExerciseDemo);
end.
