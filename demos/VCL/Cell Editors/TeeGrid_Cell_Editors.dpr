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

procedure ExerciseDemo;
begin
  with FormCellEditors do
  begin
    CBCustomEditors.Checked:=False;
    CBCustomEditors.Checked:=True;
    Check(TeeGrid1.Columns['Height'].EditorClass.ClassName='TTrackBar','Custom height editor');
    CBAutoEdit.Checked:=not CBAutoEdit.Checked;
    Check(TeeGrid1.Editing.AutoEdit=CBAutoEdit.Checked,'Automatic editing');
    Button1.Click;
    Button2.Click;
    Button3.Click;
    Check(TeeGrid1.CellFormat.Cell[1,1].Format.Brush.Visible,'First cell brush');
    Check(TeeGrid1.CellFormat.Cell[2,1].Format.Brush.Visible,'Second cell brush');
    Check(TeeGrid1.Rows.Items[3].Format.Brush.Visible,'Row brush');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormCellEditors, FormCellEditors);
  RunDemo(ExerciseDemo);
end.
