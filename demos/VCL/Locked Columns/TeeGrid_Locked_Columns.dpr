program TeeGrid_Locked_Columns;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Locked_Columns in 'Unit_Locked_Columns.pas' {FormLocked};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
var I:Integer;
begin
  with FormLocked do
  begin
    LBColumns.ItemIndex:=0;
    LBColumns.OnClick(LBColumns);
    for I:=0 to 2 do
    begin
      RGLocked.ItemIndex:=I;
      RGLocked.OnClick(RGLocked);
      Check(Ord(TeeGrid1.Columns[0].Locked)=I,'Lock column');
    end;
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormLocked, FormLocked);
  RunDemo(ExerciseDemo);
end.
