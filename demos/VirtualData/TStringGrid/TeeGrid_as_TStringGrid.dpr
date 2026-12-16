program TeeGrid_as_TStringGrid;

uses
  Vcl.Forms,
  DemoEditors in '..\..\DemoEditors.pas',
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_StringGrid in 'Unit_StringGrid.pas' {StringGridForm1};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with StringGridForm1 do
  begin
    ERows.Text:='12';
    EColumns.Text:='5';
    Check((TeeGrid1.Data.Count=12) and (TeeGrid1.Columns.Count=5),'Resize string grid');
    Benchmark.Click;
    Check(Pos('msec to repaint: 1000 times',Caption)>0,'String grid benchmark');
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
  Application.CreateForm(TStringGridForm, StringGridForm1);
  RunDemo(ExerciseDemo);
end.
