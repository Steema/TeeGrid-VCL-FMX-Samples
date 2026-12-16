program TeeGrid_Menu_Columns;

uses
  Vcl.Forms,
  DemoOptions in '..\..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Menu_Column in 'Unit_Menu_Column.pas' {Form27},
  Tee.Grid.OptionRender in 'Tee.Grid.OptionRender.pas';

{$R *.res}
{$I ..\..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with Form27 do
  begin
    TeeGrid1.Data.SetValue(TeeGrid1.Columns[1],0,'3');
    Check(TeeGrid1.Data.AsString(TeeGrid1.Columns[1],0)='3','Option value');
    TeeGrid1.OnDataChanged(TeeGrid1,TeeGrid1.Columns[1],0,'0','3');
    Check(Pos('Toyota,3',Memo2.Text)>0,'Updated CSV');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TForm27, Form27);
  RunDemo(ExerciseDemo);
end.
