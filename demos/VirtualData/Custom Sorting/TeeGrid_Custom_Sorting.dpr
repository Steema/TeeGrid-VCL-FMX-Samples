program TeeGrid_Custom_Sorting;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  Tee.Grid.Header, System.SysUtils, VCLTee.Grid,
  Unit_Custom_Sorting in 'Unit_Custom_Sorting.pas' {Form1},
  Unit_MyData in '..\Unit_MyData.pas';

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
var Sorter:TSortableHeader;
    I,Pass,Diff:Integer;
begin
  with Form1 do
  begin
    Sorter:=TeeGrid1.Header.SortRender as TSortableHeader;
    for Pass:=1 to 2 do
    begin
      Sorter.OnSortBy(Sorter,TeeGrid1.Columns[0]);
      Check((SortColumn=0) and (SortAsc=(Pass=1)),'Sort direction');
      for I:=1 to TeeGrid1.Data.Count-1 do
      begin
        Diff:=CompareText(TeeGrid1.Data.AsString(TeeGrid1.Columns[0],I-1),
                          TeeGrid1.Data.AsString(TeeGrid1.Columns[0],I));
        Check(((Pass=1) and (Diff<=0)) or ((Pass=2) and (Diff>=0)),'Name sort');
      end;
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
  Application.CreateForm(TForm1, Form1);
  RunDemo(ExerciseDemo);
end.
