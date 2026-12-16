program VCL_TeeGrid_DataSet;

uses
  Vcl.Forms,
  DemoEditors in '..\..\..\DemoEditors.pas',
  DemoOptions in '..\..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Dataset in 'Unit_Dataset.pas' {FormGridDataset};

{$R *.res}
{$I ..\..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with FormGridDataset do
  begin
    ListBox1.ItemIndex:=2;
    ListBox1.OnClick(ListBox1);
    Check(TeeGrid1.DataSource=ClientDataSet2,'Second dataset');
    ListBox1.ItemIndex:=3;
    ListBox1.OnClick(ListBox1);
    Check(TeeGrid1.DataSource=DataSource1,'Data source binding');
    BenchmarkScrolling1.Click;
    Check(StrToIntDef(Caption,-1)>=0,'Scrolling benchmark');
    ListBox1.ItemIndex:=5;
    ListBox1.OnClick(ListBox1);
    Check(TeeGrid1.DataSource=FDMemTable1,'FireDAC binding');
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
  Application.CreateForm(TFormGridDataset, FormGridDataset);
  RunDemo(ExerciseDemo);
end.
