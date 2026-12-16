program TeeGrid_TList_Data;

uses
  System.StartUpCopy,
  FMX.Types,
  FMX.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, FMXTee.Grid,
  Unit_TList in 'Unit_TList.pas' {FormGridTList},
  Unit_MyData in '..\Unit_MyData.pas';

{$R *.res}
{$DEFINE DEMO_FMX}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with FormGridTList do
  begin
    CBExample.ItemIndex:=1;
    Check(CBAncestor.Enabled and (TeeGrid1.Data.Count=20),'Cars list');
    CBAncestor.IsChecked:=not CBAncestor.IsChecked;
    CBExample.ItemIndex:=0;
    Check(not CBAncestor.Enabled and (TeeGrid1.Data.Count=20),'Persons list');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}

//  GlobalUseGPUCanvas:=True;
  Application.Initialize;
  PrepareDemo;
  Application.CreateForm(TFormGridTList, FormGridTList);
  RunDemo(ExerciseDemo);
end.
