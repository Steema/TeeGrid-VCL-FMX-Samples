program TeeGrid_Array_Data;

uses
  Vcl.Forms,
  DemoEditors in '..\..\DemoEditors.pas',
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Array in 'Unit_Array.pas' {FormArray},
  Unit_MyData in '..\Unit_MyData.pas';

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with FormArray do
  begin
    BInteger.Click;
    Check(TeeGrid1.Data.Count=100,'Integer array');
    BFloat.Click;
    Check(TeeGrid1.Data.Count=200,'Float array');
    BString.Click;
    Check(TeeGrid1.Data.Count=10,'String array');
    BTObject.Click;
    Check((TeeGrid1.Data.Count=10) and (TeeGrid1.Columns.Count>1),'Object array');
    BRecord.Click;
    Check((TeeGrid1.Data.Count=10) and (TeeGrid1.Footer.Count>0),'Record array');
    CheckEditor(Button1,'TTeeGridEditor');
    CheckEditor(Button2,'TGridBandsEditor');
    CheckEditor(Button5,'TGridBandsEditor');
    CBGdiPlus.Checked:=True;
    CheckEditor(BGDIPlusEdit,'TGDIPlusEditor');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormArray, FormArray);
  RunDemo(ExerciseDemo);
end.
