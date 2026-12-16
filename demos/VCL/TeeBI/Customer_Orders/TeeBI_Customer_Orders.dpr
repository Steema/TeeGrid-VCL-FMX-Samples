program TeeBI_Customer_Orders;

uses
  Vcl.Forms,
  DemoEditors in '..\..\..\DemoEditors.pas',
  DemoOptions in '..\..\..\DemoOptions.pas',
  Tee.Renders, System.SysUtils, VCLTee.Grid,
  Unit_Customer_Orders in 'Unit_Customer_Orders.pas' {FormDetailRows};

{$R *.res}
{$I ..\..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with FormDetailRows do
  begin
    CBExpander.ItemIndex:=1;
    CBExpander.OnChange(CBExpander);
    Check(Ord((TeeGrid1.Columns[0].Render as TExpanderRender).Style)=1,'Expander style');
    TeeGrid1.Grid.Paint;
    CheckEditor(Button1,'TTeeGridEditor');
    CheckEditor(Button2,'TFontEditor');
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormDetailRows, FormDetailRows);
  RunDemo(ExerciseDemo);
end.
