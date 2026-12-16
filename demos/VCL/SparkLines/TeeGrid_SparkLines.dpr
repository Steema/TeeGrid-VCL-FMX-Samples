program TeeGrid_SparkLines;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  Tee.Renders.SparkLines, System.SysUtils, VCLTee.Grid,
  UnitMain in 'UnitMain.pas' {MainForm};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
var I:Integer;
begin
  with MainForm do
  begin
    CheckBox1.Checked:=not CheckBox1.Checked;
    for I:=0 to CBStyle.Items.Count-1 do
    begin
      CBStyle.ItemIndex:=I;
      CBStyle.OnChange(CBStyle);
      Check(Ord((TeeGrid1.Columns['Sparks'].Render as TSparkLines).Style)=I,'Spark style');
      TeeGrid1.Grid.Paint;
    end;
    Check(CBStyle.Items.Count>1,'Spark styles');
  end;
end;

begin
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TMainForm, MainForm);
  RunDemo(ExerciseDemo);
end.
