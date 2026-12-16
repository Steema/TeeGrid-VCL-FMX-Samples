program TeeGrid_VCL_Ticker;

uses
  Vcl.Forms,
  DemoOptions in '..\..\DemoOptions.pas',
  System.SysUtils, VCLTee.Grid,
  Unit_Ticker in 'Unit_Ticker.pas' {TickerForm};

{$R *.res}
{$I ..\..\DemoAutoRun.inc}

procedure ExerciseDemo;
begin
  with TickerForm do
  begin
    TBSpeed.Position:=500;
    TBSpeed.OnChange(TBSpeed);
    Check(Timer1.Enabled and (Timer1.Interval=500),'Ticker interval');
    Timer1.OnTimer(Timer1);
  end;
end;

begin
  {$IFOPT D+}
  ReportMemoryLeaksOnShutdown:=True;
  {$ENDIF}
  Application.Initialize;
  PrepareDemo;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TTickerForm, TickerForm);
  RunDemo(ExerciseDemo);
end.
