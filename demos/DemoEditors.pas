unit DemoEditors;

interface

uses Vcl.StdCtrls;

procedure CheckEditor(Button:TButton; const ExpectedClass:string);

implementation

uses System.SysUtils, System.UITypes, Vcl.Forms, Vcl.ExtCtrls;

type
  TEditorCheck=class
    Expected:string;
    Seen:Boolean;
    procedure OnTimer(Sender:TObject);
  end;

procedure TEditorCheck.OnTimer(Sender:TObject);
var I:Integer;
    Editor:TForm;
begin
  for I:=0 to Screen.FormCount-1 do
  begin
    Editor:=Screen.Forms[I];
    if Editor.Visible and (fsModal in Editor.FormState) and
       (Editor.ClassName=Expected) then
    begin
      Seen:=True;
      Editor.ModalResult:=mrCancel;
      Exit;
    end;
  end;
end;

procedure CheckEditor(Button:TButton; const ExpectedClass:string);
var Probe:TEditorCheck;
    Timer:TTimer;
begin
  if not Button.Enabled then
    raise Exception.Create(Button.Name+' is disabled');
  Probe:=TEditorCheck.Create;
  try
    Probe.Expected:=ExpectedClass;
    Timer:=TTimer.Create(nil);
    try
      Timer.Interval:=100;
      Timer.OnTimer:=Probe.OnTimer;
      Button.Click;
      if not Probe.Seen then
        raise Exception.Create(Button.Name+' did not open '+ExpectedClass);
    finally
      Timer.Free;
    end;
  finally
    Probe.Free;
  end;
end;

end.
