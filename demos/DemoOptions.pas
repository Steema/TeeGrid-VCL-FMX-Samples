unit DemoOptions;

interface

function IsAutoRun:Boolean;

implementation

uses System.SysUtils;

function IsAutoRun:Boolean;
begin
  Result:=FindCmdLineSwitch('autorun', ['-','/'], True) or
          FindCmdLineSwitch('-autorun', ['-'], True);
end;

end.
