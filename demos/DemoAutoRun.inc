{ Shared by the VCL and FMX sample programs. }
type
  TDemoErrors = class
    class procedure Fail(Sender: TObject; E: Exception);
  end;

class procedure TDemoErrors.Fail(Sender: TObject; E: Exception);
var Log: TextFile;
begin
  // A modal exception dialog would leave an unattended run waiting for input.
  {$I-}
  AssignFile(Log, ParamStr(0)+'.log');
  Rewrite(Log);
  if IOResult=0 then
  begin
    WriteLn(Log,E.ClassName,': ',E.Message);
    CloseFile(Log);
  end;
  IOResult;
  {$I+}
  Halt(1);
end;

procedure PrepareDemo;
begin
  if IsAutoRun then
  begin
    ReportMemoryLeaksOnShutdown:=False;
    Application.OnException:=TDemoErrors.Fail;
  end;
end;

procedure RunDemo;
var I,Found: Integer;
    Grid: TTeeGrid;
begin
  if not IsAutoRun then
  begin
    Application.Run;
    Exit;
  end;

  try
    {$IFDEF DEMO_FMX}
    Application.RealCreateForms;
    {$ENDIF}
    Application.MainForm.Show;
    Application.ProcessMessages;
    Found:=0;
    for I:=0 to Application.MainForm.ComponentCount-1 do
      if Application.MainForm.Components[I] is TTeeGrid then
      begin
        Grid:=TTeeGrid(Application.MainForm.Components[I]);
        Inc(Found);
        if (Grid.Data=nil) or (Grid.Columns.Count=0) or (Grid.Data.Count<1) then
          raise Exception.Create(Grid.Name+' has no columns or data');
        Grid.Data.AsString(Grid.Columns[0],0);
      end;
    if Found=0 then
      raise Exception.Create('No TeeGrid on the main form');
    Application.MainForm.Hide;
    // The automatic path does not enter the normal application loop.
    Application.MainForm.Free;
  except
    on E:Exception do TDemoErrors.Fail(nil,E);
  end;
end;
