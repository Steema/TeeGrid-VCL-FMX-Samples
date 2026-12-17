program DataSetRowTests;

{$IFDEF TEST_FMX}
  {$APPTYPE CONSOLE}
{$ELSE}
  {$APPTYPE GUI}
{$ENDIF}

uses
  SysUtils, Classes, DB,
  {$IFDEF TEST_FMX} System.UITypes, FMX.Forms, FMX.Types, FMX.Controls, FMX.Edit, FMXTee.Grid,
  {$ELSE}
  Winapi.Windows, Vcl.Forms, VCLTee.Grid,
  DataSetTestForm in 'DataSetTestForm.pas' {RowTestForm},
  {$ENDIF}
  DemoOptions in '..\demos\DemoOptions.pas',
  {$IFDEF TEST_FIREDAC}
  FireDAC.Comp.Client, FireDAC.Comp.DataSet, FireDAC.Stan.Intf,
  FireDAC.Stan.Option, FireDAC.Stan.Def, FireDAC.Stan.Async, FireDAC.DApt,
  {$ELSE} DBClient, MidasLib, {$ENDIF}
  Tee.Grid.Columns, Tee.GridData, Tee.GridData.DB;

type
  TTestDataSet = {$IFDEF TEST_FIREDAC} TFDMemTable {$ELSE} TClientDataSet {$ENDIF};

procedure Report(const Text:string);
{$IFDEF TEST_FMX}
begin
  WriteLn(Text);
end;
{$ELSE}
var Bytes:UTF8String;
    Written:DWORD;
begin
  // The PowerShell runner redirects stdout. A GUI build has no console.
  Bytes:=UTF8String(Text+sLineBreak);
  WriteFile(GetStdHandle(STD_OUTPUT_HANDLE),Bytes[1],Length(Bytes),Written,nil);
end;
{$ENDIF}

{$IFDEF TEST_FMX}
type
  TKeyForm=class(TForm)
    procedure Press(Key:Word; Shift:TShiftState=[]);
  end;

procedure TKeyForm.Press(Key:Word; Shift:TShiftState);
var C:WideChar;
    Up:Word;
begin
  Up:=Key;
  C:=#0;
  KeyDown(Key,C,Shift);
  KeyUp(Up,C,Shift);
  Application.ProcessMessages;
end;

procedure TestFMXKeys;
var Form:TKeyForm;
    Grid:TTeeGrid;
    Data:TTestDataSet;

  function Editor:TEdit;
  begin
    if (Form.Focused=nil) or not (Form.Focused.GetObject is TEdit) then
      raise Exception.Create('No focused editor');
    Result:=TEdit(Form.Focused.GetObject);
  end;

begin
  Form:=TKeyForm.CreateNew(nil);
  try
    Data:=TTestDataSet.Create(Form);
    Data.FieldDefs.Add('Name',ftString,20);
    Data.FieldDefs.Add('City',ftString,20);
    Data.CreateDataSet;
    Data.AppendRecord(['A','B']);
    Grid:=TTeeGrid.Create(Form);
    Grid.Parent:=Form;
    Grid.Align:=TAlignLayout.Client;
    Grid.Data:=TVirtualDBData.From(Data);
    Grid.Editing.AutoAppend:=True;
    Grid.Editing.TabNavigation:=True;
    Form.Show;
    Grid.SetFocus;
    Application.ProcessMessages;
    Grid.Selected.Column:=Grid.Columns[0];
    Form.Press(vkDown);
    if Data.State<>dsInsert then raise Exception.Create('Down failed');
    Editor.Text:='hola';
    Form.Press(vkTab);
    if (Grid.Selected.Column<>Grid.Columns[1]) or (Data.State<>dsInsert) then
      raise Exception.Create('Tab failed');
    Editor.Text:='Vic';
    Form.Press(vkTab,[ssShift]);
    if (Grid.Selected.Column<>Grid.Columns[0]) or (Editor.Text<>'hola') then
      raise Exception.Create('Shift+Tab failed');
    Form.Press(vkDown);
    if (Data.State<>dsInsert) or (Grid.Data.Count<>3) then
      raise Exception.Create('Second Down failed');
    Editor.Text:='next';
    Form.Press(vkDown);
    if (Data.State<>dsInsert) or (Grid.Data.Count<>4) then
      raise Exception.Create('Down did not save the active cell');
    Data.Cancel;
    if Data.Fields[0].AsString<>'next' then
      raise Exception.Create('Last edit was not saved');
    Data.Prior;
    if (Data.Fields[0].AsString<>'hola') or (Data.Fields[1].AsString<>'Vic') then
      raise Exception.Create('Saved fields differ');
  finally
    Form.Free;
  end;
end;
{$ENDIF}

procedure TestRows(const Mode:TVirtualFetchMode);
var
  Form:TForm;
  Grid:TTeeGrid;
  Data:TTestDataSet;

  procedure Check(const Row:Integer; const State:TDataSetState; const Expected:String);
  var I:Integer;
      Values,S:String;
  begin
    if Grid.Data.Count<>Length(Expected) then
      raise Exception.CreateFmt('Expected %d rows, got %d',[Length(Expected),Grid.Data.Count]);
    Values:='';
    for I:=0 to Grid.Data.Count-1 do
    begin
      S:=Grid.Data.AsString(Grid.Columns[0],I);
      if S='' then
         S:='_';
      Values:=Values+S;
    end;

    if (Grid.Selected.Row<>Row) or (Data.State<>State) or (Values<>Expected) or
       ((State<>dsInsert) and (Data.RecNo<>Row+1)) then
       raise Exception.CreateFmt('Expected %s row %d state %d, got %s row %d state %d RecNo %d',
         [Expected,Row,Ord(State),Values,Grid.Selected.Row,Ord(Data.State),Data.RecNo]);
  end;

begin
  Report(TTestDataSet.ClassName+' fetch mode '+IntToStr(Ord(Mode)));
  Form:=TForm.CreateNew(nil);
  try
    Data:=TTestDataSet.Create(Form);
    Data.FieldDefs.Add('Name',ftString,20);
    Data.CreateDataSet;
    Data.AppendRecord(['a']);
    Data.AppendRecord(['b']);
    Data.AppendRecord(['c']);
    Data.RecNo:=2;

    Grid:=TTeeGrid.Create(Form);
    Grid.Parent:=Form;
    Grid.Data:=TVirtualDBData.From(Data);
    TVirtualDBData(Grid.Data).FetchMode:=Mode;
    Check(1,dsBrowse,'abc');

    Data.Insert;
    Check(1,dsInsert,'a_bc');
    Grid.Data.EditMode(TEditMode.Start);
    Grid.Data.SetValue(Grid.Columns[0],1,'x');
    Check(1,dsInsert,'axbc');
    Grid.Data.EditMode(TEditMode.Cancel);
    Check(1,dsBrowse,'abc');

    Data.Append;
    Check(3,dsInsert,'abc_');
    Data.Fields[0].AsString:='d';
    Data.Post;
    Check(3,dsBrowse,'abcd');

    Data.First;
    Data.Insert;
    Check(0,dsInsert,'_abcd');
    Grid.Data.SetValue(Grid.Columns[0],0,'z');
    Grid.Data.EditMode(TEditMode.Finish);
    Check(0,dsBrowse,'zabcd');

    Grid.Selected.Column:=Grid.Columns[0];
    Grid.Selected.Row:=2;
    Check(2,dsBrowse,'zabcd');
    Data.Edit;
    Grid.Data.SetValue(Grid.Columns[0],2,'y');
    Check(2,dsEdit,'zaycd');
    Data.Cancel;
    Check(2,dsBrowse,'zabcd');
    Data.Edit;
    Grid.Data.SetValue(Grid.Columns[0],2,'w');
    Data.Post;
    Check(2,dsBrowse,'zawcd');

    Data.Append;
    Data.Cancel;
    Check(4,dsBrowse,'zawcd');
    Data.RecNo:=3;
    Data.Insert;
    Check(2,dsInsert,'za_wcd');
    Grid.Data.SetValue(Grid.Columns[0],2,'m');
    Data.DisableControls;
    Data.EnableControls;
    Check(2,dsInsert,'zamwcd');
    Data.Post;
    Check(2,dsBrowse,'zamwcd');
    Data.Append;
    Grid.Data.SetValue(Grid.Columns[0],6,'n');
    Check(6,dsInsert,'zamwcdn');
    Data.Cancel;
    Check(5,dsBrowse,'zamwcd');

    Data.EmptyDataSet;
    Data.Insert;
    Check(0,dsInsert,'_');
    Data.Cancel;
    if Grid.Data.Count<>0 then
       raise Exception.Create('Unexpected row after Cancel');
  finally
    Form.Free;
  end;
end;

begin
  try
    Application.Initialize;
    {$IFDEF TEST_FMX}
    TestFMXKeys;
    {$ELSE}
    Application.MainFormOnTaskbar:=True;
    if not IsAutoRun then
    begin
      Application.CreateForm(TRowTestForm, RowTestForm);
      Application.Run;
      Exit;
    end;
    with TRowTestForm.Create(nil) do
    try
      TestControls;
    finally
      Free;
    end;
    {$ENDIF}
    TestRows(TVirtualFetchMode.Automatic);
    TestRows(TVirtualFetchMode.All);
    TestRows(TVirtualFetchMode.Partial);
    Report('PASS');
  except
    on E:Exception do
    begin
      {$IFNDEF TEST_FMX}
      if not IsAutoRun then Application.ShowException(E);
      {$ENDIF}
      Report(E.ClassName+': '+E.Message);
      Halt(1);
    end;
  end;
end.
