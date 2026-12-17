unit DataSetTestForm;

interface

uses
  System.Classes, System.SysUtils, Data.DB, Vcl.Forms, Vcl.Controls,
  Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Buttons, Vcl.AppEvnts,
  VCLTee.Control, VCLTee.Grid, Tee.Grid.Columns, Tee.GridData.DB;

type
  TRowTestForm=class(TForm)
    Toolbar:TPanel;
    Heading:TLabel;
    Mode:TComboBox;
    InsertButton:TButton;
    AppendButton:TButton;
    EditButton:TButton;
    PostButton:TSpeedButton;
    CancelButton:TSpeedButton;
    ResetButton:TButton;
    DeleteButton:TButton;
    TabNavigation:TCheckBox;
    AutoAppend:TCheckBox;
    Grid:TTeeGrid;
    Details:TPanel;
    Status:TLabel;
    HintLabel:TLabel;
    Source:TDataSource;
    Events:TApplicationEvents;
    procedure FormCreate(Sender:TObject);
    procedure ResetClick(Sender:TObject);
    procedure DeleteClick(Sender:TObject);
    procedure OptionsClick(Sender:TObject);
    procedure ModeChange(Sender:TObject);
    procedure EditClick(Sender:TObject);
    procedure PostClick(Sender:TObject);
    procedure CancelClick(Sender:TObject);
    procedure Idle(Sender:TObject; var Done:Boolean);
  private
    Data:TDataSet;
    procedure RefreshStatus;
    procedure CellEdited(const Sender:TObject; const Editor:TControl;
      const Column:TColumn; const Row:Integer; var ChangeData:Boolean; var NewData:string);
  public
    procedure TestControls;
  end;

var
  RowTestForm:TRowTestForm;

implementation

uses
  Winapi.Windows, Winapi.Messages, System.TypInfo, Tee.Grid,
  {$IFDEF TEST_FIREDAC} FireDAC.Comp.Client {$ELSE} Datasnap.DBClient {$ENDIF};

{$R *.dfm}

procedure TRowTestForm.FormCreate(Sender:TObject);
begin
  {$IFDEF TEST_FIREDAC}
  Data:=TFDMemTable.Create(Self);
  {$ELSE}
  Data:=TClientDataSet.Create(Self);
  {$ENDIF}
  Data.FieldDefs.Add('Name',ftString,36);
  Data.FieldDefs.Add('City',ftString,36);
  {$IFDEF TEST_FIREDAC}
  TFDMemTable(Data).CreateDataSet;
  {$ELSE}
  TClientDataSet(Data).CreateDataSet;
  {$ENDIF}
  Source.DataSet:=Data;
  Grid.DataSource:=Source;
  Grid.OnCellEdited:=CellEdited;
  Grid.Editing.Text.Selected:=True;
  Grid.Selected.ScrollToView:=True;
  Grid.Rows.Height.Automatic:=False;
  Grid.Rows.Height.Value:=32;
  Heading.Caption:='TeeGrid   /   '+Data.ClassName;
  ResetClick(nil);
end;

procedure TRowTestForm.ResetClick(Sender:TObject);
begin
  Data.DisableControls;
  try
    {$IFDEF TEST_FIREDAC}
    TFDMemTable(Data).EmptyDataSet;
    {$ELSE}
    TClientDataSet(Data).EmptyDataSet;
    {$ENDIF}
    Data.AppendRecord(['Anna','Girona']);
    Data.AppendRecord(['Marc','Barcelona']);
    Data.AppendRecord(['Clara','Tarragona']);
    Data.AppendRecord(['Pau','Lleida']);
    Data.AppendRecord(['Laia','Vic']);
    Data.AppendRecord(['Jordi','Figueres']);
    Data.RecNo:=2;
  finally
    Data.EnableControls;
  end;
  RefreshStatus;
end;

procedure TRowTestForm.DeleteClick(Sender:TObject);
begin
  if (Data.State=dsBrowse) and not Data.IsEmpty then
    Data.Delete;
  RefreshStatus;
end;

procedure TRowTestForm.OptionsClick(Sender:TObject);
begin
  Grid.Editing.TabNavigation:=TabNavigation.Checked;
  Grid.Editing.AutoAppend:=AutoAppend.Checked;
end;

procedure TRowTestForm.ModeChange(Sender:TObject);
begin
  TVirtualDBData(Grid.Data).FetchMode:=TVirtualFetchMode(Mode.ItemIndex);
  RefreshStatus;
end;

procedure TRowTestForm.EditClick(Sender:TObject);
var ColumnIndex:Integer;
begin
  ColumnIndex:=0;
  if (Sender=EditButton) and Assigned(Grid.Selected.Column) then
    ColumnIndex:=Grid.Selected.Column.Index;

  if Sender=InsertButton then Data.Insert
  else if Sender=AppendButton then Data.Append
  else Data.Edit;

  // Insert and Append refresh the grid. Use the row selected by the data link.
  Grid.Selected.Column:=Grid.Columns[ColumnIndex];
  if Showing then
  begin
    Grid.SetFocus;
    Grid.Perform(WM_KEYDOWN,VK_F2,0);
  end;
  RefreshStatus;
end;

procedure TRowTestForm.CellEdited(const Sender:TObject; const Editor:TControl;
  const Column:TColumn; const Row:Integer; var ChangeData:Boolean; var NewData:string);
begin
  // Cancel restores the original record before the grid closes its editor.
  if not (Data.State in dsEditModes) then
    ChangeData:=False;
end;

procedure TRowTestForm.PostClick(Sender:TObject);
begin
  Data.Post;
  RefreshStatus;
end;

procedure TRowTestForm.CancelClick(Sender:TObject);
begin
  Data.Cancel;
  RefreshStatus;
end;

procedure TRowTestForm.Idle(Sender:TObject; var Done:Boolean);
begin
  if Assigned(Data) and Data.Active and Assigned(Grid.Data) then
    RefreshStatus;
end;

procedure TRowTestForm.RefreshStatus;
var Editing:Boolean;
begin
  Editing:=Data.State in dsEditModes;
  InsertButton.Enabled:=not Editing;
  AppendButton.Enabled:=not Editing;
  EditButton.Enabled:=not Editing and not Data.IsEmpty;
  DeleteButton.Enabled:=EditButton.Enabled and Data.CanModify;
  TabNavigation.Enabled:=not Editing;
  AutoAppend.Enabled:=not Editing;
  ResetButton.Enabled:=not Editing;
  Mode.Enabled:=not Editing;
  PostButton.Enabled:=Editing;
  CancelButton.Enabled:=Editing;
  Status.Caption:=Format('%s      Grid row %d of %d      RecNo %d      RecordCount %d',
    [GetEnumName(TypeInfo(TDataSetState),Ord(Data.State)),Grid.Selected.Row+1,
     Grid.Data.Count,Data.RecNo,Data.RecordCount]);
end;

procedure TRowTestForm.TestControls;
  procedure TypeInCell(Button:TButton; const Value:string);
  begin
    Button.SetFocus;
    Button.Click;
    if not (ActiveControl is TEdit) or not Grid.ContainsControl(ActiveControl) then
      raise Exception.Create(Button.Caption+' did not focus the cell editor');
    TEdit(ActiveControl).Text:=Value;
  end;

  procedure Press(Key:Word);
  begin
    PostMessage(ActiveControl.Handle,WM_KEYDOWN,Key,1);
    PostMessage(ActiveControl.Handle,WM_KEYUP,Key,LPARAM($C0000001));
    Application.ProcessMessages;
  end;

  procedure CheckRow(Row,Count:Integer; const Value:string);
  begin
    if (Grid.Selected.Row<>Row) or (Grid.Data.Count<>Count) or
       (Grid.Data.AsString(Grid.Columns[0],Row)<>Value) then
      raise Exception.CreateFmt('Expected row %d/%d "%s", got %d/%d "%s" state %d',
        [Row,Count,Value,Grid.Selected.Row,Grid.Data.Count,
         Grid.Data.AsString(Grid.Columns[0],Row),Ord(Data.State)]);
  end;
begin
  Show;
  Update;
  CheckRow(1,6,'Marc');
  TypeInCell(InsertButton,'New');
  CheckRow(1,7,'');
  CancelButton.Click;
  CheckRow(1,6,'Marc');
  Grid.Selected.Column:=Grid.Columns[1];
  TypeInCell(EditButton,'Reus');
  PostButton.Click;
  if Data.Fields[1].AsString<>'Reus' then
    raise Exception.Create('Edit did not update the selected city');
  CheckRow(1,6,'Marc');
  TypeInCell(InsertButton,'New');
  PostButton.Click;
  CheckRow(1,7,'New');
  ResetButton.Click;
  DeleteButton.Click;
  CheckRow(1,5,'Clara');
  ResetButton.Click;
  Grid.SetFocus;
  Grid.Selected.Column:=Grid.Columns[0];
  Grid.Selected.Row:=4;
  Press(VK_DOWN);
  CheckRow(5,6,'Jordi');
  AutoAppend.Checked:=False;
  Press(VK_DOWN);
  CheckRow(5,6,'Jordi');
  AutoAppend.Checked:=True;
  Grid.ReadOnly:=True;
  Press(VK_DOWN);
  CheckRow(5,6,'Jordi');
  Grid.ReadOnly:=False;
  Grid.Editing.EnterKey:=TEditingEnter.NextRow;
  TypeInCell(EditButton,'Jordi');
  Press(VK_RETURN);
  CheckRow(5,6,'Jordi');
  Grid.Editing.EnterKey:=TEditingEnter.NextCell;
  Grid.SetFocus;
  Press(VK_DOWN);
  if Data.State<>dsInsert then
    raise Exception.Create('Down did not append at the last record');
  CancelButton.Click;
  TabNavigation.Checked:=False;
  TypeInCell(EditButton,'Jordi');
  if (ActiveControl.Perform(WM_GETDLGCODE,0,0) and DLGC_WANTTAB)<>0 then
    raise Exception.Create('Tab navigation still enabled');
  CancelButton.Click;
  TabNavigation.Checked:=True;
  TypeInCell(AppendButton,'hola');
  if DeleteButton.Enabled then
    raise Exception.Create('Delete enabled during append');
  Press(VK_TAB);
  if (Data.State<>dsInsert) or (Grid.Selected.Column<>Grid.Columns[1]) or
     not (ActiveControl is TEdit) or not Grid.ContainsControl(ActiveControl) then
    raise Exception.Create('Tab did not keep the new row open in the City editor');
  CheckRow(6,7,'hola');
  if TEdit(ActiveControl).Text<>'' then
    raise Exception.Create('Previous cell text left in the City editor');
  TEdit(ActiveControl).Text:='Vic';
  Press(VK_DOWN);
  CheckRow(7,8,'');
  Press(VK_DOWN);
  CheckRow(7,8,'');
  CancelButton.Click;
  CheckRow(6,7,'hola');
  if Data.Fields[1].AsString<>'Vic' then
    raise Exception.Create('City not saved');
  ResetButton.Click;
  TypeInCell(AppendButton,'Cancel me');
  Press(VK_TAB);
  CancelButton.Click;
  CheckRow(5,6,'Jordi');
  ResetButton.Click;
  TypeInCell(AppendButton,'Test');
  CheckRow(6,7,'');
  PostButton.Click;
  CheckRow(6,7,'Test');
  TypeInCell(EditButton,'Changed');
  CancelButton.Click;
  CheckRow(6,7,'Test');
  while not Data.IsEmpty do
  begin
    if not DeleteButton.Enabled then
      raise Exception.Create('Delete disabled before last record');
    DeleteButton.Click;
  end;
  if DeleteButton.Enabled or (Grid.Data.Count<>0) then
    raise Exception.Create('Delete did not leave an empty grid');
  ResetButton.Click;
  CheckRow(1,6,'Marc');
end;

end.
