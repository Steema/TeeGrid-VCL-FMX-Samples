unit Unit_Master_Detail_Two_Grids;

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Variants,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics, FMX.Dialogs,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.Phys.SQLite, FireDAC.Phys.SQLiteDef,
  FireDAC.Stan.ExprFuncs, FireDAC.FMXUI.Wait, FireDAC.Stan.Param, FireDAC.DatS,
  FireDAC.DApt.Intf, FireDAC.DApt, FMXTee.Control, FMXTee.Grid, Data.DB,
  FireDAC.Comp.DataSet, FireDAC.Comp.Client, FireDAC.Phys.SQLiteWrapper.Stat;

type
  TForm54 = class(TForm)
    Sqlite_demoConnection: TFDConnection;
    CustomersTable: TFDQuery;
    DataSource1: TDataSource;
    DataSource2: TDataSource;
    TeeGrid1: TTeeGrid;
    TeeGrid2: TTeeGrid;
    OrdersTable: TFDTable;
    procedure FormCreate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  Form54: TForm54;

implementation

{$R *.fmx}

uses DemoOptions;

procedure TForm54.FormCreate(Sender: TObject);
begin
  if IsAutoRun then
  begin
    Sqlite_demoConnection.Params.Clear;
    Sqlite_demoConnection.Params.DriverID:='SQLite';
    Sqlite_demoConnection.Params.Database:=':memory:';
    Sqlite_demoConnection.ExecSQL('create table Customers (CustomerID integer primary key, CompanyName text, '+
      'ContactName text, ContactTitle text, Address text, City text, Region text, PostalCode text, Country text, Phone text, Fax text)');
    Sqlite_demoConnection.ExecSQL('create table Orders (OrderID integer primary key, CustomerID integer, '+
      'EmployeeID integer, OrderDate date, RequiredDate date, ShippedDate date, ShipVia integer, Freight real, '+
      'ShipName text, ShipAddress text, ShipCity text, ShipRegion text, ShipPostalCode text, ShipCountry text)');
    Sqlite_demoConnection.ExecSQL('insert into Customers (CustomerID,CompanyName) values (1,''Acme''),(2,''Example'')');
    Sqlite_demoConnection.ExecSQL('insert into Orders (OrderID,CustomerID) values (10,1),(20,2)');
  end;
  CustomersTable.Open;
  OrdersTable.Open;
  if IsAutoRun then
  begin
    CustomersTable.Next;
    if OrdersTable.FieldByName('OrderID').AsInteger<>20 then
      raise Exception.Create('Detail did not follow the customer');
  end;
end;

end.
