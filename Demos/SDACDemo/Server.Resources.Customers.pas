(*
  Copyright 2025, MARS-Curiosity - REST Library

  Home: https://github.com/andrea-magni/MARS
*)

unit Server.Resources.Customers;

{$I MARS.inc}

interface

uses
  System.SysUtils, System.Classes, Data.DB
, MemDS, DBAccess, MSAccess, MSTransaction
, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.Exceptions, MARS.Metadata.Attributes
, MARS.Data.SDAC, MARS.Data.SDAC.Utils
;

type
  // the body of POST and PUT, i.e. {"name": "Ada Lovelace", "city": "London", "credit": 1500}
  TCustomer = record
    name: string;
    city: string;
    credit: Currency;
  end;

  // the response of POST customers/import
  TImportResult = record
    imported: Integer;
  end;

  // a row of CUSTOMERS as the queries return it (SQL Server: names as declared), for the
  // documentation: [MetaResult] shows its fields as the rows of the results in OpenAPI
  TCustomerRow = record
    id: Integer;
    name: string;
    city: string;
    credit: Currency;
  end;

  /// <summary> CRUD and more on the CUSTOMERS table, with Devart SDAC. Each method returns a
  /// dataset (TMSQuery) or an array of datasets: MARS writes it as application/json (an array
  /// of records), application/xml or application/json-sdac (for TMARSSDACResource on the
  /// client), according to the Accept header of the request. </summary>
  [Path('customers')]
  TCustomersResource = class
  protected
    // a TMARSSDAC bound to the MAIN_DB connection definition (SDAC.ConnectionDefName),
    // created for each request and freed after it with its connection, queries and commands
    [Context] SDAC: TMARSSDAC;
  public
    // the methods with a fixed path come before '{id}': the first method whose path matches
    // the URL is the one that is called

    /// <summary> GET customers, GET customers?city=London </summary>
    [GET, Produces(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_XML), Produces(APPLICATION_JSON_SDAC)]
    [MetaResult(TypeInfo(TCustomerRow), True, 'Customers')]
    function List([QueryParam('city')] const ACity: string): TMSQuery;

    /// <summary> Two datasets in one response: the customers and the totals by city </summary>
    [GET, Path('summary'), Produces(TMediaType.APPLICATION_JSON), Produces(APPLICATION_JSON_SDAC)]
    function Summary: TArray<TMemDataSet>;

    /// <summary> POST customers/transfer?from=1&to=2&amount=100: moves credit between two
    /// customers in a transaction </summary>
    [POST, Path('transfer'), Produces(TMediaType.TEXT_PLAIN)]
    function Transfer: string;

    /// <summary> Inserts or updates the records of the Customers dataset sent by the client
    /// (TMARSSDACResource with SendData = True): a record without id is a new one </summary>
    [POST, Path('import'), Consumes(APPLICATION_JSON_SDAC), Produces(TMediaType.APPLICATION_JSON)]
    function Import([BodyParam] const AData: TArray<TMemDataSet>): TImportResult;

    [GET, Path('{id}'), Produces(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_XML), Produces(APPLICATION_JSON_SDAC)]
    [MetaResult(TypeInfo(TCustomerRow), True, 'Customers')]
    function GetCustomer: TMSQuery;

    [POST, Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON)]
    [MetaResult(TypeInfo(TCustomerRow), True, 'Customers')]
    function Add([BodyParam] const ACustomer: TCustomer): TMSQuery;

    [PUT, Path('{id}'), Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON)]
    [MetaResult(TypeInfo(TCustomerRow), True, 'Customers')]
    function Update([BodyParam] const ACustomer: TCustomer): TMSQuery;

    [DELETE, Path('{id}')]
    procedure Delete;
  end;

implementation

uses
  MARS.Core.Registry
;

procedure SetCustomerParams(const AParams: TDAParams; const ACustomer: TCustomer);
begin
  AParams.ParamByName('name').AsString := ACustomer.name;
  AParams.ParamByName('city').AsString := ACustomer.city;
  AParams.ParamByName('credit').AsCurrency := ACustomer.credit;
end;

{ TCustomersResource }

function TCustomersResource.List(const ACity: string): TMSQuery;
begin
  if ACity = '' then
    Result := SDAC.Query('select * from customers order by name')
  else
    // QueryParam_city: MARS fills the parameter with the city query parameter of the URL
    Result := SDAC.Query('select * from customers where city = :QueryParam_city order by name');
end;

function TCustomersResource.Summary: TArray<TMemDataSet>;
begin
  // the name of each dataset is the name of its member in the response
  Result := [
    SDAC.SetName<TMSQuery>(SDAC.Query('select * from customers order by name'), 'Customers')
  , SDAC.SetName<TMSQuery>(SDAC.Query(
      'select city, count(*) as customers, sum(credit) as credit from customers group by city order by city'
    ), 'Cities')
  ];
end;

function TCustomersResource.Transfer: string;
var
  LRows: Integer;
begin
  // commit if the procedure ends normally, rollback if it raises an exception
  SDAC.InTransaction(
    procedure (ATransaction: TMSTransaction)
    begin
      LRows := SDAC.ExecuteSQL(
          'update customers set credit = credit - :QueryParam_amount'
        + ' where id = :QueryParam_from and credit >= :QueryParam_amount', ATransaction);
      if LRows = 0 then
        raise EMARSHttpException.Create('Customer not found or insufficient credit', 409);

      LRows := SDAC.ExecuteSQL(
        'update customers set credit = credit + :QueryParam_amount where id = :QueryParam_to', ATransaction);
      if LRows = 0 then
        raise EMARSHttpException.Create('Customer not found', 404);
    end
  );
  Result := 'Transfer done';
end;

function TCustomersResource.Import(const AData: TArray<TMemDataSet>): TImportResult;
var
  LCount: Integer;
begin
  LCount := 0;
  SDAC.InTransaction(
    procedure (ATransaction: TMSTransaction)
    var
      LDataSet: TMemDataSet;
      LUpdate, LInsert: TMSSQL;
    begin
      // owned by the request (context), as the transaction
      LUpdate := SDAC.CreateCommand(
        'update customers set name = :name, city = :city, credit = :credit where id = :id', ATransaction);
      LInsert := SDAC.CreateCommand(
        'insert into customers (name, city, credit) values (:name, :city, :credit)', ATransaction);
      for LDataSet in AData do // MARS frees the datasets of the body
      begin
        if not SameText(LDataSet.Name, 'Customers') then
          Continue;
        LDataSet.First;
        while not LDataSet.Eof do
        begin
          // a null id (a record added on the client) or an id that is not there: a new record,
          // the identity column gives it a new id
          LUpdate.ParamByName('id').Value := LDataSet.FieldByName('id').Value;
          LUpdate.ParamByName('name').AsString := LDataSet.FieldByName('name').AsString;
          LUpdate.ParamByName('city').AsString := LDataSet.FieldByName('city').AsString;
          LUpdate.ParamByName('credit').AsCurrency := LDataSet.FieldByName('credit').AsCurrency;
          LUpdate.Execute;
          if LUpdate.RowsAffected = 0 then
          begin
            LInsert.Params.AssignValues(LUpdate.Params);
            LInsert.Execute;
          end;
          Inc(LCount);
          LDataSet.Next;
        end;
      end;
    end
  );
  Result.imported := LCount;
end;

function TCustomersResource.GetCustomer: TMSQuery;
begin
  Result := SDAC.Query('select * from customers where id = :PathParam_id');
  if Result.IsEmpty then
    raise EMARSHttpException.Create('Customer not found', 404);
end;

function TCustomersResource.Add(const ACustomer: TCustomer): TMSQuery;
begin
  // OUTPUT returns the record just inserted, with the id given by the identity column
  Result := SDAC.Query('insert into customers (name, city, credit) output inserted.*'
    + ' values (:name, :city, :credit)', nil, True,
    procedure (AQuery: TMSQuery)
    begin
      SetCustomerParams(AQuery.Params, ACustomer);
    end
  );
end;

function TCustomersResource.Update(const ACustomer: TCustomer): TMSQuery;
var
  LRows: Integer;
begin
  LRows := SDAC.ExecuteSQL('update customers set name = :name, city = :city, credit = :credit where id = :PathParam_id', nil,
    procedure (ACommand: TMSSQL)
    begin
      SetCustomerParams(ACommand.Params, ACustomer);
    end
  );
  if LRows = 0 then
    raise EMARSHttpException.Create('Customer not found', 404);
  Result := GetCustomer;
end;

procedure TCustomersResource.Delete;
begin
  if SDAC.ExecuteSQL('delete from customers where id = :PathParam_id') = 0 then
    raise EMARSHttpException.Create('Customer not found', 404);
end;

initialization
  MARSRegister(TCustomersResource);

end.
