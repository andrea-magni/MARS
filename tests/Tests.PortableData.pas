unit Tests.PortableData;

{$I MARS.inc}

// One resource for Delphi and Free Pascal: TMARSFireDAC under Delphi, TMARSSQLdb under FPC, behind type
// aliases (docs/guide/free-pascal.md, "The same data access code"). Only the aliases and the definition of
// the connection (configuration) depend on the compiler. A SQLite database made for the test, called over
// HTTP. FPC: the SQLite library named by MARS_SQLITE_LIBRARY, else the default name of SQLdb; without it
// the tests pass with a message.

interface

uses
  System.Classes, System.SysUtils
, DUnitX.TestFramework
, MARS.Core.Engine.Interfaces, MARS.http.Server.Indy.Native, MARS.Utils.Parameters
;

{$I MARS.FPC.RTTI.inc}

type
  [TestFixture('Portable data access')]
  TMARSPortableDataTest = class
  private
    FEngine: IMARSEngine;
    FServer: TMARShttpServerIndyNative;
    FParameters: TMARSParameters;
    FDatabase: string;
    FAvailable: string; // '' when the database can be used, else why not
    function Call(const AMethod, APath: string; out AStatus: Integer; const ABody: string = '';
      const AContentType: string = ''): string;
    function CheckAvailable: Boolean;
  public
    [SetupFixture] procedure SetupFixture;
    [TearDownFixture] procedure TearDownFixture;

    [Test] procedure QueryAsJSON;
    [Test] procedure QueryWithParameterFromThePath;
    [Test] procedure QueryWithOnBeforeOpen;
    [Test] procedure QueryWithOnDataSetReady;
    [Test] procedure ExecuteSQLCommits;
    [Test] procedure ExecuteSQLWithBeforeExecute;
    [Test] procedure InTransactionCommits;
    [Test] procedure InTransactionRollsBack;
  end;

implementation

uses
  System.JSON, System.Generics.Collections, Data.DB
, IdHTTP
, MARS.Core.Engine, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.Registry
, MARS.Data.MessageBodyWriters
{$IFDEF FPC}
, Data.Sqldb, Data.SqlDb.Sqlite3, Api.Sqlite3dyn
, MARS.Data.SQLdb, MARS.Data.SQLdb.InjectionService
{$ELSE}
, System.IOUtils
, FireDAC.Stan.Def, FireDAC.Stan.Async, FireDAC.DApt, FireDAC.Phys.SQLite, FireDAC.ConsoleUI.Wait
, FireDAC.Stan.Param, FireDAC.Comp.Client
, MARS.Data.FireDAC, MARS.Data.FireDAC.InjectionService
{$ENDIF}
;

// the aliases: the rest of the unit is the same for both compilers
type
{$IFDEF FPC}
  TDB = TMARSSQLdb;
  TDBQuery = TSQLQuery;
  TDBTransaction = TSQLTransaction;
  TDBCommand = TSQLQuery;
{$ELSE}
  TDB = TMARSFireDAC;
  TDBQuery = TFDQuery;
  TDBTransaction = TFDTransaction;
  TDBCommand = TFDCommand;
{$ENDIF}

const
  PORT = 18194;
  DB_NAME = 'PORTABLE_DB';

type
  [Path('portable'), Connection(DB_NAME)]
  TPortableDataResource = class
  protected
    [Context] DB: TDB;
  public
    [GET, Path('items'), Produces(TMediaType.APPLICATION_JSON)]
    function Items: TDataSet;
    [GET, Path('items/{id}'), Produces(TMediaType.APPLICATION_JSON)]
    function Item: TDataSet; // :PathParam_id
    [GET, Path('find'), Produces(TMediaType.APPLICATION_JSON)]
    function Find([QueryParam('text')] const AText: string): TDataSet;
    [GET, Path('count'), Produces(TMediaType.TEXT_PLAIN)]
    function Count: string;
    [POST, Path('items'), Produces(TMediaType.TEXT_PLAIN)]
    function Add([FormParam('name')] const AName: string): string; // :FormParam_name
    [POST, Path('rename'), Produces(TMediaType.TEXT_PLAIN)]
    function Rename([QueryParam('from')] const AFrom: string; [QueryParam('to')] const ATo: string): string;
    [POST, Path('two'), Produces(TMediaType.TEXT_PLAIN)]
    function AddTwo: string;
    [POST, Path('failing'), Produces(TMediaType.TEXT_PLAIN)]
    function Failing: string;
  end;

{ TPortableDataResource }

function TPortableDataResource.Items: TDataSet;
begin
  Result := DB.Query('select id, name from items order by id');
end;

function TPortableDataResource.Item: TDataSet;
begin
  Result := DB.Query('select id, name from items where id = :PathParam_id');
end;

function TPortableDataResource.Find(const AText: string): TDataSet;
begin
  Result := DB.Query('select id, name from items where name like :pattern order by id', nil, True,
    procedure (AQuery: TDBQuery)
    begin
      AQuery.ParamByName('pattern').AsString := '%' + AText + '%';
    end);
end;

function TPortableDataResource.Count: string;
var
  LCount: Integer;
begin
  LCount := -1;
  DB.Query('select count(*) as n from items', nil, nil,
    procedure (AQuery: TDBQuery)
    begin
      LCount := AQuery.Fields[0].AsInteger;
    end);
  Result := IntToStr(LCount);
end;

function TPortableDataResource.Add(const AName: string): string;
begin
  Result := IntToStr(DB.ExecuteSQL('insert into items (name) values (:FormParam_name)'));
end;

function TPortableDataResource.Rename(const AFrom, ATo: string): string;
begin
  Result := IntToStr(DB.ExecuteSQL('update items set name = :newname where name = :oldname', nil,
    procedure (ACommand: TDBCommand)
    begin
      ACommand.Params.ParamByName('newname').AsString := ATo;
      ACommand.Params.ParamByName('oldname').AsString := AFrom;
    end));
end;

function TPortableDataResource.AddTwo: string;
begin
  DB.InTransaction(
    procedure (ATransaction: TDBTransaction)
    begin
      DB.ExecuteSQL('insert into items (name) values (''two-a'')', ATransaction);
      DB.ExecuteSQL('insert into items (name) values (''two-b'')', ATransaction);
    end);
  Result := 'done';
end;

function TPortableDataResource.Failing: string;
begin
  DB.InTransaction(
    procedure (ATransaction: TDBTransaction)
    begin
      DB.ExecuteSQL('insert into items (name) values (''never'')', ATransaction);
      raise Exception.Create('rolled back');
    end);
  Result := 'not here';
end;

// the names of the rows of a JSON array of records, separated by commas
function JSONNames(const AContent: string): string;
var
  LArray: TJSONValue;
  LIndex: Integer;
begin
  Result := '';
  LArray := TJSONObject.ParseJSONValue(AContent);
  try
    if LArray is TJSONArray then
      for LIndex := 0 to TJSONArray(LArray).Count - 1 do
      begin
        if LIndex > 0 then
          Result := Result + ',';
        Result := Result + (TJSONArray(LArray).Items[LIndex] as TJSONObject).GetValue('name').Value;
      end;
  finally
    LArray.Free;
  end;
end;

{ TMARSPortableDataTest }

function TMARSPortableDataTest.Call(const AMethod, APath: string; out AStatus: Integer;
  const ABody: string; const AContentType: string): string;
var
  LClient: TIdHTTP;
  LBody, LResponse: TStringStream;
  LURL: string;
begin
  LURL := Format('http://localhost:%d/rest/default/%s', [PORT, APath]);
  LClient := TIdHTTP.Create(nil);
  LBody := TStringStream.Create(ABody, TEncoding.UTF8);
  LResponse := TStringStream.Create('', TEncoding.UTF8);
  try
    LClient.HTTPOptions := LClient.HTTPOptions + [hoNoProtocolErrorException, hoWantProtocolErrorContent];
    LClient.Request.ContentType := AContentType;
    if AMethod = 'POST' then
      LClient.Post(LURL, LBody, LResponse)
    else
      LClient.Get(LURL, LResponse);
    AStatus := LClient.ResponseCode;
    Result := LResponse.DataString;
  finally
    LResponse.Free;
    LBody.Free;
    LClient.Free;
  end;
end;

function TMARSPortableDataTest.CheckAvailable: Boolean;
begin
  Result := FAvailable = '';
  if not Result then
    Assert.Pass('Portable data access tests skipped: ' + FAvailable);
end;

procedure TMARSPortableDataTest.SetupFixture;
var
  LDB: TDB;
begin
  FParameters := TMARSParameters.Create('');
  FAvailable := '';
  // the definition of the connection: configuration, as in the ini of a server
{$IFDEF FPC}
  if GetEnvironmentVariable('MARS_SQLITE_LIBRARY') <> '' then
    SQLiteDefaultLibrary := GetEnvironmentVariable('MARS_SQLITE_LIBRARY');
  try
    InitializeSqlite;
  except
    on E: Exception do
      FAvailable := 'no SQLite library (' + E.Message + '): set MARS_SQLITE_LIBRARY';
  end;
  FDatabase := IncludeTrailingPathDelimiter(GetTempDir) + 'MARSTestsPortable.sqlite';
  FParameters.Values['SQLdb.' + DB_NAME + '.ConnectorType'] := 'SQLite3';
  FParameters.Values['SQLdb.' + DB_NAME + '.DatabaseName'] := FDatabase;
  TDB.LoadConnectionDefs(FParameters, 'SQLdb');
{$ELSE}
  FDatabase := TPath.Combine(TPath.GetTempPath, 'MARSTestsPortable.sqlite');
  FParameters.Values['FireDAC.' + DB_NAME + '.DriverID'] := 'SQLite';
  FParameters.Values['FireDAC.' + DB_NAME + '.Database'] := FDatabase;
  TDB.LoadConnectionDefs(FParameters, 'FireDAC');
{$ENDIF}
  DeleteFile(FDatabase);

  if FAvailable = '' then
  begin
    LDB := TDB.Create(DB_NAME);
    try
      LDB.ExecuteSQL('create table items (id integer primary key autoincrement, name varchar(50))');
      LDB.ExecuteSQL('insert into items (name) values (''first'')');
      LDB.ExecuteSQL('insert into items (name) values (''second'')');
    finally
      LDB.Free;
    end;
  end;

  FEngine := TMARSEngine.Create('PortableDataTestEngine');
  FEngine.Port := PORT;
  FEngine.PortSSL := 0;
  FEngine.AddApplication('DefaultApp', '/default', ['Tests.PortableData.TPortableDataResource']);
  FServer := TMARShttpServerIndyNative.Create(FEngine);
  FServer.DefaultPort := PORT;
  FServer.Active := True;
end;

procedure TMARSPortableDataTest.TearDownFixture;
begin
  FreeAndNil(FServer);
  FEngine := nil;
  TDB.CloseConnectionDefs([DB_NAME]);
  FreeAndNil(FParameters);
  if FDatabase <> '' then
    DeleteFile(FDatabase);
end;

procedure TMARSPortableDataTest.QueryAsJSON;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('GET', 'portable/items/1', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.AreEqual('first', JSONNames(LContent));
  LContent := Call('GET', 'portable/items', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.StartsWith('first,second', JSONNames(LContent)); // other tests may have added rows
end;

procedure TMARSPortableDataTest.QueryWithParameterFromThePath;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('GET', 'portable/items/2', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.AreEqual('second', JSONNames(LContent));
end;

procedure TMARSPortableDataTest.QueryWithOnBeforeOpen;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('GET', 'portable/find?text=eco', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.AreEqual('second', JSONNames(LContent));
end;

procedure TMARSPortableDataTest.QueryWithOnDataSetReady;
var
  LStatus: Integer;
  LContent, LItems: string;
begin
  if not CheckAvailable then
    Exit;
  LItems := Call('GET', 'portable/items', LStatus);
  LContent := Call('GET', 'portable/count', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.AreEqual(Integer(Length(JSONNames(LItems).Split([',']))), StrToInt(LContent));
end;

procedure TMARSPortableDataTest.ExecuteSQLCommits;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('POST', 'portable/items', LStatus, 'name=added', TMediaType.APPLICATION_FORM_URLENCODED_TYPE);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.AreEqual('1', LContent, 'rows affected');
  // another request, another connection: the row is committed
  LContent := Call('GET', 'portable/find?text=added', LStatus);
  Assert.AreEqual('added', JSONNames(LContent));
end;

procedure TMARSPortableDataTest.ExecuteSQLWithBeforeExecute;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('POST', 'portable/items', LStatus, 'name=torename', TMediaType.APPLICATION_FORM_URLENCODED_TYPE);
  Assert.AreEqual(200, LStatus, LContent);
  LContent := Call('POST', 'portable/rename?from=torename&to=renamed', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.AreEqual('1', LContent, 'rows affected');
  LContent := Call('GET', 'portable/find?text=rename', LStatus);
  Assert.AreEqual('renamed', JSONNames(LContent));
end;

procedure TMARSPortableDataTest.InTransactionCommits;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('POST', 'portable/two', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  LContent := Call('GET', 'portable/find?text=two-', LStatus);
  Assert.AreEqual('two-a,two-b', JSONNames(LContent));
end;

procedure TMARSPortableDataTest.InTransactionRollsBack;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('POST', 'portable/failing', LStatus);
  Assert.AreEqual(500, LStatus, LContent);
  LContent := Call('GET', 'portable/find?text=never', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.AreEqual('', JSONNames(LContent));
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSPortableDataTest);
  MARSRegister(TPortableDataResource);

end.
