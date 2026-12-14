unit Tests.SQLdb;

{$I MARS.inc}

// SQLdb (Free Pascal only): TMARSSQLdb injected in a resource, on a SQLite database made for the
// test, called over HTTP (MARS.http.Server.Indy.Native). The SQLite library: the one named by the
// environment variable MARS_SQLITE_LIBRARY, else the default name of SQLdb (sqlite3.dll,
// libsqlite3.so); without it the tests pass with a message.
// The same tests on MariaDB or MySQL (fixture "SQLdb MariaDB", connector MySQL 8.0: the client library
// libmysqlclient.so.21), when the environment variables MARS_MARIADB_HOST, MARS_MARIADB_PORT (default
// 3306), MARS_MARIADB_DATABASE, MARS_MARIADB_USER and MARS_MARIADB_PASSWORD are set: the table items is
// dropped and created again there.

interface

uses MARS.FPC.Compat,
  System.Classes, System.SysUtils
, DUnitX.TestFramework
, MARS.Core.Engine.Interfaces, MARS.http.Server.Indy.Native, MARS.Utils.Parameters
;

{$I MARS.FPC.RTTI.inc}

type
  [TestFixture('SQLdb')]
  TMARSSQLdbTest = class
  private
    FEngine: IMARSEngine;
    FServer: TMARShttpServerIndyNative;
    FDatabase: string;
    FAvailable: string; // '' when the SQLite library is there, else why not
    function Call(const AMethod, APath: string; out AStatus: Integer; const ABody: string = '';
      const AContentType: string = ''; const AAccept: string = ''): string;
    function CheckAvailable: Boolean;
  protected
    // the port of the test server, the definition of the connection TEST_DB (the reason why the tests
    // cannot run, '' when they can), the table items
    function Port: Integer; virtual;
    function DefineConnection(const AParameters: TMARSParameters): string; virtual;
    function CreateTableSQL: string; virtual;
  public
    [SetupFixture] procedure SetupFixture;
    [TearDownFixture] procedure TearDownFixture;

    [Test] procedure QueryAsJSON;
    [Test] procedure QueryWithParameterFromThePath;
    [Test] procedure ExecuteSQLCommits;
    [Test] procedure InTransactionRollsBack;
    [Test] procedure NativeFormatRoundTrip;
    [Test] procedure UnknownConnectionDefinition;
    [Test] procedure MCPToolAndResource;
    [Test] procedure ReadThenWriteInTransaction;
    [Test] procedure InjectedConnector;
    [Test] procedure ClientResource;
    [Test] procedure ClientDataSetResource;
  end;

  [TestFixture('SQLdb MariaDB')]
  TMARSSQLdbMariaDBTest = class(TMARSSQLdbTest)
  protected
    function Port: Integer; override;
    function DefineConnection(const AParameters: TMARSParameters): string; override;
    function CreateTableSQL: string; override;
  end;

implementation

uses
  System.JSON, Data.DB, Data.Sqldb, Data.BufDataset, Data.SqlDb.Sqlite3, Api.Sqlite3dyn, Data.SqlDb.Mysql80
, IdHTTP
, MARS.Core.Engine, MARS.Core.Registry, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.JSON
, MARS.Data.MessageBodyWriters
, MARS.Data.SQLdb, MARS.Data.SQLdb.Utils, MARS.Data.SQLdb.ReadersAndWriters
, MARS.MCP.Attributes, MARS.MCP.Data
, MARS.Client.Client.Indy, MARS.Client.Application, MARS.Client.SQLdb
;

const
  SQLITE_PORT = 18192;
  MARIADB_PORT = 18193;
  CYRILLIC = #$041F#$0440#$0438#$0432#$0435#$0442;

type
  [Path('sqldb'), Connection('TEST_DB')]
  TSQLdbResource = class
  protected
    [Context] FD: TMARSSQLdb;
  public
    [GET, Path('items'), Produces(TMediaType.APPLICATION_JSON)]
    function Items: TDataSet;
    [GET, Path('items/{id}'), Produces(TMediaType.APPLICATION_JSON)]
    function Item: TDataSet; // :PathParam_id
    [GET, Path('native'), Produces(APPLICATION_JSON_SQLdb)]
    function Native: TSQLQuery;
    [POST, Path('items'), Produces(TMediaType.TEXT_PLAIN)]
    function Add([FormParam('name')] const AName: string): string; // :FormParam_name
    [POST, Path('failing'), Produces(TMediaType.TEXT_PLAIN)]
    function Failing: string;
    [POST, Path('echo'), Consumes(APPLICATION_JSON_SQLdb), Produces(TMediaType.TEXT_PLAIN)]
    function Echo([BodyParam] const ADataSets: TArray<TBufDataset>): string;
    [GET, Path('unknown'), Connection('NO_SUCH_DB'), Produces(TMediaType.APPLICATION_JSON)]
    function Unknown: TDataSet;
    // a query on the default transaction, then a transaction of its own, in the same request
    [POST, Path('readthenwrite'), Produces(TMediaType.TEXT_PLAIN)]
    function ReadThenWrite: string;
    // a TSQLConnector injected as is, used with a TSQLQuery of the method
    [GET, Path('connector'), Produces(TMediaType.TEXT_PLAIN)]
    function ViaConnector([Context] const AConnector: TSQLConnector): string;
    // datasets in the native format, as the client components send them: the rows of each
    [POST, Path('import'), Consumes(APPLICATION_JSON_SQLdb), Produces(TMediaType.APPLICATION_JSON)]
    function Import([BodyParam] const ADataSets: TArray<TBufDataset>): TJSONObject;
  end;

  // MCP tools and resources returning SQLdb queries (MARS.MCP.Data): the arguments of a tool are not
  // values of the request, the query takes them in AOnBeforeOpen
  [Path('mcpsqldb'), Connection('TEST_DB'), MCPServerInfo('SQLdb MCP Test Server', '1.0.0')]
  TSQLdbMCPResource = class(TMCPDataResource)
  protected
    [Context] FD: TMARSSQLdb;
  public
    [MCPTool('find_items', 'Items whose name contains the given text')]
    function FindItems([MCPParam('nameContains', 'Text to search for')] const AText: string): TSQLQuery;

    [MCPResource('items://{id}', 'item', 'An item by id')]
    function ItemResource([MCPParam('id', 'Item id')] const AId: Integer): TSQLQuery;
  end;

{ TSQLdbMCPResource }

function TSQLdbMCPResource.FindItems(const AText: string): TSQLQuery;
begin
  Result := FD.Query('select id, name from items where name like :pattern order by id', nil, True,
    procedure (AQuery: TSQLQuery)
    begin
      AQuery.ParamByName('pattern').AsString := '%' + AText + '%';
    end);
end;

function TSQLdbMCPResource.ItemResource(const AId: Integer): TSQLQuery;
begin
  Result := FD.Query('select id, name from items where id = :id', nil, True,
    procedure (AQuery: TSQLQuery)
    begin
      AQuery.ParamByName('id').AsInteger := AId;
    end);
end;

{ TSQLdbResource }

function TSQLdbResource.Items: TDataSet;
begin
  Result := FD.Query('select id, name from items order by id');
end;

function TSQLdbResource.Item: TDataSet;
begin
  Result := FD.Query('select id, name from items where id = :PathParam_id');
end;

function TSQLdbResource.Native: TSQLQuery;
begin
  Result := FD.Query('select id, name from items order by id');
  Result.Name := 'items'; // the member of the native format
end;

function TSQLdbResource.Add(const AName: string): string;
begin
  Result := IntToStr(FD.ExecuteSQL('insert into items (name) values (:FormParam_name)'));
end;

function TSQLdbResource.Failing: string;
begin
  FD.InTransaction(
    procedure (ATransaction: TSQLTransaction)
    begin
      FD.ExecuteSQL('insert into items (name) values (''never'')', ATransaction);
      raise Exception.Create('rolled back');
    end);
  Result := 'not here';
end;

function TSQLdbResource.Echo(const ADataSets: TArray<TBufDataset>): string;
var
  LDataSet: TBufDataset;
begin
  Result := '';
  for LDataSet in ADataSets do
  begin
    LDataSet.First;
    Result := Result + Format('%s:%d:%s|', [LDataSet.Name, LDataSet.RecordCount, LDataSet.FieldByName('name').AsString]);
  end;
end;

function TSQLdbResource.Unknown: TDataSet;
begin
  Result := FD.Query('select 1');
end;

function TSQLdbResource.ReadThenWrite: string;
var
  LCount: Integer;
begin
  LCount := FD.Query('select count(*) as n from items').Fields[0].AsInteger;
  FD.InTransaction(
    procedure (ATransaction: TSQLTransaction)
    begin
      FD.ExecuteSQL('insert into items (name) values (''readthenwrite'')', ATransaction);
    end);
  Result := IntToStr(LCount);
end;

function TSQLdbResource.Import(const ADataSets: TArray<TBufDataset>): TJSONObject;
var
  LDataSet: TBufDataset;
begin
  Result := TJSONObject.Create;
  for LDataSet in ADataSets do
    Result.AddPair(LDataSet.Name, TJSONNumber.Create(LDataSet.RecordCount));
end;

function TSQLdbResource.ViaConnector(const AConnector: TSQLConnector): string;
var
  LQuery: TSQLQuery;
begin
  LQuery := TSQLQuery.Create(nil);
  try
    LQuery.DataBase := AConnector;
    LQuery.SQL.Text := 'select name from items where id = 1';
    LQuery.Open;
    Result := LQuery.Fields[0].AsString;
  finally
    LQuery.Free;
  end;
end;

// the name of the row AIndex of a JSON array of records, '' if there is no such row
function JSONName(const AContent: string; const AIndex: Integer): string;
var
  LArray: TJSONValue;
begin
  Result := '';
  LArray := TJSONObject.ParseJSONValue(AContent);
  try
    if (LArray is TJSONArray) and (AIndex < TJSONArray(LArray).Count) then
      Result := (TJSONArray(LArray).Items[AIndex] as TJSONObject).GetValue('name').Value;
  finally
    LArray.Free;
  end;
end;

{ TMARSSQLdbTest }

function TMARSSQLdbTest.CheckAvailable: Boolean;
begin
  Result := FAvailable = '';
  if not Result then
    Assert.Pass('SQLdb tests skipped: ' + FAvailable);
end;

function TMARSSQLdbTest.Port: Integer;
begin
  Result := SQLITE_PORT;
end;

function TMARSSQLdbTest.DefineConnection(const AParameters: TMARSParameters): string;
begin
  if GetEnvironmentVariable('MARS_SQLITE_LIBRARY') <> '' then
    SQLiteDefaultLibrary := GetEnvironmentVariable('MARS_SQLITE_LIBRARY');
  Result := '';
  try
    InitializeSqlite;
  except
    on E: Exception do
      Result := 'no SQLite library (' + E.Message + '): set MARS_SQLITE_LIBRARY';
  end;

  FDatabase := IncludeTrailingPathDelimiter(GetTempDir) + 'MARSTestsSQLdb.sqlite';
  DeleteFile(FDatabase);
  AParameters.Values['SQLdb.TEST_DB.ConnectorType'] := 'SQLite3';
  AParameters.Values['SQLdb.TEST_DB.DatabaseName'] := FDatabase;
end;

function TMARSSQLdbTest.CreateTableSQL: string;
begin
  Result := 'create table items (id integer primary key autoincrement, name varchar(50))';
end;

procedure TMARSSQLdbTest.SetupFixture;
var
  LParameters: TMARSParameters;
  LSQLdb: TMARSSQLdb;
begin
  LParameters := TMARSParameters.Create('');
  try
    FAvailable := DefineConnection(LParameters);
    TMARSSQLdb.LoadConnectionDefs(LParameters, 'SQLdb');
  finally
    LParameters.Free;
  end;

  if FAvailable = '' then
  begin
    LSQLdb := TMARSSQLdb.Create('TEST_DB');
    try
      LSQLdb.ExecuteSQL('drop table if exists items');
      LSQLdb.ExecuteSQL(CreateTableSQL);
      LSQLdb.ExecuteSQL('insert into items (name) values (''first'')');
      LSQLdb.ExecuteSQL('insert into items (name) values (''' + CYRILLIC + ''')');
    finally
      LSQLdb.Free;
    end;
  end;

  FEngine := TMARSEngine.Create('SQLdbTestEngine');
  FEngine.Port := Port;
  FEngine.PortSSL := 0;
  FEngine.AddApplication('DefaultApp', '/default', ['Tests.SQLdb.TSQLdbResource', 'Tests.SQLdb.TSQLdbMCPResource']);
  FServer := TMARShttpServerIndyNative.Create(FEngine);
  FServer.DefaultPort := Port;
  FServer.Active := True;
end;

procedure TMARSSQLdbTest.TearDownFixture;
begin
  FreeAndNil(FServer);
  FEngine := nil;
  TMARSSQLdb.CloseConnectionDefs(['TEST_DB']);
  if FDatabase <> '' then
    DeleteFile(FDatabase);
end;

{ TMARSSQLdbMariaDBTest }

function TMARSSQLdbMariaDBTest.Port: Integer;
begin
  Result := MARIADB_PORT;
end;

function TMARSSQLdbMariaDBTest.DefineConnection(const AParameters: TMARSParameters): string;
var
  LSQLdb: TMARSSQLdb;
begin
  Result := '';
  if GetEnvironmentVariable('MARS_MARIADB_HOST') = '' then
    Exit('no MariaDB: set MARS_MARIADB_HOST, MARS_MARIADB_DATABASE, MARS_MARIADB_USER, MARS_MARIADB_PASSWORD');
  AParameters.Values['SQLdb.TEST_DB.ConnectorType'] := 'MySQL 8.0';
  AParameters.Values['SQLdb.TEST_DB.HostName'] := GetEnvironmentVariable('MARS_MARIADB_HOST');
  AParameters.Values['SQLdb.TEST_DB.Port'] := GetEnvironmentVariable('MARS_MARIADB_PORT');
  AParameters.Values['SQLdb.TEST_DB.DatabaseName'] := GetEnvironmentVariable('MARS_MARIADB_DATABASE');
  AParameters.Values['SQLdb.TEST_DB.UserName'] := GetEnvironmentVariable('MARS_MARIADB_USER');
  AParameters.Values['SQLdb.TEST_DB.Password'] := GetEnvironmentVariable('MARS_MARIADB_PASSWORD');
  AParameters.Values['SQLdb.TEST_DB.CharSet'] := 'utf8mb4';
  // the library and the server, now: their errors are the reason why the tests cannot run
  TMARSSQLdb.LoadConnectionDefs(AParameters, 'SQLdb');
  try
    LSQLdb := TMARSSQLdb.Create('TEST_DB');
    try
      LSQLdb.Connection.Connected := True;
    finally
      LSQLdb.Free;
    end;
  except
    on E: Exception do
      Result := 'MariaDB not reachable: ' + E.ClassName + ': ' + E.Message;
  end;
end;

function TMARSSQLdbMariaDBTest.CreateTableSQL: string;
begin
  Result := 'create table items (id integer primary key auto_increment, name varchar(50)) character set utf8mb4';
end;

function TMARSSQLdbTest.Call(const AMethod, APath: string; out AStatus: Integer; const ABody: string;
  const AContentType: string; const AAccept: string): string;
var
  LClient: TIdHTTP;
  LBody, LResponse: TStringStream;
  LURL: string;
begin
  LURL := Format('http://localhost:%d/rest/default/%s', [Port, APath]);
  LClient := TIdHTTP.Create(nil);
  LBody := TStringStream.Create(ABody, TEncoding.UTF8);
  LResponse := TStringStream.Create('', TEncoding.UTF8);
  try
    LClient.HTTPOptions := LClient.HTTPOptions + [hoNoProtocolErrorException, hoWantProtocolErrorContent];
    LClient.Request.ContentType := AContentType;
    if AAccept <> '' then
      LClient.Request.Accept := AAccept;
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

procedure TMARSSQLdbTest.QueryAsJSON;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('GET', 'sqldb/items', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  // the first two rows (ExecuteSQLCommits may have added one); parsed, since non-ASCII characters
  // may be escaped
  Assert.AreEqual('first', JSONName(LContent, 0));
  Assert.AreEqual(CYRILLIC, JSONName(LContent, 1));
end;

procedure TMARSSQLdbTest.QueryWithParameterFromThePath;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('GET', 'sqldb/items/2', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.AreEqual(CYRILLIC, JSONName(LContent, 0));
  Assert.AreEqual('', JSONName(LContent, 1), 'one row');
end;

procedure TMARSSQLdbTest.ExecuteSQLCommits;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('POST', 'sqldb/items', LStatus, 'name=third', TMediaType.APPLICATION_FORM_URLENCODED_TYPE);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.AreEqual('1', LContent, 'rows affected');
  // another request, another connection: the row is committed
  LContent := Call('GET', 'sqldb/items/3', LStatus);
  Assert.AreEqual('[{"id":3,"name":"third"}]', LContent);
end;

procedure TMARSSQLdbTest.InTransactionRollsBack;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('POST', 'sqldb/failing', LStatus);
  Assert.AreEqual(500, LStatus, LContent);
  LContent := Call('GET', 'sqldb/items', LStatus);
  Assert.DoesNotContain(LContent, 'never');
end;

procedure TMARSSQLdbTest.NativeFormatRoundTrip;
var
  LStatus: Integer;
  LContent: string;
  LJSON: TJSONObject;
  LDataSets: TArray<TBufDataset>;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('GET', 'sqldb/native', LStatus, '', '', APPLICATION_JSON_SQLdb);
  Assert.AreEqual(200, LStatus, LContent);

  LJSON := TJSONObject.ParseJSONValue(LContent) as TJSONObject;
  try
    Assert.IsNotNull(LJSON, LContent);
    LDataSets := TSQLdbDataSets.FromJSON(LJSON);
    try
      Assert.AreEqual<Integer>(1, Length(LDataSets));
      Assert.AreEqual('items', LDataSets[0].Name);
      Assert.IsTrue(LDataSets[0].RecordCount >= 2, 'every record, not only the first packet');
      LDataSets[0].Next;
      Assert.AreEqual(CYRILLIC, LDataSets[0].FieldByName('name').AsString);
    finally
      TSQLdbDataSets.FreeAll(LDataSets);
    end;
  finally
    LJSON.Free;
  end;

  // the same body back to the server: a TArray<TBufDataset> parameter
  LContent := Call('POST', 'sqldb/echo', LStatus, LContent, APPLICATION_JSON_SQLdb);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.StartsWith('items:', LContent);
  Assert.EndsWith(':first|', LContent);

  // not datasets: 400
  Call('POST', 'sqldb/echo', LStatus, '{"items":42}', APPLICATION_JSON_SQLdb);
  Assert.AreEqual(400, LStatus);
end;

procedure TMARSSQLdbTest.ReadThenWriteInTransaction;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('POST', 'sqldb/readthenwrite', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  LContent := Call('GET', 'sqldb/items', LStatus);
  Assert.Contains(LContent, 'readthenwrite', 'committed');
end;

procedure TMARSSQLdbTest.InjectedConnector;
var
  LStatus: Integer;
  LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('GET', 'sqldb/connector', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.AreEqual('first', LContent);
end;

// the client components on the native format: GET into TBufDataset instances, POST of their data
procedure TMARSSQLdbTest.ClientResource;
var
  LClient: TMARSIndyClient;
  LApplication: TMARSClientApplication;
  LResource: TMARSSQLdbResource;
  LTable: TBufDataset;
  LItem: TMARSSQLdbResourceDatasetsItem;
  LRows: Integer;
begin
  if not CheckAvailable then
    Exit;
  LClient := TMARSIndyClient.Create(nil);
  LApplication := TMARSClientApplication.Create(nil);
  LResource := TMARSSQLdbResource.Create(nil);
  LTable := TBufDataset.Create(nil);
  try
    LClient.MARSEngineURL := Format('http://localhost:%d/rest', [Port]);
    LApplication.Client := LClient;
    LApplication.AppName := 'default';
    LResource.Application := LApplication;
    LResource.Resource := 'sqldb/native';
    LItem := LResource.ResourceDataSets.Add;
    LItem.DataSetName := 'items';
    LItem.DataSet := LTable;

    LResource.GET;
    Assert.IsTrue(LTable.Active);
    LRows := LTable.RecordCount;
    Assert.IsTrue(LRows >= 2, 'every row');
    Assert.AreEqual('first', LTable.FieldByName('name').AsString);
    LTable.Next;
    Assert.AreEqual(CYRILLIC, LTable.FieldByName('name').AsString);

    // a row added on the client, the whole dataset sent back
    LTable.Append;
    LTable.FieldByName('name').AsString := 'client';
    LTable.Post;
    LItem.SendData := True;
    LResource.Resource := 'sqldb/import';
    LResource.POST;
    Assert.IsNotNull(LResource.POSTResponse);
    Assert.AreEqual(LRows + 1, (LResource.POSTResponse as TJSONObject).GetValue<Integer>('items'));

    // the dataset freed before the component: the item lets it go
    FreeAndNil(LTable);
    Assert.IsNull(LItem.DataSet);
  finally
    LTable.Free;
    LResource.Free;
    LApplication.Free;
    LClient.Free;
  end;
end;

procedure TMARSSQLdbTest.ClientDataSetResource;
var
  LClient: TMARSIndyClient;
  LApplication: TMARSClientApplication;
  LResource: TMARSSQLdbDataSetResource;
  LTable: TBufDataset;
begin
  if not CheckAvailable then
    Exit;
  LClient := TMARSIndyClient.Create(nil);
  LApplication := TMARSClientApplication.Create(nil);
  LResource := TMARSSQLdbDataSetResource.Create(nil);
  LTable := TBufDataset.Create(nil);
  try
    LClient.MARSEngineURL := Format('http://localhost:%d/rest', [Port]);
    LApplication.Client := LClient;
    LApplication.AppName := 'default';
    LResource.Application := LApplication;
    LResource.Resource := 'sqldb/native';
    LResource.DataSet := LTable;

    LResource.GET;
    Assert.IsTrue(LTable.RecordCount >= 2, 'every row');
    Assert.AreEqual('first', LTable.FieldByName('name').AsString);
  finally
    LTable.Free;
    LResource.Free;
    LApplication.Free;
    LClient.Free;
  end;
end;

procedure TMARSSQLdbTest.UnknownConnectionDefinition;
var
  LStatus: Integer;
  LContent: string;
begin
  LContent := Call('GET', 'sqldb/unknown', LStatus);
  Assert.AreEqual(500, LStatus, LContent);
end;

procedure TMARSSQLdbTest.MCPToolAndResource;
var
  LStatus: Integer;
  LContent: string;
  LJSON: TJSONObject;
  LValue: string;
begin
  if not CheckAvailable then
    Exit;
  LContent := Call('POST', 'mcpsqldb', LStatus
    , '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"find_items","arguments":{"nameContains":"irs"}}}'
    , TMediaType.APPLICATION_JSON, TMediaType.APPLICATION_JSON);
  Assert.AreEqual(200, LStatus, LContent);
  LJSON := TJSONObject.ParseJSONValue(LContent) as TJSONObject;
  try
    Assert.IsNotNull(LJSON, LContent);
    Assert.AreEqual(1, LJSON.GetValue<Integer>('result.structuredContent.rowCount'), LContent);
    Assert.AreEqual('first', LJSON.GetValue<string>('result.structuredContent.rows[0].name'), LContent);
  finally
    LJSON.Free;
  end;

  LContent := Call('POST', 'mcpsqldb', LStatus
    , '{"jsonrpc":"2.0","id":2,"method":"resources/read","params":{"uri":"items://2"}}'
    , TMediaType.APPLICATION_JSON, TMediaType.APPLICATION_JSON);
  Assert.AreEqual(200, LStatus, LContent);
  LJSON := TJSONObject.ParseJSONValue(LContent) as TJSONObject;
  try
    Assert.IsNotNull(LJSON, LContent);
    LValue := LJSON.GetValue<string>('result.contents[0].text');
    Assert.AreEqual(CYRILLIC, JSONName(LValue, 0), LValue);
  finally
    LJSON.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSSQLdbTest);
  TDUnitX.RegisterTestFixture(TMARSSQLdbMariaDBTest);
  MARSRegister(TSQLdbResource);
  MARSRegister(TSQLdbMCPResource);

end.
