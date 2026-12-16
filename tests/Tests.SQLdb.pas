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
    FParameters: TMARSParameters; // the connection definitions, to load them again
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
    [Test] procedure PooledConnection;
    [Test] procedure PoolKeepsAtMostMaximumItems;
    [Test] procedure PoolSkipsConnectionsInUse;
    [Test] procedure PoolAfterAnError;
    [Test] procedure PoolDroppedWithTheDefinition;
    [Test] procedure PoolUnderConcurrentRequests;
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
  System.JSON, System.StrUtils, System.Rtti, System.Generics.Collections, Data.DB, Data.Sqldb, Data.BufDataset, Data.SqlDb.Sqlite3, Api.Sqlite3dyn, Data.SqlDb.Mysql80
, IdHTTP
, MARS.Core.Engine, MARS.Core.Activation.Interfaces, MARS.Core.Registry, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.JSON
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
    // the physical connection (its Tag, set once) of a pooled definition and of one that is not; with
    // leaveopen a write left uncommitted
    [GET, Path('pooled'), Produces(TMediaType.TEXT_PLAIN)]
    function Pooled([Context, Connection('POOLED_DB')] const ADB: TMARSSQLdb;
      [QueryParam('leaveopen')] const ALeaveOpen: string): string;
    [GET, Path('notpooled'), Produces(TMediaType.TEXT_PLAIN)]
    function NotPooled([Context, Connection('TEST_DB')] const ADB: TMARSSQLdb): string;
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

var
  ConnectionTag: Integer = 0;

function TagOf(const AConnection: TSQLConnector): string;
begin
  if AConnection.Tag = 0 then
    AConnection.Tag := InterlockedIncrement(ConnectionTag);
  Result := IntToStr(AConnection.Tag);
end;

function TSQLdbResource.Pooled(const ADB: TMARSSQLdb; const ALeaveOpen: string): string;
begin
  // the tag, and whether the transaction of the previous request is still active
  Result := TagOf(ADB.Connection) + ':' + BoolToStr(ADB.Connection.Transaction.Active, True);
  ADB.Query('select count(*) from items'); // a statement on it, as a request does
  if ALeaveOpen = 'true' then // a transaction given: no autocommit
    ADB.ExecuteSQL('insert into items (name) values (''leftopen'')', ADB.Connection.Transaction);
end;

function TSQLdbResource.NotPooled(const ADB: TMARSSQLdb): string;
begin
  Result := TagOf(ADB.Connection);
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
  // concurrent requests: SQLite waits for a lock instead of failing at once with "database is locked"
  // (SQLdb has no parameter for it)
  if Result = '' then
    TMARSSQLdb.AfterCreateConnection :=
      procedure (const AConnection: TSQLConnector; const AActivation: IMARSActivation)
      begin
        AConnection.Connected := True;
        sqlite3_busy_timeout(AConnection.Handle, 5000);
      end;
end;

function TMARSSQLdbTest.CreateTableSQL: string;
begin
  Result := 'create table items (id integer primary key autoincrement, name varchar(50))';
end;

procedure TMARSSQLdbTest.SetupFixture;
var
  LParameters: TMARSParameters;
  LSQLdb: TMARSSQLdb;
  LParam: TPair<string, TValue>;
  LNames: TArray<string>;
  LName: string;
begin
  FParameters := TMARSParameters.Create('');
  LParameters := FParameters;
  FAvailable := DefineConnection(LParameters);
  // POOLED_DB: TEST_DB with a pool of one connection
  LNames := [];
  for LParam in LParameters do
    if StartsText('SQLdb.TEST_DB.', LParam.Key) then
      LNames := LNames + [LParam.Key];
  for LName in LNames do
    LParameters.Values['SQLdb.POOLED_DB.' + Copy(LName, Length('SQLdb.TEST_DB.') + 1, MaxInt)] :=
      LParameters.ByNameAsText(LName);
  LParameters.Values['SQLdb.POOLED_DB.Pooled'] := 'True';
  LParameters.Values['SQLdb.POOLED_DB.POOL_MaximumItems'] := '1';
  TMARSSQLdb.LoadConnectionDefs(LParameters, 'SQLdb');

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
  TMARSSQLdb.CloseConnectionDefs(['TEST_DB', 'POOLED_DB']); // POOLED_DB: its idle connection freed
  FreeAndNil(FParameters);
  TMARSSQLdb.AfterCreateConnection := nil;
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

procedure TMARSSQLdbTest.PooledConnection;
var
  LStatus: Integer;
  LFirst, LContent: string;
begin
  if not CheckAvailable then
    Exit;
  LFirst := Call('GET', 'sqldb/pooled?leaveopen=true', LStatus);
  Assert.AreEqual(200, LStatus, LFirst);
  LContent := Call('GET', 'sqldb/pooled', LStatus);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.EndsWith(':False', LContent, 'what the first request left open was rolled back');
  Assert.AreEqual(LFirst, LContent, 'the same connection, from the pool');
  LContent := Call('GET', 'sqldb/items', LStatus);
  Assert.DoesNotContain(LContent, 'leftopen');

  // without Pooled, a new connection each time
  LFirst := Call('GET', 'sqldb/notpooled', LStatus);
  Assert.AreEqual(200, LStatus, LFirst);
  LContent := Call('GET', 'sqldb/notpooled', LStatus);
  Assert.AreNotEqual(LFirst, LContent);
end;

type
  // requests to the pooled endpoint from a thread: each must succeed and find no transaction left active
  TPooledCaller = class(TThread)
  private
    FTest: TMARSSQLdbTest;
    FCount: Integer;
    FFailures: Integer;
    FLastError: string;
  protected
    procedure Execute; override;
  public
    constructor Create(const ATest: TMARSSQLdbTest; const ACount: Integer);
  end;

constructor TPooledCaller.Create(const ATest: TMARSSQLdbTest; const ACount: Integer);
begin
  FTest := ATest;
  FCount := ACount;
  inherited Create(False);
end;

procedure TPooledCaller.Execute;
var
  LIndex, LStatus: Integer;
  LContent: string;
begin
  for LIndex := 1 to FCount do
    try
      LContent := FTest.Call('GET', 'sqldb/pooled', LStatus);
      if (LStatus <> 200) or not EndsText(':False', LContent) then
      begin
        Inc(FFailures);
        FLastError := IntToStr(LStatus) + ' ' + LContent;
      end;
    except
      on E: Exception do
      begin
        Inc(FFailures);
        FLastError := E.ClassName + ': ' + E.Message;
      end;
    end;
end;

// the connection of a new TMARSSQLdb on the definition, then the instance freed (the connection given back)
function TouchAndRelease(const AConnectionDefName: string): TSQLConnector;
var
  LSQLdb: TMARSSQLdb;
begin
  LSQLdb := TMARSSQLdb.Create(AConnectionDefName);
  try
    Result := LSQLdb.Connection;
    LSQLdb.Query('select count(*) from items', nil, False).Free;
  finally
    LSQLdb.Free;
  end;
end;

procedure TMARSSQLdbTest.PoolKeepsAtMostMaximumItems;
var
  LFirst, LSecond: TMARSSQLdb;
  LKept: TSQLConnector;
begin
  if not CheckAvailable then
    Exit;
  LFirst := TMARSSQLdb.Create('POOLED_DB');
  LSecond := TMARSSQLdb.Create('POOLED_DB');
  try
    Assert.IsTrue(LFirst.Connection <> LSecond.Connection, 'two at the same time: two connections');
    LKept := LFirst.Connection;
    FreeAndNil(LFirst);
    FreeAndNil(LSecond); // POOL_MaximumItems=1: freed, not kept
    Assert.AreEqual(1, TMARSSQLdb.IdleConnectionCount('POOLED_DB'));
    Assert.IsTrue(TouchAndRelease('POOLED_DB') = LKept, 'the first one given back is the one kept');
    Assert.AreEqual(1, TMARSSQLdb.IdleConnectionCount('POOLED_DB'));
  finally
    LSecond.Free;
    LFirst.Free;
  end;
  Assert.AreEqual(0, TMARSSQLdb.IdleConnectionCount('TEST_DB'), 'not pooled');
end;

procedure TMARSSQLdbTest.PoolSkipsConnectionsInUse;
var
  LSQLdb: TMARSSQLdb;
  LQuery: TSQLQuery;
  LTransaction: TSQLTransaction;
  LIdle: Integer;
  LKept: TSQLConnector;
begin
  if not CheckAvailable then
    Exit;
  LKept := TouchAndRelease('POOLED_DB');
  LIdle := TMARSSQLdb.IdleConnectionCount('POOLED_DB');
  Assert.AreEqual(1, LIdle);

  // a dataset still attached (not owned by a request): the connection is freed, not given back
  LSQLdb := TMARSSQLdb.Create('POOLED_DB');
  try
    Assert.IsTrue(LSQLdb.Connection = LKept);
    LQuery := LSQLdb.Query('select name from items', nil, False);
  finally
    LSQLdb.Free;
  end;
  try
    Assert.AreEqual(0, TMARSSQLdb.IdleConnectionCount('POOLED_DB'), 'a dataset was attached');
    Assert.IsNull(LQuery.DataBase, 'the dataset let go of the freed connection');
  finally
    LQuery.Free;
  end;

  // a transaction of its own still alive: the same
  LSQLdb := TMARSSQLdb.Create('POOLED_DB');
  try
    LTransaction := LSQLdb.CreateTransaction(False);
  finally
    LSQLdb.Free;
  end;
  try
    Assert.AreEqual(0, TMARSSQLdb.IdleConnectionCount('POOLED_DB'), 'a transaction was attached');
  finally
    LTransaction.Free;
  end;

  // the pool works again afterwards
  TouchAndRelease('POOLED_DB');
  Assert.AreEqual(1, TMARSSQLdb.IdleConnectionCount('POOLED_DB'));
end;

// the rows of items, through a query freed afterwards (a dataset left attached keeps the connection out of the pool)
function CountItems(const ASQLdb: TMARSSQLdb): Integer;
var
  LQuery: TSQLQuery;
begin
  LQuery := ASQLdb.Query('select count(*) from items', nil, False);
  try
    Result := LQuery.Fields[0].AsInteger;
  finally
    LQuery.Free;
  end;
end;

procedure TMARSSQLdbTest.PoolAfterAnError;
var
  LSQLdb: TMARSSQLdb;
  LKept: TSQLConnector;
  LCount: Integer;
begin
  if not CheckAvailable then
    Exit;
  LKept := TouchAndRelease('POOLED_DB');
  LSQLdb := TMARSSQLdb.Create('POOLED_DB');
  try
    Assert.IsTrue(LSQLdb.Connection = LKept);
    LCount := CountItems(LSQLdb);
    // a statement that fails, then a transaction that raises
    Assert.WillRaiseAny(procedure begin LSQLdb.ExecuteSQL('select * from no_such_table'); end);
    Assert.WillRaiseAny(
      procedure
      begin
        LSQLdb.InTransaction(
          procedure (ATransaction: TSQLTransaction)
          begin
            LSQLdb.ExecuteSQL('insert into items (name) values (''never'')', ATransaction);
            raise Exception.Create('rolled back');
          end);
      end);
  finally
    LSQLdb.Free;
  end;
  Assert.AreEqual(1, TMARSSQLdb.IdleConnectionCount('POOLED_DB'), 'given back after the errors');

  LSQLdb := TMARSSQLdb.Create('POOLED_DB');
  try
    Assert.IsTrue(LSQLdb.Connection = LKept);
    Assert.IsFalse(LSQLdb.Connection.Transaction.Active);
    Assert.AreEqual(LCount, CountItems(LSQLdb), 'nothing of the failed transaction');
    LSQLdb.InTransaction(
      procedure (ATransaction: TSQLTransaction)
      begin
        LSQLdb.ExecuteSQL('insert into items (name) values (''after the error'')', ATransaction);
      end);
  finally
    LSQLdb.Free;
  end;
  Assert.Contains(Call('GET', 'sqldb/items', LCount), 'after the error');
end;

procedure TMARSSQLdbTest.PoolDroppedWithTheDefinition;
begin
  if not CheckAvailable then
    Exit;
  TouchAndRelease('POOLED_DB');
  Assert.AreEqual(1, TMARSSQLdb.IdleConnectionCount('POOLED_DB'));
  // loaded again (i.e. a changed ini): the idle connections of the old one go
  TMARSSQLdb.LoadConnectionDefs(FParameters, 'SQLdb');
  Assert.AreEqual(0, TMARSSQLdb.IdleConnectionCount('POOLED_DB'), 'loaded again');
  TouchAndRelease('POOLED_DB');
  Assert.AreEqual(1, TMARSSQLdb.IdleConnectionCount('POOLED_DB'));
  // closed
  TMARSSQLdb.CloseConnectionDefs(['POOLED_DB']);
  Assert.AreEqual(0, TMARSSQLdb.IdleConnectionCount('POOLED_DB'), 'closed');
  Assert.WillRaise(procedure begin TouchAndRelease('POOLED_DB'); end, EMARSSQLdbException);
  TMARSSQLdb.LoadConnectionDefs(FParameters, 'SQLdb');
end;

procedure TMARSSQLdbTest.PoolUnderConcurrentRequests;
const
  THREADS = 8;
  REQUESTS = 40;
var
  LThreads: array of TPooledCaller;
  LIndex, LFailures, LStatus: Integer;
  LErrors: string;
begin
  if not CheckAvailable then
    Exit;
  SetLength(LThreads, THREADS);
  for LIndex := 0 to THREADS - 1 do
    LThreads[LIndex] := TPooledCaller.Create(Self, REQUESTS);
  LFailures := 0;
  LErrors := '';
  for LIndex := 0 to THREADS - 1 do
  begin
    LThreads[LIndex].WaitFor;
    Inc(LFailures, LThreads[LIndex].FFailures);
    if LThreads[LIndex].FLastError <> '' then
      LErrors := LErrors + LThreads[LIndex].FLastError + sLineBreak;
    LThreads[LIndex].Free;
  end;
  Assert.AreEqual(0, LFailures, LErrors);
  Assert.IsTrue(TMARSSQLdb.IdleConnectionCount('POOLED_DB') <= 1, 'never more than POOL_MaximumItems');
  Call('GET', 'sqldb/pooled', LStatus);
  Assert.AreEqual(200, LStatus, 'still working');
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
