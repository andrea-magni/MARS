unit Tests.Client.Log;

{$I MARS.inc}

interface

uses
  {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}System.Classes, System.SysUtils, System.StrUtils, System.SyncObjs
, DUnitX.TestFramework

, MARS.Core.Utils, MARS.Core.MediaType
, MARS.Client.Client, MARS.Client.Client.Indy{$IFDEF FPC}, MARS.Client.Client.FPHttp{$ELSE}, MARS.Client.Client.Net, MARS.Client.Client.Http{$ENDIF} // FPC: no System.Net
, MARS.Client.Log
, MARS.Client.Resource
{$IF Defined(FPC) or Defined(MARS_HTTP_SSE)}, MARS.Client.Resource.SSE{$IFEND} // FPC: TMARSHttpClient = TMARSFPHttpClient

, Tests.Client
;

{$I MARS.FPC.RTTI.inc}

const
  LOGIN_BODY = '{"username":"andrea","password":"test-only-password"}'; // a test fixture
  TOKEN = 'my-client-token';

type
  // same tests against every client implementation
  TClientLogTestBase<C: TMARSCustomClient> = class(TMARSResourceClientTest<C, TMARSClientResource>)
  private
    FEntries: TArray<TMARSClientLogEntry>;
    procedure HandleLog(Sender: TObject; const AEntry: TMARSClientLogEntry);
    function LastEntry: TMARSClientLogEntry;
    procedure GetText(const AResource: string);
    procedure PostLogin;
  public
    [Setup]
    procedure Setup;

    [Test] procedure LogsSuccessfulGet;
    [Test] procedure LogsHttpError;
    [Test] procedure LogsConnectionError;
    [Test] procedure MasksHeadersAndFieldsByDefault;
    [Test] procedure MaskingNone;
    [Test] procedure MaskingHeadersOnly;
    [Test] procedure MaskingAll;
    [Test] procedure ContentHeadersOnly;
    [Test] procedure ContentTruncated;
    [Test] procedure ContentFull;
    [Test] procedure RegisteredLoggerWithoutComponent;
    [Test] procedure CloneSetupCopiesLogSettings;
  end;

  [TestFixture('Client Log')]
  TIndyClientLogTest = class(TClientLogTestBase<TMARSIndyClient>)
  end;

{$IFDEF FPC}
  [TestFixture('Client Log FPHttp')]
  TFPHttpClientLogTest = class(TClientLogTestBase<TMARSFPHttpClient>)
  end;
{$ENDIF}
{$IFNDEF FPC}
  [TestFixture('Client Log Net')]
  TNetClientLogTest = class(TClientLogTestBase<TMARSNetClient>)
  end;

  [TestFixture('Client Log Http')]
  THttpClientLogTest = class(TClientLogTestBase<TMARSHttpClient>)
  end;
{$ENDIF}

{$IF Defined(FPC) or Defined(MARS_HTTP_SSE)}
  // server-sent events stream: open, error, reconnect and close are logged
  [TestFixture('Client Log SSE')]
  TSSEClientLogTest = class(TMARSResourceClientTest<TMARSHttpClient, TMARSClientResourceSSE>)
  private
    FLock: TCriticalSection;
    FClosed: TEvent;
    FEntries: TArray<TMARSClientLogEntry>;
    procedure HandleLog(Sender: TObject; const AEntry: TMARSClientLogEntry);
    procedure HandleError(ASender: TMARSClientResourceSSE; const AException: Exception;
      var AReconnect: Boolean);
  public
    procedure AfterConstruction; override;
    procedure BeforeDestruction; override;
    [Test] procedure LogsStreamErrorAndClose;
    // #319: a client of another kind is refused with a message that says what is needed
    [Test] procedure NeedsAnHttpClient;
  end;
{$IFEND}

  // masking and formatting helpers, no server involved
  [TestFixture('Client Log helpers')]
  TClientLogHelpersTest = class
  public
    [Test] procedure MaskJSONFields;
    [Test] procedure MaskUrlEncodedFields;
    [Test] procedure TextContentTypes;
    [Test] procedure RequestBodyFromParameters;
  end;

implementation

uses
  MARS.Utils.Parameters, MARS.Client.Utils
;

{ TClientLogTestBase<C> }

procedure TClientLogTestBase<C>.HandleLog(Sender: TObject; const AEntry: TMARSClientLogEntry);
begin
  FEntries := FEntries + [AEntry];
end;

function TClientLogTestBase<C>.LastEntry: TMARSClientLogEntry;
begin
  Assert.IsTrue(Length(FEntries) > 0, 'nothing logged');
  Result := FEntries[High(FEntries)];
end;

procedure TClientLogTestBase<C>.Setup;
var
  LDefaults: TMARSClientLogOptions;
begin
  FEntries := [];
  LDefaults := TMARSClientLogOptions.Create;
  try
    Client.LogOptions := LDefaults;
  finally
    LDefaults.Free;
  end;
  Client.OnLog := HandleLog;
  Client.AuthEndorsement := TMARSAuthEndorsement.AuthorizationBearer;
  FRequest.SpecificURL := '';
  FRequest.SpecificToken := '';
  FRequest.SpecificAccept := '';
  FRequest.SpecificContentType := '';
end;

procedure TClientLogTestBase<C>.GetText(const AResource: string);
begin
  FRequest.Resource := AResource;
  FRequest.SpecificAccept := TMediaType.TEXT_PLAIN;
  FRequest.GET(nil, nil, nil);
end;

procedure TClientLogTestBase<C>.PostLogin;
begin
  FRequest.Resource := 'test/login';
  FRequest.SpecificToken := TOKEN;
  FRequest.SpecificAccept := TMediaType.APPLICATION_JSON;
  FRequest.SpecificContentType := TMediaType.APPLICATION_JSON;
  FRequest.POST(
    procedure (AContent: TMemoryStream)
    var
      LBytes: TBytes;
    begin
      LBytes := TEncoding.UTF8.GetBytes(LOGIN_BODY);
      AContent.WriteBuffer(LBytes, Length(LBytes));
    end
  , nil, nil);
end;

procedure TClientLogTestBase<C>.LogsSuccessfulGet;
var
  LEntry: TMARSClientLogEntry;
begin
  GetText('test/helloworld');

  Assert.AreEqual<Integer>(1, Length(FEntries), 'one call, one entry');
  LEntry := LastEntry;
  Assert.AreSame(TObject(Client), LEntry.Client);
  Assert.AreEqual('GET', LEntry.Verb);
  Assert.IsTrue(LEntry.URL.EndsWith('/default/test/helloworld'), LEntry.URL);
  Assert.AreEqual(200, LEntry.StatusCode);
  Assert.IsTrue(LEntry.Succeeded);
  Assert.AreEqual('', LEntry.ExceptionClass);
  Assert.AreEqual(TMediaType.TEXT_PLAIN, LEntry.HeaderValue(LEntry.RequestHeaders, 'Accept'));
  Assert.AreEqual('Hello World!', LEntry.ResponseBody);
  Assert.AreEqual(Int64(12), LEntry.ResponseSize);
  Assert.IsTrue(StartsText(TMediaType.TEXT_PLAIN, LEntry.ResponseContentType), LEntry.ResponseContentType);
  Assert.IsTrue(Length(LEntry.ResponseHeaders) > 0, 'response headers');
  Assert.IsTrue(LEntry.DurationMs >= 0);
  Assert.IsTrue(LEntry.ToString.StartsWith('GET '), LEntry.ToString);
end;

procedure TClientLogTestBase<C>.LogsHttpError;
var
  LEntry: TMARSClientLogEntry;
  LCall: TTestLocalMethod;
begin
  LCall :=
    procedure
    begin
      GetText('test/notfound');
    end;
  Assert.WillRaiseAny(LCall);

  LEntry := LastEntry;
  Assert.AreEqual(404, LEntry.StatusCode);
  Assert.IsFalse(LEntry.Succeeded);
  Assert.AreNotEqual('', LEntry.ExceptionClass);
  Assert.Contains(LEntry.ResponseBody, 'nothing here');
end;

procedure TClientLogTestBase<C>.LogsConnectionError;
var
  LEntry: TMARSClientLogEntry;
  LCall: TTestLocalMethod;
begin
  FRequest.SpecificURL := 'http://127.0.0.1:1/nobody/listens/here';
  LCall :=
    procedure
    begin
      FRequest.GET(nil, nil, nil);
    end;
  Assert.WillRaiseAny(LCall);

  LEntry := LastEntry;
  Assert.AreEqual('http://127.0.0.1:1/nobody/listens/here', LEntry.URL);
  Assert.AreEqual(0, LEntry.StatusCode, 'no response');
  Assert.AreNotEqual('', LEntry.ExceptionClass);
  Assert.Contains(LEntry.ToString, 'no response');
end;

procedure TClientLogTestBase<C>.MasksHeadersAndFieldsByDefault;
var
  LEntry: TMARSClientLogEntry;
begin
  PostLogin;

  LEntry := LastEntry;
  Assert.AreEqual(200, LEntry.StatusCode, LEntry.ResponseBody);
  Assert.AreEqual(TMARSClientLog.MASK, LEntry.HeaderValue(LEntry.RequestHeaders, 'Authorization'));
  Assert.AreEqual(TMediaType.APPLICATION_JSON, LEntry.HeaderValue(LEntry.RequestHeaders, 'Content-Type'));
  Assert.AreEqual('{"username":"andrea","password":"***"}', LEntry.RequestBody);
  Assert.AreEqual(Int64(Length(LOGIN_BODY)), LEntry.RequestSize);
  Assert.Contains(LEntry.ResponseBody, '"name":"andrea"');
  Assert.Contains(LEntry.ResponseBody, '"Token":"***"');
  Assert.DoesNotContain(LEntry.ResponseBody, 'server-issued-token');
  Assert.DoesNotContain(LEntry.ToText, TOKEN);
end;

procedure TClientLogTestBase<C>.MaskingNone;
var
  LEntry: TMARSClientLogEntry;
begin
  Client.LogOptions.Masking := TMARSClientLogMasking.None;
  PostLogin;

  LEntry := LastEntry;
  Assert.AreEqual('Bearer ' + TOKEN, LEntry.HeaderValue(LEntry.RequestHeaders, 'Authorization'));
  Assert.AreEqual(LOGIN_BODY, LEntry.RequestBody);
  Assert.Contains(LEntry.ResponseBody, 'server-issued-token');
end;

procedure TClientLogTestBase<C>.MaskingHeadersOnly;
var
  LEntry: TMARSClientLogEntry;
begin
  Client.LogOptions.Masking := TMARSClientLogMasking.HeadersOnly;
  PostLogin;

  LEntry := LastEntry;
  Assert.AreEqual(TMARSClientLog.MASK, LEntry.HeaderValue(LEntry.RequestHeaders, 'Authorization'));
  Assert.AreEqual(LOGIN_BODY, LEntry.RequestBody);
end;

procedure TClientLogTestBase<C>.MaskingAll;
var
  LEntry: TMARSClientLogEntry;
begin
  Client.LogOptions.Masking := TMARSClientLogMasking.All;
  PostLogin;

  LEntry := LastEntry;
  Assert.AreEqual(TMARSClientLog.MASK, LEntry.HeaderValue(LEntry.RequestHeaders, 'Authorization'));
  Assert.AreEqual(TMediaType.APPLICATION_JSON, LEntry.HeaderValue(LEntry.RequestHeaders, 'Accept'));
  Assert.AreEqual(TMARSClientLog.MASK, LEntry.RequestBody);
  Assert.AreEqual(TMARSClientLog.MASK, LEntry.ResponseBody);
  Assert.AreEqual(Int64(Length(LOGIN_BODY)), LEntry.RequestSize);
  Assert.IsTrue(LEntry.ResponseSize > 0);
end;

procedure TClientLogTestBase<C>.ContentHeadersOnly;
var
  LEntry: TMARSClientLogEntry;
begin
  Client.LogOptions.Content := TMARSClientLogContent.HeadersOnly;
  PostLogin;

  LEntry := LastEntry;
  Assert.AreEqual('', LEntry.RequestBody);
  Assert.AreEqual('', LEntry.ResponseBody);
  Assert.AreEqual(Int64(Length(LOGIN_BODY)), LEntry.RequestSize);
  Assert.IsTrue(LEntry.ResponseSize > 0);
end;

procedure TClientLogTestBase<C>.ContentTruncated;
var
  LEntry: TMARSClientLogEntry;
begin
  GetText('test/big'); // 100000 bytes, default MaxBodySize 64 KB

  LEntry := LastEntry;
  Assert.AreEqual(Int64(100000), LEntry.ResponseSize);
  Assert.IsTrue(LEntry.ResponseBody.StartsWith(StringOfChar('x', TMARSClientLogOptions.DEFAULT_MAX_BODY_SIZE) + '...'));
  Assert.Contains(LEntry.ResponseBody, 'truncated');

  FEntries := [];
  Client.LogOptions.MaxBodySize := 10;
  GetText('test/big');
  Assert.IsTrue(LastEntry.ResponseBody.StartsWith('xxxxxxxxxx...'), LastEntry.ResponseBody);
end;

procedure TClientLogTestBase<C>.ContentFull;
begin
  Client.LogOptions.Content := TMARSClientLogContent.Full;
  GetText('test/big');

  Assert.AreEqual(StringOfChar('x', 100000), LastEntry.ResponseBody);
end;

procedure TClientLogTestBase<C>.RegisteredLoggerWithoutComponent;
var
  LCount: Integer;
  LIndex: Integer;
  LLastURL: string;
begin
  Client.OnLog := nil;
  LCount := 0;
  LIndex := TMARSCustomClient.RegisterLogger(
    procedure (const AEntry: TMARSClientLogEntry)
    begin
      Inc(LCount);
      LLastURL := AEntry.URL;
    end
  );
  try
    GetText('test/helloworld');
    Assert.AreEqual(1, LCount);
    Assert.IsTrue(LLastURL.EndsWith('test/helloworld'));

    // also clients created internally, i.e. by the class function shortcuts
    C.GetAsString(Client.MARSEngineURL + '/default/test/helloworld', '', TMediaType.TEXT_PLAIN);
    Assert.AreEqual(2, LCount);
  finally
    TMARSCustomClient.UnregisterLogger(LIndex);
  end;

  GetText('test/helloworld');
  Assert.AreEqual(2, LCount, 'unregistered');
  Assert.AreEqual<Integer>(0, Length(FEntries), 'OnLog unassigned');
end;

procedure TClientLogTestBase<C>.CloneSetupCopiesLogSettings;
var
  LClone: TMARSCustomClient;
begin
  Client.LogOptions.Masking := TMARSClientLogMasking.None;
  Client.LogOptions.MaxBodySize := 123;
  Client.SynchronizeLog := True;
  try
    LClone := C.Create(nil);
    try
      LClone.CloneSetup(Client);
      Assert.IsTrue(Assigned(LClone.OnLog));
      Assert.IsTrue(LClone.SynchronizeLog);
      Assert.AreEqual(123, LClone.LogOptions.MaxBodySize);
      Assert.IsTrue(LClone.LogOptions.Masking = TMARSClientLogMasking.None);
    finally
      LClone.Free;
    end;
  finally
    Client.SynchronizeLog := False;
  end;
end;

{$IF Defined(FPC) or Defined(MARS_HTTP_SSE)}
{ TSSEClientLogTest }

procedure TSSEClientLogTest.AfterConstruction;
begin
  inherited;
  FLock := TCriticalSection.Create;
  FClosed := TEvent.Create(nil, True, False, '');
end;

procedure TSSEClientLogTest.BeforeDestruction;
begin
  if Assigned(FRequest) then
    FRequest.Active := False;
  inherited;
  FreeAndNil(FClosed);
  FreeAndNil(FLock);
end;

procedure TSSEClientLogTest.HandleError(ASender: TMARSClientResourceSSE;
  const AException: Exception; var AReconnect: Boolean);
begin
  AReconnect := False;
end;

procedure TSSEClientLogTest.HandleLog(Sender: TObject; const AEntry: TMARSClientLogEntry);
begin
  // stream events arrive in the thread of the stream
  FLock.Enter;
  try
    FEntries := FEntries + [AEntry];
  finally
    FLock.Leave;
  end;
  if AEntry.Event = SSE_CLOSE then
    FClosed.SetEvent;
end;

procedure TSSEClientLogTest.NeedsAnHttpClient;
const
  OPEN_OR_ACTIVE: array[0..1] of Boolean = (True, False); // not a set: FPC would iterate a set
var
  LNetClient: TMARSCustomClient;
  LResource: TMARSClientResourceSSE;
  LOpen: Boolean;
begin
  LNetClient := {$IFDEF FPC}TMARSIndyClient{$ELSE}TMARSNetClient{$ENDIF}.Create(nil);
  LResource := TMARSClientResourceSSE.Create(nil);
  try
    LNetClient.Name := 'NetClient1';
    LResource.SpecificClient := LNetClient;
    for LOpen in OPEN_OR_ACTIVE do
      try
        if LOpen then
          LResource.Open
        else
          LResource.Active := True;
        Assert.Fail('no exception');
      except
        on E: EMARSClientException do
        begin
          Assert.Contains(E.Message, TMARSHttpClient.ClassName);
          Assert.Contains(E.Message, 'NetClient1 is a ' + LNetClient.ClassName);
        end;
      end;
    // closing a stream never opened is not an error
    LResource.Active := False;
    LResource.Close;
  finally
    LResource.Free;
    LNetClient.Free;
  end;
end;

procedure TSSEClientLogTest.LogsStreamErrorAndClose;
var
  LEntry: TMARSClientLogEntry;
  LEvents: string;
  LError: TMARSClientLogEntry;
  LCount: Integer;
begin
  Client.OnLog := HandleLog;
  FRequest.OnError := HandleError;
  FRequest.Resource := 'test/helloworld'; // text/plain, not an event stream
  FRequest.Active := True;

  Assert.IsTrue(FClosed.WaitFor(10000) = TWaitResult.wrSignaled, 'stream not closed');

  LEvents := '';
  LError := Default(TMARSClientLogEntry);
  FLock.Enter;
  try
    for LEntry in FEntries do
    begin
      LEvents := LEvents + LEntry.Event + ' ';
      if LEntry.Event = SSE_ERROR then
        LError := LEntry;
      Assert.AreEqual('GET', LEntry.Verb);
      Assert.IsTrue(LEntry.URL.EndsWith('/default/test/helloworld'), LEntry.URL);
      Assert.AreEqual('text/event-stream', LEntry.HeaderValue(LEntry.RequestHeaders, 'Accept'));
    end;
  finally
    FLock.Leave;
  end;

  Assert.Contains(LEvents, SSE_ERROR, LEvents);
  Assert.IsTrue(LEvents.TrimRight.EndsWith(SSE_CLOSE), LEvents);
  Assert.AreNotEqual('', LError.ExceptionClass);
  Assert.IsFalse(LError.Succeeded);
  Assert.Contains(LError.ToString, SSE_ERROR);

  // already closed by the server side: closing again logs nothing
  LCount := Length(FEntries);
  FRequest.Active := False;
  FLock.Enter;
  try
    Assert.AreEqual<Integer>(LCount, Length(FEntries), 'nothing more logged');
  finally
    FLock.Leave;
  end;
end;

{$IFEND}

{ TClientLogHelpersTest }

procedure TClientLogHelpersTest.MaskJSONFields;
var
  LOptions: TMARSClientLogOptions;
begin
  LOptions := TMARSClientLogOptions.Create;
  try
    // nested, case insensitive, escaped quotes, numbers and null
    Assert.AreEqual('{"user":{"name":"a","Password":"***"},"pin":1234,"secret":"***","token":"***"}',
      TMARSClientLog.MaskFields('{"user":{"name":"a","Password":"x\"y"},"pin":1234,"secret":42,"token":null}'
        , TMediaType.APPLICATION_JSON, LOptions));
    // truncated text
    Assert.AreEqual('[{"password":"***"},{"password":"***"',
      TMARSClientLog.MaskFields('[{"password":"a"},{"password":"bc', TMediaType.APPLICATION_JSON, LOptions));
    // other fields
    LOptions.MaskedFields := 'name';
    Assert.AreEqual('{"name":"***","password":"x"}',
      TMARSClientLog.MaskFields('{"name":"a","password":"x"}', TMediaType.APPLICATION_JSON, LOptions));
  finally
    LOptions.Free;
  end;
end;

procedure TClientLogHelpersTest.MaskUrlEncodedFields;
var
  LOptions: TMARSClientLogOptions;
begin
  LOptions := TMARSClientLogOptions.Create;
  try
    Assert.AreEqual('username=a&password=***&next=%2F',
      TMARSClientLog.MaskFields('username=a&password=secret&next=%2F', 'application/x-www-form-urlencoded', LOptions));

    LOptions.MaskedFields := 'username';
    Assert.AreEqual('username=***&password=secret',
      TMARSClientLog.MaskFields('username=a&password=secret', 'application/x-www-form-urlencoded', LOptions));
  finally
    LOptions.Free;
  end;
end;

procedure TClientLogHelpersTest.TextContentTypes;
begin
  Assert.IsTrue(TMARSClientLog.IsTextContentType('application/json; charset=utf-8'));
  Assert.IsTrue(TMARSClientLog.IsTextContentType('application/problem+json'));
  Assert.IsTrue(TMARSClientLog.IsTextContentType('text/html'));
  Assert.IsTrue(TMARSClientLog.IsTextContentType('application/x-www-form-urlencoded'));
  Assert.IsFalse(TMARSClientLog.IsTextContentType('application/octet-stream'));
  Assert.IsFalse(TMARSClientLog.IsTextContentType('image/png'));
  Assert.IsFalse(TMARSClientLog.IsTextContentType(''));
end;

procedure TClientLogHelpersTest.RequestBodyFromParameters;
var
  LOptions: TMARSClientLogOptions;
  LParams: TMARSParameters;
  LSize: Int64;
  LText: string;
begin
  LOptions := TMARSClientLogOptions.Create;
  try
    LParams := TMARSParameters.Create('');
    try
      LParams.Values['username'] := 'andrea';
      LParams.Values['password'] := 'secret';
      LText := TMARSClientLog.DescribeRequestBody(TMARSClientLogBody.FromParameters(LParams)
        , 'application/x-www-form-urlencoded', LOptions, LSize);
      Assert.Contains(LText, 'username=andrea');
      Assert.Contains(LText, 'password=***');
      Assert.DoesNotContain(LText, 'secret');
    finally
      LParams.Free;
    end;
  finally
    LOptions.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TIndyClientLogTest);
{$IFDEF FPC}
  TDUnitX.RegisterTestFixture(TFPHttpClientLogTest);
{$ENDIF}
{$IFNDEF FPC}
  TDUnitX.RegisterTestFixture(TNetClientLogTest);
  TDUnitX.RegisterTestFixture(THttpClientLogTest);
{$ENDIF}
{$IF Defined(FPC) or Defined(MARS_HTTP_SSE)}
  TDUnitX.RegisterTestFixture(TSSEClientLogTest);
{$IFEND}
  TDUnitX.RegisterTestFixture(TClientLogHelpersTest);

end.
