unit Tests.Client.Async;

{$I MARS.inc}

// The asynchronous methods of the client resources (GETAsync, POSTAsync...) with every client
// implementation: one call after another, the resource and its client still usable (#98).

interface

uses
  {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}System.Classes, System.SysUtils
, DUnitX.TestFramework
, MARS.Client.Client, MARS.Client.Client.Indy{$IFDEF FPC}, MARS.Client.Client.FPHttp{$ELSE}, MARS.Client.Client.Net, MARS.Client.Client.Http{$ENDIF} // FPC: no System.Net
, MARS.Client.Utils, MARS.Client.CustomResource, MARS.Client.Resource.JSON
, MARS.Client.Resource.FormUrlEncoded, MARS.Utils.Parameters
, IdSSLOpenSSL
, Tests.Client
;

{$I MARS.FPC.RTTI.inc}

type
  // raised by the handlers of the tests (#384); in the interface: the generic methods use it
  EHandlerBug = class(Exception);

  TAsyncClientTestBase<C: TMARSCustomClient> = class(TMARSResourceClientTest<C, TMARSClientResourceJSON>)
  private
    FDone: Boolean;
    FError: string;
    FRaised: string;
    // ApplicationHandleException: where Delphi sends the exceptions of the queued methods
    procedure HandleQueuedException(Sender: TObject);
    // runs AStart, then waits for its completion handler (synchronized: CheckSynchronize)
    procedure Wait(const AStart: TProc);
    function Completed: TProc<TMARSClientCustomResource>;
    function Failed: TMARSClientExecptionProc;
  public
    [Test]
    procedure GETAsyncTwice;
    [Test]
    procedure POSTAsyncTwice;
    [Test]
    procedure NotSynchronized;
    // calls on one resource completing together: each copies its status back onto the resource (#386)
    [Test]
    procedure ConcurrentNotSynchronized;
    // synchronized: the status is copied on the main thread, before the completion handler (#386)
    [Test]
    procedure SynchronizedStatusBeforeHandler;
    // an exception of the success handler is the caller's, not a failed request (#384)
    [Test]
    procedure SuccessHandlerErrorReachesCaller;
    [Test]
    procedure CompletionHandlerErrorOnMainThread;
    // a form resource: its parameters copied by the copy of the asynchronous call, the caller's own
    [Test]
    procedure FormPOSTAsyncTwice;
    // a form with every client, POST and PUT, values to encode
    [Test]
    procedure FormPOSTAndPUT;
    // the overloads of POST<R> and PUT<R> for an array of records, synchronous and asynchronous
    [Test]
    procedure ArrayOfRecordsPOSTAndPUT;
    // the fluent calls of Sync and Async: a record, an array of records, a TJSONValue, GET; BeforeExecute gets the body
    [Test]
    procedure FluentSyncAndAsync;
    // the class method GetJSONAsync<T>: the response as T; a failed request reaches OnException (and frees the
    // client it created)
    [Test]
    procedure GetJSONAsyncClassMethod;
    [Test]
    procedure GetJSONAsyncFailure;
  end;

  [TestFixture('Client Async')]
  TAsyncIndyClientTest = class(TAsyncClientTestBase<TMARSIndyClient>)
  end;

{$IFDEF FPC}
  [TestFixture('Client Async FPHttp')]
  TAsyncFPHttpClientTest = class(TAsyncClientTestBase<TMARSFPHttpClient>)
  end;
{$ENDIF}
{$IFNDEF FPC}
  [TestFixture('Client Async Net')]
  TAsyncNetClientTest = class(TAsyncClientTestBase<TMARSNetClient>)
  end;

  [TestFixture('Client Async Http')]
  TAsyncHttpClientTest = class(TAsyncClientTestBase<TMARSHttpClient>)
  end;
{$ENDIF}

  // the copy of an Indy client (the one of an asynchronous call) has an IOHandler of its own
  [TestFixture('Client Indy clone')]
  TIndyClientCloneTest = class
  private
    FVerifyCalls: Integer;
    function VerifyPeer(Certificate: TIdX509; AOk: Boolean; ADepth, AError: Integer): Boolean;
  public
    [Test]
    procedure SSLIOHandlerCloned;
    [Test]
    procedure ImplicitIOHandlerNotShared;
  end;

implementation

uses
  System.JSON, System.Diagnostics, System.SyncObjs
, IdIOHandler, IdHTTP
, MARS.Core.JSON, MARS.Core.MediaType
, Tests.Client.Resources
;

{ TAsyncClientTestBase<C> }

function TAsyncClientTestBase<C>.Completed: TProc<TMARSClientCustomResource>;
begin
  Result :=
    procedure (AResource: TMARSClientCustomResource)
    begin
      FDone := True;
    end;
end;

function TAsyncClientTestBase<C>.Failed: TMARSClientExecptionProc;
begin
  Result :=
    procedure (AException: Exception)
    begin
      FError := AException.ClassName + ': ' + AException.Message;
      FDone := True;
    end;
end;

procedure TAsyncClientTestBase<C>.Wait(const AStart: TProc);
var
  LWatch: TStopwatch;
begin
  FDone := False;
  FError := '';
  AStart();
  LWatch := TStopwatch.StartNew;
  while not FDone and (LWatch.ElapsedMilliseconds < 10000) do
  begin
    CheckSynchronize(10);
  end;
  Assert.IsTrue(FDone, 'completed');
  Assert.AreEqual('', FError);
  // the resource and its client, as they were
  Assert.IsNotNull(FRequest.Application, 'Application');
  Assert.IsNotNull(FRequest.Client, 'Client');
  Assert.AreSame(Client, FRequest.Client);
  Assert.AreEqual('http://localhost:8080/rest', FRequest.Client.MARSEngineURL);
end;

procedure TAsyncClientTestBase<C>.GETAsyncTwice;
var
  LIndex: Integer;
begin
  FRequest.Resource := 'test/requestDump';
  // a synchronous call first: the connection of the client in use
  FRequest.GET;
  for LIndex := 1 to 2 do
  begin
    Wait(
      procedure
      begin
        FRequest.GETAsync(nil, Completed(), Failed());
      end
    );
    Assert.IsTrue(FRequest.Response is TJSONObject, 'call ' + LIndex.ToString);
  end;
  // and a synchronous one after them
  FRequest.GET;
  Assert.IsTrue(FRequest.Response is TJSONObject);
end;

procedure TAsyncClientTestBase<C>.POSTAsyncTwice;
var
  LData: TLoginData;
  LIndex: Integer;
begin
  FRequest.Resource := 'test/login';
  FRequest.SpecificAccept := TMediaType.APPLICATION_JSON;
  FRequest.SpecificContentType := TMediaType.APPLICATION_JSON;
  for LIndex := 1 to 2 do
  begin
    LData.username := 'user' + LIndex.ToString;
    LData.password := 'secret';
    Wait(
      procedure
      begin
        FRequest.POSTAsync<TLoginData>(LData, nil, Completed(), Failed());
      end
    );
    Assert.AreEqual('user' + LIndex.ToString, (FRequest.Response as TJSONObject).ReadStringValue('name'));
  end;
  LData.username := 'sync';
  FRequest.POST<TLoginData>(LData);
  Assert.AreEqual('sync', (FRequest.Response as TJSONObject).ReadStringValue('name'));
end;

procedure TAsyncClientTestBase<C>.ArrayOfRecordsPOSTAndPUT;
var
  LData: TArray<TLoginData>;
  LResult: TArray<TLoginResult>;
begin
  FRequest.Resource := 'test/logins';
  FRequest.SpecificAccept := TMediaType.APPLICATION_JSON;
  FRequest.SpecificContentType := TMediaType.APPLICATION_JSON;
  SetLength(LData, 2);
  LData[0].username := 'first';
  LData[1].username := 'second';

  FRequest.POST<TLoginData>(LData);
  LResult := FRequest.ResponseAsArray<TLoginResult>;
  Assert.AreEqual(2, Integer(Length(LResult)));
  Assert.AreEqual('first', LResult[0].name);
  Assert.AreEqual('second', LResult[1].name);

  LData[1].username := 'put';
  FRequest.PUT<TLoginData>(LData);
  LResult := FRequest.ResponseAsArray<TLoginResult>;
  Assert.AreEqual(2, Integer(Length(LResult)));
  Assert.AreEqual('put', LResult[1].name);

  LData[0].username := 'async';
  Wait(
    procedure
    begin
      FRequest.POSTAsync<TLoginData>(LData, nil, Completed(), Failed());
    end
  );
  LResult := FRequest.ResponseAsArray<TLoginResult>;
  Assert.AreEqual(2, Integer(Length(LResult)));
  Assert.AreEqual('async', LResult[0].name);
end;

procedure TAsyncClientTestBase<C>.FluentSyncAndAsync;
var
  LData: TLoginData;
  LArray: TArray<TLoginData>;
  LJSON: TJSONObject;
  LBodySize: Int64;
  LAfter: Boolean;
begin
  FRequest.SpecificAccept := TMediaType.APPLICATION_JSON;
  FRequest.SpecificContentType := TMediaType.APPLICATION_JSON;

  FRequest.Resource := 'test/login';
  LData.username := 'sync';
  LData.password := 'secret';
  LAfter := False;
  LBodySize := 0;
  FRequest.Sync.POST<TLoginData>(LData)
    .AfterExecute(
      procedure (AResponse: TStream)
      begin
        LAfter := True;
      end
    )
    .BeforeExecute(
      procedure (AContent: TMemoryStream)
      begin
        LBodySize := AContent.Size;
      end
    )
    .Go;
  Assert.IsTrue(LAfter, 'AfterExecute');
  Assert.IsTrue(LBodySize > 0, 'BeforeExecute gets the body');
  Assert.AreEqual('sync', (FRequest.Response as TJSONObject).ReadStringValue('name'));

  LJSON := TJSONObject.Create;
  try
    LJSON.WriteStringValue('username', 'json');
    FRequest.Sync.POST(LJSON).Go;
  finally
    LJSON.Free;
  end;
  Assert.AreEqual('json', (FRequest.Response as TJSONObject).ReadStringValue('name'));

  LData.username := 'async';
  Wait(
    procedure
    begin
      FRequest.Async.POST<TLoginData>(LData).OnCompletion(Completed()).OnException(Failed()).Go;
    end
  );
  Assert.AreEqual('async', (FRequest.Response as TJSONObject).ReadStringValue('name'));

  FRequest.Resource := 'test/logins';
  SetLength(LArray, 2);
  LArray[0].username := 'first';
  LArray[1].username := 'second';
  FRequest.Sync.PUT<TLoginData>(LArray).Go;
  Assert.AreEqual('second', FRequest.ResponseAsArray<TLoginResult>[1].name);
  LArray[1].username := 'async array';
  Wait(
    procedure
    begin
      FRequest.Async.POST<TLoginData>(LArray).OnCompletion(Completed()).OnException(Failed()).Go;
    end
  );
  Assert.AreEqual('async array', FRequest.ResponseAsArray<TLoginResult>[1].name);

  FRequest.Resource := 'test/requestDump';
  Wait(
    procedure
    begin
      FRequest.Async.GET.OnCompletion(Completed()).OnException(Failed()).Go;
    end
  );
  Assert.IsTrue(FRequest.Response is TJSONObject, 'GET');
end;

procedure TAsyncClientTestBase<C>.GetJSONAsyncClassMethod;
var
  LMethod: string;
begin
  LMethod := '';
  Wait(
    procedure
    begin
      C.GetJSONAsync<TJSONObject>(Client.MARSEngineURL, FRequest.Application.AppName, 'test/requestDump', nil, nil
      , procedure (AResponse: TJSONObject)
        begin
          LMethod := AResponse.ReadStringValue('XProbe');
          FDone := True;
        end
      , Failed()
      );
    end
  );
  Assert.AreEqual('(absent)', LMethod);
end;

procedure TAsyncClientTestBase<C>.GetJSONAsyncFailure;
var
  LWatch: TStopwatch;
begin
  FDone := False;
  FError := '';
  C.GetJSONAsync<TJSONObject>(Client.MARSEngineURL, FRequest.Application.AppName, 'test/notThere', nil, nil
  , procedure (AResponse: TJSONObject)
    begin
      FDone := True;
    end
  , Failed()
  );
  LWatch := TStopwatch.StartNew;
  while not FDone and (LWatch.ElapsedMilliseconds < 10000) do
    CheckSynchronize(10);
  Assert.IsTrue(FDone, 'completed');
  Assert.IsTrue(FError <> '', 'OnException');
end;

procedure TAsyncClientTestBase<C>.NotSynchronized;
var
  LIndex: Integer;
begin
  FRequest.Resource := 'test/requestDump';
  for LIndex := 1 to 2 do
    Wait(
      procedure
      begin
        FRequest.GETAsync(nil, Completed(), Failed(), False);
      end
    );
  FRequest.GET;
  Assert.IsTrue(FRequest.Response is TJSONObject);
end;

procedure TAsyncClientTestBase<C>.ConcurrentNotSynchronized;
const
  CALLS = 16;
var
  LIndex: Integer;
  LCompleted: Integer;
  LWatch: TStopwatch;
begin
  FRequest.Resource := 'test/requestDump';
  FError := '';
  LCompleted := 0;
  for LIndex := 1 to CALLS do
    FRequest.GETAsync(nil
      , procedure (AResource: TMARSClientCustomResource)
        begin
          TInterlocked.Increment(LCompleted);
        end
      , procedure (AException: Exception)
        begin
          FError := AException.ClassName + ': ' + AException.Message;
          TInterlocked.Increment(LCompleted);
        end
      , False);
  LWatch := TStopwatch.StartNew;
  while (TInterlocked.CompareExchange(LCompleted, 0, 0) < CALLS) and (LWatch.ElapsedMilliseconds < 20000) do
    Sleep(10);
  Assert.AreEqual(CALLS, TInterlocked.CompareExchange(LCompleted, 0, 0), 'completed');
  Assert.AreEqual('', FError);
  Assert.IsTrue(FRequest.Response is TJSONObject);
end;

procedure TAsyncClientTestBase<C>.SynchronizedStatusBeforeHandler;
var
  LOnMainThread: Boolean;
  LSameStatus: Boolean;
begin
  FRequest.Resource := 'test/requestDump';
  LOnMainThread := False;
  LSameStatus := False;
  Wait(
    procedure
    begin
      FRequest.GETAsync(nil
        , procedure (AResource: TMARSClientCustomResource)
          begin
            LOnMainThread := TThread.CurrentThread.ThreadID = MainThreadID;
            LSameStatus := Assigned(FRequest.Response)
              and (FRequest.Response.ToJSON = (AResource as TMARSClientResourceJSON).Response.ToJSON);
            FDone := True;
          end
        , Failed());
    end
  );
  Assert.IsTrue(LOnMainThread, 'the handler on the main thread');
  Assert.IsTrue(LSameStatus, 'the status copied before the handler');
end;

procedure TAsyncClientTestBase<C>.SuccessHandlerErrorReachesCaller;
var
  LFailed: Boolean;
begin
  FRequest.Resource := 'test/requestDump';
  LFailed := False;
  Assert.WillRaise(
    procedure
    begin
      FRequest.GET(nil
        , procedure (AStream: TStream)
          begin
            raise EHandlerBug.Create('handler bug');
          end
        , procedure (AException: Exception)
          begin
            LFailed := True;
          end
      );
    end
    , EHandlerBug);
  Assert.IsFalse(LFailed, 'not reported as a failed request');
end;

procedure TAsyncClientTestBase<C>.HandleQueuedException(Sender: TObject);
begin
  if ExceptObject is EHandlerBug then
    FRaised := EHandlerBug(ExceptObject).Message;
end;

procedure TAsyncClientTestBase<C>.CompletionHandlerErrorOnMainThread;
var
  LFailed: Boolean;
  LWatch: TStopwatch;
  LPrevious: procedure (Sender: TObject) of object;
begin
  FRequest.Resource := 'test/requestDump';
  LFailed := False;
  FRaised := '';
  LPrevious := ApplicationHandleException;
  ApplicationHandleException := HandleQueuedException;
  try
    FRequest.GETAsync(nil
      , procedure (AResource: TMARSClientCustomResource)
        begin
          raise EHandlerBug.Create('handler bug');
        end
      , procedure (AException: Exception)
        begin
          LFailed := True;
        end);
    LWatch := TStopwatch.StartNew;
    while (FRaised = '') and (LWatch.ElapsedMilliseconds < 10000) do
      try
        CheckSynchronize(10);
      except
        // FPC raises the exceptions of the queued methods from CheckSynchronize
        on E: EHandlerBug do
          FRaised := E.Message;
      end;
  finally
    ApplicationHandleException := LPrevious;
  end;
  Assert.AreEqual('handler bug', FRaised, 'raised again on the main thread');
  Assert.IsFalse(LFailed, 'not reported as a failed request');
end;

procedure TAsyncClientTestBase<C>.FormPOSTAsyncTwice;
var
  LResource: TMARSClientResourceFormUrlEncoded;
  LParameters: TMARSParameters;
  LIndex: Integer;
begin
  LResource := TMARSClientResourceFormUrlEncoded.Create(nil);
  LParameters := TMARSParameters.Create('');
  try
    LResource.Application := FApplication;
    LResource.Resource := 'test/form';
    LResource.SpecificAccept := TMediaType.TEXT_PLAIN;
    for LIndex := 1 to 2 do
    begin
      LParameters.Values['name'] := 'n' + LIndex.ToString;
      Wait(
        procedure
        begin
          LResource.POSTAsync(LParameters, nil, Completed(), Failed());
        end
      );
      Assert.AreEqual('form: n' + LIndex.ToString, LResource.ResponseAsString);
      Assert.AreNotSame(LParameters, LResource.FormUrlEncoded, 'a copy of the values');
      Assert.AreEqual('n' + LIndex.ToString, LResource.FormUrlEncoded.ByNameAsText('name'));
    end;
    LParameters.Values['name'] := 'sync';
    LResource.POST(LParameters);
    Assert.AreEqual('form: sync', LResource.ResponseAsString);
  finally
    // the caller frees its parameters, the resource its own
    LParameters.Free;
    LResource.Free;
  end;
end;

procedure TAsyncClientTestBase<C>.FormPOSTAndPUT;
var
  LResource: TMARSClientResourceFormUrlEncoded;
begin
  LResource := TMARSClientResourceFormUrlEncoded.Create(nil);
  try
    LResource.Application := FApplication;
    LResource.Resource := 'test/form';
    LResource.SpecificAccept := TMediaType.TEXT_PLAIN;
    LResource.FormUrlEncoded.Values['name'] := 'Ann & Bob=1+1';
    LResource.FormUrlEncoded.Values['city'] := 'Citt' + #$E0 + ' ' + #$20AC;
    LResource.POST;
    Assert.AreEqual('form: Ann & Bob=1+1', LResource.ResponseAsString);
    LResource.PUT;
    Assert.AreEqual('put: Ann & Bob=1+1, Citt' + #$E0 + ' ' + #$20AC, LResource.ResponseAsString);
  finally
    LResource.Free;
  end;
end;

{ TIndyClientCloneTest }

function TIndyClientCloneTest.VerifyPeer(Certificate: TIdX509; AOk: Boolean; ADepth,
  AError: Integer): Boolean;
begin
  Inc(FVerifyCalls);
  Result := AOk;
end;

procedure TIndyClientCloneTest.SSLIOHandlerCloned;
var
  LSource, LCopy: TMARSIndyClient;
  LSSL, LCopySSL: TIdSSLIOHandlerSocketOpenSSL;
  LFirstCopy: Pointer;
begin
  LSource := TMARSIndyClient.Create(nil);
  LCopy := TMARSIndyClient.Create(nil);
  try
    LSSL := TIdSSLIOHandlerSocketOpenSSL.Create(LSource);
    LSSL.SSLOptions.SSLVersions := [sslvTLSv1_2];
    LSSL.SSLOptions.VerifyMode := [sslvrfPeer];
    LSSL.SSLOptions.RootCertFile := 'roots.pem';
    LSSL.OnVerifyPeer := VerifyPeer;
    LSource.HttpClient.IOHandler := LSSL;

    LCopy.CloneSetup(LSource);
    Assert.IsTrue(LCopy.HttpClient.IOHandler is TIdSSLIOHandlerSocketOpenSSL, 'class');
    Assert.AreNotSame(LSSL, LCopy.HttpClient.IOHandler, 'its own IOHandler');
    Assert.AreSame(LCopy.HttpClient, LCopy.HttpClient.IOHandler.Owner, 'owned by the copy');
    LCopySSL := TIdSSLIOHandlerSocketOpenSSL(LCopy.HttpClient.IOHandler);
    Assert.IsTrue(LCopySSL.SSLOptions.SSLVersions = [sslvTLSv1_2], 'SSLVersions');
    Assert.IsTrue(LCopySSL.SSLOptions.VerifyMode = [sslvrfPeer], 'VerifyMode');
    Assert.AreEqual('roots.pem', LCopySSL.SSLOptions.RootCertFile);
    Assert.IsTrue(Assigned(LCopySSL.OnVerifyPeer), 'OnVerifyPeer');
    LCopySSL.OnVerifyPeer(nil, True, 0, 0);
    Assert.AreEqual(1, FVerifyCalls, 'the same event handler');

    // cloned again: the previous copy replaced (and freed: compared as a pointer, AreNotSame would
    // call Equals on it)
    LFirstCopy := LCopySSL;
    LCopy.CloneSetup(LSource);
    Assert.IsTrue(LFirstCopy <> Pointer(LCopy.HttpClient.IOHandler), 'a new copy');
  finally
    LCopy.Free;
    LSource.Free;
  end;
end;

procedure TIndyClientCloneTest.ImplicitIOHandlerNotShared;
var
  LSource, LCopy: TMARSIndyClient;
begin
  LSource := TMARSIndyClient.Create(nil);
  LCopy := TMARSIndyClient.Create(nil);
  try
    // the IOHandler Indy creates by itself on the first request
    LSource.HttpClient.CreateIOHandler;
    Assert.IsTrue(LSource.HttpClient.ManagedIOHandler);
    LCopy.CloneSetup(LSource);
    Assert.IsNull(LCopy.HttpClient.IOHandler, 'the copy creates its own');
  finally
    LCopy.Free;
    LSource.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TAsyncIndyClientTest);
{$IFDEF FPC}
  TDUnitX.RegisterTestFixture(TAsyncFPHttpClientTest);
{$ENDIF}
{$IFNDEF FPC}
  TDUnitX.RegisterTestFixture(TAsyncNetClientTest);
  TDUnitX.RegisterTestFixture(TAsyncHttpClientTest);
{$ENDIF}
  TDUnitX.RegisterTestFixture(TIndyClientCloneTest);

end.
