unit Tests.IndyIOHandler;

{$I MARS.inc}

interface

uses
  System.Classes, System.SysUtils
, DUnitX.TestFramework
, MARS.Core.Engine.Interfaces
;

{$I MARS.FPC.RTTI.inc}

type
  // a pluggable SSL IOHandler for the Indy server (i.e. the one of an OpenSSL 3 library for Indy)
  [TestFixture('Indy SSL IOHandler')]
  TMARSIndyIOHandlerTest = class
  private
    FEngine: IMARSEngine;
    function Get(const APort: Integer): string;
  public
    [Setup] procedure Setup;
    [Teardown] procedure Teardown;

    [Test] procedure ServerFactory;
    [Test] procedure DefaultFactory;
    [Test] procedure UserAssignedIOHandlerSurvivesRestart;
    [Test] procedure FactoryReturningNilRaises;
    [Test] procedure WithoutFactoryIndyOpenSSL;
    // MaxRequestSize: a larger body is refused before it is read
    [Test] procedure RequestTooLarge;
    // a URL that cannot be decoded: 400 (a real server: the request mock parses the URL itself)
    [Test] procedure MalformedURLIs400;
    // the Host header cannot replace the path of the request
    [Test] procedure HostHeaderWithAPathIs400;
    [Test] procedure BeforeCommandGetAndUpTime;
  end;

implementation

uses
  System.TimeSpan, IdContext, IdCustomHTTPServer
, IdSSL, IdSSLOpenSSL, IdServerIOHandler, IdSocketHandle, IdThread, IdYarn, IdIOHandler
, IdIOHandlerStack, IdHTTP, IdTCPClient
, MARS.Core.Engine, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.Registry
, MARS.Core.Exceptions, MARS.Core.RequestAndResponse.Interfaces
{$IFDEF FPC}
, MARS.http.Server.Indy.Native
{$ELSE}
, MARS.http.Server.Indy
{$ENDIF}
;

const
  HTTP_PORT = 18188;
  SSL_PORT = 18189;

var
  GHandlersAlive: Integer = 0;

type
  // an "SSL" server IOHandler that accepts plain connections (no OpenSSL needed): enough to
  // check how the server creates, uses and frees a third-party TIdServerIOHandlerSSLBase
  TFakeSSLServerIOHandler = class(TIdServerIOHandlerSSLBase)
  protected
    procedure InitComponent; override;
  public
    destructor Destroy; override;
    function Accept(ASocket: TIdSocketHandle; AListenerThread: TIdThread;
      AYarn: TIdYarn): TIdIOHandler; override;
    function MakeClientIOHandler: TIdSSLIOHandlerSocketBase; override;
    function MakeFTPSvrPort: TIdSSLIOHandlerSocketBase; override;
    function MakeFTPSvrPasv: TIdSSLIOHandlerSocketBase; override;
  end;

  [Path('iohandler')]
  TIOHandlerResource = class
  protected
    [Context] FRequest: IMARSRequest;
  public
    [GET, Produces(TMediaType.TEXT_PLAIN)]
    function Get: string;
    [POST, Produces(TMediaType.TEXT_PLAIN)]
    function BodySize: string;
  end;

  // FPC: the native server (no WebBroker), with the same SSL and MaxRequestSize API
  TIndyServer = {$IFDEF FPC}TMARShttpServerIndyNative{$ELSE}TMARShttpServerIndy{$ENDIF};
  TMARShttpServerIndyAccess = class(TIndyServer);

{ TFakeSSLServerIOHandler }

procedure TFakeSSLServerIOHandler.InitComponent;
begin
  inherited;
  AtomicIncrement(GHandlersAlive);
end;

destructor TFakeSSLServerIOHandler.Destroy;
begin
  AtomicDecrement(GHandlersAlive);
  inherited;
end;

function TFakeSSLServerIOHandler.Accept(ASocket: TIdSocketHandle; AListenerThread: TIdThread;
  AYarn: TIdYarn): TIdIOHandler;
var
  LIOHandler: TIdIOHandlerStack;
begin
  Result := nil;
  LIOHandler := TIdIOHandlerStack.Create(nil);
  try
    LIOHandler.Open;
    while not AListenerThread.Stopped do
      if ASocket.Select(250) then
        if (not AListenerThread.Stopped) and LIOHandler.Binding.Accept(ASocket.Handle) then
        begin
          LIOHandler.AfterAccept;
          Result := LIOHandler;
          LIOHandler := nil;
          Break;
        end;
  finally
    FreeAndNil(LIOHandler);
  end;
end;

function TFakeSSLServerIOHandler.MakeClientIOHandler: TIdSSLIOHandlerSocketBase;
begin
  Result := nil;
end;

function TFakeSSLServerIOHandler.MakeFTPSvrPasv: TIdSSLIOHandlerSocketBase;
begin
  Result := nil;
end;

function TFakeSSLServerIOHandler.MakeFTPSvrPort: TIdSSLIOHandlerSocketBase;
begin
  Result := nil;
end;

{ TIOHandlerResource }

function TIOHandlerResource.Get: string;
begin
  Result := 'ok';
end;

function TIOHandlerResource.BodySize: string;
begin
  Result := Length(FRequest.RawContent).ToString;
end;

{ TMARSIndyIOHandlerTest }

procedure TMARSIndyIOHandlerTest.BeforeCommandGetAndUpTime;
var
  LServer: TIndyServer;
  LStatus: Integer;
  LClient: TIdHTTP;
begin
  FEngine.PortSSL := 0;
  LServer := TIndyServer.Create(FEngine);
  try
    Assert.IsTrue(LServer.UpTime = TTimeSpan.Zero, 'not started');
    // answers /blocked itself, leaves the rest to MARS
    LServer.BeforeCommandGet :=
      function (AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo): Boolean
      begin
        Result := ARequestInfo.Document <> '/blocked';
        if not Result then
        begin
          AResponseInfo.ResponseNo := 418;
          AResponseInfo.ContentText := 'blocked';
        end;
      end;
    LServer.Active := True;
    Assert.AreEqual('ok', Get(HTTP_PORT));

    LClient := TIdHTTP.Create(nil);
    try
      LClient.HTTPOptions := LClient.HTTPOptions + [hoNoProtocolErrorException, hoWantProtocolErrorContent];
      Assert.AreEqual('blocked', LClient.Get(Format('http://localhost:%d/blocked', [HTTP_PORT])));
      LStatus := LClient.ResponseCode;
    finally
      LClient.Free;
    end;
    Assert.AreEqual(418, LStatus);

    LServer.Active := False;
    Assert.IsTrue(LServer.StoppedAt > 0, 'StoppedAt');
    Assert.IsTrue(LServer.UpTime.TotalSeconds >= 0);
  finally
    LServer.Free;
  end;
end;

procedure TMARSIndyIOHandlerTest.HostHeaderWithAPathIs400;
var
  LServer: TIndyServer;

  // the status line of the response
  function Request(const APath, AHost: string): string;
  var
    LTCP: TIdTCPClient;
  begin
    LTCP := TIdTCPClient.Create(nil);
    try
      LTCP.Host := 'localhost';
      LTCP.Port := HTTP_PORT;
      LTCP.ConnectTimeout := 5000;
      LTCP.ReadTimeout := 5000;
      LTCP.Connect;
      try
        LTCP.IOHandler.Write('GET ' + APath + ' HTTP/1.1'#13#10'Host: ' + AHost + #13#10
          + 'Connection: close'#13#10#13#10);
        Result := LTCP.IOHandler.ReadLn;
      finally
        LTCP.Disconnect;
      end;
    finally
      LTCP.Free;
    end;
  end;

begin
  FEngine.PortSSL := 0;
  LServer := TIndyServer.Create(FEngine);
  try
    LServer.Active := True;
    Assert.Contains(Request('/rest/default/iohandler', 'localhost'), ' 200 ');
    Assert.Contains(Request('/rest/default/iohandler', '[::1]:' + HTTP_PORT.ToString), ' 200 ', 'an IPv6 host');
    // it was a 200: the resource named by the Host
    Assert.Contains(Request('/nothing', 'x/rest/default/iohandler#'), ' 400 ');
    Assert.Contains(Request('/nothing', 'x/rest/default/iohandler?'), ' 400 ');
    Assert.Contains(Request('/rest/default/iohandler', 'user@x'), ' 400 ');
  finally
    LServer.Free;
  end;
end;

procedure TMARSIndyIOHandlerTest.MalformedURLIs400;
var
  LServer: TIndyServer;
  LClient: TIdHTTP;
  LStatus: Integer;
  LContent: string;
begin
  FEngine.PortSSL := 0;
  LServer := TIndyServer.Create(FEngine);
  try
    LServer.Active := True;
    LStatus := 0;
    LClient := TIdHTTP.Create(nil);
    try
      try
        LClient.Get(Format('http://localhost:%d/rest/default/iohandler/%%zz', [HTTP_PORT]));
      except
        on E: EIdHTTPProtocolException do
        begin
          LStatus := E.ErrorCode;
          LContent := E.ErrorMessage;
        end;
      end;
    finally
      LClient.Free;
    end;
    Assert.AreEqual(400, LStatus);
    Assert.AreEqual('Bad request: malformed URL', LContent);
    Assert.AreEqual('ok', Get(HTTP_PORT), 'the server still answers');
  finally
    LServer.Free;
  end;
end;

procedure TMARSIndyIOHandlerTest.RequestTooLarge;
var
  LServer: TIndyServer;
  LClient: TIdHTTP;
  LBody: TStream;
  LStatus: Integer;

  function Post(const ASize: Integer): string;
  begin
    LBody := TBytesStream.Create(BytesOf(StringOfChar('x', ASize)));
    LClient := TIdHTTP.Create(nil);
    try
      LClient.ReadTimeout := 10000;
      Result := LClient.Post(Format('http://localhost:%d/rest/default/iohandler', [HTTP_PORT]), LBody);
    finally
      LClient.Free;
      LBody.Free;
    end;
  end;

  // a body in chunks, no Content-Length (TIdHTTP does not send one): the status line of the
  // response, '' when the server closes the connection without answering
  function PostChunked(const ASize: Integer): string;
  var
    LTCP: TIdTCPClient;
  begin
    Result := '';
    LTCP := TIdTCPClient.Create(nil);
    try
      LTCP.Host := 'localhost';
      LTCP.Port := HTTP_PORT;
      LTCP.ReadTimeout := 10000;
      LTCP.Connect;
      try
        LTCP.IOHandler.Write('POST /rest/default/iohandler HTTP/1.1'#13#10'Host: localhost'#13#10
          + 'Transfer-Encoding: chunked'#13#10'Connection: close'#13#10#13#10
          + IntToHex(ASize, 1) + #13#10 + StringOfChar('x', ASize) + #13#10'0'#13#10#13#10);
        Result := LTCP.IOHandler.ReadLn;
      except
        Result := ''; // closed
      end;
    finally
      LTCP.Free;
    end;
  end;

begin
  FEngine.PortSSL := 0;
  FEngine.Parameters['MaxRequestSize'] := 1000;
  LServer := TIndyServer.Create(FEngine);
  try
    LServer.Active := True;
    Assert.AreEqual('1000', Post(1000), 'a body of the maximum size');
    Assert.Contains(PostChunked(1000), ' 200 ', 'chunked, the maximum size');

    LStatus := 0;
    try
      Post(1001);
    except
      on E: EIdHTTPProtocolException do
        LStatus := E.ErrorCode;
    end;
    Assert.AreEqual(413, LStatus, 'Content-Length over the limit');

    // no Content-Length: the server stops reading at the limit and closes the connection
    Assert.IsFalse(PostChunked(1001).Contains(' 200 '), 'chunked, over the limit');

    Assert.AreEqual('ok', Get(HTTP_PORT), 'the server still answers');
    LServer.Active := False;

    // 0: no limit
    FEngine.Parameters['MaxRequestSize'] := 0;
    LServer.Active := True;
    Assert.AreEqual('5000', Post(5000));
    Assert.Contains(PostChunked(5000), ' 200 ');
    LServer.Active := False;
  finally
    LServer.Free;
  end;
end;

procedure TMARSIndyIOHandlerTest.Setup;
begin
  FEngine := TMARSEngine.Create('IOHandlerTestEngine');
  FEngine.Port := HTTP_PORT;
  FEngine.PortSSL := SSL_PORT;
  FEngine.AddApplication('DefaultApp', '/default', ['Tests.IndyIOHandler.TIOHandlerResource']);
  TIndyServer.DefaultSSLIOHandlerFactory := nil;
end;

procedure TMARSIndyIOHandlerTest.Teardown;
begin
  TIndyServer.DefaultSSLIOHandlerFactory := nil;
  FEngine := nil;
end;

function TMARSIndyIOHandlerTest.Get(const APort: Integer): string;
var
  LClient: TIdHTTP;
begin
  LClient := TIdHTTP.Create(nil);
  try
    Result := LClient.Get(Format('http://localhost:%d/rest/default/iohandler', [APort]));
  finally
    LClient.Free;
  end;
end;

procedure TMARSIndyIOHandlerTest.ServerFactory;
var
  LServer: TIndyServer;
  LFactoryServer: TIndyServer;
begin
  LFactoryServer := nil;
  LServer := TIndyServer.Create(FEngine);
  try
    LServer.SSLIOHandlerFactory :=
      function (const AServer: TIndyServer): TIdServerIOHandlerSSLBase
      begin
        LFactoryServer := AServer;
        Result := TFakeSSLServerIOHandler.Create(AServer);
      end;

    LServer.Active := True;
    Assert.AreSame(LServer, LFactoryServer, 'the factory gets the server');
    Assert.IsTrue(LServer.IOHandler is TFakeSSLServerIOHandler, 'the factory IOHandler is used');
    Assert.AreEqual('ok', Get(HTTP_PORT));
    Assert.AreEqual('ok', Get(SSL_PORT), 'the SSL port goes through the factory IOHandler');

    LServer.Active := False;
    Assert.AreEqual(0, GHandlersAlive, 'freed when the server stops');

    // a new one at the next start
    LServer.Active := True;
    Assert.IsTrue(LServer.IOHandler is TFakeSSLServerIOHandler);
    Assert.AreEqual('ok', Get(HTTP_PORT));
    LServer.Active := False;
  finally
    LServer.Free;
  end;
  Assert.AreEqual(0, GHandlersAlive);
end;

procedure TMARSIndyIOHandlerTest.DefaultFactory;
var
  LServer: TIndyServer;
begin
  TIndyServer.DefaultSSLIOHandlerFactory :=
    function (const AServer: TIndyServer): TIdServerIOHandlerSSLBase
    begin
      Result := TFakeSSLServerIOHandler.Create(AServer);
    end;

  LServer := TIndyServer.Create(FEngine);
  try
    LServer.Active := True;
    Assert.IsTrue(LServer.IOHandler is TFakeSSLServerIOHandler, 'DefaultSSLIOHandlerFactory');
    Assert.AreEqual('ok', Get(SSL_PORT));
    LServer.Active := False;
  finally
    LServer.Free;
  end;
  Assert.AreEqual(0, GHandlersAlive);
end;

procedure TMARSIndyIOHandlerTest.UserAssignedIOHandlerSurvivesRestart;
var
  LServer: TIndyServer;
  LHandler: TFakeSSLServerIOHandler;
begin
  LHandler := TFakeSSLServerIOHandler.Create(nil);
  try
    LServer := TIndyServer.Create(FEngine);
    try
      LServer.IOHandler := LHandler;
      LServer.Active := True;
      Assert.AreSame(LHandler, LServer.IOHandler);
      Assert.AreEqual('ok', Get(SSL_PORT));

      LServer.Active := False;
      Assert.AreEqual(1, GHandlersAlive, 'the IOHandler of the user is not freed');
      Assert.AreSame(LHandler, LServer.IOHandler, 'and stays assigned');

      LServer.Active := True;
      Assert.AreEqual('ok', Get(HTTP_PORT));
      LServer.Active := False;
    finally
      LServer.Free;
    end;
  finally
    LHandler.Free;
  end;
  Assert.AreEqual(0, GHandlersAlive);
end;

procedure TMARSIndyIOHandlerTest.FactoryReturningNilRaises;
var
  LServer: TIndyServer;
begin
  LServer := TIndyServer.Create(FEngine);
  try
    LServer.SSLIOHandlerFactory :=
      function (const AServer: TIndyServer): TIdServerIOHandlerSSLBase
      begin
        Result := nil;
      end;
    Assert.WillRaise(procedure begin LServer.Active := True; end, MARS.Core.Exceptions.EMARSException);
    Assert.IsFalse(LServer.Active);
  finally
    LServer.Free;
  end;
end;

procedure TMARSIndyIOHandlerTest.WithoutFactoryIndyOpenSSL;
var
  LServer: TIndyServer;
  LHandler: TIdServerIOHandlerSSLBase;
begin
  // no factory: Indy's OpenSSL IOHandler, as before (not started: OpenSSL 1.0.2 is not needed)
  LServer := TIndyServer.Create(FEngine);
  try
    LHandler := TMARShttpServerIndyAccess(LServer).CreateSSLIOHandler;
    try
      Assert.IsTrue(LHandler is TIdServerIOHandlerSSLOpenSSL);
    finally
      LHandler.Free;
    end;

    // the SSLIOHandler property refuses another IOHandler
    LServer.IOHandler := TFakeSSLServerIOHandler.Create(LServer);
    Assert.WillRaise(procedure begin LServer.SSLIOHandler.SSLOptions.CertFile := 'x'; end, MARS.Core.Exceptions.EMARSException);
  finally
    LServer.Free;
  end;
  Assert.AreEqual(0, GHandlersAlive);
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSIndyIOHandlerTest);
  MARSRegister(TIOHandlerResource);

end.
