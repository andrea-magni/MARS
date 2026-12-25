unit Tests.IndyIOHandler;

{$I MARS.inc}

interface

uses
  System.Classes, System.SysUtils
, DUnitX.TestFramework
, MARS.Core.Engine.Interfaces
;

{$I MARS.FPC.RTTI.inc}

const
  // test only (Tests.IndyIOHandler, Tests.Client.FPHttpTLS): a self-signed certificate for localhost (RSA 2048, valid until 2126) and its key
  TEST_CERT =
    '-----BEGIN CERTIFICATE-----' + sLineBreak +
    'MIIDCzCCAfOgAwIBAgIUTKrn8Kk6wFr5tP0F95MkK/I4upQwDQYJKoZIhvcNAQEL' + sLineBreak +
    'BQAwFDESMBAGA1UEAwwJbG9jYWxob3N0MCAXDTI2MTIxMTE0MTkyMloYDzIxMjYx' + sLineBreak +
    'MTE3MTQxOTIyWjAUMRIwEAYDVQQDDAlsb2NhbGhvc3QwggEiMA0GCSqGSIb3DQEB' + sLineBreak +
    'AQUAA4IBDwAwggEKAoIBAQDR52ukpyjihyOLyj4yBSmyX7+cDom935Lq+h2e6qht' + sLineBreak +
    '2w24kmF2X6yab3OxMxdtCYPjKAq4Jwq36f02nJvrOkkEf3uXTUXCJ4FLGsHZaGtk' + sLineBreak +
    'lp2vt36IvFjXVyQNvEkFV84nak4+iBHT/bsmVWFMDyaV+anJ7rwOrxmfyVG+EfiQ' + sLineBreak +
    'xzBxoT95eKMQ4cYgWjGN0/KAYZzaSSxoDkjJz4brcZtJ2mpQl0+p6zZ2Bc6oYrDx' + sLineBreak +
    'HfmXRPT7GxMxULtoBg/NKLSp/p023NYmAyRNgi7d49oINBDKLSOUlO40Lmg0Fvx2' + sLineBreak +
    '+CYU+VTTtQj5RTvyyblwkWE38jKKhvdSoVoeSQCjQrKjAgMBAAGjUzBRMB0GA1Ud' + sLineBreak +
    'DgQWBBSjhGGd9usMLz7hmOUXYula69cmNzAfBgNVHSMEGDAWgBSjhGGd9usMLz7h' + sLineBreak +
    'mOUXYula69cmNzAPBgNVHRMBAf8EBTADAQH/MA0GCSqGSIb3DQEBCwUAA4IBAQAj' + sLineBreak +
    '1LZURwq7RP1Of+Qk24mHUZ6VhbrwEkw4qsSKgEOc+yslF4k2DrHnymsLKohw7zIK' + sLineBreak +
    'IpEuKI6avDyBpMgQ/CdHs8ep8ZsDEhSpw4tslku3Pl9Q/gMIbMTLDJFBJqtMhuuX' + sLineBreak +
    'Cx9P74lziYRyAXJQwFbJdkAW4aREm+u+Ucdm/mcxxdi3z77K1i0v9h3MXQaIaJiy' + sLineBreak +
    'wsxd1RDGjO2bu0WshwwwZgC03xkhauemx4MjGrS7DMcqK5brUgqkGxJfquiIVAFv' + sLineBreak +
    '6MUQSokhc0QEr6+bxUXkF2s0EeOqPGrTYps3hRTLEBPTHdCLtmgxtP+oPftH7/Yt' + sLineBreak +
    'Am4c9C8iRUPFfwWYyiZQ' + sLineBreak +
    '-----END CERTIFICATE-----';
  TEST_KEY =
    '-----BEGIN RSA PRIVATE KEY-----' + sLineBreak +
    'MIIEpAIBAAKCAQEA0edrpKco4ocji8o+MgUpsl+/nA6Jvd+S6vodnuqobdsNuJJh' + sLineBreak +
    'dl+smm9zsTMXbQmD4ygKuCcKt+n9Npyb6zpJBH97l01FwieBSxrB2WhrZJadr7d+' + sLineBreak +
    'iLxY11ckDbxJBVfOJ2pOPogR0/27JlVhTA8mlfmpye68Dq8Zn8lRvhH4kMcwcaE/' + sLineBreak +
    'eXijEOHGIFoxjdPygGGc2kksaA5Iyc+G63GbSdpqUJdPqes2dgXOqGKw8R35l0T0' + sLineBreak +
    '+xsTMVC7aAYPzSi0qf6dNtzWJgMkTYIu3ePaCDQQyi0jlJTuNC5oNBb8dvgmFPlU' + sLineBreak +
    '07UI+UU78sm5cJFhN/Iyiob3UqFaHkkAo0KyowIDAQABAoIBADV+y9XKTmaxN1N0' + sLineBreak +
    'pzY7T52ovl4o7FzqQnjFZtAuEN/ykIQmNlWjW4t+dRdHpKRC5Qx7E4RMWvR1W3XU' + sLineBreak +
    'Iv6nu508WkS8ylcJl2+LMbVVYe1gX269jq+NhPzYthUUE+4bKyyrcKaKKjUDePNz' + sLineBreak +
    'lhj60YQufWG8CMybPqYU+lK9JMLMsvCKHJn3J4gb9g4Q4cA0iqFpjuvhvQ79dDVt' + sLineBreak +
    'cUmQtdnhnzVU2V2xdmJiTTm/AqdLcuZ6NEm2p6ofxDgeKKpQ8nHlI5Dk0izO++yx' + sLineBreak +
    'Xk+QdjmPmANuvMSDYDDxF3YMaVOoBvK4Lfblvc3APOBqsipFUDpmPEeAx6Xdy9Mx' + sLineBreak +
    'wYV12x0CgYEA7WV170WqbULXfTSPiApPs86NLQguRD5Z3h576HRpRa5TIlKQTgSu' + sLineBreak +
    'pCvVOOrEHiUEaN2lDQz0GxXMPjYm8ykhMZx2qIwxPr7sX0B2tbZ2t+eeyUO58xyc' + sLineBreak +
    'Cu8Pl49dSxQaPJWsKpgwrOHfjgF2ralADooe6diauAEeMOXnHtQHMkUCgYEA4lpr' + sLineBreak +
    'r0pJTzSUBsjQ+Nhey7gyANid3LHcxQ39/7MbYSmoFGjq1RDrXhiM4APMYT2AzDPs' + sLineBreak +
    '2fITqqfYaikPcvSUM9pOioyjf2f9pScUuxGqVmJuTypSqYpyX93J64Rs8dPl/OPO' + sLineBreak +
    'e+6gMMjx73DAmjyAPTPabmlFkDpHA8bC/6Ppk8cCgYEAuluWrCGdOy5oqVI0ho/J' + sLineBreak +
    'p5Yy/zHX2By2QYbesEmKRnglrODxhT1pt1jthkPNdviKMKQmKEuN6SFAd2ndQ696' + sLineBreak +
    '7k4sW/3Jvr70IYYial11bsL1xHtVIwLHgFHQhKK3kvOR8RNx1vIn699Ytkpx1rvx' + sLineBreak +
    'nDhTMjGmq2G9SJeBypKZn50CgYEAsK1HNFFVm18803bXtgSdKYIidYqe3W5vFdhw' + sLineBreak +
    'E6/nhRWQvi2ObrSAIrgi7Y/JbXUmHT3Cd/N96kyMnYBjMKU7MKYLfBV+YKn4z3oL' + sLineBreak +
    'smB9hmPaGiy8zNzlnXJuc0iwCKoO8C+YMh/2JV4TiYOGslza8+qPanL8+zCh0Y7J' + sLineBreak +
    'EeUNIm0CgYAM3Wheo2ifbmAH88FFepT3oE9jYzpjX6n9C1foPD73dOvQbDyGlmMs' + sLineBreak +
    'IY+4bhkGv+TU4i2rpAn7n+theH6PwAjJrdYJn3unWII3bluPipBZuPGaR9czEO4S' + sLineBreak +
    'LvxQChdtbPNuOFj+0/RDVazmWrdOMofuU831N8wyA47mmb1LpnuZZQ==' + sLineBreak +
    '-----END RSA PRIVATE KEY-----';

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
    // stopped and started again on another port: the old one is not listening any more
    [Test] procedure RestartOnAnotherPort;
    // TLS with Indy's OpenSSL IOHandler on the native server (needs OpenSSL 1.0.2: libeay32, ssleay32)
    [Test] procedure NativeServerWithOpenSSL;
  end;

implementation

uses
  System.TimeSpan, IdContext, IdCustomHTTPServer
, IdSSL, IdSSLOpenSSL, IdSSLOpenSSLHeaders, IdServerIOHandler, IdSocketHandle, IdThread, IdYarn, IdIOHandler
, IdIOHandlerStack, IdHTTP, IdTCPClient
, MARS.Core.Engine, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.Registry
, MARS.Core.Exceptions, MARS.Core.RequestAndResponse.Interfaces
, MARS.http.Server.Indy.Base, MARS.http.Server.Indy.Native
{$IFNDEF FPC}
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
    [GET, Path('secure'), Produces(TMediaType.TEXT_PLAIN)]
    function Secure: string;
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

function TIOHandlerResource.Secure: string;
begin
  Result := BoolToStr(FRequest.IsSecure, True);
end;

{ TMARSIndyIOHandlerTest }

procedure SaveText(const AText, AFileName: string);
var
  LLines: TStringList;
begin
  LLines := TStringList.Create;
  try
    LLines.Text := AText;
    LLines.SaveToFile(AFileName);
  finally
    LLines.Free;
  end;
end;

procedure TMARSIndyIOHandlerTest.NativeServerWithOpenSSL;
var
  LServer: TMARShttpServerIndyNative;
  LClient: TIdHTTP;
  LSSL: TIdSSLIOHandlerSocketOpenSSL;
  LCertFile, LKeyFile: string;
begin
  // Indy speaks OpenSSL 1.0.x only: another library it may find (i.e. in /usr/lib on macOS) crashes the test.
  // Not the unversioned libcrypto either: on macOS it is the system one, and macOS aborts a program that loads it
  {$IFDEF UNIX}IdOpenSSLSetCanLoadSymLinks(False);{$ENDIF} // FPC on Linux and macOS (Indy has it for UNIX only)
  if not LoadOpenSSLLibrary or not OpenSSLVersion.StartsWith('OpenSSL 1.0.') then
    Assert.Pass('TLS not tested: no OpenSSL 1.0.2 for Indy (libeay32 and ssleay32 next to the program), found: ' + OpenSSLVersion);

  LCertFile := ExtractFilePath(ParamStr(0)) + 'mars-test-localhost.crt';
  LKeyFile := ExtractFilePath(ParamStr(0)) + 'mars-test-localhost.key';
  SaveText(TEST_CERT, LCertFile);
  SaveText(TEST_KEY, LKeyFile);
  try
    FEngine.Parameters['Indy.SSL.CertFile'] := LCertFile;
    FEngine.Parameters['Indy.SSL.KeyFile'] := LKeyFile;
    FEngine.Parameters['Indy.SSL.RootCertFile'] := LCertFile;
    LServer := TMARShttpServerIndyNative.Create(FEngine);
    try
      LServer.Active := True;
      Assert.IsTrue(LServer.IOHandler is TIdServerIOHandlerSSLOpenSSL);

      LClient := TIdHTTP.Create(nil);
      try
        LSSL := TIdSSLIOHandlerSocketOpenSSL.Create(LClient);
        LSSL.SSLOptions.Method := sslvTLSv1_2;
        // 2026-12-25: Ertan
        // Require ECDHE so a static RSA handshake cannot hide a missing server curve.
        LSSL.SSLOptions.CipherList := 'ECDHE-RSA-AES256-GCM-SHA384';
        LClient.IOHandler := LSSL;
        Assert.AreEqual('True', LClient.Get(Format('https://localhost:%d/rest/default/iohandler/secure', [SSL_PORT])), 'TLS');
        Assert.AreEqual('False', LClient.Get(Format('http://localhost:%d/rest/default/iohandler/secure', [HTTP_PORT])), 'plain HTTP');
      finally
        LClient.Free;
      end;
      LServer.Active := False;
    finally
      LServer.Free;
    end;
  finally
    DeleteFile(LCertFile);
    DeleteFile(LKeyFile);
  end;
end;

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

procedure TMARSIndyIOHandlerTest.RestartOnAnotherPort;

  procedure Check(const AServer: TMARSCustomHttpServerIndy);
  begin
    try
      AServer.Active := True;
      Assert.AreEqual('ok', Get(HTTP_PORT), AServer.ClassName);
      AServer.Active := False;
      FEngine.Port := SSL_PORT; // a free port (PortSSL is 0)
      AServer.Active := True;
      Assert.AreEqual('ok', Get(SSL_PORT), AServer.ClassName + ', the new port');
      Assert.WillRaiseDescendant(procedure begin Get(HTTP_PORT); end, Exception, AServer.ClassName + ', the old port');
    finally
      AServer.Free;
      FEngine.Port := HTTP_PORT;
    end;
  end;

begin
  FEngine.PortSSL := 0;
  Check(TIndyServer.Create(FEngine));
{$IFNDEF FPC}
  Check(TMARShttpServerIndyNative.Create(FEngine));
{$ENDIF}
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
