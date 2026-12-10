unit Tests.DCS;

interface

uses
  Classes, SysUtils, StrUtils
, DUnitX.TestFramework
, MARS.Core.Engine.Interfaces
, MARS.http.Server.DCS
;

type
  // TMARShttpServerDCS: routing, query string, IsSecure, cookies, HTTPS
  [TestFixture('DCS server')]
  TMARSDCSServerTest = class
  private
    FEngine: IMARSEngine;
    function NewServer: TMARShttpServerDCS;
    function Get(const AURL: string; out ASetCookie: string): string;
  public
    [SetupFixture] procedure SetupFixture;
    [TearDownFixture] procedure TearDownFixture;

    [Test] procedure HttpRequest;
    [Test] procedure HttpsRequest;
    [Test] procedure MissingCertificateFailsToStart;
    [Test] procedure NoPortFailsToStart;
    // the request-target in absolute-form (#30)
    [Test] procedure AbsoluteFormRequest;
    // MaxRequestSize: a larger body is refused
    [Test] procedure RequestTooLarge;
    // the in-memory logger: on DCS too (it was a 500), and no more than MemoryLogging.MaxRecords
    [Test] procedure MemoryLogger;
  end;

implementation

uses
  IdHTTP, IdSSLOpenSSL, System.Rtti, Data.DB
, MARS.Core.Activation, MARS.Core.Activation.Interfaces, MARS.Utils.ReqRespLogger.Memory
, MARS.Core.Engine, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.Registry, MARS.Core.URL
, MARS.Core.RequestAndResponse.Interfaces
, Net.CrossSslDemoCert{$IFDEF MACOS}, Net.OpenSSL, IOUtils{$ENDIF}
, System.Net.HttpClient, System.Net.URLClient
, Tests.RequestTarget
;

const
  HTTP_PORT = 18181;
  HTTPS_PORT = 18443;

type
  [Path('dcscheck')]
  TDCSCheckResource = class
  protected
    [Context] FRequest: IMARSRequest;
    [Context] FResponse: IMARSResponse;
    [Context] FURL: TMARSURL;
  public
    [GET, Produces(TMediaType.TEXT_PLAIN)]
    function Check: string;
  end;

function TDCSCheckResource.Check: string;
begin
  FResponse.SetCookie('probe', 'value', '', '/', Now + 1, False);
  Result := 'IsSecure=' + BoolToStr(FRequest.IsSecure, True) + ' URL=' + FURL.URL;
end;

procedure AcceptCertificate(const Sender: TObject; const ARequest: TURLRequest;
  const Certificate: TCertificate; var Accepted: Boolean);
begin
  Accepted := True; // the demo certificate of DCS is self-signed
end;

// macOS kills a process loading its own libcrypto without a version, as DCS does by default:
// use an OpenSSL 3 of Homebrew, if any (the other platforms load OpenSSL as they are)
function OpenSSLAvailable: Boolean;
{$IFDEF MACOS}
var
  LFolder: string;
begin
  for LFolder in ['/opt/homebrew/opt/openssl@3/lib', '/usr/local/opt/openssl@3/lib'] do
    if TFile.Exists(TPath.Combine(LFolder, 'libssl.3.dylib')) then
    begin
      TSSLTools.LibPath := LFolder;
      TSSLTools.LibSSL := 'libssl.3.dylib';
      TSSLTools.LibCRYPTO := 'libcrypto.3.dylib';
      Exit(True);
    end;
  Result := False;
end;
{$ELSE}
begin
  Result := True;
end;
{$ENDIF}

{ TMARSDCSServerTest }

procedure TMARSDCSServerTest.SetupFixture;
begin
  FEngine := TMARSEngine.Create('DCSTestEngine');
  FEngine.AddApplication('DefaultApp', '/default', ['Tests.DCS.TDCSCheckResource']);
end;

procedure TMARSDCSServerTest.TearDownFixture;
begin
  FEngine := nil;
end;

function TMARSDCSServerTest.NewServer: TMARShttpServerDCS;
begin
  Result := TMARShttpServerDCS.Create(FEngine);
  Result.DefaultPort := HTTP_PORT;
  Result.SSLPort := 0;
end;

function TMARSDCSServerTest.Get(const AURL: string; out ASetCookie: string): string;
var
  LClient: TIdHTTP;
begin
  // Indy keeps Set-Cookie in the raw headers
  LClient := TIdHTTP.Create(nil);
  try
    Result := LClient.Get(AURL);
    ASetCookie := LClient.Response.RawHeaders.Values['Set-Cookie'];
  finally
    LClient.Free;
  end;
end;

procedure TMARSDCSServerTest.HttpRequest;
var
  LServer: TMARShttpServerDCS;
  LBody, LSetCookie: string;
begin
  LServer := NewServer;
  try
    LServer.Active := True;
    // routes: the DCS router needs '/rest/*', not '/rest*'
    LBody := Get(Format('http://localhost:%d/rest/default/dcscheck?a=1&b=x%%20y', [HTTP_PORT]), LSetCookie);
    Assert.Contains(LBody, 'IsSecure=False');
    Assert.Contains(LBody, Format('URL=http://localhost:%d/rest/default/dcscheck?a=1&b=x%%20y', [HTTP_PORT]));
    Assert.Contains(LSetCookie, 'probe=value');
    Assert.Contains(LSetCookie, 'HttpOnly');

    // no query string
    LBody := Get(Format('http://localhost:%d/rest/default/dcscheck', [HTTP_PORT]), LSetCookie);
    Assert.IsTrue(LBody.EndsWith('/rest/default/dcscheck'), LBody);

    // stop and start again
    LServer.Active := False;
    LServer.Active := True;
    LBody := Get(Format('http://localhost:%d/rest/default/dcscheck', [HTTP_PORT]), LSetCookie);
    Assert.Contains(LBody, 'IsSecure=False');
  finally
    LServer.Free;
  end;
end;

procedure TMARSDCSServerTest.MemoryLogger;
var
  LServer: TMARShttpServerDCS;
  LSetCookie: string;
  LCount: Integer;
  LLastPath: string;
  LLastStatus: Integer;
begin
  FEngine.Parameters.Values['MemoryLogging.Enabled'] := True;
  FEngine.Parameters.Values['MemoryLogging.MaxRecords'] := 3;
  // the hooks of the logger may have been cleared by another fixture: the same calls, here
  TMARSActivation.RegisterBeforeInvoke(
    procedure (const AR: IMARSActivation; out AIsAllowed: Boolean)
    begin
      AIsAllowed := True;
      if AR.Engine = FEngine then
        TMARSReqRespLoggerMemory.Instance.LogIncoming(AR);
    end);
  TMARSActivation.RegisterAfterInvoke(
    procedure (const AR: IMARSActivation)
    begin
      if AR.Engine = FEngine then
        TMARSReqRespLoggerMemory.Instance.LogOutgoing(AR);
    end);
  LServer := NewServer;
  try
    TMARSReqRespLoggerMemory.Instance.Clear;
    LServer.Active := True;
    for var LIndex := 1 to 4 do
      Assert.Contains(Get(Format('http://localhost:%d/rest/default/dcscheck', [HTTP_PORT]), LSetCookie), 'IsSecure=');

    TMARSReqRespLoggerMemory.Instance.ReadMemory(
      procedure (AMemory: TDataSet)
      begin
        LCount := AMemory.RecordCount;
        AMemory.Last;
        LLastPath := AMemory.FieldByName('Path').AsString;
        LLastStatus := AMemory.FieldByName('StatusCode').AsInteger;
      end);
    Assert.IsTrue((LCount > 0) and (LCount <= 3), 'records kept: ' + LCount.ToString);
    Assert.AreEqual('/rest/default/dcscheck', LLastPath);
    Assert.AreEqual(200, LLastStatus);
  finally
    LServer.Free;
    TMARSActivation.ClearBeforeInvokes;
    TMARSActivation.ClearAfterInvokes;
    TMARSReqRespLoggerMemory.Instance.Clear;
    FEngine.Parameters.Values['MemoryLogging.Enabled'] := False;
  end;
end;

procedure TMARSDCSServerTest.RequestTooLarge;
var
  LServer: TMARShttpServerDCS;
  LClient: TIdHTTP;
  LBody: TStream;
  LStatus: Integer;
begin
  FEngine.Parameters['MaxRequestSize'] := 1000;
  LServer := NewServer;
  try
    LServer.Active := True;
    LBody := TBytesStream.Create(BytesOf(StringOfChar('x', 5000)));
    LClient := TIdHTTP.Create(nil);
    try
      LStatus := 0;
      try
        LClient.Post(Format('http://localhost:%d/rest/default/dcscheck', [HTTP_PORT]), LBody);
      except
        on E: EIdHTTPProtocolException do
          LStatus := E.ErrorCode;
      end;
      // the parser of DCS refuses it as a bad request (400 "Post data too large")
      Assert.AreEqual(400, LStatus);
    finally
      LClient.Free;
      LBody.Free;
    end;
  finally
    LServer.Free;
    FEngine.Parameters.Values['MaxRequestSize'] := TValue.Empty;
  end;
end;

procedure TMARSDCSServerTest.AbsoluteFormRequest;
var
  LServer: TMARShttpServerDCS;
  LResponse: string;
begin
  LServer := NewServer;
  try
    LServer.Active := True;
    LResponse := RawRequest(HTTP_PORT, Format('GET http://localhost:%d/rest/default/dcscheck?a=1 HTTP/1.1', [HTTP_PORT]));
    Assert.Contains(LResponse, 'HTTP/1.1 200', LResponse);
    Assert.Contains(LResponse, Format('URL=http://localhost:%d/rest/default/dcscheck?a=1', [HTTP_PORT]));
    // a path outside the engine: 404, now from the engine
    Assert.Contains(RawRequest(HTTP_PORT, 'GET /other HTTP/1.1'), 'HTTP/1.1 404');
    Assert.Contains(RawRequest(HTTP_PORT, Format('GET http://localhost:%d/other HTTP/1.1', [HTTP_PORT])), 'HTTP/1.1 404');
  finally
    LServer.Free;
  end;
end;

procedure TMARSDCSServerTest.HttpsRequest;
var
  LServer: TMARShttpServerDCS;
  LClient: THTTPClient;
  LBody: string;
begin
  if not OpenSSLAvailable then
  begin
    Assert.Pass('HTTPS not tested, no OpenSSL 3 of Homebrew (brew install openssl@3)');
    Exit;
  end;
  LServer := NewServer;
  try
    LServer.DefaultPort := 0;
    LServer.SSLPort := HTTPS_PORT;
    LServer.Certificate := SSL_SERVER_CERT;
    LServer.PrivateKey := SSL_SERVER_PKEY;
    try
      LServer.Active := True;
    except
      on E: EMARSDCSServerException do
        if ContainsText(E.Message, 'OpenSSL') then
        begin
          Assert.Pass('HTTPS not tested, OpenSSL not available: ' + E.Message);
          Exit;
        end
        else
          raise;
    end;

    LClient := THTTPClient.Create;
    try
      LClient.ValidateServerCertificateCallback := AcceptCertificate;
      LBody := LClient.Get(Format('https://localhost:%d/rest/default/dcscheck', [HTTPS_PORT])).ContentAsString;
    finally
      LClient.Free;
    end;
    Assert.Contains(LBody, 'IsSecure=True');
    Assert.Contains(LBody, Format('URL=https://localhost:%d/rest/default/dcscheck', [HTTPS_PORT]));
  finally
    LServer.Free;
  end;
end;

procedure TMARSDCSServerTest.MissingCertificateFailsToStart;
var
  LServer: TMARShttpServerDCS;
begin
  if not OpenSSLAvailable then
  begin
    Assert.Pass('HTTPS not tested, no OpenSSL 3 of Homebrew (brew install openssl@3)');
    Exit;
  end;
  LServer := NewServer;
  try
    LServer.SSLPort := HTTPS_PORT;
    LServer.CertificateFile := 'no-such-certificate.crt';
    Assert.WillRaise(
      procedure
      begin
        LServer.Active := True;
      end
    , EMARSDCSServerException);
    Assert.IsFalse(LServer.Active);
    Assert.IsNull(LServer.HttpServer, 'the HTTP server is stopped too');
  finally
    LServer.Free;
  end;
end;

procedure TMARSDCSServerTest.NoPortFailsToStart;
var
  LServer: TMARShttpServerDCS;
begin
  LServer := NewServer;
  try
    LServer.DefaultPort := 0;
    Assert.WillRaise(
      procedure
      begin
        LServer.Active := True;
      end
    , EMARSDCSServerException);
  finally
    LServer.Free;
  end;
end;

initialization
  MARSRegister(TDCSCheckResource);
  TDUnitX.RegisterTestFixture(TMARSDCSServerTest);

end.
