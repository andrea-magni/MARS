unit Tests.Client.FPHttpTLS;

// HTTPS with TMARSFPHttpClient (Free Pascal only): an HTTPS server of fcl-web (TFPHttpServer on the OpenSSL 1.1
// or 3 of the system, the one the client uses) with the self-signed certificate of Tests.IndyIOHandler.

{$I MARS.inc}

{$IFNDEF FPC}
  {$MESSAGE ERROR 'Tests.Client.FPHttpTLS is for Free Pascal'}
{$ENDIF}

interface

uses
  MARS.FPC.Compat, System.Classes, System.SysUtils
, DUnitX.TestFramework
, FpWeb.Http.Defs, FpWeb.Http.Server, System.Net.Opensslsockets
;

{$I MARS.FPC.RTTI.inc}

type
  [TestFixture('Client FPHttp TLS')]
  TMARSFPHttpTLSTest = class
  private
    FServer: TFPHttpServer;
    FThread: TThread;
    FCertFile: string;
    FKeyFile: string;
    procedure SkipWithoutOpenSSL;
    procedure HandleRequest(Sender: TObject; var ARequest: TFPHTTPConnectionRequest;
      var AResponse: TFPHTTPConnectionResponse);
    function Get(const ATrustTheCertificate: Boolean): string;
  public
    [SetupFixture] procedure SetupFixture;
    [TearDownFixture] procedure TearDownFixture;

    // the certificate of the server trusted (CertCAFileName of HttpClient): the response
    [Test] procedure TrustedCertificate;
    // as THTTPClient, an unknown certificate is refused
    [Test] procedure UnknownCertificateRefused;
  end;

implementation

uses
  IdTCPClient, Api.Openssl
, MARS.Client.Client.FPHttp
, Tests.IndyIOHandler
;

const
  TLS_PORT = 18190;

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

{ TMARSFPHttpTLSTest }

procedure TMARSFPHttpTLSTest.HandleRequest(Sender: TObject; var ARequest: TFPHTTPConnectionRequest;
  var AResponse: TFPHTTPConnectionResponse);
begin
  AResponse.Code := 200;
  AResponse.ContentType := 'text/plain';
  AResponse.Content := 'over TLS: ' + ARequest.URI;
end;

procedure TMARSFPHttpTLSTest.SetupFixture;
var
  LProbe: TIdTCPClient;
  LAttempt: Integer;
begin
  FCertFile := ExtractFilePath(ParamStr(0)) + 'mars-test-fphttp.crt';
  FKeyFile := ExtractFilePath(ParamStr(0)) + 'mars-test-fphttp.key';
  SaveText(TEST_CERT, FCertFile);
  SaveText(TEST_KEY, FKeyFile);

  if not InitSSLInterface then
    Exit;
  FServer := TFPHttpServer.Create(nil);
  FServer.Port := TLS_PORT;
  FServer.UseSSL := True;
  FServer.CertificateData.Certificate.FileName := FCertFile;
  FServer.CertificateData.PrivateKey.FileName := FKeyFile;
  FServer.OnRequest := HandleRequest;
  // Active blocks while the server runs: in a thread of its own
  FThread := TThread.CreateAnonymousThread(
    procedure
    begin
      FServer.Active := True;
    end
  );
  FThread.FreeOnTerminate := False;
  FThread.Start;

  // listening: a plain TCP connection is accepted
  LProbe := TIdTCPClient.Create(nil);
  try
    LProbe.Host := '127.0.0.1';
    LProbe.Port := TLS_PORT;
    for LAttempt := 1 to 50 do
    try
      LProbe.Connect;
      LProbe.Disconnect;
      Break;
    except
      Sleep(100);
    end;
  finally
    LProbe.Free;
  end;
end;

procedure TMARSFPHttpTLSTest.TearDownFixture;
begin
  if Assigned(FServer) then
  begin
    FServer.Active := False;
    FThread.WaitFor;
    FreeAndNil(FThread);
    FreeAndNil(FServer);
  end;
  DeleteFile(FCertFile);
  DeleteFile(FKeyFile);
end;

procedure TMARSFPHttpTLSTest.SkipWithoutOpenSSL;
begin
  if not Assigned(FServer) then
    Assert.Pass('TLS not tested: no OpenSSL 1.1 or 3 (libssl-3-x64.dll and libcrypto-3-x64.dll next to the '
      + 'program on Windows)');
end;

function TMARSFPHttpTLSTest.Get(const ATrustTheCertificate: Boolean): string;
var
  LClient: TMARSFPHttpClient;
  LResponse: TStringStream;
begin
  LClient := TMARSFPHttpClient.Create(nil);
  try
    if ATrustTheCertificate then
      LClient.HttpClient.CertCAFileName := FCertFile;
    LResponse := TStringStream.Create('', TEncoding.UTF8);
    try
      LClient.Get(Format('https://localhost:%d/tls', [TLS_PORT]), LResponse, '', 'text/plain', '');
      Result := LResponse.DataString;
    finally
      LResponse.Free;
    end;
  finally
    LClient.Free;
  end;
end;

procedure TMARSFPHttpTLSTest.TrustedCertificate;
begin
  SkipWithoutOpenSSL;
  // TFPHttpServer ends the text of a response with a line break
  Assert.AreEqual('over TLS: /tls', Get(True).TrimRight);
end;

procedure TMARSFPHttpTLSTest.UnknownCertificateRefused;
begin
  SkipWithoutOpenSSL;
  Assert.WillRaiseAny(
    procedure
    begin
      Get(False);
    end
  );
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSFPHttpTLSTest);

end.
