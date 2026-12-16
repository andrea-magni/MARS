unit Tests.TaurusTLS;

// TLS on the native Indy server with TaurusTLS (OpenSSL 3), plugged in through SSLIOHandlerFactory: the server
// MARS has under Free Pascal, where Indy's own OpenSSL IOHandler needs OpenSSL 1.0.2. Built when TaurusTLS is
// there (the FPC build defines MARS_TAURUSTLS when prepare.py was given it).

{$I MARS.inc}

interface

uses
  {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}System.Classes, System.SysUtils
, DUnitX.TestFramework
, MARS.Core.Engine.Interfaces, MARS.http.Server.Indy.Native
;

{$I MARS.FPC.RTTI.inc}

type
  [TestFixture('TaurusTLS')]
  TMARSTaurusTLSTest = class
  private
    FEngine: IMARSEngine;
    FCertFile: string;
    FKeyFile: string;
    function Get(const AURL: string; const ATrustTheCertificate: Boolean): string;
    // the IOHandler of the server: TaurusTLS with the test certificate
    function TaurusTLSFactory: TMARSNativeSSLIOHandlerFactory;
  public
    [Setup] procedure Setup;
    [Teardown] procedure Teardown;

    // the native server on PortSSL with a TaurusTLS IOHandler: a request over TLS is secure, a plain one is not
    [Test] procedure NativeServerWithTaurusTLS;
    // the client refuses the certificate of the server when it does not trust it
    [Test] procedure UnknownCertificateRefused;
  end;

implementation

uses
  IdHTTP, IdServerIOHandler, IdSSL
, TaurusTLS, TaurusTLSLoader
, MARS.Core.Engine
, Tests.IndyIOHandler
;

const
  HTTP_PORT = 18191;
  SSL_PORT = 18192;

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

{ TMARSTaurusTLSTest }

procedure TMARSTaurusTLSTest.Setup;
begin
  FEngine := TMARSEngine.Create('TaurusTLSTestEngine');
  FEngine.Port := HTTP_PORT;
  FEngine.PortSSL := SSL_PORT;
  // the resource of Tests.IndyIOHandler: iohandler/secure answers IMARSRequest.IsSecure
  FEngine.AddApplication('DefaultApp', '/default', ['Tests.IndyIOHandler.TIOHandlerResource']);
  FCertFile := ExtractFilePath(ParamStr(0)) + 'mars-test-taurus.crt';
  FKeyFile := ExtractFilePath(ParamStr(0)) + 'mars-test-taurus.key';
  SaveText(TEST_CERT, FCertFile);
  SaveText(TEST_KEY, FKeyFile);
end;

procedure TMARSTaurusTLSTest.Teardown;
begin
  FEngine := nil;
  DeleteFile(FCertFile);
  DeleteFile(FKeyFile);
end;

function TMARSTaurusTLSTest.Get(const AURL: string; const ATrustTheCertificate: Boolean): string;
var
  LClient: TIdHTTP;
  LTLS: TTaurusTLSIOHandlerSocket;
begin
  LClient := TIdHTTP.Create(nil);
  try
    LTLS := TTaurusTLSIOHandlerSocket.Create(LClient);
    LTLS.SSLOptions.Mode := sslmClient;
    LTLS.SSLOptions.VerifyMode := [sslvrfPeer];
    LTLS.SSLOptions.UseSystemRootCACertificateStore := False;
    if ATrustTheCertificate then
      LTLS.ClientCert.RootKey := FCertFile;
    LClient.IOHandler := LTLS;
    Result := LClient.Get(AURL);
  finally
    LClient.Free;
  end;
end;

function TMARSTaurusTLSTest.TaurusTLSFactory: TMARSNativeSSLIOHandlerFactory;
var
  LCertFile, LKeyFile: string;
begin
  LCertFile := FCertFile;
  LKeyFile := FKeyFile;
  Result :=
    function (const AServer: TMARShttpServerIndyNative): TIdServerIOHandlerSSLBase
    var
      LTLS: TTaurusTLSServerIOHandler;
    begin
      LTLS := TTaurusTLSServerIOHandler.Create(AServer);
      LTLS.SSLOptions.Mode := sslmServer;
      LTLS.DefaultCert.PublicKey := LCertFile;
      LTLS.DefaultCert.PrivateKey := LKeyFile;
      Result := LTLS;
    end;
end;

procedure TMARSTaurusTLSTest.NativeServerWithTaurusTLS;
var
  LServer: TMARShttpServerIndyNative;
begin
  if not GetOpenSSLLoader.Load then
    Assert.Pass('TLS not tested: no OpenSSL 3 for TaurusTLS (libssl-3-x64.dll and libcrypto-3-x64.dll next to '
      + 'the program on Windows)');

  LServer := TMARShttpServerIndyNative.Create(FEngine);
  try
    LServer.SSLIOHandlerFactory := TaurusTLSFactory;
    LServer.Active := True;
    Assert.IsTrue(LServer.IOHandler is TTaurusTLSServerIOHandler);

    Assert.AreEqual('True', Get(Format('https://localhost:%d/rest/default/iohandler/secure', [SSL_PORT]), True), 'TLS');
    Assert.AreEqual('False', Get(Format('http://localhost:%d/rest/default/iohandler/secure', [HTTP_PORT]), True), 'plain HTTP');
    LServer.Active := False;
  finally
    LServer.Free;
  end;
end;

procedure TMARSTaurusTLSTest.UnknownCertificateRefused;
var
  LServer: TMARShttpServerIndyNative;
begin
  if not GetOpenSSLLoader.Load then
    Assert.Pass('TLS not tested: no OpenSSL 3 for TaurusTLS');

  LServer := TMARShttpServerIndyNative.Create(FEngine);
  try
    LServer.SSLIOHandlerFactory := TaurusTLSFactory;
    LServer.Active := True;
    Assert.WillRaiseAny(
      procedure
      begin
        Get(Format('https://localhost:%d/rest/default/iohandler/secure', [SSL_PORT]), False);
      end
    );
    LServer.Active := False;
  finally
    LServer.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSTaurusTLSTest);

end.
