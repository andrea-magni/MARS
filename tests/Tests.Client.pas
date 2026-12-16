unit Tests.Client;

{$I MARS.inc}

interface


uses
  {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}System.Classes, System.SysUtils, System.StrUtils
, DUnitX.TestFramework

, MARS.Core.URL, MARS.Core.Utils, MARS.Core.JSON

, MARS.Core.Engine.Interfaces, MARS.Core.Application.Interfaces
, MARS.Core.Activation.Interfaces
, MARS.Core.RequestAndResponse.Interfaces

, Tests.Client.TestServer

, MARS.Client.Client, MARS.Client.Client.Indy{$IFDEF FPC}, MARS.Client.Client.FPHttp{$ELSE}, MARS.Client.Client.Net, MARS.Client.Client.Http{$ENDIF}, MARS.Client.Utils // FPC: no System.Net
, MARS.Client.Application
, MARS.Client.CustomResource, MARS.Client.Resource.JSON, MARS.Client.Resource, MARS.Client.Resource.FormData
, MARS.Core.MediaType
;

{$I MARS.FPC.RTTI.inc}

type
  [TestFixture('Client')]
  TMARSClientTest<C: TMARSCustomClient> = class
  private
    FClient: C;
  protected
    function GetClient: C;
    property Client: C read GetClient;
  public
    destructor Destroy; override;
  end;

  TMARSClientServerTest<C: TMARSCustomClient> = class(TMARSClientTest<C>)
  private
  protected
    function GetServer: TMARSTestServer;
    function GetEngine: IMARSEngine; virtual;

    property Server: TMARSTestServer read GetServer;
    property Engine: IMARSEngine read GetEngine;
  end;

  TMARSResourceClientTest<C: TMARSCustomClient; R:TMARSClientCustomResource> = class(TMARSClientServerTest<C>)
  protected
    FApplication: TMARSClientApplication;
    FRequest: R;
  public
    [SetupFixture]
    procedure SetupFixture;

    procedure AfterConstruction; override;
    procedure BeforeDestruction; override;
  end;

  // same tests against every client implementation
  TSimpleClientTestBase<C: TMARSCustomClient> = class(TMARSResourceClientTest<C, TMARSClientResource>)
  public
    [Test]
    procedure TestHelloWorld;
    [Test]
    procedure TestQuery;
    [Test]
    procedure EmptyCustomHeaderRemovesIt;
    // multipart/form-data: the bytes of a file parameter, or the file on disk when it has none
    [Test]
    procedure UploadFileParams;
  end;

  [TestFixture('Client')]
  TSimpleClientTest = class(TSimpleClientTestBase<TMARSIndyClient>)
  end;

{$IFDEF FPC}
  [TestFixture('Client FPHttp')]
  TSimpleFPHttpClientTest = class(TSimpleClientTestBase<TMARSFPHttpClient>)
  end;
{$ENDIF}
{$IFNDEF FPC}
  [TestFixture('Client Net')]
  TSimpleNetClientTest = class(TSimpleClientTestBase<TMARSNetClient>)
  end;

  [TestFixture('Client Http')]
  TSimpleHttpClientTest = class(TSimpleClientTestBase<TMARSHttpClient>)
  end;
{$ENDIF}

  [TestFixture('Client JSON')]
  TMARSJSONTest = class(TMARSResourceClientTest<TMARSIndyClient, TMARSClientResourceJSON>)
  public
    [Test]
    procedure CustomHeaders;
  end;

  [TestFixture('Client Token')]
  TMARSClientTokenTest = class
  public
    // IsExpired compares the exp claim with the UTC clock; Expiration stays a local time
    [Test]
    procedure IsExpiredInUTC;
  end;

// the X-Probe header in the JSON of test/requestDump
function ProbeHeader(const AResponse: string): string;

implementation

uses
  System.JSON, System.DateUtils, System.IOUtils, MARS.Client.Token;

procedure TMARSClientTokenTest.IsExpiredInUTC;
var
  LToken: TMARSClientToken;
  LNow: Int64;

  procedure Load(const AExpiration: Int64);
  begin
    LToken.SetData(TJSONObject.ParseJSONValue(Format(
      '{"Token": "x", "IsVerified": true, "Claims": {"iat": %d, "exp": %d, "UserName": "a", "Roles": "r"}}'
      , [LNow, AExpiration])) as TJSONObject);
  end;

begin
  LNow := DateTimeToUnix(MARSNowUTC, True);
  LToken := TMARSClientToken.Create(nil);
  try
    Assert.IsTrue(LToken.IsExpired, 'no token');
    Load(LNow + 60);
    Assert.IsFalse(LToken.IsExpired, 'a minute to go');
    Assert.IsTrue(Abs(SecondsBetween(LToken.Expiration, Now)) <= 70, 'Expiration is a local time');
    Load(LNow - 60);
    Assert.IsTrue(LToken.IsExpired, 'a minute ago');
    LToken.Clear;
    Assert.IsTrue(LToken.IsExpired, 'cleared');
  finally
    LToken.Free;
  end;
end;

function ProbeHeader(const AResponse: string): string;
var
  LJSON: TJSONValue;
begin
  LJSON := TJSONValue.ParseJSONValue(AResponse);
  try
    Result := (LJSON as TJSONObject).ReadStringValue('XProbe');
  finally
    LJSON.Free;
  end;
end;


destructor TMARSClientTest<C>.Destroy;
begin
  FreeAndNil(FClient);
  inherited;
end;

{ TMARSClientTest }

function TMARSClientTest<C>.GetClient: C;
begin
  if not Assigned(FClient) then
    FClient := C.Create(nil);
  Result := FClient;
end;

{ TMARSClientServerTest<C> }

function TMARSClientServerTest<C>.GetEngine: IMARSEngine;
begin
  Result := Server.Engine;
end;

function TMARSClientServerTest<C>.GetServer: TMARSTestServer;
begin
  Result := SharedTestServer;
end;

{ TMARSResourceClientTest<R> }

procedure TMARSResourceClientTest<C,R>.AfterConstruction;
begin
  inherited;
  FApplication := TMARSClientApplication.Create(nil);
  try
    FApplication.Client := Client;
    FApplication.AppName := 'default';

    FRequest := R.Create(nil);
    try
      FRequest.Application := FApplication;
    except
      FreeAndNil(FRequest);
    end;
  except
    FreeAndNil(FApplication);
  end;
end;

procedure TMARSResourceClientTest<C,R>.BeforeDestruction;
begin
  FreeAndNil(FRequest);
  FreeAndNil(FApplication);
  inherited;
end;

procedure TMARSResourceClientTest<C, R>.SetupFixture;
begin
  Engine; // causes Engine and Server initialization
end;

procedure TMARSJSONTest.CustomHeaders;
var
  LResponse: TJSONObject;
  LAccept: string;
begin
  FRequest.Resource := 'test/requestDump';
  FRequest.CustomHeaders.Clear;
  FRequest.CustomHeaders.AddPair('Authorization', 'Bearer 1234567');
  FRequest.CustomHeaders.AddPair('Accept', 'application/json');

  FRequest.GET();

  LResponse := FRequest.Response as TJSONObject;
  LAccept := LResponse.ReadStringValue('Accept');

  Assert.AreEqual('application/json', LAccept);
end;

procedure TSimpleClientTestBase<C>.EmptyCustomHeaderRemovesIt;
var
  LHeaders: TStringList;
begin
  FRequest.Resource := 'test/requestDump';
  FRequest.SpecificAccept := TMediaType.APPLICATION_JSON;
  LHeaders := TStringList.Create;
  try
    LHeaders.Add('X-Probe=1');
    Client.ApplyCustomHeaders(LHeaders);
    Assert.AreEqual('1', ProbeHeader(FRequest.GETAsString), 'sent');

    // an empty value: the header is not sent any more (not sent empty)
    LHeaders[0] := 'X-Probe=';
    Client.ApplyCustomHeaders(LHeaders);
    Assert.AreEqual('(absent)', ProbeHeader(FRequest.GETAsString), 'removed');
  finally
    LHeaders.Free;
  end;
end;

procedure TSimpleClientTestBase<C>.UploadFileParams;
var
  LResource: TMARSClientResourceFormData;
  LFileName: string;
begin
  LFileName := IncludeTrailingPathDelimiter(TPath.GetTempPath) + 'mars-upload-' + C.ClassName + '.txt';
  TFile.WriteAllText(LFileName, 'from disk');
  LResource := TMARSClientResourceFormData.Create(nil);
  try
    LResource.Application := FApplication;
    LResource.Resource := 'test/upload';
    LResource.SpecificAccept := TMediaType.TEXT_PLAIN;
    LResource.POST([
      TFormParam.Create('name', 'Ann')
    , TFormParam.CreateFile('memory', 'hello.txt', TEncoding.UTF8.GetBytes('from memory'), 'text/plain')
    , TFormParam.CreateFile('disk', LFileName, nil, 'text/plain')
    ]);
    Assert.AreEqual('name=Ann|memory:hello.txt:text/plain:from memory|disk:' + ExtractFileName(LFileName)
      + ':text/plain:from disk|', LResource.ResponseAsString);
  finally
    LResource.Free;
    System.SysUtils.DeleteFile(LFileName);
  end;
end;

procedure TSimpleClientTestBase<C>.TestHelloWorld;
var
  LResponse: string;
begin
  FRequest.Resource := 'test/helloworld';
  FRequest.SpecificAccept := TMediaType.TEXT_PLAIN;

  LResponse := '';
  FRequest.GET(nil
  , procedure (AStream: TStream)
    begin
      LResponse := StreamToString(AStream);
    end
  );

  Assert.AreEqual('Hello World!', LResponse);
end;

procedure TSimpleClientTestBase<C>.TestQuery;
var
  LResponse: string;
  LCall: TProc;
begin
  FRequest.Resource := 'test/search';
  FRequest.SpecificAccept := TMediaType.TEXT_PLAIN;
  FRequest.SpecificContentType := TMediaType.TEXT_PLAIN;

  LResponse := '';
  LCall :=
    procedure
    begin
      FRequest.QUERY(
        procedure (AContent: TMemoryStream)
        var
          LBytes: TBytes;
        begin
          LBytes := TEncoding.UTF8.GetBytes('name like ''a%''');
          AContent.WriteBuffer(LBytes, Length(LBytes));
        end
      , procedure (AStream: TStream)
        begin
          LResponse := StreamToString(AStream);
        end
      );
    end;

{$IF Defined(LINUX) and not Defined(FPC)}
  // THTTPClient on Linux would send it without its body: refused (#376); FPC has no THTTPClient, and Indy and
  // fphttpclient send the body
  if not (TObject(Client) is TMARSIndyClient) then
  begin
    Assert.WillRaiseDescendant(LCall, EMARSClientException);
    Exit;
  end;
{$ENDIF}
  LCall();
  Assert.AreEqual('found: name like ''a%''', LResponse);
end;

initialization
  TDUnitX.RegisterTestFixture(TSimpleClientTest);
{$IFDEF FPC}
  TDUnitX.RegisterTestFixture(TSimpleFPHttpClientTest);
{$ENDIF}
{$IFNDEF FPC}
  TDUnitX.RegisterTestFixture(TSimpleNetClientTest);
  TDUnitX.RegisterTestFixture(TSimpleHttpClientTest);
{$ENDIF}
  TDUnitX.RegisterTestFixture(TMARSJSONTest);
  TDUnitX.RegisterTestFixture(TMARSClientTokenTest);

end.
