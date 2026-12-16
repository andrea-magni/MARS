unit Tests.DefaultEngine;

{$I MARS.inc}

interface

uses
  System.Classes, System.SysUtils, System.Rtti, System.Types, System.TypInfo, System.Contnrs
, DUnitX.TestFramework
, MARS.Core.Activation, MARS.Core.Activation.Interfaces
, MARS.Core.RequestAndResponse.Interfaces, MARS.Core.MediaType

, Tests.DefaultEngine.Definition
;

{$I MARS.FPC.RTTI.inc}

type
  TRequestAndResponse = record
    Request: IMARSRequest;
    Response: IMARSResponse;
  end;

  [TestFixture('DefaultEngine')]
  TMARSDefaultEngineFixture = class
  private
    FDefaultEngine: TDefaultEngine;
    FTempObjs: TObjectList;
  protected
    procedure AddToTempObjs(const AObj: TObject);
    procedure FreeAll;

    function MockRequestAndResponse(const AMethod, AActualURL: string;
      const ABody: string = ''; const AHeaders: TMARSHeaders = []): TRequestAndResponse; overload;
    function MockRequestAndResponse(const AMethod, AActualURL: string;
      const ABody: TBytes; const AHeaders: TMARSHeaders): TRequestAndResponse; overload;

    function ResourcePath(
      const AResource: string;
      const AProtocol: string = 'http'; const AHostName: string = 'localhost'; const APort: Integer = 8080
    ): string;

    // writes AContent (UTF-8) next to the test executable (AFileName may contain a
    // relative folder, created on demand), returns the byte count
    function WriteStaticFile(const AFileName, AContent: string): Integer;
    procedure DeleteStaticFile(const AFileName: string);
    function StaticRequestStatus(const AMethod, AResourcePath: string): Integer;
    function StaticRequestContent(const AResourcePath: string; out AContent: string): Integer;


    property DefaultEngine: TDefaultEngine read FDefaultEngine;
  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;

    [Test]
    procedure TestHelloWorld;

    [Test]
    procedure TestJSONEscapeNonASCIIParameter;

    [Test]
    procedure TestJSONSerializationParameters;

    [Test]
    procedure TestJSONReaderUsesParameters;

    [Test]
    procedure TestWildcard;

    [Test]
    procedure TestItemResourceWithValidBody;

    [Test]
    procedure TestItemResourceWithInconsistentBody;

    [Test]
    procedure TestItemResourceWithEmptyBody;

    [Test]
    procedure TestSingleItemResourceWithValidBody;

    [Test]
    procedure TestSingleItemResourceWithNonObjectBody;

    [Test]
    procedure TestSpecificSiblingBeatsCatchAll;

    [Test]
    procedure TestCatchAllFallback;

    [Test]
    procedure TestStaticFileGet;

    [Test]
    procedure TestStaticFileHead;

    [Test]
    procedure TestStaticFileHeadNotFound;

    [Test]
    procedure TestStaticPathTraversalRejected;
    [Test]
    procedure TestStaticDotSegmentsAllowedInsideRoot;

    [Test]
    procedure TestStaticReservedSegmentsRejected;

    [Test]
    procedure TestStaticSubFoldersHonourIncludeSubFolders;

    [Test]
    procedure TestDuplicateQueryParamIsNot500;

    [Test]
    procedure TestStaticDirectoryListingEscapesNamesAndLinks;

    [Test]
    procedure TestStaticDirectoryListingCanBeDisabled;

    [Test]
    procedure TestStaticResponsesCarryNosniff;

    [Test]
    procedure TestStaticExclusionFiltersSeeTheLongName;

    [Test]
    procedure TestQueryWithBody;

    [Test]
    procedure TestQueryNoMatch;

    [Test]
    procedure TestQueryDoesNotShadowGet;

    [Test]
    procedure TestRequiredParamsAre400;

    // a [HeaderParam] field of the resource, injected for every method
    [Test]
    procedure TestHeaderParamOfAField;

    [Test]
    procedure TestObjectListBody;

{$IF DEFINED(MARS_FIREDAC) or DEFINED(FPC)}
    [Test]
    procedure TestDataSetBody;
{$ENDIF}
{$IFDEF MARS_FIREDAC}
    [Test]
    procedure TestDataSetNegotiation;

    [Test]
    procedure TestNativeDataSetBody;
{$ENDIF}

    [Test]
    procedure TestUnknownApplicationOrEngineIs404;

    [Test]
    procedure TestJSONPCallbackName;
  end;

implementation

uses
  {$IFDEF MSWINDOWS}Winapi.Windows, {$ENDIF}System.IOUtils, System.DateUtils, System.TimeSpan
, MARS.Core.JSON, MARS.Utils.Parameters
 {$IFNDEF FPC}, IdCustomHTTPServer, Web.HTTPApp, MARS.http.Server.Indy{$ENDIF} // FPC: no WebBroker
, Mock.IMARSRequest, Mock.IMARSResponse
{$IFDEF MARS_FIREDAC}, Data.DB, FireDAC.Comp.Client, FireDAC.Comp.DataSet, MARS.Data.FireDAC.Utils, MARS.Data.FireDAC.ReadersAndWriters{$ENDIF}
, System.JSON;

const
  STATIC_FILE_NAME = 'mars-static-test.txt';
  STATIC_FILE_CONTENT = 'Hello, static world! (' + #$00E0#$00E8#$00EC + ')'; // non-ASCII: byte count <> char count

{ TMARSDefaultEngineFixture }

procedure TMARSDefaultEngineFixture.AddToTempObjs(const AObj: TObject);
begin
   FTempObjs.Add(AObj);
end;

procedure TMARSDefaultEngineFixture.FreeAll;
begin
  FreeAndNil(FTempObjs);
end;

function TMARSDefaultEngineFixture.MockRequestAndResponse(const AMethod,
  AActualURL: string; const ABody: TBytes; const AHeaders: TMARSHeaders
  ): TRequestAndResponse;
begin
  Result.Request := TMARSRequestMock.Create(AMethod, AActualURL, AHeaders, ABody);
  Result.Response := TMARSResponseMock.Create();
end;

function TMARSDefaultEngineFixture.MockRequestAndResponse(const AMethod, AActualURL: string;
  const ABody: string; const AHeaders: TMARSHeaders): TRequestAndResponse;
begin
  Result.Request := TMARSRequestMock.Create(AMethod, AActualURL, AHeaders, ABody);
  Result.Response := TMARSResponseMock.Create();
end;

function TMARSDefaultEngineFixture.ResourcePath(
  const AResource: string;
  const AProtocol: string = 'http'; const AHostName: string = 'localhost'; const APort: Integer = 8080): string;
var
  LEngBasePath: string;
  LAppBasePath: string;
begin
  // 'http://localhost:8080/rest/default/helloworld'
  LEngBasePath := DefaultEngine.Engine.BasePath;
  LAppBasePath := DefaultEngine.Engine.ApplicationByName('DefaultApp').BasePath;
  Result := AProtocol + '://' + AHostName + ':' + APort.ToString + LEngBasePath + LAppBasePath + '/' + AResource;
end;

procedure TMARSDefaultEngineFixture.Setup;
begin
  FTempObjs := TObjectList.Create(True);
  FDefaultEngine := TDefaultEngine.Create;
end;

procedure TMARSDefaultEngineFixture.Teardown;
begin
  FreeAndNil(FDefaultEngine);
  FreeAll;
end;

function TMARSDefaultEngineFixture.WriteStaticFile(const AFileName, AContent: string): Integer;
var
  LBytes: TBytes;
  LFullName: string;
begin
  LBytes := TEncoding.UTF8.GetBytes(AContent);
  LFullName := TPath.Combine(ExtractFilePath(ParamStr(0)), AFileName);
  TDirectory.CreateDirectory(ExtractFileDir(LFullName));
  TFile.WriteAllBytes(LFullName, LBytes);
  Result := Length(LBytes);
end;

function TMARSDefaultEngineFixture.StaticRequestStatus(const AMethod, AResourcePath: string): Integer;
var
  LMock: TRequestAndResponse;
begin
  LMock := MockRequestAndResponse(AMethod, ResourcePath(AResourcePath));
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response), 'Request should be handled: ' + AResourcePath);
  Result := LMock.Response.StatusCode;
end;

function TMARSDefaultEngineFixture.StaticRequestContent(const AResourcePath: string; out AContent: string): Integer;
var
  LMock: TRequestAndResponse;
begin
  LMock := MockRequestAndResponse('GET', ResourcePath(AResourcePath));
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response), 'Request should be handled: ' + AResourcePath);
  Result := LMock.Response.StatusCode;
  AContent := LMock.Response.Content;
end;

procedure TMARSDefaultEngineFixture.DeleteStaticFile(const AFileName: string);
begin
  TFile.Delete(TPath.Combine(ExtractFilePath(ParamStr(0)), AFileName));
end;

procedure TMARSDefaultEngineFixture.TestHelloWorld;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  LMock := MockRequestAndResponse('GET', ResourcePath('helloworld'));

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
  Assert.AreEqual('Hello, world!', LMock.Response.Content, 'Content should be Hello, world!');
end;

procedure TMARSDefaultEngineFixture.TestJSONEscapeNonASCIIParameter;
const
  CYRILLIC_TEXT = #$0413#$0430#$0440#$0434#$0435#$0440#$043E;
var
  LMock: TRequestAndResponse;
  LParameters: TMARSParameters;
begin
  // default: non-ASCII characters escaped, as before
  LMock := MockRequestAndResponse('GET', ResourcePath('unicodejson'));
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
  Assert.AreEqual(200, LMock.Response.StatusCode);
  Assert.AreEqual('{"name":"\u0413\u0430\u0440\u0434\u0435\u0440\u043E"}', LMock.Response.Content);

  // DefaultApp.JSON.EscapeNonASCII=false: plain UTF-8
  LParameters := DefaultEngine.Engine.ApplicationByName('DefaultApp').Parameters;
  LParameters.Values['JSON.EscapeNonASCII'] := False;
  try
    LMock := MockRequestAndResponse('GET', ResourcePath('unicodejson'));
    Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
    Assert.AreEqual(200, LMock.Response.StatusCode);
    Assert.AreEqual('{"name":"' + CYRILLIC_TEXT + '"}', LMock.Response.Content);
  finally
    LParameters.Values['JSON.EscapeNonASCII'] := True;
  end;
end;

procedure TMARSDefaultEngineFixture.TestJSONSerializationParameters;

  function GetJSON(const APath: string): string;
  var
    LMock: TRequestAndResponse;
  begin
    LMock := MockRequestAndResponse('GET', ResourcePath(APath));
    Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
    Assert.AreEqual(200, LMock.Response.StatusCode, APath);
    Result := LMock.Response.Content;
  end;

var
  LParameters: TMARSParameters;
begin
  // global default: empty strings are skipped
  Assert.AreEqual('{"name":"MARS"}', GetJSON('jsonoptions'));

  LParameters := DefaultEngine.Engine.ApplicationByName('DefaultApp').Parameters;
  LParameters.Values['JSON.SkipEmptyStrings'] := False;
  try
    // DefaultApp.JSON.SkipEmptyStrings=false
    Assert.AreEqual('{"name":"MARS","note":""}', GetJSON('jsonoptions'));
    // attributes still win over the parameters
    Assert.AreEqual('{"name":"MARS"}', GetJSON('jsonoptions/skip'));
  finally
    LParameters.Values['JSON.SkipEmptyStrings'] := True;
  end;
end;

procedure TMARSDefaultEngineFixture.TestJSONReaderUsesParameters;

  function PostHour: string;
  var
    LMock: TRequestAndResponse;
  begin
    LMock := MockRequestAndResponse('POST', ResourcePath('jsonoptions/hour')
      , '{"when":"2026-10-05T10:00:00.000Z"}');
    Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
    Assert.AreEqual(200, LMock.Response.StatusCode, LMock.Response.Content);
    Result := LMock.Response.Content;
  end;

var
  LParameters: TMARSParameters;
  LSaved: Boolean;
  LLocal: TDateTime;
begin
  LParameters := DefaultEngine.Engine.ApplicationByName('DefaultApp').Parameters;
  LSaved := DefaultMARSJSONSerializationOptions.DateIsUTC;
  try
    // dates kept in UTC
    LParameters.Values['JSON.DateIsUTC'] := True;
    Assert.AreEqual('10', PostHour, 'JSON.DateIsUTC=true');

    // dates converted to local time
    LParameters.Values['JSON.DateIsUTC'] := False;
    LLocal := TTimeZone.Local.ToLocalTime(EncodeDateTime(2026, 10, 5, 10, 0, 0, 0));
    Assert.AreEqual(FormatDateTime('hh', LLocal), PostHour, 'JSON.DateIsUTC=false');
  finally
    LParameters.Values['JSON.DateIsUTC'] := LSaved;
  end;
end;

procedure TMARSDefaultEngineFixture.TestItemResourceWithValidBody;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  LMock := MockRequestAndResponse('POST', ResourcePath('item')
  , '[{ "Id": 1, "Description": "Andrea" }, { "Id": 2, "Description": "Marco" }]');

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
  Assert.AreEqual('{"result":2}', LMock.Response.Content, 'Both items should be bound to the array parameter');
end;

procedure TMARSDefaultEngineFixture.TestItemResourceWithInconsistentBody;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  // a JSON array whose items are not objects cannot fill a TArray<TItem>: client error
  LMock := MockRequestAndResponse('POST', ResourcePath('item'), '[1,2,3,4]');

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(400, LMock.Response.StatusCode, 'Status code should be 400 (malformed body)');
  Assert.AreEqual(TMediaType.TEXT_PLAIN_UTF8, LMock.Response.ContentType, 'ContentType should be text UTF8');
end;

procedure TMARSDefaultEngineFixture.TestItemResourceWithEmptyBody;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  // a record parameter cannot be filled without a body (an array one just stays empty)
  LMock := MockRequestAndResponse('POST', ResourcePath('item/single'), '');

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(400, LMock.Response.StatusCode, 'Status code should be 400 (missing body)');
  Assert.AreEqual(TMediaType.TEXT_PLAIN_UTF8, LMock.Response.ContentType, 'ContentType should be text UTF8');
end;

procedure TMARSDefaultEngineFixture.TestSingleItemResourceWithValidBody;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  LMock := MockRequestAndResponse('POST', ResourcePath('item/single')
  , '{ "Id": 123, "Description": "Andrea" }');

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
  Assert.AreEqual('{"result":123}', LMock.Response.Content, 'The record parameter should be bound');
end;

procedure TMARSDefaultEngineFixture.TestSingleItemResourceWithNonObjectBody;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  // valid JSON, but not an object: a record parameter cannot be filled with it
  LMock := MockRequestAndResponse('POST', ResourcePath('item/single'), '[1,2]');

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(400, LMock.Response.StatusCode, 'Status code should be 400 (malformed body)');
  Assert.AreEqual(TMediaType.TEXT_PLAIN_UTF8, LMock.Response.ContentType, 'ContentType should be text UTF8');
end;

procedure TMARSDefaultEngineFixture.TestSpecificSiblingBeatsCatchAll;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  // 'images/{*}' must win over the '{*}' catch-all, regardless of registration
  // (dictionary) order: resource keys are sorted by specificity in CheckResource
  LMock := MockRequestAndResponse('GET', ResourcePath('images/logo.png'));

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
  Assert.AreEqual('images', LMock.Response.Content, 'Request should be routed to TImagesResource, not to the catch-all');
end;

procedure TMARSDefaultEngineFixture.TestCatchAllFallback;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  // URLs not matching any specific resource fall back to '{*}' (SPA scenario)
  LMock := MockRequestAndResponse('GET', ResourcePath('some/client/side/route'));

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
  Assert.AreEqual('catch-all', LMock.Response.Content, 'Request should be routed to TCatchAllResource');
end;

procedure TMARSDefaultEngineFixture.TestStaticFileGet;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  WriteStaticFile(STATIC_FILE_NAME, STATIC_FILE_CONTENT);
  try
    LMock := MockRequestAndResponse('GET', ResourcePath('static/' + STATIC_FILE_NAME));

    LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

    Assert.IsTrue(LHandled, 'Request should be handled');
    Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
    Assert.Contains(LMock.Response.ContentType, 'text/plain', 'ContentType should come from the file extension');
    Assert.AreEqual(STATIC_FILE_CONTENT, LMock.Response.Content, 'Content should be the file content');
  finally
    LMock := Default(TRequestAndResponse); // the response may hold the file open
    DeleteStaticFile(STATIC_FILE_NAME);
  end;

  // the extension in any case
  WriteStaticFile('MARS-STATIC-UPPER.TXT', STATIC_FILE_CONTENT);
  try
    LMock := MockRequestAndResponse('GET', ResourcePath('static/MARS-STATIC-UPPER.TXT'));
    Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
    Assert.AreEqual(200, LMock.Response.StatusCode);
    Assert.Contains(LMock.Response.ContentType, 'text/plain', 'an upper case extension');
  finally
    LMock := Default(TRequestAndResponse); // the response may hold the file open
    DeleteStaticFile('MARS-STATIC-UPPER.TXT');
  end;
end;

procedure TMARSDefaultEngineFixture.TestStaticFileHead;
var
  LSize: Integer;
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  // HEAD must answer like GET (status, Content-Type, Content-Length) without a body
  LSize := WriteStaticFile(STATIC_FILE_NAME, STATIC_FILE_CONTENT);
  try
    LMock := MockRequestAndResponse('HEAD', ResourcePath('static/' + STATIC_FILE_NAME));

    LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

    Assert.IsTrue(LHandled, 'Request should be handled');
    Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
    Assert.Contains(LMock.Response.ContentType, 'text/plain', 'ContentType should come from the file extension');
    Assert.AreEqual(LSize, LMock.Response.ContentLength, 'Content-Length should be the file size in bytes');
    Assert.IsNull(LMock.Response.ContentStream, 'HEAD should not send the file');
    Assert.AreEqual('', LMock.Response.Content, 'HEAD should have no body');
  finally
    LMock := Default(TRequestAndResponse); // the response may hold the file open
    DeleteStaticFile(STATIC_FILE_NAME);
  end;
end;

procedure TMARSDefaultEngineFixture.TestStaticFileHeadNotFound;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  LMock := MockRequestAndResponse('HEAD', ResourcePath('static/does-not-exist.txt'));

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(404, LMock.Response.StatusCode, 'Status code should be 404 for a missing file');
  Assert.AreEqual('', LMock.Response.Content, 'HEAD should have no body');
end;

procedure TMARSDefaultEngineFixture.TestQueryWithBody;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  // HTTP QUERY: the filter travels in the body, bound through [BodyParam]
  LMock := MockRequestAndResponse('QUERY', ResourcePath('item'), '{ "Description": "#1" }');

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
  Assert.Contains(LMock.Response.Content, '"Item #1"', 'The matching item should be returned');
end;

procedure TMARSDefaultEngineFixture.TestQueryNoMatch;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  LMock := MockRequestAndResponse('QUERY', ResourcePath('item'), '{ "Description": "nothing like this" }');

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
  Assert.AreEqual('[]', LMock.Response.Content, 'No item should match');
end;

procedure TMARSDefaultEngineFixture.TestJSONPCallbackName;
var
  LContent: string;
begin
  Assert.AreEqual(200, StaticRequestContent('helloworld/jsonp', LContent));
  Assert.AreEqual('callback({});', LContent);
  Assert.AreEqual(200, StaticRequestContent('helloworld/jsonp?callback=my.app_1.$done', LContent));
  Assert.AreEqual('my.app_1.$done({});', LContent);
  // the name is script: nothing but a function name
  Assert.AreEqual(400, StaticRequestStatus('GET', 'helloworld/jsonp?callback=alert(1)%3Bx'));
  Assert.AreEqual(400, StaticRequestStatus('GET', 'helloworld/jsonp?callback=a%20b'));
end;

procedure TMARSDefaultEngineFixture.TestUnknownApplicationOrEngineIs404;

  procedure Check(const AURL, AExpected: string);
  var
    LMock: TRequestAndResponse;
  begin
    LMock := MockRequestAndResponse('GET', AURL);
    // handled by the engine: no exception reaches the HTTP server (that would answer 500)
    Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response), AURL);
    Assert.AreEqual(404, LMock.Response.StatusCode, AURL);
    Assert.AreEqual(TMediaType.TEXT_PLAIN_UTF8, LMock.Response.ContentType, AURL);
    Assert.Contains(LMock.Response.Content, AExpected, AURL);
  end;

begin
  Check('http://localhost:8080/nothing', 'does not match engine URL');
  Check('http://localhost:8080' + DefaultEngine.Engine.BasePath + '/other/helloworld', 'unknown application');
  Check('http://localhost:8080' + DefaultEngine.Engine.BasePath, 'unknown application');
  // the known ones still work
  Assert.AreEqual(200, StaticRequestStatus('GET', 'helloworld'));
end;

{$IF DEFINED(MARS_FIREDAC) or DEFINED(FPC)}
procedure TMARSDefaultEngineFixture.TestDataSetBody;

  function Post(const APath, ABody: string; out AContent: string): Integer;
  var
    LMock: TRequestAndResponse;
  begin
    LMock := MockRequestAndResponse('POST', ResourcePath(APath), ABody);
    Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
    Result := LMock.Response.StatusCode;
    AContent := LMock.Response.Content;
  end;

var
  LContent: string;
begin
  // a plain JSON array into a TFDMemTable, its fields from the data (freed by MARS)
  Assert.AreEqual(200, Post('datasets', '[{"id":1,"city":"Rome","geo":{"zone":7}},{"id":2,"city":null}]', LContent), LContent);
  Assert.AreEqual(':2 id=1 city=Rome geo.zone=7', LContent);

  // an array of datasets: one per member, named after it
  Assert.AreEqual(200, Post('datasets/many', '{"customers":[{"id":1}],"orders":[{"n":"A"},{"n":"B"}]}', LContent), LContent);
  Assert.AreEqual('customers:1 id=1;orders:2 n=A;', LContent);

  // client errors
  Assert.AreEqual(400, Post('datasets', '{"id":1}', LContent), 'not an array');
  Assert.AreEqual(400, Post('datasets', 'not json', LContent), 'not JSON');
  Assert.AreEqual(400, Post('datasets', '[1,2]', LContent), 'not objects');
  Assert.AreEqual(400, Post('datasets/many', '[{"id":1}]', LContent), 'not an object of arrays');

  // TDataSet itself cannot hold data: a mistake of the server
  Assert.AreEqual(500, Post('datasets/abstract', '[{"id":1}]', LContent));
end;
{$ENDIF}

{$IFDEF MARS_FIREDAC}

procedure TMARSDefaultEngineFixture.TestDataSetNegotiation;

  function ContentTypeFor(const AAccept: string): string;
  var
    LHeader: TMARSHeader;
  begin
    LHeader.Name := 'Accept';
    LHeader.Value := AAccept;
    var LMock := MockRequestAndResponse('GET', ResourcePath('openapidata/summary'), '', [LHeader]);
    Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
    Assert.AreEqual(200, LMock.Response.StatusCode, AAccept);
    Result := LMock.Response.ContentType;
  end;

begin
  // #318: [Produces(JSON), Produces(JSON_FireDAC)] on TArray<TFDDataSet> — a wildcard Accept
  // gets the first declared media type, not the high-affinity FireDAC representation
  var LContentType := ContentTypeFor('*/*');
  Assert.Contains(LContentType, TMediaType.APPLICATION_JSON, 'wildcard');
  Assert.IsFalse(LContentType.Contains('firedac'), 'wildcard: ' + LContentType);
  LContentType := ContentTypeFor('text/html,application/xhtml+xml,*/*;q=0.8');
  Assert.Contains(LContentType, TMediaType.APPLICATION_JSON, 'browser');
  Assert.IsFalse(LContentType.Contains('firedac'), 'browser: ' + LContentType);
  // explicitly asked for: the FireDAC representation still wins
  Assert.Contains(ContentTypeFor(TMediaType.APPLICATION_JSON_FireDAC), TMediaType.APPLICATION_JSON_FireDAC, 'explicit firedac');
  // the Accept of TMARSFDResource (no q factors: the order of the client decides)
  Assert.Contains(
    ContentTypeFor(TMediaType.APPLICATION_JSON_FireDAC + ',' + TMediaType.APPLICATION_JSON)
  , TMediaType.APPLICATION_JSON_FireDAC, 'Delphi FireDAC client');
end;

procedure TMARSDefaultEngineFixture.TestNativeDataSetBody;

  function Post(const ABody: string; out AContent: string): Integer;
  var
    LHeader: TMARSHeader;
  begin
    LHeader.Name := 'Content-Type';
    LHeader.Value := TMediaType.APPLICATION_JSON_FireDAC;
    var LMock := MockRequestAndResponse('POST', ResourcePath('datasets/native'), ABody, [LHeader]);
    Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
    Result := LMock.Response.StatusCode;
    AContent := LMock.Response.Content;
  end;

var
  LContent: string;
begin
  // a valid body: the datasets of a FireDAC client
  var LTable := TFDMemTable.Create(nil);
  try
    LTable.FieldDefs.Add('id', ftInteger);
    LTable.CreateDataSet;
    LTable.AppendRecord([7]);
    var LJSON := TFDDataSets.ToJSON([TFDDataSet(LTable)]);
    try
      Assert.AreEqual(200, Post(LJSON.ToJSON, LContent), LContent);
      Assert.AreEqual('DataSet0:1 id=7;', LContent);
    finally
      LJSON.Free;
    end;
  finally
    LTable.Free;
  end;

  // what the client got wrong: 400 (it was an empty array, or 500)
  Assert.AreEqual(400, Post('', LContent), 'missing');
  Assert.AreEqual(400, Post('not json', LContent), 'not JSON');
  Assert.AreEqual(400, Post('[1]', LContent), 'not an object');
  Assert.AreEqual(400, Post('{"a":1}', LContent), 'not a dataset');
  Assert.AreEqual(400, Post('{"a":"bm90IGEgZGF0YXNldA=="}', LContent), 'not the FireDAC format');
end;
{$ENDIF}

procedure TMARSDefaultEngineFixture.TestObjectListBody;
var
  LMock: TRequestAndResponse;
begin
  // a JSON array into a TObjectList<T> parameter (freed by MARS)
  LMock := MockRequestAndResponse('POST', ResourcePath('lists'), '[{"Name":"a"},{"Name":"b"}]');
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
  Assert.AreEqual(200, LMock.Response.StatusCode, LMock.Response.Content);
  Assert.AreEqual('a;b;', LMock.Response.Content);

  LMock := MockRequestAndResponse('POST', ResourcePath('lists'), '[]');
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
  Assert.AreEqual(200, LMock.Response.StatusCode);
  Assert.AreEqual('', LMock.Response.Content);

  // not an array: a client error
  LMock := MockRequestAndResponse('POST', ResourcePath('lists'), '42');
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
  Assert.AreEqual(400, LMock.Response.StatusCode);
end;

procedure TMARSDefaultEngineFixture.TestHeaderParamOfAField;
var
  LHeader: TMARSHeader;
var
  LMock: TRequestAndResponse;
begin
  LHeader.Name := 'X-Tenant';
  LHeader.Value := 'acme';
  LMock := MockRequestAndResponse('GET', ResourcePath('headers'), '', [LHeader]);
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
  Assert.AreEqual(200, LMock.Response.StatusCode, LMock.Response.Content);
  Assert.AreEqual('acme', LMock.Response.Content);

  // [Required] on the field
  LMock := MockRequestAndResponse('GET', ResourcePath('headers'));
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
  Assert.AreEqual(400, LMock.Response.StatusCode, LMock.Response.Content);
end;

procedure TMARSDefaultEngineFixture.TestRequiredParamsAre400;
var
  LHeader: TMARSHeader;
var
  LMock: TRequestAndResponse;
begin
  // present: 200
  LMock := MockRequestAndResponse('GET', ResourcePath('required?name=Andrea'));
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
  Assert.AreEqual(200, LMock.Response.StatusCode);
  Assert.AreEqual('query Andrea', LMock.Response.Content, False);

  // missing query parameter: client error
  LMock := MockRequestAndResponse('GET', ResourcePath('required'));
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
  Assert.AreEqual(400, LMock.Response.StatusCode, LMock.Response.Content);
  Assert.Contains(LMock.Response.Content, 'Required query parameter missing: name', False);

  // missing header
  LMock := MockRequestAndResponse('GET', ResourcePath('required/header'));
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
  Assert.AreEqual(400, LMock.Response.StatusCode, LMock.Response.Content);

  LHeader.Name := 'X-Name';
  LHeader.Value := 'Ada';
  LMock := MockRequestAndResponse('GET', ResourcePath('required/header'), '', [LHeader]);
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
  Assert.AreEqual(200, LMock.Response.StatusCode);
  Assert.AreEqual('header Ada', LMock.Response.Content, False);

  // missing body
  LMock := MockRequestAndResponse('POST', ResourcePath('required'), '');
  Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response));
  Assert.AreEqual(400, LMock.Response.StatusCode, LMock.Response.Content);
end;

procedure TMARSDefaultEngineFixture.TestQueryDoesNotShadowGet;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  // GET and QUERY share the same path: the verb must select the method
  LMock := MockRequestAndResponse('GET', ResourcePath('item'));

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
  Assert.Contains(LMock.Response.Content, '"Item #1"', 'GET should still be routed to RetrieveAll');
end;

procedure TMARSDefaultEngineFixture.TestStaticDotSegmentsAllowedInsideRoot;
const
  TRAVERSAL_FILE = 'mars-dots-traversal-test.txt';
  SUB_FOLDER = 'mars-dots-sub';
var
  LRootName: string;
var
  LVector: string;
begin
  LRootName := ExtractFileName(ExcludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))));
  WriteStaticFile(STATIC_FILE_NAME, STATIC_FILE_CONTENT);
  WriteStaticFile(SUB_FOLDER + PathDelim + STATIC_FILE_NAME, STATIC_FILE_CONTENT);
  WriteStaticFile('..' + PathDelim + TRAVERSAL_FILE, 'must never be served');
  try
    // [DotSegments]: dot-segments resolving inside the root are served
    for LVector in [
      'staticdots/./' + STATIC_FILE_NAME
    , 'staticdots/' + SUB_FOLDER + '/../' + STATIC_FILE_NAME
    , 'staticdots/' + SUB_FOLDER + '/./' + STATIC_FILE_NAME
    , 'staticdots/' + SUB_FOLDER + '/../' + SUB_FOLDER + '/' + STATIC_FILE_NAME
    , 'staticdots/' + SUB_FOLDER + '/%2e%2e/' + STATIC_FILE_NAME   // encoded dots
    , 'staticdotsflat/' + SUB_FOLDER + '/../' + STATIC_FILE_NAME   // resolves to the root folder itself
    ] do
    begin
      Assert.AreEqual(200, StaticRequestStatus('GET', LVector), 'GET ' + LVector);
      Assert.AreEqual(200, StaticRequestStatus('HEAD', LVector), 'HEAD ' + LVector);
    end;

    // ...but nothing above the root, not even halfway through the path
    for LVector in [
      'staticdots/../' + TRAVERSAL_FILE
    , 'staticdots/' + SUB_FOLDER + '/../../' + TRAVERSAL_FILE
    , 'staticdots/%2e%2e/' + TRAVERSAL_FILE
    , 'staticdots/..%2f' + TRAVERSAL_FILE                          // separators are still rejected
    , 'staticdots/..%5c' + TRAVERSAL_FILE
    , 'staticdots/../' + LRootName + '/' + STATIC_FILE_NAME        // back inside, but climbed out first
    , 'staticdots/.../' + STATIC_FILE_NAME                         // not a dot-segment: trailing dot rule
    , 'staticdotsflat/./' + SUB_FOLDER + '/' + STATIC_FILE_NAME    // IncludeSubFolders = False still applies
    ] do
    begin
      Assert.AreEqual(404, StaticRequestStatus('GET', LVector), 'GET ' + LVector);
      Assert.AreEqual(404, StaticRequestStatus('HEAD', LVector), 'HEAD ' + LVector);
    end;

    // default resources keep rejecting dot-segments, even harmless ones
    Assert.AreEqual(404, StaticRequestStatus('GET', 'statictree/' + SUB_FOLDER + '/../' + STATIC_FILE_NAME), 'default: no dot-segments');
    Assert.AreEqual(404, StaticRequestStatus('GET', 'statictree/./' + STATIC_FILE_NAME), 'default: no dot-segments');
  finally
    DeleteStaticFile('..' + PathDelim + TRAVERSAL_FILE);
    DeleteStaticFile(STATIC_FILE_NAME);
    TDirectory.Delete(TPath.Combine(ExtractFilePath(ParamStr(0)), SUB_FOLDER), True);
  end;
end;

procedure TMARSDefaultEngineFixture.TestStaticPathTraversalRejected;
const
  TRAVERSAL_FILE = 'mars-traversal-test.txt';
var
  LVector: string;
begin
  // the file exists one level above the root: every way of climbing there must yield 404
  WriteStaticFile('..' + PathDelim + TRAVERSAL_FILE, 'must never be served');
  try
    for LVector in [
      'static/../' + TRAVERSAL_FILE            // literal dot-segment
    , 'static/..%2f' + TRAVERSAL_FILE          // encoded '/', decoded inside the segment
    , 'static/..%5c' + TRAVERSAL_FILE          // encoded ''
    , 'static/%2e%2e/' + TRAVERSAL_FILE        // encoded dots
    , 'static/sub/../../' + TRAVERSAL_FILE     // dot-segments after a valid one
    , 'statictree/../' + TRAVERSAL_FILE        // IncludeSubFolders = True must not matter
    ] do
    begin
      Assert.AreEqual(404, StaticRequestStatus('GET', LVector), 'GET ' + LVector);
      Assert.AreEqual(404, StaticRequestStatus('HEAD', LVector), 'HEAD ' + LVector);
    end;
  finally
    DeleteStaticFile('..' + PathDelim + TRAVERSAL_FILE);
  end;
end;

procedure TMARSDefaultEngineFixture.TestStaticReservedSegmentsRejected;
begin
  WriteStaticFile(STATIC_FILE_NAME, STATIC_FILE_CONTENT);
  try
    Assert.AreEqual(200, StaticRequestStatus('GET', 'static/' + STATIC_FILE_NAME), 'plain name is served');
    // NTFS alternate data stream syntax and trailing dot (Windows strips the dot, so the
    // real file would be opened). Trailing spaces and control characters are not testable
    // this way: the URL joiner trims them off the tokens before the resource sees them, so
    // the plain name is served.
    Assert.AreEqual(404, StaticRequestStatus('GET', 'static/' + STATIC_FILE_NAME + '::$DATA'), 'ADS syntax');
    Assert.AreEqual(404, StaticRequestStatus('GET', 'static/' + STATIC_FILE_NAME + '.'), 'trailing dot');
    Assert.AreEqual(404, StaticRequestStatus('GET', 'static/mars%00' + STATIC_FILE_NAME), 'embedded control character');
    // a drive-absolute path and a sibling folder sharing the root's prefix
    Assert.AreEqual(404, StaticRequestStatus('GET', 'static/C:%5cWindows%5cwin.ini'), 'absolute path');
    Assert.AreEqual(404, StaticRequestStatus('GET', 'static/..%5c' + ExtractFileName(ExcludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)))) + '2%5c' + STATIC_FILE_NAME), 'sibling with same prefix');
  finally
    DeleteStaticFile(STATIC_FILE_NAME);
  end;
end;

procedure TMARSDefaultEngineFixture.TestStaticSubFoldersHonourIncludeSubFolders;
const
  SUB_FOLDER = 'mars-static-sub';
begin
  WriteStaticFile(SUB_FOLDER + PathDelim + STATIC_FILE_NAME, STATIC_FILE_CONTENT);
  try
    // RootFolder('{bin}', False): only the root itself is served
    Assert.AreEqual(404, StaticRequestStatus('GET', 'static/' + SUB_FOLDER + '/' + STATIC_FILE_NAME), 'IncludeSubFolders = False');
    // RootFolder('{bin}', True): subfolders are served
    Assert.AreEqual(200, StaticRequestStatus('GET', 'statictree/' + SUB_FOLDER + '/' + STATIC_FILE_NAME), 'IncludeSubFolders = True');
  finally
    TDirectory.Delete(TPath.Combine(ExtractFilePath(ParamStr(0)), SUB_FOLDER), True);
  end;
end;

procedure TMARSDefaultEngineFixture.TestDuplicateQueryParamIsNot500;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  // used to raise "Duplicates not allowed" while parsing the URL, before any resource code
  LMock := MockRequestAndResponse('GET', ResourcePath('helloworld?a=1&a=2'));

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
end;

procedure TMARSDefaultEngineFixture.TestStaticDirectoryListingEscapesNamesAndLinks;
const
  SUB_FOLDER = 'mars-listing-sub';
  ODD_NAME = 'a&b c.txt'; // '&' and ' ' are legal file name characters, hostile in HTML and URLs
var
  LContent: string;
begin
  WriteStaticFile(SUB_FOLDER + PathDelim + ODD_NAME, 'x');
  try
    LContent := '';
    // request ending with '/': links are plain entry names, resolved against the directory
    Assert.AreEqual(200, StaticRequestContent('statictree/' + SUB_FOLDER + '/', LContent), 'listing');
    Assert.Contains(LContent, '<a href="a%26b%20c.txt">a&amp;b c.txt</a>', 'href percent-encoded, text HTML-encoded');
    Assert.IsFalse(LContent.Contains('href="a&b'), 'raw name must not appear in the href');
    Assert.IsFalse(LContent.Contains('\'), 'no backslashes in links');

    // request without trailing '/': the last segment is repeated so the browser resolves correctly
    Assert.AreEqual(200, StaticRequestContent('statictree/' + SUB_FOLDER, LContent), 'listing, no trailing slash');
    Assert.Contains(LContent, '<a href="' + SUB_FOLDER + '/a%26b%20c.txt">', 'href prefixed with the directory');
  finally
    TDirectory.Delete(TPath.Combine(ExtractFilePath(ParamStr(0)), SUB_FOLDER), True);
  end;
end;

procedure TMARSDefaultEngineFixture.TestStaticDirectoryListingCanBeDisabled;
const
  SUB_FOLDER = 'mars-nolisting-sub';
begin
  WriteStaticFile(SUB_FOLDER + PathDelim + STATIC_FILE_NAME, STATIC_FILE_CONTENT);
  try
    Assert.AreEqual(200, StaticRequestStatus('GET', 'statictree/' + SUB_FOLDER + '/'), 'listing enabled by default');
    Assert.AreEqual(404, StaticRequestStatus('GET', 'staticnolist/' + SUB_FOLDER + '/'), '[DirectoryListing(False)]');
    Assert.AreEqual(200, StaticRequestStatus('GET', 'staticnolist/' + SUB_FOLDER + '/' + STATIC_FILE_NAME), 'files are still served');
  finally
    TDirectory.Delete(TPath.Combine(ExtractFilePath(ParamStr(0)), SUB_FOLDER), True);
  end;
end;

procedure TMARSDefaultEngineFixture.TestStaticResponsesCarryNosniff;
var
  LMock: TRequestAndResponse;
  LResponseMock: TMARSResponseMock;
begin
  WriteStaticFile(STATIC_FILE_NAME, STATIC_FILE_CONTENT);
  try
    LMock := MockRequestAndResponse('GET', ResourcePath('static/' + STATIC_FILE_NAME));
    Assert.IsTrue(DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response), 'Request should be handled');
    Assert.AreEqual(200, LMock.Response.StatusCode);

    LResponseMock := (LMock.Response as TObject) as TMARSResponseMock;
    Assert.AreEqual('nosniff', LResponseMock.GetHeaderValue('X-Content-Type-Options'), 'X-Content-Type-Options: nosniff expected');
  finally
    LMock := Default(TRequestAndResponse); // the response may hold the file open
    DeleteStaticFile(STATIC_FILE_NAME);
  end;
end;

procedure TMARSDefaultEngineFixture.TestStaticExclusionFiltersSeeTheLongName;
const
  EXCLUDED_FILE = 'mars-exclude-test.secret'; // longer than 8.3: gets an alias like MARS-E~1.SEC
{$IFDEF MSWINDOWS}
var
  LFullName: string;
  LShort: array[0..MAX_PATH] of Char;
  LLength: DWORD;
  LAlias: string;
{$ENDIF}
begin
  WriteStaticFile(EXCLUDED_FILE, 'must never be served');
  try
    Assert.AreEqual(200, StaticRequestStatus('GET', 'static/' + EXCLUDED_FILE), 'no filter: served');
    Assert.AreEqual(404, StaticRequestStatus('GET', 'staticexclude/' + EXCLUDED_FILE), 'excluded');
    Assert.AreEqual(404, StaticRequestStatus('GET', 'staticexclude/' + UpperCase(EXCLUDED_FILE)), 'excluded, other case');

{$IFDEF MSWINDOWS}
    // the 8.3 alias opens the same file under a name the mask does not match
    LFullName := TPath.Combine(ExtractFilePath(ParamStr(0)), EXCLUDED_FILE);
    LLength := GetShortPathNameW(PChar(LFullName), LShort, Length(LShort)); // W: the FPC WinApi is ANSI
    LAlias := ExtractFileName(Copy(LShort, 1, LLength));
    if (LLength = 0) or SameText(LAlias, EXCLUDED_FILE) then
      Exit; // no 8.3 names on this volume: nothing to bypass the mask with
    Assert.AreEqual(200, StaticRequestStatus('GET', 'static/' + LAlias), 'no filter: the alias reaches the file');
    Assert.AreEqual(404, StaticRequestStatus('GET', 'staticexclude/' + LAlias), 'excluded, 8.3 alias ' + LAlias);
{$ENDIF}
  finally
    DeleteStaticFile(EXCLUDED_FILE);
  end;
end;

procedure TMARSDefaultEngineFixture.TestWildcard;
var
  LMock: TRequestAndResponse;
  LHandled: Boolean;
begin
  LMock := MockRequestAndResponse('GET', ResourcePath('wildcard'));

  LHandled := DefaultEngine.Engine.HandleRequest(LMock.Request, LMock.Response);

  Assert.IsTrue(LHandled, 'Request should be handled');
  Assert.AreEqual(200, LMock.Response.StatusCode, 'Status code should be 200 OK');
  Assert.Contains(LMock.Response.ContentType, 'text/html', 'ContentType should be HTML');
  Assert.Contains(LMock.Response.Content, '<html', 'Content should be HTML');
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSDefaultEngineFixture);


end.
