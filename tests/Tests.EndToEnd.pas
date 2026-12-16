unit Tests.EndToEnd;

{$I MARS.inc}

interface

uses
  System.Classes, System.SysUtils
, DUnitX.TestFramework
, IdCustomHTTPServer
, MARS.Core.Engine.Interfaces
;

{$I MARS.FPC.RTTI.inc}

type
  // resources called over HTTP, as a client does: bodies read into records and objects, records, arrays and
  // objects returned, every kind of parameter and of [Context] injection, [RolesAllowed] with a real token.
  // The same tests under Delphi (Indy server) and FPC (MARS.http.Server.Indy.Native)
  [TestFixture('End to end')]
  TMARSEndToEndTest = class
  private
    FEngine: IMARSEngine;
    FServer: TIdCustomHTTPServer;
    FLastHeaders: string; // the response headers of the last Call
    function Call(const AMethod, APath: string; out AStatus: Integer; const ABody: string = '';
      const AContentType: string = ''; const AHeaders: TArray<string> = nil): string;
    function Login(const AUserName: string): string;
  protected
    // the Indy server of MARS (FPC: the native one)
    function CreateServer: TIdCustomHTTPServer; virtual;
  public
    [SetupFixture] procedure SetupFixture;
    [TearDownFixture] procedure TearDownFixture;

    [Test] procedure RecordBodyAndResult;
    [Test] procedure ArrayOfRecordsBodyAndResult;
    [Test] procedure ObjectBodyAndResult;
    [Test] procedure ObjectListResult;
    [Test] procedure JSONObjectResult;
    [Test] procedure StreamResult;
    [Test] procedure PathQueryHeaderAndCookieParams;
    [Test] procedure FormParams;
    [Test] procedure FormParamsRecord;
    [Test] procedure FormParamsRecordWithFile;
    [Test] procedure ResponseInjection;
    [Test] procedure EngineAndApplicationParams;
    [Test] procedure MultipartFormData;
    [Test] procedure XMLBodyAndResult;
    [Test] procedure ContextInjection;
    [Test] procedure RolesAllowedWithoutToken;
    [Test] procedure RolesAllowedWithAnotherRole;
    [Test] procedure RolesAllowedWithTheRole;
    {$IF Defined(FPC) or Defined(MARS_HTTP_SSE)}
    [Test] procedure ServerSentEvents;
    [Test] procedure ServerSentEventsKeepAlive;
    [Test] procedure ServerSentEventsClient;
    {$IFEND}
    // the first requests to a resource, all at the same time: the RTTI of its methods and of the
    // record it returns is read by all of them at once (FPC resolves attributes without a lock)
    [Test] procedure FirstRequestsAtTheSameTime;
    // MARS.Utils.ReqRespLogger.Memory: no more than MemoryLogging.MaxRecords, a snapshot, Clear
    [Test] procedure MemoryLogger;
    // MARS.dmustache: a template in the code, with a variant; a UTF-8 template file (no BOM), with JSON
    [Test] procedure MustacheValue;
    [Test] procedure MustacheFile;
  end;

{$IFNDEF FPC}
  // the same tests on MARS.http.Server.Indy.Native (no WebBroker), the server FPC uses
  [TestFixture('End to end, native Indy server')]
  TMARSEndToEndNativeTest = class(TMARSEndToEndTest)
  protected
    function CreateServer: TIdCustomHTTPServer; override;
  end;
{$ENDIF}

implementation

uses
  System.JSON, System.Rtti, System.Generics.Collections
, IdHTTP, IdMultipartFormData
{$IFDEF FPC}
, Xml.Dom
{$ELSE}
, Xml.XMLIntf, Xml.XMLDoc, Xml.xmldom, Xml.adomxmldom
{$ENDIF}
, MARS.http.Server.Indy.Native
{$IFNDEF FPC}
, MARS.http.Server.Indy
{$ENDIF}
, MARS.Core.Engine, MARS.Core.Application.Interfaces, MARS.Core.Activation.Interfaces
, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.Registry, MARS.Core.URL, MARS.Core.JSON, MARS.Core.Utils
, MARS.Core.RequestAndResponse.Interfaces, MARS.Core.Token, MARS.Core.Token.Resource
{$IF Defined(FPC) or Defined(MARS_HTTP_SSE)}
, MARS.Core.ServerSideEvents
{$IFNDEF FPC}, Web.HTTPApp{$ENDIF} // TWebResponseStream (FPC: MARS.Core.ServerSideEvents)
, System.SyncObjs, MARS.Client.Application, MARS.Client.Resource.SSE
{$IFDEF FPC}
, MARS.Client.HttpSse.FPHttp // THTTPEvent (TMARSHttpClient: an alias in MARS.Client.Resource.SSE)
{$ELSE}
, System.Net.HttpSse, MARS.Client.Client.Http
{$ENDIF}
{$IFEND}
{$IF Defined(MSWINDOWS) or Defined(LINUX) or Defined(FPC)}
, MARS.mORMotJWT.Token
{$ELSE}
, MARS.JOSEJWT.Token
{$IFEND}
, Data.DB, MARS.Core.Activation, MARS.Utils.ReqRespLogger.Memory
, System.IOUtils, MARS.dmustache, MARS.dmustache.InjectionService, mormot.core.variants
;

const
  PORT = 18190;
  CYRILLIC = #$041F#$0440#$0438#$0432#$0435#$0442;
  SECRET = 'end-to-end-test-secret-0123456789-0123456789-0123456789';

type
  TIndyServer = {$IFDEF FPC}TMARShttpServerIndyNative{$ELSE}TMARShttpServerIndy{$ENDIF};

  TE2EItem = record
    Name: string;
    Count: Integer;
    Price: Double;
    Active: Boolean;
    Tags: TArray<string>;
  end;

  TE2EPerson = class
  private
    FName: string;
    FAge: Integer;
  public
    constructor Create(const AName: string; const AAge: Integer); overload;
    property Name: string read FName write FName;
    property Age: Integer read FAge write FAge;
  end;

  // the XML DOM: of fcl-xml under FPC (an object, freed by MARS), Xml.XMLIntf under Delphi
  TE2EXML = {$IFDEF FPC}TXMLDocument{$ELSE}IXMLDocument{$ENDIF};

  // [FormParams] read into a record, a field per form field
  TE2EForm = record
    Name: string;
    Count: Integer;
    Price: Double;
    Active: Boolean;
  end;

  TE2EFormWithFile = record
    name: string;
    doc: TFormParamFile;
  end;

  TE2EColdItem = record
    [JSONName('the_name')] Name: string;
    Count: Integer;
  end;

  // called only by FirstRequestsAtTheSameTime: nothing reads its RTTI before
  [Path('cold')]
  TE2EColdResource = class
  public
    [GET, Path('m1'), Produces(TMediaType.TEXT_PLAIN)] function M1: string;
    [GET, Path('m2'), Produces(TMediaType.TEXT_PLAIN)] function M2: string;
    [GET, Path('m3'), Produces(TMediaType.TEXT_PLAIN)] function M3: string;
    [GET, Path('m4'), Produces(TMediaType.TEXT_PLAIN)] function M4: string;
    [GET, Path('m5'), Produces(TMediaType.TEXT_PLAIN)] function M5: string;
    [GET, Path('m6'), Produces(TMediaType.TEXT_PLAIN)] function M6: string;
    [GET, Path('item/{n}'), Produces(TMediaType.APPLICATION_JSON)]
    function Item([PathParam('n')] const AN: Integer): TE2EColdItem;
  end;

  // MARS.dmustache (mORMot 2): injected, its parameters from the slice dmustache.e2e of the application
  [Path('mustache'), dmustache('e2e')]
  TE2EMustacheResource = class
  protected
    [Context] FMustache: TMARSdmustache;
  public
    [GET, Path('value'), Produces(TMediaType.TEXT_HTML)]
    function Value([QueryParam('name')] const AName: string): string;
    [GET, Path('file'), Produces(TMediaType.TEXT_HTML)]
    function FromFile([QueryParam('name')] const AName: string): string;
  end;

  [Path('e2e')]
  TE2EResource = class
  protected
    [Context] FRequest: IMARSRequest;
    [Context] FURL: TMARSURL;
    [Context] FActivation: IMARSActivation;
    [Context] FApplication: IMARSApplication;
    [Context] FEngine: IMARSEngine;
    [Context] FToken: TMARSToken;
    [ApplicationParam('Greeting')] FGreeting: string;
    [Context] FResponse: IMARSResponse;
    [EngineParam('Probe')] FEngineProbe: string;
    [EngineParam('Number')] FEngineNumber: Integer;
  public
    [POST, Path('formrecord'), Consumes(TMediaType.APPLICATION_FORM_URLENCODED_TYPE), Produces(TMediaType.TEXT_PLAIN)]
    function FormRecord([FormParams] const AForm: TE2EForm): string;
    [POST, Path('uploadrecord'), Consumes(TMediaType.MULTIPART_FORM_DATA), Produces(TMediaType.TEXT_PLAIN)]
    function UploadRecord([FormParams] const AForm: TE2EFormWithFile): string;
    [GET, Path('response'), Produces(TMediaType.TEXT_PLAIN)]
    function Response: string;
    [GET, Path('config'), Produces(TMediaType.TEXT_PLAIN)]
    function Config([EngineParam('Probe')] const AProbe: string; [ApplicationParam('Greeting')] const AGreeting: string;
      [EngineParamFunc] const AEngineParam: TConfigParamFunc;
      [ApplicationParamFunc] const AApplicationParam: TConfigParamFunc): string;
    [POST, Path('record'), Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON)]
    function EchoRecord([BodyParam] const AItem: TE2EItem): TE2EItem;
    [POST, Path('records'), Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON)]
    function EchoRecords([BodyParam] const AItems: TArray<TE2EItem>): TArray<TE2EItem>;
    [POST, Path('person'), Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON)]
    function OlderPerson([BodyParam] const APerson: TE2EPerson): TE2EPerson;
    [GET, Path('people'), Produces(TMediaType.APPLICATION_JSON)]
    function People: TObjectList<TE2EPerson>;
    [GET, Path('json'), Produces(TMediaType.APPLICATION_JSON)]
    function JSON: TJSONObject;
    [GET, Path('stream'), Produces(TMediaType.APPLICATION_OCTET_STREAM)]
    function Stream: TStream;
    [GET, Path('params/{id}'), Produces(TMediaType.TEXT_PLAIN)]
    function Params([PathParam] id: Integer; [QueryParam] q: string; [QueryParam('n')] ANumber: Integer;
      [QueryParam] flag: Boolean; [HeaderParam('X-Probe')] AHeader: string;
      [CookieParam('c')] ACookie: string): string;
    [POST, Path('form'), Consumes(TMediaType.APPLICATION_FORM_URLENCODED_TYPE), Produces(TMediaType.TEXT_PLAIN)]
    function Form([FormParam('a')] const A: string; [FormParam('b')] const B: Integer): string;
    [POST, Path('upload'), Consumes(TMediaType.MULTIPART_FORM_DATA), Produces(TMediaType.TEXT_PLAIN)]
    function Upload([FormParams] const AParams: TArray<TFormParam>): string;
    [POST, Path('xml'), Consumes(TMediaType.APPLICATION_XML), Produces(TMediaType.APPLICATION_XML)]
    function XML([BodyParam] const ADocument: TE2EXML): TE2EXML;
    [GET, Path('context'), Produces(TMediaType.TEXT_PLAIN)]
    function Context: string;
    [GET, Path('admin'), RolesAllowed('admin'), Produces(TMediaType.TEXT_PLAIN)]
    function Admin: string;
    {$IF Defined(FPC) or Defined(MARS_HTTP_SSE)}
    [GET, Path('events'), Produces(TMediaType.TEXT_EVENT_STREAM)]
    function Events: TMARSServerSideEvent;
    [GET, Path('events/idle'), Produces(TMediaType.TEXT_EVENT_STREAM)]
    function IdleEvents: TMARSServerSideEvent;
    {$IFEND}
  end;

  [Path('token')]
  TE2ETokenResource = class(TMARSTokenResource)
  protected
    function Authenticate(const AUserName, APassword: string): Boolean; override;
  end;

const
  BYTES_CONTENT: array[0..4] of Byte = (0, 1, 127, 128, 255);

function BytesContent: TBytes;
var
  LIndex: Integer;
begin
  SetLength(Result, Length(BYTES_CONTENT));
  for LIndex := 0 to High(BYTES_CONTENT) do
    Result[LIndex] := BYTES_CONTENT[LIndex];
end;

// a file with CRLF and "--" inside, the separators of multipart
function UploadContent: TBytes;
begin
  Result := BytesContent + TEncoding.ASCII.GetBytes(#13#10'--x'#13#10) + BytesContent;
end;

{ TE2EPerson }

constructor TE2EPerson.Create(const AName: string; const AAge: Integer);
begin
  inherited Create;
  FName := AName;
  FAge := AAge;
end;

{ TE2EResource }

function TE2EResource.EchoRecord(const AItem: TE2EItem): TE2EItem;
begin
  Result := AItem;
  Result.Name := UpperCase(AItem.Name);
  Result.Count := AItem.Count + 1;
end;

function TE2EResource.EchoRecords(const AItems: TArray<TE2EItem>): TArray<TE2EItem>;
var
  LIndex: Integer;
begin
  Result := Copy(AItems);
  for LIndex := 0 to High(Result) do
    Result[LIndex].Count := LIndex;
end;

function TE2EResource.OlderPerson(const APerson: TE2EPerson): TE2EPerson;
begin
  Result := TE2EPerson.Create(UpperCase(APerson.Name), APerson.Age + 1);
end;

function TE2EResource.People: TObjectList<TE2EPerson>;
begin
  Result := TObjectList<TE2EPerson>.Create(True);
  Result.Add(TE2EPerson.Create('Ann', 30));
  Result.Add(TE2EPerson.Create('Bob', 40));
end;

function TE2EResource.JSON: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('answer', TJSONNumber.Create(42));
  Result.AddPair('text', CYRILLIC);
end;

{$IF Defined(FPC) or Defined(MARS_HTTP_SSE)}
function EventsWorker: TMARSWorkerProc;
begin
  Result :=
    procedure (AStream: TWebResponseStream)
    var
      LIndex: Integer;
    begin
      for LIndex := 1 to 3 do
      begin
        AStream.WriteEvent('tick');
        AStream.WriteData(IntToStr(LIndex));
        AStream.EndEvent;
      end;
      AStream.Write('7', CYRILLIC); // the helper of MARS, UTF-8
      AStream.EndEvent;
    end;
end;

// two events, 400 ms apart
function IdleWorker: TMARSWorkerProc;
begin
  Result :=
    procedure (AStream: TWebResponseStream)
    begin
      AStream.WriteData('a'); // a single character: data, not a record
      AStream.EndEvent;
      Sleep(400);
      AStream.WriteData('second');
      AStream.EndEvent;
    end;
end;

function TE2EResource.IdleEvents: TMARSServerSideEvent;
begin
  Result := TMARSServerSideEvent.Create(IdleWorker(), 100);
end;

function TE2EResource.Events: TMARSServerSideEvent;
begin
  Result := TMARSServerSideEvent.Create(EventsWorker());
end;
{$IFEND}

function TE2EResource.Upload(const AParams: TArray<TFormParam>): string;
var
  LParam: TFormParam;
  LFile: TFormParamFile;
begin
  Result := '';
  for LParam in AParams do
    if LParam.IsFile then
    begin
      LFile := LParam.AsFile;
      Result := Result + Format('%s:%s:%s:%s|', [LParam.FieldName, LFile.FileName, LFile.ContentType
        , BoolToStr((Length(LFile.Bytes) = Length(UploadContent))
          and CompareMem(@LFile.Bytes[0], @UploadContent[0], Length(LFile.Bytes)), True)]);
    end
    else
      Result := Result + LParam.FieldName + '=' + LParam.Value.ToString + '|';
end;

// <answer> with the text of the root element of the document and '!'
function TE2EResource.XML(const ADocument: TE2EXML): TE2EXML;
begin
  {$IFDEF FPC}
  Result := TXMLDocument.Create;
  Result.AppendChild(Result.CreateElement('answer'));
  Result.DocumentElement.TextContent := ADocument.DocumentElement.TextContent + '!';
  {$ELSE}
  Result := NewXMLDocument;
  Result.AddChild('answer').Text := ADocument.DocumentElement.Text + '!';
  {$ENDIF}
end;

function TE2EResource.Stream: TStream;
begin
  Result := TBytesStream.Create(BytesContent);
end;

function TE2EResource.Params(id: Integer; q: string; ANumber: Integer; flag: Boolean; AHeader: string;
  ACookie: string): string;
begin
  Result := Format('%d|%s|%d|%s|%s|%s', [id, q, ANumber, BoolToStr(flag, True), AHeader, ACookie]);
end;

function TE2EResource.FormRecord(const AForm: TE2EForm): string;
begin
  Result := Format('%s|%d|%s|%s', [AForm.Name, AForm.Count * 2, FloatToStr(AForm.Price, TFormatSettings.Invariant)
    , BoolToStr(AForm.Active, True)]);
end;

function TE2EResource.UploadRecord(const AForm: TE2EFormWithFile): string;
begin
  Result := Format('%s|%s:%s:%s:%s', [AForm.name, AForm.doc.FieldName, AForm.doc.FileName, AForm.doc.ContentType
    , BoolToStr((Length(AForm.doc.Bytes) = Length(UploadContent))
      and CompareMem(@AForm.doc.Bytes[0], @UploadContent[0], Length(AForm.doc.Bytes)), True)]);
end;

function TE2EResource.Response: string;
begin
  FResponse.StatusCode := 201;
  FResponse.SetHeader('X-E2E', 'set');
  FResponse.SetCookie('e2e', 'v', '', '/', 0, False);
  Result := 'created';
end;

function TE2EResource.Config(const AProbe, AGreeting: string; const AEngineParam: TConfigParamFunc;
  const AApplicationParam: TConfigParamFunc): string;
begin
  Result := string.Join('|', [FEngineProbe, IntToStr(FEngineNumber), AProbe, AGreeting
    , AEngineParam('Number').ToString, AApplicationParam('Greeting').ToString]);
end;

function TE2EResource.Form(const A: string; const B: Integer): string;
begin
  Result := A + '|' + IntToStr(B * 2);
end;

function TE2EResource.Context: string;
begin
  Result := string.Join('|', [FEngine.Name, FApplication.Name, FURL.Resource, FRequest.Method
    , FActivation.Method.Name, FGreeting, BoolToStr(FToken.IsVerified, True)]);
end;

function TE2EResource.Admin: string;
begin
  Result := FToken.UserName;
end;

{ TE2ETokenResource }

function TE2ETokenResource.Authenticate(const AUserName, APassword: string): Boolean;
begin
  Result := APassword = 'secret';
  if Result then
  begin
    Token.UserName := AUserName;
    if AUserName = 'admin' then
      Token.Roles := ['admin']
    else
      Token.Roles := ['standard'];
  end;
end;

{ TE2EMustacheResource }

function TE2EMustacheResource.Value(const AName: string): string;
begin
  Result := FMustache.Render('<p>{{name}}</p>', _ObjFast(['name', AName]));
end;

function TE2EMustacheResource.FromFile(const AName: string): string;
begin
  Result := FMustache.RenderTemplateWithJSON('hello.mustache', TJSONObject.Create.AddPair('name', AName), True);
end;

{ TE2EColdResource }

function TE2EColdResource.M1: string; begin Result := '1'; end;
function TE2EColdResource.M2: string; begin Result := '2'; end;
function TE2EColdResource.M3: string; begin Result := '3'; end;
function TE2EColdResource.M4: string; begin Result := '4'; end;
function TE2EColdResource.M5: string; begin Result := '5'; end;
function TE2EColdResource.M6: string; begin Result := '6'; end;

function TE2EColdResource.Item(const AN: Integer): TE2EColdItem;
begin
  Result.Name := 'item';
  Result.Count := AN;
end;

type
  // one request to cold/item, when Go turns True
  TColdCaller = class(TThread)
  private
    FTest: TMARSEndToEndTest;
    FIndex: Integer;
    FResult: string;
  protected
    procedure Execute; override;
  public
    constructor Create(const ATest: TMARSEndToEndTest; const AIndex: Integer);
  end;

var
  Go: Boolean = False;
  ColdCalled: Boolean = False;

constructor TColdCaller.Create(const ATest: TMARSEndToEndTest; const AIndex: Integer);
begin
  FTest := ATest;
  FIndex := AIndex;
  inherited Create(False);
end;

procedure TColdCaller.Execute;
var
  LStatus: Integer;
  LContent: string;
begin
  while not Go do
    TThread.Yield;
  try
    LContent := FTest.Call('GET', 'cold/item/' + IntToStr(FIndex), LStatus);
    FResult := IntToStr(LStatus) + ' ' + LContent;
  except
    on E: Exception do
      FResult := E.ClassName + ': ' + E.Message;
  end;
end;

// the templates of TE2EMustacheResource (dmustache.e2e.TemplatesFolder)
function MustacheFolder: string;
begin
  Result := TPath.Combine(TPath.GetTempPath, 'mars-e2e-mustache');
end;

// a UTF-8 template without BOM, with letters outside ASCII
procedure WriteMustacheTemplate;
begin
  TDirectory.CreateDirectory(MustacheFolder);
  TFile.WriteAllBytes(TPath.Combine(MustacheFolder, 'hello.mustache'),
    TEncoding.UTF8.GetBytes('<h1>Ciao {{name}}, citt' + #$00E0 + '</h1>' + sLineBreak));
end;

{ TMARSEndToEndTest }

procedure TMARSEndToEndTest.MustacheValue;
var
  LStatus: Integer;
begin
  // Zo<e diaeresis> & Bob, escaped by {{ }}
  Assert.AreEqual('<p>Zo' + #$00EB + ' &amp; Bob</p>', Call('GET', 'mustache/value?name=Zo%C3%AB%20%26%20Bob', LStatus));
  Assert.AreEqual(200, LStatus);
end;

procedure TMARSEndToEndTest.MustacheFile;
var
  LStatus: Integer;
begin
  Assert.AreEqual('<h1>Ciao Zo' + #$00EB + ', citt' + #$00E0 + '</h1>',
    Call('GET', 'mustache/file?name=Zo%C3%AB', LStatus).Trim);
  Assert.AreEqual(200, LStatus);
end;

procedure TMARSEndToEndTest.MemoryLogger;
var
  LStatus, LIndex, LCount, LLastStatus: Integer;
  LLastPath, LLastKind: string;
  LSnapshot: TDataSet;
begin
  FEngine.Parameters.Values['MemoryLogging.Enabled'] := True;
  FEngine.Parameters.Values['MemoryLogging.MaxRecords'] := 3;
  // the hooks of the logger may have been cleared by another fixture, or not: only the same calls, here
  TMARSActivation.ClearBeforeInvokes;
  TMARSActivation.ClearAfterInvokes;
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
  try
    TMARSReqRespLoggerMemory.Instance.Clear;
    for LIndex := 1 to 4 do
    begin
      Call('GET', 'e2e/context', LStatus);
      Assert.AreEqual(200, LStatus);
    end;

    TMARSReqRespLoggerMemory.Instance.ReadMemory(
      procedure (AMemory: TDataSet)
      begin
        LCount := AMemory.RecordCount;
        AMemory.Last;
        LLastKind := AMemory.FieldByName('Kind').AsString;
        LLastPath := AMemory.FieldByName('Path').AsString;
        LLastStatus := AMemory.FieldByName('StatusCode').AsInteger;
      end);
    Assert.AreEqual(3, LCount, 'records kept');
    Assert.AreEqual('Outgoing', LLastKind);
    Assert.AreEqual('/rest/default/e2e/context', LLastPath);
    Assert.AreEqual(200, LLastStatus);

    LSnapshot := TMARSReqRespLoggerMemory.Instance.GetMemorySnapshot;
    try
      Assert.AreEqual(3, LSnapshot.RecordCount, 'snapshot');
      LSnapshot.Last;
      Assert.AreEqual('/rest/default/e2e/context', LSnapshot.FieldByName('Path').AsString, 'snapshot');
    finally
      LSnapshot.Free;
    end;

    TMARSReqRespLoggerMemory.Instance.Clear;
    TMARSReqRespLoggerMemory.Instance.ReadMemory(
      procedure (AMemory: TDataSet)
      begin
        LCount := AMemory.RecordCount;
      end);
    Assert.AreEqual(0, LCount, 'after Clear');
    Call('GET', 'e2e/context', LStatus);
    TMARSReqRespLoggerMemory.Instance.ReadMemory(
      procedure (AMemory: TDataSet)
      begin
        LCount := AMemory.RecordCount;
      end);
    Assert.AreEqual(2, LCount, 'a request after Clear');
  finally
    TMARSActivation.ClearBeforeInvokes;
    TMARSActivation.ClearAfterInvokes;
    TMARSReqRespLoggerMemory.Instance.Clear;
    FEngine.Parameters.Values['MemoryLogging.Enabled'] := False;
  end;
end;

procedure TMARSEndToEndTest.FirstRequestsAtTheSameTime;
const
  THREADS = 32;
var
  LThreads: array of TColdCaller;
  LIndex: Integer;
  LErrors: string;
begin
  if ColdCalled then // the native server under Delphi runs the fixture again: no more first requests
    Exit;
  ColdCalled := True;
  Go := False;
  SetLength(LThreads, THREADS);
  for LIndex := 0 to THREADS - 1 do
    LThreads[LIndex] := TColdCaller.Create(Self, LIndex);
  Sleep(100); // every thread waiting
  Go := True;
  LErrors := '';
  for LIndex := 0 to THREADS - 1 do
  begin
    LThreads[LIndex].WaitFor;
    if LThreads[LIndex].FResult <> Format('200 {"the_name":"item","Count":%d}', [LIndex]) then
      LErrors := LErrors + LThreads[LIndex].FResult + sLineBreak;
    LThreads[LIndex].Free;
  end;
  Assert.AreEqual('', LErrors);
end;

function TMARSEndToEndTest.CreateServer: TIdCustomHTTPServer;
begin
  Result := TIndyServer.Create(FEngine);
end;

{$IFNDEF FPC}
function TMARSEndToEndNativeTest.CreateServer: TIdCustomHTTPServer;
begin
  Result := TMARShttpServerIndyNative.Create(FEngine);
end;
{$ENDIF}

procedure TMARSEndToEndTest.SetupFixture;
begin
  {$IFNDEF FPC}
  DefaultDOMVendor := sAdom4XmlVendor; // MSXML (the default on Windows) needs COM in the threads of the server
  {$ENDIF}
  FEngine := TMARSEngine.Create('EndToEndTestEngine');
  FEngine.Port := PORT;
  FEngine.PortSSL := 0;
  with FEngine.AddApplication('DefaultApp', '/default'
    , ['Tests.EndToEnd.TE2EResource', 'Tests.EndToEnd.TE2ETokenResource', 'Tests.EndToEnd.TE2EColdResource'
      , 'Tests.EndToEnd.TE2EMustacheResource']).Parameters do
  begin
    Values['dmustache.e2e.TemplatesFolder'] := MustacheFolder;
    Values['JWT.Secret'] := SECRET;
    Values['Greeting'] := 'hello';
    Values['JWT.AuthenticationFailedStatus'] := 401;
  end;

  FEngine.Parameters.Values['Probe'] := 'engine-probe';
  FEngine.Parameters.Values['Number'] := 42;

  WriteMustacheTemplate;
  FServer := CreateServer;
  FServer.DefaultPort := PORT;
  FServer.Active := True;
end;

procedure TMARSEndToEndTest.TearDownFixture;
begin
  FreeAndNil(FServer);
  FEngine := nil;
end;

function TMARSEndToEndTest.Call(const AMethod, APath: string; out AStatus: Integer; const ABody: string;
  const AContentType: string; const AHeaders: TArray<string>): string;
var
  LClient: TIdHTTP;
  LBody, LResponse: TStringStream;
  LURL, LHeader: string;
begin
  LURL := Format('http://localhost:%d/rest/default/%s', [PORT, APath]);
  LClient := TIdHTTP.Create(nil);
  LBody := TStringStream.Create(ABody, TEncoding.UTF8);
  LResponse := TStringStream.Create('', TEncoding.UTF8);
  try
    LClient.HTTPOptions := LClient.HTTPOptions + [hoNoProtocolErrorException, hoWantProtocolErrorContent];
    LClient.AllowCookies := False;
    LClient.Request.ContentType := AContentType;
    for LHeader in AHeaders do
      LClient.Request.CustomHeaders.Add(LHeader);
    if AMethod = 'POST' then
      LClient.Post(LURL, LBody, LResponse)
    else
      LClient.Get(LURL, LResponse);
    AStatus := LClient.ResponseCode;
    FLastHeaders := LClient.Response.RawHeaders.Text;
    Result := LResponse.DataString;
  finally
    LResponse.Free;
    LBody.Free;
    LClient.Free;
  end;
end;

function TMARSEndToEndTest.Login(const AUserName: string): string;
var
  LStatus: Integer;
  LJSON: TJSONValue;
begin
  LJSON := TJSONObject.ParseJSONValue(Call('POST', 'token', LStatus
    , 'username=' + AUserName + '&password=secret', TMediaType.APPLICATION_FORM_URLENCODED_TYPE));
  try
    Assert.AreEqual(200, LStatus, 'login');
    Result := (LJSON as TJSONObject).ReadStringValue('Token');
    Assert.IsNotEmpty(Result, 'a token');
  finally
    LJSON.Free;
  end;
end;

procedure TMARSEndToEndTest.RecordBodyAndResult;
var
  LStatus: Integer;
  LJSON: TJSONValue;
  LResult: TJSONObject;
begin
  LJSON := TJSONObject.ParseJSONValue(Call('POST', 'e2e/record', LStatus
    , '{"Name":"pen","Count":3,"Price":1.5,"Active":true,"Tags":["a","b"]}', TMediaType.APPLICATION_JSON));
  try
    Assert.AreEqual(200, LStatus);
    LResult := LJSON as TJSONObject;
    Assert.AreEqual('PEN', LResult.ReadStringValue('Name'));
    Assert.AreEqual(4, LResult.ReadIntegerValue('Count'));
    Assert.AreEqual(1.5, LResult.ReadDoubleValue('Price'), 0.0001);
    Assert.IsTrue(LResult.ReadBoolValue('Active'));
    Assert.AreEqual(2, (LResult.GetValue('Tags') as TJSONArray).Count);
    Assert.AreEqual('b', (LResult.GetValue('Tags') as TJSONArray).Items[1].Value);
  finally
    LJSON.Free;
  end;
end;

procedure TMARSEndToEndTest.ArrayOfRecordsBodyAndResult;
var
  LStatus: Integer;
  LJSON: TJSONValue;
  LArray: TJSONArray;
begin
  LJSON := TJSONObject.ParseJSONValue(Call('POST', 'e2e/records', LStatus
    , '[{"Name":"a","Count":7},{"Name":"b","Count":7},{"Name":"c","Count":7}]', TMediaType.APPLICATION_JSON));
  try
    Assert.AreEqual(200, LStatus);
    LArray := LJSON as TJSONArray;
    Assert.AreEqual(3, LArray.Count);
    Assert.AreEqual('c', (LArray.Items[2] as TJSONObject).ReadStringValue('Name'));
    Assert.AreEqual(2, (LArray.Items[2] as TJSONObject).ReadIntegerValue('Count'));
  finally
    LJSON.Free;
  end;
end;

procedure TMARSEndToEndTest.ObjectBodyAndResult;
var
  LStatus: Integer;
  LJSON: TJSONValue;
begin
  LJSON := TJSONObject.ParseJSONValue(Call('POST', 'e2e/person', LStatus
    , '{"Name":"ann","Age":30}', TMediaType.APPLICATION_JSON));
  try
    Assert.AreEqual(200, LStatus);
    Assert.AreEqual('ANN', (LJSON as TJSONObject).ReadStringValue('Name'));
    Assert.AreEqual(31, (LJSON as TJSONObject).ReadIntegerValue('Age'));
  finally
    LJSON.Free;
  end;
end;

procedure TMARSEndToEndTest.ObjectListResult;
var
  LStatus: Integer;
  LJSON: TJSONValue;
  LArray: TJSONArray;
begin
  LJSON := TJSONObject.ParseJSONValue(Call('GET', 'e2e/people', LStatus));
  try
    Assert.AreEqual(200, LStatus);
    LArray := LJSON as TJSONArray;
    Assert.AreEqual(2, LArray.Count);
    Assert.AreEqual('Bob', (LArray.Items[1] as TJSONObject).ReadStringValue('Name'));
    Assert.AreEqual(40, (LArray.Items[1] as TJSONObject).ReadIntegerValue('Age'));
  finally
    LJSON.Free;
  end;
end;

procedure TMARSEndToEndTest.JSONObjectResult;
var
  LStatus: Integer;
  LJSON: TJSONValue;
begin
  LJSON := TJSONObject.ParseJSONValue(Call('GET', 'e2e/json', LStatus));
  try
    Assert.AreEqual(200, LStatus);
    Assert.AreEqual(42, (LJSON as TJSONObject).ReadIntegerValue('answer'));
    Assert.AreEqual(CYRILLIC, (LJSON as TJSONObject).ReadStringValue('text'));
  finally
    LJSON.Free;
  end;
end;

{$IF Defined(FPC) or Defined(MARS_HTTP_SSE)}
procedure TMARSEndToEndTest.ServerSentEvents;
var
  LStatus: Integer;
begin
  Assert.AreEqual(
      'event: tick' + sLineBreak + 'data: 1' + sLineBreak + sLineBreak
    + 'event: tick' + sLineBreak + 'data: 2' + sLineBreak + sLineBreak
    + 'event: tick' + sLineBreak + 'data: 3' + sLineBreak + sLineBreak
    + 'id: 7' + sLineBreak + 'data: ' + CYRILLIC + sLineBreak + sLineBreak
    , Call('GET', 'e2e/events', LStatus));
  Assert.AreEqual(200, LStatus);
  Call('GET', 'e2e/context', LStatus);
  Assert.AreEqual(200, LStatus, 'the server still answers');
end;
{$IFEND}

procedure TMARSEndToEndTest.MultipartFormData;
var
  LClient: TIdHTTP;
  LForm: TIdMultiPartFormDataStream;
  LFile: TBytesStream;
  LResponse: TStringStream;
begin
  LClient := TIdHTTP.Create(nil);
  LForm := TIdMultiPartFormDataStream.Create;
  LFile := TBytesStream.Create(UploadContent);
  LResponse := TStringStream.Create('', TEncoding.UTF8);
  try
    LForm.AddFormField('name', CYRILLIC, 'utf-8').ContentTransfer := '8bit';
    LForm.AddFormField('doc', 'application/octet-stream', '', LFile, 'a b.bin');
    LClient.HTTPOptions := LClient.HTTPOptions + [hoNoProtocolErrorException, hoWantProtocolErrorContent];
    LClient.Post(Format('http://localhost:%d/rest/default/e2e/upload', [PORT]), LForm, LResponse);
    Assert.AreEqual(200, LClient.ResponseCode, LResponse.DataString);
    Assert.AreEqual('name=' + CYRILLIC + '|doc:a b.bin:application/octet-stream:True|', LResponse.DataString);
  finally
    LResponse.Free;
    LFile.Free;
    LForm.Free;
    LClient.Free;
  end;
end;

{$IF Defined(FPC) or Defined(MARS_HTTP_SSE)}
procedure TMARSEndToEndTest.ServerSentEventsKeepAlive;
var
  LStatus: Integer;
  LContent: string;
begin
  LContent := Call('GET', 'e2e/events/idle', LStatus);
  Assert.AreEqual(200, LStatus);
  Assert.StartsWith('data: a' + sLineBreak + sLineBreak + ':keepalive' + sLineBreak + sLineBreak, LContent
    , 'a :keepalive after 100 ms without events');
  // a :keepalive may follow the last event, when the stream closes more than 100 ms after it (a busy machine)
  while LContent.EndsWith(':keepalive' + sLineBreak + sLineBreak) do
    LContent := LContent.Substring(0, LContent.Length - Length(':keepalive' + sLineBreak + sLineBreak));
  Assert.EndsWith(sLineBreak + sLineBreak + 'data: second' + sLineBreak + sLineBreak, LContent);
end;
{$IFEND}

{$IF Defined(FPC) or Defined(MARS_HTTP_SSE)}
// the client side: TMARSClientResourceSSE (THTTPEventSource under Delphi, MARS.Client.HttpSse.FPHttp under FPC)
procedure TMARSEndToEndTest.ServerSentEventsClient;
var
  LClient: TMARSHttpClient;
  LApplication: TMARSClientApplication;
  LSSE: TMARSClientResourceSSE;
  LLock: TCriticalSection;
  LDone: TEvent;
  LReceived: string;
begin
  LLock := TCriticalSection.Create;
  LDone := TEvent.Create(nil, True, False, '');
  LClient := TMARSHttpClient.Create(nil);
  LApplication := TMARSClientApplication.Create(nil);
  LSSE := TMARSClientResourceSSE.Create(nil);
  try
    LClient.MARSEngineURL := Format('http://localhost:%d/rest', [PORT]);
    LApplication.Client := LClient;
    LApplication.AppName := 'default';
    LSSE.Application := LApplication;
    LSSE.Resource := 'e2e/events';
    LSSE.RetryTimeout := 60000; // the server ends the stream: no reconnection during the test
    LReceived := '';
    LSSE.MessageCallback :=
      procedure (ASender: TMARSClientResourceSSE)
      var
        LEvent: THTTPEvent;
      begin
        repeat
          LEvent := ASender.GetEvent;
          if not Assigned(LEvent) then
            Break;
          try
            LLock.Enter;
            try
              LReceived := LReceived + LEvent.Event + ':' + LEvent.ID + ':' + LEvent.Data.Text.TrimRight + '|';
            finally
              LLock.Leave;
            end;
            if LEvent.ID = '7' then
              LDone.SetEvent;
          finally
            LEvent.Free;
          end;
        until False;
      end;

    LSSE.Open;
    Assert.IsTrue(LDone.WaitFor(10000) = TWaitResult.wrSignaled, 'the last event: ' + LReceived);
    LLock.Enter;
    try
      Assert.AreEqual('tick::1|tick::2|tick::3|:7:' + CYRILLIC + '|', LReceived);
    finally
      LLock.Leave;
    end;
    Assert.AreEqual('7', LSSE.LastEventID);
    LSSE.Close;
    Assert.IsFalse(LSSE.Active);
  finally
    LSSE.Free;
    LApplication.Free;
    LClient.Free;
    LDone.Free;
    LLock.Free;
  end;
end;
{$IFEND}

procedure TMARSEndToEndTest.XMLBodyAndResult;
var
  LStatus: Integer;
  LContent: string;
begin
  LContent := Call('POST', 'e2e/xml', LStatus, '<?xml version="1.0" encoding="UTF-8"?><root>' + CYRILLIC + '</root>'
    , TMediaType.APPLICATION_XML);
  Assert.AreEqual(200, LStatus, LContent);
  Assert.Contains(LContent, '<answer>' + CYRILLIC + '!</answer>');
end;

procedure TMARSEndToEndTest.StreamResult;
var
  LClient: TIdHTTP;
  LResponse: TBytesStream;
begin
  LClient := TIdHTTP.Create(nil);
  LResponse := TBytesStream.Create;
  try
    LClient.Get(Format('http://localhost:%d/rest/default/e2e/stream', [PORT]), LResponse);
    Assert.AreEqual(200, LClient.ResponseCode);
    Assert.AreEqual(TMediaType.APPLICATION_OCTET_STREAM, LClient.Response.ContentType);
    Assert.AreEqual(Int64(Length(BYTES_CONTENT)), LResponse.Size);
    Assert.AreEqual(255, Integer(LResponse.Bytes[4]));
    Assert.AreEqual(128, Integer(LResponse.Bytes[3]));
  finally
    LResponse.Free;
    LClient.Free;
  end;
end;

procedure TMARSEndToEndTest.PathQueryHeaderAndCookieParams;
var
  LStatus: Integer;
begin
  Assert.AreEqual('12|hi there|5|True|probe|yum'
    , Call('GET', 'e2e/params/12?q=hi%20there&n=5&flag=true', LStatus, '', ''
      , ['X-Probe: probe', 'Cookie: c=yum']));
  Assert.AreEqual(200, LStatus);
  // missing optional values: the defaults of their types
  Assert.AreEqual('7||0|False||', Call('GET', 'e2e/params/7', LStatus));
  // a path parameter that is not a number
  Call('GET', 'e2e/params/abc', LStatus);
  Assert.AreEqual(400, LStatus, 'not a number');
end;

procedure TMARSEndToEndTest.FormParams;
var
  LStatus: Integer;
begin
  Assert.AreEqual('x y|42', Call('POST', 'e2e/form', LStatus, 'a=x+y&b=21'
    , TMediaType.APPLICATION_FORM_URLENCODED_TYPE));
  Assert.AreEqual(200, LStatus);
end;

procedure TMARSEndToEndTest.FormParamsRecord;
var
  LStatus: Integer;
begin
  Assert.AreEqual('x y|6|1.5|True', Call('POST', 'e2e/formrecord', LStatus, 'Name=x+y&Count=3&Price=1.5&Active=true'
    , TMediaType.APPLICATION_FORM_URLENCODED_TYPE));
  Assert.AreEqual(200, LStatus);
end;

procedure TMARSEndToEndTest.FormParamsRecordWithFile;
var
  LClient: TIdHTTP;
  LForm: TIdMultiPartFormDataStream;
  LFile: TBytesStream;
  LResponse: TStringStream;
begin
  LClient := TIdHTTP.Create(nil);
  LForm := TIdMultiPartFormDataStream.Create;
  LFile := TBytesStream.Create(UploadContent);
  LResponse := TStringStream.Create('', TEncoding.UTF8);
  try
    LForm.AddFormField('name', CYRILLIC, 'utf-8').ContentTransfer := '8bit';
    LForm.AddFormField('doc', 'application/octet-stream', '', LFile, 'a b.bin');
    LClient.HTTPOptions := LClient.HTTPOptions + [hoNoProtocolErrorException, hoWantProtocolErrorContent];
    LClient.Post(Format('http://localhost:%d/rest/default/e2e/uploadrecord', [PORT]), LForm, LResponse);
    Assert.AreEqual(200, LClient.ResponseCode, LResponse.DataString);
    Assert.AreEqual(CYRILLIC + '|doc:a b.bin:application/octet-stream:True', LResponse.DataString);
  finally
    LResponse.Free;
    LFile.Free;
    LForm.Free;
    LClient.Free;
  end;
end;

procedure TMARSEndToEndTest.ResponseInjection;
var
  LStatus: Integer;
begin
  Assert.AreEqual('created', Call('GET', 'e2e/response', LStatus));
  Assert.AreEqual(201, LStatus, 'the status set by the method');
  Assert.Contains(FLastHeaders, 'X-E2E: set', 'a header set by the method');
  Assert.Contains(FLastHeaders, 'e2e=v', 'a cookie set by the method');
end;

procedure TMARSEndToEndTest.EngineAndApplicationParams;
var
  LStatus: Integer;
begin
  Assert.AreEqual('engine-probe|42|engine-probe|hello|42|hello', Call('GET', 'e2e/config', LStatus));
  Assert.AreEqual(200, LStatus);
end;

procedure TMARSEndToEndTest.ContextInjection;
var
  LStatus: Integer;
begin
  Assert.AreEqual('EndToEndTestEngine|DefaultApp|e2e|GET|Context|hello|False'
    , Call('GET', 'e2e/context', LStatus));
  Assert.AreEqual(200, LStatus);
  Assert.AreEqual('EndToEndTestEngine|DefaultApp|e2e|GET|Context|hello|True'
    , Call('GET', 'e2e/context', LStatus, '', '', ['Authorization: Bearer ' + Login('ann')]), 'with a token');
end;

procedure TMARSEndToEndTest.RolesAllowedWithoutToken;
var
  LStatus: Integer;
begin
  Call('GET', 'e2e/admin', LStatus);
  Assert.AreEqual(401, LStatus);
  Call('GET', 'e2e/admin', LStatus, '', '', ['Authorization: Bearer not-a-token']);
  Assert.AreEqual(401, LStatus, 'a token that is not valid');
end;

procedure TMARSEndToEndTest.RolesAllowedWithAnotherRole;
var
  LStatus: Integer;
begin
  Call('GET', 'e2e/admin', LStatus, '', '', ['Authorization: Bearer ' + Login('ann')]);
  Assert.AreEqual(403, LStatus);
end;

procedure TMARSEndToEndTest.RolesAllowedWithTheRole;
var
  LStatus: Integer;
begin
  Assert.AreEqual('admin', Call('GET', 'e2e/admin', LStatus, '', '', ['Authorization: Bearer ' + Login('admin')]));
  Assert.AreEqual(200, LStatus);
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSEndToEndTest);
  {$IFNDEF FPC}TDUnitX.RegisterTestFixture(TMARSEndToEndNativeTest);{$ENDIF}
  MARSRegister(TE2EResource);
  MARSRegister(TE2ETokenResource);
  MARSRegister(TE2EColdResource);
  MARSRegister(TE2EMustacheResource);

end.
