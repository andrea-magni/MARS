unit Tests.MCP;

{$I MARS.inc}

interface

uses
  System.Classes, System.SysUtils, System.Rtti, System.TypInfo, System.DateUtils
, DUnitX.TestFramework
{$IFDEF MARS_FIREDAC}
, Data.DB, FireDAC.Comp.Client, MARS.MCP.Data
{$ELSE}{$IFDEF FPC}
, Data.DB, Data.BufDataset, MARS.MCP.Data
{$ENDIF}{$ENDIF}
, System.JSON, MARS.Core.JSON
, MARS.Core.Engine.Interfaces
, MARS.Core.RequestAndResponse.Interfaces
, MARS.MCP, MARS.MCP.Attributes, MARS.MCP.Stdio
, Mock.IMARSResponse
;

{$I MARS.FPC.RTTI.inc}

type
  TTestEnum = (teOne, teTwo, teThree);

  TTestRec = record
    id: Integer;
    name: string;
  end;

  TSumRec = record
    a: Double;
    b: Double;
    total: Double;
  end;

  // host object for pure dispatcher tests (not a MARS resource)
  TTestToolHost = class
  public
    [MCPTool('say_hello', 'Greets someone')]
    function SayHello([MCPParam('name', 'who to greet')] const AName: string): string;

    [MCPTool('Named by method')]
    function MethodNamed: string;

    [MCPTool('dup', 'first')]
    function Dup1: string;
    [MCPTool('dup', 'second')]
    function Dup2: string;

    [MCPTool('add_numbers', 'Adds two numbers')]
    function AddNumbers(const A: Double; const B: Double): TSumRec;

    [MCPTool('kitchen', 'Exercises all argument types')]
    function Kitchen(
      [MCPParam('renamed', 'a string')] const S: string;
      const I: Integer; const D: Double; const B: Boolean;
      const E: TTestEnum; const W: TDateTime; const R: TTestRec;
      const A: TArray<Integer>): string;

    [MCPTool('pick', 'Single enum argument')]
    function Pick(const E: TTestEnum): string;

    [MCPTool('optional_args', 'Required name plus optional arguments with defaults')]
    function OptionalArgs(const N: string;
      [MCPDefault('3')] const I: Integer;
      [MCPParam('loud', 'shout'), MCPDefault('true')] const B: Boolean;
      [MCPDefault('"teTwo"')] const E: TTestEnum): string;

    [MCPTool('boom', 'Always fails')]
    procedure Boom;

    procedure NotATool;
  end;

  // a virtual tool, overridden without attributes: the call runs the override
  TVirtualToolHost = class
  public
    [MCPTool('who', 'Names the class that answers')]
    function Who: string; virtual;
  end;

  TOverridingToolHost = class(TVirtualToolHost)
  public
    function Who: string; override;
  end;

  [TestFixture('MCP.Stdio')]
  TMCPStdioFixture = class
  public
    [Test]
    procedure SessionOverStreams;
  end;

  [TestFixture('MCP.Dispatcher')]
  TMCPDispatcherFixture = class
  private
    FHost: TTestToolHost;
    FDispatcher: TMCPDispatcher;
  protected
    function ParseAndHandle(const AJSON: string): TJSONObject;
    function ToolsListResponse: TJSONObject;
    function FindToolJSON(const AToolsResponse: TJSONObject; const AName: string): TJSONObject;
    procedure AssertErrorCode(const AResponse: TJSONObject; const ACode: Integer);
  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;

    // discovery
    [Test] procedure ToolDiscovery_NameFromAttribute;
    [Test] procedure ToolDiscovery_NameFallsBackToMethodName;
    [Test] procedure ToolDiscovery_DuplicateNameSkipped;
    [Test] procedure ToolDiscovery_NonAnnotatedMethodExcluded;

    // schema
    [Test] procedure Schema_PrimitiveTypes;
    [Test] procedure Schema_EnumAsStringWithValues;
    [Test] procedure Schema_DateTimeAsDateTimeString;
    [Test] procedure Schema_RecordRecursive;
    [Test] procedure Schema_DynArrayWithItems;
    [Test] procedure Schema_MCPParamRenameAndDescription;
    [Test] procedure Schema_RequiredContainsAllParams;
    [Test] procedure Schema_MCPDefault_NotRequiredAndAdvertised;

    // protocol
    [Test] procedure Initialize_DefaultProtocolVersion;
    [Test] procedure Initialize_NegotiatesRequestedVersion;
    [Test] procedure Initialize_ServerInfoAndInstructions;
    [Test] procedure Initialize_ToolOnlyHost_NoResourceOrPromptCapabilities;
    [Test] procedure Ping_ReturnsEmptyObject;
    [Test] procedure UnknownMethod_MethodNotFound;
    [Test] procedure Notification_ReturnsNil;
    [Test] procedure IdEcho_Numeric;
    [Test] procedure IdEcho_String;
    [Test] procedure NilMessage_ParseError;
    [Test] procedure NonObjectMessage_InvalidRequest;
    [Test] procedure MethodMissingWithId_InvalidRequest;

    // tools/call
    [Test] procedure ToolsCall_StringResult_TextContent;
    [Test] procedure ToolsCall_VirtualToolRunsOverride;
    [Test] procedure ToolsCall_RecordResult_StructuredContent;
    [Test] procedure ToolsCall_CoercesAllArgumentTypes;
    [Test] procedure ToolsCall_MissingArgument_InvalidParams;
    [Test] procedure ToolsCall_MissingOptionalArguments_UseDefaults;
    [Test] procedure ToolsCall_GivenOptionalArguments_OverrideDefaults;
    [Test] procedure ToolsCall_NullOptionalArgument_UsesDefault;
    [Test] procedure ToolsCall_MissingRequiredWithOptionals_InvalidParams;
    [Test] procedure ToolsCall_InvalidEnumArgument_InvalidParams;
    [Test] procedure ToolsCall_ArgumentsNotAnObject_InvalidParams;
    [Test] procedure ToolsCall_UnknownTool_InvalidParams;
    [Test] procedure ToolsCall_ToolException_IsErrorResultNotJsonRpcError;

    // caching
    [Test] procedure ToolCache_SharedAcrossDispatchers;

    // filtering
    [Test] procedure ToolFilter_HidesToolsFromList;
    [Test] procedure ToolFilter_BlockedCallAnswersUnknownTool;
  end;

  // host for resources/prompts tests (kept separate from TTestToolHost so the
  // conditional capabilities in initialize can be verified on both)
  TResourcePromptHost = class
  public
    [MCPResource('info://greeting', 'A static text resource')]
    function Greeting: string;

    [MCPResource('data://config', 'config', 'Configuration as a record')]
    function Config: TTestRec;

    // template placeholders bind to the exposed parameter names:
    // rename Delphi-convention names with [MCPParam]
    [MCPResource('items://{id}/name', 'Item name by numeric id')]
    function ItemName([MCPParam('id', 'Item id')] const AId: Integer): string;

    [MCPPrompt('review', 'Guided review of a topic')]
    function ReviewPrompt(
      [MCPParam('topic', 'What to review')] const ATopic: string): string;
  end;

  [TestFixture('MCP.ResourcesPrompts')]
  TMCPResourcesPromptsFixture = class
  private
    FHost: TResourcePromptHost;
    FDispatcher: TMCPDispatcher;
  protected
    function ParseAndHandle(const AJSON: string): TJSONObject;
    procedure AssertErrorCode(const AResponse: TJSONObject; const ACode: Integer);
  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;

    [Test] procedure Initialize_CapabilitiesIncludeResourcesAndPrompts;
    [Test] procedure ResourcesList_StaticOnly_WithMimeTypes;
    [Test] procedure TemplatesList_TemplatesOnly;
    [Test] procedure Read_StaticText;
    [Test] procedure Read_RecordAsJSON;
    [Test] procedure Read_TemplateWithCoercion;
    [Test] procedure Read_UnknownURI_ResourceNotFound;
    [Test] procedure Read_TemplateTypeMismatch_ResourceNotFound;
    [Test] procedure PromptsList_WithArguments;
    [Test] procedure PromptsGet_TextMessage;
    [Test] procedure PromptsGet_MissingArgument_InvalidParams;
    [Test] procedure PromptsGet_Unknown_InvalidParams;
    [Test] procedure MethodFilter_HidesResourcesAndPrompts;

    // the 2026-07-28 revision: no handshake, the version in params._meta
    [Test] procedure Modern_Discover;
    [Test] procedure Modern_ResultsCarryTypeCacheAndServer;
    [Test] procedure Modern_UnsupportedVersion;
    [Test] procedure Modern_ResourceNotFound_IsInvalidParams;
    [Test] procedure Modern_InitializeAndPingAreGone;
    [Test] procedure Legacy_ResultsUnchanged;
  end;

{$IF Defined(MARS_FIREDAC) or Defined(FPC)}
  // an in-memory dataset: FireDAC with Delphi, TBufDataset (fcl-db) with FPC
  TFDMemTable = {$IFDEF MARS_FIREDAC}FireDAC.Comp.Client.TFDMemTable{$ELSE}TBufDataset{$ENDIF};

  // host for TMCPDataDispatcher tests: owns the dataset returned by the tool
  TDataToolHost = class
  private
    FTable: TFDMemTable;
  public
    destructor Destroy; override;

    [MCPTool('sample_rows', 'Returns sample rows')]
    function SampleRows: TFDMemTable;

    [MCPResource('table://sample', 'Sample rows as a resource')]
    function SampleTable: TFDMemTable;
  end;

  [TestFixture('MCP.DataDispatcher')]
  TMCPDataDispatcherFixture = class
  private
    FHost: TDataToolHost;
    FDispatcher: TMCPDispatcher;
  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;

    [Test] procedure DataSetResult_RowsAndRowCountInStructuredContent;
    [Test] procedure DataSetResult_NotFreedByDispatcher;
    [Test] procedure DataSetResource_RowsAsJSONContents;
  end;
{$ENDIF}

  TMCPCall = record
    Handled: Boolean;
    Response: IMARSResponse;      // keeps the mock alive
    ResponseMock: TMARSResponseMock; // typed view for header assertions
  end;

  [TestFixture('MCP.Resource')]
  TMCPResourceFixture = class
  private
    FEngine: IMARSEngine;
  protected
    function MintToken(const AUserName: string; const ARoles: TArray<string>): string;
    function SendMCP(const AHttpMethod: string; const ABody: string = '';
      const AToken: string = ''; const APath: string = 'mcp';
      const AExtraHeaders: TMARSHeaders = nil): TMCPCall;
    // a 2026-07-28 request: the version in params._meta, mirrored in the headers
    function ModernBody(const AMethod: string; const AParams: string = ''): string;
    function ModernHeaders(const AMethod: string; const AName: string = ''): TMARSHeaders;
    function ErrorCode(const ACall: TMCPCall): Integer;
    function ParseContent(const ACall: TMCPCall): TJSONObject;
  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;

    [Test] procedure Post_Ping_Returns200Json;
    [Test] procedure Post_Initialize_ServerIdentityFromAttribute;
    [Test] procedure Post_ToolsList_ContainsRegisteredTools;
    [Test] procedure Post_ToolsCall_HappyPathWithStructuredContent;
    [Test] procedure Post_ToolException_Returns200IsError;
    [Test] procedure Post_Notification_Returns202EmptyBody;
    [Test] procedure Post_InvalidJSON_ReturnsParseError;
    [Test] procedure Get_Returns405AllowPost;
    [Test] procedure Delete_Returns405AllowPost;

    // per-tool authorization ([RolesAllowed] on tool methods)
    [Test] procedure Auth_ToolsList_NoToken_HidesRoleProtectedTool;
    [Test] procedure Auth_ToolsList_AdminToken_ShowsRoleProtectedTool;
    [Test] procedure Auth_SecretTool_NoToken_UnknownTool;
    [Test] procedure Auth_SecretTool_StandardRole_UnknownTool;
    [Test] procedure Auth_SecretTool_AdminRole_Succeeds;
    // [Authenticated]: any verified token
    [Test] procedure Auth_SignedTool_AnyToken;

    // endpoint-level authorization ([PermitAll] on the resource class)
    [Test] procedure Auth_SecuredEndpoint_NoToken_Returns403;
    [Test] procedure Auth_SecuredEndpoint_WithToken_Returns200;

    // resources and prompts through the engine
    [Test] procedure Post_ResourcesRead_Works;
    [Test] procedure Post_PromptsGet_Works;
    [Test] procedure Auth_Resource_HiddenWithoutAdminRole;
    [Test] procedure Auth_Resource_ReadableWithAdminRole;

    // the 2026-07-28 revision over HTTP: mirrored headers, 400 and 404
    [Test] procedure Modern_ToolsCall_Works;
    [Test] procedure Modern_HeaderMismatch_Returns400;
    [Test] procedure Modern_UnsupportedVersion_Returns400;
    [Test] procedure Modern_UnknownMethod_Returns404;
    [Test] procedure Legacy_UnknownMethod_Returns200;
  end;

  [TestFixture('MCP.OAuth')]
  TMCPOAuthFixture = class
  private
    FEngine: IMARSEngine;
  protected
    function SendRaw(const AHttpMethod, APath, AContentType, ABody: string;
      const AToken: string = ''): TMCPCall;
    function ParseContent(const ACall: TMCPCall): TJSONObject;
    function RegisterTestClient(const ARedirectURI: string): string; // returns client_id
    function AuthorizeAndGetCode(const AClientId, ARedirectURI, ACodeChallenge,
      APassword: string): string; // returns code ('' when no redirect happened)
  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;

    [Test] procedure WellKnown_OpenIDConfiguration_ServedAsAlias;
    [Test] procedure WellKnown_UnknownDocument_Returns404;
    [Test] procedure Unauthenticated_Returns401WithResourceMetadata;
    [Test] procedure StaticJWT_StillWorks;
    [Test] procedure FullFlow_RegisterAuthorizeTokenCall;
    // expires_in is the duration of the token, whichever parameter sets it
    [Test] procedure ExpiresIn_FollowsDurationInSeconds;
    [Test] procedure WrongVerifier_InvalidGrant;
    [Test] procedure WithoutPKCE_Refused;
    [Test] procedure WrongPassword_ReRendersLoginPage;
    [Test] procedure RefreshToken_RotatesAndWorks;
    // a refresh does not move the expiration of the refresh token
    [Test] procedure RefreshToken_KeepsItsExpiration;
    // MaxClients: unused old registrations make room, then /register answers 429
    [Test] procedure Register_LimitOfClients;
    [Test] procedure Persistence_ClientsSurviveRestart;
    [Test] procedure AuthorizePage_DefaultContainsMARSFooter;
    [Test] procedure AuthorizePage_TemplateFileOverride;
    [Test] procedure BaseURL_SchemeOfTheConnection;
  end;

  // host for MCP Apps tests: tools linked to a ui:// resource, generic _meta
  TAppHost = class
  public
    [MCPTool('show_chart', 'Shows the chart'), MCPToolUI('ui://charts/view.html')]
    function ShowChart: TSumRec;

    [MCPTool('refresh_chart', 'Refreshes the chart (view only)'), MCPToolUI('ui://charts/view.html', 'app')]
    function RefreshChart: TSumRec;

    [MCPTool('plain_tool', 'A tool without UI')]
    function PlainTool: string;

    [MCPTool('tagged_tool', 'Generic metadata merged with the UI link')
    , MCPMeta('{"custom":{"a":1},"ui":{"visibility":["model"]}}')
    , MCPToolUI('ui://charts/view.html')]
    function TaggedTool: string;

    [MCPAppResource('ui://charts/view.html', 'chart_view', 'Interactive chart')
    , MCPAppCSP('https://api.example.com', 'https://cdn.jsdelivr.net, https://*.cloudflare.com')
    , MCPAppBorder(True)
    , MCPMeta('{"ui":{"permissions":{"clipboardWrite":{}}}}')]
    function ChartView: string;

    [MCPResource('info://plain', 'A plain resource')]
    function PlainResource: string;
  end;

  // invalid MCP Apps declarations: the dispatcher refuses them when scanning
  TBadAppURIHost = class
  public
    [MCPAppResource('https://example.com/view.html', 'Not a ui:// URI')]
    function View: string;
  end;

  TBadVisibilityHost = class
  public
    [MCPTool('t', 'Bad visibility'), MCPToolUI('ui://v', 'model,everyone')]
    function T: string;
  end;

  TBadMetaHost = class
  public
    [MCPTool('t', 'Bad meta'), MCPMeta('[1,2]')]
    function T: string;
  end;

  [TestFixture('MCP.Apps')]
  TMCPAppsFixture = class
  private
    FHost: TAppHost;
    FDispatcher: TMCPDispatcher;
  protected
    function ParseAndHandle(const AJSON: string): TJSONObject;
    function ToolMeta(const AToolsResponse: TJSONObject; const AName: string): TJSONObject;
  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;

    [Test] procedure ToolsList_ResourceUriAndLegacyKey;
    [Test] procedure ToolsList_AppOnlyVisibility;
    [Test] procedure ToolsList_NoMetaWithoutAttributes;
    [Test] procedure ToolsList_MetaMergedWithUIAttributes;
    [Test] procedure ResourcesList_AppResourceMeta;
    [Test] procedure ResourcesRead_AppResourceContents;
    [Test] procedure ResourcesRead_NoMetaWithoutAttributes;
    [Test] procedure ToolsCall_StructuredContentForTheView;
    [Test] procedure InvalidDeclarationsRefused;
  end;

implementation

uses
  System.NetEncoding, System.IOUtils, System.Generics.Collections
, MARS.Core.Engine
, MARS.Core.Activation
, MARS.Core.MessageBodyReaders, MARS.Core.MessageBodyWriters
, MARS.Core.Token, MARS.Utils.JWT
, MARS.MCP.OAuth
{$IF Defined(MSWINDOWS) or Defined(LINUX) or Defined(FPC)}
, MARS.mORMotJWT.Token
{$ELSE}
, MARS.JOSEJWT.Token
{$IFEND}
, Mock.IMARSRequest
, Tests.MCP.Resources
;

// True when an item of AItems has AField equal to AValue (or starting with it,
// when APrefix): checks the parsed values, ToJSON escapes '/' as '\/'
function HasItemValue(const AItems: TJSONArray; const AField, AValue: string;
  const APrefix: Boolean = False): Boolean;
var
  LItem: TJSONValue;
  LValue: string;
begin
  Result := False;
  if not Assigned(AItems) then
    Exit;
  for LItem in AItems do
    if LItem.TryGetValue<string>(AField, LValue)
      and ((LValue = AValue) or (APrefix and LValue.StartsWith(AValue)))
    then
      Exit(True);
end;

{ TTestToolHost }

function TVirtualToolHost.Who: string;
begin
  Result := 'base';
end;

function TOverridingToolHost.Who: string;
begin
  Result := 'override';
end;

function TTestToolHost.SayHello(const AName: string): string;
begin
  Result := 'Hello, ' + AName + '!';
end;

function TTestToolHost.MethodNamed: string;
begin
  Result := 'named by method';
end;

function TTestToolHost.Dup1: string;
begin
  Result := 'first';
end;

function TTestToolHost.Dup2: string;
begin
  Result := 'second';
end;

function TTestToolHost.AddNumbers(const A, B: Double): TSumRec;
begin
  Result.a := A;
  Result.b := B;
  Result.total := A + B;
end;

function TTestToolHost.Kitchen(const S: string; const I: Integer;
  const D: Double; const B: Boolean; const E: TTestEnum; const W: TDateTime;
  const R: TTestRec; const A: TArray<Integer>): string;
var
  LSum: Integer;
  LItem: Integer;
begin
  LSum := 0;
  for LItem in A do
    LSum := LSum + LItem;

  Result := S
    + '|' + I.ToString
    + '|' + FloatToStr(D, TFormatSettings.Invariant)
    + '|' + BoolToStr(B, True)
    + '|' + GetEnumName(TypeInfo(TTestEnum), Ord(E))
    + '|' + FormatDateTime('yyyy-mm-dd hh:nn', W)
    + '|' + R.id.ToString + ':' + R.name
    + '|' + Length(A).ToString + ':' + LSum.ToString;
end;

function TTestToolHost.OptionalArgs(const N: string; const I: Integer;
  const B: Boolean; const E: TTestEnum): string;
begin
  Result := Format('%s|%d|%s|%s', [N, I, BoolToStr(B, True), GetEnumName(TypeInfo(TTestEnum), Ord(E))]);
end;

function TTestToolHost.Pick(const E: TTestEnum): string;
begin
  Result := GetEnumName(TypeInfo(TTestEnum), Ord(E));
end;

procedure TTestToolHost.Boom;
begin
  raise Exception.Create('kaboom');
end;

procedure TTestToolHost.NotATool;
begin
end;

{ TMCPDispatcherFixture }

procedure TMCPDispatcherFixture.Setup;
begin
  FHost := TTestToolHost.Create;
  FDispatcher := TMCPDispatcher.Create(FHost, 'TestServer', '2.3.4', 'disp instructions');
end;

procedure TMCPDispatcherFixture.Teardown;
begin
  FreeAndNil(FDispatcher);
  FreeAndNil(FHost);
end;

function TMCPDispatcherFixture.ParseAndHandle(const AJSON: string): TJSONObject;
var
  LMessage: TJSONValue;
begin
  LMessage := TJSONObject.ParseJSONValue(AJSON);
  try
    Result := FDispatcher.HandleMessage(LMessage);
  finally
    LMessage.Free;
  end;
end;

function TMCPDispatcherFixture.ToolsListResponse: TJSONObject;
begin
  Result := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"tools/list"}');
end;

function TMCPDispatcherFixture.FindToolJSON(const AToolsResponse: TJSONObject;
  const AName: string): TJSONObject;
var
  LTools: TJSONArray;
  LTool: TJSONValue;
begin
  Result := nil;
  Assert.IsTrue(AToolsResponse.TryGetValue<TJSONArray>('result.tools', LTools), 'result.tools missing');
  for LTool in LTools do
    if (LTool as TJSONObject).ReadStringValue('name') = AName then
      Exit(TJSONObject(LTool));
end;

procedure TMCPDispatcherFixture.AssertErrorCode(const AResponse: TJSONObject;
  const ACode: Integer);
var
  LCode: Integer;
begin
  Assert.IsNotNull(AResponse, 'response expected');
  Assert.IsTrue(AResponse.TryGetValue<Integer>('error.code', LCode), 'error.code missing: ' + AResponse.ToJSON);
  Assert.AreEqual(ACode, LCode);
end;

procedure TMCPDispatcherFixture.ToolDiscovery_NameFromAttribute;
var
  LResponse: TJSONObject;
begin
  LResponse := ToolsListResponse;
  try
    Assert.IsNotNull(FindToolJSON(LResponse, 'say_hello'));
    Assert.IsNull(FindToolJSON(LResponse, 'SayHello'));
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolDiscovery_NameFallsBackToMethodName;
var
  LResponse: TJSONObject;
  LTool: TJSONObject;
begin
  LResponse := ToolsListResponse;
  try
    LTool := FindToolJSON(LResponse, 'MethodNamed');
    Assert.IsNotNull(LTool);
    Assert.AreEqual('Named by method', LTool.ReadStringValue('description'));
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolDiscovery_DuplicateNameSkipped;
var
  LResponse: TJSONObject;
  LTools: TJSONArray;
  LCount: Integer;
  LTool: TJSONValue;
begin
  LResponse := ToolsListResponse;
  try
    Assert.IsTrue(LResponse.TryGetValue<TJSONArray>('result.tools', LTools));

    LCount := 0;
    for LTool in LTools do
      if (LTool as TJSONObject).ReadStringValue('name') = 'dup' then
        Inc(LCount);
    Assert.AreEqual(1, LCount, 'duplicate tool name must be listed once');
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolDiscovery_NonAnnotatedMethodExcluded;
var
  LResponse: TJSONObject;
  LTools: TJSONArray;
begin
  LResponse := ToolsListResponse;
  try
    Assert.IsNull(FindToolJSON(LResponse, 'NotATool'));

    Assert.IsTrue(LResponse.TryGetValue<TJSONArray>('result.tools', LTools));
    Assert.AreEqual(8, LTools.Count); // say_hello, MethodNamed, dup, add_numbers, kitchen, pick, optional_args, boom
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Schema_PrimitiveTypes;
var
  LResponse: TJSONObject;
  LTool: TJSONObject;
  LValue: string;
begin
  LResponse := ToolsListResponse;
  try
    LTool := FindToolJSON(LResponse, 'kitchen');
    Assert.IsNotNull(LTool);
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.renamed.type', LValue));
    Assert.AreEqual('string', LValue);
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.I.type', LValue));
    Assert.AreEqual('integer', LValue);
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.D.type', LValue));
    Assert.AreEqual('number', LValue);
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.B.type', LValue));
    Assert.AreEqual('boolean', LValue);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Schema_EnumAsStringWithValues;
var
  LResponse: TJSONObject;
  LTool: TJSONObject;
  LValue: string;
  LEnum: TJSONArray;
begin
  LResponse := ToolsListResponse;
  try
    LTool := FindToolJSON(LResponse, 'kitchen');
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.E.type', LValue));
    Assert.AreEqual('string', LValue);

    Assert.IsTrue(LTool.TryGetValue<TJSONArray>('inputSchema.properties.E.enum', LEnum));
    Assert.AreEqual(3, LEnum.Count);
    Assert.Contains(LEnum.ToJSON, 'teTwo');
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Schema_DateTimeAsDateTimeString;
var
  LResponse: TJSONObject;
  LTool: TJSONObject;
  LValue: string;
begin
  LResponse := ToolsListResponse;
  try
    LTool := FindToolJSON(LResponse, 'kitchen');
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.W.type', LValue));
    Assert.AreEqual('string', LValue);
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.W.format', LValue));
    Assert.AreEqual('date-time', LValue);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Schema_RecordRecursive;
var
  LResponse: TJSONObject;
  LTool: TJSONObject;
  LValue: string;
  LRequired: TJSONArray;
begin
  LResponse := ToolsListResponse;
  try
    LTool := FindToolJSON(LResponse, 'kitchen');
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.R.type', LValue));
    Assert.AreEqual('object', LValue);
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.R.properties.id.type', LValue));
    Assert.AreEqual('integer', LValue);
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.R.properties.name.type', LValue));
    Assert.AreEqual('string', LValue);

    Assert.IsTrue(LTool.TryGetValue<TJSONArray>('inputSchema.properties.R.required', LRequired));
    Assert.AreEqual(2, LRequired.Count);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Schema_DynArrayWithItems;
var
  LResponse: TJSONObject;
  LTool: TJSONObject;
  LValue: string;
begin
  LResponse := ToolsListResponse;
  try
    LTool := FindToolJSON(LResponse, 'kitchen');
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.A.type', LValue));
    Assert.AreEqual('array', LValue);
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.A.items.type', LValue));
    Assert.AreEqual('integer', LValue);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Schema_MCPParamRenameAndDescription;
var
  LResponse: TJSONObject;
  LTool: TJSONObject;
  LValue: string;
  LDummy: TJSONValue;
begin
  LResponse := ToolsListResponse;
  try
    LTool := FindToolJSON(LResponse, 'kitchen');
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.renamed.description', LValue));
    Assert.AreEqual('a string', LValue);
    // original param name must not appear
    Assert.IsFalse(LTool.TryGetValue<TJSONValue>('inputSchema.properties.S', LDummy));
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Schema_RequiredContainsAllParams;
var
  LResponse: TJSONObject;
  LTool: TJSONObject;
  LRequired: TJSONArray;
begin
  LResponse := ToolsListResponse;
  try
    LTool := FindToolJSON(LResponse, 'kitchen');
    Assert.IsTrue(LTool.TryGetValue<TJSONArray>('inputSchema.required', LRequired));
    Assert.AreEqual(8, LRequired.Count);
    Assert.Contains(LRequired.ToJSON, 'renamed');
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Initialize_DefaultProtocolVersion;
var
  LResponse: TJSONObject;
  LVersion: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"1999-01-01"}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.protocolVersion', LVersion));
    Assert.AreEqual(MCP_PROTOCOL_VERSION, LVersion);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Initialize_NegotiatesRequestedVersion;
var
  LResponse: TJSONObject;
  LVersion: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26"}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.protocolVersion', LVersion));
    Assert.AreEqual('2025-03-26', LVersion);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Initialize_ServerInfoAndInstructions;
var
  LResponse: TJSONObject;
  LValue: string;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.serverInfo.name', LValue));
    Assert.AreEqual('TestServer', LValue);
    Assert.IsTrue(LResponse.TryGetValue<string>('result.serverInfo.version', LValue));
    Assert.AreEqual('2.3.4', LValue);
    Assert.IsTrue(LResponse.TryGetValue<string>('result.instructions', LValue));
    Assert.AreEqual('disp instructions', LValue);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Initialize_ToolOnlyHost_NoResourceOrPromptCapabilities;
var
  LResponse: TJSONObject;
  LDummy: TJSONValue;
begin
  // capabilities are declared only when the class actually offers them
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<TJSONValue>('result.capabilities.tools', LDummy));
    Assert.IsFalse(LResponse.TryGetValue<TJSONValue>('result.capabilities.resources', LDummy));
    Assert.IsFalse(LResponse.TryGetValue<TJSONValue>('result.capabilities.prompts', LDummy));
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Ping_ReturnsEmptyObject;
var
  LResponse: TJSONObject;
  LResult: TJSONObject;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"ping"}');
  try
    Assert.IsTrue(LResponse.TryGetValue<TJSONObject>('result', LResult));
    Assert.AreEqual(0, LResult.Count);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.UnknownMethod_MethodNotFound;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"completion/complete"}');
  try
    AssertErrorCode(LResponse, JSONRPC_METHOD_NOT_FOUND);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Notification_ReturnsNil;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","method":"notifications/initialized"}');
  Assert.IsNull(LResponse, 'notifications must not produce a response');
end;

procedure TMCPDispatcherFixture.IdEcho_Numeric;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":42,"method":"ping"}');
  try
    Assert.IsTrue(LResponse.GetValue('id') is TJSONNumber);
    Assert.AreEqual(42, TJSONNumber(LResponse.GetValue('id')).AsInt);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.IdEcho_String;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":"abc","method":"ping"}');
  try
    Assert.IsTrue(LResponse.GetValue('id') is TJSONString);
    Assert.AreEqual('abc', LResponse.GetValue('id').Value);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.NilMessage_ParseError;
var
  LResponse: TJSONObject;
begin
  LResponse := FDispatcher.HandleMessage(nil);
  try
    AssertErrorCode(LResponse, JSONRPC_PARSE_ERROR);
    Assert.IsTrue(LResponse.GetValue('id') is TJSONNull);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.NonObjectMessage_InvalidRequest;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle('[1,2,3]');
  try
    AssertErrorCode(LResponse, JSONRPC_INVALID_REQUEST);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.MethodMissingWithId_InvalidRequest;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":5}');
  try
    AssertErrorCode(LResponse, JSONRPC_INVALID_REQUEST);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_VirtualToolRunsOverride;
var
  LHost: TOverridingToolHost;
  LDispatcher: TMCPDispatcher;
  LRequest: TJSONValue;
  LResponse: TJSONObject;
  LText: string;
begin
  LHost := TOverridingToolHost.Create;
  try
    LDispatcher := TMCPDispatcher.Create(LHost, 'TestServer', '1.0', '');
    try
      LRequest := TJSONObject.ParseJSONValue(
        '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"who","arguments":{}}}');
      try
        LResponse := LDispatcher.HandleMessage(LRequest);
        try
          Assert.IsTrue(LResponse.TryGetValue<string>('result.content[0].text', LText));
          Assert.AreEqual('override', LText);
        finally
          LResponse.Free;
        end;
      finally
        LRequest.Free;
      end;
    finally
      LDispatcher.Free;
    end;
  finally
    LHost.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_StringResult_TextContent;
var
  LResponse: TJSONObject;
  LText: string;
  LDummy: TJSONValue;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"say_hello","arguments":{"name":"Andrea"}}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.content[0].text', LText));
    Assert.AreEqual('Hello, Andrea!', LText);

    Assert.IsFalse(LResponse.TryGetValue<TJSONValue>('result.structuredContent', LDummy),
      'plain string results have no structuredContent');
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_RecordResult_StructuredContent;
var
  LResponse: TJSONObject;
  LTotal: Double;
  LText: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"add_numbers","arguments":{"A":2,"B":3}}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<Double>('result.structuredContent.total', LTotal));
    Assert.AreEqual(Double(5.0), LTotal, 0.0001);

    Assert.IsTrue(LResponse.TryGetValue<string>('result.content[0].text', LText));
    Assert.Contains(LText, 'total');
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_CoercesAllArgumentTypes;
var
  LResponse: TJSONObject;
  LText: string;
  LExpectedW: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"kitchen","arguments":{'
    + '"renamed":"ciao","I":7,"D":2.5,"B":true,"E":"teTwo","W":"2026-07-28T15:30:00",'
    + '"R":{"id":42,"name":"mars"},"A":[1,2,3]}}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.content[0].text', LText), LResponse.ToJSON);

    // ISO8601ToDate treats timezone-less input as UTC and converts to local time:
    // compute the expected representation the same way to stay timezone-independent
    LExpectedW := FormatDateTime('yyyy-mm-dd hh:nn', ISO8601ToDate('2026-07-28T15:30:00', False));
    Assert.AreEqual('ciao|7|2.5|True|teTwo|' + LExpectedW + '|42:mars|3:6', LText);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.Schema_MCPDefault_NotRequiredAndAdvertised;
var
  LResponse: TJSONObject;
  LTool: TJSONObject;
  LRequired: TJSONArray;
  LInt: Integer;
  LBool: Boolean;
  LDescription: string;
  LEnum: string;
begin
  LResponse := ToolsListResponse;
  try
    LTool := FindToolJSON(LResponse, 'optional_args');
    Assert.IsTrue(LTool.TryGetValue<TJSONArray>('inputSchema.required', LRequired));
    Assert.AreEqual(1, LRequired.Count, 'only the parameter without MCPDefault is required');
    Assert.AreEqual('N', LRequired.Items[0].Value);

    Assert.IsTrue(LTool.TryGetValue<Integer>('inputSchema.properties.I.default', LInt));
    Assert.AreEqual(3, LInt);
    Assert.IsTrue(LTool.TryGetValue<Boolean>('inputSchema.properties.loud.default', LBool),
      'default under the renamed parameter');
    Assert.IsTrue(LBool);
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.loud.description', LDescription));
    Assert.AreEqual('shout', LDescription);
    Assert.IsTrue(LTool.TryGetValue<string>('inputSchema.properties.E.default', LEnum));
    Assert.AreEqual('teTwo', LEnum);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_MissingOptionalArguments_UseDefaults;
var
  LResponse: TJSONObject;
  LText: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"optional_args","arguments":{"N":"x"}}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.content[0].text', LText), LResponse.ToJSON);
    Assert.AreEqual('x|3|True|teTwo', LText);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_GivenOptionalArguments_OverrideDefaults;
var
  LResponse: TJSONObject;
  LText: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"optional_args",'
    + '"arguments":{"N":"x","I":9,"loud":false,"E":"teThree"}}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.content[0].text', LText), LResponse.ToJSON);
    Assert.AreEqual('x|9|False|teThree', LText);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_NullOptionalArgument_UsesDefault;
var
  LResponse: TJSONObject;
  LText: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"optional_args",'
    + '"arguments":{"N":"x","I":null}}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.content[0].text', LText), LResponse.ToJSON);
    Assert.AreEqual('x|3|True|teTwo', LText);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_MissingRequiredWithOptionals_InvalidParams;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"optional_args","arguments":{"I":1}}}');
  try
    AssertErrorCode(LResponse, JSONRPC_INVALID_PARAMS);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_MissingArgument_InvalidParams;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"say_hello","arguments":{}}}');
  try
    AssertErrorCode(LResponse, JSONRPC_INVALID_PARAMS);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_InvalidEnumArgument_InvalidParams;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"pick","arguments":{"E":"nope"}}}');
  try
    AssertErrorCode(LResponse, JSONRPC_INVALID_PARAMS);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_ArgumentsNotAnObject_InvalidParams;
var
  LResponse: TJSONObject;
  LMessage: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"say_hello","arguments":[1,2]}}');
  try
    AssertErrorCode(LResponse, JSONRPC_INVALID_PARAMS);
    Assert.IsTrue(LResponse.TryGetValue<string>('error.message', LMessage));
    Assert.Contains(LMessage, 'arguments must be an object');
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_UnknownTool_InvalidParams;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"nope"}}');
  try
    AssertErrorCode(LResponse, JSONRPC_INVALID_PARAMS);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolsCall_ToolException_IsErrorResultNotJsonRpcError;
var
  LResponse: TJSONObject;
  LDummy: TJSONValue;
  LIsError: Boolean;
  LText: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"boom","arguments":{}}}');
  try
    Assert.IsFalse(LResponse.TryGetValue<TJSONValue>('error', LDummy),
      'tool execution errors are not JSON-RPC errors');

    Assert.IsTrue(LResponse.TryGetValue<Boolean>('result.isError', LIsError));
    Assert.IsTrue(LIsError);

    Assert.IsTrue(LResponse.TryGetValue<string>('result.content[0].text', LText));
    Assert.AreEqual('kaboom', LText);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolCache_SharedAcrossDispatchers;
var
  LHost2: TTestToolHost;
  LDispatcher2: TMCPDispatcher;
  LIndex: Integer;
begin
  LHost2 := TTestToolHost.Create;
  LDispatcher2 := TMCPDispatcher.Create(LHost2, 'Other', '0.0.1', '');
  try
    Assert.AreEqual(Length(FDispatcher.Tools), Length(LDispatcher2.Tools));

    // same class -> cached scan -> same TRttiMethod references
    for LIndex := 0 to High(FDispatcher.Tools) do
    begin
      Assert.AreEqual(FDispatcher.Tools[LIndex].Name, LDispatcher2.Tools[LIndex].Name);
      Assert.AreSame(FDispatcher.Tools[LIndex].RttiMethod, LDispatcher2.Tools[LIndex].RttiMethod);
    end;
  finally
    LDispatcher2.Free;
    LHost2.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolFilter_HidesToolsFromList;
var
  LResponse: TJSONObject;
  LTools: TJSONArray;
begin
  FDispatcher.ToolFilter :=
    function (const ATool: TMCPTool): Boolean
    begin
      Result := ATool.Name <> 'boom';
    end;

  LResponse := ToolsListResponse;
  try
    Assert.IsNull(FindToolJSON(LResponse, 'boom'));

    Assert.IsTrue(LResponse.TryGetValue<TJSONArray>('result.tools', LTools));
    Assert.AreEqual(7, LTools.Count);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPDispatcherFixture.ToolFilter_BlockedCallAnswersUnknownTool;
var
  LResponse: TJSONObject;
  LMessage: string;
begin
  FDispatcher.ToolFilter :=
    function (const ATool: TMCPTool): Boolean
    begin
      Result := ATool.Name <> 'boom';
    end;

  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"boom","arguments":{}}}');
  try
    AssertErrorCode(LResponse, JSONRPC_INVALID_PARAMS);
    Assert.IsTrue(LResponse.TryGetValue<string>('error.message', LMessage));
    Assert.Contains(LMessage, 'Unknown tool');
  finally
    LResponse.Free;
  end;
end;

{ TResourcePromptHost }

function TResourcePromptHost.Greeting: string;
begin
  Result := 'hello resource';
end;

function TResourcePromptHost.Config: TTestRec;
begin
  Result.id := 7;
  Result.name := 'config-name';
end;

function TResourcePromptHost.ItemName(const AId: Integer): string;
begin
  Result := 'item-' + AId.ToString;
end;

function TResourcePromptHost.ReviewPrompt(const ATopic: string): string;
begin
  Result := 'Please review the following topic in depth: ' + ATopic;
end;

{ TMCPResourcesPromptsFixture }

procedure TMCPResourcesPromptsFixture.Setup;
begin
  FHost := TResourcePromptHost.Create;
  FDispatcher := TMCPDispatcher.Create(FHost, 'ResourceServer', '1.0.0', '');
end;

procedure TMCPResourcesPromptsFixture.Teardown;
begin
  FreeAndNil(FDispatcher);
  FreeAndNil(FHost);
end;

function TMCPResourcesPromptsFixture.ParseAndHandle(const AJSON: string): TJSONObject;
var
  LMessage: TJSONValue;
begin
  LMessage := TJSONObject.ParseJSONValue(AJSON);
  try
    Result := FDispatcher.HandleMessage(LMessage);
  finally
    LMessage.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.AssertErrorCode(const AResponse: TJSONObject;
  const ACode: Integer);
var
  LCode: Integer;
begin
  Assert.IsNotNull(AResponse, 'response expected');
  Assert.IsTrue(AResponse.TryGetValue<Integer>('error.code', LCode), 'error.code missing: ' + AResponse.ToJSON);
  Assert.AreEqual(ACode, LCode);
end;

procedure TMCPResourcesPromptsFixture.Initialize_CapabilitiesIncludeResourcesAndPrompts;
var
  LResponse: TJSONObject;
  LDummy: TJSONValue;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<TJSONValue>('result.capabilities.resources', LDummy));
    Assert.IsTrue(LResponse.TryGetValue<TJSONValue>('result.capabilities.prompts', LDummy));
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.ResourcesList_StaticOnly_WithMimeTypes;
var
  LResponse: TJSONObject;
  LResources: TJSONArray;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"resources/list"}');
  try
    Assert.IsTrue(LResponse.TryGetValue<TJSONArray>('result.resources', LResources));
    Assert.AreEqual(2, LResources.Count); // templates excluded
    Assert.IsTrue(HasItemValue(LResources, 'uri', 'info://greeting'), LResources.ToJSON);
    Assert.IsTrue(HasItemValue(LResources, 'uri', 'data://config'), LResources.ToJSON);
    Assert.IsFalse(HasItemValue(LResources, 'uri', 'items://', True), LResources.ToJSON);
    Assert.IsTrue(HasItemValue(LResources, 'mimeType', 'text/plain'), LResources.ToJSON);
    Assert.IsTrue(HasItemValue(LResources, 'mimeType', 'application/json'), LResources.ToJSON);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.TemplatesList_TemplatesOnly;
var
  LResponse: TJSONObject;
  LTemplates: TJSONArray;
  LTemplate: string;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"resources/templates/list"}');
  try
    Assert.IsTrue(LResponse.TryGetValue<TJSONArray>('result.resourceTemplates', LTemplates));
    Assert.AreEqual(1, LTemplates.Count);
    Assert.IsTrue(LResponse.TryGetValue<string>('result.resourceTemplates[0].uriTemplate', LTemplate));
    Assert.AreEqual('items://{id}/name', LTemplate);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.Read_StaticText;
var
  LResponse: TJSONObject;
  LValue: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"resources/read","params":{"uri":"info://greeting"}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.contents[0].text', LValue), LResponse.ToJSON);
    Assert.AreEqual('hello resource', LValue);
    Assert.IsTrue(LResponse.TryGetValue<string>('result.contents[0].mimeType', LValue));
    Assert.AreEqual('text/plain', LValue);
    Assert.IsTrue(LResponse.TryGetValue<string>('result.contents[0].uri', LValue));
    Assert.AreEqual('info://greeting', LValue);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.Read_RecordAsJSON;
var
  LResponse: TJSONObject;
  LValue: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"resources/read","params":{"uri":"data://config"}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.contents[0].mimeType', LValue));
    Assert.AreEqual('application/json', LValue);
    Assert.IsTrue(LResponse.TryGetValue<string>('result.contents[0].text', LValue));
    Assert.Contains(LValue, 'config-name');
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.Read_TemplateWithCoercion;
var
  LResponse: TJSONObject;
  LValue: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"resources/read","params":{"uri":"items://42/name"}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.contents[0].text', LValue), LResponse.ToJSON);
    Assert.AreEqual('item-42', LValue);
  finally
    LResponse.Free;
  end;
end;

const
  MODERN_META = '"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28"'
    + ',"io.modelcontextprotocol/clientCapabilities":{}}';

procedure TMCPResourcesPromptsFixture.Modern_Discover;
var
  LResponse: TJSONObject;
  LResult: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"server/discover","params":{' + MODERN_META + '}}');
  try
    Assert.IsTrue(FDispatcher.IsModernRequest);
    LResult := LResponse.GetValue<TJSONObject>('result');
    Assert.AreEqual('["2026-07-28","2025-06-18","2025-03-26","2024-11-05"]'
      , LResult.GetValue<TJSONArray>('supportedVersions').ToJSON);
    Assert.AreEqual('complete', LResult.GetValue<string>('resultType'));
    Assert.AreEqual(0, LResult.GetValue<Integer>('ttlMs'));
    Assert.AreEqual('private', LResult.GetValue<string>('cacheScope'));
    // capabilities: what the server has, as empty objects (no listChanged, no subscribe)
    Assert.AreEqual('{"tools":{},"resources":{},"prompts":{}}', LResult.GetValue<TJSONObject>('capabilities').ToJSON);
    Assert.Contains(LResult.GetValue('_meta').ToJSON
      , '"io.modelcontextprotocol/serverInfo":{"name":"ResourceServer","version":"1.0.0"}');
  finally
    LResponse.Free;
  end;

  // a probe without _meta (a client that does not know the era of the server yet)
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":2,"method":"server/discover"}');
  try
    Assert.IsNotNull(LResponse.FindValue('result.supportedVersions'), LResponse.ToJSON);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.Modern_ResultsCarryTypeCacheAndServer;

  procedure Check(const AMethod, AParams: string; const ACacheable: Boolean);
  var
    LResponse, LResult: TJSONObject;
  begin
    LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"' + AMethod + '","params":{'
      + AParams + MODERN_META + '}}');
    try
      LResult := LResponse.GetValue<TJSONObject>('result');
      Assert.AreEqual('complete', LResult.GetValue<string>('resultType'), AMethod);
      Assert.AreEqual(ACacheable, Assigned(LResult.GetValue('ttlMs')), AMethod + ' ttlMs');
      Assert.AreEqual(ACacheable, Assigned(LResult.GetValue('cacheScope')), AMethod + ' cacheScope');
      Assert.Contains(LResult.GetValue('_meta').ToJSON, '"io.modelcontextprotocol/serverInfo":{"name":"ResourceServer"', AMethod);
    finally
      LResponse.Free;
    end;
  end;

begin
  Check('tools/list', '', True);
  Check('resources/list', '', True);
  Check('resources/templates/list', '', True);
  Check('prompts/list', '', True);
  Check('resources/read', '"uri":"data://config",', True);
  Check('prompts/get', '"name":"review","arguments":{"topic":"x"},', False);
end;

procedure TMCPResourcesPromptsFixture.Modern_UnsupportedVersion;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"tools/list","params":{'
    + '"_meta":{"io.modelcontextprotocol/protocolVersion":"1900-01-01"}}}');
  try
    AssertErrorCode(LResponse, MCP_UNSUPPORTED_PROTOCOL_VERSION);
    Assert.AreEqual('1900-01-01', LResponse.GetValue<string>('error.data.requested'));
    Assert.AreEqual(4, LResponse.GetValue<TJSONArray>('error.data.supported').Count);
    Assert.IsTrue(FDispatcher.IsModernRequest);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.Modern_ResourceNotFound_IsInvalidParams;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"resources/read","params":{'
    + '"uri":"info://nope",' + MODERN_META + '}}');
  try
    AssertErrorCode(LResponse, JSONRPC_INVALID_PARAMS);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.Modern_InitializeAndPingAreGone;
var
  LMethod: string;
  LResponse: TJSONObject;
begin
  for LMethod in ['initialize', 'ping'] do
  begin
    LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"' + LMethod + '","params":{'
      + MODERN_META + '}}');
    try
      AssertErrorCode(LResponse, JSONRPC_METHOD_NOT_FOUND);
    finally
      LResponse.Free;
    end;
  end;
end;

procedure TMCPResourcesPromptsFixture.Legacy_ResultsUnchanged;
var
  LResponse: TJSONObject;
  LResult: TJSONObject;
begin
  // no version in _meta (a progress token is legacy too): the results of the 2025 revisions
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"resources/list","params":{"_meta":{"progressToken":1}}}');
  try
    Assert.IsFalse(FDispatcher.IsModernRequest);
    LResult := LResponse.GetValue<TJSONObject>('result');
    Assert.IsNull(LResult.GetValue('resultType'));
    Assert.IsNull(LResult.GetValue('ttlMs'));
    Assert.IsNull(LResult.GetValue('_meta'));
  finally
    LResponse.Free;
  end;

  // a legacy version declared in _meta is served as legacy
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"ping","params":{'
    + '"_meta":{"io.modelcontextprotocol/protocolVersion":"2025-06-18"}}}');
  try
    Assert.IsNotNull(LResponse.GetValue('result'), LResponse.ToJSON);
    Assert.IsFalse(FDispatcher.IsModernRequest);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.Read_UnknownURI_ResourceNotFound;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"resources/read","params":{"uri":"info://nope"}}');
  try
    AssertErrorCode(LResponse, MCP_RESOURCE_NOT_FOUND);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.Read_TemplateTypeMismatch_ResourceNotFound;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"resources/read","params":{"uri":"items://abc/name"}}');
  try
    AssertErrorCode(LResponse, MCP_RESOURCE_NOT_FOUND);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.PromptsList_WithArguments;
var
  LResponse: TJSONObject;
  LValue: string;
  LRequired: Boolean;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"prompts/list"}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.prompts[0].name', LValue));
    Assert.AreEqual('review', LValue);
    Assert.IsTrue(LResponse.TryGetValue<string>('result.prompts[0].arguments[0].name', LValue));
    Assert.AreEqual('topic', LValue);
    Assert.IsTrue(LResponse.TryGetValue<Boolean>('result.prompts[0].arguments[0].required', LRequired));
    Assert.IsTrue(LRequired);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.PromptsGet_TextMessage;
var
  LResponse: TJSONObject;
  LValue: string;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"prompts/get","params":{"name":"review","arguments":{"topic":"salaries"}}}');
  try
    Assert.IsTrue(LResponse.TryGetValue<string>('result.messages[0].role', LValue), LResponse.ToJSON);
    Assert.AreEqual('user', LValue);
    Assert.IsTrue(LResponse.TryGetValue<string>('result.messages[0].content.text', LValue));
    Assert.Contains(LValue, 'salaries');
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.PromptsGet_MissingArgument_InvalidParams;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"prompts/get","params":{"name":"review","arguments":{}}}');
  try
    AssertErrorCode(LResponse, JSONRPC_INVALID_PARAMS);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.PromptsGet_Unknown_InvalidParams;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"prompts/get","params":{"name":"nope"}}');
  try
    AssertErrorCode(LResponse, JSONRPC_INVALID_PARAMS);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPResourcesPromptsFixture.MethodFilter_HidesResourcesAndPrompts;
var
  LListResponse: TJSONObject;
  LResources: TJSONArray;
  LReadResponse: TJSONObject;
  LPromptResponse: TJSONObject;
begin
  FDispatcher.MethodFilter :=
    function (const AMethod: TRttiMethod): Boolean
    begin
      Result := (AMethod.Name <> 'Greeting') and (AMethod.Name <> 'ReviewPrompt');
    end;

  LListResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"resources/list"}');
  try
    Assert.IsTrue(LListResponse.TryGetValue<TJSONArray>('result.resources', LResources), LListResponse.ToJSON);
    Assert.IsFalse(HasItemValue(LResources, 'uri', 'info://greeting'), LListResponse.ToJSON);
    // the filter hides only what it rejects
    Assert.IsTrue(HasItemValue(LResources, 'uri', 'data://config'), LListResponse.ToJSON);
  finally
    LListResponse.Free;
  end;

  LReadResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":2,"method":"resources/read","params":{"uri":"info://greeting"}}');
  try
    AssertErrorCode(LReadResponse, MCP_RESOURCE_NOT_FOUND);
  finally
    LReadResponse.Free;
  end;

  LPromptResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":3,"method":"prompts/get","params":{"name":"review","arguments":{"topic":"x"}}}');
  try
    AssertErrorCode(LPromptResponse, JSONRPC_INVALID_PARAMS);
  finally
    LPromptResponse.Free;
  end;
end;

{$IF Defined(MARS_FIREDAC) or Defined(FPC)}
{ TDataToolHost }

destructor TDataToolHost.Destroy;
begin
  FTable.Free;
  inherited;
end;

function TDataToolHost.SampleRows: TFDMemTable;
begin
  if not Assigned(FTable) then
  begin
    FTable := TFDMemTable.Create(nil);
    FTable.FieldDefs.Add('ID', ftInteger);
    FTable.FieldDefs.Add('NAME', ftString, 50);
    FTable.CreateDataSet;
    FTable.AppendRecord([1, 'Ada']);
    FTable.AppendRecord([2, 'Grace']);
  end;
  Result := FTable;
end;

function TDataToolHost.SampleTable: TFDMemTable;
begin
  Result := SampleRows;
end;

{ TMCPDataDispatcherFixture }

procedure TMCPDataDispatcherFixture.Setup;
begin
  FHost := TDataToolHost.Create;
  FDispatcher := TMCPDataDispatcher.Create(FHost, 'DataServer', '1.0.0', '');
end;

procedure TMCPDataDispatcherFixture.Teardown;
begin
  FreeAndNil(FDispatcher);
  FreeAndNil(FHost);
end;

procedure TMCPDataDispatcherFixture.DataSetResult_RowsAndRowCountInStructuredContent;
var
  LMessage: TJSONValue;
  LResponse: TJSONObject;
  LRowCount: Integer;
  LName: string;
  LText: string;
begin
  LMessage := TJSONObject.ParseJSONValue(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"sample_rows","arguments":{}}}');
  try
    LResponse := FDispatcher.HandleMessage(LMessage);
    try
      Assert.IsTrue(LResponse.TryGetValue<Integer>('result.structuredContent.rowCount', LRowCount), LResponse.ToJSON);
      Assert.AreEqual(2, LRowCount);

      Assert.IsTrue(LResponse.TryGetValue<string>('result.structuredContent.rows[0].NAME', LName));
      Assert.AreEqual('Ada', LName);

      Assert.IsTrue(LResponse.TryGetValue<string>('result.content[0].text', LText));
      Assert.Contains(LText, 'Grace');
    finally
      LResponse.Free;
    end;
  finally
    LMessage.Free;
  end;
end;

procedure TMCPDataDispatcherFixture.DataSetResult_NotFreedByDispatcher;
var
  LMessage: TJSONValue;
  LRound: Integer;
  LResponse: TJSONObject;
  LRowCount: Integer;
begin
  LMessage := TJSONObject.ParseJSONValue(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"sample_rows","arguments":{}}}');
  try
    // two consecutive calls: would fail (freed dataset) if the dispatcher disposed the result
    for LRound := 1 to 2 do
    begin
      LResponse := FDispatcher.HandleMessage(LMessage);
      try
        Assert.IsTrue(LResponse.TryGetValue<Integer>('result.structuredContent.rowCount', LRowCount));
        Assert.AreEqual(2, LRowCount, 'round ' + LRound.ToString);
      finally
        LResponse.Free;
      end;
    end;
    Assert.IsTrue(FHost.FTable.Active, 'dataset must survive the dispatcher');
  finally
    LMessage.Free;
  end;
end;

procedure TMCPDataDispatcherFixture.DataSetResource_RowsAsJSONContents;
var
  LMessage: TJSONValue;
  LResponse: TJSONObject;
  LValue: string;
begin
  LMessage := TJSONObject.ParseJSONValue(
    '{"jsonrpc":"2.0","id":1,"method":"resources/read","params":{"uri":"table://sample"}}');
  try
    LResponse := FDispatcher.HandleMessage(LMessage);
    try
      Assert.IsTrue(LResponse.TryGetValue<string>('result.contents[0].mimeType', LValue), LResponse.ToJSON);
      Assert.AreEqual('application/json', LValue);
      Assert.IsTrue(LResponse.TryGetValue<string>('result.contents[0].text', LValue));
      Assert.Contains(LValue, 'Ada');
      Assert.Contains(LValue, 'Grace');
    finally
      LResponse.Free;
    end;
    Assert.IsTrue(FHost.FTable.Active, 'dataset must survive the dispatcher');
  finally
    LMessage.Free;
  end;
end;
{$ENDIF}

{ TMCPResourceFixture }

procedure TMCPResourceFixture.Setup;
begin
  TMARSActivation.ClearBeforeInvokes;
  TMARSActivation.ClearAfterInvokes;
  TMARSActivation.ClearInvokeErrors;

  FEngine := TMARSEngine.Create;
  FEngine.AddApplication('MCPTestApp', '/mcptest', ['Tests.MCP.Resources.*']);
end;

procedure TMCPResourceFixture.Teardown;
begin
  FEngine := nil;
end;

function TMCPResourceFixture.MintToken(const AUserName: string;
  const ARoles: TArray<string>): string;
var
  LToken: TMARSToken;
  LSecret: string;
begin
  // engine has no ini: sign with the secret the app actually verifies with (no JWT.Secret
  // configured means the per-process random secret of the Generate policy)
  LSecret := TMARSToken.SecretFromParameters(FEngine.ApplicationByName('MCPTestApp').Parameters);
  LToken := {$IF Defined(MSWINDOWS) or Defined(LINUX) or Defined(FPC)}TMARSmORMotJWTToken{$ELSE}TMARSJOSEJWTToken{$IFEND}.Create(
    '', LSecret, JWT_ISSUER_PARAM_DEFAULT, JWT_DURATION_PARAM_DEFAULT);
  try
    LToken.SetUserNameAndRoles(AUserName, ARoles);
    LToken.Build(LSecret);
    Result := LToken.Token;
  finally
    LToken.Free;
  end;
end;

function TMCPResourceFixture.ModernBody(const AMethod, AParams: string): string;
var
  LParams: string;
begin
  LParams := AParams;
  if LParams <> '' then
    LParams := LParams + ',';
  Result := '{"jsonrpc":"2.0","id":1,"method":"' + AMethod + '","params":{' + LParams
    + '"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28"'
    + ',"io.modelcontextprotocol/clientInfo":{"name":"Test","version":"1"}'
    + ',"io.modelcontextprotocol/clientCapabilities":{}}}}';
end;

function TMCPResourceFixture.ModernHeaders(const AMethod, AName: string): TMARSHeaders;
begin
  Result := [
    TMARSHeader.Create('MCP-Protocol-Version', '2026-07-28')
  , TMARSHeader.Create('Mcp-Method', AMethod)
  ];
  if AName <> '' then
    Result := Result + [TMARSHeader.Create('Mcp-Name', AName)];
end;

function TMCPResourceFixture.ErrorCode(const ACall: TMCPCall): Integer;
var
  LJSON: TJSONObject;
begin
  LJSON := ParseContent(ACall);
  try
    Result := 0;
    LJSON.TryGetValue<Integer>('error.code', Result);
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Modern_ToolsCall_Works;
const
  CALL = '"name":"add","arguments":{"A":39.5,"B":2.5}';
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
begin
  LCall := SendMCP('POST', ModernBody('tools/call', CALL), '', 'mcp', ModernHeaders('tools/call', 'add'));
  Assert.AreEqual(200, LCall.Response.StatusCode, LCall.Response.Content);
  LJSON := ParseContent(LCall);
  try
    Assert.AreEqual('complete', LJSON.GetValue<string>('result.resultType'));
    Assert.AreEqual(Double(42.0), LJSON.GetValue<Double>('result.structuredContent.value'), 0.0001);
  finally
    LJSON.Free;
  end;

  // the name as Base64 (what a client sends when it is not plain ASCII): "add"
  LCall := SendMCP('POST', ModernBody('tools/call', CALL), '', 'mcp', ModernHeaders('tools/call', '=?base64?YWRk?='));
  Assert.AreEqual(200, LCall.Response.StatusCode, LCall.Response.Content);

  // server/discover and a list: no Mcp-Name
  LCall := SendMCP('POST', ModernBody('server/discover'), '', 'mcp', ModernHeaders('server/discover'));
  Assert.AreEqual(200, LCall.Response.StatusCode, LCall.Response.Content);
  Assert.Contains(LCall.Response.Content, '"supportedVersions":["2026-07-28"');
  LCall := SendMCP('POST', ModernBody('tools/list'), '', 'mcp', ModernHeaders('tools/list'));
  Assert.AreEqual(200, LCall.Response.StatusCode, LCall.Response.Content);
  Assert.Contains(LCall.Response.Content, '"cacheScope":"private"');
end;

procedure TMCPResourceFixture.Modern_HeaderMismatch_Returns400;
const
  CALL = '"name":"add","arguments":{"A":1,"B":2}';

  procedure AssertMismatch(const AHeaders: TMARSHeaders; const AWhat: string);
  var
    LCall: TMCPCall;
  begin
    LCall := SendMCP('POST', ModernBody('tools/call', CALL), '', 'mcp', AHeaders);
    Assert.AreEqual(400, LCall.Response.StatusCode, AWhat + ': ' + LCall.Response.Content);
    Assert.AreEqual(MCP_HEADER_MISMATCH, ErrorCode(LCall), AWhat);
  end;

var
  LCall: TMCPCall;
begin
  AssertMismatch(nil, 'no headers');
  AssertMismatch([TMARSHeader.Create('MCP-Protocol-Version', '2026-07-28')], 'no Mcp-Method');
  AssertMismatch(ModernHeaders('tools/call'), 'no Mcp-Name');
  AssertMismatch(ModernHeaders('tools/call', 'boom'), 'another tool in Mcp-Name');
  AssertMismatch(ModernHeaders('tools/list', 'add'), 'another method in Mcp-Method');
  AssertMismatch([TMARSHeader.Create('MCP-Protocol-Version', '2025-06-18')
    , TMARSHeader.Create('Mcp-Method', 'tools/call'), TMARSHeader.Create('Mcp-Name', 'add')], 'another version');

  // a modern version in the header, none in the body
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"tools/list"}', '', 'mcp', ModernHeaders('tools/list'));
  Assert.AreEqual(400, LCall.Response.StatusCode, LCall.Response.Content);
  Assert.AreEqual(MCP_HEADER_MISMATCH, ErrorCode(LCall));

  // a legacy client: the header of its negotiated version, no _meta, no mirrored headers
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"tools/list"}', '', 'mcp'
    , [TMARSHeader.Create('MCP-Protocol-Version', '2025-06-18')]);
  Assert.AreEqual(200, LCall.Response.StatusCode, LCall.Response.Content);
  Assert.AreEqual(0, ErrorCode(LCall));
end;

procedure TMCPResourceFixture.Modern_UnsupportedVersion_Returns400;
var
  LCall: TMCPCall;
begin
  LCall := SendMCP('POST', ModernBody('tools/list').Replace('2026-07-28', '2099-01-01'), '', 'mcp'
    , [TMARSHeader.Create('MCP-Protocol-Version', '2099-01-01'), TMARSHeader.Create('Mcp-Method', 'tools/list')]);
  Assert.AreEqual(400, LCall.Response.StatusCode, LCall.Response.Content);
  Assert.AreEqual(MCP_UNSUPPORTED_PROTOCOL_VERSION, ErrorCode(LCall));
  Assert.Contains(LCall.Response.Content, '"requested":"2099-01-01"');
  Assert.Contains(LCall.Response.Content, '"supported":["2026-07-28","2025-06-18"');
end;

procedure TMCPResourceFixture.Modern_UnknownMethod_Returns404;
var
  LCall: TMCPCall;
begin
  LCall := SendMCP('POST', ModernBody('no/such'), '', 'mcp', ModernHeaders('no/such'));
  Assert.AreEqual(404, LCall.Response.StatusCode, LCall.Response.Content);
  Assert.AreEqual(JSONRPC_METHOD_NOT_FOUND, ErrorCode(LCall));
end;

procedure TMCPResourceFixture.Legacy_UnknownMethod_Returns200;
var
  LCall: TMCPCall;
begin
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"no/such"}');
  Assert.AreEqual(200, LCall.Response.StatusCode, LCall.Response.Content);
  Assert.AreEqual(JSONRPC_METHOD_NOT_FOUND, ErrorCode(LCall));
end;

function TMCPResourceFixture.SendMCP(const AHttpMethod, ABody, AToken, APath: string;
  const AExtraHeaders: TMARSHeaders): TMCPCall;
var
  LURL: string;
  LHeaders: TMARSHeaders;
begin
  LURL := 'http://localhost:8080' + FEngine.BasePath + '/mcptest/' + APath;

  LHeaders := [
    TMARSHeader.Create('Content-Type', 'application/json')
  , TMARSHeader.Create('Accept', 'application/json')
  ];
  if AToken <> '' then
    LHeaders := LHeaders + [TMARSHeader.Create('Authorization', 'Bearer ' + AToken)];
  LHeaders := LHeaders + AExtraHeaders;

  Result.ResponseMock := TMARSResponseMock.Create;
  Result.Response := Result.ResponseMock;
  Result.Handled := FEngine.HandleRequest(
    TMARSRequestMock.Create(AHttpMethod, LURL, LHeaders, ABody)
  , Result.Response);
end;

function TMCPResourceFixture.ParseContent(const ACall: TMCPCall): TJSONObject;
begin
  Result := TJSONObject.ParseJSONValue(ACall.Response.Content) as TJSONObject;
  Assert.IsNotNull(Result, 'response content is not a JSON object: ' + ACall.Response.Content);
end;

procedure TMCPResourceFixture.Post_Ping_Returns200Json;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LResult: TJSONObject;
begin
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"ping"}');
  Assert.IsTrue(LCall.Handled);
  Assert.AreEqual(200, LCall.Response.StatusCode);
  Assert.Contains(LCall.Response.ContentType, 'application/json');

  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<TJSONObject>('result', LResult));
    Assert.AreEqual(0, LResult.Count);
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Post_Initialize_ServerIdentityFromAttribute;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LValue: string;
begin
  LCall := SendMCP('POST',
    '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18"}}');
  Assert.AreEqual(200, LCall.Response.StatusCode);

  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<string>('result.serverInfo.name', LValue));
    Assert.AreEqual('MCP Test Server', LValue);
    Assert.IsTrue(LJSON.TryGetValue<string>('result.serverInfo.version', LValue));
    Assert.AreEqual('9.9.9', LValue);
    Assert.IsTrue(LJSON.TryGetValue<string>('result.instructions', LValue));
    Assert.AreEqual('test instructions', LValue);
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Post_ToolsList_ContainsRegisteredTools;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LTools: TJSONArray;
begin
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"tools/list"}');
  Assert.AreEqual(200, LCall.Response.StatusCode);

  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<TJSONArray>('result.tools', LTools));
    Assert.AreEqual(3, LTools.Count);
    Assert.Contains(LTools.ToJSON, 'say_hello');
    Assert.Contains(LTools.ToJSON, '"add"');
    Assert.Contains(LTools.ToJSON, 'boom');
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Post_ToolsCall_HappyPathWithStructuredContent;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LValue: Double;
begin
  LCall := SendMCP('POST',
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"add","arguments":{"A":39.5,"B":2.5}}}');
  Assert.AreEqual(200, LCall.Response.StatusCode);

  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<Double>('result.structuredContent.value', LValue));
    Assert.AreEqual(Double(42.0), LValue, 0.0001);
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Post_ToolException_Returns200IsError;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LIsError: Boolean;
begin
  LCall := SendMCP('POST',
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"boom","arguments":{}}}');
  Assert.AreEqual(200, LCall.Response.StatusCode);

  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<Boolean>('result.isError', LIsError));
    Assert.IsTrue(LIsError);
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Post_Notification_Returns202EmptyBody;
var
  LCall: TMCPCall;
begin
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","method":"notifications/initialized"}');
  Assert.IsTrue(LCall.Handled);
  Assert.AreEqual(202, LCall.Response.StatusCode);
  Assert.AreEqual('', LCall.Response.Content);
end;

procedure TMCPResourceFixture.Post_InvalidJSON_ReturnsParseError;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LCode: Integer;
begin
  LCall := SendMCP('POST', 'not json');
  Assert.AreEqual(200, LCall.Response.StatusCode);

  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<Integer>('error.code', LCode));
    Assert.AreEqual(JSONRPC_PARSE_ERROR, LCode);
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Get_Returns405AllowPost;
var
  LCall: TMCPCall;
begin
  LCall := SendMCP('GET');
  Assert.IsTrue(LCall.Handled);
  Assert.AreEqual(405, LCall.Response.StatusCode);
  Assert.AreEqual('POST', LCall.ResponseMock.GetHeaderValue('Allow'));
end;

procedure TMCPResourceFixture.Delete_Returns405AllowPost;
var
  LCall: TMCPCall;
begin
  LCall := SendMCP('DELETE');
  Assert.IsTrue(LCall.Handled);
  Assert.AreEqual(405, LCall.Response.StatusCode);
  Assert.AreEqual('POST', LCall.ResponseMock.GetHeaderValue('Allow'));
end;

procedure TMCPResourceFixture.Auth_ToolsList_NoToken_HidesRoleProtectedTool;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LTools: TJSONArray;
begin
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"tools/list"}');
  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<TJSONArray>('result.tools', LTools));
    Assert.AreEqual(3, LTools.Count);
    Assert.DoesNotContain(LTools.ToJSON, 'secret_tool');
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Auth_ToolsList_AdminToken_ShowsRoleProtectedTool;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LTools: TJSONArray;
begin
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"tools/list"}'
  , MintToken('andrea', ['standard', 'admin']));
  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<TJSONArray>('result.tools', LTools));
    Assert.AreEqual(5, LTools.Count);
    Assert.Contains(LTools.ToJSON, 'secret_tool');
    Assert.Contains(LTools.ToJSON, 'signed_tool');
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Auth_SignedTool_AnyToken;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LText: string;
begin
  // no token: hidden (tools/list of Auth_ToolsList_NoToken_HidesRoleProtectedTool: 3 tools)
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"tools/list"}');
  LJSON := ParseContent(LCall);
  try
    Assert.DoesNotContain(LJSON.ToJSON, 'signed_tool');
  finally
    LJSON.Free;
  end;

  // a token without the admin role: the signed tool, not the secret one
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"tools/list"}', MintToken('guest', ['standard']));
  LJSON := ParseContent(LCall);
  try
    Assert.Contains(LJSON.ToJSON, 'signed_tool');
    Assert.DoesNotContain(LJSON.ToJSON, 'secret_tool');
  finally
    LJSON.Free;
  end;
  LCall := SendMCP('POST',
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"signed_tool","arguments":{}}}'
  , MintToken('guest', ['standard']));
  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<string>('result.content[0].text', LText), LJSON.ToJSON);
    Assert.AreEqual('signed', LText);
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Auth_SecretTool_NoToken_UnknownTool;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LCode: Integer;
  LMessage: string;
begin
  LCall := SendMCP('POST',
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"secret_tool","arguments":{}}}');
  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<Integer>('error.code', LCode));
    Assert.AreEqual(JSONRPC_INVALID_PARAMS, LCode);

    Assert.IsTrue(LJSON.TryGetValue<string>('error.message', LMessage));
    Assert.Contains(LMessage, 'Unknown tool');
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Auth_SecretTool_StandardRole_UnknownTool;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LCode: Integer;
begin
  LCall := SendMCP('POST',
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"secret_tool","arguments":{}}}'
  , MintToken('guest', ['standard']));
  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<Integer>('error.code', LCode));
    Assert.AreEqual(JSONRPC_INVALID_PARAMS, LCode);
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Auth_SecretTool_AdminRole_Succeeds;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LText: string;
begin
  LCall := SendMCP('POST',
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"secret_tool","arguments":{}}}'
  , MintToken('andrea', ['standard', 'admin']));
  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<string>('result.content[0].text', LText), LJSON.ToJSON);
    Assert.AreEqual('classified', LText);
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Auth_SecuredEndpoint_NoToken_Returns403;
var
  LCall: TMCPCall;
begin
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"ping"}', '', 'mcpsec');
  Assert.AreEqual(403, LCall.Response.StatusCode);
end;

procedure TMCPResourceFixture.Auth_SecuredEndpoint_WithToken_Returns200;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LResult: TJSONObject;
begin
  LCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"ping"}'
  , MintToken('guest', ['standard']), 'mcpsec');
  Assert.AreEqual(200, LCall.Response.StatusCode);

  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<TJSONObject>('result', LResult));
  finally
    LJSON.Free;
  end;
end;

{ TMCPOAuthFixture }

procedure TMCPOAuthFixture.Setup;
begin
  TMARSActivation.ClearBeforeInvokes;
  TMARSActivation.ClearAfterInvokes;
  TMARSActivation.ClearInvokeErrors;

  FEngine := TMARSEngine.Create;
  FEngine.AddApplication('MCPTestApp', '/mcptest', ['Tests.MCP.Resources.*']);
end;

procedure TMCPOAuthFixture.Teardown;
begin
  FEngine := nil;
end;

function TMCPOAuthFixture.SendRaw(const AHttpMethod, APath, AContentType, ABody,
  AToken: string): TMCPCall;
var
  LURL: string;
  LHeaders: TMARSHeaders;
begin
  LURL := 'http://localhost:8080' + FEngine.BasePath + '/mcptest/' + APath;

  LHeaders := [
    TMARSHeader.Create('Content-Type', AContentType)
  , TMARSHeader.Create('Accept', '*/*')
  ];
  if AToken <> '' then
    LHeaders := LHeaders + [TMARSHeader.Create('Authorization', 'Bearer ' + AToken)];

  Result.ResponseMock := TMARSResponseMock.Create;
  Result.Response := Result.ResponseMock;
  Result.Handled := FEngine.HandleRequest(
    TMARSRequestMock.Create(AHttpMethod, LURL, LHeaders, ABody)
  , Result.Response);
end;

function TMCPOAuthFixture.ParseContent(const ACall: TMCPCall): TJSONObject;
begin
  Result := TJSONObject.ParseJSONValue(ACall.Response.Content) as TJSONObject;
  Assert.IsNotNull(Result, 'response content is not a JSON object: ' + ACall.Response.Content);
end;

function TMCPOAuthFixture.RegisterTestClient(const ARedirectURI: string): string;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
begin
  LCall := SendRaw('POST', 'oauth/register', 'application/json'
  , '{"redirect_uris":["' + ARedirectURI + '"],"client_name":"Test MCP Client"}');
  Assert.AreEqual(201, LCall.Response.StatusCode, LCall.Response.Content);

  LJSON := ParseContent(LCall);
  try
    Result := LJSON.ReadStringValue('client_id');
    Assert.IsNotEmpty(Result);
  finally
    LJSON.Free;
  end;
end;

function TMCPOAuthFixture.AuthorizeAndGetCode(const AClientId, ARedirectURI,
  ACodeChallenge, APassword: string): string;
var
  LBody: string;
  LCall: TMCPCall;
  LLocation: string;
  LParam: string;
  LTokens: TArray<string>;
begin
  Result := '';
  LBody := 'username=guest&password=' + APassword
    + '&client_id=' + AClientId
    + '&redirect_uri=' + TNetEncoding.URL.Encode(ARedirectURI)
    + '&state=xyz'
    + '&code_challenge=' + ACodeChallenge
    + '&code_challenge_method=S256'
    + '&scope=mcp';

  LCall := SendRaw('POST', 'oauth/authorize', 'application/x-www-form-urlencoded', LBody);
  if LCall.Response.StatusCode <> 302 then
    Exit;

  LLocation := LCall.ResponseMock.GetHeaderValue('Location');
  Assert.StartsWith(ARedirectURI, LLocation);
  Assert.Contains(LLocation, 'state=xyz');

  for LParam in LLocation.Split(['?'])[1].Split(['&']) do
  begin
    LTokens := LParam.Split(['='], 2);
    if (Length(LTokens) = 2) and (LTokens[0] = 'code') then
      Exit(TNetEncoding.URL.Decode(LTokens[1]));
  end;
end;

procedure TMCPOAuthFixture.WellKnown_OpenIDConfiguration_ServedAsAlias;
var
  LResponseMock: TMARSResponseMock;
  LResponse: IMARSResponse;
  LRequest: IMARSRequest;
  LJSON: TJSONObject;
begin
  LResponseMock := TMARSResponseMock.Create;
  LResponse := LResponseMock;

  // HandleWellKnownRequest takes a const interface parameter: an inline
  // constructed mock would never be reference-counted (and leak)
  LRequest := TMARSRequestMock.Create(
    'GET', 'http://localhost:8080/.well-known/openid-configuration', [], '');
  Assert.IsTrue(TMCPOAuthMetadata.HandleWellKnownRequest(
    LRequest, LResponse, '/rest/default/oauth'));

  Assert.AreEqual(200, LResponse.StatusCode);
  LJSON := TJSONObject.ParseJSONValue(LResponse.Content) as TJSONObject;
  try
    Assert.AreEqual('http://localhost:8080', LJSON.ReadStringValue('issuer'));
    Assert.AreEqual('http://localhost:8080/rest/default/oauth/authorize'
    , LJSON.ReadStringValue('authorization_endpoint'));
  finally
    LJSON.Free;
  end;
end;

procedure TMCPOAuthFixture.BaseURL_SchemeOfTheConnection;

  function BaseURLOf(const AURL, AHost: string; const AHeaders: TMARSHeaders = []): string;
  var
    LRequest: IMARSRequest; // a new object passed to a const interface parameter would leak
  begin
    LRequest := TMARSRequestMock.Create('GET', AURL, [TMARSHeader.Create('Host', AHost)] + AHeaders, '');
    Result := TMCPOAuthMetadata.BaseURL(LRequest);
  end;

begin
  // no proxy: the scheme of the connection (IsSecure), default ports omitted
  Assert.AreEqual('http://localhost:8080', BaseURLOf('http://localhost:8080/rest/default/mcp', 'localhost'));
  Assert.AreEqual('https://localhost:8443', BaseURLOf('https://localhost:8443/rest/default/mcp', 'localhost'));
  Assert.AreEqual('https://mcp.example.com', BaseURLOf('https://mcp.example.com:443/rest/default/mcp', 'mcp.example.com'));
  // a reverse proxy wins
  Assert.AreEqual('https://public.example.com', BaseURLOf('http://localhost:8080/rest/default/mcp', 'localhost'
    , [TMARSHeader.Create('X-Forwarded-Proto', 'https'), TMARSHeader.Create('X-Forwarded-Host', 'public.example.com')]));

  try
    // a proxy that IsTrustedProxy refuses (the mock connection comes from 127.0.0.1)
    TMCPOAuthMetadata.IsTrustedProxy :=
      function (const ARemoteIP: string): Boolean
      begin
        Result := ARemoteIP = '10.0.0.1';
      end;
    Assert.AreEqual('http://localhost:8080', BaseURLOf('http://localhost:8080/rest/default/mcp', 'localhost'
      , [TMARSHeader.Create('X-Forwarded-Proto', 'https'), TMARSHeader.Create('X-Forwarded-Host', 'evil.example.com')]));
    TMCPOAuthMetadata.IsTrustedProxy :=
      function (const ARemoteIP: string): Boolean
      begin
        Result := ARemoteIP = '127.0.0.1';
      end;
    Assert.AreEqual('https://public.example.com', BaseURLOf('http://localhost:8080/rest/default/mcp', 'localhost'
      , [TMARSHeader.Create('X-Forwarded-Proto', 'https'), TMARSHeader.Create('X-Forwarded-Host', 'public.example.com')]));

    // PublicBaseURL wins over Host and X-Forwarded-*
    TMCPOAuthMetadata.PublicBaseURL := 'https://mcp.example.com/';
    Assert.AreEqual('https://mcp.example.com', BaseURLOf('http://localhost:8080/rest/default/mcp', 'evil.example.com'));
    Assert.AreEqual('https://mcp.example.com', BaseURLOf('http://localhost:8080/rest/default/mcp', 'localhost'
      , [TMARSHeader.Create('X-Forwarded-Proto', 'https'), TMARSHeader.Create('X-Forwarded-Host', 'evil.example.com')]));
  finally
    TMCPOAuthMetadata.IsTrustedProxy := nil;
    TMCPOAuthMetadata.PublicBaseURL := '';
  end;
end;

procedure TMCPOAuthFixture.WellKnown_UnknownDocument_Returns404;
var
  LResponseMock: TMARSResponseMock;
  LResponse: IMARSResponse;
  LUnknownRequest: IMARSRequest;
  LOtherRequest: IMARSRequest;
begin
  LResponseMock := TMARSResponseMock.Create;
  LResponse := LResponseMock;

  // unknown well-known documents must answer a clean 404 (not a 500 from the
  // engine), so OAuth discovery clients fall back to the next candidate URL
  LUnknownRequest := TMARSRequestMock.Create(
    'GET', 'http://localhost:8080/.well-known/whatever', [], '');
  Assert.IsTrue(TMCPOAuthMetadata.HandleWellKnownRequest(
    LUnknownRequest, LResponse, '/rest/default/oauth'));
  Assert.AreEqual(404, LResponse.StatusCode);

  // non well-known paths are not handled at all
  LOtherRequest := TMARSRequestMock.Create(
    'GET', 'http://localhost:8080/anything/else', [], '');
  Assert.IsFalse(TMCPOAuthMetadata.HandleWellKnownRequest(
    LOtherRequest, LResponse, '/rest/default/oauth'));
end;

procedure TMCPOAuthFixture.Unauthenticated_Returns401WithResourceMetadata;
var
  LCall: TMCPCall;
  LChallenge: string;
begin
  LCall := SendRaw('POST', 'mcpoauth', 'application/json'
  , '{"jsonrpc":"2.0","id":1,"method":"ping"}');
  Assert.IsTrue(LCall.Handled);
  Assert.AreEqual(401, LCall.Response.StatusCode);

  LChallenge := LCall.ResponseMock.GetHeaderValue('WWW-Authenticate');
  Assert.StartsWith('Bearer', LChallenge);
  Assert.Contains(LChallenge, '/.well-known/oauth-protected-resource/rest/mcptest/mcpoauth');
end;

procedure TMCPOAuthFixture.StaticJWT_StillWorks;
var
  LSecret: string;
  LToken: TMARSToken;
  LCall: TMCPCall;
begin
  // dual mode: a statically issued MARS JWT passes the OAuth-protected endpoint
  LSecret := TMARSToken.SecretFromParameters(FEngine.ApplicationByName('MCPTestApp').Parameters);
  LToken := {$IF Defined(MSWINDOWS) or Defined(LINUX) or Defined(FPC)}TMARSmORMotJWTToken{$ELSE}TMARSJOSEJWTToken{$IFEND}.Create(
    '', LSecret, JWT_ISSUER_PARAM_DEFAULT, JWT_DURATION_PARAM_DEFAULT);
  try
    LToken.SetUserNameAndRoles('static-user', ['standard']);
    LToken.Build(LSecret);

    LCall := SendRaw('POST', 'mcpoauth', 'application/json'
    , '{"jsonrpc":"2.0","id":1,"method":"ping"}', LToken.Token);
    Assert.AreEqual(200, LCall.Response.StatusCode);
  finally
    LToken.Free;
  end;
end;

procedure TMCPOAuthFixture.ExpiresIn_FollowsDurationInSeconds;
const
  REDIRECT_URI = 'http://localhost:9999/callback';
  VERIFIER = 'test-verifier-0123456789-0123456789-0123456789';
var
  LClientId: string;
  LCode: string;
  LCall: TMCPCall;
  LJSON: TJSONObject;
begin
  FEngine.ApplicationByName('MCPTestApp').Parameters.Values['JWT.Duration.InSeconds'] := 120;

  LClientId := RegisterTestClient(REDIRECT_URI);
  LCode := AuthorizeAndGetCode(LClientId, REDIRECT_URI
  , TMCPOAuthServer.ComputePKCES256(VERIFIER), 'secret');

  LCall := SendRaw('POST', 'oauth/token', 'application/x-www-form-urlencoded'
  , 'grant_type=authorization_code&code=' + LCode
    + '&redirect_uri=' + TNetEncoding.URL.Encode(REDIRECT_URI)
    + '&client_id=' + LClientId
    + '&code_verifier=' + VERIFIER);
  Assert.AreEqual(200, LCall.Response.StatusCode, LCall.Response.Content);

  LJSON := ParseContent(LCall);
  try
    Assert.AreEqual(120, LJSON.GetValue<Integer>('expires_in'));
  finally
    LJSON.Free;
  end;
end;

procedure TMCPOAuthFixture.FullFlow_RegisterAuthorizeTokenCall;
const
  REDIRECT_URI = 'http://localhost:9999/callback';
  VERIFIER = 'test-verifier-0123456789-0123456789-0123456789';
var
  LClientId: string;
  LCode: string;
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LAccessToken: string;
  LMCPCall: TMCPCall;
begin
  LClientId := RegisterTestClient(REDIRECT_URI);

  LCode := AuthorizeAndGetCode(LClientId, REDIRECT_URI
  , TMCPOAuthServer.ComputePKCES256(VERIFIER), 'secret');
  Assert.IsNotEmpty(LCode, 'authorization code expected');

  LCall := SendRaw('POST', 'oauth/token', 'application/x-www-form-urlencoded'
  , 'grant_type=authorization_code&code=' + LCode
    + '&redirect_uri=' + TNetEncoding.URL.Encode(REDIRECT_URI)
    + '&client_id=' + LClientId
    + '&code_verifier=' + VERIFIER);
  Assert.AreEqual(200, LCall.Response.StatusCode, LCall.Response.Content);

  LJSON := ParseContent(LCall);
  try
    Assert.AreEqual('Bearer', LJSON.ReadStringValue('token_type'));
    Assert.IsNotEmpty(LJSON.ReadStringValue('refresh_token'));

    LAccessToken := LJSON.ReadStringValue('access_token');
    Assert.IsNotEmpty(LAccessToken);

    // the access token opens the OAuth-protected MCP endpoint
    LMCPCall := SendRaw('POST', 'mcpoauth', 'application/json'
    , '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"oauth_tool","arguments":{}}}'
    , LAccessToken);
    Assert.AreEqual(200, LMCPCall.Response.StatusCode);
    Assert.Contains(LMCPCall.Response.Content, 'oauth-ok');
  finally
    LJSON.Free;
  end;
end;

procedure TMCPOAuthFixture.WrongVerifier_InvalidGrant;
const
  REDIRECT_URI = 'http://localhost:9999/callback';
var
  LClientId: string;
  LCode: string;
  LCall: TMCPCall;
  LJSON: TJSONObject;
begin
  LClientId := RegisterTestClient(REDIRECT_URI);
  LCode := AuthorizeAndGetCode(LClientId, REDIRECT_URI
  , TMCPOAuthServer.ComputePKCES256('right-verifier-0123456789-0123456789'), 'secret');
  Assert.IsNotEmpty(LCode);

  LCall := SendRaw('POST', 'oauth/token', 'application/x-www-form-urlencoded'
  , 'grant_type=authorization_code&code=' + LCode
    + '&redirect_uri=' + TNetEncoding.URL.Encode(REDIRECT_URI)
    + '&client_id=' + LClientId
    + '&code_verifier=wrong-verifier-0123456789-0123456789');
  Assert.AreEqual(400, LCall.Response.StatusCode);

  LJSON := ParseContent(LCall);
  try
    Assert.AreEqual('invalid_grant', LJSON.ReadStringValue('error'));
  finally
    LJSON.Free;
  end;
end;

procedure TMCPOAuthFixture.WithoutPKCE_Refused;
const
  REDIRECT_URI = 'http://localhost:9999/callback';
var
  LClientId: string;
  LQuery: string;
  LCall: TMCPCall;
begin
  LClientId := RegisterTestClient(REDIRECT_URI);
  LQuery := 'client_id=' + LClientId + '&redirect_uri=' + TNetEncoding.URL.Encode(REDIRECT_URI);

  // the login page: no challenge, or a method other than S256
  LCall := SendRaw('GET', 'oauth/authorize?' + LQuery + '&response_type=code', 'text/html', '');
  Assert.Contains(LCall.Response.Content, 'PKCE required');
  Assert.IsFalse(LCall.Response.Content.Contains('name="password"'), 'no login form');
  LCall := SendRaw('GET', 'oauth/authorize?' + LQuery + '&response_type=code&code_challenge=abc&code_challenge_method=plain'
    , 'text/html', '');
  Assert.Contains(LCall.Response.Content, 'PKCE required');

  // the login itself, with the right credentials: no code without a challenge
  LCall := SendRaw('POST', 'oauth/authorize', 'application/x-www-form-urlencoded'
    , 'username=guest&password=secret&state=xyz&' + LQuery);
  Assert.AreEqual(400, LCall.Response.StatusCode, LCall.Response.Content);
  Assert.Contains(LCall.Response.Content, 'PKCE required');
  Assert.IsEmpty(LCall.ResponseMock.GetHeaderValue('Location'), 'no redirect with a code');
end;

procedure TMCPOAuthFixture.WrongPassword_ReRendersLoginPage;
const
  REDIRECT_URI = 'http://localhost:9999/callback';
var
  LClientId: string;
  LCode: string;
begin
  LClientId := RegisterTestClient(REDIRECT_URI);
  LCode := AuthorizeAndGetCode(LClientId, REDIRECT_URI
  , TMCPOAuthServer.ComputePKCES256('any-verifier-0123456789-0123456789'), 'wrong-password');
  Assert.IsEmpty(LCode, 'no authorization code expected with wrong credentials');
end;

procedure TMCPOAuthFixture.RefreshToken_RotatesAndWorks;
const
  REDIRECT_URI = 'http://localhost:9999/callback';
  VERIFIER = 'refresh-verifier-0123456789-0123456789';
var
  LClientId: string;
  LCode: string;
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LRefreshToken: string;
  LRefreshCall: TMCPCall;
  LRefreshJSON: TJSONObject;
  LNewAccess: string;
  LMCPCall: TMCPCall;
  LReplayCall: TMCPCall;
begin
  LClientId := RegisterTestClient(REDIRECT_URI);
  LCode := AuthorizeAndGetCode(LClientId, REDIRECT_URI
  , TMCPOAuthServer.ComputePKCES256(VERIFIER), 'secret');

  LCall := SendRaw('POST', 'oauth/token', 'application/x-www-form-urlencoded'
  , 'grant_type=authorization_code&code=' + LCode
    + '&redirect_uri=' + TNetEncoding.URL.Encode(REDIRECT_URI)
    + '&client_id=' + LClientId
    + '&code_verifier=' + VERIFIER);
  LJSON := ParseContent(LCall);
  LRefreshToken := '';
  try
    LRefreshToken := LJSON.ReadStringValue('refresh_token');
  finally
    LJSON.Free;
  end;

  // exchange the refresh token
  LRefreshCall := SendRaw('POST', 'oauth/token', 'application/x-www-form-urlencoded'
  , 'grant_type=refresh_token&refresh_token=' + LRefreshToken + '&client_id=' + LClientId);
  Assert.AreEqual(200, LRefreshCall.Response.StatusCode, LRefreshCall.Response.Content);

  LRefreshJSON := ParseContent(LRefreshCall);
  try
    LNewAccess := LRefreshJSON.ReadStringValue('access_token');
    Assert.IsNotEmpty(LNewAccess);
    Assert.AreNotEqual(LRefreshToken, LRefreshJSON.ReadStringValue('refresh_token'), 'refresh token must rotate');

    LMCPCall := SendRaw('POST', 'mcpoauth', 'application/json'
    , '{"jsonrpc":"2.0","id":1,"method":"ping"}', LNewAccess);
    Assert.AreEqual(200, LMCPCall.Response.StatusCode);
  finally
    LRefreshJSON.Free;
  end;

  // rotation: the old refresh token is now invalid
  LReplayCall := SendRaw('POST', 'oauth/token', 'application/x-www-form-urlencoded'
  , 'grant_type=refresh_token&refresh_token=' + LRefreshToken + '&client_id=' + LClientId);
  Assert.AreEqual(400, LReplayCall.Response.StatusCode);
end;

procedure TMCPResourceFixture.Post_ResourcesRead_Works;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LValue: string;
begin
  LCall := SendMCP('POST',
    '{"jsonrpc":"2.0","id":1,"method":"resources/read","params":{"uri":"info://server"}}');
  Assert.AreEqual(200, LCall.Response.StatusCode);

  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<string>('result.contents[0].text', LValue), LJSON.ToJSON);
    Assert.AreEqual('test-server-info', LValue);
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Post_PromptsGet_Works;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LValue: string;
begin
  LCall := SendMCP('POST',
    '{"jsonrpc":"2.0","id":1,"method":"prompts/get","params":{"name":"greet","arguments":{"name":"Andrea"}}}');
  Assert.AreEqual(200, LCall.Response.StatusCode);

  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<string>('result.messages[0].content.text', LValue), LJSON.ToJSON);
    Assert.Contains(LValue, 'Andrea');
  finally
    LJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Auth_Resource_HiddenWithoutAdminRole;
var
  LListCall: TMCPCall;
  LListJSON: TJSONObject;
  LResources: TJSONArray;
  LReadCall: TMCPCall;
  LReadJSON: TJSONObject;
  LCode: Integer;
begin
  LListCall := SendMCP('POST', '{"jsonrpc":"2.0","id":1,"method":"resources/list"}');
  LListJSON := ParseContent(LListCall);
  try
    Assert.IsTrue(LListJSON.TryGetValue<TJSONArray>('result.resources', LResources), LListJSON.ToJSON);
    Assert.IsFalse(HasItemValue(LResources, 'uri', 'secret://data'), LListJSON.ToJSON);
    Assert.IsTrue(HasItemValue(LResources, 'uri', 'info://server'), LListJSON.ToJSON);
  finally
    LListJSON.Free;
  end;

  LReadCall := SendMCP('POST',
    '{"jsonrpc":"2.0","id":2,"method":"resources/read","params":{"uri":"secret://data"}}');
  LReadJSON := ParseContent(LReadCall);
  try
    Assert.IsTrue(LReadJSON.TryGetValue<Integer>('error.code', LCode));
    Assert.AreEqual(MCP_RESOURCE_NOT_FOUND, LCode);
  finally
    LReadJSON.Free;
  end;
end;

procedure TMCPResourceFixture.Auth_Resource_ReadableWithAdminRole;
var
  LCall: TMCPCall;
  LJSON: TJSONObject;
  LValue: string;
begin
  LCall := SendMCP('POST',
    '{"jsonrpc":"2.0","id":1,"method":"resources/read","params":{"uri":"secret://data"}}'
  , MintToken('andrea', ['standard', 'admin']));

  LJSON := ParseContent(LCall);
  try
    Assert.IsTrue(LJSON.TryGetValue<string>('result.contents[0].text', LValue), LJSON.ToJSON);
    Assert.AreEqual('classified-resource', LValue);
  finally
    LJSON.Free;
  end;
end;

function StoredRefreshExpiration(const AFile: string): string;
var
  LStore: TJSONObject;
  LTokens: TJSONArray;
begin
  LStore := TJSONObject.ParseJSONValue(TFile.ReadAllText(AFile, TEncoding.UTF8)) as TJSONObject;
  try
    LTokens := LStore.GetValue<TJSONArray>('refreshTokens');
    Assert.AreEqual(1, LTokens.Count, 'one refresh token in the store');
    Result := (LTokens.Items[0] as TJSONObject).ReadStringValue('expiresAt');
  finally
    LStore.Free;
  end;
end;

procedure TMCPOAuthFixture.RefreshToken_KeepsItsExpiration;
const
  REDIRECT_URI = 'http://localhost:9999/callback';
  VERIFIER = 'expiry-verifier-0123456789-0123456789';
var
  LStoreFile: string;
  LClientId: string;
  LCode: string;
  LJSON: TJSONObject;
  LRefreshToken: string;
  LExpiration: string;
  LRefreshCall: TMCPCall;
begin
  LStoreFile := TPath.Combine(TPath.GetTempPath
  , 'mars-mcp-oauth-test-' + TGUID.NewGuid.ToString + '.json');
  TMCPOAuthServer.ResetState;
  TMCPOAuthServer.SetPersistenceFile(LStoreFile);
  try
    LClientId := RegisterTestClient(REDIRECT_URI);
    LCode := AuthorizeAndGetCode(LClientId, REDIRECT_URI
    , TMCPOAuthServer.ComputePKCES256(VERIFIER), 'secret');
    LJSON := ParseContent(SendRaw('POST', 'oauth/token', 'application/x-www-form-urlencoded'
    , 'grant_type=authorization_code&code=' + LCode
      + '&redirect_uri=' + TNetEncoding.URL.Encode(REDIRECT_URI)
      + '&client_id=' + LClientId
      + '&code_verifier=' + VERIFIER));
    LRefreshToken := '';
    try
      LRefreshToken := LJSON.ReadStringValue('refresh_token');
    finally
      LJSON.Free;
    end;
    LExpiration := StoredRefreshExpiration(LStoreFile);

    Sleep(50);
    LRefreshCall := SendRaw('POST', 'oauth/token', 'application/x-www-form-urlencoded'
    , 'grant_type=refresh_token&refresh_token=' + LRefreshToken + '&client_id=' + LClientId);
    Assert.AreEqual(200, LRefreshCall.Response.StatusCode, LRefreshCall.Response.Content);
    Assert.AreEqual(LExpiration, StoredRefreshExpiration(LStoreFile), 'the new refresh token expires when the old one did');
    Assert.IsFalse(TFile.Exists(LStoreFile + '.tmp'), 'no temporary file left');
  finally
    TMCPOAuthServer.SetPersistenceFile('');
    TMCPOAuthServer.ResetState;
    if TFile.Exists(LStoreFile) then
      TFile.Delete(LStoreFile);
  end;
end;

procedure TMCPOAuthFixture.Register_LimitOfClients;
const
  REDIRECT_URI = 'http://localhost:9999/callback';
  BODY = '{"client_name":"Test Client","redirect_uris":["' + REDIRECT_URI + '"]}';
var
  LStoreFile: string;
  LCall: TMCPCall;
  LStore: string;
begin
  LStoreFile := TPath.Combine(TPath.GetTempPath
  , 'mars-mcp-oauth-test-' + TGUID.NewGuid.ToString + '.json');
  // two registrations of long ago: one never used, one with a refresh token
  TFile.WriteAllText(LStoreFile,
      '{"clients":['
    + '{"clientId":"unused","clientName":"","redirectURIs":["' + REDIRECT_URI + '"],"issuedAt":"2020-01-01T00:00:00.000Z"},'
    + '{"clientId":"inuse","clientName":"","redirectURIs":["' + REDIRECT_URI + '"],"issuedAt":"2020-01-01T00:00:00.000Z"}],'
    + '"refreshTokens":[{"token":"t1","clientId":"inuse","scope":"","userName":"user","roles":"standard",'
    + '"expiresAt":"2999-01-01T00:00:00.000Z"}]}', TEncoding.UTF8);
  TMCPOAuthServer.ResetState;
  TMCPOAuthServer.SetPersistenceFile(LStoreFile);
  TMCPOAuthServer.MaxClients := 2;
  try
    // the unused one makes room
    Assert.AreEqual(201, SendRaw('POST', 'oauth/register', 'application/json', BODY).Response.StatusCode);
    // full: a new registration and the one in use
    LCall := SendRaw('POST', 'oauth/register', 'application/json', BODY);
    Assert.AreEqual(429, LCall.Response.StatusCode, LCall.Response.Content);

    LStore := TFile.ReadAllText(LStoreFile, TEncoding.UTF8);
    Assert.DoesNotContain(LStore, '"unused"');
    Assert.Contains(LStore, '"inuse"');
  finally
    TMCPOAuthServer.MaxClients := 1000;
    TMCPOAuthServer.SetPersistenceFile('');
    TMCPOAuthServer.ResetState;
    if TFile.Exists(LStoreFile) then
      TFile.Delete(LStoreFile);
  end;
end;

procedure TMCPOAuthFixture.Persistence_ClientsSurviveRestart;
const
  REDIRECT_URI = 'http://localhost:9999/callback';
var
  LStoreFile: string;
  LClientId: string;
  LCode: string;
begin
  LStoreFile := TPath.Combine(TPath.GetTempPath
  , 'mars-mcp-oauth-test-' + TGUID.NewGuid.ToString + '.json');
  TMCPOAuthServer.SetPersistenceFile(LStoreFile);
  try
    LClientId := RegisterTestClient(REDIRECT_URI);

    // simulate a server restart: in-memory stores wiped, file kept
    TMCPOAuthServer.ResetState;

    // the client is transparently reloaded from the persistence file
    LCode := AuthorizeAndGetCode(LClientId, REDIRECT_URI
    , TMCPOAuthServer.ComputePKCES256('persist-verifier-0123456789-0123456789'), 'secret');
    Assert.IsNotEmpty(LCode, 'client must survive the simulated restart');
  finally
    TMCPOAuthServer.SetPersistenceFile('');
    TMCPOAuthServer.ResetState;
    if TFile.Exists(LStoreFile) then
      TFile.Delete(LStoreFile);
  end;
end;

procedure TMCPOAuthFixture.AuthorizePage_DefaultContainsMARSFooter;
const
  REDIRECT_URI = 'http://localhost:9999/callback';
var
  LClientId: string;
  LCall: TMCPCall;
begin
  LClientId := RegisterTestClient(REDIRECT_URI);

  LCall := SendRaw('GET', 'oauth/authorize?client_id=' + LClientId
    + '&redirect_uri=' + TNetEncoding.URL.Encode(REDIRECT_URI)
    + '&response_type=code&scope=mcp&code_challenge=abc&code_challenge_method=S256', 'text/html', '');
  Assert.AreEqual(200, LCall.Response.StatusCode, LCall.Response.Content);
  Assert.Contains(LCall.Response.Content, 'Test MCP Client');
  Assert.Contains(LCall.Response.Content, '(scope: mcp)');
  Assert.Contains(LCall.Response.Content, 'name="client_id" value="' + LClientId + '"');

  // 'built with MARS-Curiosity' badge linking to the project home
  Assert.Contains(LCall.Response.Content, 'github.com/andrea-magni/MARS');
  Assert.Contains(LCall.Response.Content, 'built with MARS-Curiosity');

  // every placeholder must have been substituted
  Assert.IsFalse(LCall.Response.Content.Contains('{client_name}'), 'unreplaced {client_name}');
  Assert.IsFalse(LCall.Response.Content.Contains('{hidden_fields}'), 'unreplaced {hidden_fields}');
  Assert.IsFalse(LCall.Response.Content.Contains('{mars_footer}'), 'unreplaced {mars_footer}');
end;

procedure TMCPOAuthFixture.AuthorizePage_TemplateFileOverride;
const
  REDIRECT_URI = 'http://localhost:9999/callback';
var
  LTemplateFile: string;
  LClientId: string;
  LCall: TMCPCall;
  LCode: string;
begin
  LTemplateFile := TPath.Combine(TPath.GetTempPath
  , 'mars-mcp-oauth-authorize-' + TGUID.NewGuid.ToString + '.html');
  TFile.WriteAllText(LTemplateFile
  , '<html><body><h1>ACME corporate login</h1><p>{client_name}</p>'
    + '<form method="post" action="authorize">{hidden_fields}</form>'
    + '{mars_footer}</body></html>'
  , TEncoding.UTF8);
  TMCPOAuthServer.SetAuthorizePageTemplateFile(LTemplateFile);
  try
    LClientId := RegisterTestClient(REDIRECT_URI);

    LCall := SendRaw('GET', 'oauth/authorize?client_id=' + LClientId
      + '&redirect_uri=' + TNetEncoding.URL.Encode(REDIRECT_URI)
      + '&response_type=code&code_challenge=abc&code_challenge_method=S256', 'text/html', '');
    Assert.AreEqual(200, LCall.Response.StatusCode, LCall.Response.Content);
    Assert.Contains(LCall.Response.Content, 'ACME corporate login');
    Assert.Contains(LCall.Response.Content, 'Test MCP Client');
    Assert.Contains(LCall.Response.Content, 'name="client_id" value="' + LClientId + '"');
    Assert.Contains(LCall.Response.Content, 'built with MARS-Curiosity');

    // the on-disk template must still yield a working flow end to end
    LCode := AuthorizeAndGetCode(LClientId, REDIRECT_URI
    , TMCPOAuthServer.ComputePKCES256('template-verifier-0123456789-0123456789'), 'secret');
    Assert.IsNotEmpty(LCode);
  finally
    TMCPOAuthServer.SetAuthorizePageTemplateFile('');
    TFile.Delete(LTemplateFile);
  end;
end;

{ TAppHost }

function TAppHost.ShowChart: TSumRec;
begin
  Result.a := 1;
  Result.b := 2;
  Result.total := 3;
end;

function TAppHost.RefreshChart: TSumRec;
begin
  Result := ShowChart;
end;

function TAppHost.PlainTool: string;
begin
  Result := 'plain';
end;

function TAppHost.TaggedTool: string;
begin
  Result := 'tagged';
end;

function TAppHost.ChartView: string;
begin
  Result := '<!DOCTYPE html><html><body>chart</body></html>';
end;

function TAppHost.PlainResource: string;
begin
  Result := 'plain resource';
end;

function TBadAppURIHost.View: string;
begin
  Result := '';
end;

function TBadVisibilityHost.T: string;
begin
  Result := '';
end;

function TBadMetaHost.T: string;
begin
  Result := '';
end;

{ TMCPAppsFixture }

procedure TMCPAppsFixture.Setup;
begin
  FHost := TAppHost.Create;
  FDispatcher := TMCPDispatcher.Create(FHost, 'AppServer', '1.0.0', '');
end;

procedure TMCPAppsFixture.Teardown;
begin
  FreeAndNil(FDispatcher);
  FreeAndNil(FHost);
end;

function TMCPAppsFixture.ParseAndHandle(const AJSON: string): TJSONObject;
var
  LMessage: TJSONValue;
begin
  LMessage := TJSONObject.ParseJSONValue(AJSON);
  try
    Result := FDispatcher.HandleMessage(LMessage);
  finally
    LMessage.Free;
  end;
end;

function TMCPAppsFixture.ToolMeta(const AToolsResponse: TJSONObject; const AName: string): TJSONObject;
var
  LTools: TJSONArray;
  LTool: TJSONValue;
begin
  Result := nil;
  Assert.IsTrue(AToolsResponse.TryGetValue<TJSONArray>('result.tools', LTools), AToolsResponse.ToJSON);
  for LTool in LTools do
    if (LTool as TJSONObject).GetValue<string>('name') = AName then
      Exit(TJSONObject(LTool).GetValue('_meta') as TJSONObject); // nil when missing
  Assert.Fail('tool not listed: ' + AName);
end;

procedure TMCPAppsFixture.ToolsList_ResourceUriAndLegacyKey;
var
  LResponse: TJSONObject;
  LMeta: TJSONObject;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"tools/list"}');
  try
    LMeta := ToolMeta(LResponse, 'show_chart');
    Assert.IsNotNull(LMeta, '_meta expected');
    Assert.AreEqual('ui://charts/view.html', LMeta.GetValue<string>('ui.resourceUri'));
    // deprecated flat key, written as the reference SDK does
    Assert.IsNotNull(LMeta.GetValue('ui/resourceUri'), 'legacy key');
    Assert.AreEqual('ui://charts/view.html', LMeta.GetValue('ui/resourceUri').Value);
    Assert.IsNull((LMeta.GetValue('ui') as TJSONObject).GetValue('visibility'), 'default visibility left implicit');
  finally
    LResponse.Free;
  end;
end;

procedure TMCPAppsFixture.ToolsList_AppOnlyVisibility;
var
  LResponse: TJSONObject;
  LMeta: TJSONObject;
  LVisibility: TJSONArray;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"tools/list"}');
  try
    // still listed by the server: hiding app-only tools from the model is up to the host
    LMeta := ToolMeta(LResponse, 'refresh_chart');
    Assert.IsNotNull(LMeta);
    LVisibility := LMeta.GetValue<TJSONArray>('ui.visibility');
    Assert.AreEqual(1, LVisibility.Count);
    Assert.AreEqual('app', LVisibility.Items[0].Value);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPAppsFixture.ToolsList_NoMetaWithoutAttributes;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"tools/list"}');
  try
    Assert.IsNull(ToolMeta(LResponse, 'plain_tool'), 'no _meta for a plain tool');
  finally
    LResponse.Free;
  end;
end;

procedure TMCPAppsFixture.ToolsList_MetaMergedWithUIAttributes;
var
  LResponse: TJSONObject;
  LMeta: TJSONObject;
  LVisibility: TJSONArray;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"tools/list"}');
  try
    LMeta := ToolMeta(LResponse, 'tagged_tool');
    Assert.IsNotNull(LMeta);
    Assert.AreEqual(1, LMeta.GetValue<Integer>('custom.a'), 'generic metadata kept');
    Assert.AreEqual('ui://charts/view.html', LMeta.GetValue<string>('ui.resourceUri'), 'added by [MCPToolUI]');
    LVisibility := LMeta.GetValue<TJSONArray>('ui.visibility');
    Assert.AreEqual(1, LVisibility.Count, 'ui object merged, not replaced');
    Assert.AreEqual('model', LVisibility.Items[0].Value);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPAppsFixture.ResourcesList_AppResourceMeta;
var
  LResources: TJSONArray;
  LItem: TJSONValue;
  LView: TJSONObject;
  LResponse: TJSONObject;
  LCSP: TJSONObject;
  LResourceDomains: TJSONArray;
begin
  LResponse := ParseAndHandle('{"jsonrpc":"2.0","id":1,"method":"resources/list"}');
  try
    Assert.IsTrue(LResponse.TryGetValue<TJSONArray>('result.resources', LResources), LResponse.ToJSON);
    LView := nil;
    for LItem in LResources do
      if LItem.GetValue<string>('uri') = 'ui://charts/view.html' then
        LView := LItem as TJSONObject;
    Assert.IsNotNull(LView, 'ui:// resource listed');
    Assert.AreEqual('chart_view', LView.GetValue<string>('name'));
    Assert.AreEqual(MCP_APP_MIME_TYPE, LView.GetValue<string>('mimeType'));

    LCSP := LView.GetValue<TJSONObject>('_meta.ui.csp');
    Assert.AreEqual(1, LCSP.GetValue<TJSONArray>('connectDomains').Count);
    Assert.AreEqual('https://api.example.com', LCSP.GetValue<TJSONArray>('connectDomains').Items[0].Value);
    LResourceDomains := LCSP.GetValue<TJSONArray>('resourceDomains');
    Assert.AreEqual(2, LResourceDomains.Count, 'comma separated list');
    Assert.AreEqual('https://*.cloudflare.com', LResourceDomains.Items[1].Value, 'trimmed');
    Assert.IsNull(LCSP.GetValue('frameDomains'), 'empty lists omitted');
    Assert.IsTrue(LView.GetValue<Boolean>('_meta.ui.prefersBorder'));
    Assert.IsNotNull(LView.GetValue<TJSONObject>('_meta.ui.permissions').GetValue('clipboardWrite'), '[MCPMeta] merged');
  finally
    LResponse.Free;
  end;
end;

procedure TMCPAppsFixture.ResourcesRead_AppResourceContents;
var
  LResponse: TJSONObject;
  LContent: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"resources/read","params":{"uri":"ui://charts/view.html"}}');
  try
    LContent := LResponse.GetValue<TJSONObject>('result.contents[0]');
    Assert.AreEqual('ui://charts/view.html', LContent.GetValue<string>('uri'));
    Assert.AreEqual(MCP_APP_MIME_TYPE, LContent.GetValue<string>('mimeType'));
    Assert.AreEqual('<!DOCTYPE html><html><body>chart</body></html>', LContent.GetValue<string>('text'));
    // hosts read the security and rendering settings from the contents
    Assert.AreEqual('https://api.example.com', LContent.GetValue<TJSONArray>('_meta.ui.csp.connectDomains').Items[0].Value);
    Assert.IsTrue(LContent.GetValue<Boolean>('_meta.ui.prefersBorder'));
  finally
    LResponse.Free;
  end;
end;

procedure TMCPAppsFixture.ResourcesRead_NoMetaWithoutAttributes;
var
  LResponse: TJSONObject;
  LContent: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"resources/read","params":{"uri":"info://plain"}}');
  try
    LContent := LResponse.GetValue<TJSONObject>('result.contents[0]');
    Assert.AreEqual('plain resource', LContent.GetValue<string>('text'));
    Assert.IsNull(LContent.GetValue('_meta'));
  finally
    LResponse.Free;
  end;
end;

procedure TMCPAppsFixture.ToolsCall_StructuredContentForTheView;
var
  LResponse: TJSONObject;
begin
  LResponse := ParseAndHandle(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"show_chart","arguments":{}}}');
  try
    // the host passes content and structuredContent to the view (ui/notifications/tool-result)
    Assert.IsNotEmpty(LResponse.GetValue<string>('result.content[0].text'), 'text fallback');
    Assert.AreEqual(3.0, LResponse.GetValue<Double>('result.structuredContent.total'), 0.0001);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPAppsFixture.InvalidDeclarationsRefused;
var
  LHost: TObject;
begin
  Assert.WillRaise(
    procedure
    begin
      LHost := TBadAppURIHost.Create;
      try
        TMCPDispatcher.Create(LHost, 'Bad', '1.0.0', '').Free;
      finally
        LHost.Free;
      end;
    end
  , EMCPError, 'MCPAppResource needs a ui:// URI');
  Assert.WillRaise(
    procedure
    begin
      LHost := TBadVisibilityHost.Create;
      try
        TMCPDispatcher.Create(LHost, 'Bad', '1.0.0', '').Free;
      finally
        LHost.Free;
      end;
    end
  , EMCPError, 'unknown visibility value');
  Assert.WillRaise(
    procedure
    begin
      LHost := TBadMetaHost.Create;
      try
        TMCPDispatcher.Create(LHost, 'Bad', '1.0.0', '').Free;
      finally
        LHost.Free;
      end;
    end
  , EMCPError, '[MCPMeta] must be a JSON object');
end;

{ TMCPStdioFixture }

procedure TMCPStdioFixture.SessionOverStreams;
var
  LServer: TMCPStdioServer;
  LHost: TTestToolHost;
  LInput, LOutput: TBytesStream;
  LLines: TArray<string>;
  LAnswer: TJSONObject;
begin
  LHost := TTestToolHost.Create;
  LServer := TMCPStdioServer.Create(TMCPDispatcher.Create(LHost, 'StdioServer', '1.2.3'), True);
  // a message per line (LF or CRLF), a notification, an empty line, a line that is not JSON;
  // UTF-8 both ways
  LInput := TBytesStream.Create(TEncoding.UTF8.GetBytes(
    '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18",'
    + '"capabilities":{},"clientInfo":{"name":"test","version":"1"}}}'#13#10
    + '{"jsonrpc":"2.0","method":"notifications/initialized"}'#10
    + #10
    + '{"jsonrpc":"2.0","id":2,"method":"tools/list"}'#10
    + '{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"say_hello","arguments":{"name":"Zo' + #$00EB + '"}}}'#10
    + 'not json'));
  LOutput := TBytesStream.Create;
  try
    LServer.Run(LInput, LOutput);
    LLines := TEncoding.UTF8.GetString(Copy(LOutput.Bytes, 0, LOutput.Size)).TrimRight([#10]).Split([#10]);
    // no answer to the notification and to the empty line
    Assert.AreEqual<Integer>(4, Length(LLines), string.Join(' | ', LLines));

    LAnswer := TJSONValue.ParseJSONValue(LLines[0]) as TJSONObject;
    try
      Assert.AreEqual(1, LAnswer.GetValue<Integer>('id'));
      Assert.AreEqual('StdioServer', LAnswer.GetValue<string>('result.serverInfo.name'));
    finally
      LAnswer.Free;
    end;
    Assert.Contains(LLines[1], '"say_hello"');
    LAnswer := TJSONValue.ParseJSONValue(LLines[2]) as TJSONObject;
    try
      Assert.AreEqual(3, LAnswer.GetValue<Integer>('id'));
      Assert.AreEqual('Hello, Zo' + #$00EB + '!', LAnswer.GetValue<TJSONArray>('result.content').Items[0].GetValue<string>('text'));
    finally
      LAnswer.Free;
    end;
    // the line that is not JSON: a parse error
    Assert.Contains(LLines[3], '-32700');
  finally
    LOutput.Free;
    LInput.Free;
    LServer.Free;
    LHost.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPStdioFixture);
  TDUnitX.RegisterTestFixture(TMCPDispatcherFixture);
  TDUnitX.RegisterTestFixture(TMCPResourcesPromptsFixture);
{$IF Defined(MARS_FIREDAC) or Defined(FPC)}
  TDUnitX.RegisterTestFixture(TMCPDataDispatcherFixture);
{$ENDIF}
  TDUnitX.RegisterTestFixture(TMCPResourceFixture);
  TDUnitX.RegisterTestFixture(TMCPOAuthFixture);
  TDUnitX.RegisterTestFixture(TMCPAppsFixture);

end.
