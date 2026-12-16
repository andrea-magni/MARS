(*
  Copyright 2026, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS

  Model Context Protocol (MCP) support: JSON-RPC 2.0 dispatcher exposing
  [MCPTool]-annotated methods of an object instance as MCP tools.
  Reference: https://modelcontextprotocol.io/specification/2025-06-18
*)
unit MARS.MCP;

{$I MARS.inc}

interface

uses
  System.Classes, System.SysUtils, System.Generics.Collections, System.JSON, System.SyncObjs
, System.Rtti, System.TypInfo
, MARS.Core.JSON, MARS.Utils.Parameters
, MARS.MCP.Attributes
;

{$I MARS.FPC.RTTI.inc}

const
  // Two eras of the protocol, both served (a "dual-era" server):
  // - legacy (2025-06-18 and earlier): a session opened by the initialize handshake;
  // - modern (2026-07-28): no handshake, every request carries its protocol version and the
  //   capabilities of the client in params._meta, and server/discover advertises the server.
  // The era of a request is in its body: a modern version in _meta, or the server/discover method.
  MCP_PROTOCOL_VERSION = '2025-06-18'; // the default of the initialize handshake
  MCP_SUPPORTED_PROTOCOL_VERSIONS: array [0..2] of string =
    ('2025-06-18', '2025-03-26', '2024-11-05');
  MCP_MODERN_PROTOCOL_VERSION = '2026-07-28';

  MCP_META = '_meta';
  MCP_META_PROTOCOL_VERSION = 'io.modelcontextprotocol/protocolVersion';
  MCP_META_SERVER_INFO = 'io.modelcontextprotocol/serverInfo';
  MCP_METHOD_DISCOVER = 'server/discover';

  JSONRPC_VERSION = '2.0';

  JSONRPC_PARSE_ERROR      = -32700;
  JSONRPC_INVALID_REQUEST  = -32600;
  JSONRPC_METHOD_NOT_FOUND = -32601;
  JSONRPC_INVALID_PARAMS   = -32602;
  JSONRPC_INTERNAL_ERROR   = -32603;

  MCP_RESOURCE_NOT_FOUND   = -32002; // legacy: a modern request gets JSONRPC_INVALID_PARAMS
  // modern errors (the range the specification reserves for itself); HTTP: 400 Bad Request
  MCP_HEADER_MISMATCH              = -32020;
  MCP_UNSUPPORTED_PROTOCOL_VERSION = -32022;

type
  EMCPError = class(Exception)
  private
    FCode: Integer;
    FData: string;
  public
    constructor Create(const ACode: Integer; const AMessage: string; const AData: string = '');
    property Code: Integer read FCode;
    // the "data" member of the error: JSON text, '' for none
    property Data: string read FData;
  end;

  TMCPTool = record
    Name: string;
    Description: string;
    RttiMethod: TRttiMethod;
    Meta: string; // "_meta" JSON object ('' = none), see BuildMeta
  end;

  TMCPResourceInfo = record
    URI: string;
    Name: string;
    Description: string;
    MimeType: string;
    RttiMethod: TRttiMethod;
    Meta: string; // "_meta" JSON object ('' = none), see BuildMeta
    function IsTemplate: Boolean; // URI contains {param} placeholders
  end;

  TMCPPromptInfo = record
    Name: string;
    Description: string;
    RttiMethod: TRttiMethod;
  end;

  TMCPCapabilities = record
    Tools: TArray<TMCPTool>;
    Resources: TArray<TMCPResourceInfo>;
    Prompts: TArray<TMCPPromptInfo>;
  end;

  // returns False to hide a tool from tools/list and reject tools/call
  // (rejected calls answer as if the tool did not exist)
  TMCPToolFilterFunc = reference to function (const ATool: TMCPTool): Boolean;

  // same purpose, for resources and prompts (evaluated on the backing method)
  TMCPMethodFilterFunc = reference to function (const AMethod: TRttiMethod): Boolean;

  TMCPDispatcher = class
  private
    FInstance: TObject;
    FServerName: string;
    FServerVersion: string;
    FInstructions: string;
    FCapabilities: TMCPCapabilities;
    FToolFilter: TMCPToolFilterFunc;
    FMethodFilter: TMCPMethodFilterFunc;
    FApplicationParameters: TMARSParameters;
    // per-class capability cache: dispatchers are created per request, RTTI scan
    // happens once per class. Key is the instance class: descendants overriding
    // ScanCapabilities with different discovery logic should not share instance
    // classes with the base dispatcher.
    class var FCapsCache: TDictionary<TClass, TMCPCapabilities>;
    class var FCapsCacheCS: TCriticalSection;
    class constructor ClassCreate;
    class destructor ClassDestroy;
    function GetTools: TArray<TMCPTool>;
    function GetResources: TArray<TMCPResourceInfo>;
    function GetPrompts: TArray<TMCPPromptInfo>;
  protected
    FRttiContext: TRttiContext;
    FIsModernRequest: Boolean;

    function ScanCapabilities: TMCPCapabilities; virtual;
    // "_meta" of a tool or resource from the attributes of its method ([MCPMeta],
    // [MCPToolUI], [MCPAppCSP], [MCPAppBorder]): JSON object text, '' when there is none
    function BuildMeta(const AMethod: TRttiMethod): string; virtual;
    // adds "_meta" to AJSON when AMeta is not empty
    procedure AddMeta(const AJSON: TJSONObject; const AMeta: string); virtual;
    procedure CollectCapabilities; virtual;
    function FindTool(const AName: string; out ATool: TMCPTool): Boolean; virtual;
    function IsToolAvailable(const ATool: TMCPTool): Boolean; virtual;
    function IsMethodAvailable(const AMethod: TRttiMethod): Boolean; virtual;
    procedure DisposeToolResult(const AMethod: TRttiMethod; const AValue: TValue); virtual;

    function DispatchRequest(const AMethod: string; const AParams: TJSONObject): TJSONValue; virtual;
    function HandleInitialize(const AParams: TJSONObject): TJSONValue; virtual;
    // server/discover (2026-07-28): versions, capabilities, instructions
    function HandleDiscover(const AParams: TJSONObject): TJSONValue; virtual;
    // "capabilities" of initialize (legacy) and of server/discover (modern)
    function BuildCapabilities(const AModern: Boolean): TJSONObject; virtual;
    function BuildServerInfo: TJSONObject; virtual;
    // The result of a modern request: "resultType", "ttlMs" and "cacheScope" where the
    // specification requires them, the server in _meta. Values already there are kept.
    procedure CompleteModernResult(const AMethod: string; const AResult: TJSONObject); virtual;
    // How long a client may keep the result of a list (or discover, resources/read) before
    // asking again, in milliseconds. Default 0 (always ask): what a user sees may depend on
    // the token. Override for results that do not change.
    function GetCacheTTLMs(const AMethod: string): Integer; virtual;
    // "private" (default: results may differ for each user) or "public"
    function GetCacheScope(const AMethod: string): string; virtual;
    function HandleToolsList(const AParams: TJSONObject): TJSONValue; virtual;
    function HandleToolsCall(const AParams: TJSONObject): TJSONValue; virtual;
    function HandleResourcesList(const AParams: TJSONObject): TJSONValue; virtual;
    function HandleResourceTemplatesList(const AParams: TJSONObject): TJSONValue; virtual;
    function HandleResourcesRead(const AParams: TJSONObject): TJSONValue; virtual;
    function HandlePromptsList(const AParams: TJSONObject): TJSONValue; virtual;
    function HandlePromptsGet(const AParams: TJSONObject): TJSONValue; virtual;

    function FindResourceByURI(const AURI: string; out AInfo: TMCPResourceInfo;
      out AArgs: TArray<TPair<string, string>>): Boolean; virtual;
    class function MatchURITemplate(const ATemplate, AURI: string;
      out AValues: TArray<TPair<string, string>>): Boolean;
    function StringToValue(const AType: TRttiType; const AString: string): TValue; virtual;
    function DefaultMimeTypeFor(const AType: TRttiType): string; virtual;
    function BuildResourceContents(const AInfo: TMCPResourceInfo; const AURI: string;
      const AValue: TValue): TJSONObject; virtual;
    function BuildPromptResult(const AInfo: TMCPPromptInfo; const AValue: TValue): TJSONObject; virtual;

    function BuildToolJSON(const ATool: TMCPTool): TJSONObject; virtual;
    function BuildInputSchema(const AMethod: TRttiMethod): TJSONObject; virtual;
    function TypeToSchema(const AType: TRttiType; const ADescription: string): TJSONObject; virtual;
    function JSONToValue(const AType: TRttiType; const AJSONValue: TJSONValue;
      const AOwnedObjects: TObjectList<TObject>): TValue; virtual;
    function BuildToolResult(const AMethod: TRttiMethod; const AValue: TValue): TJSONObject; virtual;
    function BuildToolError(const AMessage: string): TJSONObject; virtual;

    function GetParamName(const AParam: TRttiParameter): string; virtual;
    function GetParamDescription(const AParam: TRttiParameter): string; virtual;
    // default value of an optional parameter ([MCPDefault]): True and a new JSON
    // value (owned by the caller) when the parameter has one
    function GetParamDefault(const AParam: TRttiParameter; out ADefault: TJSONValue): Boolean; virtual;

    function BuildResponse(const AId: TJSONValue): TJSONObject; virtual;
    function BuildResultResponse(const AId: TJSONValue; const AResult: TJSONValue): TJSONObject; virtual;
    function BuildErrorResponse(const AId: TJSONValue; const ACode: Integer;
      const AMessage: string): TJSONObject; virtual;
  public
    constructor Create(const AInstance: TObject; const AServerName: string;
      const AServerVersion: string = '1.0.0'; const AInstructions: string = ''); virtual;
    destructor Destroy; override;

    // Handles a single JSON-RPC message.
    // Returns the response object (owned by the caller) or nil when the
    // message is a notification (no response expected, HTTP 202).
    function HandleMessage(const AMessage: TJSONValue): TJSONObject; virtual;

    // The protocol version a request declares in params._meta ('' when it does not: legacy)
    class function RequestProtocolVersion(const AMessage: TJSONValue): string;
    class function IsModernVersion(const AVersion: string): Boolean;
    // An error response to AMessage (its id), for the transports: i.e. a header mismatch
    function BuildErrorFor(const AMessage: TJSONValue; const ACode: Integer;
      const AText: string): TJSONObject;
    // The JSON-RPC error code of a response, 0 when it is not an error
    class function ErrorCodeOf(const AResponse: TJSONObject): Integer;
    // True when the last message handled was a modern (2026-07-28) request: the HTTP
    // transport answers its errors with 400/404 instead of 200
    property IsModernRequest: Boolean read FIsModernRequest;

    property Instance: TObject read FInstance;
    property ServerName: string read FServerName;
    property ServerVersion: string read FServerVersion;
    property Instructions: string read FInstructions;
    property Tools: TArray<TMCPTool> read GetTools;
    property Resources: TArray<TMCPResourceInfo> read GetResources;
    property Prompts: TArray<TMCPPromptInfo> read GetPrompts;
    property ToolFilter: TMCPToolFilterFunc read FToolFilter write FToolFilter;
    property MethodFilter: TMCPMethodFilterFunc read FMethodFilter write FMethodFilter;
    // parameters of the MARS application serving the requests (not owned, may be nil):
    // TMCPDataDispatcher reads the JSON.* serialization options from them
    property ApplicationParameters: TMARSParameters read FApplicationParameters write FApplicationParameters;
  end;

  TMCPDispatcherClass = class of TMCPDispatcher;

implementation

uses
  System.StrUtils, System.DateUtils, System.NetEncoding
, MARS.Core.Utils, MARS.Rtti.Utils
;

{ EMCPError }

constructor EMCPError.Create(const ACode: Integer; const AMessage, AData: string);
begin
  inherited Create(AMessage);
  FCode := ACode;
  FData := AData;
end;

{ TMCPDispatcher }

constructor TMCPDispatcher.Create(const AInstance: TObject;
  const AServerName, AServerVersion, AInstructions: string);
begin
  inherited Create;
  FInstance := AInstance;
  FServerName := AServerName;
  FServerVersion := AServerVersion;
  FInstructions := AInstructions;
  FRttiContext := TRttiContext.Create;
  CollectCapabilities;
end;

{ TMCPResourceInfo }

function TMCPResourceInfo.IsTemplate: Boolean;
begin
  Result := URI.Contains('{');
end;

destructor TMCPDispatcher.Destroy;
begin
  FRttiContext.Free;
  inherited;
end;

class constructor TMCPDispatcher.ClassCreate;
begin
  FCapsCache := TDictionary<TClass, TMCPCapabilities>.Create;
  FCapsCacheCS := TCriticalSection.Create;
  // cached TRttiMethod references must stay valid after per-instance contexts are gone
  TRttiContext.KeepContext;
end;

class destructor TMCPDispatcher.ClassDestroy;
begin
  TRttiContext.DropContext;
  FreeAndNil(FCapsCache);
  FreeAndNil(FCapsCacheCS);
end;

function TMCPDispatcher.GetTools: TArray<TMCPTool>;
begin
  Result := FCapabilities.Tools;
end;

function TMCPDispatcher.GetResources: TArray<TMCPResourceInfo>;
begin
  Result := FCapabilities.Resources;
end;

function TMCPDispatcher.GetPrompts: TArray<TMCPPromptInfo>;
begin
  Result := FCapabilities.Prompts;
end;

procedure TMCPDispatcher.CollectCapabilities;
var
  LClass: TClass;
  LCaps: TMCPCapabilities;
begin
  LClass := FInstance.ClassType;

  FCapsCacheCS.Enter;
  try
    if FCapsCache.TryGetValue(LClass, FCapabilities) then
      Exit;
  finally
    FCapsCacheCS.Leave;
  end;

  LCaps := ScanCapabilities; // RTTI scan outside the lock: a concurrent duplicate scan is benign

  FCapsCacheCS.Enter;
  try
    FCapsCache.AddOrSetValue(LClass, LCaps);
  finally
    FCapsCacheCS.Leave;
  end;

  FCapabilities := LCaps;
end;

function TMCPDispatcher.ScanCapabilities: TMCPCapabilities;
var
  LType: TRttiType;
  LMethod: TRttiMethod;
  LAttribute: TCustomAttribute;
  LTool: TMCPTool;
  LResource: TMCPResourceInfo;
  LPrompt: TMCPPromptInfo;
  LCaps: TMCPCapabilities;

  function ContainsTool(const AName: string): Boolean;
  var
    LExisting: TMCPTool;
  begin
    Result := False;
    for LExisting in LCaps.Tools do
      if SameText(LExisting.Name, AName) then
        Exit(True);
  end;

  function ContainsResource(const AURI: string): Boolean;
  var
    LExisting: TMCPResourceInfo;
  begin
    Result := False;
    for LExisting in LCaps.Resources do
      if LExisting.URI = AURI then
        Exit(True);
  end;

  function ContainsPrompt(const AName: string): Boolean;
  var
    LExisting: TMCPPromptInfo;
  begin
    Result := False;
    for LExisting in LCaps.Prompts do
      if SameText(LExisting.Name, AName) then
        Exit(True);
  end;

begin
  LCaps := Default(TMCPCapabilities);
  LType := FRttiContext.GetType(FInstance.ClassType);
  for LMethod in LType.GetMethods do
  begin
    for LAttribute in LMethod.GetAttributes do
    begin
      if LAttribute is MCPToolAttribute then
      begin
        LTool.Name := MCPToolAttribute(LAttribute).ToolName;
        if LTool.Name = '' then
          LTool.Name := LMethod.Name;
        LTool.Description := MCPToolAttribute(LAttribute).Description;
        LTool.RttiMethod := LMethod;
        LTool.Meta := BuildMeta(LMethod);

        if not ContainsTool(LTool.Name) then
          LCaps.Tools := LCaps.Tools + [LTool];
      end
      else if LAttribute is MCPResourceAttribute then
      begin
        LResource.URI := MCPResourceAttribute(LAttribute).URI;
        LResource.Name := MCPResourceAttribute(LAttribute).ResourceName;
        if LResource.Name = '' then
          LResource.Name := LMethod.Name;
        LResource.Description := MCPResourceAttribute(LAttribute).Description;
        LResource.MimeType := MCPResourceAttribute(LAttribute).MimeType;
        if LResource.MimeType = '' then
          LResource.MimeType := DefaultMimeTypeFor(LMethod.ReturnType);
        LResource.RttiMethod := LMethod;
        LResource.Meta := BuildMeta(LMethod);
        if (LAttribute is MCPAppResourceAttribute)
          and not LResource.URI.StartsWith(MCP_APP_URI_SCHEME, True) then
          raise EMCPError.Create(JSONRPC_INTERNAL_ERROR, Format(
            'MCP App resource "%s" (%s.%s): the URI must start with %s'
            , [LResource.URI, LType.Name, LMethod.Name, MCP_APP_URI_SCHEME]));

        if (LResource.URI <> '') and (not ContainsResource(LResource.URI)) then
          LCaps.Resources := LCaps.Resources + [LResource];
      end
      else if LAttribute is MCPPromptAttribute then
      begin
        LPrompt.Name := MCPPromptAttribute(LAttribute).PromptName;
        if LPrompt.Name = '' then
          LPrompt.Name := LMethod.Name;
        LPrompt.Description := MCPPromptAttribute(LAttribute).Description;
        LPrompt.RttiMethod := LMethod;

        if not ContainsPrompt(LPrompt.Name) then
          LCaps.Prompts := LCaps.Prompts + [LPrompt];
      end;
    end;
  end;
  Result := LCaps;
end;

// Copies the pairs of ASource into ATarget: nested objects are merged, any other value
// replaces the existing one
procedure MergeJSONObjects(const ATarget, ASource: TJSONObject);
var
  LPair: TJSONPair;
  LName: string;
  LExisting: TJSONValue;
begin
  for LPair in ASource do
  begin
    LName := LPair.JsonString.Value;
    LExisting := ATarget.GetValue(LName);
    if (LExisting is TJSONObject) and (LPair.JsonValue is TJSONObject) then
      MergeJSONObjects(TJSONObject(LExisting), TJSONObject(LPair.JsonValue))
    else
    begin
      if Assigned(LExisting) then
        ATarget.RemovePair(LName).Free;
      ATarget.AddPair(LName, LPair.JsonValue.Clone as TJSONValue);
    end;
  end;
end;

procedure SetJSONPair(const ATarget: TJSONObject; const AName: string; const AValue: TJSONValue);
begin
  ATarget.RemovePair(AName).Free;
  ATarget.AddPair(AName, AValue);
end;

function CommaListToJSONArray(const AList: string): TJSONArray;
var
  LItem: string;
begin
  Result := TJSONArray.Create;
  for LItem in AList.Split([',']) do
    if LItem.Trim <> '' then
      Result.Add(LItem.Trim);
end;

function TMCPDispatcher.BuildMeta(const AMethod: TRttiMethod): string;
var
  LMeta, LUI, LCSP: TJSONObject;
  LAttribute: TCustomAttribute;
  LParsed: TJSONValue;
  LVisibility: TJSONArray;
  LItem: TJSONValue;
  LWhere, LInvalid: string;

  // _meta.ui, created when missing
  function UI: TJSONObject;
  var
    LValue: TJSONValue;
  begin
    LValue := LMeta.GetValue('ui');
    if not Assigned(LValue) then
    begin
      Result := TJSONObject.Create;
      LMeta.AddPair('ui', Result);
    end
    else if LValue is TJSONObject then
      Result := TJSONObject(LValue)
    else
      raise EMCPError.Create(JSONRPC_INTERNAL_ERROR, LWhere + ': _meta.ui must be a JSON object');
  end;

  procedure AddCSPList(const AName, AList: string);
  var
    LArray: TJSONArray;
  begin
    LArray := CommaListToJSONArray(AList);
    if LArray.Count > 0 then
      LCSP.AddPair(AName, LArray)
    else
      LArray.Free;
  end;

begin
  Result := '';
  LWhere := Format('%s.%s', [AMethod.Parent.Name, AMethod.Name]);
  LMeta := TJSONObject.Create;
  try
    // generic metadata first, the MCP Apps attributes below win over it
    for LAttribute in AMethod.GetAttributes do
      if LAttribute is MCPMetaAttribute then
      begin
        LParsed := TJSONObject.ParseJSONValue(MCPMetaAttribute(LAttribute).MetaJSON);
        try
          if not (LParsed is TJSONObject) then
            raise EMCPError.Create(JSONRPC_INTERNAL_ERROR, Format(
              '[MCPMeta] on %s is not a JSON object: %s', [LWhere, MCPMetaAttribute(LAttribute).MetaJSON]));
          MergeJSONObjects(LMeta, TJSONObject(LParsed));
        finally
          LParsed.Free;
        end;
      end;

    for LAttribute in AMethod.GetAttributes do
      if LAttribute is MCPToolUIAttribute then
      begin
        SetJSONPair(UI, 'resourceUri', TJSONString.Create(MCPToolUIAttribute(LAttribute).ResourceURI));
        if MCPToolUIAttribute(LAttribute).Visibility <> '' then
        begin
          LVisibility := CommaListToJSONArray(MCPToolUIAttribute(LAttribute).Visibility);
          LInvalid := '';
          for LItem in LVisibility do
            if IndexStr(LItem.Value, ['model', 'app']) < 0 then
              LInvalid := LItem.Value;
          if LInvalid <> '' then
          begin
            LVisibility.Free;
            raise EMCPError.Create(JSONRPC_INTERNAL_ERROR, Format(
              '[MCPToolUI] on %s: invalid visibility "%s" (use model, app or both)', [LWhere, LInvalid]));
          end;
          SetJSONPair(UI, 'visibility', LVisibility);
        end;
      end
      else if LAttribute is MCPAppCSPAttribute then
      begin
        LCSP := TJSONObject.Create;
        SetJSONPair(UI, 'csp', LCSP);
        AddCSPList('connectDomains', MCPAppCSPAttribute(LAttribute).ConnectDomains);
        AddCSPList('resourceDomains', MCPAppCSPAttribute(LAttribute).ResourceDomains);
        AddCSPList('frameDomains', MCPAppCSPAttribute(LAttribute).FrameDomains);
        AddCSPList('baseUriDomains', MCPAppCSPAttribute(LAttribute).BaseUriDomains);
      end
      else if LAttribute is MCPAppBorderAttribute then
        SetJSONPair(UI, 'prefersBorder', TJSONBool.Create(MCPAppBorderAttribute(LAttribute).PrefersBorder));

    // deprecated flat key, still written by the reference SDK for hosts not reading
    // _meta.ui.resourceUri yet
    LUI := nil;
    if LMeta.GetValue('ui') is TJSONObject then
      LUI := TJSONObject(LMeta.GetValue('ui'));
    if Assigned(LUI) and (LUI.GetValue('resourceUri') is TJSONString)
       and not Assigned(LMeta.GetValue('ui/resourceUri')) then
      LMeta.AddPair('ui/resourceUri', LUI.GetValue('resourceUri').Value);

    if LMeta.Count > 0 then
      Result := LMeta.ToJSON;
  finally
    LMeta.Free;
  end;
end;

procedure TMCPDispatcher.AddMeta(const AJSON: TJSONObject; const AMeta: string);
var
  LMeta: TJSONValue;
begin
  if AMeta = '' then
    Exit;
  LMeta := TJSONObject.ParseJSONValue(AMeta);
  if LMeta is TJSONObject then
    AJSON.AddPair('_meta', LMeta)
  else
    LMeta.Free;
end;

function TMCPDispatcher.FindTool(const AName: string; out ATool: TMCPTool): Boolean;
var
  LTool: TMCPTool;
begin
  Result := False;
  for LTool in FCapabilities.Tools do
  begin
    if SameText(LTool.Name, AName) then
    begin
      ATool := LTool;
      Exit(True);
    end;
  end;
end;

function SupportedVersions: TJSONArray; forward;

function TMCPDispatcher.HandleMessage(const AMessage: TJSONValue): TJSONObject;
var
  LRequest: TJSONObject;
  LId: TJSONValue;
  LMethod: string;
  LParams: TJSONObject;
  LResult: TJSONValue;
  LVersion: string;
  LData: TJSONObject;
begin
  Result := nil;
  FIsModernRequest := False;

  if not Assigned(AMessage) then
    Exit(BuildErrorResponse(nil, JSONRPC_PARSE_ERROR, 'Parse error'));

  if not (AMessage is TJSONObject) then
    Exit(BuildErrorResponse(nil, JSONRPC_INVALID_REQUEST, 'Invalid Request'));

  LRequest := TJSONObject(AMessage);
  LId := LRequest.GetValue('id');
  LMethod := LRequest.ReadStringValue('method');

  // a message without method is either a client response (ignore) or invalid
  if LMethod = '' then
  begin
    if Assigned(LId) then
      Result := BuildErrorResponse(LId, JSONRPC_INVALID_REQUEST, 'Invalid Request');
    Exit;
  end;

  // notification (no id): nothing to answer (i.e. notifications/initialized)
  if not Assigned(LId) then
    Exit;

  LParams := nil;
  if LRequest.GetValue('params') is TJSONObject then
    LParams := TJSONObject(LRequest.GetValue('params'));

  try
    // the era of the request: a version in _meta (a legacy one is served as legacy, an
    // unknown one is refused with the versions that are supported), or server/discover
    LVersion := RequestProtocolVersion(AMessage);
    FIsModernRequest := IsModernVersion(LVersion) or SameText(LMethod, MCP_METHOD_DISCOVER);
    if (LVersion <> '') and (not IsModernVersion(LVersion))
      and (IndexStr(LVersion, MCP_SUPPORTED_PROTOCOL_VERSIONS) < 0) then
    begin
      FIsModernRequest := True; // only modern clients declare a version this way
      LData := TJSONObject.Create;
      try
        LData.AddPair('supported', SupportedVersions);
        LData.AddPair('requested', LVersion);
        raise EMCPError.Create(MCP_UNSUPPORTED_PROTOCOL_VERSION, 'Unsupported protocol version', LData.ToJSON);
      finally
        LData.Free;
      end;
    end;

    LResult := DispatchRequest(LMethod, LParams);
    if FIsModernRequest and (LResult is TJSONObject) then
      CompleteModernResult(LMethod, TJSONObject(LResult));
    Result := BuildResultResponse(LId, LResult);
  except
    on E: EMCPError do
    begin
      // "resource not found" is an invalid parameter since 2026-07-28
      if FIsModernRequest and (E.Code = MCP_RESOURCE_NOT_FOUND) then
        Result := BuildErrorResponse(LId, JSONRPC_INVALID_PARAMS, E.Message)
      else
        Result := BuildErrorResponse(LId, E.Code, E.Message);
      if E.Data <> '' then
        (Result.GetValue('error') as TJSONObject).AddPair('data', TJSONObject.ParseJSONValue(E.Data));
    end;
    on E: Exception do
      Result := BuildErrorResponse(LId, JSONRPC_INTERNAL_ERROR, E.Message);
  end;
end;

function TMCPDispatcher.DispatchRequest(const AMethod: string;
  const AParams: TJSONObject): TJSONValue;
begin
  // initialize and ping are not part of the modern protocol
  if FIsModernRequest and (SameText(AMethod, 'initialize') or SameText(AMethod, 'ping')) then
    raise EMCPError.Create(JSONRPC_METHOD_NOT_FOUND, 'Method not found: ' + AMethod)
  else if SameText(AMethod, MCP_METHOD_DISCOVER) then
    Result := HandleDiscover(AParams)
  else if SameText(AMethod, 'initialize') then
    Result := HandleInitialize(AParams)
  else if SameText(AMethod, 'ping') then
    Result := TJSONObject.Create
  else if SameText(AMethod, 'tools/list') then
    Result := HandleToolsList(AParams)
  else if SameText(AMethod, 'tools/call') then
    Result := HandleToolsCall(AParams)
  else if SameText(AMethod, 'resources/list') then
    Result := HandleResourcesList(AParams)
  else if SameText(AMethod, 'resources/templates/list') then
    Result := HandleResourceTemplatesList(AParams)
  else if SameText(AMethod, 'resources/read') then
    Result := HandleResourcesRead(AParams)
  else if SameText(AMethod, 'prompts/list') then
    Result := HandlePromptsList(AParams)
  else if SameText(AMethod, 'prompts/get') then
    Result := HandlePromptsGet(AParams)
  else
    raise EMCPError.Create(JSONRPC_METHOD_NOT_FOUND, 'Method not found: ' + AMethod);
end;

// modern first, then the legacy ones: owned by the caller
function SupportedVersions: TJSONArray;
var
  LVersion: string;
begin
  Result := TJSONArray.Create;
  Result.Add(MCP_MODERN_PROTOCOL_VERSION);
  for LVersion in MCP_SUPPORTED_PROTOCOL_VERSIONS do
    Result.Add(LVersion);
end;

class function TMCPDispatcher.IsModernVersion(const AVersion: string): Boolean;
begin
  Result := AVersion = MCP_MODERN_PROTOCOL_VERSION;
end;

class function TMCPDispatcher.RequestProtocolVersion(const AMessage: TJSONValue): string;
var
  LParams, LMeta: TJSONValue;
begin
  Result := '';
  if not (AMessage is TJSONObject) then
    Exit;
  LParams := TJSONObject(AMessage).GetValue('params');
  if not (LParams is TJSONObject) then
    Exit;
  LMeta := TJSONObject(LParams).GetValue(MCP_META);
  if LMeta is TJSONObject then
    Result := TJSONObject(LMeta).ReadStringValue(MCP_META_PROTOCOL_VERSION);
end;

function TMCPDispatcher.BuildErrorFor(const AMessage: TJSONValue; const ACode: Integer;
  const AText: string): TJSONObject;
var
  LId: TJSONValue;
begin
  LId := nil;
  if AMessage is TJSONObject then
    LId := TJSONObject(AMessage).GetValue('id');
  Result := BuildErrorResponse(LId, ACode, AText);
end;

class function TMCPDispatcher.ErrorCodeOf(const AResponse: TJSONObject): Integer;
var
  LError: TJSONValue;
begin
  Result := 0;
  if not Assigned(AResponse) then
    Exit;
  LError := AResponse.GetValue('error');
  if LError is TJSONObject then
    Result := TJSONObject(LError).ReadIntegerValue('code');
end;

function TMCPDispatcher.BuildServerInfo: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('name', FServerName);
  Result.AddPair('version', FServerVersion);
end;

function TMCPDispatcher.BuildCapabilities(const AModern: Boolean): TJSONObject;

  // legacy: no list change notifications, no subscriptions. Modern: these are opted in
  // with subscriptions/listen (not implemented), so the capability is an empty object.
  function Capability(const ASubscribe: Boolean): TJSONObject;
  begin
    Result := TJSONObject.Create;
    if AModern then
      Exit;
    if ASubscribe then
      Result.AddPair('subscribe', TJSONFalse.Create);
    Result.AddPair('listChanged', TJSONFalse.Create);
  end;

begin
  Result := TJSONObject.Create;
  Result.AddPair('tools', Capability(False));
  if Length(FCapabilities.Resources) > 0 then
    Result.AddPair('resources', Capability(True));
  if Length(FCapabilities.Prompts) > 0 then
    Result.AddPair('prompts', Capability(False));
end;

function TMCPDispatcher.HandleDiscover(const AParams: TJSONObject): TJSONValue;
var
  LResult: TJSONObject;
begin
  LResult := TJSONObject.Create;
  LResult.AddPair('supportedVersions', SupportedVersions);
  LResult.AddPair('capabilities', BuildCapabilities(True));
  if FInstructions <> '' then
    LResult.AddPair('instructions', FInstructions);
  Result := LResult;
end;

function TMCPDispatcher.GetCacheTTLMs(const AMethod: string): Integer;
begin
  Result := 0;
end;

function TMCPDispatcher.GetCacheScope(const AMethod: string): string;
begin
  Result := 'private';
end;

procedure TMCPDispatcher.CompleteModernResult(const AMethod: string; const AResult: TJSONObject);
var
  LMeta: TJSONValue;
begin
  if not Assigned(AResult.GetValue('resultType')) then
    AResult.AddPair('resultType', 'complete');

  // the results a client may cache
  if IndexText(AMethod, [MCP_METHOD_DISCOVER, 'tools/list', 'prompts/list', 'resources/list'
    , 'resources/templates/list', 'resources/read']) >= 0 then
  begin
    if not Assigned(AResult.GetValue('ttlMs')) then
      AResult.AddPair('ttlMs', TJSONNumber.Create(GetCacheTTLMs(AMethod)));
    if not Assigned(AResult.GetValue('cacheScope')) then
      AResult.AddPair('cacheScope', GetCacheScope(AMethod));
  end;

  // servers identify themselves in every result
  LMeta := AResult.GetValue(MCP_META);
  if not (LMeta is TJSONObject) then
  begin
    if Assigned(LMeta) then
      Exit; // not an object: left alone
    LMeta := TJSONObject.Create;
    AResult.AddPair(MCP_META, LMeta);
  end;
  if not Assigned(TJSONObject(LMeta).GetValue(MCP_META_SERVER_INFO)) then
    TJSONObject(LMeta).AddPair(MCP_META_SERVER_INFO, BuildServerInfo);
end;

function TMCPDispatcher.HandleInitialize(const AParams: TJSONObject): TJSONValue;
var
  LResult: TJSONObject;
  LRequestedVersion, LVersion: string;
begin
  LVersion := MCP_PROTOCOL_VERSION;
  if Assigned(AParams) then
  begin
    LRequestedVersion := AParams.ReadStringValue('protocolVersion');
    if IndexStr(LRequestedVersion, MCP_SUPPORTED_PROTOCOL_VERSIONS) >= 0 then
      LVersion := LRequestedVersion;
  end;

  LResult := TJSONObject.Create;
  LResult.AddPair('protocolVersion', LVersion);

  LResult.AddPair('capabilities', BuildCapabilities(False));
  LResult.AddPair('serverInfo', BuildServerInfo);

  if FInstructions <> '' then
    LResult.AddPair('instructions', FInstructions);

  Result := LResult;
end;

function TMCPDispatcher.HandleToolsList(const AParams: TJSONObject): TJSONValue;
var
  LResult: TJSONObject;
  LToolsArray: TJSONArray;
  LTool: TMCPTool;
begin
  LResult := TJSONObject.Create;
  LToolsArray := TJSONArray.Create;
  LResult.AddPair('tools', LToolsArray);

  for LTool in FCapabilities.Tools do
    if IsToolAvailable(LTool) then
      LToolsArray.AddElement(BuildToolJSON(LTool));

  Result := LResult;
end;

function TMCPDispatcher.IsToolAvailable(const ATool: TMCPTool): Boolean;
begin
  Result := (not Assigned(FToolFilter)) or FToolFilter(ATool);
end;

function TMCPDispatcher.IsMethodAvailable(const AMethod: TRttiMethod): Boolean;
begin
  Result := (not Assigned(FMethodFilter)) or FMethodFilter(AMethod);
end;

procedure TMCPDispatcher.DisposeToolResult(const AMethod: TRttiMethod;
  const AValue: TValue);
begin
  if AValue.IsObject then
    AValue.AsObject.Free;
end;

function TMCPDispatcher.BuildToolJSON(const ATool: TMCPTool): TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('name', ATool.Name);
  if ATool.Description <> '' then
    Result.AddPair('description', ATool.Description);
  Result.AddPair('inputSchema', BuildInputSchema(ATool.RttiMethod));
  AddMeta(Result, ATool.Meta);
end;

function TMCPDispatcher.BuildInputSchema(const AMethod: TRttiMethod): TJSONObject;
var
  LProperties, LParamSchema: TJSONObject;
  LRequired: TJSONArray;
  LParam: TRttiParameter;
  LParamName: string;
  LDefault: TJSONValue;
begin
  Result := TJSONObject.Create;
  Result.AddPair('type', 'object');

  LProperties := TJSONObject.Create;
  LRequired := TJSONArray.Create;
  try
    for LParam in AMethod.GetParameters do
    begin
      LParamName := GetParamName(LParam);
      LParamSchema := TypeToSchema(LParam.ParamType, GetParamDescription(LParam));
      LProperties.AddPair(LParamName, LParamSchema);
      if GetParamDefault(LParam, LDefault) then
        LParamSchema.AddPair('default', LDefault) // optional: not in "required"
      else
        LRequired.Add(LParamName);
    end;

    Result.AddPair('properties', LProperties);
    LProperties := nil;
    if LRequired.Count > 0 then
    begin
      Result.AddPair('required', LRequired);
      LRequired := nil;
    end;
  finally
    LProperties.Free;
    LRequired.Free;
  end;
end;

function TMCPDispatcher.TypeToSchema(const AType: TRttiType;
  const ADescription: string): TJSONObject;
var
  LField: TRttiField;
  LProperties: TJSONObject;
  LRequired, LEnumValues: TJSONArray;
  LIndex: Integer;
  LTypeInfo: PTypeInfo;
begin
  Result := TJSONObject.Create;
  try
    if not Assigned(AType) then
      Exit; // empty schema: any value

    LTypeInfo := AType.Handle;

    case AType.TypeKind of
      tkInteger, tkInt64:
        Result.AddPair('type', 'integer');

      tkFloat:
      begin
        if LTypeInfo = TypeInfo(TDate) then
        begin
          Result.AddPair('type', 'string');
          Result.AddPair('format', 'date'); // "2026-10-19"
        end
        else if (LTypeInfo = TypeInfo(TDateTime)) or (LTypeInfo = TypeInfo(TTime)) then
        begin
          Result.AddPair('type', 'string');
          Result.AddPair('format', 'date-time');
        end
        else
          Result.AddPair('type', 'number');
      end;

      tkString, tkLString, tkUString, tkWString, tkChar, tkWChar:
        Result.AddPair('type', 'string');

      tkEnumeration{$IFDEF FPC}, tkBool{$ENDIF}:
      begin
        if LTypeInfo = TypeInfo(Boolean) then
          Result.AddPair('type', 'boolean')
        else
        begin
          Result.AddPair('type', 'string');
          LEnumValues := TJSONArray.Create;
          for LIndex := GetTypeData(LTypeInfo)^.MinValue to GetTypeData(LTypeInfo)^.MaxValue do
            LEnumValues.Add(GetEnumName(LTypeInfo, LIndex));
          Result.AddPair('enum', LEnumValues);
        end;
      end;

      tkDynArray:
      begin
        Result.AddPair('type', 'array');
        Result.AddPair('items', TypeToSchema(TRttiDynamicArrayType(AType).ElementType, ''));
      end;

      else
      begin
        if AType.IsRecord then
        begin
          Result.AddPair('type', 'object');
          LProperties := TJSONObject.Create;
          LRequired := TJSONArray.Create;
          for LField in AType.GetFields do
          begin
            LProperties.AddPair(LField.Name, TypeToSchema(LField.FieldType, ''));
            LRequired.Add(LField.Name);
          end;
          Result.AddPair('properties', LProperties);
          if LRequired.Count > 0 then
            Result.AddPair('required', LRequired)
          else
            LRequired.Free;
        end
        else if AType.TypeKind = tkClass then
          Result.AddPair('type', 'object');
        // other kinds: empty schema (any value)
      end;
    end;

    if ADescription <> '' then
      Result.AddPair('description', ADescription);
  except
    Result.Free;
    raise;
  end;
end;

function TMCPDispatcher.GetParamName(const AParam: TRttiParameter): string;
var
  LAttribute: TCustomAttribute;
begin
  Result := AParam.Name;
  for LAttribute in AParam.GetAttributes do
    if (LAttribute is MCPParamAttribute) and (MCPParamAttribute(LAttribute).ParamName <> '') then
      Result := MCPParamAttribute(LAttribute).ParamName;
end;

function TMCPDispatcher.GetParamDescription(const AParam: TRttiParameter): string;
var
  LAttribute: TCustomAttribute;
begin
  Result := '';
  for LAttribute in AParam.GetAttributes do
    if LAttribute is MCPParamAttribute then
      Result := MCPParamAttribute(LAttribute).Description;
end;

function TMCPDispatcher.GetParamDefault(const AParam: TRttiParameter;
  out ADefault: TJSONValue): Boolean;
var
  LAttribute: TCustomAttribute;
begin
  ADefault := nil;
  for LAttribute in AParam.GetAttributes do
    if LAttribute is MCPDefaultAttribute then
    begin
      ADefault := TJSONObject.ParseJSONValue(MCPDefaultAttribute(LAttribute).DefaultJSON);
      if not Assigned(ADefault) then
        raise EMCPError.Create(JSONRPC_INTERNAL_ERROR
        , Format('Invalid MCPDefault JSON [%s] for parameter [%s]'
          , [MCPDefaultAttribute(LAttribute).DefaultJSON, AParam.Name]));
      Exit(True);
    end;
  Result := False;
end;

function TMCPDispatcher.JSONToValue(const AType: TRttiType;
  const AJSONValue: TJSONValue; const AOwnedObjects: TObjectList<TObject>): TValue;
var
  LTypeInfo: PTypeInfo;
  LArray: TJSONArray;
  LElementType: TRttiType;
  LValues: TArray<TValue>;
  LIndex, LOrdinal: Integer;
begin
  LTypeInfo := AType.Handle;

  case AType.TypeKind of
    tkInteger, tkInt64:
      if AJSONValue is TJSONNumber then
        Result := TValue.FromOrdinal(LTypeInfo, JSONNumberAsInt64(TJSONNumber(AJSONValue)))
      else
        Result := TValue.FromOrdinal(LTypeInfo, StrToInt64(AJSONValue.Value));

    tkFloat:
    begin
      if LTypeInfo = TypeInfo(TDate) then // "2026-10-19" as that day, or a date and time as its day
        Result := TValue.From<TDate>(JSONToDateOnly(AJSONValue.Value, DefaultMARSJSONSerializationOptions))
      else if (LTypeInfo = TypeInfo(TDateTime)) or (LTypeInfo = TypeInfo(TTime)) then
        Result := TValue.From<TDateTime>(ISO8601ToDate(AJSONValue.Value, False)).Cast(LTypeInfo)
      else if AJSONValue is TJSONNumber then
        Result := TValue.From<Double>(TJSONNumber(AJSONValue).AsDouble).Cast(LTypeInfo)
      else
        Result := TValue.From<Double>(StrToFloat(AJSONValue.Value, TFormatSettings.Invariant)).Cast(LTypeInfo);
    end;

    tkChar, tkWChar:
    begin
      if AJSONValue.Value = '' then
        raise EMCPError.Create(JSONRPC_INVALID_PARAMS, 'Single character expected');
      Result := TValue.From<Char>(AJSONValue.Value.Chars[0]).Cast(LTypeInfo);
    end;

    tkString, tkLString, tkUString, tkWString:
      Result := TValue.From<string>(AJSONValue.Value).Cast(LTypeInfo);

    tkEnumeration{$IFDEF FPC}, tkBool{$ENDIF}:
    begin
      if LTypeInfo = TypeInfo(Boolean) then
        Result := (AJSONValue is TJSONBool) and TJSONBool(AJSONValue).AsBoolean
      else
      begin
        LOrdinal := GetEnumValue(LTypeInfo, AJSONValue.Value);
        if LOrdinal < 0 then
          raise EMCPError.Create(JSONRPC_INVALID_PARAMS
          , Format('Invalid value [%s] for enumeration type [%s]', [AJSONValue.Value, AType.Name]));
        Result := TValue.FromOrdinal(LTypeInfo, LOrdinal);
      end;
    end;

    tkDynArray:
    begin
      if not (AJSONValue is TJSONArray) then
        raise EMCPError.Create(JSONRPC_INVALID_PARAMS, 'Array value expected');
      LArray := TJSONArray(AJSONValue);
      LElementType := TRttiDynamicArrayType(AType).ElementType;
      SetLength(LValues, LArray.Count);
      for LIndex := 0 to LArray.Count - 1 do
        LValues[LIndex] := JSONToValue(LElementType, LArray.Items[LIndex], AOwnedObjects);
      Result := TValue.FromArray(LTypeInfo, LValues);
    end;

    else
    begin
      if AType.IsRecord then
      begin
        if not (AJSONValue is TJSONObject) then
          raise EMCPError.Create(JSONRPC_INVALID_PARAMS, 'Object value expected');
        Result := TJSONObject(AJSONValue).ToRecord(AType);
      end
      else if (AType.TypeKind = tkClass) and AType.AsInstance.MetaclassType.InheritsFrom(TJSONValue) then
      begin
        Result := AJSONValue.Clone as TJSONValue;
        AOwnedObjects.Add(Result.AsObject);
      end
      else
        raise EMCPError.Create(JSONRPC_INVALID_PARAMS
        , Format('Unsupported parameter type [%s]', [AType.Name]));
    end;
  end;
end;

function TMCPDispatcher.HandleToolsCall(const AParams: TJSONObject): TJSONValue;
var
  LToolName: string;
  LTool: TMCPTool;
  LArguments: TJSONObject;
  LArgumentsValue: TJSONValue;
  LParams: TArray<TRttiParameter>;
  LValues: TArray<TValue>;
  LIndex: Integer;
  LParamName: string;
  LJSONArg, LDefault: TJSONValue;
  LOwnedObjects: TObjectList<TObject>;
  LResultValue: TValue;
begin
  if not Assigned(AParams) then
    raise EMCPError.Create(JSONRPC_INVALID_PARAMS, 'Missing params');

  LToolName := AParams.ReadStringValue('name');
  // filtered-out tools answer as if they did not exist (no existence leak)
  if (not FindTool(LToolName, LTool)) or (not IsToolAvailable(LTool)) then
    raise EMCPError.Create(JSONRPC_INVALID_PARAMS, 'Unknown tool: ' + LToolName);

  LArguments := nil;
  LArgumentsValue := AParams.GetValue('arguments');
  if LArgumentsValue is TJSONObject then
    LArguments := TJSONObject(LArgumentsValue)
  else if Assigned(LArgumentsValue) and not (LArgumentsValue is TJSONNull) then
    raise EMCPError.Create(JSONRPC_INVALID_PARAMS, 'arguments must be an object');

  LParams := LTool.RttiMethod.GetParameters;
  SetLength(LValues, Length(LParams));

  LOwnedObjects := TObjectList<TObject>.Create(True);
  try
    for LIndex := 0 to High(LParams) do
    begin
      LParamName := GetParamName(LParams[LIndex]);
      LJSONArg := nil;
      if Assigned(LArguments) then
        LJSONArg := LArguments.GetValue(LParamName);

      if (not Assigned(LJSONArg)) or (LJSONArg is TJSONNull) then
      begin
        if not GetParamDefault(LParams[LIndex], LDefault) then
          raise EMCPError.Create(JSONRPC_INVALID_PARAMS, 'Missing argument: ' + LParamName);
        LOwnedObjects.Add(LDefault);
        LJSONArg := LDefault;
      end;

      try
        LValues[LIndex] := JSONToValue(LParams[LIndex].ParamType, LJSONArg, LOwnedObjects);
      except
        on E: EMCPError do
          raise;
        on E: Exception do
          raise EMCPError.Create(JSONRPC_INVALID_PARAMS
          , Format('Invalid argument [%s]: %s', [LParamName, E.Message]));
      end;
    end;

    try
      LResultValue := TRttiHelper.Invoke(LTool.RttiMethod, FInstance, LValues);
    except
      on E: Exception do
        Exit(BuildToolError(E.Message)); // tool execution errors go into the result
    end;

    try
      Result := BuildToolResult(LTool.RttiMethod, LResultValue);
    finally
      DisposeToolResult(LTool.RttiMethod, LResultValue);
    end;
  finally
    LOwnedObjects.Free;
  end;
end;

function TMCPDispatcher.BuildToolResult(const AMethod: TRttiMethod;
  const AValue: TValue): TJSONObject;
var
  LContent: TJSONArray;
  LBlock: TJSONObject;
  LText: string;
  LJSONResult: TJSONValue;
begin
  Result := TJSONObject.Create;
  LContent := TJSONArray.Create;
  Result.AddPair('content', LContent);

  if not Assigned(AMethod.ReturnType) then
    Exit; // procedure tool: empty content

  LJSONResult := nil;
  case AValue.Kind of
    tkString, tkLString, tkUString, tkWString, tkChar, tkWChar:
      LText := AValue.AsString;
    tkClass:
    begin
      if AValue.AsObject = nil then
        Exit; // nil object result: empty content, same as procedure tools
      if AValue.AsObject is TJSONValue then
        LJSONResult := TJSONValue(AValue.AsObject).Clone as TJSONValue
      else
        LJSONResult := TJSONObject.ObjectToJSON(AValue.AsObject);
      LText := LJSONResult.ToJSON;
    end;
    else
    begin
      LJSONResult := TJSONObject.TValueToJSONValue(AValue);
      LText := LJSONResult.ToJSON;
    end;
  end;

  LBlock := TJSONObject.Create;
  LBlock.AddPair('type', 'text');
  LBlock.AddPair('text', LText);
  LContent.AddElement(LBlock);

  if LJSONResult is TJSONObject then
    Result.AddPair('structuredContent', LJSONResult)
  else
    LJSONResult.Free;
end;

function TMCPDispatcher.BuildToolError(const AMessage: string): TJSONObject;
var
  LContent: TJSONArray;
  LBlock: TJSONObject;
begin
  Result := TJSONObject.Create;
  LContent := TJSONArray.Create;
  Result.AddPair('content', LContent);

  LBlock := TJSONObject.Create;
  LBlock.AddPair('type', 'text');
  LBlock.AddPair('text', AMessage);
  LContent.AddElement(LBlock);

  Result.AddPair('isError', TJSONTrue.Create);
end;

function TMCPDispatcher.HandleResourcesList(const AParams: TJSONObject): TJSONValue;
var
  LResult: TJSONObject;
  LArray: TJSONArray;
  LInfo: TMCPResourceInfo;
  LItem: TJSONObject;
begin
  LResult := TJSONObject.Create;
  LArray := TJSONArray.Create;
  LResult.AddPair('resources', LArray);

  for LInfo in FCapabilities.Resources do
  begin
    if LInfo.IsTemplate or (not IsMethodAvailable(LInfo.RttiMethod)) then
      Continue;
    LItem := TJSONObject.Create;
    LItem.AddPair('uri', LInfo.URI);
    LItem.AddPair('name', LInfo.Name);
    if LInfo.Description <> '' then
      LItem.AddPair('description', LInfo.Description);
    if LInfo.MimeType <> '' then
      LItem.AddPair('mimeType', LInfo.MimeType);
    AddMeta(LItem, LInfo.Meta);
    LArray.AddElement(LItem);
  end;

  Result := LResult;
end;

function TMCPDispatcher.HandleResourceTemplatesList(const AParams: TJSONObject): TJSONValue;
var
  LResult: TJSONObject;
  LArray: TJSONArray;
  LInfo: TMCPResourceInfo;
  LItem: TJSONObject;
begin
  LResult := TJSONObject.Create;
  LArray := TJSONArray.Create;
  LResult.AddPair('resourceTemplates', LArray);

  for LInfo in FCapabilities.Resources do
  begin
    if (not LInfo.IsTemplate) or (not IsMethodAvailable(LInfo.RttiMethod)) then
      Continue;
    LItem := TJSONObject.Create;
    LItem.AddPair('uriTemplate', LInfo.URI);
    LItem.AddPair('name', LInfo.Name);
    if LInfo.Description <> '' then
      LItem.AddPair('description', LInfo.Description);
    if LInfo.MimeType <> '' then
      LItem.AddPair('mimeType', LInfo.MimeType);
    AddMeta(LItem, LInfo.Meta);
    LArray.AddElement(LItem);
  end;

  Result := LResult;
end;

class function TMCPDispatcher.MatchURITemplate(const ATemplate, AURI: string;
  out AValues: TArray<TPair<string, string>>): Boolean;
var
  LTemplateIndex, LURIIndex, LCloseIndex, LValueEnd: Integer;
  LName, LValue: string;
  LNextLiteral: Char;
begin
  Result := False;
  AValues := [];
  LTemplateIndex := 1;
  LURIIndex := 1;

  while LTemplateIndex <= Length(ATemplate) do
  begin
    if ATemplate[LTemplateIndex] = '{' then
    begin
      LCloseIndex := PosEx('}', ATemplate, LTemplateIndex);
      if LCloseIndex = 0 then
        Exit; // malformed template
      LName := Copy(ATemplate, LTemplateIndex + 1, LCloseIndex - LTemplateIndex - 1);

      // capture until the literal character following the placeholder (or the end)
      if LCloseIndex < Length(ATemplate) then
      begin
        LNextLiteral := ATemplate[LCloseIndex + 1];
        LValueEnd := LURIIndex;
        while (LValueEnd <= Length(AURI)) and (AURI[LValueEnd] <> LNextLiteral) do
          Inc(LValueEnd);
      end
      else
        LValueEnd := Length(AURI) + 1;

      LValue := Copy(AURI, LURIIndex, LValueEnd - LURIIndex);
      if LValue = '' then
        Exit; // placeholders must capture at least one character

      AValues := AValues + [TPair<string, string>.Create(LName, TNetEncoding.URL.Decode(LValue))];
      LURIIndex := LValueEnd;
      LTemplateIndex := LCloseIndex + 1;
    end
    else
    begin
      if (LURIIndex > Length(AURI)) or (AURI[LURIIndex] <> ATemplate[LTemplateIndex]) then
        Exit;
      Inc(LTemplateIndex);
      Inc(LURIIndex);
    end;
  end;

  Result := LURIIndex = Length(AURI) + 1; // the whole URI must be consumed
end;

function TMCPDispatcher.FindResourceByURI(const AURI: string;
  out AInfo: TMCPResourceInfo; out AArgs: TArray<TPair<string, string>>): Boolean;
var
  LInfo: TMCPResourceInfo;
begin
  Result := False;
  AArgs := [];

  // exact static matches win over templates
  for LInfo in FCapabilities.Resources do
    if (not LInfo.IsTemplate) and (LInfo.URI = AURI) and IsMethodAvailable(LInfo.RttiMethod) then
    begin
      AInfo := LInfo;
      Exit(True);
    end;

  for LInfo in FCapabilities.Resources do
    if LInfo.IsTemplate and IsMethodAvailable(LInfo.RttiMethod)
       and MatchURITemplate(LInfo.URI, AURI, AArgs) then
    begin
      AInfo := LInfo;
      Exit(True);
    end;
end;

function TMCPDispatcher.StringToValue(const AType: TRttiType; const AString: string): TValue;
var
  LJSONString: TJSONString;
begin
  // Boolean has no textual representation in JSONToValue: handle it here
  if AType.Handle = TypeInfo(Boolean) then
    Exit(SameText(AString, 'true') or (AString = '1'));

  LJSONString := TJSONString.Create(AString);
  try
    Result := JSONToValue(AType, LJSONString, nil);
  finally
    LJSONString.Free;
  end;
end;

function TMCPDispatcher.DefaultMimeTypeFor(const AType: TRttiType): string;
begin
  if not Assigned(AType) then
    Exit('');
  case AType.TypeKind of
    tkString, tkLString, tkUString, tkWString, tkChar, tkWChar:
      Result := 'text/plain';
    tkClass:
      if AType.AsInstance.MetaclassType.InheritsFrom(TStream) then
        Result := 'application/octet-stream'
      else
        Result := 'application/json';
    else
      Result := 'application/json';
  end;
end;

function TMCPDispatcher.BuildResourceContents(const AInfo: TMCPResourceInfo;
  const AURI: string; const AValue: TValue): TJSONObject;
var
  LMimeType: string;
  LJSONValue: TJSONValue;
  LStream: TStream;
  LBytes: TBytes;
  LObjectJSON: TJSONObject;
begin
  LMimeType := AInfo.MimeType;
  Result := TJSONObject.Create;
  Result.AddPair('uri', AURI);

  case AValue.Kind of
    tkString, tkLString, tkUString, tkWString, tkChar, tkWChar:
    begin
      if LMimeType = '' then
        LMimeType := 'text/plain';
      Result.AddPair('mimeType', LMimeType);
      Result.AddPair('text', AValue.AsString);
    end;

    tkClass:
    begin
      if AValue.AsObject = nil then
        Result.AddPair('text', '')
      else if AValue.AsObject is TJSONValue then
      begin
        if LMimeType = '' then
          LMimeType := 'application/json';
        Result.AddPair('mimeType', LMimeType);
        Result.AddPair('text', TJSONValue(AValue.AsObject).ToJSON);
      end
      else if AValue.AsObject is TStream then
      begin
        LStream := TStream(AValue.AsObject);
        LStream.Position := 0;
        SetLength(LBytes, LStream.Size);
        if LStream.Size > 0 then
          LStream.ReadBuffer(LBytes[0], LStream.Size);
        if LMimeType = '' then
          LMimeType := 'application/octet-stream';
        Result.AddPair('mimeType', LMimeType);
        Result.AddPair('blob', TNetEncoding.Base64.EncodeBytesToString(LBytes)
          .Replace(#13, '').Replace(#10, ''));
      end
      else
      begin
        if LMimeType = '' then
          LMimeType := 'application/json';
        Result.AddPair('mimeType', LMimeType);
      begin
        LObjectJSON := TJSONObject.ObjectToJSON(AValue.AsObject);
        try
          Result.AddPair('text', LObjectJSON.ToJSON);
        finally
          LObjectJSON.Free;
        end;
      end;
      end;
    end;

    else
    begin
      if LMimeType = '' then
        LMimeType := 'application/json';
      Result.AddPair('mimeType', LMimeType);
      LJSONValue := TJSONObject.TValueToJSONValue(AValue);
      try
        Result.AddPair('text', LJSONValue.ToJSON);
      finally
        LJSONValue.Free;
      end;
    end;
  end;

  // MCP Apps: hosts read _meta.ui (csp, prefersBorder, ...) from the contents
  AddMeta(Result, AInfo.Meta);
end;

function TMCPDispatcher.HandleResourcesRead(const AParams: TJSONObject): TJSONValue;
var
  LURI: string;
  LInfo: TMCPResourceInfo;
  LArgs: TArray<TPair<string, string>>;
  LParams: TArray<TRttiParameter>;
  LValues: TArray<TValue>;
  LIndex: Integer;
  LParamName, LParamValue: string;
  LFound: Boolean;
  LArg: TPair<string, string>;
  LResultValue: TValue;
  LResult, LContents: TJSONObject;
  LContentsArray: TJSONArray;
begin
  if not Assigned(AParams) then
    raise EMCPError.Create(JSONRPC_INVALID_PARAMS, 'Missing params');

  LURI := AParams.ReadStringValue('uri');
  if not FindResourceByURI(LURI, LInfo, LArgs) then
    raise EMCPError.Create(MCP_RESOURCE_NOT_FOUND, 'Resource not found: ' + LURI);

  LParams := LInfo.RttiMethod.GetParameters;
  SetLength(LValues, Length(LParams));
  for LIndex := 0 to High(LParams) do
  begin
    LParamName := GetParamName(LParams[LIndex]);
    LFound := False;
    for LArg in LArgs do
      if SameText(LArg.Key, LParamName) then
      begin
        LParamValue := LArg.Value;
        LFound := True;
        Break;
      end;
    if not LFound then
      raise EMCPError.Create(MCP_RESOURCE_NOT_FOUND
      , Format('Resource template parameter [%s] not found in URI', [LParamName]));
    try
      LValues[LIndex] := StringToValue(LParams[LIndex].ParamType, LParamValue);
    except
      on E: Exception do
        raise EMCPError.Create(MCP_RESOURCE_NOT_FOUND
        , Format('Invalid value for template parameter [%s]: %s', [LParamName, E.Message]));
    end;
  end;

  LResultValue := TRttiHelper.Invoke(LInfo.RttiMethod, FInstance, LValues);
  try
    LContents := BuildResourceContents(LInfo, LURI, LResultValue);
  finally
    DisposeToolResult(LInfo.RttiMethod, LResultValue);
  end;

  LResult := TJSONObject.Create;
  LContentsArray := TJSONArray.Create;
  LContentsArray.AddElement(LContents);
  LResult.AddPair('contents', LContentsArray);
  Result := LResult;
end;

function TMCPDispatcher.HandlePromptsList(const AParams: TJSONObject): TJSONValue;
var
  LResult: TJSONObject;
  LArray, LArguments: TJSONArray;
  LInfo: TMCPPromptInfo;
  LItem, LArgument: TJSONObject;
  LParam: TRttiParameter;
begin
  LResult := TJSONObject.Create;
  LArray := TJSONArray.Create;
  LResult.AddPair('prompts', LArray);

  for LInfo in FCapabilities.Prompts do
  begin
    if not IsMethodAvailable(LInfo.RttiMethod) then
      Continue;
    LItem := TJSONObject.Create;
    LItem.AddPair('name', LInfo.Name);
    if LInfo.Description <> '' then
      LItem.AddPair('description', LInfo.Description);

    LArguments := TJSONArray.Create;
    for LParam in LInfo.RttiMethod.GetParameters do
    begin
      LArgument := TJSONObject.Create;
      LArgument.AddPair('name', GetParamName(LParam));
      if GetParamDescription(LParam) <> '' then
        LArgument.AddPair('description', GetParamDescription(LParam));
      LArgument.AddPair('required', TJSONTrue.Create);
      LArguments.AddElement(LArgument);
    end;
    LItem.AddPair('arguments', LArguments);
    LArray.AddElement(LItem);
  end;

  Result := LResult;
end;

function TMCPDispatcher.BuildPromptResult(const AInfo: TMCPPromptInfo;
  const AValue: TValue): TJSONObject;
var
  LMessages: TJSONArray;
  LMessage, LContent: TJSONObject;
  LText: string;
  LJSONValue: TJSONValue;
begin
  Result := TJSONObject.Create;
  if AInfo.Description <> '' then
    Result.AddPair('description', AInfo.Description);

  // a TJSONArray result is used verbatim as the messages array
  if AValue.IsObject and (AValue.AsObject is TJSONArray) then
  begin
    Result.AddPair('messages', TJSONArray(AValue.AsObject).Clone as TJSONArray);
    Exit;
  end;

  case AValue.Kind of
    tkString, tkLString, tkUString, tkWString, tkChar, tkWChar:
      LText := AValue.AsString;
    else
    begin
      LJSONValue := TJSONObject.TValueToJSONValue(AValue);
      try
        LText := LJSONValue.ToJSON;
      finally
        LJSONValue.Free;
      end;
    end;
  end;

  LMessages := TJSONArray.Create;
  LMessage := TJSONObject.Create;
  LMessage.AddPair('role', 'user');
  LContent := TJSONObject.Create;
  LContent.AddPair('type', 'text');
  LContent.AddPair('text', LText);
  LMessage.AddPair('content', LContent);
  LMessages.AddElement(LMessage);
  Result.AddPair('messages', LMessages);
end;

function TMCPDispatcher.HandlePromptsGet(const AParams: TJSONObject): TJSONValue;
var
  LName: string;
  LInfo, LFound: TMCPPromptInfo;
  LIsFound: Boolean;
  LArguments: TJSONObject;
  LParams: TArray<TRttiParameter>;
  LValues: TArray<TValue>;
  LIndex: Integer;
  LParamName: string;
  LJSONArg: TJSONValue;
  LResultValue: TValue;
begin
  if not Assigned(AParams) then
    raise EMCPError.Create(JSONRPC_INVALID_PARAMS, 'Missing params');

  LName := AParams.ReadStringValue('name');
  LIsFound := False;
  for LInfo in FCapabilities.Prompts do
    if SameText(LInfo.Name, LName) and IsMethodAvailable(LInfo.RttiMethod) then
    begin
      LFound := LInfo;
      LIsFound := True;
      Break;
    end;
  // filtered-out prompts answer as if they did not exist (no existence leak)
  if not LIsFound then
    raise EMCPError.Create(JSONRPC_INVALID_PARAMS, 'Unknown prompt: ' + LName);

  LArguments := nil;
  if AParams.GetValue('arguments') is TJSONObject then
    LArguments := TJSONObject(AParams.GetValue('arguments'));

  LParams := LFound.RttiMethod.GetParameters;
  SetLength(LValues, Length(LParams));
  for LIndex := 0 to High(LParams) do
  begin
    LParamName := GetParamName(LParams[LIndex]);
    LJSONArg := nil;
    if Assigned(LArguments) then
      LJSONArg := LArguments.GetValue(LParamName);
    if (not Assigned(LJSONArg)) or (LJSONArg is TJSONNull) then
      raise EMCPError.Create(JSONRPC_INVALID_PARAMS, 'Missing argument: ' + LParamName);
    try
      // prompt argument values are strings per MCP spec
      LValues[LIndex] := StringToValue(LParams[LIndex].ParamType, LJSONArg.Value);
    except
      on E: EMCPError do
        raise;
      on E: Exception do
        raise EMCPError.Create(JSONRPC_INVALID_PARAMS
        , Format('Invalid argument [%s]: %s', [LParamName, E.Message]));
    end;
  end;

  LResultValue := TRttiHelper.Invoke(LFound.RttiMethod, FInstance, LValues);
  try
    Result := BuildPromptResult(LFound, LResultValue);
  finally
    DisposeToolResult(LFound.RttiMethod, LResultValue);
  end;
end;

function TMCPDispatcher.BuildResponse(const AId: TJSONValue): TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('jsonrpc', JSONRPC_VERSION);
  if Assigned(AId) then
    Result.AddPair('id', AId.Clone as TJSONValue)
  else
    Result.AddPair('id', TJSONNull.Create);
end;

function TMCPDispatcher.BuildResultResponse(const AId: TJSONValue;
  const AResult: TJSONValue): TJSONObject;
begin
  Result := BuildResponse(AId);
  Result.AddPair('result', AResult);
end;

function TMCPDispatcher.BuildErrorResponse(const AId: TJSONValue;
  const ACode: Integer; const AMessage: string): TJSONObject;
var
  LError: TJSONObject;
begin
  Result := BuildResponse(AId);
  LError := TJSONObject.Create;
  LError.AddPair('code', TJSONNumber.Create(ACode));
  LError.AddPair('message', AMessage);
  Result.AddPair('error', LError);
end;

end.
