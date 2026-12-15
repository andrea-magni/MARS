(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Core.Routes;

{$I MARS.inc}

interface

uses {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}
  System.SysUtils, System.Classes, System.Rtti, System.TypInfo, System.Generics.Collections, System.SyncObjs
, MARS.Core.Activation.Interfaces, MARS.Core.Application.Interfaces
, MARS.Core.Engine.Interfaces, MARS.Core.RequestAndResponse.Interfaces
, MARS.Core.URL, MARS.Core.Token, MARS.Core.Attributes, MARS.Core.Exceptions
, MARS.Core.Injection, MARS.Core.Injection.Types, MARS.Core.Registry.Utils, MARS.Rtti.Utils
;

type
  TMARSRouter = class;
  TMARSRoute = class;

  // Handler context: request parameters, injection and response of the current request.
  TMARSRouteContext = record
  private
    FActivation: IMARSActivation;
    FMiddlewareName: string;
    function GetApplication: IMARSApplication;
    function GetEngine: IMARSEngine;
    function GetRequest: IMARSRequest;
    function GetResponse: IMARSResponse;
    function GetToken: TMARSToken;
    function GetURL: TMARSURL;
    function ReadParam<T>(const AAttribute: RequestParamAttribute): T;
  public
    constructor Create(const AActivation: IMARSActivation); overload;
    constructor Create(const AActivation: IMARSActivation; const AMiddlewareName: string); overload;

    // request parameters ([PathParam], [QueryParam], ... of the resources)
    function Path<T>(const AName: string): T;
    function Query<T>(const AName: string): T; overload;
    function Query<T>(const AName: string; const ADefault: T): T; overload;
    function Header<T>(const AName: string): T; overload;
    function Header<T>(const AName: string; const ADefault: T): T; overload;
    function Cookie<T>(const AName: string): T; overload;
    function Cookie<T>(const AName: string; const ADefault: T): T; overload;
    function Form<T>(const AName: string): T;
    function Body<T>: T;
    // application parameter (configuration)
    function Config<T>(const AName: string; const ADefault: T): T;

    // any value an injection service provides ([Context] of the resources)
    function Inject<T>: T;
    // AObject is freed at the end of the request
    function Own<T: class>(const AObject: T): T;

    // response helpers
    procedure Status(const AStatusCode: Integer);
    procedure Created(const ALocation: string = '');
    procedure NoContent;

    property Activation: IMARSActivation read FActivation;
    // inside a middleware: the name it was registered with (Use('name', ...), the class name or
    // MiddlewareName of a class-based one); '' for an unnamed middleware and in handlers
    property MiddlewareName: string read FMiddlewareName;
    property Application: IMARSApplication read GetApplication;
    property Engine: IMARSEngine read GetEngine;
    property Request: IMARSRequest read GetRequest;
    property Response: IMARSResponse read GetResponse;
    property Token: TMARSToken read GetToken;
    property URL: TMARSURL read GetURL;
  end;

  TMARSRouteFunc<TResult> = reference to function (const C: TMARSRouteContext): TResult;
  TMARSRouteBodyFunc<TBody, TResult> = reference to function (const C: TMARSRouteContext; const ABody: TBody): TResult;
  // a typed body, no result (as a resource procedure with a [BodyParam])
  TMARSRouteBodyProc<TBody> = reference to procedure (const C: TMARSRouteContext; const ABody: TBody);
  TMARSRouteProc = reference to procedure (const C: TMARSRouteContext);
  TMARSRouteDefineProc = reference to procedure (const R: TMARSRouter);
  // ANext runs the rest of the chain: the inner middlewares, the handler and the
  // serialization of its result; not calling it skips them (the middleware answers)
  TMARSRouteMiddleware = reference to procedure (const C: TMARSRouteContext; const ANext: TProc);

  // Class-based middleware: a new instance for each request, with its [Context] fields and
  // properties injected as for a resource (token, URL, FireDAC, custom services...), freed
  // after Execute. Register it with Use<TMyMiddleware> or Use(TMyMiddleware).
  TMARSMiddleware = class abstract
  public
    constructor Create; virtual;
    procedure Execute(const C: TMARSRouteContext; const ANext: TProc); virtual; abstract;
    // the name used by SkipMiddleware: the class name, unless overridden
    class function MiddlewareName: string; virtual;
  end;
  TMARSMiddlewareClass = class of TMARSMiddleware;

  // a middleware of a route, a group or an application: a procedure or a class, with a name
  // ('' for an anonymous procedure registered without a name)
  TMARSMiddlewareEntry = record
    Name: string;
    Proc: TMARSRouteMiddleware;
    MiddlewareClass: TMARSMiddlewareClass;
  end;

  // Leaves out the middleware named AName (of the enclosing groups or of the application).
  // On a route or a group (SkipMiddleware), or on a resource class or method when the
  // application middlewares wrap the resources (Middlewares.Resources).
  SkipMiddlewareAttribute = class(MARSAttribute)
  private
    FName: string;
  public
    constructor Create(const AName: string);
    property Name: string read FName;
  end;

  TMARSRouteInvoker = reference to function (const AActivation: IMARSActivation): TValue;

  // the invokers of the typed handlers of TMARSRouter.Map and MapBody (FPC: a generic method
  // cannot hold a closure when another unit specializes it, a method of a generic class can)
  TMARSRouteInvokers<T> = class
  public
    class function FromFunc(const AHandler: TMARSRouteFunc<T>): TMARSRouteInvoker; static;
    class function FromBodyProc(const AHandler: TMARSRouteBodyProc<T>): TMARSRouteInvoker; static;
  end;

  TMARSRouteInvokers<TBody, TResult> = class
  public
    class function FromBodyFunc(const AHandler: TMARSRouteBodyFunc<TBody, TResult>): TMARSRouteInvoker; static;
  end;

  // holder whose field is the injection destination of TMARSRouteContext (type T, [Context])
  TMARSRouteValue<T> = class
  private
    class var FField: TRttiField;
  public
    [Context] Value: T;
    // the RTTI of Value, cached for each T (no lock once known)
    class function Field: TRttiField; static;
  end;

  TMARSRouteSegmentKind = (rskLiteral, rskParam, rskWildcard);

  TMARSRouteSegment = record
    Kind: TMARSRouteSegmentKind;
    Text: string;        // literal text or parameter name
    Constraint: string;  // '', 'int', 'guid', 'alpha'
    function Matches(const AToken: string): Boolean;
    function Rank: Integer;
    function ShapeKey(const AWithConstraint: Boolean): string;
  end;

  // a request header for the documentation (OpenAPI) only: MetaHeader of a route or a group
  TMARSRouteMetaHeader = record
    Name: string;
    Description: string;
    Required: Boolean;
  end;

  TMARSRouteItem = class
  private
    FAttributes: TObjectList<TCustomAttribute>;
    FMetaHeaders: TArray<TMARSRouteMetaHeader>;
    FSummary: string;
    FDescription: string;
    FHidden: Boolean;
    FMiddlewares: TArray<TMARSMiddlewareEntry>;
  protected
    procedure AddAttribute(const AAttribute: TCustomAttribute);
    procedure AddMetaHeader(const AName, ADescription: string; const ARequired: Boolean);
    procedure AddMiddleware(const AName: string; const AProc: TMARSRouteMiddleware;
      const AMiddlewareClass: TMARSMiddlewareClass);
  public
    constructor Create; virtual;
    destructor Destroy; override;
    function GetAttributes: TArray<TCustomAttribute>;

    // documentation (OpenAPI)
    property SummaryText: string read FSummary;
    property DescriptionText: string read FDescription;
    property IsHidden: Boolean read FHidden;
    property MetaHeaders: TArray<TMARSRouteMetaHeader> read FMetaHeaders;
    property Middlewares: TArray<TMARSMiddlewareEntry> read FMiddlewares;
  end;

  // a parameter declared on a route for the documentation (OpenAPI)
  TMARSRouteParam = record
    Kind: string;         // QueryParam, HeaderParam, CookieParam, FormParam
    SwaggerKind: string;  // query, header, cookie, formData
    Name: string;
    DataType: PTypeInfo;
    Description: string;
    Required: Boolean;
  end;

  TMARSRoute = class(TMARSRouteItem)
  private
    FRouter: TMARSRouter;
    FHttpMethod: string;
    FTemplate: string;
    FPrototypePath: string;
    FSegments: TArray<TMARSRouteSegment>;
    FResultType: PTypeInfo;
    FBodyType: PTypeInfo;
    FBodyRequired: Boolean;
    FResultTypeName: string;
    FResultMetaType: PTypeInfo;
    FResultDescription: string;
    FInvoker: TMARSRouteInvoker;
    FName: string;
    FNameSet: Boolean;
    FRelativePrototypePath: string;
    FParams: TArray<TMARSRouteParam>;
    function GetGroupAttributes: TArray<TCustomAttribute>;
    function GetGroupMetaHeaders: TArray<TMARSRouteMetaHeader>;
    function GetOperationId: string;
    procedure CheckRequiredParams(const AActivation: IMARSActivation);
  protected
    function AddParam(const AKind, ASwaggerKind, AName: string; const ADataType: PTypeInfo;
      const ADescription: string; const ARequired: Boolean): TMARSRoute;
  public
    constructor Create(const ARouter: TMARSRouter; const AHttpMethod, APath: string;
      const AResultType, ABodyType: PTypeInfo; const AInvoker: TMARSRouteInvoker); reintroduce;

    function MatchesPath(const ATokens: TArray<string>): Boolean;
    function CompareSpecificity(const AOther: TMARSRoute): Integer;
    function ShapeKey(const AWithConstraints: Boolean): string;
    function Invoke(const AActivation: IMARSActivation): TValue;
    // runs the middlewares of the groups (outer first) and of the route around AEndpoint
    procedure Execute(const AActivation: IMARSActivation; const AEndpoint: TProc);

    // declarations (same meaning as the attributes of a resource method)
    function RolesAllowed(const ARoles: string): TMARSRoute;
    function PermitAll: TMARSRoute;
    function DenyAll: TMARSRoute;
    function Authenticated: TMARSRoute;
    function Produces(const AMediaType: string): TMARSRoute;
    function Consumes(const AMediaType: string): TMARSRoute;
    function CustomHeader(const AName, AValue: string): TMARSRoute;
    function NoLog: TMARSRoute;
    function ResultIsReference: TMARSRoute;
    function Attribute(const AAttribute: TCustomAttribute): TMARSRoute;
    function Name(const AName: string): TMARSRoute;
    // the typed body is required (default) or optional, in the OpenAPI document (as [Required] on
    // the body parameter of a resource method)
    function BodyRequired(const ARequired: Boolean): TMARSRoute;
    // the shape of the result for the documentation (OpenAPI), as [MetaResult] of a resource
    // method, i.e. the rows of a dataset: MetaResult(TypeInfo(TArray<TCustomerRow>)), or by
    // qualified name ('Unit.TType', 'TArray<Unit.TType>': the type must be used elsewhere too)
    function MetaResult(const ATypeInfo: PTypeInfo; const ADescription: string = ''): TMARSRoute; overload;
    function MetaResult(const ATypeName: string; const ADescription: string = ''): TMARSRoute; overload;

    // documentation (OpenAPI)
    function Summary(const AText: string): TMARSRoute;
    function Description(const AText: string): TMARSRoute;
    function Hidden: TMARSRoute;

    // middleware around this route (after the ones of its groups): a procedure, optionally
    // named, or a class (a new instance for each request, named after the class)
    function Use(const AMiddleware: TMARSRouteMiddleware): TMARSRoute; overload;
    function Use(const AName: string; const AMiddleware: TMARSRouteMiddleware): TMARSRoute; overload;
    function Use(const AMiddlewareClass: TMARSMiddlewareClass): TMARSRoute; overload;
    function Use<T: TMARSMiddleware>: TMARSRoute; overload;
    // leaves out the middleware named AName of the groups or of the application
    function SkipMiddleware(const AName: string): TMARSRoute;
    function QueryParam<T>(const AName: string; const ADescription: string = ''; const ARequired: Boolean = False): TMARSRoute;
    function HeaderParam<T>(const AName: string; const ADescription: string = ''; const ARequired: Boolean = False): TMARSRoute;
    // a request header for the documentation (OpenAPI) only, as [MetaHeader]: one a middleware
    // or the handler reads by itself (HeaderParam declares and checks a header of the route)
    function MetaHeader(const AName: string; const ADescription: string = ''; const ARequired: Boolean = False): TMARSRoute;
    function CookieParam<T>(const AName: string; const ADescription: string = ''; const ARequired: Boolean = False): TMARSRoute;
    function FormParam<T>(const AName: string; const ADescription: string = ''; const ARequired: Boolean = False): TMARSRoute;

    property HttpMethod: string read FHttpMethod;
    property Template: string read FTemplate;
    property PrototypePath: string read FPrototypePath;
    property Segments: TArray<TMARSRouteSegment> read FSegments;
    property ResultType: PTypeInfo read FResultType;
    property BodyType: PTypeInfo read FBodyType;
    property IsBodyRequired: Boolean read FBodyRequired;
    property ResultTypeName: string read FResultTypeName;
    property ResultMetaType: PTypeInfo read FResultMetaType;
    property ResultDescription: string read FResultDescription;
    property Router: TMARSRouter read FRouter;
    property RouteName: string read FName;
    // Name(...) when given, otherwise derived from method and path (i.e. get_people_id)
    property OperationId: string read GetOperationId;
    // path of the route relative to its group, without constraints (i.e. {id})
    property RelativePrototypePath: string read FRelativePrototypePath;
    property Params: TArray<TMARSRouteParam> read FParams;
    property Attributes: TArray<TCustomAttribute> read GetAttributes;
    // attributes of the enclosing groups, innermost first
    property GroupAttributes: TArray<TCustomAttribute> read GetGroupAttributes;
    // MetaHeader of the groups of the route, the nearest first
    property GroupMetaHeaders: TArray<TMARSRouteMetaHeader> read GetGroupMetaHeaders;
  end;

  TMARSRouteTable = class;

  TMARSRouter = class(TMARSRouteItem)
  private
    FParent: TMARSRouter;
    FTable: TMARSRouteTable;
    FPath: string;
    FFullPath: string;
    FPrototypePath: string;
    FName: string;
    FGroups: TObjectList<TMARSRouter>;
    FRoutes: TObjectList<TMARSRoute>;
  protected
    function AddRoute(const AHttpMethod, APath: string; const AResultType, ABodyType: PTypeInfo;
      const AInvoker: TMARSRouteInvoker): TMARSRoute;
  public
    constructor Create(const ATable: TMARSRouteTable; const AParent: TMARSRouter; const APath: string); reintroduce;
    destructor Destroy; override;

    function Group(const APath: string; const ADefine: TMARSRouteDefineProc): TMARSRouter;

    function Map<TResult>(const AHttpMethod, APath: string; const AHandler: TMARSRouteFunc<TResult>): TMARSRoute; overload;
    function Map<TBody, TResult>(const AHttpMethod, APath: string; const AHandler: TMARSRouteBodyFunc<TBody, TResult>): TMARSRoute; overload;
    function Map(const AHttpMethod, APath: string; const AHandler: TMARSRouteProc): TMARSRoute; overload;
    // a typed body, no result: MapBody, PostBody, PutBody, PatchBody (a generic overload of Post
    // would be ambiguous with Post<TResult>)
    function MapBody<TBody>(const AHttpMethod, APath: string; const AHandler: TMARSRouteBodyProc<TBody>): TMARSRoute;
    function PostBody<TBody>(const APath: string; const AHandler: TMARSRouteBodyProc<TBody>): TMARSRoute;
    function PutBody<TBody>(const APath: string; const AHandler: TMARSRouteBodyProc<TBody>): TMARSRoute;
    function PatchBody<TBody>(const APath: string; const AHandler: TMARSRouteBodyProc<TBody>): TMARSRoute;

    function Get<TResult>(const APath: string; const AHandler: TMARSRouteFunc<TResult>): TMARSRoute; overload;
    function Get(const APath: string; const AHandler: TMARSRouteProc): TMARSRoute; overload;
    function Post<TResult>(const APath: string; const AHandler: TMARSRouteFunc<TResult>): TMARSRoute; overload;
    function Post<TBody, TResult>(const APath: string; const AHandler: TMARSRouteBodyFunc<TBody, TResult>): TMARSRoute; overload;
    function Post(const APath: string; const AHandler: TMARSRouteProc): TMARSRoute; overload;
    function Put<TResult>(const APath: string; const AHandler: TMARSRouteFunc<TResult>): TMARSRoute; overload;
    function Put<TBody, TResult>(const APath: string; const AHandler: TMARSRouteBodyFunc<TBody, TResult>): TMARSRoute; overload;
    function Put(const APath: string; const AHandler: TMARSRouteProc): TMARSRoute; overload;
    function Patch<TResult>(const APath: string; const AHandler: TMARSRouteFunc<TResult>): TMARSRoute; overload;
    function Patch<TBody, TResult>(const APath: string; const AHandler: TMARSRouteBodyFunc<TBody, TResult>): TMARSRoute; overload;
    function Patch(const APath: string; const AHandler: TMARSRouteProc): TMARSRoute; overload;
    function Delete<TResult>(const APath: string; const AHandler: TMARSRouteFunc<TResult>): TMARSRoute; overload;
    function Delete(const APath: string; const AHandler: TMARSRouteProc): TMARSRoute; overload;

    // declarations for every route of the group (same meaning as the attributes of a resource class)
    function RolesAllowed(const ARoles: string): TMARSRouter;
    function PermitAll: TMARSRouter;
    function DenyAll: TMARSRouter;
    function Authenticated: TMARSRouter;
    function Produces(const AMediaType: string): TMARSRouter;
    function Consumes(const AMediaType: string): TMARSRouter;
    function CustomHeader(const AName, AValue: string): TMARSRouter;
    function NoLog: TMARSRouter;
    function Attribute(const AAttribute: TCustomAttribute): TMARSRouter;

    // documentation (OpenAPI)
    function Summary(const AText: string): TMARSRouter;
    // a request header of every route of the group, nested groups included, for the
    // documentation only (as [MetaHeader] on a resource): i.e. the API key a middleware checks
    function MetaHeader(const AName: string; const ADescription: string = ''; const ARequired: Boolean = False): TMARSRouter;
    function Description(const AText: string): TMARSRouter;
    function Hidden: TMARSRouter;

    // middleware around every route of the group, nested groups included: a procedure,
    // optionally named, or a class (a new instance for each request, named after the class)
    function Use(const AMiddleware: TMARSRouteMiddleware): TMARSRouter; overload;
    function Use(const AName: string; const AMiddleware: TMARSRouteMiddleware): TMARSRouter; overload;
    function Use(const AMiddlewareClass: TMARSMiddlewareClass): TMARSRouter; overload;
    function Use<T: TMARSMiddleware>: TMARSRouter; overload;
    // leaves out, for the routes of the group, the middleware named AName of the enclosing
    // groups or of the application
    function SkipMiddleware(const AName: string): TMARSRouter;

    property Parent: TMARSRouter read FParent;
    property Path: string read FPath;
    property FullPath: string read FFullPath;
    // FullPath without constraints (i.e. people/{id}/orders)
    property PrototypePath: string read FPrototypePath;
    // name of the module (MARSRoutes) for a module group
    property GroupName: string read FName;
    property Table: TMARSRouteTable read FTable;
  end;

  // Routes of an application (IMARSApplication.RouteTable owns it)
  TMARSRouteTable = class
  private
    // not counted: the application owns the table (a [Weak] interface is a strong one under FPC)
    FApplication: Pointer;
    FRoot: TMARSRouter;
    FRoutes: TList<TMARSRoute>;
    function GetApplication: IMARSApplication;
  protected
    procedure Add(const ARoute: TMARSRoute);
  public
    constructor Create(const AApplication: IMARSApplication);
    destructor Destroy; override;

    function Match(const ATokens: TArray<string>; const AHttpMethod: string;
      out ARoute: TMARSRoute; out AAllowedMethods: string): Boolean;

    // True when the middlewares of the application (Root.Use) also run around the
    // methods of the resources: application parameter Middlewares.Resources,
    // DefaultMiddlewaresOnResources when not set
    function MiddlewaresOnResources: Boolean;
    // runs the middlewares of the application around AEndpoint (a resource method),
    // when MiddlewaresOnResources; AEndpoint alone otherwise
    procedure ExecuteResource(const AActivation: IMARSActivation; const AEndpoint: TProc);

    property Root: TMARSRouter read FRoot;
    property Routes: TList<TMARSRoute> read FRoutes;
    property Application: IMARSApplication read GetApplication;

    class var DefaultMiddlewaresOnResources: Boolean;

    class function ForApplication(const AApplication: IMARSApplication): TMARSRouteTable;
    // the routes of AApplication, if any, in definition order: group (name of the module,
    // 'Routes' for routes defined on the application), path relative to the application
    // without constraints (i.e. people/{id}), HTTP method
    class procedure EnumerateRoutes(const AApplication: IMARSApplication;
      const ADoSomething: TProc<string, string, string>);
  end;

  // Holds the TRttiContext the holder fields belong to
  TMARSRouteRtti = class
  private
    class var FContext: TRttiContext;
    class var FFields: TDictionary<PTypeInfo, TRttiField>;
    class var FLock: TCriticalSection;
  public
    class constructor ClassCreate;
    class destructor ClassDestroy;
    class function ValueField(const AHolderType: PTypeInfo): TRttiField;
    class function RttiType(const ATypeInfo: PTypeInfo): TRttiType;
  end;

  TMARSRouteModule = record
    Name: string;
    Path: string;
    Define: TMARSRouteDefineProc;
  end;

  TMARSRouteModules = class
  private
    class var FModules: TDictionary<string, TMARSRouteModule>;
  public
    class constructor ClassCreate;
    class destructor ClassDestroy;
    class procedure Register(const AName, APath: string; const ADefine: TMARSRouteDefineProc);
    class function AddTo(const AApplication: IMARSApplication; const AModules: string): Boolean;
  end;

  ERouteDefinitionException = class(EMARSException);

const
  MIDDLEWARES_RESOURCES_PARAM = 'Middlewares.Resources';

  // Registers a module of routes (typically in the initialization section of a unit);
  // IMARSApplication.AddRoutes adds it to an application (wildcards allowed, as AddResource).
  procedure MARSRoutes(const AName, APath: string; const ADefine: TMARSRouteDefineProc);

  // Root router of AApplication: routes defined in code, i.e. in the Server.Ignition
  function MARSRoutesOf(const AApplication: IMARSApplication): TMARSRouter;

implementation

uses
  System.StrUtils, System.Character
, MARS.Core.MediaType, MARS.Core.Utils
;

procedure MARSRoutes(const AName, APath: string; const ADefine: TMARSRouteDefineProc);
begin
  TMARSRouteModules.Register(AName, APath, ADefine);
end;

function MARSRoutesOf(const AApplication: IMARSApplication): TMARSRouter;
begin
  Result := TMARSRouteTable.ForApplication(AApplication).Root;
end;

function SplitPath(const APath: string): TArray<string>;
begin
  Result := APath.Split([TMARSURL.URL_PATH_SEPARATOR], TStringSplitOptions.ExcludeEmpty);
end;

function CombineRoutePath(const ALeft, ARight: string): string;
begin
  Result := string.Join(TMARSURL.URL_PATH_SEPARATOR, SplitPath(ALeft) + SplitPath(ARight));
end;

function ParseRouteTemplate(const ATemplate, AWhat: string; out APrototypePath: string): TArray<TMARSRouteSegment>;
var
  LTokens: TArray<string>;
  LPrototype: TArray<string>;
  LIndex, LColon: Integer;
  LToken, LInner: string;
  LSegment: TMARSRouteSegment;
begin
  LTokens := SplitPath(ATemplate);
  SetLength(Result, Length(LTokens));
  SetLength(LPrototype, Length(LTokens));
  for LIndex := 0 to High(LTokens) do
  begin
    LToken := LTokens[LIndex];
    LSegment := Default(TMARSRouteSegment);
    if LToken.StartsWith('{') and LToken.EndsWith('}') then
    begin
      LInner := LToken.Substring(1, LToken.Length - 2).Trim;
      if LInner = '*' then
      begin
        if LIndex < High(LTokens) then
          raise ERouteDefinitionException.CreateFmt('Route %s: {*} must be the last segment', [AWhat]);
        LSegment.Kind := rskWildcard;
        LSegment.Text := '*';
        LPrototype[LIndex] := TMARSURL.PATH_PARAM_WILDCARD;
      end
      else
      begin
        LSegment.Kind := rskParam;
        LColon := LInner.IndexOf(':');
        if LColon > -1 then
        begin
          LSegment.Text := LInner.Substring(0, LColon).Trim;
          LSegment.Constraint := LInner.Substring(LColon + 1).Trim.ToLower;
          if not MatchStr(LSegment.Constraint, ['int', 'guid', 'alpha']) then
            raise ERouteDefinitionException.CreateFmt('Route %s: unknown constraint "%s" (int, guid, alpha)'
              , [AWhat, LSegment.Constraint]);
        end
        else
          LSegment.Text := LInner;
        if LSegment.Text = '' then
          raise ERouteDefinitionException.CreateFmt('Route %s: parameter without a name', [AWhat]);
        LPrototype[LIndex] := '{' + LSegment.Text + '}';
      end;
    end
    else
    begin
      LSegment.Kind := rskLiteral;
      LSegment.Text := LToken;
      LPrototype[LIndex] := LToken;
    end;
    Result[LIndex] := LSegment;
  end;
  APrototypePath := string.Join(TMARSURL.URL_PATH_SEPARATOR, LPrototype);
end;

{ TMARSRouteValue<T> }

class function TMARSRouteValue<T>.Field: TRttiField;
begin
  Result := FField;
  if not Assigned(Result) then
  begin
    Result := TMARSRouteRtti.ValueField(TypeInfo(TMARSRouteValue<T>));
    FField := Result;
  end;
end;

{ TMARSRouteContext }

constructor TMARSRouteContext.Create(const AActivation: IMARSActivation);
begin
  FActivation := AActivation;
  FMiddlewareName := '';
end;


constructor TMARSRouteContext.Create(const AActivation: IMARSActivation; const AMiddlewareName: string);
begin
  FActivation := AActivation;
  FMiddlewareName := AMiddlewareName;
end;

function TMARSRouteContext.ReadParam<T>(const AAttribute: RequestParamAttribute): T;
var
  LValue: TValue;
begin
  try
    try
      LValue := AAttribute.GetValue(TMARSRouteValue<T>.Field, FActivation);
    except
      on E: EMARSHttpException do
        raise;
      on E: Exception do
        raise EMARSApplicationException.CreateFmt('Bad parameter value (%s %s): %s'
          , [AAttribute.Kind, NamedRequestParamAttribute(AAttribute).Name, E.Message], 400);
    end;
  finally
    AAttribute.Free;
  end;
  FActivation.AddToContext(LValue); // objects read from the request are freed with the activation

  if LValue.IsEmpty then
    Result := Default(T)
  else
    Result := LValue.AsType<T>;
end;

function TMARSRouteContext.Path<T>(const AName: string): T;
begin
  Result := ReadParam<T>(PathParamAttribute.Create(AName));
end;

function TMARSRouteContext.Query<T>(const AName: string): T;
begin
  Result := ReadParam<T>(QueryParamAttribute.Create(AName));
end;

function TMARSRouteContext.Query<T>(const AName: string; const ADefault: T): T;
begin
  if Request.GetQueryParamIndex(AName) = -1 then
    Result := ADefault
  else
    Result := Query<T>(AName);
end;

function TMARSRouteContext.Header<T>(const AName: string): T;
begin
  Result := ReadParam<T>(HeaderParamAttribute.Create(AName));
end;

function TMARSRouteContext.Header<T>(const AName: string; const ADefault: T): T;
begin
  if Request.GetHeaderParamValue(AName) = '' then
    Result := ADefault
  else
    Result := Header<T>(AName);
end;

function TMARSRouteContext.Cookie<T>(const AName: string): T;
begin
  Result := ReadParam<T>(CookieParamAttribute.Create(AName));
end;

function TMARSRouteContext.Cookie<T>(const AName: string; const ADefault: T): T;
begin
  if Request.GetCookieParamIndex(AName) = -1 then
    Result := ADefault
  else
    Result := Cookie<T>(AName);
end;

function TMARSRouteContext.Form<T>(const AName: string): T;
begin
  Result := ReadParam<T>(FormParamAttribute.Create(AName));
end;

function TMARSRouteContext.Body<T>: T;
var
  LValue: TValue;
  LAttribute: BodyParamAttribute;
begin
  LAttribute := BodyParamAttribute.Create;
  try
    try
      LValue := LAttribute.GetValue(TMARSRouteValue<T>.Field, FActivation);
    except
      on E: EMARSHttpException do
        raise;
      on E: Exception do
        raise EMARSApplicationException.CreateFmt('Bad request body: %s', [E.Message], 400);
    end;
  finally
    LAttribute.Free;
  end;
  FActivation.AddToContext(LValue);

  if LValue.IsEmpty then
    Result := Default(T)
  else
    Result := LValue.AsType<T>;
end;

function TMARSRouteContext.Config<T>(const AName: string; const ADefault: T): T;
var
  LValue: TValue;
begin
  LValue := Application.Parameters.ByName(AName, TValue.From<T>(ADefault));
  if LValue.IsType<T> then
    Result := LValue.AsType<T>
  else
    Result := StringToTValue(LValue.ToString, TMARSRouteRtti.RttiType(TypeInfo(T))).AsType<T>;
end;

function TMARSRouteContext.Inject<T>: T;
var
  LValue: TInjectionValue;
begin
  LValue := TMARSInjectionServiceRegistry.Instance.GetValue(
    TMARSRouteValue<T>.Field, FActivation);
  if not LValue.IsReference then
    FActivation.AddToContext(LValue.Value);

  if LValue.Value.IsEmpty then
    Result := Default(T)
  else
    Result := LValue.Value.AsType<T>;
end;

function TMARSRouteContext.Own<T>(const AObject: T): T;
begin
  FActivation.AddToContext(TValue.From<T>(AObject));
  Result := AObject;
end;

procedure TMARSRouteContext.Status(const AStatusCode: Integer);
begin
  Response.StatusCode := AStatusCode;
end;

procedure TMARSRouteContext.Created(const ALocation: string);
begin
  Response.StatusCode := 201;
  if ALocation <> '' then
    Response.SetHeader('Location', ALocation);
end;

procedure TMARSRouteContext.NoContent;
begin
  Response.StatusCode := 204;
end;

function TMARSRouteContext.GetApplication: IMARSApplication;
begin
  Result := FActivation.Application;
end;

function TMARSRouteContext.GetEngine: IMARSEngine;
begin
  Result := FActivation.Engine;
end;

function TMARSRouteContext.GetRequest: IMARSRequest;
begin
  Result := FActivation.Request;
end;

function TMARSRouteContext.GetResponse: IMARSResponse;
begin
  Result := FActivation.Response;
end;

function TMARSRouteContext.GetToken: TMARSToken;
begin
  Result := FActivation.Token;
end;

function TMARSRouteContext.GetURL: TMARSURL;
begin
  Result := FActivation.URL;
end;

// digits with an optional minus sign, in the Int64 range (no hex, no plus sign)
function IsIntegerToken(const AToken: string): Boolean;
var
  LIndex, LStart: Integer;
  LValue: Int64;
begin
  Result := False;
  if AToken = '' then
    Exit;
  LStart := 1;
  if AToken[1] = '-' then
    LStart := 2;
  if LStart > Length(AToken) then
    Exit;
  for LIndex := LStart to Length(AToken) do
    if not CharInSet(AToken[LIndex], ['0'..'9']) then
      Exit;
  Result := TryStrToInt64(AToken, LValue);
end;

// 8-4-4-4-12 hexadecimal digits, optionally in braces
function IsGUIDToken(const AToken: string): Boolean;
var
  LText: string;
  LIndex: Integer;
begin
  Result := False;
  LText := AToken;
  if LText.StartsWith('{') and LText.EndsWith('}') then
    LText := LText.Substring(1, LText.Length - 2);
  if LText.Length <> 36 then
    Exit;
  for LIndex := 1 to 36 do
    if LIndex in [9, 14, 19, 24] then
    begin
      if LText[LIndex] <> '-' then
        Exit;
    end
    else if not CharInSet(LText[LIndex], ['0'..'9', 'a'..'f', 'A'..'F']) then
      Exit;
  Result := True;
end;

{ TMARSRouteSegment }

function TMARSRouteSegment.Matches(const AToken: string): Boolean;
var
  LChar: Char;
begin
  case Kind of
    rskLiteral: Result := SameText(Text, AToken);
    rskWildcard: Result := True;
    else // rskParam
    begin
      if Constraint = '' then
        Result := AToken <> ''
      else if Constraint = 'int' then
        Result := IsIntegerToken(AToken)
      else if Constraint = 'guid' then
        Result := IsGUIDToken(AToken)
      else if Constraint = 'alpha' then
      begin
        Result := AToken <> '';
        for LChar in AToken do
          if not LChar.IsLetter then
            Exit(False);
      end
      else
        Result := False;
    end;
  end;
end;

function TMARSRouteSegment.Rank: Integer;
begin
  case Kind of
    rskLiteral: Result := 3;
    rskParam: if Constraint <> '' then Result := 2 else Result := 1;
    else Result := 0;
  end;
end;

function TMARSRouteSegment.ShapeKey(const AWithConstraint: Boolean): string;
begin
  case Kind of
    rskLiteral: Result := Text.ToLower;
    rskParam:
      if AWithConstraint then
        Result := '{:' + Constraint + '}'
      else
        Result := '{}';
    else Result := TMARSURL.PATH_PARAM_WILDCARD;
  end;
end;

{ TMARSRouteItem }

procedure TMARSRouteItem.AddAttribute(const AAttribute: TCustomAttribute);
begin
  if Assigned(AAttribute) then
    FAttributes.Add(AAttribute);
end;

procedure TMARSRouteItem.AddMetaHeader(const AName, ADescription: string; const ARequired: Boolean);
var
  LHeader: TMARSRouteMetaHeader;
begin
  LHeader.Name := AName;
  LHeader.Description := ADescription;
  LHeader.Required := ARequired;
  FMetaHeaders := FMetaHeaders + [LHeader];
end;

constructor TMARSRouteItem.Create;
begin
  inherited Create;
  FAttributes := TObjectList<TCustomAttribute>.Create(True);
end;

destructor TMARSRouteItem.Destroy;
begin
  FAttributes.Free;
  inherited;
end;

procedure TMARSRouteItem.AddMiddleware(const AName: string; const AProc: TMARSRouteMiddleware;
  const AMiddlewareClass: TMARSMiddlewareClass);
var
  LEntry: TMARSMiddlewareEntry;
begin
  if not Assigned(AProc) and not Assigned(AMiddlewareClass) then
    Exit;
  LEntry.Name := AName;
  LEntry.Proc := AProc;
  LEntry.MiddlewareClass := AMiddlewareClass;
  if Assigned(AMiddlewareClass) and (LEntry.Name = '') then
    LEntry.Name := AMiddlewareClass.MiddlewareName;
  FMiddlewares := FMiddlewares + [LEntry];
end;

function TMARSRouteItem.GetAttributes: TArray<TCustomAttribute>;
begin
  Result := FAttributes.ToArray;
end;

{ TMARSRoute }

constructor TMARSRoute.Create(const ARouter: TMARSRouter; const AHttpMethod, APath: string;
  const AResultType, ABodyType: PTypeInfo; const AInvoker: TMARSRouteInvoker);
begin
  inherited Create;
  FRouter := ARouter;
  FHttpMethod := AHttpMethod.ToUpper;
  FTemplate := CombineRoutePath(ARouter.FullPath, APath);
  FResultType := AResultType;
  FBodyType := ABodyType;
  // the types serialized by the route, before concurrent requests read their RTTI (FPC)
  if Assigned(AResultType) then
    TRttiHelper.ResolveAttributes(TRttiContext.Create.GetType(AResultType), False);
  if Assigned(ABodyType) then
    TRttiHelper.ResolveAttributes(TRttiContext.Create.GetType(ABodyType), False);
  FBodyRequired := True;
  FInvoker := AInvoker;
  FName := FHttpMethod + ' ' + FTemplate;
  FParams := [];

  FSegments := ParseRouteTemplate(FTemplate, FName, FPrototypePath);
  ParseRouteTemplate(APath, FName, FRelativePrototypePath);
end;

function TMARSRoute.GetOperationId: string;
var
  LSegment: TMARSRouteSegment;
begin
  if FNameSet then
    Exit(FName);
  Result := FHttpMethod.ToLower;
  for LSegment in FSegments do
    if LSegment.Kind <> rskWildcard then
      Result := Result + '_' + LSegment.Text
    else
      Result := Result + '_all';
end;

function TMARSRoute.AddParam(const AKind, ASwaggerKind, AName: string; const ADataType: PTypeInfo;
  const ADescription: string; const ARequired: Boolean): TMARSRoute;
var
  LParam: TMARSRouteParam;
begin
  LParam.Kind := AKind;
  LParam.SwaggerKind := ASwaggerKind;
  LParam.Name := AName;
  LParam.DataType := ADataType;
  LParam.Description := ADescription;
  LParam.Required := ARequired;
  FParams := FParams + [LParam];
  Result := Self;
end;

function TMARSRoute.QueryParam<T>(const AName, ADescription: string; const ARequired: Boolean): TMARSRoute;
begin
  Result := AddParam('QueryParam', 'query', AName, TypeInfo(T), ADescription, ARequired);
end;

function TMARSRoute.HeaderParam<T>(const AName, ADescription: string; const ARequired: Boolean): TMARSRoute;
begin
  Result := AddParam('HeaderParam', 'header', AName, TypeInfo(T), ADescription, ARequired);
end;

function TMARSRoute.CookieParam<T>(const AName, ADescription: string; const ARequired: Boolean): TMARSRoute;
begin
  Result := AddParam('CookieParam', 'cookie', AName, TypeInfo(T), ADescription, ARequired);
end;

function TMARSRoute.FormParam<T>(const AName, ADescription: string; const ARequired: Boolean): TMARSRoute;
begin
  Result := AddParam('FormParam', 'formData', AName, TypeInfo(T), ADescription, ARequired);
end;

function TMARSRoute.Summary(const AText: string): TMARSRoute;
begin
  FSummary := AText;
  Result := Self;
end;

function TMARSRoute.Description(const AText: string): TMARSRoute;
begin
  FDescription := AText;
  Result := Self;
end;

function TMARSRoute.Hidden: TMARSRoute;
begin
  FHidden := True;
  Result := Self;
end;

function TMARSRoute.BodyRequired(const ARequired: Boolean): TMARSRoute;
begin
  FBodyRequired := ARequired;
  Result := Self;
end;

function TMARSRoute.MetaResult(const ATypeName, ADescription: string): TMARSRoute;
begin
  FResultTypeName := ATypeName;
  FResultMetaType := nil;
  FResultDescription := ADescription;
  Result := Self;
end;

function TMARSRoute.MetaResult(const ATypeInfo: PTypeInfo; const ADescription: string): TMARSRoute;
begin
  FResultMetaType := ATypeInfo;
  FResultTypeName := '';
  FResultDescription := ADescription;
  Result := Self;
end;

function TMARSRoute.MatchesPath(const ATokens: TArray<string>): Boolean;
var
  LIndex: Integer;
begin
  for LIndex := 0 to High(FSegments) do
  begin
    if FSegments[LIndex].Kind = rskWildcard then
      Exit(True);
    if LIndex > High(ATokens) then
      Exit(False);
    if not FSegments[LIndex].Matches(ATokens[LIndex]) then
      Exit(False);
  end;
  Result := Length(ATokens) = Length(FSegments);
end;

function TMARSRoute.CompareSpecificity(const AOther: TMARSRoute): Integer;
var
  LIndex: Integer;
begin
  Result := 0;
  LIndex := 0;
  while (Result = 0) and (LIndex <= High(FSegments)) and (LIndex <= High(AOther.FSegments)) do
  begin
    Result := FSegments[LIndex].Rank - AOther.FSegments[LIndex].Rank;
    Inc(LIndex);
  end;
  // same prefix: the shorter template is the more specific one (the longer one can only
  // match the same path with a {*} matching no segment: 'files' beats 'files/{*}')
  if Result = 0 then
    Result := Length(AOther.FSegments) - Length(FSegments);
end;

function TMARSRoute.ShapeKey(const AWithConstraints: Boolean): string;
var
  LSegment: TMARSRouteSegment;
begin
  Result := FHttpMethod + ' ';
  for LSegment in FSegments do
    Result := Result + TMARSURL.URL_PATH_SEPARATOR + LSegment.ShapeKey(AWithConstraints);
end;

function TMARSRoute.GetGroupAttributes: TArray<TCustomAttribute>;
var
  LRouter: TMARSRouter;
begin
  Result := [];
  LRouter := FRouter;
  while Assigned(LRouter) do
  begin
    Result := Result + LRouter.GetAttributes;
    LRouter := LRouter.Parent;
  end;
end;

procedure TMARSRoute.CheckRequiredParams(const AActivation: IMARSActivation);
var
  LParam: TMARSRouteParam;
  LRequest: IMARSRequest;
  LFound: Boolean;
begin
  LRequest := AActivation.Request;
  for LParam in FParams do
  begin
    if not LParam.Required then
      Continue;

    if LParam.Kind = 'QueryParam' then
      LFound := LRequest.GetQueryParamIndex(LParam.Name) <> -1
    else if LParam.Kind = 'HeaderParam' then
      LFound := LRequest.GetHeaderParamValue(LParam.Name) <> ''
    else if LParam.Kind = 'CookieParam' then
      LFound := LRequest.GetCookieParamIndex(LParam.Name) <> -1
    else if LParam.Kind = 'FormParam' then
      LFound := (LRequest.GetFormParamIndex(LParam.Name) <> -1)
        or (LRequest.GetFormFileParamIndex(LParam.Name) <> -1)
    else
      LFound := True;

    if not LFound then
      raise ERequiredException.CreateFmt('Required %s parameter missing: %s'
        , [LParam.SwaggerKind, LParam.Name], 400);
  end;
end;

function TMARSRoute.Invoke(const AActivation: IMARSActivation): TValue;
begin
  // parameters declared as required (QueryParam<T>(..., True) and the like)
  CheckRequiredParams(AActivation);
  Result := FInvoker(AActivation);
end;

{ TMARSMiddleware }

constructor TMARSMiddleware.Create;
begin
  inherited Create;
end;

class function TMARSMiddleware.MiddlewareName: string;
begin
  Result := ClassName;
end;

{ SkipMiddlewareAttribute }

constructor SkipMiddlewareAttribute.Create(const AName: string);
begin
  inherited Create;
  FName := AName;
end;

// [Context] fields and properties of a class-based middleware, as for a resource
procedure InjectMiddlewareContext(const AInstance: TObject; const AActivation: IMARSActivation);
var
  LType: TRttiType;
begin
  LType := TMARSRouteRtti.RttiType(AInstance.ClassInfo);
  LType.ForEachFieldWithAttribute<ContextAttribute>(
    function (AField: TRttiField; AAttribute: ContextAttribute): Boolean
    var
      LValue: TInjectionValue;
    begin
      Result := True;
      LValue := TMARSInjectionServiceRegistry.Instance.GetValue(AField, AActivation);
      if not LValue.IsReference then
        AActivation.AddToContext(LValue.Value);
      AField.SetValue(AInstance, LValue.Value);
    end
  );
  LType.ForEachPropertyWithAttribute<ContextAttribute>(
    function (AProperty: TRttiProperty; AAttribute: ContextAttribute): Boolean
    var
      LValue: TInjectionValue;
    begin
      Result := True;
      LValue := TMARSInjectionServiceRegistry.Instance.GetValue(AProperty, AActivation);
      if not LValue.IsReference then
        AActivation.AddToContext(LValue.Value);
      AProperty.SetValue(AInstance, LValue.Value);
    end
  );
end;

// ANext of a middleware runs the rest of the chain once: a second call raises
function NextOnce(const ANext: TProc; const AMiddlewareName: string): TProc;
var
  LCalled: Boolean;
begin
  LCalled := False;
  Result :=
    procedure
    begin
      if LCalled then
        raise EMARSException.CreateFmt('Middleware %s: next called more than once'
          , [StringFallback([AMiddlewareName], '(unnamed)')]);
      LCalled := True;
      ANext();
    end;
end;

function MiddlewareStep(const AEntry: TMARSMiddlewareEntry; const ANext: TProc;
  const AActivation: IMARSActivation): TProc;
var
  LNext: TProc;
begin
  LNext := NextOnce(ANext, AEntry.Name);
  Result :=
    procedure
    var
      LInstance: TMARSMiddleware;
    begin
      if Assigned(AEntry.Proc) then
        AEntry.Proc(TMARSRouteContext.Create(AActivation, AEntry.Name), LNext)
      else
      begin
        LInstance := AEntry.MiddlewareClass.Create;
        try
          InjectMiddlewareContext(LInstance, AActivation);
          LInstance.Execute(TMARSRouteContext.Create(AActivation, AEntry.Name), LNext);
        finally
          LInstance.Free;
        end;
      end;
    end;
end;

// the chain without the middlewares named in SkipMiddleware attributes of the endpoint
// (route and groups, or resource method and class)
function WithoutSkipped(const AChain: TArray<TMARSMiddlewareEntry>;
  const AActivation: IMARSActivation): TArray<TMARSMiddlewareEntry>;
var
  LSkipped: TArray<string>;
  LAddSkipped: TProc<SkipMiddlewareAttribute>;
  LEntry: TMARSMiddlewareEntry;
begin
  LSkipped := [];
  LAddSkipped :=
    procedure (AAttribute: SkipMiddlewareAttribute)
    begin
      LSkipped := LSkipped + [AAttribute.Name];
    end;
  TRttiHelper.ForEachAttribute<SkipMiddlewareAttribute>(AActivation.MethodAttributes, LAddSkipped);
  TRttiHelper.ForEachAttribute<SkipMiddlewareAttribute>(AActivation.ResourceAttributes, LAddSkipped);

  if Length(LSkipped) = 0 then
    Exit(AChain);

  Result := [];
  for LEntry in AChain do
    if (LEntry.Name = '') or (IndexText(LEntry.Name, LSkipped) = -1) then
      Result := Result + [LEntry];
end;

procedure RunMiddlewares(const AChain: TArray<TMARSMiddlewareEntry>;
  const AActivation: IMARSActivation; const AEndpoint: TProc);
var
  LChain: TArray<TMARSMiddlewareEntry>;
  LStep: TProc;
  LIndex: Integer;
begin
  LChain := WithoutSkipped(AChain, AActivation);
  if Length(LChain) = 0 then
  begin
    AEndpoint();
    Exit;
  end;

  LStep := AEndpoint;
  for LIndex := High(LChain) downto 0 do
    LStep := MiddlewareStep(LChain[LIndex], LStep, AActivation);
  LStep();
end;

procedure TMARSRoute.Execute(const AActivation: IMARSActivation; const AEndpoint: TProc);
var
  LChain: TArray<TMARSMiddlewareEntry>;
  LRouter: TMARSRouter;
begin
  LChain := FMiddlewares;
  LRouter := FRouter;
  while Assigned(LRouter) do
  begin
    LChain := LRouter.FMiddlewares + LChain;
    LRouter := LRouter.Parent;
  end;

  RunMiddlewares(LChain, AActivation, AEndpoint);
end;

function TMARSRoute.Use(const AMiddleware: TMARSRouteMiddleware): TMARSRoute;
begin
  AddMiddleware('', AMiddleware, nil);
  Result := Self;
end;

function TMARSRoute.Use(const AName: string; const AMiddleware: TMARSRouteMiddleware): TMARSRoute;
begin
  AddMiddleware(AName, AMiddleware, nil);
  Result := Self;
end;

function TMARSRoute.Use(const AMiddlewareClass: TMARSMiddlewareClass): TMARSRoute;
begin
  AddMiddleware('', nil, AMiddlewareClass);
  Result := Self;
end;

function TMARSRoute.Use<T>: TMARSRoute;
begin
  Result := Use(TMARSMiddlewareClass(TClass(T)));
end;

function TMARSRoute.SkipMiddleware(const AName: string): TMARSRoute;
begin
  Result := Attribute(SkipMiddlewareAttribute.Create(AName));
end;

function TMARSRoute.Attribute(const AAttribute: TCustomAttribute): TMARSRoute;
begin
  AddAttribute(AAttribute);
  Result := Self;
end;

function TMARSRoute.MetaHeader(const AName, ADescription: string; const ARequired: Boolean): TMARSRoute;
begin
  AddMetaHeader(AName, ADescription, ARequired);
  Result := Self;
end;

function TMARSRoute.GetGroupMetaHeaders: TArray<TMARSRouteMetaHeader>;
var
  LRouter: TMARSRouter;
begin
  Result := [];
  LRouter := FRouter;
  while Assigned(LRouter) do
  begin
    Result := Result + LRouter.MetaHeaders;
    LRouter := LRouter.Parent;
  end;
end;

function TMARSRoute.Consumes(const AMediaType: string): TMARSRoute;
begin
  Result := Attribute(ConsumesAttribute.Create(AMediaType));
end;

function TMARSRoute.CustomHeader(const AName, AValue: string): TMARSRoute;
begin
  Result := Attribute(CustomHeaderAttribute.Create(AName, AValue));
end;

function TMARSRoute.DenyAll: TMARSRoute;
begin
  Result := Attribute(DenyAllAttribute.Create);
end;

function TMARSRoute.Authenticated: TMARSRoute;
begin
  Result := Attribute(AuthenticatedAttribute.Create);
end;

function TMARSRoute.Name(const AName: string): TMARSRoute;
begin
  FName := AName;
  FNameSet := True;
  Result := Self;
end;

function TMARSRoute.NoLog: TMARSRoute;
begin
  Result := Attribute(NoLogAttribute.Create);
end;

function TMARSRoute.PermitAll: TMARSRoute;
begin
  Result := Attribute(PermitAllAttribute.Create);
end;

function TMARSRoute.Produces(const AMediaType: string): TMARSRoute;
begin
  Result := Attribute(ProducesAttribute.Create(AMediaType));
end;

function TMARSRoute.ResultIsReference: TMARSRoute;
begin
  Result := Attribute(IsReference.Create);
end;

function TMARSRoute.RolesAllowed(const ARoles: string): TMARSRoute;
begin
  Result := Attribute(RolesAllowedAttribute.Create(ARoles));
end;

{ TMARSRouter }

constructor TMARSRouter.Create(const ATable: TMARSRouteTable; const AParent: TMARSRouter; const APath: string);
begin
  inherited Create;
  FTable := ATable;
  FParent := AParent;
  FPath := APath;
  if Assigned(AParent) then
    FFullPath := CombineRoutePath(AParent.FullPath, APath)
  else
    FFullPath := CombineRoutePath('', APath);
  ParseRouteTemplate(FFullPath, 'group ' + FFullPath, FPrototypePath);
  FGroups := TObjectList<TMARSRouter>.Create(True);
  FRoutes := TObjectList<TMARSRoute>.Create(True);
end;

destructor TMARSRouter.Destroy;
begin
  FRoutes.Free;
  FGroups.Free;
  inherited;
end;

function TMARSRouter.Group(const APath: string; const ADefine: TMARSRouteDefineProc): TMARSRouter;
begin
  Result := TMARSRouter.Create(FTable, Self, APath);
  FGroups.Add(Result);
  if Assigned(ADefine) then
    ADefine(Result);
end;

function TMARSRouter.AddRoute(const AHttpMethod, APath: string; const AResultType, ABodyType: PTypeInfo;
  const AInvoker: TMARSRouteInvoker): TMARSRoute;
begin
  Result := TMARSRoute.Create(Self, AHttpMethod, APath, AResultType, ABodyType, AInvoker);
  try
    FTable.Add(Result);
  except
    Result.Free;
    raise;
  end;
  FRoutes.Add(Result);
end;

function TMARSRouter.Map<TResult>(const AHttpMethod, APath: string;
  const AHandler: TMARSRouteFunc<TResult>): TMARSRoute;
begin
  Result := AddRoute(AHttpMethod, APath, TypeInfo(TResult), nil,
    TMARSRouteInvokers<TResult>.FromFunc(AHandler));
end;

function TMARSRouter.Map<TBody, TResult>(const AHttpMethod, APath: string;
  const AHandler: TMARSRouteBodyFunc<TBody, TResult>): TMARSRoute;
begin
  Result := AddRoute(AHttpMethod, APath, TypeInfo(TResult), TypeInfo(TBody),
    TMARSRouteInvokers<TBody, TResult>.FromBodyFunc(AHandler));
end;

function TMARSRouter.MapBody<TBody>(const AHttpMethod, APath: string;
  const AHandler: TMARSRouteBodyProc<TBody>): TMARSRoute;
begin
  Result := AddRoute(AHttpMethod, APath, nil, TypeInfo(TBody),
    TMARSRouteInvokers<TBody>.FromBodyProc(AHandler));
end;

{ TMARSRouteInvokers<T> }

class function TMARSRouteInvokers<T>.FromFunc(const AHandler: TMARSRouteFunc<T>): TMARSRouteInvoker;
begin
  Result :=
    function (const AActivation: IMARSActivation): TValue
    begin
      Result := TValue.From<T>(AHandler(TMARSRouteContext.Create(AActivation)));
    end;
end;

class function TMARSRouteInvokers<T>.FromBodyProc(const AHandler: TMARSRouteBodyProc<T>): TMARSRouteInvoker;
begin
  Result :=
    function (const AActivation: IMARSActivation): TValue
    var
      LContext: TMARSRouteContext;
    begin
      LContext := TMARSRouteContext.Create(AActivation);
      AHandler(LContext, LContext.Body<T>);
      Result := TValue.Empty;
    end;
end;

{ TMARSRouteInvokers<TBody, TResult> }

class function TMARSRouteInvokers<TBody, TResult>.FromBodyFunc(
  const AHandler: TMARSRouteBodyFunc<TBody, TResult>): TMARSRouteInvoker;
begin
  Result :=
    function (const AActivation: IMARSActivation): TValue
    var
      LContext: TMARSRouteContext;
    begin
      LContext := TMARSRouteContext.Create(AActivation);
      Result := TValue.From<TResult>(AHandler(LContext, LContext.Body<TBody>));
    end;
end;

function TMARSRouter.PostBody<TBody>(const APath: string; const AHandler: TMARSRouteBodyProc<TBody>): TMARSRoute;
begin
  Result := MapBody<TBody>('POST', APath, AHandler);
end;

function TMARSRouter.PutBody<TBody>(const APath: string; const AHandler: TMARSRouteBodyProc<TBody>): TMARSRoute;
begin
  Result := MapBody<TBody>('PUT', APath, AHandler);
end;

function TMARSRouter.PatchBody<TBody>(const APath: string; const AHandler: TMARSRouteBodyProc<TBody>): TMARSRoute;
begin
  Result := MapBody<TBody>('PATCH', APath, AHandler);
end;

function TMARSRouter.Map(const AHttpMethod, APath: string; const AHandler: TMARSRouteProc): TMARSRoute;
begin
  Result := AddRoute(AHttpMethod, APath, nil, nil,
    function (const AActivation: IMARSActivation): TValue
    begin
      AHandler(TMARSRouteContext.Create(AActivation));
      Result := TValue.Empty;
    end
  );
end;

function TMARSRouter.Get<TResult>(const APath: string; const AHandler: TMARSRouteFunc<TResult>): TMARSRoute;
begin
  Result := Map<TResult>('GET', APath, AHandler);
end;

function TMARSRouter.Get(const APath: string; const AHandler: TMARSRouteProc): TMARSRoute;
begin
  Result := Map('GET', APath, AHandler);
end;

function TMARSRouter.Post<TResult>(const APath: string; const AHandler: TMARSRouteFunc<TResult>): TMARSRoute;
begin
  Result := Map<TResult>('POST', APath, AHandler);
end;

function TMARSRouter.Post<TBody, TResult>(const APath: string;
  const AHandler: TMARSRouteBodyFunc<TBody, TResult>): TMARSRoute;
begin
  Result := Map<TBody, TResult>('POST', APath, AHandler);
end;

function TMARSRouter.Post(const APath: string; const AHandler: TMARSRouteProc): TMARSRoute;
begin
  Result := Map('POST', APath, AHandler);
end;

function TMARSRouter.Put<TResult>(const APath: string; const AHandler: TMARSRouteFunc<TResult>): TMARSRoute;
begin
  Result := Map<TResult>('PUT', APath, AHandler);
end;

function TMARSRouter.Put<TBody, TResult>(const APath: string;
  const AHandler: TMARSRouteBodyFunc<TBody, TResult>): TMARSRoute;
begin
  Result := Map<TBody, TResult>('PUT', APath, AHandler);
end;

function TMARSRouter.Put(const APath: string; const AHandler: TMARSRouteProc): TMARSRoute;
begin
  Result := Map('PUT', APath, AHandler);
end;

function TMARSRouter.Patch<TResult>(const APath: string; const AHandler: TMARSRouteFunc<TResult>): TMARSRoute;
begin
  Result := Map<TResult>('PATCH', APath, AHandler);
end;

function TMARSRouter.Patch<TBody, TResult>(const APath: string;
  const AHandler: TMARSRouteBodyFunc<TBody, TResult>): TMARSRoute;
begin
  Result := Map<TBody, TResult>('PATCH', APath, AHandler);
end;

function TMARSRouter.Patch(const APath: string; const AHandler: TMARSRouteProc): TMARSRoute;
begin
  Result := Map('PATCH', APath, AHandler);
end;

function TMARSRouter.Delete<TResult>(const APath: string; const AHandler: TMARSRouteFunc<TResult>): TMARSRoute;
begin
  Result := Map<TResult>('DELETE', APath, AHandler);
end;

function TMARSRouter.Delete(const APath: string; const AHandler: TMARSRouteProc): TMARSRoute;
begin
  Result := Map('DELETE', APath, AHandler);
end;

function TMARSRouter.Attribute(const AAttribute: TCustomAttribute): TMARSRouter;
begin
  AddAttribute(AAttribute);
  Result := Self;
end;

function TMARSRouter.MetaHeader(const AName, ADescription: string; const ARequired: Boolean): TMARSRouter;
begin
  AddMetaHeader(AName, ADescription, ARequired);
  Result := Self;
end;

function TMARSRouter.Consumes(const AMediaType: string): TMARSRouter;
begin
  Result := Attribute(ConsumesAttribute.Create(AMediaType));
end;

function TMARSRouter.CustomHeader(const AName, AValue: string): TMARSRouter;
begin
  Result := Attribute(CustomHeaderAttribute.Create(AName, AValue));
end;

function TMARSRouter.DenyAll: TMARSRouter;
begin
  Result := Attribute(DenyAllAttribute.Create);
end;

function TMARSRouter.Authenticated: TMARSRouter;
begin
  Result := Attribute(AuthenticatedAttribute.Create);
end;

function TMARSRouter.NoLog: TMARSRouter;
begin
  Result := Attribute(NoLogAttribute.Create);
end;

function TMARSRouter.PermitAll: TMARSRouter;
begin
  Result := Attribute(PermitAllAttribute.Create);
end;

function TMARSRouter.Produces(const AMediaType: string): TMARSRouter;
begin
  Result := Attribute(ProducesAttribute.Create(AMediaType));
end;

function TMARSRouter.Summary(const AText: string): TMARSRouter;
begin
  FSummary := AText;
  Result := Self;
end;

function TMARSRouter.Description(const AText: string): TMARSRouter;
begin
  FDescription := AText;
  Result := Self;
end;

function TMARSRouter.Hidden: TMARSRouter;
begin
  FHidden := True;
  Result := Self;
end;

function TMARSRouter.Use(const AMiddleware: TMARSRouteMiddleware): TMARSRouter;
begin
  AddMiddleware('', AMiddleware, nil);
  Result := Self;
end;

function TMARSRouter.Use(const AName: string; const AMiddleware: TMARSRouteMiddleware): TMARSRouter;
begin
  AddMiddleware(AName, AMiddleware, nil);
  Result := Self;
end;

function TMARSRouter.Use(const AMiddlewareClass: TMARSMiddlewareClass): TMARSRouter;
begin
  AddMiddleware('', nil, AMiddlewareClass);
  Result := Self;
end;

function TMARSRouter.Use<T>: TMARSRouter;
begin
  Result := Use(TMARSMiddlewareClass(TClass(T)));
end;

function TMARSRouter.SkipMiddleware(const AName: string): TMARSRouter;
begin
  Result := Attribute(SkipMiddlewareAttribute.Create(AName));
end;

function TMARSRouter.RolesAllowed(const ARoles: string): TMARSRouter;
begin
  Result := Attribute(RolesAllowedAttribute.Create(ARoles));
end;

{ TMARSRouteTable }

constructor TMARSRouteTable.Create(const AApplication: IMARSApplication);
begin
  inherited Create;
  FApplication := Pointer(AApplication);
  FRoutes := TList<TMARSRoute>.Create;
  FRoot := TMARSRouter.Create(Self, nil, '');
end;

destructor TMARSRouteTable.Destroy;
begin
  FRoutes.Free;
  FRoot.Free;
  inherited;
end;

function TMARSRouteTable.GetApplication: IMARSApplication;
begin
  Result := IMARSApplication(FApplication);
end;

class function TMARSRouteTable.ForApplication(const AApplication: IMARSApplication): TMARSRouteTable;
begin
  if not Assigned(AApplication.RouteTable) then
    AApplication.RouteTable := TMARSRouteTable.Create(AApplication);
  Result := AApplication.RouteTable as TMARSRouteTable;
end;

function TMARSRouteTable.MiddlewaresOnResources: Boolean;
begin
  Result := DefaultMiddlewaresOnResources;
  if Assigned(FApplication) then
    Result := Application.Parameters.ByName(MIDDLEWARES_RESOURCES_PARAM, Result).AsBoolean;
end;

procedure TMARSRouteTable.ExecuteResource(const AActivation: IMARSActivation; const AEndpoint: TProc);
begin
  if (Length(FRoot.FMiddlewares) > 0) and MiddlewaresOnResources then
    RunMiddlewares(FRoot.FMiddlewares, AActivation, AEndpoint)
  else
    AEndpoint();
end;

class procedure TMARSRouteTable.EnumerateRoutes(const AApplication: IMARSApplication;
  const ADoSomething: TProc<string, string, string>);
var
  LRoute: TMARSRoute;
  LRouter: TMARSRouter;
  LGroup: string;
begin
  if not Assigned(ADoSomething) or not Assigned(AApplication)
    or not (AApplication.RouteTable is TMARSRouteTable)
  then
    Exit;

  for LRoute in TMARSRouteTable(AApplication.RouteTable).Routes do
  begin
    // the module the route belongs to (nested groups included)
    LGroup := '';
    LRouter := LRoute.Router;
    while Assigned(LRouter) and (LGroup = '') do
    begin
      LGroup := LRouter.GroupName;
      LRouter := LRouter.Parent;
    end;
    if LGroup = '' then
      LGroup := 'Routes';

    ADoSomething(LGroup, LRoute.PrototypePath, LRoute.HttpMethod);
  end;
end;

procedure TMARSRouteTable.Add(const ARoute: TMARSRoute);
var
  LRoute: TMARSRoute;
  LKey: string;
  LConflict: string;
begin
  // two routes for the same method and shape
  LKey := ARoute.ShapeKey(True);
  for LRoute in FRoutes do
    if SameText(LRoute.ShapeKey(True), LKey) then
      raise ERouteDefinitionException.CreateFmt('Route %s %s conflicts with route %s %s'
        , [ARoute.HttpMethod, ARoute.Template, LRoute.HttpMethod, LRoute.Template]);

  // a route and a resource method for the same method and path
  LConflict := '';
  if Assigned(FApplication) then
  begin
    LKey := ARoute.ShapeKey(False);
    Application.EnumerateEndpoints(
      procedure (AName: string; AInfo: TMARSConstructorInfo; APath, AHttpMethod: string)
      var
        LShape: string;
        LToken: string;
      begin
        if LConflict <> '' then
          Exit;
        LShape := AHttpMethod.ToUpper + ' ';
        for LToken in SplitPath(APath) do
        begin
          if LToken = TMARSURL.PATH_PARAM_WILDCARD then
            LShape := LShape + TMARSURL.URL_PATH_SEPARATOR + TMARSURL.PATH_PARAM_WILDCARD
          else if LToken.StartsWith('{') and LToken.EndsWith('}') then
            LShape := LShape + TMARSURL.URL_PATH_SEPARATOR + '{}'
          else
            LShape := LShape + TMARSURL.URL_PATH_SEPARATOR + LToken.ToLower;
        end;
        if SameText(LShape, LKey) then
          LConflict := AHttpMethod + ' ' + APath + ' (' + AName + ')';
      end
    );
  end;
  if LConflict <> '' then
    raise ERouteDefinitionException.CreateFmt('Route %s %s conflicts with resource method %s'
      , [ARoute.HttpMethod, ARoute.Template, LConflict]);

  FRoutes.Add(ARoute);
end;

function TMARSRouteTable.Match(const ATokens: TArray<string>; const AHttpMethod: string;
  out ARoute: TMARSRoute; out AAllowedMethods: string): Boolean;
var
  LRoute: TMARSRoute;
  LAllowed: TStringList;
begin
  ARoute := nil;
  AAllowedMethods := '';
  LAllowed := nil;
  try
    for LRoute in FRoutes do
    begin
      if not LRoute.MatchesPath(ATokens) then
        Continue;

      if SameText(LRoute.HttpMethod, AHttpMethod) then
      begin
        if (not Assigned(ARoute)) or (LRoute.CompareSpecificity(ARoute) > 0) then
          ARoute := LRoute;
      end
      else
      begin
        if not Assigned(LAllowed) then
        begin
          LAllowed := TStringList.Create;
          LAllowed.Sorted := True;
          LAllowed.Duplicates := dupIgnore;
        end;
        LAllowed.Add(LRoute.HttpMethod);
      end;
    end;

    Result := Assigned(ARoute);
    if (not Result) and Assigned(LAllowed) then
      AAllowedMethods := string.Join(', ', LAllowed.ToStringArray);
  finally
    LAllowed.Free;
  end;
end;

{ TMARSRouteRtti }

class constructor TMARSRouteRtti.ClassCreate;
begin
  FContext := TRttiContext.Create;
  FFields := TDictionary<PTypeInfo, TRttiField>.Create;
  FLock := TCriticalSection.Create;
end;

class destructor TMARSRouteRtti.ClassDestroy;
begin
  FLock.Free;
  FFields.Free;
  FContext.Free;
end;

class function TMARSRouteRtti.RttiType(const ATypeInfo: PTypeInfo): TRttiType;
begin
  FLock.Enter;
  try
    Result := FContext.GetType(ATypeInfo);
  finally
    FLock.Leave;
  end;
end;

class function TMARSRouteRtti.ValueField(const AHolderType: PTypeInfo): TRttiField;
begin
  FLock.Enter;
  try
    if not FFields.TryGetValue(AHolderType, Result) then
    begin
      Result := FContext.GetType(AHolderType).GetField('Value');
      FFields.Add(AHolderType, Result);
    end;
  finally
    FLock.Leave;
  end;
end;

{ TMARSRouteModules }

class constructor TMARSRouteModules.ClassCreate;
begin
  FModules := TDictionary<string, TMARSRouteModule>.Create;
end;

class destructor TMARSRouteModules.ClassDestroy;
begin
  FModules.Free;
end;

class procedure TMARSRouteModules.Register(const AName, APath: string; const ADefine: TMARSRouteDefineProc);
var
  LModule: TMARSRouteModule;
begin
  LModule.Name := AName;
  LModule.Path := APath;
  LModule.Define := ADefine;
  FModules.AddOrSetValue(AName.ToLower, LModule);
end;

class function TMARSRouteModules.AddTo(const AApplication: IMARSApplication; const AModules: string): Boolean;
var
  LTable: TMARSRouteTable;
  LModule: TMARSRouteModule;
  LKeys: TArray<string>;
  LKey: string;
  LModulesToLower: string;
  LGroup: TMARSRouter;
begin
  Result := False;
  LTable := TMARSRouteTable.ForApplication(AApplication);
  LModulesToLower := AModules.ToLower;

  LKeys := FModules.Keys.ToArray;
  {$IFDEF FPC}TArrayHelper<string>.Sort{$ELSE}TArray.Sort<string>{$ENDIF}(LKeys);
  for LKey in LKeys do
  begin
    if (IsMask(AModules) and MatchesMask(LKey, LModulesToLower)) or (LKey = LModulesToLower) then
    begin
      LModule := FModules[LKey];
      LGroup := LTable.Root.Group(LModule.Path, nil);
      LGroup.FName := LModule.Name;
      if Assigned(LModule.Define) then
        LModule.Define(LGroup);
      Result := True;
    end;
  end;
end;

end.
