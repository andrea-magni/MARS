(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.http.Server.Indy.Base;

// What the Indy HTTP servers of MARS share: TMARShttpServerIndy (MARS.http.Server.Indy, WebBroker)
// and TMARShttpServerIndyNative (MARS.http.Server.Indy.Native, Delphi and Free Pascal).

{$I MARS.inc}

interface

uses {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}
  System.Classes, System.SysUtils, System.TimeSpan
, IdContext, IdCustomHTTPServer, IdGlobal, IdHeaderList, IdServerIOHandler, IdSSL, IdSSLOpenSSL
, MARS.Core.Engine.Interfaces
;

type
  // Called before MARS handles a request: False and the request is answered (AResponseInfo) without MARS
  TBeforeCommandGetFunc = reference to function (AContext: TIdContext;
    ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo): Boolean;

  // The engine, the SSL IOHandler (Indy.SSL.* parameters), MaxRequestSize, Indy.KeepAlive, the thread
  // pool, BeforeCommandGet, UpTime and the JWT Bearer scheme. A descendant handles the request
  // (HandleCommand) and calls its own SSL IOHandler factory (CreateSSLIOHandlerFromFactory).
  TMARSCustomHttpServerIndy = class(TIdCustomHTTPServer)
  private
    FEngine: IMARSEngine;
    FStartedAt: TDateTime;
    FStoppedAt: TDateTime;
    FBeforeCommandGet: TBeforeCommandGetFunc;
    FQuerySSLPortFunc: TFunc<UInt16, Boolean>;
    FIOHandlerByMARS: Boolean;       // created by MARS (default, SSLIOHandler or a factory)
    FIOHandlerFromFactory: Boolean;  // configured by the factory, not by SetupSSLIOHandler
    FKeepIOHandler: Boolean;         // assigned by the user: not freed when the server stops
    FMaxRequestSize: Int64;          // MaxRequestSize parameter, read when the server starts
    function IsRequestTooLarge(const AHeaders: TIdHeaderList): Boolean;
    function GetUpTime: TTimeSpan;
    function GetSSLIOHandler: TIdServerIOHandlerSSLOpenSSL;
  protected
    // The request, once BeforeCommandGet let it through
    procedure HandleCommand(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
      AResponseInfo: TIdHTTPResponseInfo); virtual; abstract;
    // The IOHandler of the factory of the server (SSLIOHandlerFactory, else DefaultSSLIOHandlerFactory);
    // nil when there is none. Each server has its own factory type (it gets the server)
    function CreateSSLIOHandlerFromFactory: TIdServerIOHandlerSSLBase; virtual; abstract;
    // raises when a factory returned nil
    function CheckFactoryResult(const AIOHandler: TIdServerIOHandlerSSLBase): TIdServerIOHandlerSSLBase;
    // The IOHandler for PortSSL: the factory, else Indy's TIdServerIOHandlerSSLOpenSSL (configured
    // with the Indy.SSL.* parameters)
    function CreateSSLIOHandler: TIdServerIOHandlerSSLBase; virtual;
    procedure SetupSSLIOHandler; virtual;
    procedure SetupThreadPooling(const APoolSize: Integer = 25);
    function DoQuerySSLPort(APort: TIdPort): Boolean; override;
    procedure Startup; override;
    procedure Shutdown; override;
    procedure DoException(AContext: TIdContext; AException: Exception); override;
    // MaxRequestSize: a request declaring a larger body gets 413 before the body is read; a body
    // without Content-Length (chunked) is read into a stream that refuses to grow past the limit
    // (the connection is closed)
    function DoHeadersAvailable(ASender: TIdContext; const AUri: string;
      AHeaders: TIdHeaderList): Boolean; override;
    procedure DoHeadersBlocked(ASender: TIdContext; AHeaders: TIdHeaderList;
      var VResponseNo: Integer; var VResponseText, VContentText: string); override;
    procedure CreatePostStream(ASender: TIdContext; AHeaders: TIdHeaderList;
      var VPostStream: TStream); override;
    procedure DoCommandGet(AContext: TIdContext;
      ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo); override;
    procedure DoCommandOther(AContext: TIdContext;
      ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo); override;
    // Indy answers 401 to a scheme it does not know: the JWT Bearer one goes through (MARS checks it)
    function DoParseAuthentication(ASender: TIdContext; const AAuthType, AAuthData: String;
      var VUsername, VPassword: String): Boolean; override;
  public
    constructor Create(AEngine: IMARSEngine); reintroduce; virtual;
    destructor Destroy; override;

    property Engine: IMARSEngine read FEngine;
    property StartedAt: TDateTime read FStartedAt;
    property StoppedAt: TDateTime read FStoppedAt;
    property UpTime: TTimeSpan read GetUpTime;
    property BeforeCommandGet: TBeforeCommandGetFunc read FBeforeCommandGet write FBeforeCommandGet;
    // Indy's OpenSSL IOHandler (created on first use); raises when another SSL IOHandler is in use
    property SSLIOHandler: TIdServerIOHandlerSSLOpenSSL read GetSSLIOHandler;
    property QuerySSLPortFunc: TFunc<UInt16, Boolean> read FQuerySSLPortFunc write FQuerySSLPortFunc;
  end;

implementation

uses
  System.TypInfo, System.DateUtils
, IdSchedulerOfThreadPool, IdSSLOpenSSLHeaders
, MARS.Core.Exceptions, MARS.Utils.Parameters
;

type
  // 2026-12-25: Ertan
  // Indy keeps the OpenSSL context protected. Configure it once per server start.
  TMARSIndySSLContextAccess = class(TIdSSLContext);

  TMARSIndyOpenSSLHandler = class(TIdServerIOHandlerSSLOpenSSL)
  public
    procedure Init(); override;
  end;

  // the body of a request: refuses to grow past the limit. Indy sets the size of the stream before
  // reading each block into it, so SetSize is the only way in
  TMARSLimitedMemoryStream = class(TMemoryStream)
  private
    FMaxSize: Int64;
  public
    constructor Create(const AMaxSize: Int64);
    procedure SetSize(const NewSize: Int64); override;
  end;

//------------------------------------------------------------------------------
procedure TMARSIndyOpenSSLHandler.Init();
begin
  inherited Init();
  // OpenSSL 1.0.2 needs a shared curve for ECDHE before the first handshake.
  if SSL_CTX_set_ecdh_auto(TMARSIndySSLContextAccess(SSLContext).fContext, 1) <> 1 then
    raise EMARSException.Create('Indy could not enable automatic ECDH curve selection in OpenSSL');
end;

constructor TMARSLimitedMemoryStream.Create(const AMaxSize: Int64);
begin
  inherited Create;
  FMaxSize := AMaxSize;
end;

procedure TMARSLimitedMemoryStream.SetSize(const NewSize: Int64);
begin
  if NewSize > FMaxSize then
    raise EMARSException.CreateFmt('Request larger than %d bytes (%s)', [FMaxSize, MARS_MAX_REQUEST_SIZE_PARAM]);
  inherited;
end;

{ TMARSCustomHttpServerIndy }

constructor TMARSCustomHttpServerIndy.Create(AEngine: IMARSEngine);
begin
  inherited Create(nil);
  FEngine := AEngine;
end;

destructor TMARSCustomHttpServerIndy.Destroy;
begin
  Active := False;
  FEngine := nil;
  inherited;
end;

function TMARSCustomHttpServerIndy.DoParseAuthentication(ASender: TIdContext;
  const AAuthType, AAuthData: String; var VUsername, VPassword: String): Boolean;
begin
  Result := SameText(AAuthType, 'Bearer')
    or inherited DoParseAuthentication(ASender, AAuthType, AAuthData, VUsername, VPassword);
end;

procedure TMARSCustomHttpServerIndy.DoCommandGet(AContext: TIdContext;
  ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
begin
  inherited;
  if Assigned(FBeforeCommandGet) then
    if not FBeforeCommandGet(AContext, ARequestInfo, AResponseInfo) then
      Exit;
  HandleCommand(AContext, ARequestInfo, AResponseInfo);
end;

procedure TMARSCustomHttpServerIndy.DoCommandOther(AContext: TIdContext;
  ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
begin
  inherited;
  DoCommandGet(AContext, ARequestInfo, AResponseInfo);
end;

function TMARSCustomHttpServerIndy.IsRequestTooLarge(const AHeaders: TIdHeaderList): Boolean;
begin
  Result := (FMaxRequestSize > 0)
    and (StrToInt64Def(Trim(AHeaders.Values['Content-Length']), 0) > FMaxRequestSize);
end;

function TMARSCustomHttpServerIndy.DoHeadersAvailable(ASender: TIdContext; const AUri: string;
  AHeaders: TIdHeaderList): Boolean;
begin
  Result := inherited DoHeadersAvailable(ASender, AUri, AHeaders) and not IsRequestTooLarge(AHeaders);
end;

procedure TMARSCustomHttpServerIndy.DoHeadersBlocked(ASender: TIdContext; AHeaders: TIdHeaderList;
  var VResponseNo: Integer; var VResponseText, VContentText: string);
begin
  inherited;
  if IsRequestTooLarge(AHeaders) then
  begin
    VResponseNo := 413;
    VResponseText := 'Payload Too Large';
    VContentText := Format('Request larger than %d bytes', [FMaxRequestSize]);
  end;
end;

procedure TMARSCustomHttpServerIndy.CreatePostStream(ASender: TIdContext; AHeaders: TIdHeaderList;
  var VPostStream: TStream);
begin
  inherited;
  if (VPostStream = nil) and (FMaxRequestSize > 0) then
    VPostStream := TMARSLimitedMemoryStream.Create(FMaxRequestSize);
end;

procedure TMARSCustomHttpServerIndy.DoException(AContext: TIdContext; AException: Exception);
begin
  inherited;
  if Assigned(FEngine) and Assigned(FEngine.OnException) then
    FEngine.OnException(AException);
end;

function TMARSCustomHttpServerIndy.GetUpTime: TTimeSpan;
begin
  if Active then
    Result := TTimeSpan.FromSeconds(SecondsBetween(FStartedAt, Now))
  else if FStoppedAt > 0 then
    Result := TTimeSpan.FromSeconds(SecondsBetween(FStartedAt, FStoppedAt))
  else
    Result := TTimeSpan.Zero;
end;

function TMARSCustomHttpServerIndy.DoQuerySSLPort(APort: TIdPort): Boolean;
begin
  if Assigned(QuerySSLPortFunc) then
    Result := QuerySSLPortFunc(APort)
  else
    Result := Assigned(FEngine) and (APort = FEngine.PortSSL);
end;

function TMARSCustomHttpServerIndy.GetSSLIOHandler: TIdServerIOHandlerSSLOpenSSL;
begin
  if not Assigned(IOHandler) then
  begin
    IOHandler := TMARSIndyOpenSSLHandler.Create(Self);
    FIOHandlerByMARS := True;
    FIOHandlerFromFactory := False;
  end;
  if not (IOHandler is TIdServerIOHandlerSSLOpenSSL) then
    raise EMARSException.CreateFmt('SSLIOHandler: the IOHandler of the server is a %s, not Indy''s '
      + 'TIdServerIOHandlerSSLOpenSSL; use the IOHandler property', [IOHandler.ClassName]);
  Result := TIdServerIOHandlerSSLOpenSSL(IOHandler);
end;

function TMARSCustomHttpServerIndy.CheckFactoryResult(
  const AIOHandler: TIdServerIOHandlerSSLBase): TIdServerIOHandlerSSLBase;
begin
  if not Assigned(AIOHandler) then
    raise EMARSException.Create('The SSL IOHandler factory of the Indy server returned nil');
  Result := AIOHandler;
end;

function TMARSCustomHttpServerIndy.CreateSSLIOHandler: TIdServerIOHandlerSSLBase;
begin
  Result := CreateSSLIOHandlerFromFactory;
  FIOHandlerFromFactory := Assigned(Result);
  if not FIOHandlerFromFactory then
    Result := TMARSIndyOpenSSLHandler.Create(Self);
end;

procedure TMARSCustomHttpServerIndy.SetupSSLIOHandler;
var
  LParams: TMARSParameters;
begin
  LParams := FEngine.Parameters;
  SSLIOHandler.SSLOptions.RootCertFile := LParams.ByNameText('Indy.SSL.RootCertFile', 'localhost.pem').AsString;
  SSLIOHandler.SSLOptions.CertFile := LParams.ByNameText('Indy.SSL.CertFile', 'localhost.crt').AsString;
  SSLIOHandler.SSLOptions.KeyFile := LParams.ByNameText('Indy.SSL.KeyFile', 'localhost.key').AsString;
  SSLIOHandler.SSLOptions.Method := TIdSSLVersion(GetEnumValue(TypeInfo(TIdSSLVersion)
    , LParams.ByNameText('Indy.SSL.Version', 'sslvTLSv1_2').AsString));
  SSLIOHandler.SSLOptions.Mode := TIdSSLMode(GetEnumValue(TypeInfo(TIdSSLMode)
    , LParams.ByNameText('Indy.SSL.Mode', 'sslmServer').AsString));
end;

procedure TMARSCustomHttpServerIndy.SetupThreadPooling(const APoolSize: Integer);
var
  LScheduler: TIdSchedulerOfThreadPool;
begin
  if Assigned(Scheduler) then
  begin
    Scheduler.Free;
    Scheduler := nil;
  end;
  LScheduler := TIdSchedulerOfThreadPool.Create(Self);
  LScheduler.PoolSize := APoolSize;
  Scheduler := LScheduler;
  MaxConnections := LScheduler.PoolSize;
end;

procedure TMARSCustomHttpServerIndy.Shutdown;
begin
  inherited;
  Bindings.Clear;
  // the IOHandler created by MARS or by Indy; one assigned by the user stays (and is the user's)
  if Assigned(IOHandler) and not FKeepIOHandler then
  begin
    IOHandler.Free;
    IOHandler := nil;
  end;
  FIOHandlerByMARS := False;
  FIOHandlerFromFactory := False;
  FStoppedAt := Now;
end;

procedure TMARSCustomHttpServerIndy.Startup;
begin
  // an IOHandler assigned before starting, not by MARS, is the user's
  FKeepIOHandler := Assigned(IOHandler) and not FIOHandlerByMARS;

  // the bindings set before starting stay (i.e. one address only); Shutdown clears them all
  if FEngine.Port <> 0 then
    Bindings.Add.Port := FEngine.Port;

  if FEngine.PortSSL <> 0 then
  begin
    if not Assigned(IOHandler) then
    begin
      IOHandler := CreateSSLIOHandler;
      FIOHandlerByMARS := True;
    end;
    // Indy's OpenSSL IOHandler created by MARS: the Indy.SSL.* parameters (a factory or the user
    // configure their own IOHandler)
    if FIOHandlerByMARS and not FIOHandlerFromFactory and (IOHandler is TIdServerIOHandlerSSLOpenSSL) then
      SetupSSLIOHandler;
    Bindings.Add.Port := FEngine.PortSSL;
  end;

  AutoStartSession := False;
  SessionState := False;
  // Indy.KeepAlive parameter (default: the KeepAlive property, False): HTTP keep-alive. Each open
  // connection holds a thread of the pool (ThreadPoolSize is also the maximum of connections)
  KeepAlive := FEngine.Parameters.ByName('Indy.KeepAlive', KeepAlive).AsBoolean;
  SetupThreadPooling(FEngine.ThreadPoolSize);
  FMaxRequestSize := StrToInt64Def(FEngine.Parameters.ByName(MARS_MAX_REQUEST_SIZE_PARAM
    , MARS_MAX_REQUEST_SIZE_DEFAULT).ToString, MARS_MAX_REQUEST_SIZE_DEFAULT);
  FStartedAt := Now;
  FStoppedAt := 0;

  inherited;
end;

end.
