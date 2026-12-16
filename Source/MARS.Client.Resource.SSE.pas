(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)

unit MARS.Client.Resource.SSE;

{$I MARS.inc}

// THTTPEventSource (System.Net.HttpSse) came with RAD Studio 13.1: with 13.0 the unit is empty
// and TMARSClientResourceSSE is not registered (#288)

interface

{$IF Defined(MARS_HTTP_SSE) or Defined(FPC)}
uses
  System.SysUtils, System.Classes, System.Generics.Collections, System.JSON, System.Diagnostics
{$IFDEF FPC}
, FpWeb.Http.Client, MARS.Client.Client.FPHttp
, MARS.Client.HttpSse.FPHttp // after FpWeb.Http.Client: it has a THTTPEventSource of its own
{$ELSE}
, System.Net.HttpSse, System.Net.HttpClient, MARS.Client.Client.Http
{$ENDIF}
, MARS.Core.JSON, MARS.Core.Utils, MARS.Client.Utils
, MARS.Client.Resource, MARS.Client.CustomResource, MARS.Core.MediaType
, MARS.Client.Client, MARS.Client.Log
;

type
{$IFDEF FPC}
  // the event source of MARS.Client.HttpSse.FPHttp works on TFPHTTPClient, so on TMARSFPHttpClient
  TMARSHttpClient = TMARSFPHttpClient;
  THttpClient = TFPHTTPClient;
{$ENDIF}

  [ComponentPlatformsAttribute(pidAllPlatforms)]
  TMARSClientResourceSSE = class(TMARSClientResource)
    type
      TMARSHTTPNotifyEvent = procedure (Sender: TMARSClientResourceSSE) of object;
      TMARSHTTPCommentEvent = procedure(ASender: TMARSClientResourceSSE; const AComment: string) of object;
      TMARSHTTPErrorEvent = procedure(ASender: TMARSClientResourceSSE; const AException: Exception;
        var AReconnect: Boolean) of object;

      TMARSHTTPNotifyCallback = reference to procedure(ASender: TMARSClientResourceSSE);
      TMARSHTTPCommentCallback = reference to procedure(ASender: TMARSClientResourceSSE; const AComment: string);
      TMARSHTTPErrorCallback = reference to procedure(ASender: TMARSClientResourceSSE; const AException: Exception;
        var AReconnect: Boolean);

  private
    FSource: THTTPEventSource;

    FOnClose: TMARSHTTPNotifyEvent;
    FOnMessage: TMARSHTTPNotifyEvent;
    FOnOpen: TMARSHTTPNotifyEvent;
    FOnReconnect: TMARSHTTPNotifyEvent;
    FOnComment: TMARSHTTPCommentEvent;
    FOnError: TMARSHTTPErrorEvent;

    FCloseCallback: TMARSHTTPNotifyCallback;
    FOpenCallback: TMARSHTTPNotifyCallback;
    FMessageCallback: TMARSHTTPNotifyCallback;
    FReconnectCallback: TMARSHTTPNotifyCallback;
    FCommentCallback: TMARSHTTPCommentCallback;
    FErrorCallback: TMARSHTTPErrorCallback;

    FCloseCallbackWrapper: THTTPNotifyCallback;
    FOpenCallbackWrapper: THTTPNotifyCallback;
    FMessageCallbackWrapper: THTTPNotifyCallback;
    FReconnectCallbackWrapper: THTTPNotifyCallback;
    FCommentCallbackWrapper: THTTPCommentCallback;
    FErrorCallbackWrapper: THTTPErrorCallback;

    // log (see TMARSCustomClient.OnLog): open, error, reconnect and close of the stream
    FLogStartedAt: TDateTime;
    FLogStopwatch: TStopwatch;
    FClosingFromCaller: Boolean;
    procedure LogStart;
    procedure LogEvent(const AEvent: string; const AException: Exception = nil);
    procedure CloseSource;

    procedure SourceOnClose(Sender: THTTPEventSource);
    procedure SourceOnMessage(Sender: THTTPEventSource);
    procedure SourceOnOpen(Sender: THTTPEventSource);
    procedure SourceOnReconnect(Sender: THTTPEventSource);
    procedure SourceOnComment(ASender: THTTPEventSource; const AComment: string);
    procedure SourceOnError(ASender: THTTPEventSource; const AException: Exception;
        var AReconnect: Boolean);

    function GetActive: Boolean;  inline;
    function GetStatus: THTTPEventSourceStatus; inline;
    function GetLastEventID: string; inline;
    function GetLastEventURLParam: string; inline;
    function GetRetryTimeout: Cardinal; inline;
    procedure SetLastEventID(const Value: string); inline;
    procedure SetLastEventURLParam(const Value: string); inline;
    procedure SetRetryTimeout(const Value: Cardinal); inline;
    function GetStatusAsString: string;
    procedure SetCloseCallback(const Value: TMARSHTTPNotifyCallback);
    procedure SetCommentCallback(const Value: TMARSHTTPCommentCallback);
    procedure SetErrorCallback(const Value: TMARSHTTPErrorCallback);
    procedure SetMessageCallback(const Value: TMARSHTTPNotifyCallback);
    procedure SetOpenCallback(const Value: TMARSHTTPNotifyCallback);
    procedure SetReconnectCallback(const Value: TMARSHTTPNotifyCallback);
  protected
    function GetMARSHttpClient: TMARSHttpClient; virtual;
    // raises when Client is not a TMARSHttpClient: the event source of the RTL needs its THTTPClient
    procedure CheckClient; virtual;
    function GetHttpClient: THttpClient; virtual;

    procedure SetActive(const Value: Boolean); virtual;
    procedure SetupSource; virtual;

    property MARSHttpClient: TMARSHttpClient read GetMARSHttpClient;
    property HttpClient: THttpClient read GetHttpClient;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure Open; virtual;
    procedure Close; virtual;
    function GetEvent: THTTPEvent; virtual;
  published
    property Status: THTTPEventSourceStatus read GetStatus;
    property StatusAsString: string read GetStatusAsString;
    property Active: Boolean read GetActive write SetActive;
    property LastEventID: string read GetLastEventID write SetLastEventID;
    property RetryTimeout: Cardinal read GetRetryTimeout write SetRetryTimeout default {$IFDEF FPC}CDefRetryTimeout{$ELSE}THTTPEventSource.CDefRetryTimeout{$ENDIF};
    property LastEventURLParam: string read GetLastEventURLParam write SetLastEventURLParam;

    property OnOpen: TMARSHTTPNotifyEvent read FOnOpen write FOnOpen;
    property OnReconnect: TMARSHTTPNotifyEvent read FOnReconnect write FOnReconnect;
    property OnClose: TMARSHTTPNotifyEvent read FOnClose write FOnClose;
    property OnMessage: TMARSHTTPNotifyEvent read FOnMessage write FOnMessage;
    property OnComment: TMARSHTTPCommentEvent read FOnComment write FOnComment;
    property OnError: TMARSHTTPErrorEvent read FOnError write FOnError;

    property OpenCallback: TMARSHTTPNotifyCallback read FOpenCallback write SetOpenCallback;
    property ReconnectCallback: TMARSHTTPNotifyCallback read FReconnectCallback write SetReconnectCallback;
    property CloseCallback: TMARSHTTPNotifyCallback read FCloseCallback write SetCloseCallback;
    property MessageCallback: TMARSHTTPNotifyCallback read FMessageCallback write SetMessageCallback;
    property CommentCallback: TMARSHTTPCommentCallback read FCommentCallback write SetCommentCallback;
    property ErrorCallback: TMARSHTTPErrorCallback read FErrorCallback write SetErrorCallback;
  end;

{$IFEND}

implementation

{$IF Defined(MARS_HTTP_SSE) or Defined(FPC)}

uses System.Rtti, System.DateUtils;

{ TMARSClientResourceSSE }

procedure TMARSClientResourceSSE.Close;
begin
  CloseSource;
end;

procedure TMARSClientResourceSSE.CloseSource;
var
  LWasActive: Boolean;
begin
  LWasActive := FSource.Active;
  // FSource.Close waits for its thread, that fires OnClose: the close is logged here, in the
  // thread of the caller, or a log synchronized with this thread (SynchronizeLog) would hang
  FClosingFromCaller := True;
  try
    FSource.Close();
  finally
    FClosingFromCaller := False;
  end;
  if LWasActive then
    LogEvent(SSE_CLOSE);
end;

procedure TMARSClientResourceSSE.LogStart;
begin
  FLogStartedAt := TTimeZone.Local.ToUniversalTime(Now);
  FLogStopwatch := TStopwatch.StartNew;
end;

procedure TMARSClientResourceSSE.LogEvent(const AEvent: string; const AException: Exception);
var
  LClient: TMARSCustomClient;
  LEntry: TMARSClientLogEntry;
  LHeaders: TMARSClientLogHeaders;
  LIndex: Integer;
begin
  if csDestroying in ComponentState then
    Exit;
  LClient := Client;
  if not Assigned(LClient) or not LClient.IsLogging then
    Exit;

  try
    LHeaders := [TMARSClientLogHeader.Create('Accept', 'text/event-stream')];
    if FSource.LastEventID <> '' then
      LHeaders := LHeaders + [TMARSClientLogHeader.Create('Last-Event-ID', FSource.LastEventID)];
    for LIndex := 0 to FSource.Headers.Count - 1 do
      LHeaders := LHeaders + [TMARSClientLogHeader.Create(FSource.Headers.Names[LIndex]
        , FSource.Headers.ValueFromIndex[LIndex])];

    LEntry := Default(TMARSClientLogEntry);
    LEntry.Client := LClient;
    LEntry.Event := AEvent;
    LEntry.Verb := 'GET';
    LEntry.URL := FSource.URL;
    LEntry.RequestHeaders := TMARSClientLog.MaskHeaders(LHeaders, LClient.LogOptions);
    LEntry.ResponseSize := -1;
    LEntry.StartedAt := FLogStartedAt;
    LEntry.DurationMs := FLogStopwatch.ElapsedMilliseconds;
    if Assigned(AException) then
    begin
      LEntry.ExceptionClass := AException.ClassName;
      LEntry.ExceptionMessage := AException.Message;
    end;
  except
    Exit; // never break the stream because of the log
  end;

  LClient.Log(LEntry);
end;

constructor TMARSClientResourceSSE.Create(AOwner: TComponent);
begin
  inherited;
  FSource := THTTPEventSource.Create;
  SetupSource;
end;

destructor TMARSClientResourceSSE.Destroy;
begin
  Close;
  FreeAndNil(FSource);
  inherited;
end;

function TMARSClientResourceSSE.GetActive: Boolean;
begin
  Result := FSource.Active;
end;

function TMARSClientResourceSSE.GetEvent: THTTPEvent;
begin
  Result := FSource.GetEvent;
end;

function TMARSClientResourceSSE.GetHttpClient: THttpClient;
begin
  Result := nil;
  if Assigned(MARSHttpClient) then
    Result := MARSHttpClient.HttpClient;
end;

function TMARSClientResourceSSE.GetLastEventID: string;
begin
  Result := FSource.LastEventID;
end;

function TMARSClientResourceSSE.GetLastEventURLParam: string;
begin
  Result := FSource.LastEventURLParam;
end;

function TMARSClientResourceSSE.GetMARSHttpClient: TMARSHttpClient;
begin
  // nil for another kind of client: CheckClient says so when the stream is opened (#319)
  Result := nil;
  if Client is TMARSHttpClient then
    Result := TMARSHttpClient(Client);
end;

procedure TMARSClientResourceSSE.CheckClient;
begin
  if Assigned(Client) and not (Client is TMARSHttpClient) then
    raise EMARSClientException.CreateFmt('%s needs a %s as its Client (unit %s): '
      + '%s is a %s. The other client resources work with any client, server-sent events do not.'
      , [ClassName, TMARSHttpClient.ClassName, TMARSHttpClient.UnitName, Client.Name, Client.ClassName]);
end;

function TMARSClientResourceSSE.GetRetryTimeout: Cardinal;
begin
  Result := FSource.RetryTimeout;
end;

function TMARSClientResourceSSE.GetStatus: THTTPEventSourceStatus;
begin
  Result := FSource.Status;
end;

function TMARSClientResourceSSE.GetStatusAsString: string;
begin
  Result := TRttiEnumerationType.GetName<THTTPEventSourceStatus>(Status);
end;

procedure TMARSClientResourceSSE.Open;
begin
  CheckClient;
  SetupSource;
  if not FSource.Active then
    LogStart;
  FSource.Open();
end;

procedure TMARSClientResourceSSE.SetActive(const Value: Boolean);
begin
  if Value then
    CheckClient;
  SetupSource;
  if not Value then
    CloseSource
  else
  begin
    if not FSource.Active then
      LogStart;
    FSource.Active := True;
  end;
end;

procedure TMARSClientResourceSSE.SetCloseCallback(
  const Value: TMARSHTTPNotifyCallback);
begin
  FCloseCallback := Value;
  if Assigned(FCloseCallback) then
    FSource.CloseCallback := FCloseCallbackWrapper
  else
    FSource.CloseCallback := nil;
end;

procedure TMARSClientResourceSSE.SetCommentCallback(
  const Value: TMARSHTTPCommentCallback);
begin
  FCommentCallback := Value;
  if Assigned(FCommentCallback) then
    FSource.CommentCallback := FCommentCallbackWrapper
  else
    FSource.CommentCallback := nil;
end;

procedure TMARSClientResourceSSE.SetErrorCallback(
  const Value: TMARSHTTPErrorCallback);
begin
  FErrorCallback := Value;
  if Assigned(FErrorCallback) then
    FSource.ErrorCallback := FErrorCallbackWrapper
  else
    FSource.ErrorCallback := nil;
end;

procedure TMARSClientResourceSSE.SetLastEventID(const Value: string);
begin
  FSource.LastEventID := Value;
end;

procedure TMARSClientResourceSSE.SetLastEventURLParam(const Value: string);
begin
  FSource.LastEventURLParam := Value;
end;

procedure TMARSClientResourceSSE.SetMessageCallback(
  const Value: TMARSHTTPNotifyCallback);
begin
  FMessageCallback := Value;
  if Assigned(FMessageCallback) then
    FSource.MessageCallback := FMessageCallbackWrapper
  else
    FSource.MessageCallback := nil;
end;

procedure TMARSClientResourceSSE.SetOpenCallback(
  const Value: TMARSHTTPNotifyCallback);
begin
  FOpenCallback := Value;
  if Assigned(FOpenCallback) then
    FSource.OpenCallback := FOpenCallbackWrapper
  else
    FSource.OpenCallback := nil;
end;

procedure TMARSClientResourceSSE.SetReconnectCallback(
  const Value: TMARSHTTPNotifyCallback);
begin
  FReconnectCallback := Value;
  if Assigned(FReconnectCallback) then
    FSource.ReconnectCallback := FReconnectCallbackWrapper
  else
    FSource.ReconnectCallback := nil;
end;

procedure TMARSClientResourceSSE.SetRetryTimeout(const Value: Cardinal);
begin
  FSource.RetryTimeout := Value;
end;

procedure TMARSClientResourceSSE.SetupSource;
begin
  FSource.OnOpen := SourceOnOpen;
  FSource.OnReconnect := SourceOnReconnect;
  FSource.OnClose := SourceOnClose;
  FSource.OnMessage := SourceOnMessage;
  FSource.OnComment := SourceOnComment;
  FSource.OnError := SourceOnError;

  FCloseCallbackWrapper :=
    procedure (ASender: THTTPEventSource)
    begin
      if not FClosingFromCaller then
        LogEvent(SSE_CLOSE);
      if Assigned(FCloseCallback) then
        FCloseCallback(Self);
    end;

  FOpenCallbackWrapper :=
    procedure (ASender: THTTPEventSource)
    begin
      LogEvent(SSE_OPEN);
      if Assigned(FOpenCallback) then
        FOpenCallback(Self);
    end;

  FMessageCallbackWrapper :=
    procedure (ASender: THTTPEventSource)
    begin
      if Assigned(FMessageCallback) then
        FMessageCallback(Self);
    end;

  FReconnectCallbackWrapper :=
    procedure (ASender: THTTPEventSource)
    begin
      LogEvent(SSE_RECONNECT);
      if Assigned(FReconnectCallback) then
        FReconnectCallback(Self);
    end;

  FCommentCallbackWrapper :=
    procedure(ASender: THTTPEventSource; const AComment: string)
    begin
      if Assigned(FCommentCallback) then
        FCommentCallback(Self, AComment);
    end;

  FErrorCallbackWrapper :=
    procedure(ASender: THTTPEventSource; const AException: Exception; var AReconnect: Boolean)
    begin
      LogEvent(SSE_ERROR, AException);
      if Assigned(FErrorCallback) then
        FErrorCallback(Self, AException, AReconnect);
    end;

  FSource.Client := HttpClient;
  FSource.URL := Path;
end;

procedure TMARSClientResourceSSE.SourceOnClose(Sender: THTTPEventSource);
begin
  if not FClosingFromCaller then
    LogEvent(SSE_CLOSE);
  if Assigned(FOnClose) then
    FOnClose(Self);
end;

procedure TMARSClientResourceSSE.SourceOnComment(
  ASender: THTTPEventSource; const AComment: string);
begin
  if Assigned(FOnComment) then
    FOnComment(Self, AComment);
end;

procedure TMARSClientResourceSSE.SourceOnError(ASender: THTTPEventSource;
  const AException: Exception; var AReconnect: Boolean);
begin
  LogEvent(SSE_ERROR, AException);
  if Assigned(FOnError) then
    FOnError(Self, AException, AReconnect);
end;

procedure TMARSClientResourceSSE.SourceOnMessage(Sender: THTTPEventSource);
begin
  if Assigned(FOnMessage) then
    FOnMessage(Self);
end;

procedure TMARSClientResourceSSE.SourceOnOpen(Sender: THTTPEventSource);
begin
  LogEvent(SSE_OPEN);
  if Assigned(FOnOpen) then
    FOnOpen(Self);
end;

procedure TMARSClientResourceSSE.SourceOnReconnect(Sender: THTTPEventSource);
begin
  LogEvent(SSE_RECONNECT);
  if Assigned(FOnReconnect) then
    FOnReconnect(Self);
end;

{$IFEND}

end.
