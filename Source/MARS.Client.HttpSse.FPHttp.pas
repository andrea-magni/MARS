(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Client.HttpSse.FPHttp;

// A client of server-sent events for Free Pascal, on TFPHTTPClient: the API of THTTPEventSource
// (System.Net.HttpSse of RAD Studio 13.1), so that TMARSClientResourceSSE works the same under FPC.
// One thread per open stream; the stream ends with Close (the socket is shut down) or when the server
// ends it (then it reconnects after RetryTimeout, as the specification says).

{$I MARS.inc}

{$IFNDEF FPC}
  {$MESSAGE ERROR 'MARS.Client.HttpSse.FPHttp is for Free Pascal: with Delphi use System.Net.HttpSse'}
{$ENDIF}

interface

uses MARS.FPC.Compat,
  System.SysUtils, System.Classes, System.SyncObjs, System.Generics.Collections
, FpWeb.Http.Client
;

const
  // THTTPEventSource.CDefRetryTimeout, for a property default (FPC does not take a class constant there)
  CDefRetryTimeout = 3000;

type
  ENetHTTPEventException = class(Exception);

  THTTPEventSource = class;

  // one event of the stream
  THTTPEvent = class(TObject)
  private
    FID: string;
    FIDSpecified: Boolean;
    FEvent: string;
    FData: TStrings;
  public
    constructor Create;
    destructor Destroy; override;
    property ID: string read FID;
    property IDSpecified: Boolean read FIDSpecified;
    property Event: string read FEvent;
    property Data: TStrings read FData;
  end;

  THTTPNotifyEvent = procedure(ASender: THTTPEventSource) of object;
  THTTPCommentEvent = procedure(ASender: THTTPEventSource; const AComment: string) of object;
  THTTPErrorEvent = procedure(ASender: THTTPEventSource; const AException: Exception;
    var AReconnect: Boolean) of object;
  THTTPNotifyCallback = reference to procedure(ASender: THTTPEventSource);
  THTTPCommentCallback = reference to procedure(ASender: THTTPEventSource; const AComment: string);
  THTTPErrorCallback = reference to procedure(ASender: THTTPEventSource; const AException: Exception;
    var AReconnect: Boolean);

  THTTPEventSourceStatus = (Inactive, Connecting, Open);

  THTTPEventSource = class(TObject)
  public const
    CMaxLineLength = 1024 * 1024;
    CDefRetryTimeout = MARS.Client.HttpSse.FPHttp.CDefRetryTimeout;
  private
    FClient: TFPHTTPClient;
    FURL: string;
    FHeaders: TStrings;
    FLastEventID: string;
    FRetryTimeout: Cardinal;
    FLastEventURLParam: string;
    FStatus: THTTPEventSourceStatus;
    FThread: TThread;
    FRunning: Boolean; // False once the stream is over, even before its thread ends (as THTTPEventSource)
    FStopping: Boolean;
    FWakeUp: TEvent; // the wait before a reconnection, cut short by Close
    FLock: TCriticalSection; // FEvents, FSocket
    FSocket: TStream; // the socket of the running request (TSocketStream), shut down by Close
    FEvents: TObjectQueue<THTTPEvent>;
    // the parser (thread of the stream)
    FEvent: THTTPEvent;
    FLine: TBytes;
    FLineLength: Integer;
    FSkipLF: Boolean;
    FFirstLine: Boolean;
    FAccepted: Boolean; // the response is a stream of events: its body goes to the parser
    FOnOpen: THTTPNotifyEvent;
    FOnReconnect: THTTPNotifyEvent;
    FOnClose: THTTPNotifyEvent;
    FOnMessage: THTTPNotifyEvent;
    FOnComment: THTTPCommentEvent;
    FOnError: THTTPErrorEvent;
    FOpenCallback: THTTPNotifyCallback;
    FReconnectCallback: THTTPNotifyCallback;
    FCloseCallback: THTTPNotifyCallback;
    FMessageCallback: THTTPNotifyCallback;
    FCommentCallback: THTTPCommentCallback;
    FErrorCallback: THTTPErrorCallback;
    function GetActive: Boolean;
    procedure SetActive(const AValue: Boolean);
    procedure SetHeaders(const AValue: TStrings);
    procedure Run;
    function Request(out ATimeout: Cardinal): Boolean;
    procedure SocketChanged(const ASocket: TStream);
    procedure HeadersReceived(Sender: TObject);
    procedure ReceiveData(const ABuffer; ACount: Longint);
    procedure ProcessLine(const ALine: string);
    procedure ResetParser;
  protected
    procedure DoOpen; virtual;
    procedure DoReconnect; virtual;
    procedure DoClose; virtual;
    procedure DoMessage; virtual;
    procedure DoComment(const AText: string); virtual;
    procedure DoError(const AException: Exception; var AReconnect: Boolean); virtual;
  public
    constructor Create; overload;
    constructor Create(AClient: TFPHTTPClient; const AURL: string;
      const AMessageCallback: THTTPNotifyCallback); overload;
    destructor Destroy; override;

    procedure Open;
    procedure Close;
    // the oldest event received and not yet taken, nil for none: the caller frees it
    function GetEvent: THTTPEvent;

    property Status: THTTPEventSourceStatus read FStatus;
    property Active: Boolean read GetActive write SetActive;
    // the template of the requests: headers, cookies, proxy, timeouts and TLS (copied, one client per stream)
    property Client: TFPHTTPClient read FClient write FClient;
    property URL: string read FURL write FURL;
    property Headers: TStrings read FHeaders write SetHeaders;
    property LastEventID: string read FLastEventID write FLastEventID;
    property RetryTimeout: Cardinal read FRetryTimeout write FRetryTimeout default CDefRetryTimeout;
    property LastEventURLParam: string read FLastEventURLParam write FLastEventURLParam;

    property OnOpen: THTTPNotifyEvent read FOnOpen write FOnOpen;
    property OnReconnect: THTTPNotifyEvent read FOnReconnect write FOnReconnect;
    property OnClose: THTTPNotifyEvent read FOnClose write FOnClose;
    property OnMessage: THTTPNotifyEvent read FOnMessage write FOnMessage;
    property OnComment: THTTPCommentEvent read FOnComment write FOnComment;
    property OnError: THTTPErrorEvent read FOnError write FOnError;
    // a callback wins over its event, as in THTTPEventSource
    property OpenCallback: THTTPNotifyCallback read FOpenCallback write FOpenCallback;
    property ReconnectCallback: THTTPNotifyCallback read FReconnectCallback write FReconnectCallback;
    property CloseCallback: THTTPNotifyCallback read FCloseCallback write FCloseCallback;
    property MessageCallback: THTTPNotifyCallback read FMessageCallback write FMessageCallback;
    property CommentCallback: THTTPCommentCallback read FCommentCallback write FCommentCallback;
    property ErrorCallback: THTTPErrorCallback read FErrorCallback write FErrorCallback;
  end;

implementation

uses System.Net.Sockets, System.Net.Ssockets;

type
  // the client of one request of the stream: tells the source its socket, so that Close can shut it down
  TEventSourceHTTPClient = class(TFPHTTPClient)
  private
    FSource: THTTPEventSource;
  protected
    procedure ConnectToServer(const AHost: string; APort: Integer; UseSSL: Boolean = False); override;
    procedure DisconnectFromServer; override;
  end;

  // the body of the response, written by TFPHTTPClient as it arrives: to the parser
  TEventSourceStream = class(TStream)
  private
    FSource: THTTPEventSource;
  public
    function Write(const Buffer; Count: Longint): Longint; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
  end;

  TEventSourceThread = class(TThread)
  private
    FSource: THTTPEventSource;
  protected
    procedure Execute; override;
  end;

{ TEventSourceHTTPClient }

procedure TEventSourceHTTPClient.ConnectToServer(const AHost: string; APort: Integer; UseSSL: Boolean);
begin
  inherited;
  FSource.SocketChanged(Socket);
end;

procedure TEventSourceHTTPClient.DisconnectFromServer;
begin
  FSource.SocketChanged(nil); // before the socket is freed
  inherited;
end;

{ TEventSourceStream }

function TEventSourceStream.Write(const Buffer; Count: Longint): Longint;
begin
  FSource.ReceiveData(Buffer, Count);
  Result := Count;
end;

function TEventSourceStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  Result := 0; // a stream of events has no position
end;

{ TEventSourceThread }

procedure TEventSourceThread.Execute;
begin
  FSource.Run;
end;

{ THTTPEvent }

constructor THTTPEvent.Create;
begin
  inherited Create;
  FData := TStringList.Create;
end;

destructor THTTPEvent.Destroy;
begin
  FData.Free;
  inherited;
end;

{ THTTPEventSource }

constructor THTTPEventSource.Create;
begin
  inherited Create;
  FHeaders := TStringList.Create;
  FRetryTimeout := CDefRetryTimeout;
  FWakeUp := TEvent.Create(nil, False, False, '');
  FLock := TCriticalSection.Create;
  FEvents := TObjectQueue<THTTPEvent>.Create;
end;

constructor THTTPEventSource.Create(AClient: TFPHTTPClient; const AURL: string;
  const AMessageCallback: THTTPNotifyCallback);
begin
  Create;
  Client := AClient;
  URL := AURL;
  MessageCallback := AMessageCallback;
  Active := True;
end;

destructor THTTPEventSource.Destroy;
begin
  Active := False;
  FreeAndNil(FEvent);
  FEvents.Free;
  FLock.Free;
  FWakeUp.Free;
  FHeaders.Free;
  inherited;
end;

procedure THTTPEventSource.Open;
begin
  Active := True;
end;

procedure THTTPEventSource.Close;
begin
  Active := False;
end;

function THTTPEventSource.GetActive: Boolean;
begin
  Result := Assigned(FThread) and FRunning;
end;

procedure THTTPEventSource.SetActive(const AValue: Boolean);
var
  LThread: TEventSourceThread;
begin
  if AValue then
  begin
    if Active then
      Exit;
    if not Assigned(Client) or (URL = '') then
      raise ENetHTTPEventException.Create('HTTP SSE: Client and URL are needed to open the stream');
    FreeAndNil(FThread); // the thread of a stream over already
    FStopping := False;
    FRunning := True;
    FStatus := THTTPEventSourceStatus.Connecting;
    FLock.Enter;
    try
      FEvents.Clear;
    finally
      FLock.Leave;
    end;
    LThread := TEventSourceThread.Create(True);
    LThread.FSource := Self;
    FThread := LThread;
    LThread.Start;
  end
  else if Assigned(FThread) then
  begin
    FStopping := True;
    FWakeUp.SetEvent;
    FLock.Enter;
    try
      if Assigned(FSocket) then
        fpShutdown(TSocketStream(FSocket).Handle, 2); // the blocking read of the thread ends
    finally
      FLock.Leave;
    end;
    // shortcut: Close from a callback of the stream (its own thread) would wait for itself, do not
    FThread.WaitFor;
    FreeAndNil(FThread);
  end;
end;

procedure THTTPEventSource.SetHeaders(const AValue: TStrings);
begin
  FHeaders.Assign(AValue);
end;

procedure THTTPEventSource.SocketChanged(const ASocket: TStream);
begin
  FLock.Enter;
  try
    FSocket := ASocket;
    if Assigned(FSocket) and FStopping then
      fpShutdown(TSocketStream(FSocket).Handle, 2); // Close came while connecting
  finally
    FLock.Leave;
  end;
end;

function THTTPEventSource.GetEvent: THTTPEvent;
begin
  FLock.Enter;
  try
    if FEvents.Count = 0 then
      Result := nil
    else
      Result := FEvents.Extract;
  finally
    FLock.Leave;
  end;
end;

procedure THTTPEventSource.Run;
var
  LReconnect: Boolean;
  LTimeout: Cardinal;
begin
  try
    repeat
      LReconnect := False;
      LTimeout := RetryTimeout;
      try
        LReconnect := Request(LTimeout);
      except
        on E: Exception do
          if not FStopping then
          begin
            // a response that is not a stream of events: no reconnection; a failed connection or a broken
            // stream: reconnect, unless OnError says no (as THTTPEventSource)
            LReconnect := not (E is ENetHTTPEventException);
            DoError(E, LReconnect);
          end;
      end;
      if LReconnect and not FStopping then
      begin
        FStatus := THTTPEventSourceStatus.Connecting;
        DoReconnect;
        if LTimeout > 0 then
          FWakeUp.WaitFor(LTimeout);
      end;
    until not LReconnect or FStopping;
  finally
    FStatus := THTTPEventSourceStatus.Inactive;
    FRunning := False;
    DoClose;
  end;
end;

// one request of the stream: True to reconnect (the server ended a good stream)
function THTTPEventSource.Request(out ATimeout: Cardinal): Boolean;
var
  LHttp: TEventSourceHTTPClient;
  LBody: TEventSourceStream;
  LURL: string;
  LIndex: Integer;
begin
  ATimeout := RetryTimeout;
  ResetParser;
  LBody := nil;
  LHttp := TEventSourceHTTPClient.Create(nil);
  try
    LHttp.FSource := Self;
    LHttp.RequestHeaders.Assign(Client.RequestHeaders);
    LHttp.RequestCookies.Assign(Client.RequestCookies);
    LHttp.Proxy.Assign(Client.Proxy);
    LHttp.ConnectTimeout := Client.ConnectTimeout;
    LHttp.VerifySSLCertificate := Client.VerifySSLCertificate;
    LHttp.AllowRedirect := Client.AllowRedirect;
    LHttp.IOTimeout := 0; // an idle stream is not an error
    LHttp.AddHeader('Accept', 'text/event-stream');
    LHttp.AddHeader('Cache-Control', 'no-cache, no-store');
    if LastEventID <> '' then
      LHttp.AddHeader('Last-Event-ID', LastEventID);
    for LIndex := 0 to Headers.Count - 1 do
      LHttp.AddHeader(Headers.Names[LIndex], Headers.ValueFromIndex[LIndex]);
    LHttp.OnHeaders := HeadersReceived;

    LURL := URL;
    if (LastEventURLParam <> '') and (LastEventID <> '') then
    begin
      if Pos('?', LURL) > 0 then
        LURL := LURL + '&'
      else
        LURL := LURL + '?';
      LURL := LURL + LastEventURLParam + '=' + EncodeURLElement(LastEventID);
    end;

    LBody := TEventSourceStream.Create;
    LBody.FSource := Self;
    LHttp.HTTPMethod('GET', LURL, LBody, []);

    if FStopping then
      Exit(False);
    if not FAccepted then
      raise ENetHTTPEventException.CreateFmt('HTTP SSE: invalid response %d (%s)'
        , [LHttp.ResponseStatusCode, LHttp.GetHeader(LHttp.ResponseHeaders, 'Content-Type')]);
    if LHttp.ResponseStatusCode = 429 then
      ATimeout := StrToIntDef(LHttp.GetHeader(LHttp.ResponseHeaders, 'Retry-After'), ATimeout);
    Result := LHttp.ResponseStatusCode <> 204; // 204: the server says the stream is over
  finally
    LBody.Free;
    LHttp.Free;
  end;
end;

procedure THTTPEventSource.HeadersReceived(Sender: TObject);
var
  LHttp: TFPHTTPClient;
  LContentType: string;
begin
  LHttp := Sender as TFPHTTPClient;
  LContentType := Trim(LHttp.GetHeader(LHttp.ResponseHeaders, 'Content-Type'));
  FAccepted := LContentType.ToLower.StartsWith('text/event-stream')
    and ((LHttp.ResponseStatusCode = 200) or (LHttp.ResponseStatusCode = 204)
      or (LHttp.ResponseStatusCode = 429));
  if FAccepted and (LHttp.ResponseStatusCode = 200) then
  begin
    FStatus := THTTPEventSourceStatus.Open;
    DoOpen;
  end;
end;

procedure THTTPEventSource.ResetParser;
begin
  FreeAndNil(FEvent);
  FLineLength := 0;
  FSkipLF := False;
  FFirstLine := True;
  FAccepted := False;
end;

// lines end with CR, LF or CR LF, even across two chunks
procedure THTTPEventSource.ReceiveData(const ABuffer; ACount: Longint);
var
  LBytes: PByte;
  LIndex, LStart: Integer;
  LByte: Byte;
begin
  if not FAccepted then
    Exit; // the body of an error: not events
  LBytes := @ABuffer;
  for LIndex := 0 to ACount - 1 do
  begin
    LByte := LBytes[LIndex];
    if FSkipLF then
    begin
      FSkipLF := False;
      if LByte = 10 then
        Continue;
    end;
    if (LByte = 13) or (LByte = 10) then
    begin
      FSkipLF := LByte = 13;
      LStart := 0;
      if FFirstLine and (FLineLength >= 3) and (FLine[0] = $EF) and (FLine[1] = $BB) and (FLine[2] = $BF) then
        LStart := 3; // the BOM of UTF-8
      FFirstLine := False;
      ProcessLine(TEncoding.UTF8.GetString(FLine, LStart, FLineLength - LStart));
      FLineLength := 0;
    end
    else
    begin
      if FLineLength = Length(FLine) then
      begin
        if FLineLength >= CMaxLineLength then
          raise ENetHTTPEventException.CreateFmt('HTTP SSE: a line longer than %d bytes', [CMaxLineLength]);
        SetLength(FLine, FLineLength * 2 + 256);
      end;
      FLine[FLineLength] := LByte;
      Inc(FLineLength);
    end;
  end;
end;

// the fields of the specification; an unknown field and a retry that is not a number are ignored, as it says
procedure THTTPEventSource.ProcessLine(const ALine: string);
var
  LColon: Integer;
  LField, LValue: string;
  LRetry: Cardinal;
begin
  if ALine = '' then
  begin
    if Assigned(FEvent) then
    begin
      if FEvent.IDSpecified then
        LastEventID := FEvent.ID;
      FLock.Enter;
      try
        FEvents.Enqueue(FEvent);
        FEvent := nil;
      finally
        FLock.Leave;
      end;
      DoMessage;
    end;
    Exit;
  end;
  if ALine[1] = ':' then
  begin
    DoComment(Copy(ALine, 2, MaxInt));
    Exit;
  end;
  LColon := Pos(':', ALine);
  if LColon > 0 then
  begin
    LField := Copy(ALine, 1, LColon - 1);
    LValue := Copy(ALine, LColon + 1, MaxInt);
    if (LValue <> '') and (LValue[1] = ' ') then
      Delete(LValue, 1, 1);
  end
  else
  begin
    LField := ALine;
    LValue := '';
  end;
  if not Assigned(FEvent) then
    FEvent := THTTPEvent.Create;
  if LField = 'data' then
    FEvent.FData.Add(LValue)
  else if LField = 'event' then
    FEvent.FEvent := LValue
  else if LField = 'id' then
  begin
    FEvent.FIDSpecified := True;
    FEvent.FID := LValue;
  end
  else if (LField = 'retry') and TryStrToUInt(LValue, LRetry) then
    FRetryTimeout := LRetry;
end;

procedure THTTPEventSource.DoOpen;
begin
  if Assigned(FOpenCallback) then
    FOpenCallback(Self)
  else if Assigned(FOnOpen) then
    FOnOpen(Self);
end;

procedure THTTPEventSource.DoReconnect;
begin
  if Assigned(FReconnectCallback) then
    FReconnectCallback(Self)
  else if Assigned(FOnReconnect) then
    FOnReconnect(Self);
end;

procedure THTTPEventSource.DoClose;
begin
  if Assigned(FCloseCallback) then
    FCloseCallback(Self)
  else if Assigned(FOnClose) then
    FOnClose(Self);
end;

procedure THTTPEventSource.DoMessage;
begin
  if Assigned(FMessageCallback) then
    FMessageCallback(Self)
  else if Assigned(FOnMessage) then
    FOnMessage(Self);
end;

procedure THTTPEventSource.DoComment(const AText: string);
begin
  if Assigned(FCommentCallback) then
    FCommentCallback(Self, AText)
  else if Assigned(FOnComment) then
    FOnComment(Self, AText);
end;

procedure THTTPEventSource.DoError(const AException: Exception; var AReconnect: Boolean);
begin
  if Assigned(FErrorCallback) then
    FErrorCallback(Self, AException, AReconnect)
  else if Assigned(FOnError) then
    FOnError(Self, AException, AReconnect);
end;

end.
