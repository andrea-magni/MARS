(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Core.ServerSideEvents.MessageBodyWriters;

{$I MARS.inc}

{$IF not Defined(MARS_HTTP_SSE) and not Defined(FPC)}
  {$MESSAGE ERROR 'MARS server-sent events need RAD Studio 13.1 or later (TWebResponseStream.BeginEventsStream)'}
{$ENDIF}

interface

uses
  System.Classes, System.SysUtils, System.Rtti, System.TypInfo
  {$IFNDEF FPC}, Web.HttpApp{$ENDIF}

  , MARS.Core.Attributes, MARS.Core.Declarations, MARS.Core.MediaType
  , MARS.Core.MessageBodyWriter
  , MARS.Core.Activation.Interfaces
  , MARS.Core.ServerSideEvents
;

type
  [Produces(TMediaType.TEXT_EVENT_STREAM), Produces(TMediaType.WILDCARD)]
  TServerSideEventWriter = class(TInterfacedObject, IMessageBodyWriter, IMessageServerSideEventsProvider)
  public
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType; AOutputStream: TStream;
      const AActivation: IMARSActivation);
    procedure GenerateEvents(const AValue: TValue;
      const AMediaType: TMediaType; const AActivation: IMARSActivation);
  end;

implementation

uses
  System.SyncObjs
, IdContext, IdTCPConnection, IdCustomHTTPServer
, MARS.Core.Registry
, MARS.Core.Exceptions
, MARS.http.Server.Indy.Native
{$IFNDEF FPC}, MARS.http.Server.Indy{$ENDIF}
;

type
  TMARSIdEventsStream = class;

  // sends ":keepalive" when the stream is idle for the timeout (as the thread of WebBroker)
  TMARSIdKeepAliveThread = class(TThread)
  private
    FStream: TMARSIdEventsStream;
    FTimeout: Integer;
    FEvent: TEvent; // set at each chunk (and to stop): the timeout starts again
  protected
    procedure Execute; override;
  public
    constructor Create(const AStream: TMARSIdEventsStream; const ATimeout: Integer);
    destructor Destroy; override;
  end;

  // the events on the connection of the native Indy server, in chunks (Transfer-Encoding: chunked)
  TMARSIdEventsStream = class(TWebResponseStream)
  private
    FResponseInfo: TIdHTTPResponseInfo;
    FConnection: TIdTCPConnection;
    FLock: TCriticalSection; // the worker and the keep-alive thread write on the same connection
    FKeepAlive: TMARSIdKeepAliveThread;
    procedure WriteRaw(const AText: string);
    procedure SendKeepAlive;
  protected
    function GetConnected: Boolean; override;
    procedure StartResponse; override;
    procedure SendChunk; override;
  public
    constructor Create(const AContext: TIdContext; const AResponseInfo: TIdHTTPResponseInfo;
      const AKeepAliveTimeout: Integer);
    destructor Destroy; override;
  end;

{ TMARSIdKeepAliveThread }

constructor TMARSIdKeepAliveThread.Create(const AStream: TMARSIdEventsStream; const ATimeout: Integer);
begin
  FStream := AStream;
  FTimeout := ATimeout;
  FEvent := TEvent.Create(nil, False, False, '');
  inherited Create(False);
end;

destructor TMARSIdKeepAliveThread.Destroy;
begin
  Terminate;
  FEvent.SetEvent;
  inherited; // waits for Execute
  FEvent.Free;
end;

procedure TMARSIdKeepAliveThread.Execute;
begin
  while not Terminated do
    if (FEvent.WaitFor(FTimeout) = wrTimeout) and not Terminated then
      FStream.SendKeepAlive;
end;

{ TMARSIdEventsStream }

constructor TMARSIdEventsStream.Create(const AContext: TIdContext; const AResponseInfo: TIdHTTPResponseInfo;
  const AKeepAliveTimeout: Integer);
begin
  // before inherited: it calls StartResponse
  FResponseInfo := AResponseInfo;
  FConnection := AContext.Connection;
  FLock := TCriticalSection.Create;
  inherited Create{$IFNDEF FPC}(nil){$ENDIF};
  if AKeepAliveTimeout > 0 then
    FKeepAlive := TMARSIdKeepAliveThread.Create(Self, AKeepAliveTimeout);
end;

destructor TMARSIdEventsStream.Destroy;
begin
  FreeAndNil(FKeepAlive);
  try
    Flush(False);
    WriteRaw('0'#13#10#13#10); // the last chunk
  except
    // the client is gone
  end;
  inherited;
  FLock.Free;
end;

procedure TMARSIdEventsStream.SendKeepAlive;
const
  KEEPALIVE = ':keepalive' + sLineBreak + sLineBreak;
begin
  FLock.Enter;
  try
    if FConnected then
      try
        WriteRaw(IntToHex(Length(KEEPALIVE), 1) + #13#10 + KEEPALIVE + #13#10);
      except
        FConnected := False; // the worker sees Connected = False
      end;
  finally
    FLock.Leave;
  end;
end;

function TMARSIdEventsStream.GetConnected: Boolean;
begin
  Result := FConnected and FConnection.Connected;
end;

procedure TMARSIdEventsStream.WriteRaw(const AText: string);
begin
  FConnection.IOHandler.Write(AText);
end;

procedure TMARSIdEventsStream.StartResponse;
begin
  FResponseInfo.ResponseNo := 200;
  FResponseInfo.ContentType := 'text/event-stream; charset=utf-8';
  FResponseInfo.CacheControl := 'no-cache';
  FResponseInfo.TransferEncoding := 'chunked';
  FResponseInfo.WriteHeader;
end;

procedure TMARSIdEventsStream.SendChunk;
var
  LCount: Int64;
begin
  LCount := Size - Position;
  FLock.Enter;
  try
    WriteRaw(IntToHex(LCount, 1) + #13#10);
    FConnection.IOHandler.Write(Self, LCount);
    WriteRaw(#13#10);
  finally
    FLock.Leave;
  end;
  if Assigned(FKeepAlive) then
    FKeepAlive.FEvent.SetEvent;
end;

{ TServerSideEventWriter }

procedure TServerSideEventWriter.GenerateEvents(const AValue: TValue;
  const AMediaType: TMediaType; const AActivation: IMARSActivation);
var
  {$IFNDEF FPC}LResponse: TWebResponse;{$ENDIF}
  LResponseStream: TWebResponseStream;
  LServerSideEvent: TMARSServerSideEvent;
  LKeepAliveTimeout: Integer;
begin
  LServerSideEvent := AValue.AsType<TMARSServerSideEvent>;
  LKeepAliveTimeout := 15000; // default
  if LServerSideEvent.KeepAliveTimeout <> 0 then
    LKeepAliveTimeout := LServerSideEvent.KeepAliveTimeout;

  // the native Indy server (FPC, and Delphi without WebBroker): this unit writes the events
  if (AActivation.Response as TObject) is TMARSIdResponse then
  begin
    LResponseStream := TMARSIdEventsStream.Create(TMARSIdRequest(AActivation.Request as TObject).Context
      , TMARSIdResponse(AActivation.Response as TObject).ResponseInfo, LKeepAliveTimeout);
    try
      if Assigned(LServerSideEvent.Worker) then
        LServerSideEvent.Worker(LResponseStream);
    finally
      LResponseStream.Free;
    end;
    Exit;
  end;

  {$IFDEF FPC}
  raise EMARSException.Create('Server-sent events need the native Indy server (MARS.http.Server.Indy.Native)');
  {$ELSE}
  if not ((AActivation.Response as TObject) is TMARSWebResponse) then
    raise EMARSException.Create('Server-sent events need an Indy server of MARS (WebBroker or native)');
  LResponse := TMARSWebResponse(AActivation.Response).WebResponse;  // hard-cast

  LResponseStream := TWebResponseStream.BeginEventsStream(LResponse, LKeepAliveTimeout);
  if Assigned(LServerSideEvent.Worker) then
    LServerSideEvent.Worker(LResponseStream);
  {$ENDIF}
end;

procedure TServerSideEventWriter.WriteTo(const AValue: TValue;
  const AMediaType: TMediaType; AOutputStream: TStream;
  const AActivation: IMARSActivation);
begin
  raise EMARSException.Create('Cannot write events to the stream, please use IMessageServerSideEventsProvider');
end;

initialization
  TMARSMessageBodyRegistry.Instance.RegisterWriter(
    TServerSideEventWriter
  , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
    begin
      Result := (AType.Handle = TypeInfo(TMARSServerSideEvent));
    end
  , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
    begin
      Result := TMARSMessageBodyRegistry.AFFINITY_MEDIUM;
    end
  );


end.
