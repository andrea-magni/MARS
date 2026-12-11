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
  IdContext, IdTCPConnection, IdCustomHTTPServer
, MARS.Core.Registry
, MARS.Core.Exceptions
, MARS.http.Server.Indy.Native
{$IFNDEF FPC}, MARS.http.Server.Indy{$ENDIF}
;

type
  // the events on the connection of the native Indy server, in chunks (Transfer-Encoding: chunked)
  // shortcut: no ":keepalive" after KeepAliveTimeout of inactivity (the thread of WebBroker is
  // private), add a timer thread when a proxy drops idle event streams
  TMARSIdEventsStream = class(TWebResponseStream)
  private
    FResponseInfo: TIdHTTPResponseInfo;
    FConnection: TIdTCPConnection;
    procedure WriteRaw(const AText: string);
  protected
    function GetConnected: Boolean; override;
    procedure StartResponse; override;
    procedure SendChunk; override;
  public
    constructor Create(const AContext: TIdContext; const AResponseInfo: TIdHTTPResponseInfo);
    destructor Destroy; override;
  end;

{ TMARSIdEventsStream }

constructor TMARSIdEventsStream.Create(const AContext: TIdContext; const AResponseInfo: TIdHTTPResponseInfo);
begin
  // before inherited: it calls StartResponse
  FResponseInfo := AResponseInfo;
  FConnection := AContext.Connection;
  inherited Create{$IFNDEF FPC}(nil){$ENDIF};
end;

destructor TMARSIdEventsStream.Destroy;
begin
  try
    Flush(False);
    WriteRaw('0'#13#10#13#10); // the last chunk
  except
    // the client is gone
  end;
  inherited;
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
  WriteRaw(IntToHex(LCount, 1) + #13#10);
  FConnection.IOHandler.Write(Self, LCount);
  WriteRaw(#13#10);
end;

{ TServerSideEventWriter }

procedure TServerSideEventWriter.GenerateEvents(const AValue: TValue;
  const AMediaType: TMediaType; const AActivation: IMARSActivation);
var
  {$IFNDEF FPC}LResponse: TWebResponse;{$ENDIF}
  LResponseStream: TWebResponseStream;
  LServerSideEvent: TMARSServerSideEvent;
  {$IFNDEF FPC}LKeepAliveTimeout: Integer;{$ENDIF}
begin
  LServerSideEvent := AValue.AsType<TMARSServerSideEvent>;

  // the native Indy server (FPC, and Delphi without WebBroker): this unit writes the events
  if (AActivation.Response as TObject) is TMARSIdResponse then
  begin
    LResponseStream := TMARSIdEventsStream.Create(TMARSIdRequest(AActivation.Request as TObject).Context
      , TMARSIdResponse(AActivation.Response as TObject).ResponseInfo);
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
  LKeepAliveTimeout := 15000; // default
  if LServerSideEvent.KeepAliveTimeout <> 0 then
    LKeepAliveTimeout := LServerSideEvent.KeepAliveTimeout;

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
