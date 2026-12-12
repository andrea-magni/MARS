(*
  Copyright 2025, MARS-Curiosity - REST Library

  Home: https://github.com/andrea-magni/MARS
*)

unit MARS.Core.ServerSideEvents;

interface

uses {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}
  System.Classes, System.SysUtils, System.JSON
{$IFNDEF FPC}, Web.HttpApp{$ENDIF}
, MARS.Core.JSON
;

type
{$IFDEF FPC}
  // FPC has no WebBroker: the TWebResponseStream of Web.HTTPApp (RAD Studio 13.1), same API and
  // format; a host sends it by overriding StartResponse and SendChunk (the native Indy server does)
  TWebResponseStream = class(TMemoryStream)
  private
    procedure WriteLine;
    procedure WriteStr(const AStr: string);
  protected
    FLastFlushPosition: Int64;
    FConnected: Boolean;
    function GetConnected: Boolean; virtual;
    procedure StartResponse; virtual; abstract;
    procedure SendChunk; virtual; abstract; // the bytes from Position to Size
    constructor Create;
    procedure Flush(ATrim: Boolean);
  public
    destructor Destroy; override;
    procedure WriteID(const AID: string);
    procedure WriteEvent(const AEvent: string);
    procedure WriteData(const AData: string);
    procedure WriteRetry(const ATimeout: Integer);
    procedure EndEvent;
    procedure WriteComment(const AComment: string);
    procedure WriteKeepalive;
    property Connected: Boolean read GetConnected;
  end;
{$ENDIF}

  TMARSWorkerProc = TProc<TWebResponseStream>;

  TMARSServerSideEvent = record
    KeepAliveTimeout: Integer;
    Worker: TProc<TWebResponseStream>;

    constructor Create(const AWorker: TMARSWorkerProc;
      const AKeepAliveTimeout: Integer = 15000  // default
    );
  end;


  TMARSWebResponseStream = class helper for TWebResponseStream

    // JSON values for Data
    procedure WriteData(const AValue: TJSONValue); overload;
    // a single character as Data (WriteData<R> would take it as a record and write {})
    procedure WriteData(const AData: Char); overload;

    // Record->JSON values for Data
    procedure WriteData<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R;
      const AFilterProc: TToJSONFilterProc = nil;
      const AFormatJSON: Boolean = False;
      const AFormatIndentation: Integer = 4); overload;
    procedure WriteData<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R;
      const AOptions: TMARSJSONSerializationOptions;
      const AFilterProc: TToJSONFilterProc = nil;
      const AFormatJSON: Boolean = False;
      const AFormatIndentation: Integer = 4); overload;

    // ID and Data
    procedure Write(const AId: string; const AData: string); overload;
    procedure Write(const AId: string; const AData: TJSONValue); overload;
    procedure Write<R{$IFNDEF FPC}: record{$ENDIF}>(const AId: string;
      const AData: R;
      const AFilterProc: TToJSONFilterProc = nil;
      const AFormatJSON: Boolean = False;
      const AFormatIndentation: Integer = 4); overload;
    procedure Write<R{$IFNDEF FPC}: record{$ENDIF}>(const AId: string;
      const AData: R;
      const AOptions: TMARSJSONSerializationOptions;
      const AFilterProc: TToJSONFilterProc = nil;
      const AFormatJSON: Boolean = False;
      const AFormatIndentation: Integer = 4); overload;

  end;


implementation

uses
  MARS.Core.ServerSideEvents.MessageBodyWriters;

{$IFDEF FPC}
{ TWebResponseStream }

constructor TWebResponseStream.Create;
begin
  inherited Create;
  FConnected := True;
  StartResponse;
end;

destructor TWebResponseStream.Destroy;
begin
  try
    Flush(False);
  except
    // nothing
  end;
  inherited Destroy;
end;

function TWebResponseStream.GetConnected: Boolean;
begin
  Result := FConnected;
end;

procedure TWebResponseStream.Flush(ATrim: Boolean);
begin
  if (Size - FLastFlushPosition = 0) or not Connected then
    Exit;
  try
    Position := FLastFlushPosition;
    try
      SendChunk;
    except
      FConnected := False;
      raise;
    end;
  finally
    if ATrim then
    begin
      Size := 0;
      FLastFlushPosition := 0;
    end
    else
      FLastFlushPosition := Size;
  end;
end;

procedure TWebResponseStream.WriteLine;
const
  LINE_BREAK: string = sLineBreak;
begin
  WriteStr(LINE_BREAK);
end;

procedure TWebResponseStream.WriteStr(const AStr: string);
var
  LBytes: TBytes;
begin
  if AStr = '' then
    Exit;
  LBytes := TEncoding.UTF8.GetBytes(AStr);
  WriteBuffer(LBytes[0], Length(LBytes));
end;

procedure TWebResponseStream.EndEvent;
begin
  if Size = 0 then
    Exit;
  if not (PByte(Memory)[Size - 1] in [13, 10]) then
    WriteLine;
  WriteLine;
  Flush(True);
end;

procedure TWebResponseStream.WriteID(const AID: string);
begin
  WriteStr('id: ');
  WriteStr(AID);
  WriteLine;
end;

procedure TWebResponseStream.WriteEvent(const AEvent: string);
begin
  WriteStr('event: ');
  WriteStr(AEvent);
  WriteLine;
end;

procedure TWebResponseStream.WriteData(const AData: string);
begin
  WriteStr('data: ');
  WriteStr(AData);
  WriteLine;
end;

procedure TWebResponseStream.WriteRetry(const ATimeout: Integer);
begin
  WriteStr('retry: ');
  WriteStr(IntToStr(ATimeout));
  WriteLine;
end;

procedure TWebResponseStream.WriteComment(const AComment: string);
begin
  WriteStr(':');
  WriteStr(AComment);
  EndEvent;
end;

procedure TWebResponseStream.WriteKeepalive;
begin
  WriteComment('keepalive');
end;
{$ENDIF}

{ TMARSServerSideEvent }

constructor TMARSServerSideEvent.Create(const AWorker: TMARSWorkerProc;
  const AKeepAliveTimeout: Integer);
begin
  Worker := AWorker;
  KeepAliveTimeout := AKeepAliveTimeout;
end;

{ TMARSWebResponseStream }

procedure TMARSWebResponseStream.WriteData<R>(const ARecord: R;
  const AFilterProc: TToJSONFilterProc;
  const AFormatJSON: Boolean;
  const AFormatIndentation: Integer);
begin
  WriteData<R>(ARecord, DefaultMARSJSONSerializationOptions, AFilterProc, AFormatJSON, AFormatIndentation);
end;

procedure TMARSWebResponseStream.Write(const AId, AData: string);
begin
  WriteID(AId);
  WriteData(AData);
end;

procedure TMARSWebResponseStream.Write(const AId: string;
  const AData: TJSONValue);
begin
  WriteID(AId);
  WriteData(AData);
end;

procedure TMARSWebResponseStream.Write<R>(const AId: string; const AData: R;
  const AOptions: TMARSJSONSerializationOptions;
  const AFilterProc: TToJSONFilterProc; const AFormatJSON: Boolean;
  const AFormatIndentation: Integer);
begin
  WriteID(AId);
  WriteData<R>(AData, AOptions, AFilterProc, AFormatJSON, AFormatIndentation);
end;

procedure TMARSWebResponseStream.Write<R>(const AId: string; const AData: R;
  const AFilterProc: TToJSONFilterProc; const AFormatJSON: Boolean;
  const AFormatIndentation: Integer);
begin
  Write<R>(AId, AData, DefaultMARSJSONSerializationOptions, AFilterProc, AFormatJSON, AFormatIndentation);
end;

procedure TMARSWebResponseStream.WriteData<R>(const ARecord: R;
  const AOptions: TMARSJSONSerializationOptions;
  const AFilterProc: TToJSONFilterProc;
  const AFormatJSON: Boolean;
  const AFormatIndentation: Integer);
var
  LJSONString: string;
begin
  LJSONString := TJSONObject.RecordToJSONString<R>(ARecord, AOptions, AFilterProc, AFormatJSON, AFormatIndentation);
  WriteData(LJSONString);
end;

procedure TMARSWebResponseStream.WriteData(const AValue: TJSONValue);
begin
  WriteData(AValue.ToJSON);
end;

procedure TMARSWebResponseStream.WriteData(const AData: Char);
begin
  WriteData(string(AData));
end;

end.
