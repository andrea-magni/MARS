(*
  Copyright 2025, MARS-Curiosity - REST Library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.FPC.WebResponseStream;

// Free Pascal only: FPC has no WebBroker. The TWebResponseStream of Web.HTTPApp (RAD Studio 13.1), same
// API and format; a host sends it by overriding StartResponse and SendChunk (the native Indy server does).
// MARS.Core.ServerSideEvents declares it as its own: use that unit.

{$I MARS.inc}

{$IFNDEF FPC}
  {$MESSAGE ERROR 'MARS.FPC.WebResponseStream is for Free Pascal: with Delphi TWebResponseStream is in Web.HTTPApp'}
{$ENDIF}

interface

uses
  System.Classes, System.SysUtils;

type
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

implementation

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
end.
