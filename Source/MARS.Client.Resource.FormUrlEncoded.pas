(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)

unit MARS.Client.Resource.FormUrlEncoded;

{$I MARS.inc}

interface

uses
  {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}System.SysUtils, System.Classes, System.Generics.Collections

  , MARS.Client.Resource, MARS.Client.CustomResource, MARS.Client.Client
  , MARS.Client.Utils, MARS.Core.Utils, MARS.Utils.Parameters, MARS.Core.JSON
;

type
  [ComponentPlatformsAttribute(pidAllPlatforms)]
  TMARSClientResourceFormUrlEncoded = class(TMARSClientResource)
  private
    FFormUrlEncoded: TMARSParameters;
    FResponse: TMemoryStream;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    procedure AfterPOST(const AContent: TStream); override;
    procedure AfterPUT(const AContent: TStream); override;
    function GetResponseAsString: string; override;
    procedure SetFormUrlEncoded(const AValue: TMARSParameters);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure POST(
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload; override;
    procedure POST(
      const AFormUrlEncoded: TMARSParameters;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload; virtual;

    procedure POSTAsync(
      const AFormUrlEncoded: TMARSParameters;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
      const AOnException: TMARSClientExecptionProc = nil;
      const ASynchronize: Boolean = True); overload; virtual;

    procedure PUT(
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload; override;
    procedure PUT(
      const AFormUrlEncoded: TMARSParameters;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload; virtual;

    function ResponseAsJSON: TJSONValue;
    function ResponseAs<T{$IFNDEF FPC}: record{$ENDIF}>: T;
    function ResponseAsArray<T{$IFNDEF FPC}: record{$ENDIF}>: TArray<T>;
    procedure CloneStatus(const ASource: TMARSClientCustomResource); override;
  published
    // the resource owns its parameters: setting the property, or passing them to POST, PUT and
    // POSTAsync, copies the values (the caller keeps and frees its own object)
    property FormUrlEncoded: TMARSParameters read FFormUrlEncoded write SetFormUrlEncoded;
    property Response: TMemoryStream read FResponse;
    property ResponseAsString;
  end;

const
  FORM_URL_ENCODED_SEPARATOR = '-';

implementation

uses
  MARS.Core.MediaType
;

{ TMARSClientResourceFormUrlEncoded }

procedure TMARSClientResourceFormUrlEncoded.AfterPOST(const AContent: TStream);
begin
  inherited;
  AContent.Position := 0;
  FResponse.Size := 0; // clear
  FResponse.CopyFrom(AContent, 0);
end;

procedure TMARSClientResourceFormUrlEncoded.AfterPUT(const AContent: TStream);
begin
  inherited;
  AContent.Position := 0;
  FResponse.Size := 0; // clear
  FResponse.CopyFrom(AContent, 0);
end;

procedure TMARSClientResourceFormUrlEncoded.AssignTo(Dest: TPersistent);
begin
  inherited;
  // a copy of the values: the destination owns (and frees) its own (#98)
  if Dest is TMARSClientResourceFormUrlEncoded then
    TMARSClientResourceFormUrlEncoded(Dest).FFormUrlEncoded.CopyFrom(FFormUrlEncoded);
end;

procedure TMARSClientResourceFormUrlEncoded.CloneStatus(
  const ASource: TMARSClientCustomResource);
var
  LSource: TMARSClientResourceFormUrlEncoded;
begin
  inherited;
  LSource := ASource as TMARSClientResourceFormUrlEncoded;
  if Assigned(LSource) then
  begin
    Response.Size := 0; // empty
    Response.CopyFrom(LSource.Response, 0);
  end;
end;

constructor TMARSClientResourceFormUrlEncoded.Create(AOwner: TComponent);
begin
  inherited;
  FFormUrlEncoded := TMARSParameters.Create('keys');
  FResponse := TMemoryStream.Create;
  SpecificContentType := TMediaType.APPLICATION_FORM_URLENCODED_TYPE;
end;

destructor TMARSClientResourceFormUrlEncoded.Destroy;
begin
  FResponse.Free;
  FFormUrlEncoded.Free;
  inherited;
end;

function TMARSClientResourceFormUrlEncoded.GetResponseAsString: string;
begin
  Result := StreamToString(FResponse);
end;

procedure TMARSClientResourceFormUrlEncoded.POST(const AFormUrlEncoded: TMARSParameters;
  const ABeforeExecute: TProc<TMemoryStream>; const AAfterExecute: TMARSClientResponseProc;
  const AOnException: TMARSClientExecptionProc);
begin
  SetFormUrlEncoded(AFormUrlEncoded);
  POST(ABeforeExecute, AAfterExecute, AOnException);
end;

procedure TMARSClientResourceFormUrlEncoded.POSTAsync(const AFormUrlEncoded: TMARSParameters;
  const ABeforeExecute: TProc<TMemoryStream>; const ACompletionHandler: TProc<TMARSClientCustomResource>;
  const AOnException: TMARSClientExecptionProc; const ASynchronize: Boolean);
begin
  SetFormUrlEncoded(AFormUrlEncoded);
  inherited POSTAsync(ABeforeExecute, ACompletionHandler, AOnException, ASynchronize);
end;

procedure TMARSClientResourceFormUrlEncoded.PUT(const AFormUrlEncoded: TMARSParameters;
  const ABeforeExecute: TProc<TMemoryStream>; const AAfterExecute: TMARSClientResponseProc;
  const AOnException: TMARSClientExecptionProc);
begin
  SetFormUrlEncoded(AFormUrlEncoded);
  PUT(ABeforeExecute, AAfterExecute, AOnException);
end;

procedure TMARSClientResourceFormUrlEncoded.SetFormUrlEncoded(const AValue: TMARSParameters);
begin
  // a copy of the values: the resource frees its own object, the caller its own (#98)
  if AValue = FFormUrlEncoded then
    Exit;
  if Assigned(AValue) then
    FFormUrlEncoded.CopyFrom(AValue)
  else
    FFormUrlEncoded.Clear;
end;

function TMARSClientResourceFormUrlEncoded.ResponseAs<T>: T;
var
  LJSON: TJSONValue;
begin
  LJSON :=  ResponseAsJSON;
  try
    Result := (LJSON as TJSONObject).ToRecord<T>;
  finally
    LJSON.Free;
  end;
end;

function TMARSClientResourceFormUrlEncoded.ResponseAsArray<T>: TArray<T>;
var
  LJSON: TJSONValue;
begin
  LJSON := ResponseAsJSON;
  try
    Result := (LJSON as TJSONArray).ToArrayOfRecord<T>;
  finally
    LJSON.Free;
  end;
end;

function TMARSClientResourceFormUrlEncoded.ResponseAsJSON: TJSONValue;
begin
  Result := StreamToJSONValue(Response);
end;

procedure TMARSClientResourceFormUrlEncoded.PUT(const ABeforeExecute: TProc<TMemoryStream>;
  const AAfterExecute: TMARSClientResponseProc; const AOnException: TMARSClientExecptionProc);
var
  LHandlerError: TObject;
  LResponseStream: TMemoryStream;
begin
  LHandlerError := nil;
  // inherited (!)

  try
    BeforePUT(nil);

    if Assigned(ABeforeExecute) then
      ABeforeExecute(nil);

    LResponseStream := TMemoryStream.Create;
    try
      Client.Put(URL, FFormUrlEncoded, LResponseStream, AuthToken, Accept, ContentType);

      AfterPUT(LResponseStream);

      LHandlerError := RunSuccessHandler(AAfterExecute, LResponseStream);
    finally
      LResponseStream.Free;
    end;
  except
    on E:Exception do
    begin
      if Assigned(AOnException) then
        AOnException(E)
      else
        DoError(E, TMARSHttpVerb.Put, AAfterExecute);
    end;
  end;
  // the success handler's exception: the caller's, not a failed request (#384)
  if Assigned(LHandlerError) then
    raise LHandlerError;
end;

procedure TMARSClientResourceFormUrlEncoded.POST(const ABeforeExecute: TProc<TMemoryStream>;
  const AAfterExecute: TMARSClientResponseProc; const AOnException: TMARSClientExecptionProc);
var
  LHandlerError: TObject;
  LResponseStream: TMemoryStream;
begin
  LHandlerError := nil;
  // inherited (!)

  try
    BeforePOST(nil);

    if Assigned(ABeforeExecute) then
      ABeforeExecute(nil);

    LResponseStream := TMemoryStream.Create;
    try
      Client.Post(URL, FFormUrlEncoded, LResponseStream, AuthToken, Accept, ContentType);

      AfterPOST(LResponseStream);

      LHandlerError := RunSuccessHandler(AAfterExecute, LResponseStream);
    finally
      LResponseStream.Free;
    end;
  except
    on E:Exception do
    begin
      if Assigned(AOnException) then
        AOnException(E)
      else
        DoError(E, TMARSHttpVerb.Post, AAfterExecute);
    end;
  end;
  // the success handler's exception: the caller's, not a failed request (#384)
  if Assigned(LHandlerError) then
    raise LHandlerError;
end;

end.
