(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Client.Resource.JSON;

{$I MARS.inc}

interface

uses
  {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}System.SysUtils, System.Classes{$IFNDEF FPC}, REST.Client{$ENDIF}, System.Generics.Collections
  , MARS.Core.JSON, MARS.Client.Utils
  , MARS.Client.Resource, MARS.Client.CustomResource
  , MARS.Client.Client
  ;

type
  TMARSClientResourceJSON = class;

  // the body of the <R> methods: the record (or the array of records) as JSON, then ABeforeExecute. A method of a generic
  // class, not a closure in a generic method, which FPC cannot specialize from another unit
  TMARSClientJSONRecordWriter<R> = class
  public
    class function Writer(const ARecord: R; const ABeforeExecute: TProc<TMemoryStream>): TProc<TMemoryStream>;
    class function ArrayWriter(const AArrayOfRecord: TArray<R>; const ABeforeExecute: TProc<TMemoryStream>): TProc<TMemoryStream>;
  end;


{$REGION 'Fluent scaffolding'}
  // A namespace for sync fluent calls to a JSON resource.
  // Keeps a short-lived reference to the resource and exposes endpoints
  // to start sync fluent calls.
  TMARSClientResourceJSONSync = record
  private
    FResource: TMARSClientResourceJSON;
    // POST or PUT of what ABody writes, then the BeforeExecute of the call. The <R> methods only give the body: a
    // closure in a generic method is not specialized by FPC from another unit
    function Send(const AIsPUT: Boolean; const ABody: TProc<TMemoryStream>): IMARSClientSyncParams;
  public
    function POST(const AJSONValue: TJSONValue): IMARSClientSyncParams; overload;
    function POST<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R): IMARSClientSyncParams; overload;
    function POST<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>): IMARSClientSyncParams; overload;
    function PUT(const AJSONValue: TJSONValue): IMARSClientSyncParams; overload;
    function PUT<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R): IMARSClientSyncParams; overload;
    function PUT<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>): IMARSClientSyncParams; overload;
  end;

  // A namespace for async fluent calls to a JSON resource.
  // Keeps a short-lived reference to the resource and exposes endpoints
  // to start async fluent calls.
  TMARSClientResourceJSONAsync = record
  private
    FResource: TMARSClientResourceJSON;
    // as TMARSClientResourceJSONSync.Send
    function Send(const AIsPUT: Boolean; const ABody: TProc<TMemoryStream>): IMARSClientAsyncParams;
  public
    function POST(const AJSONValue: TJSONValue): IMARSClientAsyncParams; overload;
    function POST<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R): IMARSClientAsyncParams; overload;
    function POST<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>): IMARSClientAsyncParams; overload;
    function PUT(const AJSONValue: TJSONValue): IMARSClientAsyncParams; overload;
    function PUT<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R): IMARSClientAsyncParams; overload;
    function PUT<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>): IMARSClientAsyncParams; overload;
    function GET(): IMARSClientAsyncParams; overload;
  end;
{$ENDREGION}

  [ComponentPlatformsAttribute(pidAllPlatforms)]
  TMARSClientResourceJSON = class(TMARSClientResource{$IFNDEF FPC}, IRESTResponseJSON{$ENDIF}) // FPC: no REST.Client (LiveBindings)
  private
    FResponse: TJSONValue;
    FNotifyList: TList<TNotifyEvent>;
    function _GetAsync: TMARSClientResourceJSONAsync;
    function _GetSync: TMARSClientResourceJSONSync;
  protected
    procedure AfterGET(const AContent: TStream); override;
    procedure AfterPATCH(const AContent: TStream); override;
    procedure AfterQUERY(const AContent: TStream); override;
    procedure AfterPOST(const AContent: TStream); override;
    procedure AfterPUT(const AContent: TStream); override;
    procedure AfterDELETE(const AContent: TStream); override;
    procedure AssignTo(Dest: TPersistent); override;
    function GetResponseAsString: string; override;
    function GetResponseAsJSON: string; virtual;
    procedure RefreshResponse(const AContent: TStream); overload; virtual;
    procedure RefreshResponse(const AContent: TJSONValue); overload; virtual;
  public
    // IRESTResponseJSON interface ---------------------------------------------
    procedure AddJSONChangedEvent(const ANotify: TNotifyEvent);
    procedure RemoveJSONChangedEvent(const ANotify: TNotifyEvent);
    procedure GetJSONResponse(out AJSONValue: TJSONValue;
      out AHasOwner: Boolean);
    function HasJSONResponse: Boolean;
    function HasResponseContent: Boolean;
    // -------------------------------------------------------------------------

    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    // Endpoint for fluent sync calls.
    property Sync: TMARSClientResourceJSONSync read _GetSync;
    // Endpoint for fluent async calls.
    property Async: TMARSClientResourceJSONAsync read _GetAsync;

    procedure POST(const AJSONValue: TJSONValue;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload;

    // Don't swap the following two declarations as the latter hides the former
    // for the fluent calls.
    procedure POST<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload;

    procedure POST<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload;

    procedure POSTAsync(const AJSONValue: TJSONValue;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
      const AOnException: TMARSClientExecptionProc = nil;
      const ASynchronize: Boolean = True); overload;

    // Don't swap the following two declarations as the latter hides the former
    // for the fluent calls.
    procedure POSTAsync<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
      const AOnException: TMARSClientExecptionProc = nil;
      const ASynchronize: Boolean = True); overload;

    procedure POSTAsync<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
      const AOnException: TMARSClientExecptionProc = nil;
      const ASynchronize: Boolean = True); overload;

    procedure PUT(const AJSONValue: TJSONValue;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload;

    procedure PUT<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload;

    procedure PUT<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload;

    procedure PUTAsync(const AJSONValue: TJSONValue;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
      const AOnException: TMARSClientExecptionProc = nil;
      const ASynchronize: Boolean = True); overload;

    // Don't swap the following two declarations as the latter hides the former
    // for the fluent calls.
    procedure PUTAsync<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
      const AOnException: TMARSClientExecptionProc = nil;
      const ASynchronize: Boolean = True); overload;

    procedure PUTAsync<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
      const AOnException: TMARSClientExecptionProc = nil;
      const ASynchronize: Boolean = True); overload;

    function ResponseAs<T{$IFNDEF FPC}: record{$ENDIF}>: T;
    function ResponseAsArray<T{$IFNDEF FPC}: record{$ENDIF}>: TArray<T>;
    procedure CloneStatus(const ASource: TMARSClientCustomResource); override;
  published
    property Response: TJSONValue read FResponse write FResponse;
    property ResponseAsString;
    property ResponseAsJSON: string read GetResponseAsJSON;
  end;

implementation

uses
  System.JSON
, MARS.Core.Utils, MARS.Core.MediaType
;

class function TMARSClientJSONRecordWriter<R>.Writer(const ARecord: R;
  const ABeforeExecute: TProc<TMemoryStream>): TProc<TMemoryStream>;
begin
  Result :=
    procedure (AContent: TMemoryStream)
    var
      LJSONValue: TJSONValue;
    begin
      LJSONValue := TJSONObject.RecordToJSON<R>(ARecord);
      try
        JSONValueToStream(LJSONValue, AContent);
      finally
        LJSONValue.Free;
      end;
      AContent.Position := 0;
      if Assigned(ABeforeExecute) then
        ABeforeExecute(AContent);
    end;
end;

class function TMARSClientJSONRecordWriter<R>.ArrayWriter(const AArrayOfRecord: TArray<R>;
  const ABeforeExecute: TProc<TMemoryStream>): TProc<TMemoryStream>;
begin
  Result :=
    procedure (AContent: TMemoryStream)
    begin
      // streamed, one record at a time (large arrays would exhaust memory on 32 bit targets otherwise)
      TJSONArray.ArrayOfRecordToStream<R>(AArrayOfRecord, AContent);
      AContent.Position := 0;
      if Assigned(ABeforeExecute) then
        ABeforeExecute(AContent);
    end;
end;

{ TMARSClientResourceJSON }

procedure TMARSClientResourceJSON.AddJSONChangedEvent(
  const ANotify: TNotifyEvent);
begin
  if not FNotifyList.Contains(ANotify) then
    FNotifyList.Add(ANotify);
end;

procedure TMARSClientResourceJSON.AfterDELETE(const AContent: TStream);
begin
  inherited;
  RefreshResponse(AContent);
end;

procedure TMARSClientResourceJSON.AfterGET(const AContent: TStream);
begin
  inherited;
  RefreshResponse(AContent);
end;

procedure TMARSClientResourceJSON.AfterPATCH(const AContent: TStream);
begin
  inherited;
  RefreshResponse(AContent);
end;

procedure TMARSClientResourceJSON.AfterQUERY(const AContent: TStream);
begin
  inherited;
  RefreshResponse(AContent);
end;

procedure TMARSClientResourceJSON.AfterPOST(const AContent: TStream);
begin
  inherited;
  RefreshResponse(AContent);
end;

procedure TMARSClientResourceJSON.AfterPUT(const AContent: TStream);
begin
  inherited;
  RefreshResponse(AContent);
end;

procedure TMARSClientResourceJSON.AssignTo(Dest: TPersistent);
var
  LDest: TMARSClientResourceJSON;
  LNotifyEvent: TNotifyEvent;
begin
  inherited AssignTo(Dest);
  LDest := Dest as TMARSClientResourceJSON;
  if Assigned(LDest) then
  begin
    // a copy of the response: each resource frees its own (it was shared, #98); set before the
    // subscribers are copied, not to notify them of the destination
    LDest.FNotifyList.Clear;
    if Assigned(FResponse) then
      LDest.RefreshResponse(FResponse.Clone as TJSONValue)
    else
      LDest.RefreshResponse(TJSONValue(nil));

    for LNotifyEvent in FNotifyList do
      LDest.FNotifyList.Add(LNotifyEvent);
  end;
end;

procedure TMARSClientResourceJSON.CloneStatus(
  const ASource: TMARSClientCustomResource);
var
  LSource: TMARSClientResourceJSON;
var
  LPrevious: TJSONValue;
begin
  inherited;
  LSource := ASource as TMARSClientResourceJSON;
  if Assigned(LSource) then
  begin
    if Assigned(LSource.Response) then
    begin
      // the previous response freed, as RefreshResponse does (it leaked, #98); the subscribers
      // are not notified here: this runs in the thread of the asynchronous call
      LPrevious := FResponse;
      FResponse := LSource.Response.Clone as TJSONValue;
      FResponse.Owned := False;
      LPrevious.Free;
    end
    else
      RefreshResponse(TJSONValue(nil));
  end;
end;


constructor TMARSClientResourceJSON.Create(AOwner: TComponent);
begin
  inherited;
  FResponse := nil;
  SpecificAccept := TMediaType.APPLICATION_JSON;
  SpecificContentType := TMediaType.APPLICATION_JSON;
  FNotifyList := TList<TNotifyEvent>.Create;
end;

destructor TMARSClientResourceJSON.Destroy;
begin
  FreeAndNil(FResponse);
  FreeAndNil(FNotifyList);
  inherited;
end;

function TMARSClientResourceJSON._GetAsync: TMARSClientResourceJSONAsync;
begin
  Result.FResource := Self;
end;

procedure TMARSClientResourceJSON.GetJSONResponse(out AJSONValue: TJSONValue;
  out AHasOwner: Boolean);
begin
  AJSONValue := FResponse;
  AHasOwner := True;
end;

function TMARSClientResourceJSON.GetResponseAsJSON: string;
begin
  Result := '';
  if Assigned(FResponse) then
    Result := FResponse.ToJSON;
end;

function TMARSClientResourceJSON.GetResponseAsString: string;
begin
  Result := '';
  if Assigned(FResponse) then
    Result := FResponse.ToString;
end;

function TMARSClientResourceJSON._GetSync: TMARSClientResourceJSONSync;
begin
  Result.FResource := Self;
end;

function TMARSClientResourceJSON.HasJSONResponse: Boolean;
begin
  Result := Assigned(FResponse);
end;

function TMARSClientResourceJSON.HasResponseContent: Boolean;
begin
  Result := Assigned(FResponse);
end;

procedure TMARSClientResourceJSON.POST(const AJSONValue: TJSONValue;
  const ABeforeExecute: TProc<TMemoryStream> = nil;
  const AAfterExecute: TMARSClientResponseProc = nil;
  const AOnException: TMARSClientExecptionProc = nil);
begin
  POST(
    procedure (AContent: TMemoryStream)
    begin
      JSONValueToStream(AJSONValue, AContent);
      AContent.Position := 0;
      if Assigned(ABeforeExecute) then
        ABeforeExecute(AContent);
    end
  , AAfterExecute
  , AOnException
  );
end;

procedure TMARSClientResourceJSON.POST<R>(const ARecord: R;
  const ABeforeExecute: TProc<TMemoryStream> = nil;
  const AAfterExecute: TMARSClientResponseProc = nil;
  const AOnException: TMARSClientExecptionProc = nil);
begin
  POST(
    TMARSClientJSONRecordWriter<R>.Writer(ARecord, ABeforeExecute)
  , AAfterExecute
  , AOnException
  );
end;

procedure TMARSClientResourceJSON.POST<R>(const AArrayOfRecord: TArray<R>;
  const ABeforeExecute: TProc<TMemoryStream> = nil;
  const AAfterExecute: TMARSClientResponseProc = nil;
  const AOnException: TMARSClientExecptionProc = nil);
begin
  POST(
    TMARSClientJSONRecordWriter<R>.ArrayWriter(AArrayOfRecord, ABeforeExecute)
  , AAfterExecute
  , AOnException
  );
end;

procedure TMARSClientResourceJSON.POSTAsync(const AJSONValue: TJSONValue;
  const ABeforeExecute: TProc<TMemoryStream> = nil;
  const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
  const AOnException: TMARSClientExecptionProc = nil;
  const ASynchronize: Boolean = True);
begin
  POSTAsync(
    procedure (AContent: TMemoryStream)
    begin
      JSONValueToStream(AJSONValue, AContent);
      AContent.Position := 0;
      if Assigned(ABeforeExecute) then
        ABeforeExecute(AContent);
    end
  , ACompletionHandler
  , AOnException
  , ASynchronize
  );
end;

procedure TMARSClientResourceJSON.POSTAsync<R>(const AArrayOfRecord: TArray<R>;
  const ABeforeExecute: TProc<TMemoryStream>;
  const ACompletionHandler: TProc<TMARSClientCustomResource>;
  const AOnException: TMARSClientExecptionProc; const ASynchronize: Boolean);
begin
  POSTAsync(
    TMARSClientJSONRecordWriter<R>.ArrayWriter(AArrayOfRecord, ABeforeExecute)
  , ACompletionHandler
  , AOnException
  , ASynchronize
  );
end;

procedure TMARSClientResourceJSON.POSTAsync<R>(const ARecord: R;
  const ABeforeExecute: TProc<TMemoryStream>;
  const ACompletionHandler: TProc<TMARSClientCustomResource>;
  const AOnException: TMARSClientExecptionProc; const ASynchronize: Boolean);
begin
  POSTAsync(
    TMARSClientJSONRecordWriter<R>.Writer(ARecord, ABeforeExecute)
  , ACompletionHandler
  , AOnException
  , ASynchronize
  );
end;

procedure TMARSClientResourceJSON.PUT(const AJSONValue: TJSONValue;
  const ABeforeExecute: TProc<TMemoryStream>;
  const AAfterExecute: TMARSClientResponseProc;
  const AOnException: TMARSClientExecptionProc);
begin
  PUT(
    procedure (AContent: TMemoryStream)
    begin
      JSONValueToStream(AJSONValue, AContent);
      AContent.Position := 0;
      if Assigned(ABeforeExecute) then
        ABeforeExecute(AContent);
    end
  , AAfterExecute
  , AOnException
  );
end;

procedure TMARSClientResourceJSON.PUT<R>(const ARecord: R;
  const ABeforeExecute: TProc<TMemoryStream>;
  const AAfterExecute: TMARSClientResponseProc;
  const AOnException: TMARSClientExecptionProc);
begin
  PUT(
    TMARSClientJSONRecordWriter<R>.Writer(ARecord, ABeforeExecute)
  , AAfterExecute
  , AOnException
  );
end;

procedure TMARSClientResourceJSON.PUT<R>(const AArrayOfRecord: TArray<R>;
  const ABeforeExecute: TProc<TMemoryStream>;
  const AAfterExecute: TMARSClientResponseProc;
  const AOnException: TMARSClientExecptionProc);
begin
  PUT(
    TMARSClientJSONRecordWriter<R>.ArrayWriter(AArrayOfRecord, ABeforeExecute)
  , AAfterExecute
  , AOnException
  );
end;

procedure TMARSClientResourceJSON.PUTAsync(const AJSONValue: TJSONValue;
  const ABeforeExecute: TProc<TMemoryStream>;
  const ACompletionHandler: TProc<TMARSClientCustomResource>;
  const AOnException: TMARSClientExecptionProc; const ASynchronize: Boolean);
begin
  PUTAsync(
    procedure (AContent: TMemoryStream)
    begin
      JSONValueToStream(AJSONValue, AContent);
      AContent.Position := 0;
      if Assigned(ABeforeExecute) then
        ABeforeExecute(AContent);
    end
  , ACompletionHandler
  , AOnException
  , ASynchronize
  );
end;

procedure TMARSClientResourceJSON.PUTAsync<R>(const ARecord: R;
  const ABeforeExecute: TProc<TMemoryStream>;
  const ACompletionHandler: TProc<TMARSClientCustomResource>;
  const AOnException: TMARSClientExecptionProc; const ASynchronize: Boolean);
begin
  PUTAsync(
    TMARSClientJSONRecordWriter<R>.Writer(ARecord, ABeforeExecute)
  , ACompletionHandler
  , AOnException
  , ASynchronize
  );
end;

procedure TMARSClientResourceJSON.PUTAsync<R>(const AArrayOfRecord: TArray<R>;
  const ABeforeExecute: TProc<TMemoryStream>;
  const ACompletionHandler: TProc<TMARSClientCustomResource>;
  const AOnException: TMARSClientExecptionProc; const ASynchronize: Boolean);
begin
  PUTAsync(
    TMARSClientJSONRecordWriter<R>.ArrayWriter(AArrayOfRecord, ABeforeExecute)
  , ACompletionHandler
  , AOnException
  , ASynchronize
  );
end;

procedure TMARSClientResourceJSON.RefreshResponse(const AContent: TStream);
begin
  RefreshResponse(StreamToJSONValue(AContent));
end;

procedure TMARSClientResourceJSON.RefreshResponse(const AContent: TJSONValue);
var
  LSubscriber: TNotifyEvent;
begin
  FreeAndNil(FResponse);
  if Assigned(AContent) then
  begin
    FResponse := AContent;
    FResponse.Owned := False;
  end;

  for LSubscriber in FNotifyList do
    LSubscriber(Self);
end;

procedure TMARSClientResourceJSON.RemoveJSONChangedEvent(
  const ANotify: TNotifyEvent);
var
  LIndex: Integer;
begin
  LIndex := FNotifyList.IndexOf(ANotify);
  if LIndex <> -1 then
    FNotifyList.Delete(LIndex);
end;

function TMARSClientResourceJSON.ResponseAs<T>: T;
begin
  Result := (Response as TJSONObject).ToRecord<T>;
end;

function TMARSClientResourceJSON.ResponseAsArray<T>: TArray<T>;
begin
  Result := [];
  if Response is TJSONArray then
    Result := TJSONArray(Response).ToArrayOfRecord<T>
  else if Response is TJSONObject then
    Result := [TJSONObject(Response).ToRecord<T>];
end;

{$REGION 'Fluent scaffolding implementation'}
// AJSONValue as the body (the caller keeps it)
function JSONValueWriter(const AJSONValue: TJSONValue): TProc<TMemoryStream>;
begin
  Result :=
    procedure (AContent: TMemoryStream)
    begin
      JSONValueToStream(AJSONValue, AContent);
      AContent.Position := 0;
    end;
end;

// the body, then the BeforeExecute of the fluent call
function WithBeforeExecute(const ABody, ABeforeExecute: TProc<TMemoryStream>): TProc<TMemoryStream>;
begin
  Result :=
    procedure (AContent: TMemoryStream)
    begin
      ABody(AContent);
      if Assigned(ABeforeExecute) then
        ABeforeExecute(AContent);
    end;
end;

{ TMARSClientResourceJSONAsync }

function TMARSClientResourceJSONAsync.Send(const AIsPUT: Boolean;
  const ABody: TProc<TMemoryStream>): IMARSClientAsyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := TMARSClientAsyncParams.Create(
    procedure (AParams: TMARSClientAsyncParams)
    begin
      if AIsPUT then
        LResource.PUTAsync(WithBeforeExecute(ABody, AParams.BeforeExecuteHandler),
          AParams.OnCompletionHandler, AParams.OnExceptionHandler, AParams.Synchronize)
      else
        LResource.POSTAsync(WithBeforeExecute(ABody, AParams.BeforeExecuteHandler),
          AParams.OnCompletionHandler, AParams.OnExceptionHandler, AParams.Synchronize);
    end);
end;

function TMARSClientResourceJSONAsync.GET: IMARSClientAsyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := TMARSClientAsyncParams.Create(
    procedure (AParams: TMARSClientAsyncParams)
    begin
      LResource.GETAsync(AParams.BeforeExecuteHandler,
        AParams.OnCompletionHandler, AParams.OnExceptionHandler, AParams.Synchronize);
    end);
end;

function TMARSClientResourceJSONAsync.POST(const AJSONValue: TJSONValue): IMARSClientAsyncParams;
begin
  Result := Send(False, JSONValueWriter(AJSONValue));
end;

function TMARSClientResourceJSONAsync.POST<R>(const ARecord: R): IMARSClientAsyncParams;
begin
  Result := Send(False, TMARSClientJSONRecordWriter<R>.Writer(ARecord, nil));
end;

function TMARSClientResourceJSONAsync.POST<R>(const AArrayOfRecord: TArray<R>): IMARSClientAsyncParams;
begin
  Result := Send(False, TMARSClientJSONRecordWriter<R>.ArrayWriter(AArrayOfRecord, nil));
end;

function TMARSClientResourceJSONAsync.PUT(const AJSONValue: TJSONValue): IMARSClientAsyncParams;
begin
  Result := Send(True, JSONValueWriter(AJSONValue));
end;

function TMARSClientResourceJSONAsync.PUT<R>(const ARecord: R): IMARSClientAsyncParams;
begin
  Result := Send(True, TMARSClientJSONRecordWriter<R>.Writer(ARecord, nil));
end;

function TMARSClientResourceJSONAsync.PUT<R>(const AArrayOfRecord: TArray<R>): IMARSClientAsyncParams;
begin
  Result := Send(True, TMARSClientJSONRecordWriter<R>.ArrayWriter(AArrayOfRecord, nil));
end;

{ TMARSClientResourceJSONSync }

function TMARSClientResourceJSONSync.Send(const AIsPUT: Boolean;
  const ABody: TProc<TMemoryStream>): IMARSClientSyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := TMARSClientSyncParams.Create(
    procedure (AParams: TMARSClientSyncParams)
    begin
      if AIsPUT then
        LResource.PUT(WithBeforeExecute(ABody, AParams.BeforeExecuteHandler),
          AParams.AfterExecuteHandler, AParams.OnExceptionHandler)
      else
        LResource.POST(WithBeforeExecute(ABody, AParams.BeforeExecuteHandler),
          AParams.AfterExecuteHandler, AParams.OnExceptionHandler);
    end);
end;

function TMARSClientResourceJSONSync.POST(const AJSONValue: TJSONValue): IMARSClientSyncParams;
begin
  Result := Send(False, JSONValueWriter(AJSONValue));
end;

function TMARSClientResourceJSONSync.POST<R>(const ARecord: R): IMARSClientSyncParams;
begin
  Result := Send(False, TMARSClientJSONRecordWriter<R>.Writer(ARecord, nil));
end;

function TMARSClientResourceJSONSync.POST<R>(const AArrayOfRecord: TArray<R>): IMARSClientSyncParams;
begin
  Result := Send(False, TMARSClientJSONRecordWriter<R>.ArrayWriter(AArrayOfRecord, nil));
end;

function TMARSClientResourceJSONSync.PUT(const AJSONValue: TJSONValue): IMARSClientSyncParams;
begin
  Result := Send(True, JSONValueWriter(AJSONValue));
end;

function TMARSClientResourceJSONSync.PUT<R>(const ARecord: R): IMARSClientSyncParams;
begin
  Result := Send(True, TMARSClientJSONRecordWriter<R>.Writer(ARecord, nil));
end;

function TMARSClientResourceJSONSync.PUT<R>(const AArrayOfRecord: TArray<R>): IMARSClientSyncParams;
begin
  Result := Send(True, TMARSClientJSONRecordWriter<R>.ArrayWriter(AArrayOfRecord, nil));
end;
{$ENDREGION}

end.
