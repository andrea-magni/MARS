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

  // the body of the <R> methods: the record as JSON, then ABeforeExecute. A method of a generic
  // class, not a closure in a generic method, which FPC cannot specialize from another unit
  TMARSClientJSONRecordWriter<R> = class
  public
    class function Writer(const ARecord: R; const ABeforeExecute: TProc<TMemoryStream>): TProc<TMemoryStream>;
  end;


{$REGION 'Fluent scaffolding'}
// shortcut: the fluent calls pass overloaded and generic methods as method references, which FPC cannot
// resolve; unused in MARS, its tests and demos: to port when someone needs them under FPC
{$IFNDEF FPC}

  // A namespace for sync fluent calls to a JSON resource.
  // Keeps a short-lived reference to the resource and exposes endpoints
  // to start sync fluent calls.
  TMARSClientResourceJSONSync = record
  private
    FResource: TMARSClientResourceJSON;
    type
      TResourceMethod<T> = reference to procedure(const AArgument: T;
        const ABeforeExecute: TProc<TMemoryStream> = nil;
        const AAfterExecute: TMARSClientResponseProc = nil;
        const AOnException: TMARSClientExecptionProc = nil);
    // Implements all sync calls except the <R> methods with an array argument
    // as there's no way to disambiguate them from those with a record argument.
    function Call<T>(const AMethod: TResourceMethod<T>;
      const AArgument: T): IMARSClientSyncParams;
  public
    function POST(const AJSONValue: TJSONValue): IMARSClientSyncParams; overload;
    function POST<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R): IMARSClientSyncParams; overload;
{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
    function POST<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>): IMARSClientSyncParams; overload;
{$ENDIF}
    function PUT(const AJSONValue: TJSONValue): IMARSClientSyncParams; overload;
    function PUT<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R): IMARSClientSyncParams; overload;
{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
    function PUT<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>): IMARSClientSyncParams; overload;
{$ENDIF}
  end;

  // A namespace for async fluent calls to a JSON resource.
  // Keeps a short-lived reference to the resource and exposes endpoints
  // to start async fluent calls.
  TMARSClientResourceJSONAsync = record
  private
    FResource: TMARSClientResourceJSON;
    type
      TResourceMethod<T> = reference to procedure(const AArgument: T;
        const ABeforeExecute: TProc<TMemoryStream> = nil;
        const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
        const AOnException: TMARSClientExecptionProc = nil;
        const ASynchronize: Boolean = True);
      TResourceMethodNoArg = reference to procedure(
        const ABeforeExecute: TProc<TMemoryStream> = nil;
        const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
        const AOnException: TMARSClientExecptionProc = nil;
        const ASynchronize: Boolean = True);

    // Implements all async calls except the <R> methods with an array argument
    // as there's no way to disambiguate them from those with a record argument.
    function Call<T>(const AMethod: TResourceMethod<T>;
      const AArgument: T): IMARSClientAsyncParams; overload;
    function CallNoArg(const AMethod: TResourceMethodNoArg): IMARSClientAsyncParams; overload;
  public
    function POST(const AJSONValue: TJSONValue): IMARSClientAsyncParams; overload;
    function POST<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R): IMARSClientAsyncParams; overload;
{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
    function POST<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>): IMARSClientAsyncParams; overload;
{$ENDIF}
    function PUT(const AJSONValue: TJSONValue): IMARSClientAsyncParams; overload;
    function PUT<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R): IMARSClientAsyncParams; overload;
{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
    function PUT<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>): IMARSClientAsyncParams; overload;
{$ENDIF}
    function GET(): IMARSClientAsyncParams; overload;
  end;

{$ENDIF}
{$ENDREGION}

  [ComponentPlatformsAttribute(pidAllPlatforms)]
  TMARSClientResourceJSON = class(TMARSClientResource{$IFNDEF FPC}, IRESTResponseJSON{$ENDIF}) // FPC: no REST.Client (LiveBindings)
  private
    FResponse: TJSONValue;
    FNotifyList: TList<TNotifyEvent>;
{$IFNDEF FPC} // FPC: no fluent calls
    function _GetAsync: TMARSClientResourceJSONAsync;
    function _GetSync: TMARSClientResourceJSONSync;
{$ENDIF}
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

{$IFNDEF FPC} // FPC: no fluent calls
    // Endpoint for fluent sync calls.
    property Sync: TMARSClientResourceJSONSync read _GetSync;
    // Endpoint for fluent async calls.
    property Async: TMARSClientResourceJSONAsync read _GetAsync;
{$ENDIF}

    procedure POST(const AJSONValue: TJSONValue;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload;

    // Don't swap the following two declarations as the latter hides the former
    // for the fluent calls.
{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
    procedure POST<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload;
{$ENDIF}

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
{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
    procedure POSTAsync<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
      const AOnException: TMARSClientExecptionProc = nil;
      const ASynchronize: Boolean = True); overload;
{$ENDIF}

    procedure POSTAsync<R{$IFNDEF FPC}: record{$ENDIF}>(const ARecord: R;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
      const AOnException: TMARSClientExecptionProc = nil;
      const ASynchronize: Boolean = True); overload;

    procedure PUT(const AJSONValue: TJSONValue;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload;

{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
    procedure PUT<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const AAfterExecute: TMARSClientResponseProc = nil;
      const AOnException: TMARSClientExecptionProc = nil); overload;
{$ENDIF}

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
{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
    procedure PUTAsync<R{$IFNDEF FPC}: record{$ENDIF}>(const AArrayOfRecord: TArray<R>;
      const ABeforeExecute: TProc<TMemoryStream> = nil;
      const ACompletionHandler: TProc<TMARSClientCustomResource> = nil;
      const AOnException: TMARSClientExecptionProc = nil;
      const ASynchronize: Boolean = True); overload;
{$ENDIF}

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

{$IFNDEF FPC} // FPC: no fluent calls
function TMARSClientResourceJSON._GetAsync: TMARSClientResourceJSONAsync;
begin
  Result.FResource := Self;
end;
{$ENDIF}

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

{$IFNDEF FPC} // FPC: no fluent calls
function TMARSClientResourceJSON._GetSync: TMARSClientResourceJSONSync;
begin
  Result.FResource := Self;
end;
{$ENDIF}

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

{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
procedure TMARSClientResourceJSON.POST<R>(const AArrayOfRecord: TArray<R>;
  const ABeforeExecute: TProc<TMemoryStream> = nil;
  const AAfterExecute: TMARSClientResponseProc = nil;
  const AOnException: TMARSClientExecptionProc = nil);
begin
  POST(
    procedure (AContent: TMemoryStream)
    begin
      // streamed, one record at a time (large arrays would exhaust memory on 32 bit targets otherwise)
      TJSONArray.ArrayOfRecordToStream<R>(AArrayOfRecord, AContent);
      AContent.Position := 0;
      if Assigned(ABeforeExecute) then
        ABeforeExecute(AContent);
    end
  , AAfterExecute
  , AOnException
  );
end;
{$ENDIF}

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

{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
procedure TMARSClientResourceJSON.POSTAsync<R>(const AArrayOfRecord: TArray<R>;
  const ABeforeExecute: TProc<TMemoryStream>;
  const ACompletionHandler: TProc<TMARSClientCustomResource>;
  const AOnException: TMARSClientExecptionProc; const ASynchronize: Boolean);
begin
  POSTAsync(
    procedure (AContent: TMemoryStream)
    begin
      // streamed, one record at a time (large arrays would exhaust memory on 32 bit targets otherwise)
      TJSONArray.ArrayOfRecordToStream<R>(AArrayOfRecord, AContent);
      AContent.Position := 0;
      if Assigned(ABeforeExecute) then
        ABeforeExecute(AContent);
    end
  , ACompletionHandler
  , AOnException
  , ASynchronize
  );
end;
{$ENDIF}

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

{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
procedure TMARSClientResourceJSON.PUT<R>(const AArrayOfRecord: TArray<R>;
  const ABeforeExecute: TProc<TMemoryStream>;
  const AAfterExecute: TMARSClientResponseProc;
  const AOnException: TMARSClientExecptionProc);
begin
  PUT(
    procedure (AContent: TMemoryStream)
    begin
      // streamed, one record at a time (large arrays would exhaust memory on 32 bit targets otherwise)
      TJSONArray.ArrayOfRecordToStream<R>(AArrayOfRecord, AContent);
      AContent.Position := 0;
      if Assigned(ABeforeExecute) then
        ABeforeExecute(AContent);
    end
  , AAfterExecute
  , AOnException
  );
end;
{$ENDIF}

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

{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
procedure TMARSClientResourceJSON.PUTAsync<R>(const AArrayOfRecord: TArray<R>;
  const ABeforeExecute: TProc<TMemoryStream>;
  const ACompletionHandler: TProc<TMARSClientCustomResource>;
  const AOnException: TMARSClientExecptionProc; const ASynchronize: Boolean);
begin
  PUTAsync(
    procedure (AContent: TMemoryStream)
    begin
      // streamed, one record at a time (large arrays would exhaust memory on 32 bit targets otherwise)
      TJSONArray.ArrayOfRecordToStream<R>(AArrayOfRecord, AContent);
      AContent.Position := 0;
      if Assigned(ABeforeExecute) then
        ABeforeExecute(AContent);
    end
  , ACompletionHandler
  , AOnException
  , ASynchronize
  );
end;
{$ENDIF}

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
{$IFNDEF FPC}
{ TMARSClientResourceJSONAsync }

function TMARSClientResourceJSONAsync.Call<T>(const AMethod: TResourceMethod<T>;
  const AArgument: T): IMARSClientAsyncParams;
begin
  Assert(Assigned(AMethod));

  Result := TMARSClientAsyncParams.Create(
    procedure (AParams: TMARSClientAsyncParams)
    begin
      AMethod(AArgument,
        AParams.BeforeExecuteHandler,
        AParams.OnCompletionHandler,
        AParams.OnExceptionHandler,
        AParams.Synchronize);
    end);
end;

function TMARSClientResourceJSONAsync.CallNoArg(
  const AMethod: TResourceMethodNoArg): IMARSClientAsyncParams;
begin
  Assert(Assigned(AMethod));

  Result := TMARSClientAsyncParams.Create(
    procedure (AParams: TMARSClientAsyncParams)
    begin
      AMethod(
        AParams.BeforeExecuteHandler,
        AParams.OnCompletionHandler,
        AParams.OnExceptionHandler,
        AParams.Synchronize);
    end);
end;

function TMARSClientResourceJSONAsync.GET: IMARSClientAsyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := CallNoArg(LResource.GETAsync);
end;

function TMARSClientResourceJSONAsync.POST(
  const AJSONValue: TJSONValue): IMARSClientAsyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := Call<TJSONValue>(LResource.POSTAsync, AJSONValue);
end;

function TMARSClientResourceJSONAsync.POST<R>(const ARecord: R): IMARSClientAsyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := Call<R>(LResource.POSTAsync<R>, ARecord);
end;

{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
function TMARSClientResourceJSONAsync.POST<R>(
  const AArrayOfRecord: TArray<R>): IMARSClientAsyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := TMARSClientAsyncParams.Create(
    procedure (AParams: TMARSClientAsyncParams)
    begin
      LResource.POSTASync<R>(AArrayOfRecord,
        AParams.BeforeExecuteHandler,
        AParams.OnCompletionHandler,
        AParams.OnExceptionHandler,
        AParams.Synchronize);
    end);
end;
{$ENDIF}

function TMARSClientResourceJSONAsync.PUT(
  const AJSONValue: TJSONValue): IMARSClientAsyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := Call<TJSONValue>(LResource.PUTAsync, AJSONValue);
end;

function TMARSClientResourceJSONAsync.PUT<R>(
  const ARecord: R): IMARSClientAsyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := Call<R>(LResource.PUTAsync<R>, ARecord);
end;

{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
function TMARSClientResourceJSONAsync.PUT<R>(
  const AArrayOfRecord: TArray<R>): IMARSClientAsyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := TMARSClientAsyncParams.Create(
    procedure (AParams: TMARSClientAsyncParams)
    begin
      LResource.PUTASync<R>(AArrayOfRecord,
        AParams.BeforeExecuteHandler,
        AParams.OnCompletionHandler,
        AParams.OnExceptionHandler,
        AParams.Synchronize);
    end);
end;
{$ENDIF}

{ TMARSClientResourceJSONSync }

function TMARSClientResourceJSONSync.Call<T>(const AMethod: TResourceMethod<T>;
  const AArgument: T): IMARSClientSyncParams;
begin
  Assert(Assigned(AMethod));

  Result := TMARSClientSyncParams.Create(
    procedure (AParams: TMARSClientSyncParams)
    begin
      AMethod(AArgument,
        AParams.BeforeExecuteHandler,
        AParams.AfterExecuteHandler,
        AParams.OnExceptionHandler);
    end);
end;

function TMARSClientResourceJSONSync.POST(
  const AJSONValue: TJSONValue): IMARSClientSyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := Call<TJSONValue>(LResource.POST, AJSONValue);
end;

{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
function TMARSClientResourceJSONSync.POST<R>(
  const AArrayOfRecord: TArray<R>): IMARSClientSyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := TMARSClientSyncParams.Create(
    procedure (AParams: TMARSClientSyncParams)
    begin
      LResource.POST<R>(AArrayOfRecord,
        AParams.BeforeExecuteHandler,
        AParams.AfterExecuteHandler,
        AParams.OnExceptionHandler);
    end);
end;
{$ENDIF}

function TMARSClientResourceJSONSync.PUT(
  const AJSONValue: TJSONValue): IMARSClientSyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := Call<TJSONValue>(LResource.PUT, AJSONValue);
end;

function TMARSClientResourceJSONSync.PUT<R>(
  const ARecord: R): IMARSClientSyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := Call<R>(LResource.PUT<R>, ARecord);
end;

{$IFNDEF FPC} // shortcut: FPC cannot tell the overloads for R and TArray<R> apart; the arrays of records wait for a name of their own
function TMARSClientResourceJSONSync.PUT<R>(
  const AArrayOfRecord: TArray<R>): IMARSClientSyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := TMARSClientSyncParams.Create(
    procedure (AParams: TMARSClientSyncParams)
    begin
      LResource.PUT<R>(AArrayOfRecord,
        AParams.BeforeExecuteHandler,
        AParams.AfterExecuteHandler,
        AParams.OnExceptionHandler);
    end);
end;
{$ENDIF}

function TMARSClientResourceJSONSync.POST<R>(
  const ARecord: R): IMARSClientSyncParams;
var
  LResource: TMARSClientResourceJSON;
begin
  Assert(Assigned(FResource));

  LResource := FResource;
  Result := Call<R>(LResource.POST<R>, ARecord);
end;
{$ENDIF}
{$ENDREGION}

end.
