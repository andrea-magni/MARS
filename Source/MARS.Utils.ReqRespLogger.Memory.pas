(*
  Copyright 2025, MARS-Curiosity - REST Library

  Home: https://github.com/andrea-magni/MARS
*)

unit MARS.Utils.ReqRespLogger.Memory;

interface

uses {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}
  System.Classes, System.SysUtils, System.Diagnostics
  , Data.DB
{$IFDEF FPC}
  , Data.BufDataset
{$ELSE}
  , FireDAC.Comp.Client, FireDAC.Stan.Param, FireDAC.Comp.DataSet
  , Web.HttpApp, MARS.http.Server.Indy
{$ENDIF}
  , MARS.Utils.ReqRespLogger.Interfaces
  , System.SyncObjs, System.Rtti
  , MARS.Core.Activation
  , MARS.Core.Activation.Interfaces
  , MARS.Core.RequestAndResponse.Interfaces
;

type
  // the table of the log: FireDAC under Delphi, fcl-db under FPC
  TMARSReqRespMemTable = {$IFDEF FPC}TBufDataset{$ELSE}TFDMemTable{$ENDIF};

  TMARSReqRespLoggerMemory=class(TInterfacedObject, IMARSReqRespLogger)
  private
    FMemory: TMARSReqRespMemTable;
    FCriticalSection: TCriticalSection;
    class var _Instance: TMARSReqRespLoggerMemory;
  public
    constructor Create; virtual;
    destructor Destroy; override;

    // IMARSReqRespLogger
    procedure Clear;
    function GetLogBuffer: TValue;
    procedure LogIncoming(const AR: IMARSActivation);
    procedure LogOutgoing(const AR: IMARSActivation);

    // protected access to FMemory from outside
    procedure ReadMemory(const AProc: TProc<TDataset>);
    function GetMemorySnapshot: TDataset;
  private
    // the oldest records go when there are more than MemoryLogging.MaxRecords (FCriticalSection held)
    procedure Trim(const AR: IMARSActivation);
  public
    const DEFAULT_MAX_RECORDS = 10000;

    class function Instance: TMARSReqRespLoggerMemory;
    class constructor ClassCreate;
    class destructor ClassDestroy;
  end;

{$IFNDEF FPC} // WebBroker (MARS.http.Server.Indy): more about the request and the response
  TMARSWebRequestHelper = class helper for TMARSWebRequest
  public
    procedure ToDataSet(const ADataSet: TDataSet);
  end;

  TMARSWebResponseHelper = class helper for TMARSWebResponse
  public
    procedure ToDataSet(const ADataSet: TDataSet);
  end;
{$ENDIF}


implementation
uses
  MARS.Core.Utils
, MARS.Core.Attributes
, MARS.Rtti.Utils
;

{ TMARSReqRespLoggerMemory }

// Linking this unit registers the hooks, but nothing is retained until the engine
// parameter MemoryLogging.Enabled is True: the buffer keeps whole requests and responses
// (bodies, cookies, claims, login forms) in clear text for the life of the process.
class constructor TMARSReqRespLoggerMemory.ClassCreate;
begin
  TMARSActivation.RegisterBeforeInvoke(
    procedure (const AR: IMARSActivation; out AIsAllowed: Boolean)
    begin
      if not AR.Engine.Parameters.ByName('MemoryLogging.Enabled', False).AsBoolean then
        Exit;

      TMARSReqRespLoggerMemory.Instance.LogIncoming(AR);
    end
  );

  TMARSActivation.RegisterAfterInvoke(
    procedure (const AR: IMARSActivation)
    begin
      if not AR.Engine.Parameters.ByName('MemoryLogging.Enabled', False).AsBoolean then
        Exit;

      TMARSReqRespLoggerMemory.Instance.LogOutgoing(AR);
    end
  );
end;

class destructor TMARSReqRespLoggerMemory.ClassDestroy;
begin
  if Assigned( _Instance ) then
    _Instance.Free;

  _Instance := nil;
end;

procedure TMARSReqRespLoggerMemory.Clear;
begin
  FCriticalSection.Enter;
  try
{$IFDEF FPC} // no EmptyDataSet in TBufDataset
    FMemory.Close;
    FMemory.CreateDataset;
{$ELSE}
    FMemory.EmptyDataSet;
{$ENDIF}
  finally
    FCriticalSection.Leave;
  end;
end;

constructor TMARSReqRespLoggerMemory.Create;
begin
  inherited Create;
  FCriticalSection := TCriticalSection.Create;

  FCriticalSection.Enter;
  try
    FMemory := TMARSReqRespMemTable.Create(nil);
    try
      // FPC has no field class for ftTimeStamp
      FMemory.FieldDefs.Add('TimeStamp', {$IFDEF FPC}ftDateTime{$ELSE}ftTimeStamp{$ENDIF});
      FMemory.FieldDefs.Add('Engine', ftString, 255);
      FMemory.FieldDefs.Add('Application', ftString, 255);
      FMemory.FieldDefs.Add('ActivationID', ftString, 100);
      FMemory.FieldDefs.Add('TokenClaims', ftString, 1024); // 1K
      FMemory.FieldDefs.Add('Kind', ftString, 100);
      FMemory.FieldDefs.Add('Verb', ftString, 100);
      FMemory.FieldDefs.Add('Path', ftString, 2048); // 2K
      FMemory.FieldDefs.Add('StatusCode', ftInteger);
      FMemory.FieldDefs.Add('StatusText', ftString, 200);
      FMemory.FieldDefs.Add('ContentType', ftString, 200);
      FMemory.FieldDefs.Add('ContentSize', ftInteger);
      FMemory.FieldDefs.Add('CookieCount', ftInteger);
      FMemory.FieldDefs.Add('Cookie', ftMemo);
      FMemory.FieldDefs.Add('Content', ftMemo);
      FMemory.FieldDefs.Add('Query', ftMemo);
      FMemory.FieldDefs.Add('RemoteIP', ftString, 100);
      FMemory.FieldDefs.Add('RemoteAddr', ftString, 255);
      FMemory.FieldDefs.Add('RemoteHost', ftString, 255);
      FMemory.FieldDefs.Add('ExecutionTime', ftInteger);
      FMemory.CreateDataSet;
    except
      FreeAndNil(FMemory); // Destroy runs too
      raise;
    end;
  finally
    FCriticalSection.Leave;
  end;
end;

destructor TMARSReqRespLoggerMemory.Destroy;
begin
  FCriticalSection.Enter;
  try
    FMemory.Free;
  finally
    FCriticalSection.Leave;
  end;
  FCriticalSection.Free;
  inherited;
end;

function TMARSReqRespLoggerMemory.GetLogBuffer: TValue;
begin
  Result := TValue.From<TDataSet>(GetMemorySnapshot);
end;

function TMARSReqRespLoggerMemory.GetMemorySnapshot: TDataset;
var
  LSnapshot: TMARSReqRespMemTable;
begin
  LSnapshot := TMARSReqRespMemTable.Create(nil);
  try
    ReadMemory(
      procedure (AMemory: TDataSet)
      begin
{$IFDEF FPC}
        LSnapshot.CopyFromDataset(AMemory);
{$ELSE}
        LSnapShot.Data := (AMemory as TFDMemTable).Data;
{$ENDIF}
      end
    );
    Result := LSnapshot;
  except
    LSnapshot.Free;
    raise;
  end;
end;

class function TMARSReqRespLoggerMemory.Instance: TMARSReqRespLoggerMemory;
begin
  if not Assigned(_Instance) then
    _Instance := TMARSReqRespLoggerMemory.Create;
  Result := _Instance;
end;

// what every server knows of a request and of a response
procedure RequestToDataSet(const ARequest: IMARSRequest; const ADataSet: TDataSet);
var
  LCookie: TMARSCookie;
  LCookies: string;
begin
  ADataSet.FieldByName('Verb').AsString := ARequest.Method;
  ADataSet.FieldByName('Path').AsString := ARequest.RawPath;
  ADataSet.FieldByName('Query').AsString := StringArrayToString(ARequest.QueryFields, sLineBreak);
  ADataSet.FieldByName('RemoteIP').AsString := ARequest.RemoteIP;
  try
    ADataSet.FieldByName('Content').AsString := ARequest.Content;
  except on E: EEncodingError do
    ADataSet.FieldByName('Content').AsString := E.ToString;
  end;
  ADataSet.FieldByName('ContentType').AsString := ARequest.GetHeaderParamValue('Content-Type');
  ADataSet.FieldByName('ContentSize').AsInteger := Length(ARequest.RawContent);
  ADataSet.FieldByName('CookieCount').AsInteger := ARequest.GetCookieParamCount;
  LCookies := '';
  for LCookie in ARequest.Cookies do
    LCookies := LCookies + LCookie.Name + '=' + LCookie.Value + sLineBreak;
  ADataSet.FieldByName('Cookie').AsString := LCookies;
end;

procedure ResponseToDataSet(const AResponse: IMARSResponse; const ADataSet: TDataSet);
var
  LStream: TStream;
begin
  ADataSet.FieldByName('StatusCode').AsInteger := AResponse.StatusCode;
  ADataSet.FieldByName('StatusText').AsString := AResponse.ReasonString;
  ADataSet.FieldByName('ContentType').AsString := AResponse.ContentType;
  ADataSet.FieldByName('ContentSize').AsInteger := AResponse.ContentLength;
  ADataSet.FieldByName('CookieCount').Clear;
  ADataSet.FieldByName('Cookie').Clear;
  LStream := AResponse.ContentStream;
  if Assigned(LStream) then
  begin
    try
      ADataSet.FieldByName('Content').AsString := StreamToString(LStream);
    except on E: EEncodingError do
      ADataSet.FieldByName('Content').AsString := E.ToString;
    end;
    LStream.Position := 0;
  end
  else
    ADataSet.FieldByName('Content').AsString := AResponse.Content;
end;

procedure TMARSReqRespLoggerMemory.Trim(const AR: IMARSActivation);
var
  LMax: Integer;
begin
  LMax := StrToIntDef(AR.Engine.Parameters.ByName('MemoryLogging.MaxRecords', DEFAULT_MAX_RECORDS).ToString
    , DEFAULT_MAX_RECORDS);
  if LMax <= 0 then
    Exit; // no limit
  while FMemory.RecordCount > LMax do
  begin
    FMemory.First;
    FMemory.Delete;
  end;
end;

procedure TMARSReqRespLoggerMemory.LogIncoming(const AR: IMARSActivation);
begin
  // attribute lists: routes (MARS.Core.Routes) have no RTTI resource and method
  if TRttiHelper.IfHasAttribute<NoLogAttribute>(AR.ResourceAttributes, nil) or
     TRttiHelper.IfHasAttribute<NoLogAttribute>(AR.MethodAttributes, nil) then
    Exit;

  FCriticalSection.Enter;
  try
    FMemory.Append;
    try
      FMemory.FieldByName('TimeStamp').AsDateTime := Now;
      FMemory.FieldByName('Engine').AsString := AR.Engine.Name;
      FMemory.FieldByName('Application').AsString := AR.Application.Name;
      FMemory.FieldByName('ActivationID').AsString := AR.Id;
      FMemory.FieldByName('Kind').AsString := 'Incoming';

      if Assigned( AR.Token ) then
        FMemory.FieldByName('TokenClaims').AsString := AR.Token.Claims.ToString;

      // the WebBroker request has more to tell; any other server (DCS) through the interface
      // (the cast to TMARSWebRequest raised there: every request was a 500)
{$IFNDEF FPC}
      if TObject(AR.Request) is TMARSWebRequest then
        TMARSWebRequest(TObject(AR.Request)).ToDataSet(FMemory)
      else
{$ENDIF}
        RequestToDataSet(AR.Request, FMemory);
      FMemory.Post;
      Trim(AR);
    except
      FMemory.Cancel;
      raise;
    end;
  finally
    FCriticalSection.Leave;
  end;
end;

procedure TMARSReqRespLoggerMemory.LogOutgoing(const AR: IMARSActivation);
begin
  // attribute lists: routes (MARS.Core.Routes) have no RTTI resource and method
  if TRttiHelper.IfHasAttribute<NoLogAttribute>(AR.ResourceAttributes, nil) or
     TRttiHelper.IfHasAttribute<NoLogAttribute>(AR.MethodAttributes, nil) then
    Exit;

  FCriticalSection.Enter;
  try
    FMemory.Append;
    try
      FMemory.FieldByName('TimeStamp').AsDateTime := Now;
      FMemory.FieldByName('Engine').AsString := AR.Engine.Name;
      FMemory.FieldByName('Application').AsString := AR.Application.Name;
      FMemory.FieldByName('ActivationID').AsString := AR.Id;
      FMemory.FieldByName('Kind').AsString := 'Outgoing';
      FMemory.FieldByName('ExecutionTime').AsInteger := AR.InvocationTime.ElapsedMilliseconds;

      if Assigned( AR.Token ) then
        FMemory.FieldByName('TokenClaims').AsString := AR.Token.Claims.ToString;

{$IFNDEF FPC}
      if TObject(AR.Response) is TMARSWebResponse then
        TMARSWebResponse(TObject(AR.Response)).ToDataSet(FMemory)
      else
{$ENDIF}
      begin
        RequestToDataSet(AR.Request, FMemory);
        ResponseToDataSet(AR.Response, FMemory);
      end;
      FMemory.Post;
      Trim(AR);
    except
      FMemory.Cancel;
      raise;
    end;
  finally
    FCriticalSection.Leave;
  end;
end;

procedure TMARSReqRespLoggerMemory.ReadMemory(const AProc: TProc<TDataset>);
begin
  FCriticalSection.Enter;
  try
    if Assigned(AProc) then
      AProc(FMemory);
  finally
    FCriticalSection.Leave;
  end;
end;

{$IFNDEF FPC}
{ TWebRequestHelper }

procedure TMARSWebRequestHelper.ToDataSet(const ADataSet: TDataSet);
begin
  ADataSet.FieldByName('Verb').AsString := GetMethod;
  ADataSet.FieldByName('Path').AsString := GetRawPath;
  ADataSet.FieldByName('Query').AsString := StringArrayToString( GetQueryFields, sLineBreak );
  ADataSet.FieldByName('RemoteIP').AsString := GetRemoteIP;
  ADataSet.FieldByName('RemoteAddr').AsString := WebRequest.RemoteAddr;
  ADataSet.FieldByName('RemoteHost').AsString := WebRequest.RemoteHost;

  ADataSet.FieldByName('StatusCode').Clear;
  ADataSet.FieldByName('StatusText').Clear;

  try
    ADataSet.FieldByName('Content').AsString := GetContent;
  except on E: EEncodingError do
    ADataSet.FieldByName('Content').AsString := E.ToString;
  end;

  ADataSet.FieldByName('ContentType').AsString := WebRequest.ContentType;
  ADataSet.FieldByName('ContentSize').AsInteger := WebRequest.ContentLength;
  ADataSet.FieldByName('CookieCount').AsInteger := GetCookieParamCount;
  ADataSet.FieldByName('Cookie').AsString := WebRequest.CookieFields.Text;
end;

{ TWebResponseHelper }

procedure TMARSWebResponseHelper.ToDataSet(const ADataSet: TDataSet);
var
  LCookie: TCookie;
  LCookies: string;
  LCookieIndex: Integer;
  LContentString: string;
  LContentStream: TStream;
begin
  //from request
  ADataSet.FieldByName('Verb').AsString := WebResponse.HTTPRequest.Method;
  ADataSet.FieldByName('Path').AsString := WebResponse.HTTPRequest.RawPathInfo;
  ADataSet.FieldByName('Query').AsString := WebResponse.HTTPRequest.QueryFields.Text;
  ADataSet.FieldByName('RemoteIP').AsString := WebResponse.HTTPRequest.RemoteIP;
  ADataSet.FieldByName('RemoteAddr').AsString := WebResponse.HTTPRequest.RemoteAddr;
  ADataSet.FieldByName('RemoteHost').AsString := WebResponse.HTTPRequest.RemoteHost;

  ADataSet.FieldByName('StatusCode').Clear;
  ADataSet.FieldByName('StatusText').Clear;

  //response
  LContentString := '';
  LContentStream := GetContentStream;
  if Assigned(LContentStream) then
  begin
    ADataSet.FieldByName('ContentSize').AsInteger := GetContentLength;

    try
      LContentString := StreamToString(LContentStream);
    except on E:EEncodingError do
      LContentString := E.ToString;
    end;
    LContentStream.Position := 0;

    ADataSet.FieldByName('Content').AsString := LContentString;
  end;

  ADataSet.FieldByName('StatusCode').AsInteger := GetStatusCode;
  ADataSet.FieldByName('StatusText').AsString := WebResponse.ReasonString;
  ADataSet.FieldByName('ContentType').AsString := GetContentType;

  ADataSet.FieldByName('CookieCount').AsInteger := WebResponse.Cookies.Count;

  LCookies := '';
  for LCookieIndex := 0 to WebResponse.Cookies.Count-1 do
  begin
    LCookie := WebResponse.Cookies.Items[LCookieIndex];
    LCookies := LCookie.Name + '=' + LCookie.Value + sLineBreak;
  end;
  ADataSet.FieldByName('Cookie').AsString := LCookies;
end;
{$ENDIF}

end.
