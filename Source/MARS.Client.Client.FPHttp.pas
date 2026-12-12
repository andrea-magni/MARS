(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Client.Client.FPHttp;

// A MARS client on TFPHTTPClient (fcl-web) of Free Pascal: the counterpart of TMARSHttpClient
// (System.Net) under FPC. HTTPS goes through OpenSSL 1.1 or 3 of the system (System.Net.Opensslsockets),
// where the Indy client needs OpenSSL 1.0.2.

{$I MARS.inc}

{$IFNDEF FPC}
  {$MESSAGE ERROR 'MARS.Client.Client.FPHttp is for Free Pascal: with Delphi use TMARSHttpClient (MARS.Client.Client.Http)'}
{$ENDIF}

interface

uses MARS.FPC.Compat,
  System.SysUtils, System.Classes, System.IOUtils
, FpWeb.Http.Client, FpWeb.Http.Defs, System.Net.Opensslsockets
, MARS.Core.Utils, MARS.Client.Utils, MARS.Client.Client, MARS.Utils.Parameters, MARS.Client.Log
;

type
  TMARSFPHttpClient = class(TMARSCustomClient)
  private
    FHttpClient: TFPHTTPClient;
    FLastResponseContent: TStream; // the stream the last response went to (an error body, for the exception)
    procedure SetRequestHeader(const AName, AValue: string);
    procedure KeepResponseCookies;
    // the request: verb, body (nil for none), response; raises EMARSClientHttpException for a status not 2xx
    procedure Execute(const AVerb: TMARSHttpVerb; const AMethod, AURL: string; const AContent, AResponse: TStream;
      const AAccept, AContentType: string; const ALogBody: TMARSClientLogBody);
    function MultipartFormData(const AFormData: TArray<TFormParam>; out AContentType: string): TBytesStream;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    function GetConnectTimeout: Integer; override;
    function GetReadTimeout: Integer; override;
    procedure SetConnectTimeout(const Value: Integer); override;
    procedure SetReadTimeout(const Value: Integer); override;
    procedure EndorseAuthorization; override;
    procedure ApplyProxyConfig; override;
    procedure CheckLastCmdSuccess; virtual;
    procedure GetLogResponseInfo(const AException: Exception; var AEntry: TMARSClientLogEntry;
      var AErrorBody: TBytes); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure ApplyCustomHeaders(const AHeaders: TStrings); override;

    procedure Delete(const AURL: string; AContent, AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Get(const AURL: string; AResponseContent: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Patch(const AURL: string; AContent, AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Query(const AURL: string; AContent, AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Post(const AURL: string; AContent, AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Post(const AURL: string; const AFormData: TArray<TFormParam>; const AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Post(const AURL: string; const AFormUrlEncoded: TMARSParameters; const AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Put(const AURL: string; AContent, AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Put(const AURL: string; const AFormData: TArray<TFormParam>; const AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Put(const AURL: string; const AFormUrlEncoded: TMARSParameters; const AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;

    function LastCmdSuccess: Boolean; override;
    function ResponseStatusCode: Integer; override;
    function ResponseText: string; override;
  published
    property HttpClient: TFPHTTPClient read FHttpClient;
  end;

implementation

{ TMARSFPHttpClient }

constructor TMARSFPHttpClient.Create(AOwner: TComponent);
begin
  inherited;
  FHttpClient := TFPHTTPClient.Create(Self);
  FHttpClient.SetSubComponent(True);
  FHttpClient.Name := 'HttpClient';
  FHttpClient.AllowRedirect := True;
  // as THTTPClient: HTTPS checks the certificate of the server (fphttpclient does not, by default)
  FHttpClient.VerifySSLCertificate := True;
end;

destructor TMARSFPHttpClient.Destroy;
begin
  FHttpClient.Free;
  inherited;
end;

procedure TMARSFPHttpClient.SetRequestHeader(const AName, AValue: string);
var
  LIndex: Integer;
begin
  LIndex := FHttpClient.IndexOfHeader(AName);
  if AValue = '' then
  begin
    if LIndex >= 0 then
      FHttpClient.RequestHeaders.Delete(LIndex); // not sent
  end
  else
    FHttpClient.AddHeader(AName, AValue);
end;

procedure TMARSFPHttpClient.ApplyCustomHeaders(const AHeaders: TStrings);
var
  LIndex: Integer;
begin
  inherited;
  for LIndex := 0 to AHeaders.Count - 1 do
    SetRequestHeader(AHeaders.Names[LIndex], AHeaders.ValueFromIndex[LIndex]);
end;

procedure TMARSFPHttpClient.ApplyProxyConfig;
begin
  inherited;
  if ProxyConfig.Enabled then
  begin
    FHttpClient.Proxy.Host := ProxyConfig.Host;
    FHttpClient.Proxy.Port := ProxyConfig.Port;
    FHttpClient.Proxy.UserName := ProxyConfig.UserName;
    FHttpClient.Proxy.Password := ProxyConfig.Password;
  end
  else
    FHttpClient.Proxy.Host := '';
end;

procedure TMARSFPHttpClient.AssignTo(Dest: TPersistent);
var
  LDestClient: TMARSFPHttpClient;
begin
  inherited;
  if Dest is TMARSFPHttpClient then
  begin
    LDestClient := TMARSFPHttpClient(Dest);
    LDestClient.HttpClient.RequestHeaders.Assign(HttpClient.RequestHeaders);
    LDestClient.HttpClient.RequestCookies.Assign(HttpClient.RequestCookies);
    LDestClient.HttpClient.AllowRedirect := HttpClient.AllowRedirect;
    LDestClient.HttpClient.Proxy.Assign(HttpClient.Proxy);
  end;
end;

procedure TMARSFPHttpClient.EndorseAuthorization;
var
  LCookie: TCookie;
begin
  if AuthEndorsement = AuthorizationBearer then
  begin
    if AuthToken <> '' then
      SetRequestHeader('Authorization', 'Bearer ' + AuthToken)
    else
      SetRequestHeader('Authorization', '');
  end
  else if (AuthEndorsement = Cookie) and (AuthToken <> '')
    and (FHttpClient.RequestCookies.FindCookie(AuthCookieName) = nil) then
  begin
    LCookie := FHttpClient.RequestCookies.Add;
    LCookie.Name := AuthCookieName;
    LCookie.Value := AuthToken;
  end;
end;

// the cookies set by the server are sent with the next requests (as the other clients do);
// shortcut: kept by name, no domain or path check (one server per client); add them for a client of many hosts
procedure TMARSFPHttpClient.KeepResponseCookies;
var
  LIndex: Integer;
  LCookie, LKept: TCookie;
begin
  for LIndex := 0 to FHttpClient.ResponseCookies.Count - 1 do
  begin
    LCookie := FHttpClient.ResponseCookies[LIndex];
    LKept := FHttpClient.RequestCookies.FindCookie(LCookie.Name);
    if (LCookie.Value = '') or ((LCookie.Expires <> 0) and (LCookie.Expires < Now)) then
      LKept.Free // removed by the server (Free of a nil does nothing)
    else
    begin
      if not Assigned(LKept) then
        LKept := FHttpClient.RequestCookies.Add;
      LKept.Name := LCookie.Name;
      LKept.Value := LCookie.Value;
    end;
  end;
end;

procedure TMARSFPHttpClient.Execute(const AVerb: TMARSHttpVerb; const AMethod, AURL: string;
  const AContent, AResponse: TStream; const AAccept, AContentType: string; const ALogBody: TMARSClientLogBody);
begin
  SetRequestHeader('Accept', AAccept);
  SetRequestHeader('Content-Type', AContentType);
  FLastResponseContent := AResponse;
  ExecuteLogged(AVerb, AURL, AAccept, AContentType, ALogBody, AResponse,
    procedure
    begin
      if Assigned(AContent) then
        AContent.Position := 0;
      FHttpClient.RequestBody := AContent;
      try
        FHttpClient.HTTPMethod(AMethod, AURL, AResponse, []); // every status: checked below
      finally
        FHttpClient.RequestBody := nil;
      end;
      KeepResponseCookies;
      CheckLastCmdSuccess;
    end);
end;

procedure TMARSFPHttpClient.CheckLastCmdSuccess;
var
  LContent: TMemoryStream;
begin
  if LastCmdSuccess then
    Exit;
  // the body of the error, as THTTPClient gives it (the response stream may hold something else)
  LContent := TMemoryStream.Create;
  try
    if Assigned(FLastResponseContent) and (FLastResponseContent.Size > 0) then
      LContent.CopyFrom(FLastResponseContent, 0);
    LContent.Position := 0;
    raise EMARSClientHttpException.Create(FHttpClient.ResponseStatusText, FHttpClient.ResponseStatusCode
      , LContent, FHttpClient.GetHeader(FHttpClient.ResponseHeaders, 'Content-Type'));
  finally
    LContent.Free;
  end;
end;

procedure TMARSFPHttpClient.GetLogResponseInfo(const AException: Exception; var AEntry: TMARSClientLogEntry;
  var AErrorBody: TBytes);
var
  LIndex: Integer;
begin
  inherited;
  // after a failed connection the response is the one of the previous call
  if Assigned(AException) and not (AException is EMARSClientHttpException) then
    Exit;
  AEntry.StatusCode := FHttpClient.ResponseStatusCode;
  AEntry.StatusText := FHttpClient.ResponseStatusText;
  AEntry.ResponseContentType := FHttpClient.GetHeader(FHttpClient.ResponseHeaders, 'Content-Type');
  AEntry.ResponseHeaders := [];
  for LIndex := 0 to FHttpClient.ResponseHeaders.Count - 1 do
    AEntry.ResponseHeaders := AEntry.ResponseHeaders + [TMARSClientLogHeader.Create(
      Trim(FHttpClient.ResponseHeaders.Names[LIndex]), Trim(FHttpClient.ResponseHeaders.ValueFromIndex[LIndex]))];
end;

function TMARSFPHttpClient.MultipartFormData(const AFormData: TArray<TFormParam>;
  out AContentType: string): TBytesStream;
var
  LBoundary: string;
  LParam: TFormParam;
  LFile: TFormParamFile;
  LContentType: string;
  LGuid: TGUID;

  procedure WriteText(const AText: string);
  var
    LBytes: TBytes;
  begin
    LBytes := TEncoding.UTF8.GetBytes(AText);
    if Length(LBytes) > 0 then
      Result.WriteBuffer(LBytes[0], Length(LBytes));
  end;

begin
  CreateGUID(LGuid);
  LBoundary := '----MARSBoundary' + GUIDToString(LGuid).Substring(1, 36).Replace('-', '');
  AContentType := 'multipart/form-data; boundary=' + LBoundary;
  Result := TBytesStream.Create;
  try
    for LParam in AFormData do
    begin
      WriteText('--' + LBoundary + #13#10);
      if LParam.IsFile then
      begin
        LFile := LParam.AsFile;
        LContentType := LFile.ContentType;
        if LContentType = '' then
          LContentType := 'application/octet-stream';
        if Length(LFile.Bytes) = 0 then // no bytes: the file on disk
          LFile.Bytes := TFile.ReadAllBytes(LFile.FileName);
        WriteText(Format('Content-Disposition: form-data; name="%s"; filename="%s"'#13#10
          + 'Content-Type: %s'#13#10#13#10, [LParam.FieldName, ExtractFileName(LFile.FileName), LContentType]));
        if Length(LFile.Bytes) > 0 then
          Result.WriteBuffer(LFile.Bytes[0], Length(LFile.Bytes));
      end
      else
        WriteText(Format('Content-Disposition: form-data; name="%s"'#13#10#13#10'%s'
          , [LParam.FieldName, LParam.Value.ToString]));
      WriteText(#13#10);
    end;
    WriteText('--' + LBoundary + '--'#13#10);
  except
    Result.Free;
    raise;
  end;
end;

procedure TMARSFPHttpClient.Delete(const AURL: string; AContent, AResponse: TStream;
  const AAuthToken: string; const AAccept: string; const AContentType: string);
begin
  inherited;
  Execute(TMARSHttpVerb.Delete, 'DELETE', AURL, AContent, AResponse, AAccept, AContentType
    , TMARSClientLogBody.FromStream(AContent));
end;

procedure TMARSFPHttpClient.Get(const AURL: string; AResponseContent: TStream;
  const AAuthToken: string; const AAccept: string; const AContentType: string);
begin
  inherited;
  Execute(TMARSHttpVerb.Get, 'GET', AURL, nil, AResponseContent, AAccept, AContentType, TMARSClientLogBody.Empty);
end;

procedure TMARSFPHttpClient.Patch(const AURL: string; AContent, AResponse: TStream;
  const AAuthToken: string; const AAccept: string; const AContentType: string);
begin
  inherited;
  Execute(TMARSHttpVerb.Patch, 'PATCH', AURL, AContent, AResponse, AAccept, AContentType
    , TMARSClientLogBody.FromStream(AContent));
end;

procedure TMARSFPHttpClient.Query(const AURL: string; AContent, AResponse: TStream;
  const AAuthToken: string; const AAccept: string; const AContentType: string);
begin
  inherited;
  Execute(TMARSHttpVerb.Query, 'QUERY', AURL, AContent, AResponse, AAccept, AContentType
    , TMARSClientLogBody.FromStream(AContent));
end;

procedure TMARSFPHttpClient.Post(const AURL: string; AContent, AResponse: TStream;
  const AAuthToken: string; const AAccept: string; const AContentType: string);
begin
  inherited;
  Execute(TMARSHttpVerb.Post, 'POST', AURL, AContent, AResponse, AAccept, AContentType
    , TMARSClientLogBody.FromStream(AContent));
end;

procedure TMARSFPHttpClient.Put(const AURL: string; AContent, AResponse: TStream;
  const AAuthToken: string; const AAccept: string; const AContentType: string);
begin
  inherited;
  Execute(TMARSHttpVerb.Put, 'PUT', AURL, AContent, AResponse, AAccept, AContentType
    , TMARSClientLogBody.FromStream(AContent));
end;

// a form: its body as a stream (not inherited: the stream overload does it all)
procedure TMARSFPHttpClient.Post(const AURL: string; const AFormUrlEncoded: TMARSParameters;
  const AResponse: TStream; const AAuthToken, AAccept, AContentType: string);
var
  LContent: TStringStream;
begin
  LContent := FormUrlEncodedContent(AFormUrlEncoded);
  try
    Post(AURL, LContent, AResponse, AAuthToken, AAccept, AContentType);
  finally
    LContent.Free;
  end;
end;

procedure TMARSFPHttpClient.Put(const AURL: string; const AFormUrlEncoded: TMARSParameters;
  const AResponse: TStream; const AAuthToken, AAccept, AContentType: string);
var
  LContent: TStringStream;
begin
  LContent := FormUrlEncodedContent(AFormUrlEncoded);
  try
    Put(AURL, LContent, AResponse, AAuthToken, AAccept, AContentType);
  finally
    LContent.Free;
  end;
end;

procedure TMARSFPHttpClient.Post(const AURL: string; const AFormData: TArray<TFormParam>;
  const AResponse: TStream; const AAuthToken, AAccept, AContentType: string);
var
  LContent: TBytesStream;
  LContentType: string;
begin
  inherited;
  LContent := MultipartFormData(AFormData, LContentType);
  try
    Execute(TMARSHttpVerb.Post, 'POST', AURL, LContent, AResponse, AAccept, LContentType
      , TMARSClientLogBody.FromFormData(AFormData));
  finally
    LContent.Free;
  end;
end;

procedure TMARSFPHttpClient.Put(const AURL: string; const AFormData: TArray<TFormParam>;
  const AResponse: TStream; const AAuthToken, AAccept, AContentType: string);
var
  LContent: TBytesStream;
  LContentType: string;
begin
  inherited;
  LContent := MultipartFormData(AFormData, LContentType);
  try
    Execute(TMARSHttpVerb.Put, 'PUT', AURL, LContent, AResponse, AAccept, LContentType
      , TMARSClientLogBody.FromFormData(AFormData));
  finally
    LContent.Free;
  end;
end;

function TMARSFPHttpClient.GetConnectTimeout: Integer;
begin
  Result := FHttpClient.ConnectTimeout;
end;

function TMARSFPHttpClient.GetReadTimeout: Integer;
begin
  Result := FHttpClient.IOTimeout;
end;

procedure TMARSFPHttpClient.SetConnectTimeout(const Value: Integer);
begin
  FHttpClient.ConnectTimeout := Value;
end;

procedure TMARSFPHttpClient.SetReadTimeout(const Value: Integer);
begin
  FHttpClient.IOTimeout := Value;
end;

function TMARSFPHttpClient.LastCmdSuccess: Boolean;
begin
  Result := (FHttpClient.ResponseStatusCode >= 200) and (FHttpClient.ResponseStatusCode < 300);
end;

function TMARSFPHttpClient.ResponseStatusCode: Integer;
begin
  Result := FHttpClient.ResponseStatusCode;
end;

function TMARSFPHttpClient.ResponseText: string;
begin
  Result := FHttpClient.ResponseStatusText;
end;

end.
