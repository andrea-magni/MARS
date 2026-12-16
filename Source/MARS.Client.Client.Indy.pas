(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Client.Client.Indy;

{$I MARS.inc}

interface

uses
  System.SysUtils, System.Classes
  , MARS.Core.JSON, MARS.Client.Utils, MARS.Core.Utils, MARS.Client.Client, MARS.Utils.Parameters
  , MARS.Client.Log

  // Indy
  , IdBaseComponent, IdComponent, IdTCPConnection, IdTCPClient, IdHTTP, IdMultipartFormData
  , IdCookie, IdCookieManager, IdURI
  ;

type
  [ComponentPlatformsAttribute(pidAllPlatforms)]
  TMARSIndyClient = class(TMARSCustomClient)
  private
    FHttpClient: TIdHTTP;
  protected
    procedure AssignTo(Dest: TPersistent); override;
//    function GetRequest: TIdHTTPRequest;
//    function GetResponse: TIdHTTPResponse;

    procedure CloneCookies(const ADestination, ASource: TIdHTTP);

    function GetProtocolVersion: TIdHTTPProtocolVersion;
    procedure SetProtocolVersion(const Value: TIdHTTPProtocolVersion);

    function GetConnectTimeout: Integer; override;
    function GetReadTimeout: Integer; override;

    procedure SetConnectTimeout(const Value: Integer); override;
    procedure SetReadTimeout(const Value: Integer); override;

    function CreateMultipartFormData(AFormData: TArray<TFormParam>): TIdMultiPartFormDataStream;


    procedure EndorseAuthorization; override;
    procedure ApplyProxyConfig; override;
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
    procedure Post(const AURL: string; AContent, AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Post(const AURL: string; const AFormData: TArray<TFormParam>;
      const AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Put(const AURL: string; AContent, AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Put(const AURL: string; const AFormData: TArray<TFormParam>;
      const AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Post(const AURL: string; const AFormUrlEncoded: TMARSParameters;
      const AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Put(const AURL: string; const AFormUrlEncoded: TMARSParameters;
      const AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;
    procedure Query(const AURL: string; AContent, AResponse: TStream;
      const AAuthToken: string; const AAccept: string; const AContentType: string); override;

    function LastCmdSuccess: Boolean; override;
    function ResponseStatusCode: Integer; override;
    function ResponseText: string; override;

  //  property Request: TIdHTTPRequest read GetRequest;
  //  property Response: TIdHTTPResponse read GetResponse;

  published
    property ProtocolVersion: TIdHTTPProtocolVersion read GetProtocolVersion write SetProtocolVersion;
    property HttpClient: TIdHTTP read FHttpClient;
  end;

  [ComponentPlatformsAttribute(pidAllPlatforms)]
  TMARSClient = class(TMARSIndyClient); // compatibility

implementation

uses
    System.Rtti, System.TypInfo
  , IdIOHandler
  , MARS.Client.CustomResource
  , MARS.Client.Resource
  , MARS.Client.Resource.JSON
  , MARS.Client.Resource.Stream
  , MARS.Client.Application
;

// A copy of AIOHandler for ADestination, owned by it: same class, same published properties
// (i.e. the SSLOptions and the events of an SSL IOHandler); other components referenced, not copied.
// A connection cannot share its IOHandler: the socket is the IOHandler's (#98, #27).
function CloneIOHandler(const AIOHandler: TIdIOHandler; const ADestination: TIdHTTP): TIdIOHandler;
var
  LProperties: PPropList;
  LCount: Integer;
  LSource, LTarget: TObject;
var
  LIndex: Integer;
  LProperty: PPropInfo;
  LWritable: Boolean;
begin
  Result := TIdIOHandlerClass(AIOHandler.ClassType).Create(ADestination);
  try
    LCount := GetPropList(AIOHandler.ClassInfo, tkAny, nil);
    GetMem(LProperties, LCount * SizeOf(PPropInfo));
    try
      GetPropList(AIOHandler.ClassInfo, tkAny, LProperties);
      for LIndex := 0 to LCount - 1 do
      begin
        LProperty := LProperties^[LIndex];
        if SameText(string(LProperty^.Name), 'Name') then
          Continue;
        LWritable := Assigned(LProperty^.SetProc);
        case LProperty^.PropType^.Kind of
          tkClass:
          begin
            LSource := GetObjectProp(AIOHandler, LProperty);
            LTarget := GetObjectProp(Result, LProperty);
            if LSource is TComponent then
            begin
              if LWritable then
                SetObjectProp(Result, LProperty, LSource);
            end
            else if (LSource is TPersistent) and (LTarget is TPersistent) then
              try
                TPersistent(LTarget).Assign(TPersistent(LSource));
              except
                on EConvertError do ; // not assignable: left as created
              end;
          end;
          tkMethod:
            if LWritable then
              SetMethodProp(Result, LProperty, GetMethodProp(AIOHandler, LProperty));
          tkInteger, tkChar, tkWChar, tkEnumeration, tkSet:
            if LWritable then
              SetOrdProp(Result, LProperty, GetOrdProp(AIOHandler, LProperty));
          tkInt64:
            if LWritable then
              SetInt64Prop(Result, LProperty, GetInt64Prop(AIOHandler, LProperty));
          tkFloat:
            if LWritable then
              SetFloatProp(Result, LProperty, GetFloatProp(AIOHandler, LProperty));
          tkString, tkLString, tkUString, tkWString:
            if LWritable then
              SetStrProp(Result, LProperty, GetStrProp(AIOHandler, LProperty));
        end;
      end;
    finally
      FreeMem(LProperties);
    end;
  except
    Result.Free;
    raise;
  end;
end;

{ TMARSIndyClient }

type
  // grants access to the protected DoRequest, for verbs TIdHTTP has no wrapper for
  TIdHTTPAccess = class(TIdHTTP);

procedure TMARSIndyClient.ApplyCustomHeaders(const AHeaders: TStrings);
var
  LIndex: Integer;
begin
  inherited;
  for LIndex := 0 to AHeaders.Count-1 do
    FHttpClient.Request.CustomHeaders.Values[AHeaders.Names[LIndex]] := AHeaders.ValueFromIndex[LIndex];
end;

procedure TMARSIndyClient.ApplyProxyConfig;
begin
  inherited;
  if not Assigned(FHttpClient) then
    Exit;

  if ProxyConfig.Enabled then
  begin
    FHttpClient.ProxyParams.ProxyServer := ProxyConfig.Host;
    FHttpClient.ProxyParams.ProxyPort := ProxyConfig.Port;
    FHttpClient.ProxyParams.ProxyUsername := ProxyConfig.UserName;
    FHttpClient.ProxyParams.ProxyPassword := ProxyConfig.Password;
  end
  else
    FHttpClient.ProxyParams.Clear;
end;

procedure TMARSIndyClient.AssignTo(Dest: TPersistent);
var
  LDestClient: TMARSIndyClient;
var
  LPrevious: TIdIOHandler;
begin
  inherited;
  if Dest is TMARSIndyClient then
  begin
    LDestClient := Dest as TMARSIndyClient;
    LDestClient.ProtocolVersion := ProtocolVersion;
    LDestClient.AuthEndorsement := AuthEndorsement;
    // an IOHandler set by the user (i.e. SSL) is cloned; the one Indy creates by itself is not
    // copied: the destination creates its own when it connects
    if Assigned(HttpClient.IOHandler) and not HttpClient.ManagedIOHandler then
    begin
      LPrevious := LDestClient.HttpClient.IOHandler;
      LDestClient.HttpClient.IOHandler := CloneIOHandler(HttpClient.IOHandler, LDestClient.HttpClient);
      if Assigned(LPrevious) and (LPrevious.Owner = LDestClient.HttpClient) then
        LPrevious.Free;
    end;
    LDestClient.HttpClient.AllowCookies := HttpClient.AllowCookies;
    CloneCookies(LDestClient.HttpClient, HttpClient);
    LDestClient.HttpClient.ProxyParams.BasicAuthentication := HttpClient.ProxyParams.BasicAuthentication;
    LDestClient.HttpClient.ProxyParams.ProxyPort := HttpClient.ProxyParams.ProxyPort;
    LDestClient.HttpClient.ProxyParams.ProxyServer := HttpClient.ProxyParams.ProxyServer;
    LDestClient.HttpClient.Request.BasicAuthentication := HttpClient.Request.BasicAuthentication;
    LDestClient.HttpClient.Request.Host := HttpClient.Request.Host;
    LDestClient.HttpClient.Request.Password := HttpClient.Request.Password;
    LDestClient.HttpClient.Request.Username := HttpClient.Request.Username;
  end;
end;

procedure TMARSIndyClient.CloneCookies(const ADestination, ASource: TIdHTTP);
var
  LCookieManager: TIdCookieManager;
begin
  if ASource.AllowCookies and Assigned(ASource.CookieManager) then
  begin
    LCookieManager := TIdCookieManager.Create(ADestination);
    try
      LCookieManager.CookieCollection.AddCookies(
        ASource.CookieManager.CookieCollection
      );
      ADestination.CookieManager := LCookieManager;
    except
      LCookieManager.Free;
      raise;
    end;
  end;
end;

constructor TMARSIndyClient.Create(AOwner: TComponent);
begin
  inherited;

  FHttpClient := TIdHTTP.Create(Self);
  try
    FHttpClient.SetSubComponent(True);
    FHttpClient.Name := 'HttpClient';
  except
    FHttpClient.Free;
    raise;
  end;

end;


type
  TIdFormDataFieldAccess = class(TIdFormDataField);

function TMARSIndyClient.CreateMultipartFormData(
  AFormData: TArray<TFormParam>): TIdMultiPartFormDataStream;
var
  LFormParam: TFormParam;
  LField: TIdFormDataField;
begin
  Result := TIdMultiPartFormDataStream.Create;
  try
    for LFormParam in AFormData do
    begin
      if not LFormParam.IsFile then
        Result.AddFormField(LFormParam.FieldName, LFormParam.Value.ToString)
      else if Length(LFormParam.AsFile.Bytes) = 0 then // no bytes: the file on disk
        Result.AddFile(LFormParam.FieldName, LFormParam.AsFile.FileName, LFormParam.AsFile.ContentType)
      else
      begin
        LField := Result.AddFormField(LFormParam.FieldName, LFormParam.AsFile.ContentType, ''
          , TBytesStream.Create(LFormParam.AsFile.Bytes), LFormParam.AsFile.FileName);
        TIdFormDataFieldAccess(LField).FCanFreeFieldStream := True; // the field frees its stream
      end;
    end;
  except
    Result.Free;
    raise;
  end;
end;

procedure TMARSIndyClient.Delete(const AURL: string; AContent, AResponse: TStream;
  const AAuthToken: string; const AAccept: string; const AContentType: string);
begin
  inherited;
  FHttpClient.Request.Accept := AAccept;
  FHttpClient.Request.ContentType := AContentType;
  ExecuteLogged(TMARSHttpVerb.Delete, AURL, AAccept, AContentType, TMARSClientLogBody.Empty, AResponse,
    procedure
    begin
      FHttpClient.Delete(AURL, AResponse);
    end);
end;

destructor TMARSIndyClient.Destroy;
begin
  FHttpClient.Free;
  inherited;
end;

procedure TMARSIndyClient.EndorseAuthorization;
var
  LURI: TIdURI;
begin
  if AuthEndorsement = AuthorizationBearer then
  begin
    if not (AuthToken = '') then
    begin
      FHttpClient.Request.CustomHeaders.FoldLines := False;
      FHttpClient.Request.CustomHeaders.Values['Authorization'] := 'Bearer ' + AuthToken;
    end
    else
      FHttpClient.Request.CustomHeaders.Values['Authorization'] := '';
  end
  else if AuthEndorsement = Cookie then
  begin
    if not (AuthToken = '') then
    begin
      if FHttpClient.AllowCookies then
      begin
        if not Assigned(FHttpClient.CookieManager) then
          FHttpClient.CookieManager := TIdCookieManager.Create(FHttpClient);

        if (FHttpClient.CookieManager.CookieCollection.GetCookieIndex(AuthCookieName) = -1) then
        begin
          LURI := TIdURI.Create(MARSEngineURL);
          try
            FHttpClient.CookieManager.AddServerCookie(AuthCookieName + '=' + AuthToken, LURI);
          finally
            LURI.Free;
          end;
        end;
      end;
    end;
  end;

end;

procedure TMARSIndyClient.Get(const AURL: string; AResponseContent: TStream;
  const AAuthToken: string; const AAccept: string; const AContentType: string);
begin
  FHttpClient.Request.Accept := AAccept;
  FHttpClient.Request.ContentType := AContentType;
  inherited;
  ExecuteLogged(TMARSHttpVerb.Get, AURL, AAccept, AContentType, TMARSClientLogBody.Empty, AResponseContent,
    procedure
    begin
      FHttpClient.Get(AURL, AResponseContent);
    end);
end;

procedure TMARSIndyClient.GetLogResponseInfo(const AException: Exception;
  var AEntry: TMARSClientLogEntry; var AErrorBody: TBytes);
var
  LIndex: Integer;
  LStatusLine: TArray<string>;
begin
  inherited;
  // after a failed connection the response is the one of the previous call
  if Assigned(AException) and not (AException is EIdHTTPProtocolException) then
    Exit;

  AEntry.StatusCode := FHttpClient.ResponseCode;
  // "HTTP/1.1 404 Not Found"
  LStatusLine := FHttpClient.Response.ResponseText.Split([' '], 3);
  if Length(LStatusLine) = 3 then
    AEntry.StatusText := LStatusLine[2];
  AEntry.ResponseContentType := FHttpClient.Response.ContentType;
  if (AEntry.ResponseContentType <> '') and (FHttpClient.Response.CharSet <> '') then
    AEntry.ResponseContentType := AEntry.ResponseContentType + '; charset=' + FHttpClient.Response.CharSet;
  AEntry.ResponseHeaders := [];
  for LIndex := 0 to FHttpClient.Response.RawHeaders.Count - 1 do
    AEntry.ResponseHeaders := AEntry.ResponseHeaders + [TMARSClientLogHeader.Create(
      FHttpClient.Response.RawHeaders.Names[LIndex], FHttpClient.Response.RawHeaders.ValueFromIndex[LIndex])];

  // Indy puts the body of an HTTP error in the exception, not in the response stream
  if AException is EIdHTTPProtocolException then
    AErrorBody := TEncoding.UTF8.GetBytes(EIdHTTPProtocolException(AException).ErrorMessage);
end;

function TMARSIndyClient.GetConnectTimeout: Integer;
begin
  Result := FHttpClient.ConnectTimeout;
end;

function TMARSIndyClient.GetReadTimeout: Integer;
begin
  Result := FHttpClient.ReadTimeout;
end;

//function TMARSIndyClient.GetRequest: TIdHTTPRequest;
//begin
//  Result := FHttpClient.Request;
//end;

//function TMARSIndyClient.GetResponse: TIdHTTPResponse;
//begin
//  Result := FHttpClient.Response;
//end;

function TMARSIndyClient.LastCmdSuccess: Boolean;
begin
  Result := (FHttpClient.ResponseCode >= 200) and (FHttpClient.ResponseCode < 300);
end;

procedure TMARSIndyClient.Post(const AURL: string; AContent, AResponse: TStream;
  const AAuthToken: string; const AAccept: string; const AContentType: string);
begin
  inherited;
  FHttpClient.Request.Accept := AAccept;
  FHttpClient.Request.ContentType := AContentType;
  ExecuteLogged(TMARSHttpVerb.Post, AURL, AAccept, AContentType, TMARSClientLogBody.FromStream(AContent), AResponse,
    procedure
    begin
      FHttpClient.Post(AURL, AContent, AResponse);
    end);
end;

procedure TMARSIndyClient.Put(const AURL: string; AContent, AResponse: TStream;
  const AAuthToken: string; const AAccept: string; const AContentType: string);
begin
  inherited;
  FHttpClient.Request.Accept := AAccept;
  FHttpClient.Request.ContentType := AContentType;
  ExecuteLogged(TMARSHttpVerb.Put, AURL, AAccept, AContentType, TMARSClientLogBody.FromStream(AContent), AResponse,
    procedure
    begin
      FHttpClient.Put(AURL, AContent, AResponse);
    end);
end;

// a form: its body as a stream (not inherited: the stream overload does it all)
procedure TMARSIndyClient.Post(const AURL: string; const AFormUrlEncoded: TMARSParameters;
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

procedure TMARSIndyClient.Put(const AURL: string; const AFormUrlEncoded: TMARSParameters;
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

procedure TMARSIndyClient.Query(const AURL: string; AContent, AResponse: TStream;
  const AAuthToken: string; const AAccept: string; const AContentType: string);
begin
  inherited;
  FHttpClient.Request.Accept := AAccept;
  FHttpClient.Request.ContentType := AContentType;
  ExecuteLogged(TMARSHttpVerb.Query, AURL, AAccept, AContentType, TMARSClientLogBody.FromStream(AContent), AResponse,
    procedure
    begin
      TIdHTTPAccess(FHttpClient).DoRequest('QUERY', AURL, AContent, AResponse, []);
    end);
end;

function TMARSIndyClient.ResponseStatusCode: Integer;
begin
  Result := FHttpClient.ResponseCode;
end;

function TMARSIndyClient.ResponseText: string;
begin
  Result := FHttpClient.ResponseText;
end;

procedure TMARSIndyClient.SetConnectTimeout(const Value: Integer);
begin
  FHttpClient.ConnectTimeout := Value;
end;

procedure TMARSIndyClient.SetProtocolVersion(const Value: TIdHTTPProtocolVersion);
begin
  FHttpClient.ProtocolVersion := Value;
end;

procedure TMARSIndyClient.SetReadTimeout(const Value: Integer);
begin
  FHttpClient.ReadTimeout := Value;
end;

function TMARSIndyClient.GetProtocolVersion: TIdHTTPProtocolVersion;
begin
  Result := FHttpClient.ProtocolVersion;
end;

procedure TMARSIndyClient.Post(const AURL: string;
  const AFormData: TArray<TFormParam>; const AResponse: TStream;
  const AAuthToken, AAccept: string; const AContentType: string);
var
  LFormDataStream: TIdMultiPartFormDataStream;
begin
  inherited;

  FHttpClient.Request.Accept := AAccept;

  LFormDataStream := CreateMultipartFormData(AFormData);
  try

    FHttpClient.Request.ContentType :=  'multipart/form-data, ' + LFormDataStream.RequestContentType;
    ExecuteLogged(TMARSHttpVerb.Post, AURL, AAccept, FHttpClient.Request.ContentType, TMARSClientLogBody.FromFormData(AFormData), AResponse,
      procedure
      begin
        FHttpClient.Post(AURL, LFormDataStream, AResponse);
      end);
  finally
    LFormDataStream.Free;
  end;
end;

procedure TMARSIndyClient.Put(const AURL: string;
  const AFormData: TArray<TFormParam>; const AResponse: TStream;
  const AAuthToken, AAccept: string; const AContentType: string);
var
  LFormDataStream: TIdMultiPartFormDataStream;
begin
  inherited;

  FHttpClient.Request.Accept := AAccept;
  LFormDataStream := CreateMultipartFormData(AFormData);
  try
    FHttpClient.Request.ContentType := LFormDataStream.RequestContentType;
    ExecuteLogged(TMARSHttpVerb.Put, AURL, AAccept, FHttpClient.Request.ContentType, TMARSClientLogBody.FromFormData(AFormData), AResponse,
      procedure
      begin
        FHttpClient.Put(AURL, LFormDataStream, AResponse);
      end);
  finally
    LFormDataStream.Free;
  end;
end;

end.
