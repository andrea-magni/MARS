(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.http.Server.Indy.Native;

// An Indy HTTP server for MARS without WebBroker: IMARSRequest and IMARSResponse on
// TIdHTTPRequestInfo and TIdHTTPResponseInfo. Delphi and Free Pascal (where WebBroker is not).

{$I MARS.inc}

interface

uses {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}
  System.Classes, System.SysUtils, System.TimeSpan
, IdContext, IdCustomHTTPServer, IdGlobal, IdHeaderList, IdServerIOHandler, IdSSL, IdSSLOpenSSL
, MARS.Core.Engine.Interfaces, MARS.Core.RequestAndResponse.Interfaces
;

type
  TMARSIdRequestFile = record
    FieldName: string;
    FileName: string;
    ContentType: string;
    Bytes: TBytes;
  end;

  TMARSIdRequest = class(TInterfacedObject, IMARSRequest)
  private
    FContext: TIdContext;
    FRequestInfo: TIdHTTPRequestInfo;
    FRawContent: TBytes;
    FQueryFields: TStringList;    // name=value, decoded
    FContentFields: TStringList;  // name=value, decoded (url-encoded form, text parts of multipart)
    FFiles: TArray<TMARSIdRequestFile>; // the parts of multipart/form-data with a filename
    class procedure ParseFields(const AText: string; const AFields: TStrings);
    procedure ParseMultipart(const ABoundary: string);
  public
    constructor Create(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo);
    destructor Destroy; override;

    // IMARSRequest ------------------------------------------------------------
    function GetRawContent: TBytes;
    function GetContent: string;
    function GetQueryParamIndex(const AName: string): Integer;
    function GetQueryParamName(const AIndex: Integer): string;
    function GetQueryParamValue(const AIndex: Integer): string; overload;
    function GetQueryParamValue(const AName: string): string; overload;
    function GetQueryParamCount: Integer;
    function GetQueryParams: TMARSQueryParams;

    function GetFormParamIndex(const AName: string): Integer;
    function GetFormParamName(const AIndex: Integer): string;
    function GetFormParamValue(const AIndex: Integer): string; overload;
    function GetFormParamValue(const AName: string): string; overload;
    function GetFormFileParamIndex(const AName: string): Integer;
    function GetFormFileParam(const AIndex: Integer; out AFieldName, AFileName: string;
      out ABytes: TBytes; out AContentType: string): Boolean;
    function GetFormParamCount: Integer;
    function GetFilesCount: Integer;
    function GetFormParams: string;

    function GetHeaderParamCount: Integer;
    function GetHeaderParamIndex(const AName: string): Integer;
    function GetHeaderParamName(const AIndex: Integer): string;
    function GetHeaderParamValue(const AHeaderName: string): string; overload;
    function GetHeaderParamValue(const AIndex: Integer): string; overload;
    function GetHeaders: TMARSHeaders;

    function GetCookieParamIndex(const AName: string): Integer;
    function GetCookieParamValue(const AIndex: Integer): string; overload;
    function GetCookieParamValue(const AName: string): string; overload;
    function GetCookieParamCount: Integer;
    function GetCookies: TMARSCookies;

    function GetAccept: string;
    function GetAuthorization: string;
    function GetMethod: string;
    function GetQueryString: string;
    function GetHostName: string;
    function GetPort: Integer;
    function GetRawPath: string;
    function GetDate: TDateTime;
    function GetContentFields: TArray<string>;
    function GetQueryFields: TArray<string>;
    function GetRemoteIP: string;
    function GetUserAgent: string;
    function GetIsSecure: Boolean;

    function AsObject: TObject;
    procedure CheckWorkaroundForISAPI;
    // -------------------------------------------------------------------------

    property RequestInfo: TIdHTTPRequestInfo read FRequestInfo;
    property Context: TIdContext read FContext;
  end;

  TMARSIdResponse = class(TInterfacedObject, IMARSResponse)
  private
    FResponseInfo: TIdHTTPResponseInfo;
  public
    constructor Create(AResponseInfo: TIdHTTPResponseInfo);

    // IMARSResponse -----------------------------------------------------------
    function GetContentStream: TStream;
    procedure SetContentStream(const AContentStream: TStream);
    function GetContentType: string;
    procedure SetContentType(const AContentType: string);
    function GetContentLength: Integer;
    procedure SetContentLength(const ALength: Integer);
    function GetContentEncoding: string;
    procedure SetContentEncoding(const AContentEncoding: string);
    function GetStatusCode: Integer;
    procedure SetStatusCode(const AStatusCode: Integer);
    function GetReasonString: string;
    procedure SetReasonString(const AReasonString: string);
    function GetContent: string;
    procedure SetContent(const AContent: string);
    procedure SetHeader(const AName, AValue: string);
    procedure SetCookie(const AName, AValue, ADomain, APath: string; const AExpiration: TDateTime; const ASecure: Boolean); overload;
    procedure SetCookie(const AName, AValue, ADomain, APath: string; const AExpiration: TDateTime;
      const ASecure, AHttpOnly: Boolean; const ASameSite: TMARSCookieSameSite); overload;
    procedure RedirectTo(const AURL: string);
    // -------------------------------------------------------------------------

    property ResponseInfo: TIdHTTPResponseInfo read FResponseInfo;
  end;

  TMARShttpServerIndyNative = class;

  // Creates the SSL IOHandler of the server (any TIdServerIOHandlerSSLBase descendant) and configures it:
  // AServer.Engine.Parameters holds the settings. The server owns the IOHandler and frees it when it stops.
  // As TMARSSSLIOHandlerFactory of MARS.http.Server.Indy, for this server
  TMARSNativeSSLIOHandlerFactory = reference to function (const AServer: TMARShttpServerIndyNative): TIdServerIOHandlerSSLBase;

  // Called before MARS handles a request: False and the request is answered (AResponseInfo) without MARS.
  // As TBeforeCommandGetFunc of MARS.http.Server.Indy, for this server
  TMARSNativeBeforeCommandGetFunc = reference to function (AContext: TIdContext;
    ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo): Boolean;

  // SSL, MaxRequestSize, Indy.KeepAlive and the thread pool as TMARShttpServerIndy (MARS.http.Server.Indy).
  // Server-sent events: MARS.Core.ServerSideEvents.MessageBodyWriters. Multipart/form-data: TMARSIdRequest.
  TMARShttpServerIndyNative = class(TIdCustomHTTPServer)
  private
    FEngine: IMARSEngine;
    FStartedAt: TDateTime;
    FStoppedAt: TDateTime;
    FQuerySSLPortFunc: TFunc<UInt16, Boolean>;
    FSSLIOHandlerFactory: TMARSNativeSSLIOHandlerFactory;
    FIOHandlerByMARS: Boolean;       // created by MARS (default, SSLIOHandler or a factory)
    FIOHandlerFromFactory: Boolean;  // configured by the factory, not by SetupSSLIOHandler
    FKeepIOHandler: Boolean;         // assigned by the user: not freed when the server stops
    FMaxRequestSize: Int64;          // MaxRequestSize parameter, read when the server starts
    FBeforeCommandGet: TMARSNativeBeforeCommandGetFunc;
    function GetUpTime: TTimeSpan;
    function IsRequestTooLarge(const AHeaders: TIdHeaderList): Boolean;
    function GetSSLIOHandler: TIdServerIOHandlerSSLOpenSSL;
  protected
    // The IOHandler for PortSSL: SSLIOHandlerFactory, else DefaultSSLIOHandlerFactory, else
    // Indy's TIdServerIOHandlerSSLOpenSSL (configured with the Indy.SSL.* parameters)
    function CreateSSLIOHandler: TIdServerIOHandlerSSLBase; virtual;
    procedure SetupSSLIOHandler; virtual;
    procedure SetupThreadPooling(const APoolSize: Integer);
    function DoQuerySSLPort(APort: TIdPort): Boolean; override;
    procedure Startup; override;
    procedure Shutdown; override;
    procedure DoException(AContext: TIdContext; AException: Exception); override;
    // MaxRequestSize: a request declaring a larger body gets 413 before the body is read; a body
    // without Content-Length (chunked) is read into a stream that refuses to grow past the limit
    function DoHeadersAvailable(ASender: TIdContext; const AUri: string;
      AHeaders: TIdHeaderList): Boolean; override;
    procedure DoHeadersBlocked(ASender: TIdContext; AHeaders: TIdHeaderList;
      var VResponseNo: Integer; var VResponseText, VContentText: string); override;
    procedure CreatePostStream(ASender: TIdContext; AHeaders: TIdHeaderList;
      var VPostStream: TStream); override;
    procedure DoCommandGet(AContext: TIdContext;
      ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo); override;
    procedure DoCommandOther(AContext: TIdContext;
      ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo); override;
    function DoParseAuthentication(ASender: TIdContext; const AAuthType, AAuthData: String;
      var VUsername, VPassword: String): Boolean; override;
  public
    constructor Create(AEngine: IMARSEngine); reintroduce; virtual;
    destructor Destroy; override;

    property Engine: IMARSEngine read FEngine;
    property StartedAt: TDateTime read FStartedAt;
    property StoppedAt: TDateTime read FStoppedAt;
    property UpTime: TTimeSpan read GetUpTime;
    property BeforeCommandGet: TMARSNativeBeforeCommandGetFunc read FBeforeCommandGet write FBeforeCommandGet;
    // Indy's OpenSSL IOHandler (created on first use); raises when another SSL IOHandler is in use
    property SSLIOHandler: TIdServerIOHandlerSSLOpenSSL read GetSSLIOHandler;
    // the SSL IOHandler of this server; when not assigned, DefaultSSLIOHandlerFactory
    property SSLIOHandlerFactory: TMARSNativeSSLIOHandlerFactory read FSSLIOHandlerFactory write FSSLIOHandlerFactory;
    // the SSL IOHandler of every server without SSLIOHandlerFactory; when not assigned, Indy's OpenSSL IOHandler
    class var DefaultSSLIOHandlerFactory: TMARSNativeSSLIOHandlerFactory;
    property QuerySSLPortFunc: TFunc<UInt16, Boolean> read FQuerySSLPortFunc write FQuerySSLPortFunc;
  end;

implementation

uses
  System.TypInfo, System.DateUtils
, IdGlobalProtocols, IdCookie, IdSchedulerOfThreadPool
, MARS.Core.Utils, MARS.Core.URL, MARS.Core.Exceptions, MARS.Utils.Parameters
;

type
  // the body of a request: refuses to grow past the limit. Indy sets the size of the stream before
  // reading each block into it, so SetSize is the only way in (as in MARS.http.Server.Indy)
  TMARSLimitedMemoryStream = class(TMemoryStream)
  private
    FMaxSize: Int64;
  public
    constructor Create(const AMaxSize: Int64);
    procedure SetSize(const NewSize: Int64); override;
  end;

constructor TMARSLimitedMemoryStream.Create(const AMaxSize: Int64);
begin
  inherited Create;
  FMaxSize := AMaxSize;
end;

procedure TMARSLimitedMemoryStream.SetSize(const NewSize: Int64);
begin
  if NewSize > FMaxSize then
    raise EMARSException.CreateFmt('Request larger than %d bytes (%s)', [FMaxSize, MARS_MAX_REQUEST_SIZE_PARAM]);
  inherited;
end;

{ TMARSIdRequest }

constructor TMARSIdRequest.Create(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo);
var
  LStream: TStream;
  LIndex: Integer;
begin
  inherited Create;
  FContext := AContext;
  FRequestInfo := ARequestInfo;

  // the body: Indy reads an url-encoded form into FormParams (8 bit) and drops the stream
  LStream := ARequestInfo.PostStream;
  if Assigned(LStream) and (LStream.Size > 0) then
  begin
    SetLength(FRawContent, LStream.Size);
    LStream.Position := 0;
    LStream.ReadBuffer(FRawContent[0], LStream.Size);
    LStream.Position := 0;
  end
  else
  begin
    SetLength(FRawContent, Length(ARequestInfo.FormParams));
    for LIndex := 1 to Length(ARequestInfo.FormParams) do
      FRawContent[LIndex - 1] := Byte(Ord(ARequestInfo.FormParams[LIndex]));
  end;

  FQueryFields := TStringList.Create;
  ParseFields(ARequestInfo.QueryParams, FQueryFields);
  FContentFields := TStringList.Create;
  if SameText(ExtractHeaderItem(ARequestInfo.ContentType), 'application/x-www-form-urlencoded') then
    ParseFields(TEncoding.UTF8.GetString(FRawContent), FContentFields)
  else if SameText(ExtractHeaderItem(ARequestInfo.ContentType), 'multipart/form-data') then
    ParseMultipart(ExtractHeaderSubItem(ARequestInfo.ContentType, 'boundary', QuoteHTTP));
end;

// the index of APattern in AData from AFrom on, -1 when not found
function IndexOfBytes(const APattern, AData: TBytes; const AFrom: Integer): Integer;
var
  LIndex, LMatch: Integer;
begin
  for LIndex := AFrom to Length(AData) - Length(APattern) do
  begin
    LMatch := 0;
    while (LMatch < Length(APattern)) and (AData[LIndex + LMatch] = APattern[LMatch]) do
      Inc(LMatch);
    if LMatch = Length(APattern) then
      Exit(LIndex);
  end;
  Result := -1;
end;

// RFC 7578: --boundary CRLF headers CRLF CRLF content CRLF --boundary ... --boundary--
// A malformed body ends the parsing: what was read stays
procedure TMARSIdRequest.ParseMultipart(const ABoundary: string);
var
  LDelimiter, LHeaderEnd: TBytes;
  LPos, LBodyStart, LNext: Integer;
  LHeaders: TStringList;
  LDisposition, LName: string;
  LFile: TMARSIdRequestFile;
begin
  if ABoundary = '' then
    Exit;
  LDelimiter := TEncoding.ASCII.GetBytes(#13#10'--' + ABoundary);
  LHeaderEnd := TEncoding.ASCII.GetBytes(#13#10#13#10);
  // the first delimiter may open the body, without the CRLF before it
  LPos := IndexOfBytes(Copy(LDelimiter, 2, Length(LDelimiter)), FRawContent, 0);
  if LPos < 0 then
    Exit;
  LPos := LPos + Length(LDelimiter) - 2;
  LHeaders := TStringList.Create;
  try
    LHeaders.NameValueSeparator := ':';
    // each part: after the delimiter, CRLF (or '--': the end)
    while (LPos + 2 <= Length(FRawContent)) and (FRawContent[LPos] = 13) and (FRawContent[LPos + 1] = 10) do
    begin
      LBodyStart := IndexOfBytes(LHeaderEnd, FRawContent, LPos);
      if LBodyStart < 0 then
        Break;
      LHeaders.Text := TEncoding.UTF8.GetString(FRawContent, LPos + 2, LBodyStart - LPos - 2);
      LBodyStart := LBodyStart + Length(LHeaderEnd);
      LNext := IndexOfBytes(LDelimiter, FRawContent, LBodyStart);
      if LNext < 0 then
        Break;

      LDisposition := Trim(LHeaders.Values['Content-Disposition']);
      LName := ExtractHeaderSubItem(LDisposition, 'name', QuoteHTTP);
      if Pos('filename=', LowerCase(LDisposition)) > 0 then
      begin
        LFile.FieldName := LName;
        LFile.FileName := ExtractHeaderSubItem(LDisposition, 'filename', QuoteHTTP);
        LFile.ContentType := Trim(LHeaders.Values['Content-Type']);
        LFile.Bytes := Copy(FRawContent, LBodyStart, LNext - LBodyStart);
        FFiles := FFiles + [LFile];
      end
      else
        FContentFields.Add(LName + '=' + TEncoding.UTF8.GetString(FRawContent, LBodyStart, LNext - LBodyStart));

      LPos := LNext + Length(LDelimiter);
    end;
  finally
    LHeaders.Free;
  end;
end;

destructor TMARSIdRequest.Destroy;
begin
  FContentFields.Free;
  FQueryFields.Free;
  inherited;
end;

class procedure TMARSIdRequest.ParseFields(const AText: string; const AFields: TStrings);
var
  LPair: string;
  LPos: Integer;
  function Decode(const AValue: string): string;
  begin
    Result := TMARSURL.URLDecode(StringReplace(AValue, '+', ' ', [rfReplaceAll]));
  end;
begin
  for LPair in AText.Split(['&']) do
  begin
    if LPair = '' then
      Continue;
    LPos := Pos('=', LPair);
    if LPos > 0 then
      AFields.Add(Decode(Copy(LPair, 1, LPos - 1)) + '=' + Decode(Copy(LPair, LPos + 1, MaxInt)))
    else
      AFields.Add(Decode(LPair) + '=');
  end;
end;

function TMARSIdRequest.AsObject: TObject;
begin
  Result := Self;
end;

procedure TMARSIdRequest.CheckWorkaroundForISAPI;
begin
  // nothing to do
end;

function TMARSIdRequest.GetAccept: string;
begin
  Result := FRequestInfo.Accept;
end;

function TMARSIdRequest.GetAuthorization: string;
begin
  Result := FRequestInfo.RawHeaders.Values['Authorization'];
end;

function TMARSIdRequest.GetContent: string;
begin
  Result := TEncoding.UTF8.GetString(FRawContent);
end;

function TMARSIdRequest.GetContentFields: TArray<string>;
begin
  Result := FContentFields.ToStringArray;
end;

function TMARSIdRequest.GetCookieParamCount: Integer;
begin
  Result := FRequestInfo.Cookies.Count;
end;

function TMARSIdRequest.GetCookieParamIndex(const AName: string): Integer;
var
  LIndex: Integer;
begin
  Result := -1;
  for LIndex := 0 to FRequestInfo.Cookies.Count - 1 do
    if SameText(FRequestInfo.Cookies[LIndex].CookieName, AName) then
      Exit(LIndex);
end;

function TMARSIdRequest.GetCookieParamValue(const AIndex: Integer): string;
begin
  Result := FRequestInfo.Cookies[AIndex].Value;
end;

function TMARSIdRequest.GetCookieParamValue(const AName: string): string;
var
  LIndex: Integer;
begin
  Result := '';
  LIndex := GetCookieParamIndex(AName);
  if LIndex >= 0 then
    Result := GetCookieParamValue(LIndex);
end;

function TMARSIdRequest.GetCookies: TMARSCookies;
var
  LIndex: Integer;
begin
  SetLength(Result, FRequestInfo.Cookies.Count);
  for LIndex := 0 to High(Result) do
  begin
    Result[LIndex].Name := FRequestInfo.Cookies[LIndex].CookieName;
    Result[LIndex].Value := FRequestInfo.Cookies[LIndex].Value;
  end;
end;

function TMARSIdRequest.GetDate: TDateTime;
var
  LDate: string;
begin
  LDate := GetHeaderParamValue('Date');
  if LDate = '' then
    Result := -1
  else
    Result := GMTToLocalDateTime(LDate);
end;

function TMARSIdRequest.GetFilesCount: Integer;
begin
  Result := Length(FFiles);
end;

function TMARSIdRequest.GetFormFileParam(const AIndex: Integer; out AFieldName,
  AFileName: string; out ABytes: TBytes; out AContentType: string): Boolean;
begin
  Result := (AIndex >= 0) and (AIndex < Length(FFiles));
  if Result then
  begin
    AFieldName := FFiles[AIndex].FieldName;
    AFileName := FFiles[AIndex].FileName;
    ABytes := FFiles[AIndex].Bytes;
    AContentType := FFiles[AIndex].ContentType;
  end;
end;

function TMARSIdRequest.GetFormFileParamIndex(const AName: string): Integer;
var
  LIndex: Integer;
begin
  for LIndex := 0 to Length(FFiles) - 1 do
    if SameText(FFiles[LIndex].FieldName, AName) then
      Exit(LIndex);
  Result := -1;
end;

function TMARSIdRequest.GetFormParamCount: Integer;
begin
  Result := FContentFields.Count;
end;

function TMARSIdRequest.GetFormParamIndex(const AName: string): Integer;
begin
  Result := FContentFields.IndexOfName(AName);
end;

function TMARSIdRequest.GetFormParamName(const AIndex: Integer): string;
begin
  Result := FContentFields.Names[AIndex];
end;

function TMARSIdRequest.GetFormParams: string;
begin
  Result := FContentFields.Text;
end;

function TMARSIdRequest.GetFormParamValue(const AIndex: Integer): string;
begin
  Result := FContentFields.ValueFromIndex[AIndex];
end;

function TMARSIdRequest.GetFormParamValue(const AName: string): string;
begin
  Result := FContentFields.Values[AName];
end;

function TMARSIdRequest.GetHeaderParamCount: Integer;
begin
  Result := FRequestInfo.RawHeaders.Count;
end;

function TMARSIdRequest.GetHeaderParamIndex(const AName: string): Integer;
begin
  Result := FRequestInfo.RawHeaders.IndexOfName(AName);
end;

function TMARSIdRequest.GetHeaderParamName(const AIndex: Integer): string;
begin
  Result := FRequestInfo.RawHeaders.Names[AIndex];
end;

function TMARSIdRequest.GetHeaderParamValue(const AHeaderName: string): string;
begin
  Result := FRequestInfo.RawHeaders.Values[AHeaderName];
end;

function TMARSIdRequest.GetHeaderParamValue(const AIndex: Integer): string;
begin
  Result := FRequestInfo.RawHeaders.Values[GetHeaderParamName(AIndex)];
end;

function TMARSIdRequest.GetHeaders: TMARSHeaders;
var
  LIndex: Integer;
begin
  SetLength(Result, GetHeaderParamCount);
  for LIndex := 0 to High(Result) do
  begin
    Result[LIndex].Name := GetHeaderParamName(LIndex);
    Result[LIndex].Value := GetHeaderParamValue(LIndex);
  end;
end;

function TMARSIdRequest.GetHostName: string;
begin
  Result := FRequestInfo.Host;
end;

function TMARSIdRequest.GetIsSecure: Boolean;
begin
  // TLS: an SSL IOHandler not in pass-through mode (as TMARSIdHTTPAppRequest.IsSecure)
  Result := Assigned(FContext) and Assigned(FContext.Connection)
    and (FContext.Connection.IOHandler is TIdSSLIOHandlerSocketBase)
    and not TIdSSLIOHandlerSocketBase(FContext.Connection.IOHandler).PassThrough;
end;

function TMARSIdRequest.GetMethod: string;
begin
  Result := FRequestInfo.Command;
end;

function TMARSIdRequest.GetPort: Integer;
begin
  Result := FContext.Binding.Port;
end;

function TMARSIdRequest.GetQueryFields: TArray<string>;
begin
  Result := FQueryFields.ToStringArray;
end;

function TMARSIdRequest.GetQueryParamCount: Integer;
begin
  Result := FQueryFields.Count;
end;

function TMARSIdRequest.GetQueryParamIndex(const AName: string): Integer;
begin
  Result := FQueryFields.IndexOfName(AName);
end;

function TMARSIdRequest.GetQueryParamName(const AIndex: Integer): string;
begin
  Result := FQueryFields.Names[AIndex];
end;

function TMARSIdRequest.GetQueryParams: TMARSQueryParams;
var
  LIndex: Integer;
begin
  SetLength(Result, FQueryFields.Count);
  for LIndex := 0 to High(Result) do
  begin
    Result[LIndex].Name := FQueryFields.Names[LIndex];
    Result[LIndex].Value := FQueryFields.ValueFromIndex[LIndex];
  end;
end;

function TMARSIdRequest.GetQueryParamValue(const AIndex: Integer): string;
begin
  Result := FQueryFields.ValueFromIndex[AIndex];
end;

function TMARSIdRequest.GetQueryParamValue(const AName: string): string;
begin
  Result := FQueryFields.Values[AName];
end;

function TMARSIdRequest.GetQueryString: string;
begin
  Result := FRequestInfo.QueryParams;
end;

function TMARSIdRequest.GetRawContent: TBytes;
begin
  Result := FRawContent;
end;

function TMARSIdRequest.GetRawPath: string;
begin
  // the request-target without the query (URI), the absolute-form as the origin-form (#30)
  Result := TMARSURL.OriginForm(FRequestInfo.URI);
end;

function TMARSIdRequest.GetRemoteIP: string;
begin
  Result := FRequestInfo.RemoteIP;
end;

function TMARSIdRequest.GetUserAgent: string;
begin
  Result := FRequestInfo.UserAgent;
end;

{ TMARSIdResponse }

constructor TMARSIdResponse.Create(AResponseInfo: TIdHTTPResponseInfo);
begin
  inherited Create;
  FResponseInfo := AResponseInfo;
  FResponseInfo.FreeContentStream := True;
end;

function TMARSIdResponse.GetContent: string;
begin
  Result := FResponseInfo.ContentText;
end;

function TMARSIdResponse.GetContentEncoding: string;
begin
  Result := FResponseInfo.ContentEncoding;
end;

function TMARSIdResponse.GetContentLength: Integer;
begin
  Result := FResponseInfo.ContentLength;
end;

function TMARSIdResponse.GetContentStream: TStream;
begin
  Result := FResponseInfo.ContentStream;
end;

function TMARSIdResponse.GetContentType: string;
begin
  Result := FResponseInfo.ContentType;
end;

function TMARSIdResponse.GetReasonString: string;
begin
  Result := FResponseInfo.ResponseText;
end;

function TMARSIdResponse.GetStatusCode: Integer;
begin
  Result := FResponseInfo.ResponseNo;
end;

procedure TMARSIdResponse.RedirectTo(const AURL: string);
begin
  FResponseInfo.Redirect(AURL);
end;

procedure TMARSIdResponse.SetContent(const AContent: string);
begin
  FResponseInfo.ContentText := AContent;
end;

procedure TMARSIdResponse.SetContentEncoding(const AContentEncoding: string);
begin
  FResponseInfo.ContentEncoding := AContentEncoding;
end;

procedure TMARSIdResponse.SetContentLength(const ALength: Integer);
begin
  FResponseInfo.ContentLength := ALength;
end;

procedure TMARSIdResponse.SetContentStream(const AContentStream: TStream);
begin
  // Indy owns the content stream (FreeContentStream); as with TWebResponse, the previous one
  // is not freed (i.e. the compression hook frees it)
  FResponseInfo.ContentStream := AContentStream;
end;

procedure TMARSIdResponse.SetContentType(const AContentType: string);
begin
  FResponseInfo.ContentType := AContentType;
end;

procedure TMARSIdResponse.SetCookie(const AName, AValue, ADomain, APath: string;
  const AExpiration: TDateTime; const ASecure: Boolean);
begin
  // HttpOnly, as with the other hosts: the token cookie must not be readable by scripts
  SetCookie(AName, AValue, ADomain, APath, AExpiration, ASecure, True, TMARSCookieSameSite.Unspecified);
end;

procedure TMARSIdResponse.SetCookie(const AName, AValue, ADomain, APath: string;
  const AExpiration: TDateTime; const ASecure, AHttpOnly: Boolean;
  const ASameSite: TMARSCookieSameSite);
begin
  FResponseInfo.CustomHeaders.AddValue('Set-Cookie'
    , SetCookieHeaderValue(AName, AValue, ADomain, APath, AExpiration, ASecure, AHttpOnly, ASameSite));
end;

procedure TMARSIdResponse.SetHeader(const AName, AValue: string);
begin
  FResponseInfo.CustomHeaders.Values[AName] := AValue;
end;

procedure TMARSIdResponse.SetReasonString(const AReasonString: string);
begin
  FResponseInfo.ResponseText := AReasonString;
end;

procedure TMARSIdResponse.SetStatusCode(const AStatusCode: Integer);
begin
  FResponseInfo.ResponseNo := AStatusCode;
end;

{ TMARShttpServerIndyNative }

constructor TMARShttpServerIndyNative.Create(AEngine: IMARSEngine);
begin
  inherited Create(nil);
  FEngine := AEngine;
  ParseParams := False; // MARS reads the query and the form (TMARSIdRequest)
end;

function TMARShttpServerIndyNative.DoParseAuthentication(ASender: TIdContext;
  const AAuthType, AAuthData: String; var VUsername, VPassword: String): Boolean;
begin
  // Indy answers 401 to a scheme it does not know: let the JWT Bearer one through (MARS checks it)
  Result := SameText(AAuthType, 'Bearer')
    or inherited DoParseAuthentication(ASender, AAuthType, AAuthData, VUsername, VPassword);
end;

destructor TMARShttpServerIndyNative.Destroy;
begin
  Active := False;
  FEngine := nil;
  inherited;
end;

procedure TMARShttpServerIndyNative.DoCommandGet(AContext: TIdContext;
  ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
begin
  inherited;
  if Assigned(FBeforeCommandGet) then
    if not FBeforeCommandGet(AContext, ARequestInfo, AResponseInfo) then
      Exit;
  if not FEngine.HandleRequest(TMARSIdRequest.Create(AContext, ARequestInfo), TMARSIdResponse.Create(AResponseInfo)) then
  begin
    AResponseInfo.ContentType := 'application/json';
    AResponseInfo.ContentText :=
      '{"success": false, "details": {"error": "Request not found", "pathinfo": "' + ARequestInfo.Document + '"}}';
  end;
end;

procedure TMARShttpServerIndyNative.DoCommandOther(AContext: TIdContext;
  ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
begin
  inherited;
  DoCommandGet(AContext, ARequestInfo, AResponseInfo);
end;

function TMARShttpServerIndyNative.IsRequestTooLarge(const AHeaders: TIdHeaderList): Boolean;
begin
  Result := (FMaxRequestSize > 0)
    and (StrToInt64Def(Trim(AHeaders.Values['Content-Length']), 0) > FMaxRequestSize);
end;

function TMARShttpServerIndyNative.DoHeadersAvailable(ASender: TIdContext; const AUri: string;
  AHeaders: TIdHeaderList): Boolean;
begin
  Result := inherited DoHeadersAvailable(ASender, AUri, AHeaders) and not IsRequestTooLarge(AHeaders);
end;

procedure TMARShttpServerIndyNative.DoHeadersBlocked(ASender: TIdContext; AHeaders: TIdHeaderList;
  var VResponseNo: Integer; var VResponseText, VContentText: string);
begin
  inherited;
  if IsRequestTooLarge(AHeaders) then
  begin
    VResponseNo := 413;
    VResponseText := 'Payload Too Large';
    VContentText := Format('Request larger than %d bytes', [FMaxRequestSize]);
  end;
end;

procedure TMARShttpServerIndyNative.CreatePostStream(ASender: TIdContext; AHeaders: TIdHeaderList;
  var VPostStream: TStream);
begin
  inherited;
  if (VPostStream = nil) and (FMaxRequestSize > 0) then
    VPostStream := TMARSLimitedMemoryStream.Create(FMaxRequestSize);
end;

procedure TMARShttpServerIndyNative.DoException(AContext: TIdContext; AException: Exception);
begin
  inherited;
  if Assigned(FEngine) and Assigned(FEngine.OnException) then
    FEngine.OnException(AException);
end;

function TMARShttpServerIndyNative.GetUpTime: TTimeSpan;
begin
  if Active then
    Result := TTimeSpan.FromSeconds(SecondsBetween(FStartedAt, Now))
  else if FStoppedAt > 0 then
    Result := TTimeSpan.FromSeconds(SecondsBetween(FStartedAt, FStoppedAt))
  else
    Result := TTimeSpan.Zero;
end;

function TMARShttpServerIndyNative.DoQuerySSLPort(APort: TIdPort): Boolean;
begin
  if Assigned(QuerySSLPortFunc) then
    Result := QuerySSLPortFunc(APort)
  else
    Result := Assigned(FEngine) and (APort = FEngine.PortSSL);
end;

function TMARShttpServerIndyNative.GetSSLIOHandler: TIdServerIOHandlerSSLOpenSSL;
begin
  if not Assigned(IOHandler) then
  begin
    IOHandler := TIdServerIOHandlerSSLOpenSSL.Create(Self);
    FIOHandlerByMARS := True;
    FIOHandlerFromFactory := False;
  end;
  if not (IOHandler is TIdServerIOHandlerSSLOpenSSL) then
    raise EMARSException.CreateFmt('SSLIOHandler: the IOHandler of the server is a %s, not Indy''s '
      + 'TIdServerIOHandlerSSLOpenSSL; use the IOHandler property', [IOHandler.ClassName]);
  Result := TIdServerIOHandlerSSLOpenSSL(IOHandler);
end;

function TMARShttpServerIndyNative.CreateSSLIOHandler: TIdServerIOHandlerSSLBase;
var
  LFactory: TMARSNativeSSLIOHandlerFactory;
begin
  LFactory := FSSLIOHandlerFactory;
  if not Assigned(LFactory) then
    LFactory := DefaultSSLIOHandlerFactory;

  FIOHandlerFromFactory := Assigned(LFactory);
  if FIOHandlerFromFactory then
  begin
    Result := LFactory(Self);
    if not Assigned(Result) then
      raise EMARSException.Create('The SSL IOHandler factory of the Indy server returned nil');
  end
  else
    Result := TIdServerIOHandlerSSLOpenSSL.Create(Self);
end;

procedure TMARShttpServerIndyNative.SetupSSLIOHandler;
var
  LParams: TMARSParameters;
begin
  LParams := FEngine.Parameters;
  SSLIOHandler.SSLOptions.RootCertFile := LParams.ByNameText('Indy.SSL.RootCertFile', 'localhost.pem').AsString;
  SSLIOHandler.SSLOptions.CertFile := LParams.ByNameText('Indy.SSL.CertFile', 'localhost.crt').AsString;
  SSLIOHandler.SSLOptions.KeyFile := LParams.ByNameText('Indy.SSL.KeyFile', 'localhost.key').AsString;
  SSLIOHandler.SSLOptions.Method := TIdSSLVersion(GetEnumValue(TypeInfo(TIdSSLVersion)
    , LParams.ByNameText('Indy.SSL.Version', 'sslvTLSv1_2').AsString));
  SSLIOHandler.SSLOptions.Mode := TIdSSLMode(GetEnumValue(TypeInfo(TIdSSLMode)
    , LParams.ByNameText('Indy.SSL.Mode', 'sslmServer').AsString));
end;

procedure TMARShttpServerIndyNative.SetupThreadPooling(const APoolSize: Integer);
var
  LScheduler: TIdSchedulerOfThreadPool;
begin
  if Assigned(Scheduler) then
  begin
    Scheduler.Free;
    Scheduler := nil;
  end;
  LScheduler := TIdSchedulerOfThreadPool.Create(Self);
  LScheduler.PoolSize := APoolSize;
  Scheduler := LScheduler;
  MaxConnections := LScheduler.PoolSize;
end;

procedure TMARShttpServerIndyNative.Shutdown;
begin
  inherited;
  Bindings.Clear;
  // the IOHandler created by MARS or by Indy; one assigned by the user stays (and is the user's)
  if Assigned(IOHandler) and not FKeepIOHandler then
  begin
    IOHandler.Free;
    IOHandler := nil;
  end;
  FIOHandlerByMARS := False;
  FIOHandlerFromFactory := False;
  FStoppedAt := Now;
end;

procedure TMARShttpServerIndyNative.Startup;
begin
  // an IOHandler assigned before starting, not by MARS, is the user's
  FKeepIOHandler := Assigned(IOHandler) and not FIOHandlerByMARS;

  Bindings.Clear;
  if FEngine.Port <> 0 then
    Bindings.Add.Port := FEngine.Port;

  if FEngine.PortSSL <> 0 then
  begin
    if not Assigned(IOHandler) then
    begin
      IOHandler := CreateSSLIOHandler;
      FIOHandlerByMARS := True;
    end;
    // Indy's OpenSSL IOHandler created by MARS: the Indy.SSL.* parameters (a factory or the user
    // configure their own IOHandler)
    if FIOHandlerByMARS and not FIOHandlerFromFactory and (IOHandler is TIdServerIOHandlerSSLOpenSSL) then
      SetupSSLIOHandler;
    Bindings.Add.Port := FEngine.PortSSL;
  end;

  AutoStartSession := False;
  SessionState := False;
  // Indy.KeepAlive parameter (default: the KeepAlive property, False): HTTP keep-alive. Each open
  // connection holds a thread of the pool (ThreadPoolSize is also the maximum of connections)
  KeepAlive := FEngine.Parameters.ByName('Indy.KeepAlive', KeepAlive).AsBoolean;
  SetupThreadPooling(FEngine.ThreadPoolSize);
  FMaxRequestSize := StrToInt64Def(FEngine.Parameters.ByName(MARS_MAX_REQUEST_SIZE_PARAM
    , MARS_MAX_REQUEST_SIZE_DEFAULT).ToString, MARS_MAX_REQUEST_SIZE_DEFAULT);
  FStartedAt := Now;
  FStoppedAt := 0;

  inherited;
end;

end.
