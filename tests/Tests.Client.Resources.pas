unit Tests.Client.Resources;

{$I MARS.inc}

interface

uses
  System.SysUtils, System.Classes
{$IFDEF MARS_FIREDAC}, FireDAC.Comp.Client, FireDAC.Comp.DataSet, MARS.Data.FireDAC.Utils{$ENDIF}
, MARS.OpenAPI.Elements, MARS.Metadata.Attributes
, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.URL
, MARS.Core.JSON, MARS.Core.Response
, MARS.Core.RequestAndResponse.Interfaces, MARS.Core.Utils
//, MARS.Core.Token
;

{$I MARS.FPC.RTTI.inc}

type
  TRequestDump = record
    Accept: string;
    ContentType: string;
    // the X-Probe header, (absent) when not sent
    XProbe: string;
  end;

  // a record with a date (Tests.JSONDateIsUTC)
  TDatedRecord = record
    Name: string;
    At: TDateTime;
  end;

  TLoginData = record
    username: string;
    password: string;
  end;

  TLoginResult = record
    name: string;
    Token: string;
  end;

  [Path('test')]
  TTestResource = class
  protected
    [Context] FRequest: IMARSRequest;
  public
    [GET, Path('helloworld')]
    function GetHelloWorld: string;

    [GET, Path('requestDump')]
    function GetRequestDump: TRequestDump;

    // HTTP QUERY: the filter travels in the body
    [QUERY, Path('search')]
    function Search([BodyParam] const AFilter: string): string;

    // client log tests
    [POST, Path('login'), Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON)]
    function Login([BodyParam] const AData: TLoginData): TLoginResult;
    // arrays of records (POST<R> and PUT<R> of TMARSClientResourceJSON with a TArray<R>)
    [POST, Path('logins'), Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON)]
    function Logins([BodyParam] const AData: TArray<TLoginData>): TArray<TLoginResult>;
    [PUT, Path('logins'), Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON)]
    function PutLogins([BodyParam] const AData: TArray<TLoginData>): TArray<TLoginResult>;

    [GET, Path('notfound'), Produces(TMediaType.TEXT_PLAIN)]
    function GetNotFound: string;

    [GET, Path('big'), Produces(TMediaType.TEXT_PLAIN)]
    function GetBig: string;

    // a form (TMARSClientResourceFormUrlEncoded)
    [POST, Path('form'), Consumes(TMediaType.APPLICATION_FORM_URLENCODED_TYPE), Produces(TMediaType.TEXT_PLAIN)]
    function PostForm([FormParam('name')] const AName: string): string;
    [PUT, Path('form'), Consumes(TMediaType.APPLICATION_FORM_URLENCODED_TYPE), Produces(TMediaType.TEXT_PLAIN)]
    function PutForm([FormParam('name')] const AName: string; [FormParam('city')] const ACity: string): string;
    // field=value| for each field, field:file name:content type:content| for each file
    [POST, Path('upload'), Consumes(TMediaType.MULTIPART_FORM_DATA), Produces(TMediaType.TEXT_PLAIN)]
    function Upload([FormParams] const AParams: TArray<TFormParam>): string;

    // the same record, its date as UTC or as a local time (#111)
    [GET, Path('dates/utc'), JSONDateIsUTC, Produces(TMediaType.APPLICATION_JSON)]
    function GetDateUTC: TDatedRecord;
    [GET, Path('dates/local'), JSONDateIsUTC(False), Produces(TMediaType.APPLICATION_JSON)]
    function GetDateLocal: TDatedRecord;

    // COM in the thread of the request: 'initialized' when the engine did it (COM.Initialize)
    [GET, Path('com'), Produces(TMediaType.TEXT_PLAIN)]
    function GetCOM: string;
  end;


  // the documentation of the application with Stoplight Elements (Tests.OpenAPIElements)
  [Path('docs'), MetaVisible(False)]
  TDocsResource = class(TOpenAPIElementsResource);

{$IFDEF MARS_FIREDAC}
  // the dates of a database table, for the FireDAC client components (Tests.Client.FireDAC): the
  // datasets in the native format, their deltas applied as a FireDAC server does, plain JSON
  [Path('fddates')]
  TFDDatesResource = class
  public
    // a new DATES table with two rows
    [POST, Path('reset')]
    procedure Reset;

    [GET, Produces(TMediaType.APPLICATION_JSON_FireDAC)]
    function GetDates: TFDDataSet;

    [GET, Path('plain'), Produces(TMediaType.APPLICATION_JSON)]
    function GetPlain: TFDDataSet;

    [POST, Consumes(TMediaType.APPLICATION_JSON_FireDAC), Produces(TMediaType.APPLICATION_JSON)]
    function ApplyDeltas([BodyParam] const ADeltas: TArray<TFDMemTable>): TArray<TMARSFDApplyUpdatesRes>;
  end;
{$ENDIF}

implementation

uses
  System.IOUtils, System.DateUtils, System.Variants
{$IFDEF MSWINDOWS}, Winapi.Windows, Winapi.ActiveX{$ENDIF}
{$IFDEF MARS_FIREDAC}
, FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Def, FireDAC.Stan.Async, FireDAC.DApt, FireDAC.DApt.Intf
, FireDAC.Phys.SQLite
, MARS.Data.FireDAC
{$ENDIF}
, MARS.Core.Registry, MARS.Core.Exceptions
;

{$IFDEF MARS_FIREDAC}
var
  GDatesConnection: TFDConnection = nil;

function DatesQuery(const AName: string): TFDQuery;
begin
  if not Assigned(GDatesConnection) then
  begin
    GDatesConnection := TFDConnection.Create(nil);
    GDatesConnection.DriverName := 'SQLite';
    GDatesConnection.Params.Database := TPath.Combine(TPath.GetTempPath, 'MARSTestsFDDates.sqlite');
    GDatesConnection.LoginPrompt := False;
  end;
  Result := TFDQuery.Create(nil);
  Result.Name := AName;
  Result.Connection := GDatesConnection;
  Result.SQL.Text := 'select * from DATES order by ID';
end;

{$ENDIF}

{ TTestResource }

function TTestResource.GetHelloWorld: string;
begin
  Result := 'Hello World!';
end;

function TTestResource.Login(const AData: TLoginData): TLoginResult;
begin
  Result.name := AData.username;
  Result.Token := 'server-issued-token';
end;

function TTestResource.Logins(const AData: TArray<TLoginData>): TArray<TLoginResult>;
var
  LIndex: Integer;
begin
  SetLength(Result, Length(AData));
  for LIndex := 0 to High(AData) do
    Result[LIndex] := Login(AData[LIndex]);
end;

function TTestResource.PutLogins(const AData: TArray<TLoginData>): TArray<TLoginResult>;
begin
  Result := Logins(AData);
end;

function TTestResource.GetNotFound: string;
begin
  raise EMARSHttpException.Create('nothing here', 404);
end;

function TTestResource.PostForm(const AName: string): string;
begin
  Result := 'form: ' + AName;
end;

function TTestResource.PutForm(const AName, ACity: string): string;
begin
  Result := 'put: ' + AName + ', ' + ACity;
end;

function TTestResource.Upload(const AParams: TArray<TFormParam>): string;
var
  LParam: TFormParam;
  LFile: TFormParamFile;
begin
  Result := '';
  for LParam in AParams do
    if LParam.IsFile then
    begin
      LFile := LParam.AsFile;
      // the media type alone: Indy adds a charset to text/*
      Result := Result + Format('%s:%s:%s:%s|', [LParam.FieldName, LFile.FileName
        , Trim(Copy(LFile.ContentType + ';', 1, Pos(';', LFile.ContentType + ';') - 1))
        , TEncoding.UTF8.GetString(LFile.Bytes)]);
    end
    else
      Result := Result + LParam.FieldName + '=' + LParam.Value.ToString + '|';
end;

function TTestResource.GetDateUTC: TDatedRecord;
begin
  Result.Name := 'utc';
  Result.At := EncodeDateTime(2026, 7, 15, 9, 30, 0, 0);
end;

function TTestResource.GetDateLocal: TDatedRecord;
begin
  Result.Name := 'local';
  Result.At := EncodeDateTime(2026, 7, 15, 9, 30, 0, 0);
end;

function TTestResource.GetCOM: string;
{$IFDEF MSWINDOWS}
var
  LResult: HRESULT;
begin
  // S_FALSE: COM was already initialized in this thread (multithreaded apartment)
  LResult := CoInitializeEx(nil, COINIT_MULTITHREADED);
  if Succeeded(LResult) then
    CoUninitialize;
  if LResult = S_FALSE then
    Result := 'initialized'
  else
    Result := 'not initialized';
end;
{$ELSE}
begin
  Result := 'not Windows';
end;
{$ENDIF}

function TTestResource.GetBig: string;
begin
  Result := StringOfChar('x', 100000);
end;

function TTestResource.Search(const AFilter: string): string;
begin
  Result := 'found: ' + AFilter;
end;

function TTestResource.GetRequestDump: TRequestDump;
begin
  Result.Accept := FRequest.Accept;
  Result.ContentType := FRequest.GetHeaderParamValue('ContentType');
  if FRequest.GetHeaderParamIndex('X-Probe') < 0 then
    Result.XProbe := '(absent)'
  else
    Result.XProbe := FRequest.GetHeaderParamValue('X-Probe');
end;

{$IFDEF MARS_FIREDAC}
{ TFDDatesResource }

procedure TFDDatesResource.Reset;
var
  LQuery: TFDQuery;
begin
  LQuery := DatesQuery('dates');
  try
    GDatesConnection.ExecSQL('drop table if exists DATES');
    GDatesConnection.ExecSQL('create table DATES (ID integer primary key, NAME varchar(20), BORN date, '
      + 'AT datetime, ENDDATE date, QTY integer, PRICE float)');
    LQuery.Open;
    LQuery.AppendRecord([1, 'Ann', EncodeDate(1990, 5, 1), EncodeDateTime(2026, 7, 15, 9, 30, 0, 0), Null,
      Null, Null]);
    // a zero date, zero numbers: not nulls
    LQuery.AppendRecord([2, 'Bob', EncodeDate(1985, 12, 31), EncodeDateTime(2026, 10, 12, 18, 0, 0, 0), TDateTime(0),
      0, 0.0]);
  finally
    LQuery.Free;
  end;
end;

function TFDDatesResource.GetDates: TFDDataSet;
begin
  Result := DatesQuery('dates');
  try
    TFDQuery(Result).Open;
  except
    Result.Free;
    raise;
  end;
end;

function TFDDatesResource.GetPlain: TFDDataSet;
begin
  Result := GetDates;
end;

function TFDDatesResource.ApplyDeltas(const ADeltas: TArray<TFDMemTable>): TArray<TMARSFDApplyUpdatesRes>;
var
  LQuery: TFDQuery;
  LAdapter: TFDTableAdapter;
  LTable: TMARSFDMemTable;
begin
  // as TMARSFireDAC.ApplyUpdates
  Result := [];
  for var LDelta in ADeltas do
  begin
    LQuery := DatesQuery(LDelta.Name);
    LAdapter := TFDTableAdapter.Create(nil);
    LTable := TMARSFDMemTable.Create(nil);
    try
      LAdapter.SelectCommand := LQuery.Command;
      LAdapter.UpdateTableName := 'DATES';
      LTable.Name := LDelta.Name;
      LTable.ResourceOptions.StoreItems := [siMeta, siDelta];
      LTable.CachedUpdates := True;
      LTable.Adapter := LAdapter;
      LTable.Data := LDelta.Data;
      LTable.ApplyUpdates(-1);
      Result := Result + [LTable.ApplyUpdatesRes];
    finally
      LTable.Free;
      LAdapter.Free;
      LQuery.Free;
    end;
  end;
end;

{$ENDIF}

initialization
  MARSRegister(TTestResource);
{$IFDEF MARS_FIREDAC}
  MARSRegister(TFDDatesResource);
{$ENDIF}
  MARSRegister(TDocsResource);

finalization
{$IFDEF MARS_FIREDAC}
  FreeAndNil(GDatesConnection);
{$ENDIF}

end.
