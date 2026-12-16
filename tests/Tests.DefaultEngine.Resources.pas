unit Tests.DefaultEngine.Resources;

interface

{$I MARS.inc}

uses
  System.SysUtils, System.Classes, System.JSON, System.Generics.Collections
  {$IFDEF MARS_FIREDAC}, Data.DB, FireDAC.Comp.Client{$ENDIF}
  {$IFDEF FPC}, Data.DB, Data.BufDataset{$ENDIF}
, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.URL
, MARS.Core.JSON, MARS.Core.Response
, MARS.WebServer.Resources
//, MARS.Core.Token
, MARS.OpenAPI.v3
, MARS.Metadata.Attributes, MARS.Core.Token.Resource
;

{$I MARS.FPC.RTTI.inc}

type
  TJSONOptionsRecord = record
    name: string;
    note: string; // left empty: shows the effect of JSON.SkipEmptyStrings
  end;

  TDateRecord = record
    when: TDateTime;
  end;

  // JSON serialization options from the application parameters (JSON.*)
  TOpenAPIPayload = record
    Name: string;
    Quantity: Integer;
  end;

  // request bodies without [Consumes]: documented anyway in the OpenAPI document
  [Path('openapibody')]
  TOpenAPIBodyResource = class
  public
    [POST]
    function Elabora([BodyParam] APayload: TOpenAPIPayload): Integer;

    [POST, Path('text')]
    function Text([BodyParam] AText: string): string;

    [POST, Path('form')]
    function Form([FormParam('name')] AName: string): string;

    [GET, Path('nobody')]
    function NoBody: string;

    // body read by the method itself, documented with [MetaRequestBody]
    [POST, Path('manualform'), Consumes(TMediaType.APPLICATION_FORM_URLENCODED_TYPE)
    , MetaRequestBody('Tests.DefaultEngine.Resources.TOpenAPIPayload', 'The payload')]
    function ManualForm: string;

    [POST, Path('manualjson'), MetaRequestBody('Tests.DefaultEngine.Resources.TOpenAPIPayload')]
    function ManualJSON: string;

    [POST, Path('manualwrong'), MetaRequestBody('No.Such.Type')]
    function ManualWrong: string;
  end;

  [Path('token')]
  TTestTokenResource = class(TMARSTokenResource);

  [Path('jsonoptions')]
  TJSONOptionsResource = class
  public
    [GET, Produces(TMediaType.APPLICATION_JSON)]
    function GetRecord: TJSONOptionsRecord;

    [GET, Path('skip'), Produces(TMediaType.APPLICATION_JSON), JSONSkipEmptyValues]
    function GetRecordSkip: TJSONOptionsRecord;

    // the reader uses the same options: JSON.DateIsUTC decides how "...Z" dates are read
    [POST, Path('hour'), Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.TEXT_PLAIN)]
    function PostHour([BodyParam] const AData: TDateRecord): string;
  end;

  // a JSON response with non-ASCII text (issue #208, JSON.EscapeNonASCII)
  [Path('unicodejson')]
  TUnicodeJSONResource = class
  public
    [GET, Produces(TMediaType.APPLICATION_JSON)]
    function GetContent: TJSONObject;
  end;

  [Path('helloworld')]
  THelloWorldResource = class
  private
  protected
  public
    [GET]
    function GetContent: string;
    [GET, Path('jsonp'), JSONP(True), Produces(TMediaType.APPLICATION_JSON)]
    function GetJSONP: TJSONObject;
  end;

  [Path('wildcard/{*}')]
  TWildcardResource = class
  private
  protected
  public
    [GET, Produces(TMediaType.TEXT_HTML)]
    function GetContent: string;
  end;

  // catch-all resource (SPA scenario: serve index.html for client-side routes)
  [Path('{*}')]
  TCatchAllResource = class
  private
  protected
  public
    [GET, Produces(TMediaType.TEXT_PLAIN)]
    function GetContent: string;
  end;

  // specific sibling of the catch-all: must win over '{*}' on /images/* URLs
  [Path('images/{*}')]
  TImagesResource = class
  private
  protected
  public
    [GET, Produces(TMediaType.TEXT_PLAIN)]
    function GetContent: string;
  end;

  // static files rooted at the test executable folder (files are created by the tests)
  [Path('static/{*}'), RootFolder('{bin}', False)]
  TStaticResource = class(TFileSystemResource)
  end;

  // same root, subfolders allowed
  [Path('statictree/{*}'), RootFolder('{bin}', True)]
  TStaticTreeResource = class(TFileSystemResource)
  end;

  // same root, no directory listing
  [Path('staticnolist/{*}'), RootFolder('{bin}', True), DirectoryListing(False)]
  TStaticNoListResource = class(TFileSystemResource)
  end;

  // same root, subfolders and dot-segments allowed (still confined to the root)
  [Path('staticdots/{*}'), RootFolder('{bin}', True), DotSegments]
  TStaticDotsResource = class(TFileSystemResource)
  end;

  // dot-segments allowed, root folder only
  [Path('staticdotsflat/{*}'), RootFolder('{bin}', False), DotSegments]
  TStaticDotsFlatResource = class(TFileSystemResource)
  end;

  // same root, files matching the mask are never served
  [Path('staticexclude/{*}'), RootFolder('{bin}', False), Exclude('*.secret')]
  TStaticExcludeResource = class(TFileSystemResource)
  end;

  TItem = record
    Id: Integer;
    Description: string;
  end;

  [Path('required'), Produces(TMediaType.TEXT_PLAIN)]
  TRequiredResource = class
  public
    [GET]
    function GetQuery([QueryParam, Required] name: string): string;

    [GET, Path('header')]
    function GetHeader([HeaderParam('X-Name'), Required] name: string): string;

    [POST, Consumes(TMediaType.APPLICATION_JSON)]
    function PostBody([BodyParam, Required] const AItem: TItem): string;
  end;

{$IF DEFINED(MARS_FIREDAC) or DEFINED(FPC)}
  {$IFDEF FPC}
  TFDMemTable = TBufDataset;
  {$ENDIF}

  // datasets from plain JSON
  [Path('datasets'), Produces(TMediaType.TEXT_PLAIN)]
  TDataSetsResource = class
  public
    [POST, Consumes(TMediaType.APPLICATION_JSON)]
    function One([BodyParam] const AData: TFDMemTable): string;
    [POST, Path('many'), Consumes(TMediaType.APPLICATION_JSON)]
    function Many([BodyParam] const AData: TArray<TFDMemTable>): string;
    [POST, Path('abstract'), Consumes(TMediaType.APPLICATION_JSON)]
    function Abstract([BodyParam] const AData: TDataSet): string;
{$IFDEF MARS_FIREDAC}
    // the native format of FireDAC
    [POST, Path('native'), Consumes(TMediaType.APPLICATION_JSON_FireDAC)]
    function Native([BodyParam] const AData: TArray<TFDMemTable>): string;
{$ENDIF}
  end;
{$ENDIF}

  // a TObjectList<T> body
  TListTag = class
  public
    Name: string;
  end;

  [Path('lists'), Produces(TMediaType.TEXT_PLAIN)]
  TListsResource = class
  public
    [POST, Consumes(TMediaType.APPLICATION_JSON)]
    function Names([BodyParam] const ATags: TObjectList<TListTag>): string;
  end;

  // the OpenAPI of JSON values and streams
  TOpenAPIJSONHolder = class
  public
    Value: TJSONValue;
    Obj: TJSONObject;
    Arr: TJSONArray;
    Data: TStream;
  end;

  // the OpenAPI of datasets and framework types: the JSON on the wire (#276)
  TDataRow = record
    Id: Integer;
    Name: string;
  end;

  TComponentHolder = class
  private
    FOnChange: TNotifyEvent;
  public
    Name: string;
    {$IFDEF MARS_FIREDAC}Rows: TFDMemTable;{$ENDIF}
    Owner: TComponent;
    Intf: IInterface;
    Ptr: Pointer;
    Kind: TClass;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

{$IFDEF MARS_FIREDAC}
  [Path('openapidata')]
  TOpenAPIDataResource = class
  public
    [GET, Path('query'), Produces(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON_FireDAC)]
    function Query: TFDQuery;
    [GET, Path('typed'), Produces(TMediaType.APPLICATION_JSON),
     MetaResult(TypeInfo(TDataRow), True, 'The rows')]
    function Typed: TFDMemTable;
    [GET, Path('single'), Produces(TMediaType.APPLICATION_JSON), MetaResult('Tests.DefaultEngine.Resources.TDataRow')]
    function Single: TJSONObject;
    [GET, Path('wrong'), Produces(TMediaType.APPLICATION_JSON), MetaResult('Nowhere.TNothing')]
    function Wrong: TFDMemTable;
    [GET, Path('sets'), Produces(TMediaType.APPLICATION_JSON)]
    function Sets: TArray<TFDMemTable>;
    // #318: with a wildcard Accept the first [Produces] must win over the (high affinity)
    // application/json-firedac writer of TArray<TFDDataSet>
    [GET, Path('summary'), Produces(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON_FireDAC)]
    function Summary: TArray<TFDMemTable>;
    [POST, Path('deltas'), Consumes(TMediaType.APPLICATION_JSON_FireDAC), Produces(TMediaType.APPLICATION_JSON)]
    function Deltas([BodyParam] const ADeltas: TArray<TFDMemTable>): Integer;
    [POST, Path('rows'), Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON)]
    function Rows([BodyParam] const ARows: TFDMemTable): Integer;
    [GET, Path('holder'), Produces(TMediaType.APPLICATION_JSON)]
    function Holder: TComponentHolder;
    // a method that reads the body by itself: its own Consumes (#277)
    [POST, Path('raw'), Consumes(TMediaType.TEXT_PLAIN), Produces(TMediaType.TEXT_PLAIN)]
    function Raw: string;
  end;
{$ENDIF}

  // request parameters of fields and properties of the resource, headers for the
  // documentation only ([MetaHeader])
  [Path('headers'), MetaHeader('X-Api-Key', 'The key of the client', True)]
  THeadersResource = class
  private
    [HeaderParam('X-Tenant'), Required, OAPIDescription('The tenant')]
    FTenant: string;
    FLanguage: string;
  public
    [QueryParam('lang'), MetaDescription('The language')]
    property Language: string read FLanguage write FLanguage;

    [GET, Produces(TMediaType.TEXT_PLAIN), MetaHeader('X-Trace', 'A trace id')]
    function Tenant: string;
    // a parameter of the method wins over the field with the same name
    [GET, Path('own'), Produces(TMediaType.TEXT_PLAIN)]
    function Own([HeaderParam('X-Tenant'), OAPIDescription('Own tenant')] const ATenant: string): string;
    // a [HeaderParam] wins over a [MetaHeader] with the same name
    [GET, Path('key'), Produces(TMediaType.TEXT_PLAIN)]
    function Key([HeaderParam('X-Api-Key')] const AKey: string): string;
  end;

  // the OpenAPI of authorization and of procedures
  [Path('openapicases')]
  TOpenAPICasesResource = class
  public
    // public
    [GET, PermitAll, Produces(TMediaType.TEXT_PLAIN)]
    function Anyone: string;
    // admin
    [DELETE, RolesAllowed('admin')]
    procedure Remove;
    // a token, any role: [Authenticated], or PermitAll with roles
    [GET, Path('signed'), Authenticated, Produces(TMediaType.TEXT_PLAIN)]
    function Signed: string;
    [GET, Path('anytoken'), RolesAllowed('admin'), PermitAll, Produces(TMediaType.TEXT_PLAIN)]
    function AnyToken: string;
    [GET, Path('holder'), Produces(TMediaType.APPLICATION_JSON)]
    function Holder: TOpenAPIJSONHolder;
  end;

  [Path('item'), Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON)]
  TItemResource = class
  private
  protected
  public
    [POST]
    function ConsumeAll([BodyParam] const AData: TArray<TItem>): Integer;

    [POST, Path('/single')]
    function ConsumeOne([BodyParam] const AItem: TItem): Integer;

    [GET, Path('/{id}')]
    function Retrieve([PathParam] id: Integer): TItem;

    [GET]
    function RetrieveAll: TArray<TItem>;

    // HTTP QUERY: safe request whose query is carried in the body
    [QUERY]
    function Search([BodyParam] const AFilter: TItem): TArray<TItem>;
  end;


implementation

uses
  MARS.Core.Registry
;

{ TWildcardResource }

function TWildcardResource.GetContent: string;
begin
  Result :=
    '''
    <html>
      <head></head>
      <body>
        <h1>It works!</h1>
      </body>
    </html>
    ''';
end;

{ TCatchAllResource }

function TCatchAllResource.GetContent: string;
begin
  Result := 'catch-all';
end;

{ TImagesResource }

function TImagesResource.GetContent: string;
begin
  Result := 'images';
end;

{ THelloWorldResource }

{ TOpenAPIBodyResource }

function TOpenAPIBodyResource.Elabora(APayload: TOpenAPIPayload): Integer;
begin
  Result := APayload.Quantity;
end;

function TOpenAPIBodyResource.Form(AName: string): string;
begin
  Result := AName;
end;

function TOpenAPIBodyResource.ManualForm: string;
begin
  Result := '';
end;

function TOpenAPIBodyResource.ManualJSON: string;
begin
  Result := '';
end;

function TOpenAPIBodyResource.ManualWrong: string;
begin
  Result := '';
end;

function TOpenAPIBodyResource.NoBody: string;
begin
  Result := '';
end;

function TOpenAPIBodyResource.Text(AText: string): string;
begin
  Result := AText;
end;

{ TJSONOptionsResource }

function TJSONOptionsResource.GetRecord: TJSONOptionsRecord;
begin
  Result.name := 'MARS';
  Result.note := '';
end;

function TJSONOptionsResource.GetRecordSkip: TJSONOptionsRecord;
begin
  Result := GetRecord;
end;

function TJSONOptionsResource.PostHour(const AData: TDateRecord): string;
begin
  Result := FormatDateTime('hh', AData.when);
end;

{ TUnicodeJSONResource }

function TUnicodeJSONResource.GetContent: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('name', #$0413#$0430#$0440#$0434#$0435#$0440#$043E); // Cyrillic
end;

function THelloWorldResource.GetJSONP: TJSONObject;
begin
  Result := TJSONObject.Create;
end;

function THelloWorldResource.GetContent: string;
begin
  Result := 'Hello, world!';
end;

{ TItemResource }

function TItemResource.ConsumeAll(const AData: TArray<TItem>): Integer;
begin
  Result := Length(AData);
end;

function TItemResource.ConsumeOne(const AItem: TItem): Integer;
begin
  Result := AItem.Id;
end;

function TItemResource.Retrieve(id: Integer): TItem;
begin
  Result := Default(TItem);
  Result.Id := id;
  Result.Description := 'Item #' + id.ToString;
end;

function TItemResource.RetrieveAll: TArray<TItem>;
var
  LItem1: TItem;
begin
  LItem1 := Default(TItem);
  LItem1.Id := 1;
  LItem1.Description := 'Item #1';
  Result := [
    LItem1
  ];
end;

function TItemResource.Search(const AFilter: TItem): TArray<TItem>;
var
  LItem: TItem;
begin
  Result := [];
  for LItem in RetrieveAll do
    if LItem.Description.Contains(AFilter.Description) then
      Result := Result + [LItem];
end;

{ TRequiredResource }

{$IF DEFINED(MARS_FIREDAC) or DEFINED(FPC)}
{ TDataSetsResource }

function DescribeDataSet(const ADataSet: TDataSet): string;
var
  LField: TField;
begin
  // name: records; the first record, field=value
  Result := ADataSet.Name + ':' + ADataSet.RecordCount.ToString;
  ADataSet.First;
  for LField in ADataSet.Fields do
    Result := Result + ' ' + LField.FieldName + '=' + LField.AsString;
end;

function TDataSetsResource.One(const AData: TFDMemTable): string;
begin
  Result := DescribeDataSet(AData);
end;

function TDataSetsResource.Many(const AData: TArray<TFDMemTable>): string;
var
  LDataSet: TFDMemTable;
begin
  Result := '';
  for LDataSet in AData do
    Result := Result + DescribeDataSet(LDataSet) + ';';
end;

function TDataSetsResource.Abstract(const AData: TDataSet): string;
begin
  Result := 'unreachable';
end;

{$IFDEF MARS_FIREDAC}
function TDataSetsResource.Native(const AData: TArray<TFDMemTable>): string;
var
  LDataSet: TFDMemTable;
begin
  Result := '';
  for LDataSet in AData do
    Result := Result + DescribeDataSet(LDataSet) + ';';
end;
{$ENDIF}

{$ENDIF}

{ TListsResource }

function TListsResource.Names(const ATags: TObjectList<TListTag>): string;
var
  LTag: TListTag;
begin
  Result := '';
  for LTag in ATags do
    Result := Result + LTag.Name + ';';
end;

{ TOpenAPICasesResource }

function TOpenAPICasesResource.Anyone: string;
begin
  Result := 'anyone';
end;

procedure TOpenAPICasesResource.Remove;
begin
end;

function TOpenAPICasesResource.Signed: string;
begin
  Result := 'signed';
end;

function TOpenAPICasesResource.AnyToken: string;
begin
  Result := 'any token';
end;

function TOpenAPICasesResource.Holder: TOpenAPIJSONHolder;
begin
  Result := TOpenAPIJSONHolder.Create;
end;

function TRequiredResource.GetQuery(name: string): string;
begin
  Result := 'query ' + name;
end;

function TRequiredResource.GetHeader(name: string): string;
begin
  Result := 'header ' + name;
end;

function TRequiredResource.PostBody(const AItem: TItem): string;
begin
  Result := 'body ' + AItem.Description;
end;

{ THeadersResource }

function THeadersResource.Tenant: string;
begin
  Result := FTenant;
end;

function THeadersResource.Own(const ATenant: string): string;
begin
  Result := ATenant;
end;

function THeadersResource.Key(const AKey: string): string;
begin
  Result := AKey;
end;

{$IFDEF MARS_FIREDAC}
{ TOpenAPIDataResource }

// the documentation only: never called
function TOpenAPIDataResource.Query: TFDQuery;
begin
  Result := nil;
end;

function TOpenAPIDataResource.Typed: TFDMemTable;
begin
  Result := nil;
end;

function TOpenAPIDataResource.Single: TJSONObject;
begin
  Result := nil;
end;

function TOpenAPIDataResource.Wrong: TFDMemTable;
begin
  Result := nil;
end;

function TOpenAPIDataResource.Sets: TArray<TFDMemTable>;
begin
  Result := [];
end;

function TOpenAPIDataResource.Summary: TArray<TFDMemTable>;
begin
  Result := [];
end;

function TOpenAPIDataResource.Deltas(const ADeltas: TArray<TFDMemTable>): Integer;
begin
  Result := Length(ADeltas);
end;

function TOpenAPIDataResource.Rows(const ARows: TFDMemTable): Integer;
begin
  Result := 0;
end;

function TOpenAPIDataResource.Holder: TComponentHolder;
begin
  Result := nil;
end;

function TOpenAPIDataResource.Raw: string;
begin
  Result := '';
end;
{$ENDIF}

initialization
  // named by [MetaRequestBody] (FPC has no TRttiContext.FindType)
  RegisterMetaType('Tests.DefaultEngine.Resources.TOpenAPIPayload', TypeInfo(TOpenAPIPayload));
  MARSRegister([TRequiredResource, TOpenAPICasesResource, TListsResource]);
  {$IF DEFINED(MARS_FIREDAC) or DEFINED(FPC)}MARSRegister(TDataSetsResource);{$ENDIF}
  {$IFDEF MARS_FIREDAC}MARSRegister(TOpenAPIDataResource);{$ENDIF}
  MARSRegister(THeadersResource);
  MARSRegister([THelloWorldResource, TUnicodeJSONResource, TJSONOptionsResource, TOpenAPIBodyResource, TTestTokenResource, TWildcardResource, TItemResource
  , TCatchAllResource, TImagesResource, TStaticResource, TStaticTreeResource, TStaticNoListResource
  , TStaticDotsResource, TStaticDotsFlatResource, TStaticExcludeResource]);

end.
