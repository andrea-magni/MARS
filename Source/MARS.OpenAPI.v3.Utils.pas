unit MARS.OpenAPI.v3.Utils;

interface

{$I MARS.inc}

uses
  System.Classes, System.SysUtils, System.Rtti, System.TypInfo, MARS.Rtti.Utils
, MARS.OpenAPI.v3
, MARS.Core.Engine.Interfaces
, MARS.Core.Application.Interfaces
, MARS.Core.Activation.Interfaces, MARS.Utils.Parameters
, MARS.Metadata
;


type
  TOpenAPIHelper = class helper for TOpenAPI
  private
    procedure ReadBearerSecurityScheme(const AName: string; const AParams: TMARSParameters);
    procedure ReadCookieSecurityScheme(const AName: string; const AParams: TMARSParameters);
    procedure ReadInfoFromParams(const AParams: TMARSParameters);
    function AddServerFromEngine(const AEngine: IMARSEngine): TServer;
    procedure ReadApplication(const AApplicationMetadata: TMARSApplicationMetadata);
    // tag of the operations of a resource (or of a group of routes): its path, its name for an empty path
    function TagOf(const AResourceMetadata: TMARSResourceMetadata): string;
    procedure ReadOperation(const AOperation: TOperation;
      const AResourceMetadata: TMARSResourceMetadata; const AMethodMetadata: TMARSMethodMetadata);
    // media type of the request body of a method without Consumes ('' when it has no body)
    function DefaultRequestMediaType(const AMethodMetadata: TMARSMethodMetadata): string;
    function MediaTypeForBodyType(const AType: TRttiType): string;
    // the type of [MetaRequestBody] of the method, nil when absent or not found
    function RequestBodyTypeOf(const AMethodMetadata: TMARSMethodMetadata): TRttiType;
    // describes the request body with the type of [MetaRequestBody], if any
    procedure ApplyMetaRequestBody(const AMethodMetadata: TMARSMethodMetadata;
      const ARequestBody: TRequestBody; const AContent: TMediaTypeObj);
    // the schema of a body or a result of type AType in AMediaType: the JSON on the wire, so
    // datasets as their rows (JSON) or as their native format, other types as SetType (#276)
    procedure SetContentSchema(const ASchema: TSchema; const AMediaType: string; const AType: TRttiType);
    // datasets and arrays of datasets: False for other types
    function SetDataSetSchema(const ASchema: TSchema; const AMediaType: string; const AType: TRttiType): Boolean;
    // the JSON media types of a response, described by [MetaResult]: True when it did
    function ApplyMetaResult(const AMethodMetadata: TMARSMethodMetadata; const ASchema: TSchema;
      const AMediaType: string): Boolean;
  public
    class procedure FillSchemaForObjectOrRecord(const ASchema: TSchema; const AType: TRttiType; const AddTo: TOpenAPI);
    function EnsureTypeInComponentsSchemas(const AType: TRttiType): Boolean;
    function MARSKindToOpenAPIKind(const AString: string): string;
    function MARSDataTypeToOpenAPIType(const AType: TRttiType; const ARefPrefix: string = '#/components/schemas/'): string;
    // the QUERY operation exists since OpenAPI 3.2 (see the OpenAPI.openapi parameter)
    function SupportsQueryOperation: Boolean;
    class function BuildFrom(const AEngine: IMARSEngine; const AApplication: IMARSApplication): TOpenAPI; overload;
    class function BuildFrom(const AActivation: IMARSActivation): TOpenAPI; overload;
  end;


implementation

uses
  System.StrUtils, System.JSON
, MARS.Core.Registry.Utils, MARS.Core.URL, MARS.Utils.JWT, MARS.Core.Utils
, MARS.Metadata.Reader, MARS.Metadata.Attributes
, MARS.Core.MediaType, MARS.Core.JSON
{$IFDEF MARS_YAML}, MARS.YAML.ReadersAndWriters{$ENDIF}
;

{ TOpenAPIHelper }

class function TOpenAPIHelper.BuildFrom(const AEngine: IMARSEngine;
  const AApplication: IMARSApplication): TOpenAPI;
var
  LOpenAPI: TOpenAPI;
  LReader: TMARSMetadataReader;
  LServer: TServer;
  LApplicationBasePath: string;
begin
  Assert(Assigned(AEngine));

  LOpenAPI := TOpenAPI.Create;
  try
    // 3.0.2 keeps the bundled Swagger UI happy; raise it to 3.2.0 to document QUERY endpoints
    LOpenAPI.openapi := AEngine.Parameters.ByNameText('OpenAPI.openapi', '3.0.2').AsString;
    // the dates as this application writes them (its JSON.TDateAsDate) (#299)
    {$IFNDEF MARS_JSON_LEGACY}
    LOpenAPI.TDateAsDate := DefaultMARSJSONSerializationOptions.AdjustWith(AApplication.Parameters).TDateAsDate;
    {$ENDIF}
    LOpenAPI.FAuthenticationFailedStatus := AApplication.Parameters.ByName(
      JWT_AUTHENTICATIONFAILEDSTATUS_PARAM, JWT_AUTHENTICATIONFAILEDSTATUS_PARAM_DEFAULT).AsInteger;
    LOpenAPI.ReadInfoFromParams(AEngine.Parameters);

    LApplicationBasePath := TMARSURL.EnsureFirstPathDelimiter(AApplication.BasePath);

    // first a URL relative to the document: the documentation pages ("Try it") call the server
    // they were loaded from, whatever its host, port and scheme (Docker, reverse proxy) (#366)
    LServer := LOpenAPI.AddServer;
    LServer.url := TMARSURL.CombinePath([AEngine.BasePath, AApplication.BasePath], True);
    LServer.description := 'The server of this document';

    // then the absolute one, for tools and generated clients
    LServer := LOpenAPI.AddServerFromEngine(AEngine);
    if LApplicationBasePath <> '' then
    begin
      LServer.url := LServer.url + '{application}';
      LServer.variables.Add('application', TServerVariable.Create([], LApplicationBasePath, 'Application'));
    end;

    if AApplication.Parameters.ByNameText(JWT_SECRET_PARAM, JWT_SECRET_PARAM_DEFAULT).AsString <> '' then
      LOpenAPI.ReadBearerSecurityScheme('JWT_bearer', AApplication.Parameters);
    if AApplication.Parameters.ByNameText(JWT_COOKIEENABLED_PARAM, JWT_COOKIEENABLED_PARAM_DEFAULT).AsBoolean then
      LOpenAPI.ReadCookieSecurityScheme('JWT_cookie', AApplication.Parameters);

    LReader := TMARSMetadataReader.Create(AEngine);
    try
      LOpenAPI.ReadApplication(LReader.Metadata.ApplicationByName(AApplication.Name));
    finally
      LReader.Free;
    end;

  except
    FreeAndNil(LOpenAPI);
    raise;
  end;

  Result := LOpenAPI;
end;

class function TOpenAPIHelper.BuildFrom(
  const AActivation: IMARSActivation): TOpenAPI;
 begin
  Result := BuildFrom(AActivation.Engine, AActivation.Application);
end;

const
  DATASET_ROWS_DESCRIPTION = 'The rows of a dataset: an object per row, its fields as members';

// AType is AUnitName.AClassName or a descendant (by name: no dependency on the unit)
function ClassInherits(const AType: TRttiType; const AUnitName, AClassName: string): Boolean;
var
  LClass: TClass;
begin
  Result := False;
  if not Assigned(AType) or not AType.IsInstance then
    Exit;
  LClass := AType.AsInstance.MetaclassType;
  while Assigned(LClass) do
  begin
    if SameText(LClass.ClassName, AClassName) and SameText(LClass.UnitName, AUnitName) then
      Exit(True);
    LClass := LClass.ClassParent;
  end;
end;

function IsDataSetType(const AType: TRttiType): Boolean;
begin
  Result := ClassInherits(AType, 'Data.DB', 'TDataSet');
end;

// application/json, */*, ...+json (parameters of the media type ignored)
function IsJSONMediaType(const AMediaType: string): Boolean;
var
  LMediaType: string;
begin
  LMediaType := AMediaType.Split([';'])[0].Trim.ToLower;
  Result := (LMediaType = TMediaType.APPLICATION_JSON) or (LMediaType = TMediaType.WILDCARD)
    or LMediaType.EndsWith('+json');
end;

// TMARSTokenWriterJSON (MARS.Core.Token.ReadersAndWriters)
procedure FillTokenSchema(const ASchema: TSchema);

  procedure Add(const AName, AType, ADescription: string; const AFormat: string = '');
  var
    LProperty: TSchema;
  begin
    LProperty := ASchema.GetProperty(AName);
    LProperty.SetType(AType);
    LProperty.description := ADescription;
    LProperty.format := AFormat;
  end;

begin
  ASchema.SetType('object');
  ASchema.description := 'The token of the user';
  Add('Token', 'string', 'The JWT');
  Add('IsVerified', 'boolean', 'The token is valid (signature, expiration)');
  Add('UserName', 'string', 'The user');
  Add('Roles', 'string', 'The roles of the user, separated by commas');
  Add('Expiration', 'string', 'Expiration (ISO 8601)', 'date-time');
  Add('IssuedAt', 'string', 'Issue time (ISO 8601)', 'date-time');
  Add('Claims', 'object', 'The other claims of a verified token');
end;

procedure TOpenAPIHelper.SetContentSchema(const ASchema: TSchema; const AMediaType: string;
  const AType: TRttiType);
begin
  if not SetDataSetSchema(ASchema, AMediaType, AType) then
    ASchema.SetType(AType, Self);
end;

function TOpenAPIHelper.SetDataSetSchema(const ASchema: TSchema; const AMediaType: string;
  const AType: TRttiType): Boolean;
var
  LElementType: TRttiType;
  LIsArray: Boolean;
begin
  Result := False;
  if not Assigned(AType) then
    Exit;
  LIsArray := AType.IsArray(LElementType) and IsDataSetType(LElementType);
  if not (LIsArray or IsDataSetType(AType)) then
    Exit;

  Result := True;
  if not IsJSONMediaType(AMediaType) then
  begin
    // the native formats of the data access libraries (FireDAC, Devart): theirs
    if AMediaType.ToLower.Contains('json') then
      ASchema.SetType('object')
    else
    begin
      // XML is text; binary (octet-stream) bytes
      ASchema.SetType('string');
      if SameText(AMediaType.Split([';'])[0].Trim, TMediaType.APPLICATION_OCTET_STREAM) then
        ASchema.format := 'binary';
    end;
    ASchema.description := 'Datasets in the native format of their library (' + AMediaType + ')';
  end
  else if LIsArray then
  begin
    // TArray<dataset>: a member per dataset (its name), its rows as an array of objects
    ASchema.SetType('object');
    ASchema.description := 'Datasets: a member per dataset (its name), its rows as an array of objects';
  end
  else
  begin
    ASchema.SetType('array');
    ASchema.items.SetType('object');
    ASchema.description := DATASET_ROWS_DESCRIPTION;
  end;
end;

function TOpenAPIHelper.ApplyMetaResult(const AMethodMetadata: TMARSMethodMetadata;
  const ASchema: TSchema; const AMediaType: string): Boolean;
var
  LType: TRttiType;
begin
  Result := False;
  // not set, or a name that cannot be found: the declared type (never a broken document)
  if not Assigned(AMethodMetadata.ResultType) or not IsJSONMediaType(AMediaType) then
    Exit;
  LType := AMethodMetadata.ResultType;

  if AMethodMetadata.ResultIsArray then
  begin
    ASchema.SetType('array');
    ASchema.items.SetType(MARSDataTypeToOpenAPIType(LType));
  end
  else
    ASchema.SetType(LType, Self);
  ASchema.description := AMethodMetadata.ResultDescription;
  Result := True;
end;

function TOpenAPIHelper.EnsureTypeInComponentsSchemas(
  const AType: TRttiType): Boolean;
var
  LSchema: TSchema;
  LSchemaExists: Boolean;
//  LMember: TRttiMember;
//  LJSONName, LYAMLName: string;
//  LProperty: TSchema;
begin
  Result := False;
  LSchemaExists := components.HasSchema(AType.Name);
  if not LSchemaExists then
  begin
    Result := True;
    LSchema := components.AddSchema(AType.Name);

    // a JSON value is JSON, not an object with the properties of its Delphi class
    if AType.IsInstance and AType.AsInstance.MetaclassType.InheritsFrom(TJSONValue) then
    begin
      LSchema.description := 'JSON value (' + AType.Name + ')';
      if AType.AsInstance.MetaclassType.InheritsFrom(TJSONObject) then
        LSchema.SetType('object')
      else if AType.AsInstance.MetaclassType.InheritsFrom(TJSONArray) then
        LSchema.SetType('array');
      // else: any JSON value, no type
    end
    // a stream is its bytes
    else if AType.IsInstance and AType.AsInstance.MetaclassType.InheritsFrom(TStream) then
    begin
      LSchema.SetType('string');
      LSchema.description := 'Binary content (' + AType.Name + ')';
    end
    // a dataset (i.e. a member of a class) is written as its rows (#276)
    else if IsDataSetType(AType) then
    begin
      LSchema.SetType('array');
      LSchema.items.SetType('object');
      LSchema.description := DATASET_ROWS_DESCRIPTION;
    end
    // the token: what TMARSTokenWriterJSON writes, not the Delphi object
    else if ClassInherits(AType, 'MARS.Core.Token', 'TMARSToken') then
      FillTokenSchema(LSchema)
    // a component of the framework or of a library: not a data type, not described (#276)
    else if AType.IsInstance and AType.AsInstance.MetaclassType.InheritsFrom(TComponent) then
    begin
      LSchema.SetType('object');
      LSchema.description := 'Delphi component (' + AType.Name + '), not described';
    end
    else if (AType.IsInstance) or (AType.IsRecord) then
      FillSchemaForObjectOrRecord(LSchema, AType, Self)
    else if AType is TRttiEnumerationType then
    begin
      LSchema.SetType('string');
      LSchema.description := 'Schema for type ' + AType.QualifiedNameOrName;
      LSchema.enum := TRttiEnumerationType(AType).GetNames;
    end;

  end;
end;

class procedure TOpenAPIHelper.FillSchemaForObjectOrRecord(
  const ASchema: TSchema; const AType: TRttiType; const AddTo: TOpenAPI);
var
  LTypeDescriptionAttr, LDescriptionAttr: OAPIDescriptionAttribute;
  LMember: TRttiMember;
  LMemberType: TRttiType;
  LJSONName: string;
  LJSONNameAttr: JSONNameAttribute;
  LProperty: TSchema;
begin
      ASchema.SetType('object');
      ASchema.description := 'Schema for type ' + AType.QualifiedNameOrName;

      LTypeDescriptionAttr := AType.GetAttribute<OAPIDescriptionAttribute>;
      if Assigned(LTypeDescriptionAttr) then
        ASchema.description := LTypeDescriptionAttr.Value;

      for LMember in AType.GetPropertiesAndFields do
      begin
        if (LMember.Visibility < TMemberVisibility.mvPublic) or (not LMember.IsReadable) then
          Continue;
        // not data (events, interfaces, pointers, class references): never on the wire (#276)
        LMemberType := LMember.GetRttiType;
        if not Assigned(LMemberType)
          or (LMemberType.TypeKind in [tkMethod, tkInterface, tkPointer, tkClassRef, tkProcedure]) then
          Continue;

        // the schema describes the JSON: a member left out of it (JSONName('')) is not a property,
        // whatever its YAML name (a property named "" leaked its schema, #149)
        LJSONName := LMember.Name;
        LJSONNameAttr := LMember.GetAttribute<JSONNameAttribute>;
        if Assigned(LJSONNameAttr) then
          LJSONName := LJSONNameAttr.Name;
        if LJSONName = '' then
          Continue;

        if Assigned(AddTo) then
        begin
          LProperty := ASchema.GetProperty(LJSONName);
          // a dataset member: its rows, inline (no schema named after its class, #276)
          if IsDataSetType(LMember.GetRttiType) then
          begin
            LProperty.SetType('array');
            LProperty.items.SetType('object');
            LProperty.description := DATASET_ROWS_DESCRIPTION;
          end
          else
            LProperty.SetType(LMember.GetRttiType, AddTo);

          LDescriptionAttr := LMember.GetAttribute<OAPIDescriptionAttribute>;
          if Assigned(LDescriptionAttr) then
            LProperty.description := LDescriptionAttr.Value;

          LProperty.FillFromAttributes(LMember);
        end;
      end;

end;

function TOpenAPIHelper.RequestBodyTypeOf(
  const AMethodMetadata: TMARSMethodMetadata): TRttiType;
var
  LAttribute: MetaRequestBodyAttribute;
begin
  Result := nil;
  if not Assigned(AMethodMetadata.RttiMethod) then
    Exit;
  LAttribute := AMethodMetadata.RttiMethod.GetAttribute<MetaRequestBodyAttribute>;
  if Assigned(LAttribute) then
    Result := LAttribute.FindType;
end;

procedure TOpenAPIHelper.ApplyMetaRequestBody(const AMethodMetadata: TMARSMethodMetadata;
  const ARequestBody: TRequestBody; const AContent: TMediaTypeObj);
var
  LAttribute: MetaRequestBodyAttribute;
  LType: TRttiType;
begin
  if not Assigned(AMethodMetadata.RttiMethod) then
    Exit;
  LAttribute := AMethodMetadata.RttiMethod.GetAttribute<MetaRequestBodyAttribute>;
  if not Assigned(LAttribute) then
    Exit;
  LType := LAttribute.FindType;
  if not Assigned(LType) then // a wrong name never breaks the document
    Exit;

  AContent.schema.SetType(LType, Self);
  if LAttribute.Description <> '' then
    ARequestBody.description := LAttribute.Description
  else
    ARequestBody.description := LType.Name;
end;

function TOpenAPIHelper.DefaultRequestMediaType(
  const AMethodMetadata: TMARSMethodMetadata): string;
var
  LParamMD: TMARSRequestParamMetadata;
  LType: TRttiType;
begin
  // without Consumes the server reads the body as application/json or */* (see the
  // TMARSMessageBodyReaderRegistry defaults): document the media type a client would use
  Result := '';
  if Length(AMethodMetadata.ParametersByKind('FormParam')) > 0 then
    Exit(TMediaType.APPLICATION_FORM_URLENCODED_TYPE);

  LParamMD := AMethodMetadata.ParameterByKind('BodyParam');
  if not Assigned(LParamMD) or not Assigned(LParamMD.DataTypeRttiType) then
  begin
    // [MetaRequestBody] describes a body read by the method itself
    if Assigned(RequestBodyTypeOf(AMethodMetadata)) then
      Result := MediaTypeForBodyType(RequestBodyTypeOf(AMethodMetadata));
    Exit;
  end;

  LType := LParamMD.DataTypeRttiType;
  Result := MediaTypeForBodyType(LType);
end;

function TOpenAPIHelper.MediaTypeForBodyType(const AType: TRttiType): string;
var
  LType: TRttiType;
begin
  LType := AType;
  if (LType.IsObjectOfType<TStream>) or LType.IsDynamicArrayOf<Byte> then
    Result := TMediaType.APPLICATION_OCTET_STREAM
  else if (LType.Handle = TypeInfo(TFormParam)) or LType.IsDynamicArrayOf<TFormParam>(False) then
    Result := TMediaType.MULTIPART_FORM_DATA
  else if LType.Handle = TypeInfo(string) then
    Result := TMediaType.TEXT_PLAIN
  else
    Result := TMediaType.APPLICATION_JSON;
end;

function TOpenAPIHelper.MARSDataTypeToOpenAPIType(
  const AType: TRttiType; const ARefPrefix: string): string;
var
  LPrimitiveType: Boolean;
  LElementType: TRttiType;
  LQualifiedName: string;
begin

{
  type    format
  ------------------------------------------
  integer	int32	signed 32 bits
  integer	int64	signed 64 bits (a.k.a long)
  number	float
  number	double
  string
  string	byte	base64 encoded characters
  string	binary	any sequence of octets
  boolean
  string	date	As defined by full-date - RFC3339
  string	date-time	As defined by date-time - RFC3339
  string	password	A hint to UIs to obscure input.
}

  Result := AType.Name;
  LQualifiedName := AType.QualifiedNameOrName;
  {$IFDEF FPC}
  if not LQualifiedName.Contains('.') then // FPC: the types of System have no unit name
    LQualifiedName := 'System.' + LQualifiedName;
  {$ENDIF}

  // Free Pascal names string UnicodeString
  if IndexStr(LQualifiedName, ['System.TDate', 'System.TDateTime', 'System.TTime', 'System.UnicodeString']) <> -1 then
    Result := 'string';
  if IndexStr(LQualifiedName, [
      'System.Integer', 'System.Int64', 'System.UInt64', 'System.Int32', 'System.UInt32'
    ,  'System.SmallInt', 'System.LongInt', 'System.Word', 'System.LongWord'
    ]) <> -1 then
    Result := 'integer'; //AM TODO format !
  if IndexStr(LQualifiedName, ['System.Currency', 'System.Single', 'System.Double', 'System.Extended']) <> -1 then
    Result := 'number'; //AM TODO format

  LPrimitiveType := IndexText(Result.ToLower, ['string', 'integer', 'boolean', 'number']) <> -1;
  if LPrimitiveType then
    Result := Result.ToLower
  else if (ARefPrefix <> '') then
  begin
    Result := ARefPrefix + Result;
    if AType.IsArray(LElementType) then
      EnsureTypeInComponentsSchemas(LElementType)
    else if AType.IsDictionaryOfStringAndT(LElementType) then
      EnsureTypeInComponentsSchemas(LElementType)
    else if AType.IsObjectListOfT(LElementType) then
      EnsureTypeInComponentsSchemas(LElementType)
    else
      EnsureTypeInComponentsSchemas(AType);
  end;
end;

function TOpenAPIHelper.MARSKindToOpenAPIKind(
  const AString: string): string;
begin
  Result := AString.Replace('Param', '').ToLower;
end;

procedure TOpenAPIHelper.ReadApplication(const AApplicationMetadata: TMARSApplicationMetadata);
begin
  AApplicationMetadata.ForEachResource(
    procedure (AResourceMetadata: TMARSResourceMetadata)
    var
      LResourceDescription, LResourceSummary: string;
      LResourceType: TRttiType;
      LDescriptionAttr: OAPIDescriptionAttribute;
      LSummaryAttr: OAPISummaryAttribute;
      LTagExists: Boolean;
      LTag: TTag;
    begin
      if not AResourceMetadata.Visible then
        Exit;

      // routes (MARS.Core.Routes) have no RTTI type: Summary and Description only
      LResourceDescription := AResourceMetadata.Description;
      LResourceSummary := AResourceMetadata.Summary;
      LResourceType := AResourceMetadata.RttiType;
      if Assigned(LResourceType) then
      begin
        LDescriptionAttr := LResourceType.GetAttribute<OAPIDescriptionAttribute>;
        if Assigned(LDescriptionAttr) then
          LResourceDescription := LDescriptionAttr.Value;

        LSummaryAttr := LResourceType.GetAttribute<OAPISummaryAttribute>;
        if Assigned(LSummaryAttr) then
          LResourceSummary := LSummaryAttr.Value;
      end;

      // one tag for each name (a resource and a group of routes may share a path)
      LTagExists := False;
      for LTag in tags do
        if SameText(LTag.name, TagOf(AResourceMetadata)) then
          LTagExists := True;
      if not LTagExists then
        AddTag(TagOf(AResourceMetadata), StringFallback([LResourceSummary, LResourceDescription, AResourceMetadata.Name]));

      AResourceMetadata.ForEachMethod(
        procedure (AMethodMetadata: TMARSMethodMetadata)
        var
          LMethod: TRttiMethod;
          LPath: TPathItem;
          LOperation: TOperation;
        begin
          if not AMethodMetadata.Visible then
            Exit;

          // OpenAPI added the QUERY operation in 3.2: leave it out of older documents
          if SameText(AMethodMetadata.HttpMethodLowerCase, 'query') and not SupportsQueryOperation then
            Exit;

          LMethod := AMethodMetadata.RttiMethod;

          LPath := GetPath(TMARSURL.CombinePath([AResourceMetadata.Path, AMethodMetadata.Path], True, False));

          LPath.description := AResourceMetadata.Description;
          LPath.summary := AResourceMetadata.Name + ' resource';
          if Assigned(LMethod) then
          begin
            LDescriptionAttr := LMethod.GetAttribute<OAPIDescriptionAttribute>;
            if Assigned(LDescriptionAttr) then
              LPath.description := LDescriptionAttr.Value;

            LSummaryAttr := LMethod.GetAttribute<OAPISummaryAttribute>;
            if Assigned(LSummaryAttr) then
              LPath.summary := LSummaryAttr.Value;
          end
          else if AResourceMetadata.Summary <> '' then
            LPath.summary := AResourceMetadata.Summary;

          LOperation := LPath.OperationByHttpMethod(AMethodMetadata.HttpMethodLowerCase);
          if Assigned(LOperation) then
            ReadOperation(LOperation, AResourceMetadata, AMethodMetadata);
        end
      );

    end
  );
end;

function TOpenAPIHelper.TagOf(const AResourceMetadata: TMARSResourceMetadata): string;
begin
  Result := StringFallback([AResourceMetadata.Path, AResourceMetadata.Name]);
end;

function TOpenAPIHelper.SupportsQueryOperation: Boolean;
var
  LParts: TArray<string>;
  LMajor, LMinor: Integer;
begin
  LParts := openapi.Split(['.']);
  Result := (Length(LParts) >= 2)
    and TryStrToInt(LParts[0], LMajor) and TryStrToInt(LParts[1], LMinor)
    and ((LMajor > 3) or ((LMajor = 3) and (LMinor >= 2)));
end;

procedure TOpenAPIHelper.ReadBearerSecurityScheme(const AName: string;
  const AParams: TMARSParameters);
var
  LSchema: TSecurityScheme;
begin
  LSchema := components.AddSecurityScheme(AName, 'http');
  LSchema.scheme := 'bearer';
  LSchema.bearerFormat := 'JWT';
  LSchema.name := ''; // name is not required for http bearer schema and would raise a warning
  LSchema.description := AParams.ByNameText(JWT_ISSUER_PARAM, JWT_ISSUER_PARAM_DEFAULT).AsString;
  FBearerSecurityConfigured := True;
end;

procedure TOpenAPIHelper.ReadCookieSecurityScheme(const AName: string;
  const AParams: TMARSParameters);
var
  LSchema: TSecurityScheme;
begin
  LSchema := components.AddSecurityScheme(AName, 'apiKey');
  LSchema.&in := 'cookie';
  LSchema.name := AParams.ByNameText(JWT_COOKIENAME_PARAM, JWT_COOKIENAME_PARAM_DEFAULT).AsString;
  LSchema.description := AParams.ByNameText(JWT_ISSUER_PARAM, JWT_ISSUER_PARAM_DEFAULT).AsString;
  FCookieSecurityConfigured := True;
end;

procedure TOpenAPIHelper.ReadInfoFromParams(const AParams: TMARSParameters);

  // as text whatever the value: an ini file makes info.version=1.0 a Double (#251)
  function FromParams(const AName: string; const ADefault: string): string;
  begin
    Result := AParams.ByNameAsText('OpenAPI.' + AName, ADefault);
  end;

begin
  info.title          := FromParams('info.title', 'MARS API');
  info.summary        := FromParams('info.summary', '');
  info.description    := FromParams('info.description', '');
  info.termsOfService := FromParams('info.termsOfService', '');

  info.contact.name   := FromParams('info.contact.name', 'MARS Developer');
  info.contact.url    := FromParams('info.contact.url', 'https://mars.space');
  info.contact.email  := FromParams('info.contact.email', 'me@mars.space');

  info.license.name       := FromParams('info.license.name', '');
  info.license.identifier := FromParams('info.license.identifier', '');
  info.license.url        := FromParams('info.license.url', '');

  info.x_logo.url := FromParams('info.x-logo.url', 'https://andreamagni.eu/images/MARS-Curiosity-d.png');
  info.x_logo.backgroundColor := FromParams('info.x-logo.backgroundColor', '#FFFFFF');
  info.x_logo.altText := FromParams('info.x-logo.altText', 'Powered by MARS-Curiosity REST library');
  info.x_logo.href := FromParams('info.x-logo.href', 'https://github.com/andrea-magni/MARS');

  info.version := FromParams('info.version', '0.1.0');
end;

procedure TOpenAPIHelper.ReadOperation(const AOperation: TOperation;
  const AResourceMetadata: TMARSResourceMetadata;
  const AMethodMetadata: TMARSMethodMetadata);
var
  LDescriptionAttr: OAPIDescriptionAttribute;
  LMethodSummary: string;
  LMethod: TRttiMethod;
  LSummaryAttr: OAPISummaryAttribute;
  LConsumes: string;
  LRequestBody: TRequestBody;
  LMediaType: string;
  LContent: TMediaTypeObj;
  LHasFormParams: Boolean;
  LParamMD: TMARSRequestParamMetadata;
  LProperty: TSchema;
  LResponse: TResponse;
  LSchema: TSchema;
  LDenyAll, LPermitAll, LAuthenticated, LNeedsToken: Boolean;
  LRoles, LScopes: TArray<string>;
  LItem: string;
begin
  LMethodSummary := StringFallback([AMethodMetadata.Summary, AMethodMetadata.Description, AMethodMetadata.Name]);

  AOperation.operationId := AMethodMetadata.Name;
  AOperation.summary := LMethodSummary;
  AOperation.description := AMethodMetadata.Description;
  AOperation.tags := [TagOf(AResourceMetadata)];

  LMethod := AMethodMetadata.RttiMethod;
  if Assigned(LMethod) then // routes (MARS.Core.Routes) have no RTTI method
  begin
    LDescriptionAttr := LMethod.GetAttribute<OAPIDescriptionAttribute>;
    if Assigned(LDescriptionAttr) then
      AOperation.description := LDescriptionAttr.Value;

    LSummaryAttr := LMethod.GetAttribute<OAPISummaryAttribute>;
    if Assigned(LSummaryAttr) then
      AOperation.summary := LSummaryAttr.Value;
  end;

  AMethodMetadata.ForEachParameter(
    procedure (AParam: TMARSRequestParamMetadata)
    var
      LParam: TParameter;
      LParameter: TRttiObject;
      LIn: string;
    begin
      LIn := MARSKindToOpenAPIKind(AParam.Kind);
      if IndexText(LIn, ['query', 'header', 'path', 'cookie']) <> -1 then
      begin
        LParam := AOperation.AddParameter(AParam.Name, LIn);
        LParam.description := AParam.Description;
        LParam.schema.SetType(AParam.DataTypeRttiType, Self);
        LParam.required := AParam.Required;

        // path params coming from the resource's [Path] (e.g. '{id}', '{*}') have no method
        // parameter; the ones of fields and properties of the resource have their member
        LParameter := AParam.RttiObject;
        if Assigned(LParameter) then
        begin
          LDescriptionAttr := LParameter.GetAttribute<OAPIDescriptionAttribute>;
          if Assigned(LDescriptionAttr) then
            LParam.description := LDescriptionAttr.Value;

          LParam.schema.FillFromAttributes(LParameter);

          // [Required] (or a path parameter), or [OAPIRequired]
          LParam.required := AParam.Required or LParam.schema.required;
        end;
        // a path parameter is always required (OpenAPI: required: true)
        if LIn = 'path' then
          LParam.required := True;
      end;
    end);

  // REQUEST BODY
  LConsumes := AMethodMetadata.Consumes;
  if LConsumes = '' then
    LConsumes := DefaultRequestMediaType(AMethodMetadata)
  // a Consumes inherited from the resource alone is not a body: a body parameter, form
  // parameters, [MetaRequestBody] or a Consumes of the method itself are (#277)
  else if not AMethodMetadata.OwnConsumes
    and (Length(AMethodMetadata.ParametersByKind('BodyParam')) = 0)
    and (Length(AMethodMetadata.ParametersByKind('FormParam')) = 0)
    and not Assigned(RequestBodyTypeOf(AMethodMetadata)) then
    LConsumes := '';
  if LConsumes <> '' then
  begin
    LRequestBody := AOperation.requestBody;
    LRequestBody.description := 'Request body';
    for LMediaType in LConsumes.Split([',']) do
    begin
      LContent := LRequestBody.AddContent(LMediaType);

      // x-www-form-urlencoded
      if LMediaType = TMediaType.APPLICATION_FORM_URLENCODED_TYPE then
      begin
        LContent.schema.SetType('object');
        LHasFormParams := False;
        for LParamMD in AMethodMetadata.ParametersByKind('FormParam') do
        begin
          LProperty := LContent.schema.GetProperty(LParamMD.Name);
          LProperty.description := LParamMD.Description;
          LProperty.SetType(LParamMD.DataTypeRttiType, Self);

          if Assigned(LParamMD.RttiParameter) then
          begin
            LDescriptionAttr := LParamMD.RttiParameter.GetAttribute<OAPIDescriptionAttribute>;
            if Assigned(LDescriptionAttr) then
              LProperty.description := LDescriptionAttr.Value;

            LContent.schema.FillFromAttributes(LParamMD.RttiParameter);
          end;

          LHasFormParams := True;
        end;
        if not LHasFormParams and (Length(AMethodMetadata.ParametersByKind('BodyParam')) = 0) then
          ApplyMetaRequestBody(AMethodMetadata, LRequestBody, LContent);
        if not LHasFormParams then
          for LParamMD in AMethodMetadata.ParametersByKind('BodyParam') do
          begin
//            if LParamMD.DataTypeRttiType.Name = 'TArray<MARS.Core.Utils.TFormParam>' then
//            begin
//              LContent.schema.SetType('');
//              LContent.schema.additionalProperties := True;
//            end
//            else begin
              SetContentSchema(LContent.schema, LMediaType, LParamMD.DataTypeRttiType);
              LRequestBody.description := LParamMD.Name + ': ' + LParamMD.DataTypeRttiType.Name;
              if Assigned(LParamMD.RttiParameter) then
              begin
                LDescriptionAttr := LParamMD.RttiParameter.GetAttribute<OAPIDescriptionAttribute>;
                if Assigned(LDescriptionAttr) then
                  LRequestBody.description := LDescriptionAttr.Value;

                LContent.schema.FillFromAttributes(LParamMD.RttiParameter);
              end;
//            end;
          end;
      end
      else // all other request body types
      begin
        LParamMD := AMethodMetadata.ParameterByKind('BodyParam');
        if Assigned(LParamMD) then
        begin
          SetContentSchema(LContent.schema, LMediaType, LParamMD.DataTypeRttiType);
          LRequestBody.description := LParamMD.Description;
          if LRequestBody.description = ''then
            LRequestBody.description := LParamMD.Name + ': ' + LParamMD.DataTypeRttiType.Name;
          if Assigned(LParamMD.RttiParameter) then
          begin
            LDescriptionAttr := LParamMD.RttiParameter.GetAttribute<OAPIDescriptionAttribute>;
            if Assigned(LDescriptionAttr) then
              LRequestBody.description := LDescriptionAttr.Value;

            LContent.schema.FillFromAttributes(LParamMD.RttiParameter);
          end;
        end
        else
          ApplyMetaRequestBody(AMethodMetadata, LRequestBody, LContent);
      end;
    end;
  end;

  // a [Required] body parameter
  if LConsumes <> '' then
    for LParamMD in AMethodMetadata.ParametersByKind('BodyParam') do
      if LParamMD.Required then
        AOperation.requestBody.required := True;

  // responses
  LResponse := AOperation.AddResponse('200');
  LResponse.description := 'Successful response';
  // a procedure has no content
  if Assigned(AMethodMetadata.DataTypeRttiType) then
  begin
    // the declared type, or the shape the developer chose with [MetaResult] (#276)
    for LMediaType in AMethodMetadata.Produces.Split([',']) do
    begin
      LSchema := LResponse.AddContent(LMediaType).schema;
      if not ApplyMetaResult(AMethodMetadata, LSchema, LMediaType) then
        SetContentSchema(LSchema, LMediaType, AMethodMetadata.DataTypeRttiType);
    end;

    if LResponse.content.Count = 0 then
    begin
      LSchema := LResponse.AddContent('*/*').schema;
      if not ApplyMetaResult(AMethodMetadata, LSchema, '*/*') then
        SetContentSchema(LSchema, '*/*', AMethodMetadata.DataTypeRttiType);
    end;
  end;

  AOperation.AddResponse('500').description := 'Internal server error';

  // authorization
  // as TMARSActivation: a token is needed with roles or [Authenticated]; [PermitAll] then skips
  // the roles (any token: a requirement without scopes), alone it is public; DenyAll wins
  LDenyAll := False;
  LPermitAll := False;
  LAuthenticated := False;
  LRoles := [];
  for LItem in AMethodMetadata.FullAuthorization.Split([','], TStringSplitOptions.ExcludeEmpty) do
    if SameText(LItem.Trim, 'DenyAll') then
      LDenyAll := True
    else if SameText(LItem.Trim, 'PermitAll') then
      LPermitAll := True
    else if SameText(LItem.Trim, 'Authenticated') then
      LAuthenticated := True
    else
      LRoles := LRoles + [LItem.Trim];
  LNeedsToken := LDenyAll or (Length(LRoles) > 0) or LAuthenticated;
  LScopes := LRoles;
  if LDenyAll then
    LScopes := ['DenyAll']
  else if LPermitAll then
    LScopes := [];
  if LNeedsToken then
  begin
    if FBearerSecurityConfigured then
      AOperation.AddSecurityRequirement('JWT_bearer', LScopes);
    if FCookieSecurityConfigured then
      AOperation.AddSecurityRequirement('JWT_cookie', LScopes);

    if FBearerSecurityConfigured or FCookieSecurityConfigured then
      AOperation.AddResponse(FAuthenticationFailedStatus.ToString).description := 'Token missing, not valid or expired';
  end;
end;

function TOpenAPIHelper.AddServerFromEngine(const AEngine: IMARSEngine): TServer;
var
  LEngineBasePath: string;
begin
  Result := AddServer;
  Result.url := '{protocol}://{hostname}:{port}';
  Result.description := AEngine.Name;

  Result.variables.Add('hostname'
  , TServerVariable.Create([], 'localhost', 'Host name'));

  LEngineBasePath := TMARSURL.EnsureFirstPathDelimiter(AEngine.BasePath);
  if LEngineBasePath <> '' then
  begin
    Result.url := Result.url + '{engine}';
    Result.variables.Add('engine', TServerVariable.Create([], LEngineBasePath, 'Engine base path'));
  end;

  Result.variables.Add('port'
  , TServerVariable.Create([AEngine.Port.ToString, AEngine.PortSSL.ToString]
    , AEngine.Port.ToString, 'Port number'));

  Result.variables.Add('protocol'
  , TServerVariable.Create(['http', 'https'], 'http', 'Protocol'));
end;

end.
