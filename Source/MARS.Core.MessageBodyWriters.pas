(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Core.MessageBodyWriters;

interface

uses {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}
  System.Classes, System.SysUtils, System.Rtti, System.JSON

  , MARS.Core.Attributes
  , MARS.Core.Declarations
  , MARS.Core.MediaType
  , MARS.Core.MessageBodyWriter
  , MARS.Core.Activation.Interfaces
  , MARS.Utils.Parameters
;

const
  // Application parameter: false writes the characters above 127 as they are instead of
  // \uXXXX escapes (only when the response encoding is Unicode, UTF-8 by default)
  JSON_ESCAPENONASCII_PARAM = 'JSON.EscapeNonASCII';

type
  [Produces(TMediaType.APPLICATION_JSON)]
  TObjectWriter = class(TInterfacedObject, IMessageBodyWriter)
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);
  end;

  [Produces(TMediaType.APPLICATION_JSON)]
  TArrayOfObjectWriter = class(TInterfacedObject, IMessageBodyWriter)
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);
  end;

  [Produces(TMediaType.APPLICATION_JSON)]
    TObjectListOfTWriter = class(TInterfacedObject, IMessageBodyWriter)
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);
  end;



  [Produces(TMediaType.APPLICATION_JSON)]
  TJSONValueWriter = class(TInterfacedObject, IMessageBodyWriter)
  protected
  public
    // Used when the application does not set JSON.EscapeNonASCII (and without an activation)
    class var DefaultEscapeNonASCII: Boolean;

    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);

    // How JSON text is written for AParameters (application parameters, may be nil) and
    // AEncoding: characters below 32 are always escaped (required by JSON), characters above 127
    // unless JSON.EscapeNonASCII is false and AEncoding is Unicode (UTF-8, UTF-16 or UTF-32)
    class function JSONOutputOptions(const AParameters: TMARSParameters;
      const AEncoding: TEncoding): TJSONAncestor.TJSONOutputOptions;

    class procedure WriteJSONValue(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation); inline;
  end;

  // Delphi: IXMLDocument and IXMLNode (Xml.XMLIntf); FPC: TXMLDocument of fcl-xml (Xml.Dom), in UTF-8
  [Produces(TMediaType.APPLICATION_XML)]
  TXMLWriter = class(TInterfacedObject, IMessageBodyWriter)
  protected
  public
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);

    class procedure WriteXML(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation); inline;
  end;

  [Produces(TMediaType.APPLICATION_JSON)]
  TRecordWriter = class(TInterfacedObject, IMessageBodyWriter)
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);
  end;

  [Produces(TMediaType.APPLICATION_JSON)]
  TArrayOfRecordWriter = class(TInterfacedObject, IMessageBodyWriter)
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);
  end;

  [Produces(TMediaType.APPLICATION_OCTET_STREAM)
  , Produces(TMediaType.WILDCARD)
  , Produces('data:image/png;base64')]
  TStreamValueWriter = class(TInterfacedObject, IMessageBodyWriter, IMessageBodyStreamProvider)
   public
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);
     function GetStream(const AValue: TValue; const AMediaType: TMediaType;
       const AActivation: IMARSActivation): TStream;
   end;

  [Produces(TMediaType.APPLICATION_JSON)]
  TStandardMethodWriter = class(TInterfacedObject, IMessageBodyWriter)
  private
    procedure ForEachParameter(const AActivation: IMARSActivation;
      const ADoSomething: TProc<TRttiParameter, TValue>;
      const AFilterFunc: TFunc<TRttiParameter, Boolean> = nil);
  public
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);
  end;

  [Produces(TMediaType.WILDCARD)]
  TPrimitiveTypesWriter = class(TInterfacedObject, IMessageBodyWriter)
  private
  protected
    function GetProducesValue(const AActivation: IMARSActivation;
      var AContentType: string): Boolean; virtual;
  public
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);
  end;

  //AM add a TObjectListOfTWriter (and a TDictionaryOfTWriter too)


implementation

uses
  System.TypInfo{$IFDEF FPC}, Xml.Dom, Xml.Writer{$ELSE}, Xml.XMLIntf{$ENDIF}
, MARS.Core.JSON, MARS.Core.Utils, MARS.Rtti.Utils, MARS.Core.Exceptions
//, CodeSiteLogging
;

{ TObjectWriter }

procedure TObjectWriter.WriteTo(const AValue: TValue; const AMediaType: TMediaType;
  AOutputStream: TStream; const AActivation: IMARSActivation);
var
  LJSON: TJSONValue;
  LSerializationOptions: TMARSJSONSerializationOptions;
begin
  LSerializationOptions := JSONSerializationOptionsFor(AActivation);

  LJSON := TJSONObject.ObjectToJSON(AValue.AsObject, LSerializationOptions);
  try
    TJSONValueWriter.WriteJSONValue(LJSON, AMediaType, AOutputStream, AActivation);
  finally
    LJSON.Free;
  end;
end;

{ TArrayOfObjectWriter }

procedure TArrayOfObjectWriter.WriteTo(const AValue: TValue;
  const AMediaType: TMediaType; AOutputStream: TStream;
  const AActivation: IMARSActivation);
var
  LJSONArray: TJSONArray;
  LIndex: Integer;
  LElement: TValue;
  LSerializationOptions: TMARSJSONSerializationOptions;
begin
  if not AValue.IsArray then
    Exit;

  LSerializationOptions := JSONSerializationOptionsFor(AActivation);

  LJSONArray := TJSONArray.Create;
  try
    for LIndex := 0 to AValue.GetArrayLength -1 do
    begin
      LElement := AValue.GetArrayElement(LIndex);

      LJSONArray.Add(TJSONObject.ObjectToJSON(LElement.AsObject, LSerializationOptions));
    end;

    TJSONValueWriter.WriteJSONValue(LJSONArray, AMediaType, AOutputStream, AActivation);
  finally
    LJSONArray.Free;
  end;
end;

{ TJSONValueWriter }

class function TJSONValueWriter.JSONOutputOptions(const AParameters: TMARSParameters;
  const AEncoding: TEncoding): TJSONAncestor.TJSONOutputOptions;
var
  LEscapeNonASCII: Boolean;
begin
  LEscapeNonASCII := DefaultEscapeNonASCII;
  if Assigned(AParameters) then
    LEscapeNonASCII := AParameters.ByName(JSON_ESCAPENONASCII_PARAM, LEscapeNonASCII).AsBoolean;

  // an encoding that cannot represent every character keeps the escapes: nothing gets lost
  if not LEscapeNonASCII then
    LEscapeNonASCII := not (Assigned(AEncoding)
      and ((AEncoding.CodePage = 65001) // UTF-8
        or (AEncoding.CodePage = 1200) or (AEncoding.CodePage = 1201) // UTF-16 LE/BE
        or (AEncoding.CodePage = 12000) or (AEncoding.CodePage = 12001))); // UTF-32 LE/BE

  Result := [TJSONAncestor.TJSONOutputOption.EncodeBelow32];
  if LEscapeNonASCII then
    Include(Result, TJSONAncestor.TJSONOutputOption.EncodeAbove127);
end;

class procedure TJSONValueWriter.WriteJSONValue(const AValue: TValue;
  const AMediaType: TMediaType; AOutputStream: TStream;
  const AActivation: IMARSActivation);
begin
  TMARSMessageBodyWriter.WriteWith<TJSONValueWriter>(AValue, AMediaType, AOutputStream, AActivation);
end;

procedure TJSONValueWriter.WriteTo(const AValue: TValue; const AMediaType: TMediaType;
  AOutputStream: TStream; const AActivation: IMARSActivation);
var
  LJSONValue: TJSONValue;
  LJSONString: string;
  LCallbackName: string;
  LCallbackKey: string;
  LJSONPEnabled: Boolean;
  LJSONPProc: TProc<JSONPAttribute>;
  LContentType: string;
  LEncoding: TEncoding;
  LContentBytes: TBytes;
  LJSONArray: TJSONArray;
  LParameters: TMARSParameters;
  LOutputOptions: TJSONAncestor.TJSONOutputOptions;
  LChar: Char;
begin
  if not TMARSMessageBodyWriter.GetDesiredEncoding(AActivation, LEncoding) then
    LEncoding := TEncoding.UTF8; // UTF8 by default

  LParameters := nil;
  if Assigned(AActivation) and Assigned(AActivation.Application) then
    LParameters := AActivation.Application.Parameters;
  LOutputOptions := JSONOutputOptions(LParameters, LEncoding);

  LJSONString := '';
  if AValue.IsType<string> then
    LJSONString := AValue.AsType<string>
  else if AValue.IsType<TArray<string>> then
  begin
    LJSONArray := StringArrayToJsonArray(AValue.AsType<TArray<string>>);
    try
      LJSONString := LJSONArray.ToJSON(LOutputOptions);
    finally
      LJSONArray.Free;
    end;
  end
  // not IsType<TJSONValue>: FPC matches the exact class only, not the descendants (TJSONObject...)
  else if AValue.IsObject and (AValue.AsObject is TJSONValue) then
  begin
    LJSONValue := TJSONValue(AValue.AsObject);
    LJSONString := LJSONValue.ToJSON(LOutputOptions);
  end;
  if LJSONString = '' then
    Exit;

  // JSONP
  LJSONPProc :=
    procedure (AAttr: JSONPAttribute)
    begin
      LJSONPEnabled := AAttr.Enabled;
      LCallbackKey := AAttr.CallbackKey;
      LContentType := AAttr.ContentType;
    end;

  LJSONPEnabled := False;
  if Assigned(AActivation) then
  begin
    if not TRttiHelper.IfHasAttribute<JSONPAttribute>(AActivation.MethodAttributes, LJSONPProc) then
      TRttiHelper.IfHasAttribute<JSONPAttribute>(AActivation.ResourceAttributes, LJSONPProc);
    if LJSONPEnabled then
    begin
      LCallbackName := AActivation.URL.QueryTokenByName(LCallbackKey, True, False);
      if LCallbackName = '' then
        LCallbackName := 'callback';
      // the name is written as script in the response: a function name (a.b.c), nothing else
      for LChar in LCallbackName do
        if not (CharInSet(LChar, ['A'..'Z', 'a'..'z', '0'..'9', '_', '$', '.'])) then
          raise EMARSHttpException.Create('Invalid JSONP callback name', 400);

      if LJSONPEnabled then
      begin
        LJSONString := LCallbackName + '(' + LJSONString + ');';
        AActivation.Response.ContentType := LContentType;
      end;
    end;
  end;

  LContentBytes := LEncoding.GetBytes(LJSONString);
  AOutputStream.Write(LContentBytes, Length(LContentBytes));
end;

{ TStreamValueWriter }

function TStreamValueWriter.GetStream(const AValue: TValue;
  const AMediaType: TMediaType; const AActivation: IMARSActivation): TStream;
begin
  //AM TODO: check the media type!!
  Result := AValue.AsObject as TStream;

  {$IFDEF DEBUG}
  if Assigned(AActivation) then
  begin
    if Assigned(Result) then
      AActivation.Response.SetHeader('X-MARS-MBW-STREAMPROVIDER'
      , Format('Stream ClassName: %s, Size: %d, Position: %d', [Result.ClassName, Result.Size, Result.Position])
      )
    else
      AActivation.Response.SetHeader('X-MARS-MBW-STREAMPROVIDER', 'Stream = nil');
  end;
  {$ENDIF}
end;

procedure TStreamValueWriter.WriteTo(const AValue: TValue; const AMediaType: TMediaType;
  AOutputStream: TStream; const AActivation: IMARSActivation);
var
  LStream: TStream;
begin
  if (not AValue.IsEmpty) and AValue.IsInstanceOf(TStream) then
  begin
    LStream := AValue.AsObject as TStream;
    if not Assigned(LStream) then
      Exit;

    if (not AMediaType.IsWildcard) and AMediaType.Matches('data:image/png;base64') then
      StringToStream(AOutputStream, StreamToBase64(LStream), TEncoding.ASCII)
    else
      AOutputStream.CopyFrom(LStream, LStream.Size);
  end;
end;

{ TRecordWriter }

procedure TRecordWriter.WriteTo(const AValue: TValue; const AMediaType: TMediaType;
  AOutputStream: TStream; const AActivation: IMARSActivation);
var
  LJSONObj: TJSONObject;
  LJSONWriter: TJSONValueWriter;
  LSerializationOptions: TMARSJSONSerializationOptions;
begin
  if not AValue.IsEmpty then
  begin
    LSerializationOptions := JSONSerializationOptionsFor(AActivation);

    LJSONObj := TJSONObject.RecordToJSON(AValue, LSerializationOptions);
    try
      LJSONWriter := TJSONValueWriter.Create;
      try
        LJSONWriter.WriteTo(LJSONObj, AMediaType, AOutputStream, AActivation);
      finally
        LJSONWriter.Free;
      end;
    finally
      LJSONObj.Free;
    end;
  end;
end;

{ TArrayOfRecordWriter }

procedure TArrayOfRecordWriter.WriteTo(const AValue: TValue; const AMediaType: TMediaType;
  AOutputStream: TStream; const AActivation: IMARSActivation);
var
  LJSONArray: TJSONArray;
  LIndex: Integer;
  LElement: TValue;
  LSerializationOptions: TMARSJSONSerializationOptions;
begin
  if not AValue.IsArray then
    Exit;

  LSerializationOptions := JSONSerializationOptionsFor(AActivation);

  LJSONArray := TJSONArray.Create;
  try
    for LIndex := 0 to AValue.GetArrayLength -1 do
    begin
      LElement := AValue.GetArrayElement(LIndex);

      LJSONArray.Add(TJSONObject.RecordToJSON(LElement, LSerializationOptions));
    end;

    TJSONValueWriter.WriteJSONValue(LJSONArray, AMediaType, AOutputStream, AActivation);
  finally
    LJSONArray.Free;
  end;
end;


{ TStandardMethodWriter }

procedure TStandardMethodWriter.ForEachParameter(const AActivation: IMARSActivation;
  const ADoSomething: TProc<TRttiParameter, TValue>;
  const AFilterFunc: TFunc<TRttiParameter, Boolean>);
var
  LParameter: TRttiParameter;
  LParameters: TArray<TRttiParameter>;
  LIndex: Integer;
begin
  if not Assigned(AActivation.Method) then
    Exit;
  LParameters := AActivation.Method.GetParameters;

  for LIndex := 0 to High(LParameters) do
  begin
    LParameter := LParameters[LIndex];

    if (not Assigned(AFilterFunc)) or AFilterFunc(LParameter) then
    begin
      if Assigned(ADoSomething) then
        ADoSomething(LParameter, AActivation.MethodArguments[LIndex]);
    end;
  end;
end;

procedure TStandardMethodWriter.WriteTo(const AValue: TValue; const AMediaType: TMediaType;
  AOutputStream: TStream; const AActivation: IMARSActivation);
var
  LResult: TJSONObject;
  LOutputParams: TJSONArray;
  LSerializationOptions: TMARSJSONSerializationOptions;
begin
  LSerializationOptions := JSONSerializationOptionsFor(AActivation);

  LResult := TJSONObject.Create;
  try
    LResult.WriteTValue('result', AValue, LSerializationOptions);

    LOutputParams := nil;
    ForEachParameter(AActivation
      , procedure (AParameter: TRttiParameter; AParameterValue: TValue)
        var
          LOutputParamJSON: TJSONObject;
        begin
          LOutputParamJSON := TJSONObject.Create;
          try
            LOutputParamJSON.WriteTValue('name', AParameter.Name, LSerializationOptions);
            LOutputParamJSON.WriteTValue('value', AParameterValue, LSerializationOptions);

            if not Assigned(LOutputParams) then
              LOutputParams := TJSONArray.Create;
            LOutputParams.Add(LOutputParamJSON);
          except
            LOutputParamJSON.Free;
            raise;
          end;
        end
      , function (AParameter: TRttiParameter): Boolean
        begin
          Result := ([pfOut, pfVar] * AParameter.Flags) <> []; // is a var or out argument
        end
    );
    if Assigned(LOutputParams) then
      LResult.AddPair('outputParams', LOutputParams);

    TJSONValueWriter.WriteJSONValue(LResult, AMediaType, AOutputStream, AActivation);
  finally
    LResult.Free;
  end;
end;

{ TPrimitiveTypesWriter }

function TPrimitiveTypesWriter.GetProducesValue(const AActivation: IMARSActivation;
  var AContentType: string): Boolean;
var
  LProduces: string;
  LFound: Boolean;
  LProducesProc: TProc<ProducesAttribute>;
  LDefault: string;
begin
  LFound := False;
  LProduces := '';

  LProducesProc :=
    procedure(AAttr: ProducesAttribute)
    begin
      LProduces := AAttr.Value;
      LFound := True;
    end;
  if not TRttiHelper.IfHasAttribute<ProducesAttribute>(AActivation.MethodAttributes, LProducesProc) then
    TRttiHelper.IfHasAttribute<ProducesAttribute>(AActivation.ResourceAttributes, LProducesProc);

  // nothing declared: the Produces.Default parameter of the application, as for the negotiation
  if not LFound then
    for LDefault in TMARSMessageBodyRegistry.GetDefaultProduces(AActivation.Application) do
    begin
      LProduces := LDefault;
      LFound := True;
      Break;
    end;

  Result := LFound;
  if Result then
    AContentType := LProduces;
end;

procedure TPrimitiveTypesWriter.WriteTo(const AValue: TValue;
  const AMediaType: TMediaType; AOutputStream: TStream;
  const AActivation: IMARSActivation);
var
  LEncoding: TEncoding;
  LContentBytes: TBytes;
  LContent: string;
  LContentType: string;
  LEncodingName: string;
  LDeclared: TMediaTypeList;
begin
  if not TMARSMessageBodyWriter.GetDesiredEncoding(AActivation, LEncoding) then
    LEncoding := TEncoding.UTF8; // UTF8 by default
  LEncodingName := GetEncodingName(LEncoding);

  // the negotiated media type when the endpoint declares it ([Produces], Produces.Default): the
  // developer vouches for the format of the text. For a wildcard (*/*, text/*) the first declared
  // one. Otherwise (a media type only the client asked for) the text is labelled as what it is,
  // text/plain
  LContentType := '';
  if Assigned(AMediaType) and not AMediaType.ToString.Contains('*') then
  begin
    LDeclared := TMARSMessageBodyRegistry.Instance.GetProducesMediaTypes(AActivation);
    try
      if LDeclared.Contains(AMediaType.ToString) then
        LContentType := AMediaType.ToString;
    finally
      LDeclared.Free;
    end;
  end
  else if not GetProducesValue(AActivation, LContentType) then
    LContentType := '';
  if (LContentType = '') or LContentType.Contains('*') then
    LContentType := TMediaType.TEXT_PLAIN;

  if not LContentType.ToLower.Contains('charset=') then
    LContentType := LContentType + '; charset=' + LEncodingName;
  AActivation.Response.ContentType := LContentType;

  LContent := TValueToString(AValue);

  LContentBytes := LEncoding.GetBytes(LContent);
  AOutputStream.Write(LContentBytes, Length(LContentBytes));
end;

{ TXMLWriter }

{$IFDEF FPC}
// shortcut: UTF-8 only (WriteXMLFile of fcl-xml), whatever the encoding asked for; and no TDOMNode (it belongs
// to its document, which MARS would not free): add them when a resource needs them
procedure TXMLWriter.WriteTo(const AValue: TValue; const AMediaType: TMediaType;
  AOutputStream: TStream; const AActivation: IMARSActivation);
begin
  if AValue.IsObject and (AValue.AsObject is TXMLDocument) then
    WriteXMLFile(TXMLDocument(AValue.AsObject), AOutputStream);
end;
{$ELSE}
procedure TXMLWriter.WriteTo(const AValue: TValue; const AMediaType: TMediaType;
  AOutputStream: TStream; const AActivation: IMARSActivation);
var
  LEncoding: TEncoding;
  LContentBytes: TBytes;
  LXMLDocument: IXMLDocument;
  LXMLString: string;
  LXMLNode: IXMLNode;
begin
  if not TMARSMessageBodyWriter.GetDesiredEncoding(AActivation, LEncoding) then
    LEncoding := TEncoding.UTF8; // UTF8 by default

  LXMLString := '';
  if AValue.IsType<string> then
    LXMLString := AValue.AsType<string>
  else if AValue.IsType<IXMLDocument> then
  begin
    LXMLDocument := AValue.AsType<IXMLDocument>;
    LXMLDocument.SaveToXML(LXMLString);
  end
  else if AValue.IsType<IXMLNode> then
  begin
    LXMLNode := AValue.AsType<IXMLNode>;
    LXMLString := LXMLNode.XML;
  end;

  if LXMLString = '' then
    Exit;

  LContentBytes := LEncoding.GetBytes(LXMLString);
  AOutputStream.Write(LContentBytes, Length(LContentBytes));
end;
{$ENDIF}

class procedure TXMLWriter.WriteXML(const AValue: TValue;
  const AMediaType: TMediaType; AOutputStream: TStream;
  const AActivation: IMARSActivation);
begin
  TMARSMessageBodyWriter.WriteWith<TXMLWriter>(AValue, AMediaType, AOutputStream, AActivation);
end;


{ TObjectListOfTWriter }

procedure TObjectListOfTWriter.WriteTo(const AValue: TValue;
  const AMediaType: TMediaType; AOutputStream: TStream;
  const AActivation: IMARSActivation);
var
  LArray : TArray<TObject>;
begin
  LArray := [];

  TRttiHelper.EnumerateObjectList(AValue.AsObject
  , procedure (Item: TValue)
    begin
      LArray := LArray + [Item.AsObject];
    end
  );

  TMARSMessageBodyWriter.WriteWith<TArrayOfObjectWriter>(
    TValue.From<TArray<TObject>>(LArray)
  , AMediaType, AOutputStream, AActivation
  );
end;

procedure RegisterWriters;
begin
  TMARSMessageBodyRegistry.Instance.RegisterWriter<TJSONValue>(TJSONValueWriter);
  TMARSMessageBodyRegistry.Instance.RegisterWriter(
    TJSONValueWriter
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
      begin
        Result := (AType.Handle = TypeInfo(TJSONRawString)) and (AMediaType = TMediaType.APPLICATION_JSON);
      end
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
      begin
        Result := TMARSMessageBodyRegistry.AFFINITY_MEDIUM;
      end
  );
  TMARSMessageBodyRegistry.Instance.RegisterWriter(
    TJSONValueWriter
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
      begin
        Result := (AType.Handle = TypeInfo(TArray<string>)) and (AMediaType = TMediaType.APPLICATION_JSON);
      end
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
      begin
        Result := TMARSMessageBodyRegistry.AFFINITY_MEDIUM;
      end
  );


{$IFDEF FPC}
  TMARSMessageBodyRegistry.Instance.RegisterWriter<TXMLDocument>(TXMLWriter);
{$ELSE}
  TMARSMessageBodyRegistry.Instance.RegisterWriter<IXMLDocument>(TXMLWriter);
  TMARSMessageBodyRegistry.Instance.RegisterWriter<IXMLNode>(TXMLWriter);
{$ENDIF}

  TMARSMessageBodyRegistry.Instance.RegisterWriter<TStream>(TStreamValueWriter);

  TMARSMessageBodyRegistry.Instance.RegisterWriter(
    TObjectWriter
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
      begin
        Result := AType.IsObjectOfType<TObject>;
      end
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
      begin
        Result := TMARSMessageBodyRegistry.AFFINITY_MEDIUM;
      end
  );


  TMARSMessageBodyRegistry.Instance.RegisterWriter(
    TArrayOfObjectWriter
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
      begin
        Result := AType.IsDynamicArrayOf<TObject>;
      end
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
      begin
        Result := TMARSMessageBodyRegistry.AFFINITY_MEDIUM;
      end
  );

  TMARSMessageBodyRegistry.Instance.RegisterWriter(
    TObjectListOfTWriter
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
      begin
        Result := IsObjectListOfT(AType);
      end
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
      begin
        Result := TMARSMessageBodyRegistry.AFFINITY_MEDIUM + 10;
      end
  );

  TMARSMessageBodyRegistry.Instance.RegisterWriter(
    TRecordWriter
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
      begin
        Result := AType.IsRecord;
      end
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
      begin
        Result := TMARSMessageBodyRegistry.AFFINITY_MEDIUM;
      end
  );

  TMARSMessageBodyRegistry.Instance.RegisterWriter(
    TArrayOfRecordWriter
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
      begin
        Result := AType.IsDynamicArrayOfRecord;
      end
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
      begin
        Result := TMARSMessageBodyRegistry.AFFINITY_MEDIUM;
      end
  );

  TMARSMessageBodyRegistry.Instance.RegisterWriter(
    TStandardMethodWriter
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
      begin
        Result := (AMediaType = TMediaType.APPLICATION_JSON) or (AMediaType = TMediaType.WILDCARD);
      end
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
      begin
        Result := TMARSMessageBodyRegistry.AFFINITY_ZERO;
      end
  );

  TMARSMessageBodyRegistry.Instance.RegisterWriter(
    TPrimitiveTypesWriter
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
      begin
        Result := (AType.TypeKind in [tkInteger, tkInt64, tkChar, tkEnumeration{$IFDEF FPC}, tkBool, tkQWord{$ENDIF}, tkFloat,
          tkString, tkSet, tkWChar, tkLString, tkWString, tkVariant, tkUString])
          // records and arrays as "(Field: value)" / "[a, b]" text: only when text/plain is what
          // the endpoint produces or the client asks for, never under another media type
          or ((AType.TypeKind in [tkArray, tkRecord{$ifdef Delphi11Alexandria_UP}, tkMRecord{$endif}, tkDynArray])
            and AMediaType.ToLower.StartsWith(TMediaType.TEXT_PLAIN));
      end
    , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
      begin
        // strings, numbers and the like for a client that accepts anything (no Accept, */*,
        // no [Produces]): as text/plain rather than wrapped by TStandardMethodWriter
        if (AMediaType = TMediaType.WILDCARD)
          and (AType.TypeKind in [tkInteger, tkInt64, tkChar, tkEnumeration{$IFDEF FPC}, tkBool, tkQWord{$ENDIF}, tkFloat,
            tkString, tkWChar, tkLString, tkWString, tkUString])
        then
          Result := TMARSMessageBodyRegistry.AFFINITY_VERY_LOW
        else
          Result := TMARSMessageBodyRegistry.AFFINITY_ZERO;
      end
  );
end;

initialization
  TJSONValueWriter.DefaultEscapeNonASCII := True;
  RegisterWriters;

end.
