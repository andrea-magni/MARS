(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Core.MessageBodyWriter;

interface

uses {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}
  System.Classes, System.SysUtils, System.Rtti, System.Generics.Defaults, System.Generics.Collections
, MARS.Core.MediaType, MARS.Core.Declarations, MARS.Core.Classes
, MARS.Core.Activation.Interfaces, MARS.Core.Application.Interfaces
;

type
  IMessageBodyWriter = interface
  ['{C22068E1-3085-482D-9EAB-4829C7AE87C0}']
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);
  end;

  IMessageBodyStreamProvider = interface
  ['{D7D8F553-B0A4-4554-8135-AC23202DBE53}']
    function GetStream(const AValue: TValue; const AMediaType: TMediaType;
      const AActivation: IMARSActivation): TStream;
  end;

  IMessageServerSideEventsProvider = interface
  ['{C6449898-90C7-4FD6-980E-4E80A54EEAC1}']
    procedure GenerateEvents(const AValue: TValue; const AMediaType: TMediaType;
      const AActivation: IMARSActivation);
  end;


  TIsWritableFunction = reference to function(AType: TRttiType;
    const AAttributes: TAttributeArray; AMediaType: string): Boolean;
  TGetAffinityFunction = reference to function(AType: TRttiType;
    const AAttributes: TAttributeArray; AMediaType: string): Integer;

  TEntryInfo = record
    _RttiType: TRttiType;
    RttiName: string;
    CreateInstance: TFunc<IMessageBodyWriter>;
    IsWritable: TIsWritableFunction;
    GetAffinity: TGetAffinityFunction;
  end;

  TMARSMessageBodyRegistry = class
  private
  private
    FRegistry: TList<TEntryInfo>;
    FRttiContext: TRttiContext;
    class var _Instance: TMARSMessageBodyRegistry;
    class function GetInstance: TMARSMessageBodyRegistry; static;
  protected
    function GetProducesMediaTypes(const AObject: TRttiObject): TMediaTypeList; overload;
  public
    // What the endpoint of AActivation declares it produces: [Produces] of the method, else of the
    // resource (or route group), else the Produces.Default of the application. The caller frees it.
    function GetProducesMediaTypes(const AActivation: IMARSActivation): TMediaTypeList; overload;
    constructor Create;
    destructor Destroy; override;

    procedure RegisterWriter(const ACreateInstance: TFunc<IMessageBodyWriter>;
      const AIsWritable: TIsWritableFunction; const AGetAffinity: TGetAffinityFunction;
      AWriterRttiType: TRttiType); overload;

    procedure RegisterWriter(const AWriterClass: TClass;
      const AIsWritable: TIsWritableFunction; const AGetAffinity: TGetAffinityFunction); overload;

    procedure RegisterWriter(const AWriterClass: TClass; const ASubjectClass: TClass;
      const AGetAffinity: TGetAffinityFunction); overload;

    procedure RegisterWriter<T>(const AWriterClass: TClass;
      const AGetAffinity: TGetAffinityFunction = nil); overload;

    procedure FindWriter(const AActivation: IMARSActivation;
      out AWriter: IMessageBodyWriter; out AMediaType: TMediaType); overload;
    procedure FindWriter(const AActivation: IMARSActivation;
      const AAccept: string; const AReturnType: TRttiType;
      out AWriter: IMessageBodyWriter; out AMediaType: TMediaType); overload;
    // Media types of the Produces.Default parameter of the application (comma separated):
    // what an endpoint produces when neither its method nor its resource declares [Produces]
    class function GetDefaultProduces(const AApplication: IMARSApplication): TArray<string>;

    // Media types a registered writer can produce for AReturnType within the Produces list of the
    // activation (or the defaults), whatever the client accepts. Empty: no writer for the type.
    function GetWritableMediaTypes(const AActivation: IMARSActivation;
      const AReturnType: TRttiType): TArray<string>;


    procedure Enumerate(const AProc: TProc<TEntryInfo>);

    class property Instance: TMARSMessageBodyRegistry read GetInstance;
    class function GetDefaultClassAffinityFunc<T>: TGetAffinityFunction;
    class destructor ClassDestructor;

    const AFFINITY_HIGH = 100;
    const AFFINITY_MEDIUM = 50;
    const AFFINITY_LOW = 10;
    const AFFINITY_VERY_LOW = 1;
    const AFFINITY_ZERO = 0;

    const PRODUCES_DEFAULT_PARAM = 'Produces.Default';
  end;

  // the functions of RegisterWriter<T> and GetDefaultClassAffinityFunc<T>
  // (FPC: a generic method cannot hold a closure when another unit specializes it, a method of a
  // generic class can)
  TMARSMessageBodyWriterFuncs<T> = class
  public
    class function IsWritable: TIsWritableFunction; static;
    class function DefaultClassAffinity: TGetAffinityFunction; static;
  end;

  TMARSMessageBodyWriter = class
  private
  protected
  public
    class procedure WriteWith<T: class, constructor, IMessageBodyWriter>(
      const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation); inline;
    class function GetDesiredEncoding(const AActivation: IMARSActivation;
      var AEncoding: TEncoding): Boolean;
  end;

implementation

uses
  MARS.Core.Utils, MARS.Rtti.Utils, MARS.Core.Exceptions, MARS.Core.Attributes
;

class function TMARSMessageBodyWriter.GetDesiredEncoding(const AActivation: IMARSActivation; var AEncoding: TEncoding): Boolean;
var
  LEncoding: TEncoding;
  LFound: Boolean;
  LEncodingProc: TProc<EncodingAttribute>;
begin
  if not Assigned(AActivation) then
  begin
    AEncoding := TEncoding.UTF8;
    Result := False;
    Exit;
  end;

  LFound := False;
  LEncodingProc :=
    procedure(AAttr: EncodingAttribute)
    begin
      LEncoding := AAttr.Encoding;
      LFound := True;
    end;
  // look for attribute on Method, fallback on Resource
  if not TRttiHelper.IfHasAttribute<EncodingAttribute>(AActivation.MethodAttributes, LEncodingProc) then
    TRttiHelper.IfHasAttribute<EncodingAttribute>(AActivation.ResourceAttributes, LEncodingProc);

  Result := False;
  if LFound then
  begin
    AEncoding := LEncoding;
    Result := True;
  end;
end;

{ TMARSMessageBodyWriter }

class procedure TMARSMessageBodyWriter.WriteWith<T>(const AValue: TValue;
  const AMediaType: TMediaType; AOutputStream: TStream;
  const AActivation: IMARSActivation);
var
  LMBWriter: IMessageBodyWriter;
begin
  LMBWriter := T.Create;
  LMBWriter.WriteTo(AValue, AMediaType, AOutputStream, AActivation);
  {$IFDEF DEBUG}
  if Assigned(AActivation) then
    AActivation.Response.SetHeader(
      'X-MARS-MBW-WriteWith'
    , Format('%s, MediaType: %s', [T.ClassName, AMediaType.ToStringDebug])
    );
  {$ENDIF}
end;


{ TMARSMessageBodyRegistry }

class destructor TMARSMessageBodyRegistry.ClassDestructor;
begin
  if Assigned(_Instance) then
    FreeAndNil(_Instance);
end;

constructor TMARSMessageBodyRegistry.Create;
begin
  inherited Create;

  FRegistry := TList<TEntryInfo>.Create;
  FRttiContext := TRttiContext.Create;
end;

destructor TMARSMessageBodyRegistry.Destroy;
begin
  FRegistry.Free;
  inherited;
end;

procedure TMARSMessageBodyRegistry.Enumerate(const AProc: TProc<TEntryInfo>);
var
  LEntry: TEntryInfo;
begin
  for LEntry in FRegistry do
    AProc(LEntry);
end;

procedure TMARSMessageBodyRegistry.FindWriter(
  const AActivation: IMARSActivation;
  out AWriter: IMessageBodyWriter; out AMediaType: TMediaType);
begin
  FindWriter(AActivation, AActivation.Request.Accept, AActivation.MethodReturnType, AWriter, AMediaType);
end;

procedure TMARSMessageBodyRegistry.FindWriter(
  const AActivation: IMARSActivation;
  const AAccept: string; const AReturnType: TRttiType;
  out AWriter: IMessageBodyWriter; out AMediaType: TMediaType);
var
  LWriterEntry: TEntryInfo;
  LFound: Boolean;
  LCandidateAffinity: Integer;
  LCandidate: TEntryInfo;
  LWriterRttiType: TRttiType;
  LAcceptParser: TAcceptParser;

  LAcceptMediaTypes, LWriterMediaTypes: TMediaTypeList;
  LMethodProducesMediaTypes: TMediaTypeList;
  LAllowedMediaTypes: TArray<string>;
  LMediaTypes: TArray<string>;
  LMediaType: string;
  LCandidateMediaType: string;
  LCandidateQualityFactor: Double;
  LMethodAttributes: TArray<TCustomAttribute>;
  LAffinity: Integer;
  LQualityFactor: Double;
  LPosition, LCandidatePosition: Integer;
  LUseDeclaredOrder: Boolean;

  // the position of AMediaType in LAllowedMediaTypes, i.e. in the order of Accept or, when
  // Accept is a wildcard, of [Produces]. Without a [Produces] the list is a synthetic default:
  // every media type ranks the same and the affinity of the writers decides (scalars stay
  // text/plain, see #231)
  function PositionOf(const AMediaType: string): Integer;
  begin
    if not LUseDeclaredOrder then
      Exit(0);
    for Result := 0 to High(LAllowedMediaTypes) do
      if LAllowedMediaTypes[Result] = AMediaType then
        Exit;
    Result := High(Integer);
  end;

begin
  LMethodAttributes := AActivation.MethodAttributes;

  AMediaType := nil;
  AWriter := nil;
  LFound := False;
  LCandidateAffinity := -1;
  LCandidateMediaType := '';
  LCandidateQualityFactor := -1;
  LCandidatePosition := High(Integer);

  if not Assigned(AReturnType) then
    Exit; // no serialization

  // consider client's Accept
  LAcceptParser := TAcceptParser.Create(AAccept);
  try
    LAcceptMediaTypes := LAcceptParser.MediaTypeList;

    // consider Activation Produces list (method + super class + resource class)
    LMethodProducesMediaTypes := GetProducesMediaTypes(AActivation);
    try
      LUseDeclaredOrder := LMethodProducesMediaTypes.Count > 0;
      if LMethodProducesMediaTypes.Count > 0 then
        LAllowedMediaTypes := TMediaTypeList.Intersect(LAcceptMediaTypes, LMethodProducesMediaTypes)
      else
        LAllowedMediaTypes := LAcceptMediaTypes.ToArrayOfString;

        if (Length(LAllowedMediaTypes) = 0)
          or ((Length(LAllowedMediaTypes) = 1) and (LAllowedMediaTypes[0] = TMediaType.WILDCARD))
        then // defaults
        begin
          if LMethodProducesMediaTypes.Count > 0 then
            LAllowedMediaTypes := LMethodProducesMediaTypes.ToArrayOfString
          else
          begin
            SetLength(LAllowedMediaTypes, 2);
            LAllowedMediaTypes[0] := TMediaType.APPLICATION_JSON;
            LAllowedMediaTypes[1] := TMediaType.WILDCARD;
          end;
        end;

        // collect compatible writers
        for LWriterEntry in FRegistry do
        begin
          LWriterRttiType := {$IFDEF FPC}LWriterEntry._RttiType{$ELSE}FRttiContext.FindType(LWriterEntry.RttiName){$ENDIF};
          LWriterMediaTypes := GetProducesMediaTypes(LWriterRttiType);
          try
            if LWriterMediaTypes.Contains(TMediaType.WILDCARD) then
              LMediaTypes := LAllowedMediaTypes
            else
              LMediaTypes := TMediaTypeList.Intersect(LAllowedMediaTypes, LWriterMediaTypes);
            for LMediaType in LMediaTypes do
            begin
              LAffinity := LWriterEntry.GetAffinity(AReturnType, LMethodAttributes, LMediaType);
              if LWriterEntry.IsWritable(AReturnType, LMethodAttributes, LMediaType) then
              begin
                LQualityFactor := LAcceptMediaTypes.GetQualityFactor(LMediaType);
                LPosition := PositionOf(LMediaType);
                // the quality factor of the client first, then the preference of the server
                // (LAllowedMediaTypes keeps the order of Accept, or of [Produces] when Accept
                // is a wildcard), then the specialization of the writer (#318)
                if not LFound
                   or (LCandidateQualityFactor < LQualityFactor)
                   or ((LCandidateQualityFactor = LQualityFactor) and (LCandidatePosition > LPosition))
                   or (
                     (LCandidateQualityFactor = LQualityFactor) and (LCandidatePosition = LPosition)
                     and (LCandidateAffinity < LAffinity)
                   )
                then
                begin
                  LCandidate := LWriterEntry;
                  LCandidateAffinity := LAffinity;
                  LCandidateMediaType := LMediaType;
                  LCandidateQualityFactor := LQualityFactor;
                  LCandidatePosition := LPosition;
                  LFound := True;
                end;
              end;
            end;
          finally
            LWriterMediaTypes.Free;
          end;
        end;

      if LFound then
      begin
        // */* is not a media type for the response: use the first one the writer declares
        // (writers that declare only */*, i.e. TPrimitiveTypesWriter, set their own)
        if LCandidateMediaType = TMediaType.WILDCARD then
        begin
          LWriterMediaTypes := GetProducesMediaTypes({$IFDEF FPC}LCandidate._RttiType{$ELSE}FRttiContext.FindType(LCandidate.RttiName){$ENDIF});
          try
            for LMediaType in LWriterMediaTypes.ToArrayOfString do
              if LMediaType <> TMediaType.WILDCARD then
              begin
                LCandidateMediaType := LMediaType;
                Break;
              end;
          finally
            LWriterMediaTypes.Free;
          end;
        end;

        AWriter := LCandidate.CreateInstance();
        AMediaType := TMediaType.Create(LCandidateMediaType);
        {$IFDEF DEBUG}
        AActivation.Response.SetHeader(
          'X-MARS-MBW'
        , Format('%s, Affinity: %d, MediaType: %s, QualityFactor: %.2f', [LCandidate.RttiName, LCandidateAffinity, LCandidateMediaType, LCandidateQualityFactor])
        );
        {$ENDIF}
      end;
    finally
      LMethodProducesMediaTypes.Free;
    end;
  finally
    LAcceptParser.Free;
  end;
end;

function TMARSMessageBodyRegistry.GetWritableMediaTypes(
  const AActivation: IMARSActivation; const AReturnType: TRttiType): TArray<string>;
var
  LWriterEntry: TEntryInfo;
  LMethodProducesMediaTypes, LWriterMediaTypes: TMediaTypeList;
  LAllowedMediaTypes, LMediaTypes: TArray<string>;
  LMediaType: string;
  LMethodAttributes: TArray<TCustomAttribute>;
  LResult: TList<string>;
begin
  Result := [];
  if not Assigned(AReturnType) then
    Exit;

  LMethodAttributes := AActivation.MethodAttributes;

  // the same defaults FindWriter applies when the client accepts anything
  LMethodProducesMediaTypes := GetProducesMediaTypes(AActivation);
  try
    if LMethodProducesMediaTypes.Count > 0 then
      LAllowedMediaTypes := LMethodProducesMediaTypes.ToArrayOfString
    else
      LAllowedMediaTypes := [TMediaType.APPLICATION_JSON, TMediaType.WILDCARD];
  finally
    LMethodProducesMediaTypes.Free;
  end;

  LResult := TList<string>.Create;
  try
    for LWriterEntry in FRegistry do
    begin
      LWriterMediaTypes := GetProducesMediaTypes({$IFDEF FPC}LWriterEntry._RttiType{$ELSE}FRttiContext.FindType(LWriterEntry.RttiName){$ENDIF});
      try
        if LWriterMediaTypes.Contains(TMediaType.WILDCARD) then
          LMediaTypes := LAllowedMediaTypes
        else
          LMediaTypes := TMediaTypeList.Intersect(LAllowedMediaTypes, LWriterMediaTypes);
        for LMediaType in LMediaTypes do
          if (not LResult.Contains(LMediaType))
            and LWriterEntry.IsWritable(AReturnType, LMethodAttributes, LMediaType)
          then
            LResult.Add(LMediaType);
      finally
        LWriterMediaTypes.Free;
      end;
    end;
    Result := LResult.ToArray;
  finally
    LResult.Free;
  end;
end;

class function TMARSMessageBodyRegistry.GetDefaultClassAffinityFunc<T>: TGetAffinityFunction;
begin
  Result := TMARSMessageBodyWriterFuncs<T>.DefaultClassAffinity();
end;

class function TMARSMessageBodyRegistry.GetInstance: TMARSMessageBodyRegistry;
begin
  if not Assigned(_Instance) then
    _Instance := TMARSMessageBodyRegistry.Create;
  Result := _Instance;
end;

function TMARSMessageBodyRegistry.GetProducesMediaTypes(
  const AActivation: IMARSActivation): TMediaTypeList;
var
  LList: TMediaTypeList;
  LMethod: TRttiMethod;
  LDefault: string;
begin
  LList := TMediaTypeList.Create;
  try
    LMethod := AActivation.Method;

    TRttiHelper.ForEachAttribute<ProducesAttribute>(AActivation.MethodAttributes
    , procedure (AProduces: ProducesAttribute)
      begin
        LList.Add( TMediaType.Create(AProduces.Value) );
      end
    );

    // no RTTI method behind the endpoint: fall back to the resource attributes
    if not Assigned(LMethod) then
    begin
      if LList.Count = 0 then
        TRttiHelper.ForEachAttribute<ProducesAttribute>(AActivation.ResourceAttributes
          , procedure (AProduces: ProducesAttribute)
            begin
              LList.Add( TMediaType.Create(AProduces.Value) );
            end
         );
    end
    else
    begin
      // if AObject is a method, fall back to its class
      if (LList.Count = 0) then
      begin
         (LMethod.Parent).ForEachAttribute<ProducesAttribute>(
            procedure (AProduces: ProducesAttribute)
            begin
              LList.Add( TMediaType.Create(AProduces.Value) );
            end
         );
      end;

      // the Parent class for the method may not be our resource (Resource may be a
      // subclass of LMethod.Parent). We are also looking to the actual Resource class
      // to add Produces
      if LMethod.Parent <> AActivation.Resource then
      begin
        TRttiHelper.ForEachAttribute<ProducesAttribute>(AActivation.ResourceAttributes
          , procedure (AProduces: ProducesAttribute)
            begin
              LList.Add( TMediaType.Create(AProduces.Value) );
            end
         );
      end;
    end;

    // nothing declared: the default of the application, if any
    if LList.Count = 0 then
      for LDefault in GetDefaultProduces(AActivation.Application) do
        LList.Add(TMediaType.Create(LDefault));
  except
    LList.Free;
    raise;
  end;

  Result := LList;
end;

class function TMARSMessageBodyRegistry.GetDefaultProduces(
  const AApplication: IMARSApplication): TArray<string>;
var
  LMediaType: string;
begin
  Result := [];
  if not Assigned(AApplication) then
    Exit;

  for LMediaType in AApplication.Parameters.ByName(PRODUCES_DEFAULT_PARAM, '').AsString.Split([',']) do
    if LMediaType.Trim <> '' then
      Result := Result + [LMediaType.Trim];
end;

function TMARSMessageBodyRegistry.GetProducesMediaTypes(
  const AObject: TRttiObject): TMediaTypeList;
var
  LList: TMediaTypeList;
begin
  LList := TMediaTypeList.Create;
  try
    AObject.ForEachAttribute<ProducesAttribute>(
      procedure (AProduces: ProducesAttribute)
      begin
        LList.Add( TMediaType.Create(AProduces.Value) );
      end
    );

    // if AObject is a method, fall back to its class
    if (LList.Count = 0) and (AObject is TRttiMethod) then
    begin
       (TRttiMethod(AObject).Parent).ForEachAttribute<ProducesAttribute>(
          procedure (AProduces: ProducesAttribute)
          begin
            LList.Add( TMediaType.Create(AProduces.Value) );
          end
       );
    end;
  except
    LList.Free;
    raise;
  end;

  Result := LList;
end;

procedure TMARSMessageBodyRegistry.RegisterWriter(const AWriterClass: TClass;
  const AIsWritable: TIsWritableFunction; const AGetAffinity: TGetAffinityFunction);
begin
  RegisterWriter(
    function : IMessageBodyWriter
    var LInstance: TObject;
    begin
      LInstance := AWriterClass.Create;
      if not Supports(LInstance, IMessageBodyWriter, Result) then
        raise EMARSException.Create('Interface IMessageBodyWriter not implemented: ' + AWriterClass.ClassName);
    end
  , AIsWritable
  , AGetAffinity
  , TRttiContext.Create.GetType(AWriterClass)
  );
end;

procedure TMARSMessageBodyRegistry.RegisterWriter(const AWriterClass,
  ASubjectClass: TClass; const AGetAffinity: TGetAffinityFunction);
begin
  RegisterWriter(
    AWriterClass
  , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
    begin
      Result := Assigned(AType) and AType.IsObjectOfType(ASubjectClass);
    end
  , AGetAffinity
  );
end;

procedure TMARSMessageBodyRegistry.RegisterWriter<T>(const AWriterClass: TClass;
  const AGetAffinity: TGetAffinityFunction);
var
  LGetAffinityFunc: TGetAffinityFunction;
begin
  LGetAffinityFunc := AGetAffinity;
  if not Assigned(LGetAffinityFunc) then
    LGetAffinityFunc := GetDefaultClassAffinityFunc<T>();

  RegisterWriter(AWriterClass, TMARSMessageBodyWriterFuncs<T>.IsWritable(), LGetAffinityFunc);
end;

{ TMARSMessageBodyWriterFuncs<T> }

class function TMARSMessageBodyWriterFuncs<T>.IsWritable: TIsWritableFunction;
begin
  Result :=
    function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
    var
      LType: TRttiType;
    begin
      LType := TRttiContext.Create.GetType(TypeInfo(T));
      Result := Assigned(AType) and (
        (AType = LType) // non class types (records, primitives, Interfaces)
        or (AType.IsInstance and (AType.IsObjectOfType<T>)) // class types
      );
    end;
end;

class function TMARSMessageBodyWriterFuncs<T>.DefaultClassAffinity: TGetAffinityFunction;
begin
  Result :=
    function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
    var
      LType: TRttiType;
    begin
      Result := TMARSMessageBodyRegistry.AFFINITY_ZERO;
      if not Assigned(AType) then
        Exit;

      LType := TRttiContext.Create.GetType(TypeInfo(T));
      if (AType = LType) or (AType.IsObjectOfType<T>(False)) then
        Result := TMARSMessageBodyRegistry.AFFINITY_HIGH
      else if AType.IsObjectOfType<T> then
        Result := TMARSMessageBodyRegistry.AFFINITY_MEDIUM + TMARSMessageBodyRegistry.AFFINITY_LOW;
    end;
end;

procedure TMARSMessageBodyRegistry.RegisterWriter(
  const ACreateInstance: TFunc<IMessageBodyWriter>;
  const AIsWritable: TIsWritableFunction;
  const AGetAffinity: TGetAffinityFunction;
  AWriterRttiType: TRttiType);
var
  LEntryInfo: TEntryInfo;
begin
  LEntryInfo.CreateInstance := ACreateInstance;
  LEntryInfo.IsWritable := AIsWritable;
  LEntryInfo._RttiType := AWriterRttiType;
  LEntryInfo.RttiName := AWriterRttiType.QualifiedName;
  LEntryInfo.GetAffinity := AGetAffinity;

  FRegistry.Add(LEntryInfo)
end;

end.
