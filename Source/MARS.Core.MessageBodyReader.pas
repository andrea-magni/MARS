(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Core.MessageBodyReader;

{$I MARS.inc}

interface

uses {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}
    System.Classes
  , System.SysUtils
  , System.Rtti
  , System.Generics.Defaults
  , System.Generics.Collections
  , MARS.Core.MediaType
  , MARS.Core.Declarations
  , MARS.Core.Classes
  , MARS.Core.Activation.Interfaces
  ;

type
  IMessageBodyReader = interface ['{C22068E1-3085-482D-9EAB-4829C7AE87C0}']
    function ReadFrom(
    const AInputData: TBytes;
      const ADestination: TRttiObject; const AMediaType: TMediaType;
      const AActivation: IMARSActivation
    ): TValue;
  end;

  TIsReadableFunction = reference to function(AType: TRttiType;
    const AAttributes: TAttributeArray; AMediaType: string): Boolean;
  TGetAffinityFunction = reference to function(AType: TRttiType;
    const AAttributes: TAttributeArray; AMediaType: string): Integer;

  TReaderEntryInfo = record
    _RttiType: TRttiType;
    RttiName: string;
    CreateInstance: TFunc<IMessageBodyReader>;
    IsReadable: TIsReadableFunction;
    GetAffinity: TGetAffinityFunction;
  end;

  TMARSMessageBodyReaderRegistry = class
  private
  private
    FRegistry: TList<TReaderEntryInfo>;
    // keeps the RTTI pool, and so the _RttiType of the entries, alive as long as the registry
    FRttiContext: TRttiContext;
    class var _Instance: TMARSMessageBodyReaderRegistry;
    class function GetInstance: TMARSMessageBodyReaderRegistry; static;
  protected
    function GetConsumesMediaTypes(const AObject: TRttiObject): TMediaTypeList;
  public
    constructor Create;
    destructor Destroy; override;

    procedure RegisterReader(
      const ACreateInstance: TFunc<IMessageBodyReader>;
      const AIsReadable: TIsReadableFunction;
      const AGetAffinity: TGetAffinityFunction;
      AReaderRttiType: TRttiType); overload;

    procedure RegisterReader(
      const AReaderClass: TClass;
      const AIsReadable: TIsReadableFunction;
      const AGetAffinity: TGetAffinityFunction); overload;

    procedure RegisterReader(const AReaderClass: TClass; const ASubjectClass: TClass;
      const AGetAffinity: TGetAffinityFunction); overload;

    procedure RegisterReader<T>(const AReaderClass: TClass); overload;

    procedure FindReader(const AActivation: IMARSActivation; const ADestination: TRttiObject;
      out AReader: IMessageBodyReader; out AMediaType: TMediaType);

    procedure Enumerate(const AProc: TProc<TReaderEntryInfo>);

    class property Instance: TMARSMessageBodyReaderRegistry read GetInstance;
    class function GetDefaultClassAffinityFunc<T>: TGetAffinityFunction;
    class destructor ClassDestructor;

    const AFFINITY_HIGH = 100;
    const AFFINITY_MEDIUM = 50;
    const AFFINITY_LOW = 10;
    const AFFINITY_VERY_LOW = 1;
    const AFFINITY_ZERO = 0;
  end;

  // the functions of RegisterReader<T> and GetDefaultClassAffinityFunc<T>
  // (FPC: a generic method cannot hold a closure when another unit specializes it, a method of a
  // generic class can)
  TMARSMessageBodyReaderFuncs<T> = class
  public
    class function IsReadable: TIsReadableFunction; static;
    class function DefaultClassAffinity: TGetAffinityFunction; static;
  end;

  TMARSMessageBodyReader = class
  private
  protected
  public
    class function ReadWith<T: class, constructor, IMessageBodyReader>(
      const AInputData: TBytes;
        const ADestination: TRttiObject; const AMediaType: TMediaType;
        const AActivation: IMARSActivation): TValue; inline;
    class function GetDesiredEncoding(const AActivation: IMARSActivation;
      var AEncoding: TEncoding): Boolean;
  end;


implementation

uses
    MARS.Core.Utils
  , MARS.Rtti.Utils
  , MARS.Core.Exceptions
  , MARS.Core.Attributes
  ;

{ TMARSMessageBodyReaderRegistry }

class destructor TMARSMessageBodyReaderRegistry.ClassDestructor;
begin
  if Assigned(_Instance) then
    FreeAndNil(_Instance);
end;

constructor TMARSMessageBodyReaderRegistry.Create;
begin
  inherited Create;

  FRegistry := TList<TReaderEntryInfo>.Create;
  FRttiContext := TRttiContext.Create;
end;

destructor TMARSMessageBodyReaderRegistry.Destroy;
begin
  FRegistry.Free;
  inherited;
end;

procedure TMARSMessageBodyReaderRegistry.Enumerate(const AProc: TProc<TReaderEntryInfo>);
var
  LEntry: TReaderEntryInfo;
begin
  for LEntry in FRegistry do
    AProc(LEntry);
end;

procedure TMARSMessageBodyReaderRegistry.FindReader(const AActivation: IMARSActivation;
  const ADestination: TRttiObject; out AReader: IMessageBodyReader; out AMediaType: TMediaType);
var
  LMethod: TRttiMethod;
  LReaderEntry: TReaderEntryInfo;
  LFound: Boolean;
  LCandidateAffinity: Integer;
  LCandidate: TReaderEntryInfo;
  LReaderRttiType: TRttiType;

  LReaderMediaTypes: TMediaTypeList;
  LConsumesMediaTypes: TMediaTypeList;
  LAllowedMediaTypes: TArray<string>;
  LMediaTypes: TArray<string>;
  LMediaType: string;
  LCandidateMediaType: string;
  LAttributes: TArray<TCustomAttribute>;
  LAddConsumes: TProc<ConsumesAttribute>;
//  LCandidateQualityFactor: Double;
begin
  AMediaType := nil;
  AReader := nil;
  LFound := False;
  LCandidateAffinity := -1;
  LCandidateMediaType := '';
//  LCandidateQualityFactor := -1;

  Assert(Assigned(ADestination));

  LConsumesMediaTypes := GetConsumesMediaTypes(ADestination);
  LAttributes := ADestination.GetAttributes;

  if (LConsumesMediaTypes.Count = 0) and (ADestination.Parent is TRttiMethod) then
  begin
    LMethod := TRttiMethod(ADestination.Parent);
    FreeAndNil(LConsumesMediaTypes);
    LConsumesMediaTypes := GetConsumesMediaTypes(LMethod);
  end;

  // no RTTI method behind the endpoint (routes): Consumes of the endpoint
  if (LConsumesMediaTypes.Count = 0) and Assigned(AActivation) and not Assigned(AActivation.Method) then
  begin
    LAddConsumes :=
      procedure (AConsumes: ConsumesAttribute)
      begin
        LConsumesMediaTypes.Add(TMediaType.Create(AConsumes.Value));
      end;
    TRttiHelper.ForEachAttribute<ConsumesAttribute>(AActivation.MethodAttributes, LAddConsumes);
    if LConsumesMediaTypes.Count = 0 then
      TRttiHelper.ForEachAttribute<ConsumesAttribute>(AActivation.ResourceAttributes, LAddConsumes);
  end;

  if (Length(LAttributes) = 0) and (ADestination.Parent is TRttiMethod) then
  begin
    LMethod := TRttiMethod(ADestination.Parent);
    LAttributes :=  LAttributes + LMethod.GetAttributes;
  end;

  try
    if LConsumesMediaTypes.Count > 0 then
      LAllowedMediaTypes := LConsumesMediaTypes.ToArrayOfString
    else
      LAllowedMediaTypes := [];

    if (Length(LAllowedMediaTypes) = 0)
      or ((Length(LAllowedMediaTypes) = 1) and (LAllowedMediaTypes[0] = TMediaType.WILDCARD))
    then // defaults
    begin
      if LConsumesMediaTypes.Count > 0 then
        LAllowedMediaTypes := LConsumesMediaTypes.ToArrayOfString
      else
      begin
        SetLength(LAllowedMediaTypes, 2);
        LAllowedMediaTypes[0] := TMediaType.APPLICATION_JSON;
        LAllowedMediaTypes[1] := TMediaType.WILDCARD;
      end;
    end;

      // collect compatible Readers
      for LReaderEntry in FRegistry do
      begin
        LReaderRttiType := LReaderEntry._RttiType;
        LReaderMediaTypes := GetConsumesMediaTypes(LReaderRttiType);
        try
          if LReaderMediaTypes.Contains(TMediaType.WILDCARD) then
            LMediaTypes := LAllowedMediaTypes
          else
            LMediaTypes := TMediaTypeList.Intersect(LAllowedMediaTypes, LReaderMediaTypes);
          for LMediaType in LMediaTypes do
            if LReaderEntry.IsReadable(ADestination.GetRttiType, LAttributes, LMediaType) then
            begin
              if not LFound
                 or (
                   (LCandidateAffinity < LReaderEntry.GetAffinity(ADestination.GetRttiType, LAttributes, LMediaType))
//                   or (LCandidateQualityFactor < LAcceptMediaTypes.GetQualityFactor(LMediaType))
                 )
              then
              begin
                LCandidate := LReaderEntry;
                LCandidateAffinity := LCandidate.GetAffinity(ADestination.GetRttiType, LAttributes, LMediaType);
                LCandidateMediaType := LMediaType;
//                LCandidateQualityFactor := 1;
                LFound := True;
              end;
            end;
        finally
          LReaderMediaTypes.Free;
        end;
      end;

      if LFound then
      begin
        AReader := LCandidate.CreateInstance();
        AMediaType := TMediaType.Create(LCandidateMediaType);
        {$IFDEF DEBUG}
        AActivation.Response.SetHeader(
          'X-MARS-MBR'
        , Format('%s, Affinity: %d, MediaType: %s'{ + ', QualityFactor: %.2f'}, [LCandidate.RttiName, LCandidateAffinity, LCandidateMediaType{, LCandidateQualityFactor}])
        );
        {$ENDIF}
      end;
  finally
    LConsumesMediaTypes.Free;
  end;
end;

class function TMARSMessageBodyReaderRegistry.GetDefaultClassAffinityFunc<T>: TGetAffinityFunction;
begin
  Result := TMARSMessageBodyReaderFuncs<T>.DefaultClassAffinity();
end;

class function TMARSMessageBodyReaderRegistry.GetInstance: TMARSMessageBodyReaderRegistry;
begin
  if not Assigned(_Instance) then
    _Instance := TMARSMessageBodyReaderRegistry.Create;
  Result := _Instance;
end;

function TMARSMessageBodyReaderRegistry.GetConsumesMediaTypes(
  const AObject: TRttiObject): TMediaTypeList;
var
  LList: TMediaTypeList;
begin
  LList := TMediaTypeList.Create;

  AObject.ForEachAttribute<ConsumesAttribute>(
    procedure (AConsumes: ConsumesAttribute)
    begin
      LList.Add( TMediaType.Create(AConsumes.Value) );
    end
  );

  // if AObject is a method, fall back to its class
  if (LList.Count = 0) and (AObject is TRttiMethod) then
  begin
     (TRttiMethod(AObject).Parent).ForEachAttribute<ConsumesAttribute>(
        procedure (AConsumes: ConsumesAttribute)
        begin
          LList.Add( TMediaType.Create(AConsumes.Value) );
        end
     );
  end;


  Result := LList;
end;

procedure TMARSMessageBodyReaderRegistry.RegisterReader(const AReaderClass: TClass;
  const AIsReadable: TIsReadableFunction; const AGetAffinity: TGetAffinityFunction);
begin
  RegisterReader(
    function : IMessageBodyReader
    var LInstance: TObject;
    begin
      LInstance := AReaderClass.Create;
      if not Supports(LInstance, IMessageBodyReader, Result) then
        raise EMARSException.Create('Interface IMessageBodyReader not implemented');
    end
    , AIsReadable
    , AGetAffinity
    , TRttiContext.Create.GetType(AReaderClass)
  );
end;

procedure TMARSMessageBodyReaderRegistry.RegisterReader(const AReaderClass,
  ASubjectClass: TClass; const AGetAffinity: TGetAffinityFunction);
begin
  RegisterReader(
    AReaderClass,
    function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
    begin
      Result := Assigned(AType) and AType.IsObjectOfType(ASubjectClass);
    end,
    AGetAffinity
  );
end;

procedure TMARSMessageBodyReaderRegistry.RegisterReader<T>(const AReaderClass: TClass);
begin
  RegisterReader(
    AReaderClass
    , TMARSMessageBodyReaderFuncs<T>.IsReadable()
    , TMARSMessageBodyReaderFuncs<T>.DefaultClassAffinity()
  );
end;

{ TMARSMessageBodyReaderFuncs<T> }

class function TMARSMessageBodyReaderFuncs<T>.IsReadable: TIsReadableFunction;
begin
  Result :=
    function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
    var
      LType: TRttiType;
    begin
      LType := TRttiContext.Create.GetType(TypeInfo(T));
      Result := False;
      if Assigned(AType) then
      begin
        Result := (AType = LType);
        if not Result then
          Result := AType.IsObjectOfType<T>();
      end;
    end;
end;

class function TMARSMessageBodyReaderFuncs<T>.DefaultClassAffinity: TGetAffinityFunction;
begin
  Result :=
    function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
    var
      LType: TRttiType;
    begin
      Result := 0;
      if not Assigned(AType) then
        Exit;

      LType := TRttiContext.Create.GetType(TypeInfo(T));
      if (AType = LType) then
        Result := 100
      else if AType.IsObjectOfType<T>(False) then
        Result := 95
      else if AType.IsObjectOfType<T> then
        Result := 90;
    end;
end;

procedure TMARSMessageBodyReaderRegistry.RegisterReader(
  const ACreateInstance: TFunc<IMessageBodyReader>;
  const AIsReadable: TIsReadableFunction;
  const AGetAffinity: TGetAffinityFunction;
  AReaderRttiType: TRttiType);
var
  LEntryInfo: TReaderEntryInfo;
begin
  LEntryInfo.CreateInstance := ACreateInstance;
  LEntryInfo.IsReadable := AIsReadable;
  LEntryInfo._RttiType := AReaderRttiType;
  LEntryInfo.RttiName := AReaderRttiType.QualifiedName;
  LEntryInfo.GetAffinity := AGetAffinity;

  FRegistry.Add(LEntryInfo)
end;

{ TMARSMessageBodyReader }

class function TMARSMessageBodyReader.GetDesiredEncoding(
  const AActivation: IMARSActivation; var AEncoding: TEncoding): Boolean;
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

class function TMARSMessageBodyReader.ReadWith<T>(
  const AInputData: TBytes;
  const ADestination: TRttiObject; const AMediaType: TMediaType;
  const AActivation: IMARSActivation): TValue;
var
  LMBReader: IMessageBodyReader;
begin
  LMBReader := T.Create;
  Result := LMBReader.ReadFrom(AInputData, ADestination, AMediaType, AActivation);
  {$IFDEF DEBUG}
  AActivation.Response.SetHeader(
    'X-MARS-MBR-ReadWith'
  , Format('%s, MediaType: %s', [T.ClassName, AMediaType.ToStringDebug])
  );
  {$ENDIF}
end;

end.
