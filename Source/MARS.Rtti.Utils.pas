(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Rtti.Utils;

{$I MARS.inc}

interface

uses {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}
  System.SysUtils, System.Classes, System.Rtti, System.TypInfo
  , MARS.Core.JSON
  , Data.Db; // the case of the FPC unit: on Linux, unit file names are case sensitive

type
  TRttiObjectHelper = class helper for TRttiObject
  public
    function IsProperty: Boolean;
    function AsProperty: TRttiProperty;
    function IsField: Boolean;
    function AsField: TRttiField;
    function IsReadable: Boolean;
    function IsWritable: Boolean;

    function GetValue(AInstance: Pointer): TValue;

    function GetRttiType: TRttiType;
    function GetRttiTypeName: string;
    procedure SetValue(AInstance: Pointer; const AValue: TValue);

    // FPC: inline on these generic methods of a helper breaks the calls that pass a closure
    // FPC: no default, so that HasAttribute<T> is the one of TRttiObject (the same, not inherited)
    function HasAttribute<T: TCustomAttribute>(const AInherited: Boolean{$IFNDEF FPC} = False{$ENDIF}): Boolean; overload; {$IFNDEF FPC}inline;{$ENDIF}
    function HasAttribute<T: TCustomAttribute>(
      const ADoSomething: TProc<T>; const AInherited: Boolean = False): Boolean; overload; {$IFNDEF FPC}inline;{$ENDIF}

    function GetAllAttributes(const AInherited: Boolean = False): TArray<TCustomAttribute>; inline;

    {$IF not DEFINED(Delphi11Alexandria_UP) and not DEFINED(FPC)} // FPC: TRttiObject has it
    function GetAttribute<T: TCustomAttribute>(): T;
    {$ENDIF}

    function ForEachAttribute<T: TCustomAttribute>(
      const ADoSomething: TProc<T>; const AInherited: Boolean = False): Integer; overload; {$IFNDEF FPC}inline;{$ENDIF}
    function ForEachAttribute<T: TCustomAttribute>(
      const ADoSomething: TFunc<T, Boolean>; const AInherited: Boolean = False): Integer; overload; {$IFNDEF FPC}inline;{$ENDIF}
  end;

  TRttiTypeHelper = class helper(TRttiObjectHelper) for TRttiType
  protected
  public
    function ForEachMethodWithAttribute<T: TCustomAttribute>(
      const ADoSomething: TFunc<TRttiMethod, T, Boolean>): Integer; {$IFNDEF FPC}inline;{$ENDIF}

    function ForEachFieldWithAttribute<T: TCustomAttribute>(
      const ADoSomething: TFunc<TRttiField, T, Boolean>): Integer;

    function ForEachPropertyWithAttribute<T: TCustomAttribute>(
      const ADoSomething: TFunc<TRttiProperty, T, Boolean>): Integer;

    function IsDynamicArrayOf<T>(const AAllowInheritance: Boolean = True): Boolean;
    function IsDynamicArrayOfRecord: Boolean;
    function IsArray: Boolean; overload;
    function IsArray(out AElementType: TRttiType): Boolean; overload;
    function GetArrayElementType: TRttiType;
    // QualifiedName raises ENonPublicType for a type declared in a program or in an implementation section
    function QualifiedNameOrName: string;

    function IsDictionaryOfStringAndT(): Boolean; overload;
    function IsDictionaryOfStringAndT(out AElementType: TRttiType): Boolean; overload;
    function IsObjectListOfT: Boolean; overload;
    function IsObjectListOfT(out AElementType: TRttiType): Boolean; overload;

    function IsObjectOfType<T>(const AAllowInheritance: Boolean = True): Boolean; overload;
    function IsObjectOfType(const AClass: TClass; const AAllowInheritance: Boolean = True): Boolean; overload;

    function FindMethodFunc<A1,A2,A3,A4,R>(const AName: string): TRttiMethod; overload;
    function FindMethodFunc<A1,A2,A3,R>(const AName: string): TRttiMethod; overload;
    function FindMethodFunc<A1,A2,R>(const AName: string): TRttiMethod; overload;
    function FindMethodFunc<A1,R>(const AName: string): TRttiMethod; overload;

    function FindMethodFunc<R>(const AName: string): TRttiMethod; overload;

    function GetPropertiesAndFields: TArray<TRttiMember>;
  end;

  TRttiHelper = class
  public
    class function MethodParametersMatch(const AMethod: TRttiMethod): Boolean; overload;
    class function MethodParametersMatch<A1>(const AMethod: TRttiMethod): Boolean; overload;
    class function MethodParametersMatch<A1,A2>(const AMethod: TRttiMethod): Boolean; overload;
    class function MethodParametersMatch<A1,A2,A3>(const AMethod: TRttiMethod): Boolean; overload;
    class function MethodParametersMatch<A1,A2,A3,A4>(const AMethod: TRttiMethod): Boolean; overload;

    class function IfHasAttribute<T: TCustomAttribute>(AInstance: TObject): Boolean; overload;
    class function IfHasAttribute<T: TCustomAttribute>(AInstance: TObject; const ADoSomething: TProc<T>): Boolean; overload;

    class function IfHasAttribute<T: TCustomAttribute>(const AAttributes: TArray<TCustomAttribute>; const ADoSomething: TProc<T>;
      const ACheckAllOccurrences: Boolean = False): Boolean; overload;

    class function ForEachAttribute<T: TCustomAttribute>(const AInstance: TObject;
      const ADoSomething: TProc<T>): Integer; overload;

    class function ForEachAttribute<T: TCustomAttribute>(const AAttributes: TArray<TCustomAttribute>;
      const ADoSomething: TProc<T>): Integer; overload;
    class function ForEachAttribute<T: TCustomAttribute>(const AAttributes: TArray<TCustomAttribute>;
      const ADoSomething: TFunc<T, Boolean>): Integer; overload;

    class function ForEachMethodWithAttribute<T: TCustomAttribute>(const AMethods: TArray<TRttiMethod>;
      const ADoSomething: TFunc<TRttiMethod, T, Boolean>): Integer;

    class function ForEachFieldWithAttribute<T: TCustomAttribute>(AInstance: TObject; const ADoSomething: TFunc<TRttiField, T, Boolean>): Integer; overload;
    class function ForEachField(AInstance: TObject; const ADoSomething: TFunc<TRttiField, Boolean>): Integer;

    // FPC resolves the attributes of methods and fields on first use without a lock (TRttiInstanceMethod
    // and TRttiField mark them resolved before reading them): concurrent first requests saw none (404,
    // [JSONName] lost) or crashed. Reads them once, under a lock, for the type, its methods and their
    // parameters (AWithMethods) and, following the types of parameters, results, fields, properties and
    // array elements, for what it reaches. Delphi: nothing to do
    class procedure ResolveAttributes(const AType: TRttiType; const AWithMethods: Boolean = True);
    // AMethod.Invoke(AInstance, AArgs), running the override of the class of AInstance for a virtual method
    // (FPC: TRttiMethod.Invoke runs the code of the class declaring AMethod)
    class function Invoke(const AMethod: TRttiMethod; const AInstance: TObject;
      const AArgs: array of TValue): TValue; static;

    class function FindParameterLessConstructor(const AClass: TClass): TRttiMethod; overload;
    class function FindParameterLessConstructor(const AType: TRttiType): TRttiMethod; overload;

    class procedure EnumerateDictionary(const ADictionary: TObject; const ADoSomething: TProc<TValue, TValue>);
    class procedure EnumerateObjectList(const AObjectList: TObject; const ADoSomething: TProc<TValue>);
    class procedure EnumerateListOfPairOf(const AList: TObject; const ADoSomething: TProc<TValue>);
  end;

  TRecord<R: record> = class
  public
    class procedure ToDataSet(const ARecord: R; const ADataSet: TDataSet; const AAppend: Boolean = False; const ABeforePost: TProc = nil);
    class procedure FromDataSet(var ARecord: R; const ADataSet: TDataSet);
    class function DataSetToArray(const ADataSet: TDataSet): TArray<R>;
    class procedure SetFieldByName(var ARecord: R; const AFieldName: string; const AValue: TValue);
    class function GetFieldByName(var ARecord: R; const AFieldName: string): TValue; overload;
    class function GetFieldByName(var ARecord: R; const AFieldName: string; const ADefault: TValue): TValue; overload;
    class function FromStrings(const AStrings: TStrings): R;
    class procedure ToStrings(const ARecord: R; var AStrings: TStrings; const AClear: Boolean = True);
    class function ToArrayOfString(const ARecord: R): TArray<string>;
    class procedure Clear(var ARecord: R);
  end;
  TOnGetRecordFieldValueProc = reference to procedure (const AName: string; const AField: TRttiField; var AValue: TValue);


  function StringsToRecord(const AStrings: string; const ARecordType: TRttiType;
    const AOnGetFieldValue: TOnGetRecordFieldValueProc = nil): TValue; overload;

  function StringsToRecord(const AStrings: TStrings; const ARecordType: TRttiType;
    const AOnGetFieldValue: TOnGetRecordFieldValueProc = nil): TValue; overload;

  function ExecuteMethod(const AInstance: TValue; const AMethodName: string; const AArguments: array of TValue;
    const ABeforeExecuteProc: TProc{ = nil}; const AAfterExecuteProc: TProc<TValue>{ = nil}): Boolean; overload;

  function ExecuteMethod(const AInstance: TValue; AMethod: TRttiMethod; const AArguments: array of TValue;
    const ABeforeExecuteProc: TProc{ = nil}; const AAfterExecuteProc: TProc<TValue>{ = nil}): Boolean; overload;

  function ReadPropertyValue(AInstance: TObject; const APropertyName: string): TValue; overload;
  function ReadPropertyValue(AInstance: TValue; const APropertyName: string;
    const APropertyOnly: Boolean): TValue; overload;

  function ReadFieldValue(AInstance: TValue; const AMemberName: string): TValue; overload;

  procedure SetArrayLength(var AArray: TValue; const AArrayType: TRttiType; const ANewSize: PNativeInt);

  function StringToTValue(const AString: string; const ADesiredType: TRttiType): TValue;
  // AValue.AsVariant: FPC converts only a TValue holding a Variant, this one the other kinds too
  function TValueAsVariant(const AValue: TValue): Variant;
  // as StringToTValue, but a value that is not of the type raises EConvertError (i.e. 'abc' for an
  // integer, 'maybe' for a Boolean) instead of becoming its default; enumerations by name
  function StrictStringToTValue(const AString: string; const ADesiredType: TRttiType): TValue;

  function IsDictionaryOfStringAndT(const ATypeName: string): Boolean;
  function IsObjectListOfT(const ATypeName: string): Boolean; overload;
  function IsObjectListOfT(const AType: TRttiType): Boolean; overload;
  function IsListOfPairOfStringAndT(const ATypeName: string): Boolean;
{$IFDEF FPC}
  // Free Pascal: the pairs (key, value) of a TDictionary<K, V>, TObjectDictionary<K, V> or
  // TList<TPair<K, V>>. The FPC collections have no RTTI for their methods: their items are read through
  // the RTTI of their fields, which the unit specializing the collection has with {$I MARS.FPC.RTTI.inc}
  // (any K and V). Without it, a typecast to the specialization: K string and V string, Integer, Int64,
  // Double, Boolean or TObject (any class in a TObjectDictionary or a list of pairs); ENotSupportedException
  // for the others
  procedure EnumeratePairsOfString(const ACollection: TObject; const ADoSomething: TProc<TValue, TValue>);
{$ENDIF}

implementation

uses
    System.StrUtils, System.DateUtils, System.Generics.Collections, System.Variants
  , MARS.Core.Utils
{$IFDEF FPC}
  , System.SyncObjs
{$ENDIF}
;

{$IFDEF FPC}
var
  ResolvedLock: TCriticalSection;
  ResolvedTypes: TDictionary<PTypeInfo, Boolean>;

procedure ResolveTypeAttributes(const AType: TRttiType; const AWithMethods: Boolean);
var
  LMethod: TRttiMethod;
  LParameter: TRttiParameter;
  LField: TRttiField;
  LProperty: TRttiProperty;
  LWithMethods: Boolean;
begin
  // the value: whether the methods were read too (a type reached as a field, then registered as a resource)
  if not Assigned(AType)
    or (ResolvedTypes.TryGetValue(AType.Handle, LWithMethods) and (LWithMethods or not AWithMethods)) then
    Exit;
  ResolvedTypes.AddOrSetValue(AType.Handle, AWithMethods);
  try
    AType.GetAttributes;
    if AType is TRttiDynamicArrayType then
      ResolveTypeAttributes(TRttiDynamicArrayType(AType).ElementType, False)
    else if AType is TRttiArrayType then
      ResolveTypeAttributes(TRttiArrayType(AType).ElementType, False);
    if not (AType.IsRecord or AType.IsInstance) then
      Exit;
    if AWithMethods then
      for LMethod in AType.GetMethods do
      begin
        LMethod.GetAttributes;
        for LParameter in LMethod.GetParameters do
        begin
          LParameter.GetAttributes;
          ResolveTypeAttributes(LParameter.ParamType, False);
        end;
        ResolveTypeAttributes(LMethod.ReturnType, False);
      end;
    for LField in AType.GetFields do
    begin
      LField.GetAttributes;
      ResolveTypeAttributes(LField.FieldType, False);
    end;
    for LProperty in AType.GetProperties do
    begin
      LProperty.GetAttributes;
      ResolveTypeAttributes(LProperty.PropertyType, False);
    end;
  except
    // a type with incomplete RTTI: what could be read is read
  end;
end;
{$ENDIF}

class function TRttiHelper.Invoke(const AMethod: TRttiMethod; const AInstance: TObject;
  const AArgs: array of TValue): TValue;
{$IFDEF FPC}
var
  LContext: TRttiContext;
  LMethod: TRttiMethod;
{$ENDIF}
begin
{$IFDEF FPC}
  // TRttiMethod.Invoke of FPC does not dispatch a virtual method through the VMT of the instance: the
  // override of its class instead (GetMethods lists the methods of a class before those of its ancestors)
  if Assigned(AInstance) and not AMethod.IsStatic and not AMethod.IsClassMethod and (AMethod.VirtualIndex >= 0)
    and (AInstance.ClassType <> TRttiInstanceType(AMethod.Parent).MetaclassType)
  then
  begin
    LContext := TRttiContext.Create;
    for LMethod in LContext.GetType(AInstance.ClassType).GetMethods do
      if (LMethod.VirtualIndex = AMethod.VirtualIndex) and SameText(LMethod.Name, AMethod.Name) then
        Exit(LMethod.Invoke(AInstance, AArgs));
  end;
{$ENDIF}
  Result := AMethod.Invoke(AInstance, AArgs);
end;

class procedure TRttiHelper.ResolveAttributes(const AType: TRttiType; const AWithMethods: Boolean);
begin
{$IFDEF FPC}
  ResolvedLock.Enter;
  try
    ResolveTypeAttributes(AType, AWithMethods);
  finally
    ResolvedLock.Leave;
  end;
{$ENDIF}
end;

{$IFDEF FPC}
// the key and the value in variables: FPC on aarch64 passed an empty value along with an empty key when
// both TValue were made in the arguments of the call
procedure EnumerateDictionaryOf<V>(const ADictionary: TObject; const ADoSomething: TProc<TValue, TValue>);
var
  LPair: TPair<string, V>;
  LKey, LValue: TValue;
begin
  for LPair in TDictionary<string, V>(ADictionary) do
  begin
    LKey := TValue.From<string>(LPair.Key);
    LValue := TValue.From<V>(LPair.Value);
    ADoSomething(LKey, LValue);
  end;
end;

procedure EnumerateListOfPairOf<V>(const AList: TObject; const ADoSomething: TProc<TValue, TValue>);
var
  LPair: TPair<string, V>;
  LKey, LValue: TValue;
begin
  for LPair in TList<TPair<string, V>>(AList) do
  begin
    LKey := TValue.From<string>(LPair.Key);
    LValue := TValue.From<V>(LPair.Value);
    ADoSomething(LKey, LValue);
  end;
end;

// the items of the collection through the RTTI of its fields: FItems (and FLength) of TList<TPair<K, V>>,
// FItems of the open addressing of TDictionary<K, V> (an item is in use when the sign bit of its Hash is set).
// False when the fields have no RTTI (the unit specializing the collection has no MARS.FPC.RTTI.inc)
function EnumeratePairsByFields(const ACollection: TObject; const ADoSomething: TProc<TValue, TValue>): Boolean;
var
  LContext: TRttiContext;
  LType, LItemType, LPairType: TRttiType;
  LItemsField, LLengthField, LHashField, LPairField, LKeyField, LValueField: TRttiField;
  LItems, LItem, LPair, LKey, LValue: TValue;
  LIndex, LCount: Int64;
begin
  Result := False;
  LContext := TRttiContext.Create;
  LType := LContext.GetType(ACollection.ClassType);
  LItemsField := LType.GetField('FItems');
  if not Assigned(LItemsField) or not (LItemsField.FieldType is TRttiDynamicArrayType) then
    Exit;
  LItemType := TRttiDynamicArrayType(LItemsField.FieldType).ElementType;
  if not Assigned(LItemType) then
    Exit;
  LLengthField := LType.GetField('FLength');
  LHashField := nil;
  LPairField := nil;
  if Assigned(LLengthField) then // a list: its items are the pairs
    LPairType := LItemType
  else
  begin
    LHashField := LItemType.GetField('Hash');
    LPairField := LItemType.GetField('Pair');
    if not Assigned(LHashField) or not Assigned(LPairField) then
      Exit;
    LPairType := LPairField.FieldType;
  end;
  if not Assigned(LPairType) then
    Exit;
  LKeyField := LPairType.GetField('Key');
  LValueField := LPairType.GetField('Value');
  if not Assigned(LKeyField) or not Assigned(LValueField) then
    Exit;

  LItems := LItemsField.GetValue(ACollection);
  if Assigned(LLengthField) then
    LCount := LLengthField.GetValue(ACollection).AsOrdinal
  else
    LCount := LItems.GetArrayLength;
  for LIndex := 0 to LCount - 1 do
  begin
    LItem := LItems.GetArrayElement(LIndex);
    if Assigned(LPairField) then
    begin
      if LHashField.GetValue(LItem.GetReferenceToRawData).AsOrdinal and $80000000 = 0 then
        Continue;
      LPair := LPairField.GetValue(LItem.GetReferenceToRawData);
    end
    else
      LPair := LItem;
    LKey := LKeyField.GetValue(LPair.GetReferenceToRawData);
    LValue := LValueField.GetValue(LPair.GetReferenceToRawData);
    ADoSomething(LKey, LValue);
  end;
  Result := True;
end;

procedure EnumeratePairsOfString(const ACollection: TObject; const ADoSomething: TProc<TValue, TValue>);
const
  STRING_KEY = 'System.UnicodeString,';
var
  LName, LValueType: string;
  LIsList: Boolean;
begin
  if EnumeratePairsByFields(ACollection, ADoSomething) then
    Exit;

  LName := ACollection.ClassName;
  // TDictionary<System.UnicodeString,System.LongInt>, TList<Unit.TPair<System.UnicodeString,System.LongInt>>
  LIsList := LName.StartsWith('TList<');
  if (Pos(STRING_KEY, LName) = 0)
    or not (LIsList or LName.StartsWith('TDictionary<') or LName.StartsWith('TObjectDictionary<')) then
    raise ENotSupportedException.Create('Free Pascal: not a collection of pairs keyed by strings: ' + LName);
  LValueType := Copy(LName, Pos(STRING_KEY, LName) + Length(STRING_KEY)).TrimRight(['>']);
  if LName.StartsWith('TObjectDictionary<') then
    LValueType := 'System.TObject';

  if LValueType = 'System.UnicodeString' then
    if LIsList then EnumerateListOfPairOf<string>(ACollection, ADoSomething) else EnumerateDictionaryOf<string>(ACollection, ADoSomething)
  else if LValueType = 'System.LongInt' then
    if LIsList then EnumerateListOfPairOf<Integer>(ACollection, ADoSomething) else EnumerateDictionaryOf<Integer>(ACollection, ADoSomething)
  else if LValueType = 'System.Int64' then
    if LIsList then EnumerateListOfPairOf<Int64>(ACollection, ADoSomething) else EnumerateDictionaryOf<Int64>(ACollection, ADoSomething)
  else if LValueType = 'System.Double' then
    if LIsList then EnumerateListOfPairOf<Double>(ACollection, ADoSomething) else EnumerateDictionaryOf<Double>(ACollection, ADoSomething)
  else if LValueType = 'System.Boolean' then
    if LIsList then EnumerateListOfPairOf<Boolean>(ACollection, ADoSomething) else EnumerateDictionaryOf<Boolean>(ACollection, ADoSomething)
  else if (LValueType = 'System.TObject') or LIsList then
    // without the RTTI of the fields, the values of a list of pairs of another type are read as objects
    // (as the classes they usually are): a record there would be misread
    if LIsList then EnumerateListOfPairOf<TObject>(ACollection, ADoSomething) else EnumerateDictionaryOf<TObject>(ACollection, ADoSomething)
  else
    raise ENotSupportedException.Create('Free Pascal: the values of ' + LName + ' cannot be enumerated: '
      + '{$I MARS.FPC.RTTI.inc} after the uses clause of the unit that names this collection type');
end;
{$ENDIF}

function TValueAsVariant(const AValue: TValue): Variant;
begin
{$IFDEF FPC}
  case AValue.Kind of
    tkVariant: Result := AValue.AsVariant;
    tkBool: Result := AValue.AsBoolean;
    tkInteger, tkInt64, tkEnumeration: Result := AValue.AsInt64;
    tkQWord: Result := AValue.AsUInt64;
    tkFloat:
      if (AValue.TypeInfo = TypeInfo(TDateTime)) or (AValue.TypeInfo = TypeInfo(TDate)) or (AValue.TypeInfo = TypeInfo(TTime)) then
        Result := VarFromDateTime(AValue.AsExtended)
      else
        Result := AValue.AsExtended;
    tkUnknown: Result := Unassigned;
  else
    Result := AValue.AsString;
  end;
{$ELSE}
  Result := AValue.AsVariant;
{$ENDIF}
end;

function IsListOfPairOfStringAndT(const ATypeName: string): Boolean;
begin
  //AM TODO Improve this function. For example: check if it is a nested type...
  Result := ATypeName.StartsWith('TList<System.Generics.Collections.TPair<System.string,')
    {$IFDEF FPC}or (ATypeName.StartsWith('TList<') and ATypeName.Contains('.TPair<System.UnicodeString,')){$ENDIF};
end;

function IsDictionaryOfStringAndT(const ATypeName: string): Boolean;
begin
  //AM TODO Improve this function. For example: check if it is a nested type...
  Result := ATypeName.StartsWith('TDictionary<System.string,')
         or ATypeName.StartsWith('TObjectDictionary<System.string,')
         {$IFDEF FPC}or ATypeName.StartsWith('TDictionary<System.UnicodeString,')
         or ATypeName.StartsWith('TObjectDictionary<System.UnicodeString,'){$ENDIF};
end;

function IsObjectListOfT(const ATypeName: string): Boolean;
begin
  //AM TODO Improve this function. For example: check if it is a nested type...
  Result := ATypeName.StartsWith('TObjectList<', True); // FPC: TOBJECTLIST<...>
end;

function IsObjectListOfT(const AType: TRttiType): Boolean;
begin
  Result := IsObjectListOfT(AType.Name) or
    ((AType.IsInstance) and (IsObjectListOfT(AType.BaseType.Name)));
end;


function StringsToRecord(const AStrings: string; const ARecordType: TRttiType;
  const AOnGetFieldValue: TOnGetRecordFieldValueProc = nil): TValue;
var
  LSL: TStringList;
begin
  LSL := TStringList.Create;
  try
    LSL.Text := AStrings;
    Result := StringsToRecord(LSL, ARecordType, AOnGetFieldValue);
  finally
    LSL.Free;
  end;
end;


function StringsToRecord(const AStrings: TStrings; const ARecordType: TRttiType;
  const AOnGetFieldValue: TOnGetRecordFieldValueProc = nil): TValue;
var
  LField: TRttiField;
//  LValue: TValue;
  LRecordInstance: Pointer;
//  LFilterProc: TToRecordFilterProc;
  LAccept: Boolean;
  LJSONName: string;
  LAssignedValuesField: TRttiField;
  LAssignedValuesValue: TValue;
  LAssignedValues: TArray<string>;
  LValue: TValue;

//  function GetRecordFilterProc: TToRecordFilterProc;
//  var
//    LMethod: TRttiMethod;
//  begin
//    Result := nil;
//    // looking for TMyRecord.ToRecordFilter(const AField: TRttiField; const AObj: TJSONObject): Boolean;
//
//    LMethod := ARecordType.FindMethodFunc<TRttiField, TJSONObject, Boolean>('ToRecordFilter');
//    if Assigned(LMethod) then
//      Result :=
//        procedure (const AField: TRttiField; const ARecord: TValue; const AJSONObject: TJSONObject; var AAccept: Boolean)
//        begin
//          AAccept := LMethod.Invoke(ARecord, [AField, AJSONObject]).AsBoolean;
//        end;
//  end;

begin
  TValue.Make(nil, ARecordType.Handle, Result);
  LRecordInstance := Result.GetReferenceToRawData;

//  LFilterProc := AFilterProc;
//  if not Assigned(LFilterProc) then
//    LFilterProc := GetRecordFilterProc();

  LAssignedValuesField := ARecordType.GetField('_AssignedValues');
  if Assigned(LAssignedValuesField)
     and not LAssignedValuesField.FieldType.IsDynamicArrayOf<string>
  then
    LAssignedValuesField := nil;
  LAssignedValues := [];

  for LField in ARecordType.GetFields do
  begin
    LAccept := True;
//    if Assigned(LFilterProc) then
//      LFilterProc(LField, Result, Self, LAccept);

    if LAccept then
    begin
      LJSONName := LField.Name;
      LField.HasAttribute<JSONNameAttribute>(
        procedure (AAttr: JSONNameAttribute)
        begin
          LJSONName := AAttr.Name;
        end
      );
      if LJSONName <> '' then
      begin
        LValue := StringToTValue(AStrings.Values[LJSONName], LField.FieldType);
        if Assigned(AOnGetFieldValue) then
          AOnGetFieldValue(LJSONName, LField, LValue);
        LField.SetValue(LRecordInstance, LValue);
        LAssignedValues := LAssignedValues + [LField.Name];
      end;
    end;
  end;
  if Assigned(LAssignedValuesField) then
  begin
    // the type of the field: FPC specializes TArray<string> once per unit, From<> would not match
    TValue.Make(@LAssignedValues, LAssignedValuesField.FieldType.Handle, LAssignedValuesValue);
    LAssignedValuesField.SetValue(LRecordInstance, LAssignedValuesValue);
  end;
end;

function StringToTValue(const AString: string; const ADesiredType: TRttiType): TValue;
begin
  if ADesiredType.IsObjectOfType<TJSONValue> then
    Result := TJSONObject.ParseJSONValue(AString)
  else
  begin
    case ADesiredType.TypeKind of
      tkInt64: Result := StrToInt64Def(AString, 0);
{$IFDEF FPC}
      tkQWord: Result := TValue.From<UInt64>(StrToQWordDef(AString, 0)); // FPC: UInt64
{$ENDIF}
      tkInteger: Result := StrToIntDef(AString, 0);
      tkEnumeration{$IFDEF FPC}, tkBool{$ENDIF}: begin
        if SameText(ADesiredType.Name, 'Boolean') then
          Result := StrToBoolDef(AString, False);
      end;
      tkFloat: begin
        if IndexStr(ADesiredType.Name, ['TDate', 'TDateTime', 'TTime']) <> -1  then
        begin
          try
            Result := ISO8601ToDate(AString);
          except
            Result := StrToDateTime(AString)
          end;
        end
        else
        begin
          Result := StrToFloatDef(AString
            , StrToFloatDef(AString, 0.0, TFormatSettings.Invariant) // second chance
          );
        end;
      end;

      tkChar: begin
                if AString.IsEmpty then
                  Result := ''
                else
                  Result := TValue.From<Char>(AString.Chars[0]);
              end;
      else
        Result := AString;
    end;
  end;
end;

function StrictStringToTValue(const AString: string; const ADesiredType: TRttiType): TValue;

  procedure Invalid(const AExpected: string);
  begin
    raise EConvertError.CreateFmt('"%s" is not %s', [AString, AExpected]);
  end;

var
  LInteger: Integer;
  LInt64: Int64;
{$IFDEF FPC}
  LQWord: QWord;
{$ENDIF}
  LFloat: Double;
  LBoolean: Boolean;
  LDate: TDateTime;
  LDateOnly: TDate;
  LOrdinal: Integer;
begin
  // empty: the default of the type, as StringToTValue
  if AString = '' then
    Exit(StringToTValue(AString, ADesiredType));

  if ADesiredType.IsObjectOfType<TJSONValue> then
  begin
    Result := TJSONObject.ParseJSONValue(AString);
    if Result.AsObject = nil then
      Invalid('JSON');
    Exit;
  end;

  case ADesiredType.TypeKind of
    tkInteger:
      if TryStrToInt(AString, LInteger) then
        Result := TValue.FromOrdinal(ADesiredType.Handle, LInteger)
      else
        Invalid('an integer');
    tkInt64:
      if TryStrToInt64(AString, LInt64) then
        Result := LInt64
      else
        Invalid('an integer');
{$IFDEF FPC}
    tkQWord: // FPC: UInt64
      if TryStrToQWord(AString, LQWord) then
        Result := TValue.From<UInt64>(LQWord)
      else
        Invalid('an integer');
{$ENDIF}
    tkEnumeration{$IFDEF FPC}, tkBool{$ENDIF}:
      if SameText(ADesiredType.Name, 'Boolean') then
      begin
        if TryStrToBool(AString, LBoolean) then
          Result := LBoolean
        else
          Invalid('a Boolean');
      end
      else
      begin
        // the name of a value (case-insensitive), or its ordinal
        LOrdinal := GetEnumValue(ADesiredType.Handle, AString);
        if (LOrdinal < 0) and TryStrToInt(AString, LInteger)
          and (LInteger >= ADesiredType.AsOrdinal.MinValue) and (LInteger <= ADesiredType.AsOrdinal.MaxValue)
        then
          LOrdinal := LInteger;
        if LOrdinal < 0 then
          Invalid('one of the values of ' + ADesiredType.Name);
        Result := TValue.FromOrdinal(ADesiredType.Handle, LOrdinal);
      end;
    tkFloat:
      if ADesiredType.Handle = TypeInfo(TDate) then
      begin
        // "2026-10-19" as that day; a date and time (with its offset) as its local day
        if not TryISO8601ToDateOnly(AString, LDateOnly) then
        begin
          if not TryISO8601ToDate(AString, LDate, False) and not TryStrToDateTime(AString, LDate) then
            Invalid('a date');
          LDateOnly := DateOf(LDate);
        end;
        Result := TValue.From<TDate>(LDateOnly);
      end
      else if IndexStr(ADesiredType.Name, ['TDateTime', 'TTime']) <> -1 then
      begin
        if not TryISO8601ToDate(AString, LDate) and not TryStrToDateTime(AString, LDate) then
          Invalid('a date');
        if ADesiredType.Handle = TypeInfo(TTime) then
          Result := TValue.From<TTime>(LDate)
        else
          Result := TValue.From<TDateTime>(LDate);
      end
      else if TryStrToFloat(AString, LFloat, TFormatSettings.Invariant) or TryStrToFloat(AString, LFloat) then
        Result := LFloat
      else
        Invalid('a number');
  else
    Result := StringToTValue(AString, ADesiredType);
  end;
end;

procedure SetArrayLength(var AArray: TValue; const AArrayType: TRttiType; const ANewSize: PNativeInt);
begin
  if AArrayType is TRttiArrayType then
  begin
    raise Exception.Create('Not yet implemented: SetArrayLength TRttiArrayType');
    { TODO -oAndrea : probably not needed }
  end
  else if AArrayType is TRttiDynamicArrayType then
    DynArraySetLength(PPointer(AArray.GetReferenceToRawData)^, AArrayType.Handle, 1, ANewSize);
end;

function ReadFieldValue(AInstance: TValue; const AMemberName: string): TValue;
var
  LContext: TRttiContext;
  LType: TRttiType;
  LField: TRttiField;
begin
  Result := TValue.Empty;
  LType := LContext.GetType(AInstance.TypeInfo);
  if Assigned(LType) then
  begin
    LField := LType.GetField(AMemberName);
    if Assigned(LField) then
      Result := LField.GetValue(AInstance.GetReferenceToRawData);
  end;
end;

function ReadPropertyValue(AInstance: TObject; const APropertyName: string): TValue;
var
  LContext: TRttiContext;
  LType: TRttiType;
  LProperty: TRttiProperty;
begin
  Result := TValue.Empty;
  LType := LContext.GetType(AInstance.ClassType);
  if Assigned(LType) then
  begin
    LProperty := LType.GetProperty(APropertyName);
    if Assigned(LProperty) then
      Result := LProperty.GetValue(AInstance);
  end;
end;

function ReadPropertyValue(AInstance: TValue; const APropertyName: string; const APropertyOnly: Boolean): TValue;
var
  LContext: TRttiContext;
  LType: TRttiType;
  LGetter: TRttiMethod;
  LProperty: TRttiProperty;
  LPropertyName: string;
begin
  Result := TValue.Empty;
  LType := LContext.GetType(AInstance.TypeInfo);
  if Assigned(LType) then
  begin
    if APropertyOnly then
    begin
      LPropertyName := APropertyName;
      LProperty := LType.GetProperty(LPropertyName);
      Result := LProperty.GetValue(AInstance.GetReferenceToRawData);
    end
    else
    begin
      LPropertyName := 'Get' + APropertyName;
      LGetter := LType.GetMethod(LPropertyName);
      if Assigned(LGetter) then
        LGetter.Invoke(AInstance, []).TryAsType<TValue>(Result)
    end;

  end;
end;

function ExecuteMethod(const AInstance: TValue; AMethod: TRttiMethod;
  const AArguments: array of TValue; const ABeforeExecuteProc: TProc{ = nil};
  const AAfterExecuteProc: TProc<TValue>{ = nil}): Boolean;
var
  LResult: TValue;
begin
  if Assigned(ABeforeExecuteProc) then
    ABeforeExecuteProc();
  LResult := AMethod.Invoke(AInstance, AArguments);
  Result := True;
  if Assigned(AAfterExecuteProc) then
    AAfterExecuteProc(LResult);
end;

function ExecuteMethod(const AInstance: TValue; const AMethodName: string;
  const AArguments: array of TValue; const ABeforeExecuteProc: TProc{ = nil};
  const AAfterExecuteProc: TProc<TValue>{ = nil}): Boolean;
var
  LContext: TRttiContext;
  LType: TRttiType;
  LMethod: TRttiMethod;
begin
  Result := False;
  LType := LContext.GetType(AInstance.TypeInfo);
  if Assigned(LType) then
  begin
    LMethod := LType.GetMethod(AMethodName);
    if Assigned(LMethod) then
      Result := ExecuteMethod(AInstance, LMethod, AArguments, ABeforeExecuteProc, AAfterExecuteProc);
  end;
end;

{ TRttiObjectHelper }

function TRttiObjectHelper.ForEachAttribute<T>(
  const ADoSomething: TProc<T>; const AInherited: Boolean): Integer;
begin
  Result := TRttiHelper.ForEachAttribute<T>(GetAllAttributes(AInherited), ADoSomething);
end;

function TRttiObjectHelper.HasAttribute<T>(const AInherited: Boolean): Boolean;
begin
  Result := HasAttribute<T>(nil, AInherited);
end;

function TRttiObjectHelper.ForEachAttribute<T>(
  const ADoSomething: TFunc<T, Boolean>; const AInherited: Boolean): Integer;
begin
  Result := TRttiHelper.ForEachAttribute<T>(GetAllAttributes(AInherited), ADoSomething);
end;

function TRttiObjectHelper.GetAllAttributes(
  const AInherited: Boolean): TArray<TCustomAttribute>;
var
  LBaseType: TRttiType;
  LType: TRttiType;
begin
  Result := Self.GetAttributes;

  { TODO -oAndrea : Implement AInherited = True behavior when Self is a TRttiMethod instance }
  LType := Self.GetRttiType;
  if AInherited and Assigned(LType) then
  begin
    LBaseType := LType.BaseType;
    while Assigned(LBaseType) do
    begin
     Result := Result + LBaseType.GetAttributes;
     LBaseType := LBaseType.BaseType;
    end;
  end;
end;

{$IF not DEFINED(Delphi11Alexandria_UP) and not DEFINED(FPC)}
function TRttiObjectHelper.GetAttribute<T>: T;
var LAttribute: TCustomAttribute;
begin
  Result := nil;
  for LAttribute in GetAttributes do
  begin
    if LAttribute is T then
    begin
      Result := T(LAttribute);
      Break;
    end;
  end;
end;
{$ENDIF}

function TRttiObjectHelper.GetRttiType: TRttiType;
begin
  Result := nil;
  if Self is TRttiField then
    Result := TRttiField(Self).FieldType
  else if Self is TRttiProperty then
    Result := TRttiProperty(Self).PropertyType
  else if Self is TRttiParameter then
    Result := TRttiParameter(Self).ParamType
  else if Self is TRttiType then
    Result := TRttiType(Self);
end;

function TRttiObjectHelper.GetRttiTypeName: string;
var
  LType: TRttiType;
begin
  Result := '';
  LType := GetRttiType;
  if Assigned(LType) then
    Result := LType.Name;
end;

function TRttiObjectHelper.HasAttribute<T>(
  const ADoSomething: TProc<T>; const AInherited: Boolean): Boolean;
var
  LAttribute: TCustomAttribute;
begin
  // the first attribute of type T, if any (no closures in the generic methods: FPC cannot
  // specialize them in another unit)
  Result := False;
  for LAttribute in GetAllAttributes(AInherited) do
    if LAttribute.InheritsFrom(TClass(T)) then
    begin
      Result := True;
      if Assigned(ADoSomething) then
        ADoSomething(T(LAttribute));
      Break;
    end;
end;

procedure TRttiObjectHelper.SetValue(AInstance: Pointer; const AValue: TValue);
begin
  if Self is TRttiField then
    TRttiField(Self).SetValue(AInstance, AValue)
  else if Self is TRttiProperty then
    TRttiProperty(Self).SetValue(AInstance, AValue)
  else if Self is TRttiParameter then
    raise ENotSupportedException.Create('Setting value of TRttiParameter not supported');
end;

{ TRttiTypeHelper }

function TRttiTypeHelper.QualifiedNameOrName: string;
begin
  {$IFDEF FPC}
  Result := QualifiedName; // no IsPublicType in FPC, and its QualifiedName does not raise
  {$ELSE}
  if IsPublicType then
    Result := QualifiedName
  else
    Result := Name;
  {$ENDIF}
end;

function TRttiTypeHelper.FindMethodFunc<A1, A2, A3, A4, R>(const AName: string): TRttiMethod;
var
  LMethod: TRttiMethod;
begin
  LMethod := GetMethod(AName);
  if Assigned(LMethod) then
  begin
    if not (
      (LMethod.ReturnType.Handle = TypeInfo(R))
      and (TRttiHelper.MethodParametersMatch<A1,A2,A3,A4>(LMethod))
    ) then
      LMethod := nil;
  end;

  Result := LMethod;
end;

function TRttiTypeHelper.FindMethodFunc<A1, A2, A3, R>(const AName: string): TRttiMethod;
var
  LMethod: TRttiMethod;
begin
  LMethod := GetMethod(AName);
  if Assigned(LMethod) then
  begin
    if not (
      (LMethod.ReturnType.Handle = TypeInfo(R))
      and (TRttiHelper.MethodParametersMatch<A1,A2,A3>(LMethod))
    ) then
      LMethod := nil;
  end;

  Result := LMethod;
end;

function TRttiTypeHelper.FindMethodFunc<A1, A2, R>(const AName: string): TRttiMethod;
var
  LMethod: TRttiMethod;
begin
  LMethod := GetMethod(AName);
  if Assigned(LMethod) then
  begin
    if not (
      (LMethod.ReturnType.Handle = TypeInfo(R))
      and (TRttiHelper.MethodParametersMatch<A1,A2>(LMethod))
    ) then
      LMethod := nil;
  end;

  Result := LMethod;
end;

function TRttiTypeHelper.FindMethodFunc<A1, R>(const AName: string): TRttiMethod;
var
  LMethod: TRttiMethod;
begin
  LMethod := GetMethod(AName);
  if Assigned(LMethod) then
  begin
    if not (
      (LMethod.ReturnType.Handle = TypeInfo(R))
      and (TRttiHelper.MethodParametersMatch<A1>(LMethod))
    ) then
      LMethod := nil;
  end;

  Result := LMethod;
end;

function TRttiTypeHelper.FindMethodFunc<R>(const AName: string): TRttiMethod;
var
  LMethod: TRttiMethod;
begin
  LMethod := GetMethod(AName);
  if Assigned(LMethod) then
  begin
    if not (
      (LMethod.ReturnType.Handle = TypeInfo(R))
      and TRttiHelper.MethodParametersMatch(LMethod)
    ) then
      LMethod := nil;
  end;

  Result := LMethod;
end;

function TRttiTypeHelper.ForEachFieldWithAttribute<T>(
  const ADoSomething: TFunc<TRttiField, T, Boolean>): Integer;
var
  LField: TRttiField;
  LAttrib: T;
begin
  Result := 0;
  for LField in Self.GetFields do
  begin
    LAttrib := LField.GetAttribute<T>;
    if Assigned(LAttrib) then
    begin
      Inc(Result);
      if Assigned(ADoSomething) and not ADoSomething(LField, LAttrib) then
        Break;
    end;
  end;
end;

function TRttiTypeHelper.ForEachMethodWithAttribute<T>(
  const ADoSomething: TFunc<TRttiMethod, T, Boolean>): Integer;
begin
  Result := TRttiHelper.ForEachMethodWithAttribute<T>(Self.GetMethods, ADoSomething);
end;

function TRttiTypeHelper.ForEachPropertyWithAttribute<T>(
  const ADoSomething: TFunc<TRttiProperty, T, Boolean>): Integer;
var
  LProperty: TRttiProperty;
  LAttrib: T;
begin
  Result := 0;
  for LProperty in Self.GetProperties do
  begin
    LAttrib := LProperty.GetAttribute<T>;
    if Assigned(LAttrib) then
    begin
      Inc(Result);
      if Assigned(ADoSomething) and not ADoSomething(LProperty, LAttrib) then
        Break;
    end;
  end;
end;

function TRttiTypeHelper.GetArrayElementType: TRttiType;
begin
  Result := nil;
  if Self is TRttiDynamicArrayType then
    Result := TRttiDynamicArrayType(Self).ElementType;
end;

function TRttiTypeHelper.GetPropertiesAndFields: TArray<TRttiMember>;
begin
  Result := TArray<TRttiMember>(GetProperties) + TArray<TRttiMember>(GetFields);
end;

function TRttiTypeHelper.IsArray: Boolean;
begin
  Result := (Self is TRttiArrayType) or (Self is TRttiDynamicArrayType);
end;

function TRttiTypeHelper.IsArray(out AElementType: TRttiType): Boolean;
begin
  Result := False;
  if (Self is TRttiDynamicArrayType) then
  begin
    AElementType := TRttiDynamicArrayType(Self).ElementType;
    Result := True;
  end
  else if (Self is TRttiArrayType) then
  begin
    AElementType := TRttiArrayType(Self).ElementType;
    Result := True;
  end;
end;

function TRttiTypeHelper.IsDictionaryOfStringAndT: Boolean;
begin
  Result := MARS.Rtti.Utils.IsDictionaryOfStringAndT(Name);
end;

function TRttiTypeHelper.IsDictionaryOfStringAndT(
  out AElementType: TRttiType): Boolean;
var
  LDictionaryType, LEnumeratorType, LPairType: TRttiType;
  LGetEnumeratorMethod: TRttiMethod;
  LEnumeratorCurrentProperty: TRttiProperty;
//  LKeyField: TRttiField;
  LValueField: TRttiField;
begin
  Result := IsDictionaryOfStringAndT;

  if Result then
  begin
    LDictionaryType := Self;
    LGetEnumeratorMethod := LDictionaryType.GetMethod('GetEnumerator');
    LEnumeratorType := LGetEnumeratorMethod.ReturnType;
    LEnumeratorCurrentProperty := LEnumeratorType.GetProperty('Current');
    LPairType := LEnumeratorCurrentProperty.PropertyType;
//    LKeyField := LPairType.GetField('Key');
    LValueField := LPairType.GetField('Value');

    AElementType := LValueField.FieldType;
  end;
end;

function TRttiTypeHelper.IsDynamicArrayOf<T>(
  const AAllowInheritance: Boolean): Boolean;
var
  LElementType: TRttiType;
  LType: TRttiType;
begin
  Result := False;
  if Self is TRttiDynamicArrayType then
  begin
    LType := TRttiContext.Create.GetType(TypeInfo(T));
    LElementType := TRttiDynamicArrayType(Self).ElementType;

    Result := (LElementType = LType) // exact match
      or ( // classes with inheritance check (wrt AAllowInheritance argument)
        (LElementType.IsInstance and LType.IsInstance)
        and LElementType.IsObjectOfType(TRttiInstanceType(LType).MetaclassType, AAllowInheritance)
      );
  end;
end;

function TRttiTypeHelper.IsDynamicArrayOfRecord: Boolean;
var
  LElementType: TRttiType;
begin
  Result := False;
  if Self is TRttiDynamicArrayType then
  begin
    LElementType := TRttiDynamicArrayType(Self).ElementType;
    Result := LElementType.IsRecord;
  end;
end;

function TRttiTypeHelper.IsObjectListOfT: Boolean;
begin
  Result := MARS.Rtti.Utils.IsObjectListOfT(Name);
end;

function TRttiTypeHelper.IsObjectListOfT(out AElementType: TRttiType): Boolean;
var
  LObjectListType, LEnumeratorType: TRttiType;
  LGetEnumeratorMethod: TRttiMethod;
  LEnumeratorCurrentProperty: TRttiProperty;
begin
  Result := IsObjectListOfT;

  if Result then
  begin
    LObjectListType := Self;
    LGetEnumeratorMethod := LObjectListType.GetMethod('GetEnumerator');
    LEnumeratorType := LGetEnumeratorMethod.ReturnType;
    LEnumeratorCurrentProperty := LEnumeratorType.GetProperty('Current');
    AElementType := LEnumeratorCurrentProperty.PropertyType;
  end;
end;

function TRttiTypeHelper.IsObjectOfType(const AClass: TClass;
  const AAllowInheritance: Boolean): Boolean;
begin
  Result := False;
  if IsInstance then
  begin
    if AAllowInheritance then
      Result := TRttiInstanceType(Self).MetaclassType.InheritsFrom(AClass)
    else
      Result := TRttiInstanceType(Self).MetaclassType = AClass;
  end;
end;

function TRttiTypeHelper.IsObjectOfType<T>(
  const AAllowInheritance: Boolean): Boolean;
var
  LType: TRttiType;
begin
  Result := False;
  LType := TRttiContext.Create.GetType(TypeInfo(T));
  if LType.IsInstance then
    Result := IsObjectOfType((LType as TRttiInstanceType).MetaclassType, AAllowInheritance);
end;

{ TRttiHelper }

class function TRttiHelper.MethodParametersMatch(
  const AMethod: TRttiMethod): Boolean;
begin
  Result := Length(AMethod.GetParameters) = 0;
end;

class function TRttiHelper.MethodParametersMatch<A1, A2, A3, A4>(
  const AMethod: TRttiMethod): Boolean;
var
  LParameters: TArray<TRttiParameter>;
begin
  LParameters := AMethod.GetParameters;
  Result := (Length(LParameters) = 4)
    and (LParameters[0].ParamType.Handle = TypeInfo(A1))
    and (LParameters[1].ParamType.Handle = TypeInfo(A2))
    and (LParameters[2].ParamType.Handle = TypeInfo(A3))
    and (LParameters[3].ParamType.Handle = TypeInfo(A4));
end;

class function TRttiHelper.MethodParametersMatch<A1, A2, A3>(
  const AMethod: TRttiMethod): Boolean;
var
  LParameters: TArray<TRttiParameter>;
begin
  LParameters := AMethod.GetParameters;
  Result := (Length(LParameters) = 3)
    and (LParameters[0].ParamType.Handle = TypeInfo(A1))
    and (LParameters[1].ParamType.Handle = TypeInfo(A2))
    and (LParameters[2].ParamType.Handle = TypeInfo(A3));
end;

class function TRttiHelper.MethodParametersMatch<A1, A2>(
  const AMethod: TRttiMethod): Boolean;
var
  LParameters: TArray<TRttiParameter>;
begin
  LParameters := AMethod.GetParameters;
  Result := (Length(LParameters) = 2)
    and (LParameters[0].ParamType.Handle = TypeInfo(A1))
    and (LParameters[1].ParamType.Handle = TypeInfo(A2));
end;

class function TRttiHelper.MethodParametersMatch<A1>(
  const AMethod: TRttiMethod): Boolean;
var
  LParameters: TArray<TRttiParameter>;
begin
  LParameters := AMethod.GetParameters;
  Result := (Length(LParameters) = 1)
    and (LParameters[0].ParamType.Handle = TypeInfo(A1));
end;

class function TRttiHelper.FindParameterLessConstructor(
  const AClass: TClass): TRttiMethod;
begin
  Result := FindParameterLessConstructor(TRttiContext.Create.GetType(AClass));
end;

class function TRttiHelper.ForEachAttribute<T>(const AInstance: TObject;
  const ADoSomething: TProc<T>): Integer;
var
  LContext: TRttiContext;
  LType: TRttiType;
begin
  Result := 0;
  LType := LContext.GetType(AInstance.ClassType);
  if Assigned(LType) then
    Result := LType.ForEachAttribute<T>(ADoSomething);
end;

class procedure TRttiHelper.EnumerateDictionary(const ADictionary: TObject;
  const ADoSomething: TProc<TValue, TValue>);
var
  LDictionaryType, LEnumeratorType, LPairType: TRttiType;
  LGetEnumeratorMethod, LEnumeratorMoveNextMethod: TRttiMethod;
  LEnumeratorCurrentProperty: TRttiProperty;
  LKeyField, LValueField: TRttiField;
  LEnumeratorValue, LEnumeratorCurrentValue, LCurrentValue, LKeyValue, LValueValue: TValue;
  LEnumeratorObj: TObject;
  LPair: Pointer;
begin
  {$IFDEF FPC}
  if Assigned(ADictionary) and Assigned(ADoSomething) then
    EnumeratePairsOfString(ADictionary, ADoSomething);
  Exit;
  {$ENDIF}
  // highly inspired by https://en.delphipraxis.net/topic/2546-how-to-iterate-a-tdictionary-using-rtti-and-tvalue/
  // Thanks to Remy Lebeau
  if not Assigned(ADictionary) then
    Exit;
  if not Assigned(ADoSomething) then
    Exit;

  LDictionaryType := TRttiContext.Create.GetType(ADictionary.ClassType);
  LGetEnumeratorMethod := LDictionaryType.GetMethod('GetEnumerator');
  LEnumeratorValue := LGetEnumeratorMethod.Invoke(ADictionary, []);
  LEnumeratorObj := LEnumeratorValue.AsObject;
  try
    LEnumeratorType := LGetEnumeratorMethod.ReturnType;
    LEnumeratorMoveNextMethod := LEnumeratorType.GetMethod('MoveNext');
    LEnumeratorCurrentProperty := LEnumeratorType.GetProperty('Current');

    LPairType := LEnumeratorCurrentProperty.PropertyType;
    LKeyField := LPairType.GetField('Key');
    LValueField := LPairType.GetField('Value');

    LEnumeratorCurrentValue := LEnumeratorMoveNextMethod.Invoke(LEnumeratorObj, []);
    while LEnumeratorCurrentValue.AsBoolean do
    try
      LCurrentValue := LEnumeratorCurrentProperty.GetValue(LEnumeratorObj);
      LPair := LCurrentValue.GetReferenceToRawData;
      LKeyValue := LKeyField.GetValue(LPair);
      LValueValue := LValueField.GetValue(LPair);

      ADoSomething(LKeyValue, LValueValue);
    finally
      LEnumeratorCurrentValue := LEnumeratorMoveNextMethod.Invoke(LEnumeratorObj, []);
    end;
  finally
    LEnumeratorObj.Free;
  end;
end;

class procedure TRttiHelper.EnumerateListOfPairOf(const AList: TObject;
  const ADoSomething: TProc<TValue>);
var
  LObjectListType, LEnumeratorType{, LElementType}: TRttiType;
  LGetEnumeratorMethod, LEnumeratorMoveNextMethod: TRttiMethod;
  LEnumeratorCurrentProperty: TRttiProperty;
  LEnumeratorValue, LEnumeratorCurrentValue, LCurrentValue: TValue;
  LEnumeratorObj: TObject;
begin
  if not Assigned(AList) then
    Exit;
  if not Assigned(ADoSomething) then
    Exit;

  LObjectListType := TRttiContext.Create.GetType(AList.ClassType);
  LGetEnumeratorMethod := LObjectListType.GetMethod('GetEnumerator');
  LEnumeratorValue := LGetEnumeratorMethod.Invoke(AList, []);
  LEnumeratorObj := LEnumeratorValue.AsObject;
  try
    LEnumeratorType := LGetEnumeratorMethod.ReturnType;
    LEnumeratorMoveNextMethod := LEnumeratorType.GetMethod('MoveNext');
    LEnumeratorCurrentProperty := LEnumeratorType.GetProperty('Current');

//    LElementType := LEnumeratorCurrentProperty.PropertyType;

    LEnumeratorCurrentValue := LEnumeratorMoveNextMethod.Invoke(LEnumeratorObj, []);
    while LEnumeratorCurrentValue.AsBoolean do
    try
      LCurrentValue := LEnumeratorCurrentProperty.GetValue(LEnumeratorObj);
      ADoSomething(LCurrentValue);
    finally
      LEnumeratorCurrentValue := LEnumeratorMoveNextMethod.Invoke(LEnumeratorObj, []);
    end;
  finally
    LEnumeratorObj.Free;
  end;
end;


class procedure TRttiHelper.EnumerateObjectList(const AObjectList: TObject;
  const ADoSomething: TProc<TValue>);
var
  LObjectListType, LEnumeratorType{, LElementType}: TRttiType;
  LGetEnumeratorMethod, LEnumeratorMoveNextMethod: TRttiMethod;
  LEnumeratorCurrentProperty: TRttiProperty;
  LEnumeratorValue, LEnumeratorCurrentValue, LCurrentValue: TValue;
  LEnumeratorObj: TObject;
  {$IFDEF FPC}
  LItem: TObject;
  {$ENDIF}
begin
  if not Assigned(AObjectList) then
    Exit;
  if not Assigned(ADoSomething) then
    Exit;

  {$IFDEF FPC}
  // the FPC collections have no RTTI for their methods: any TObjectList<T> is a TList<TObject> in memory
  for LItem in TList<TObject>(AObjectList) do
    ADoSomething(LItem);
  Exit;
  {$ENDIF}
  LObjectListType := TRttiContext.Create.GetType(AObjectList.ClassType);
  LGetEnumeratorMethod := LObjectListType.GetMethod('GetEnumerator');
  LEnumeratorValue := LGetEnumeratorMethod.Invoke(AObjectList, []);
  LEnumeratorObj := LEnumeratorValue.AsObject;
  try
    LEnumeratorType := LGetEnumeratorMethod.ReturnType;
    LEnumeratorMoveNextMethod := LEnumeratorType.GetMethod('MoveNext');
    LEnumeratorCurrentProperty := LEnumeratorType.GetProperty('Current');

//    LElementType := LEnumeratorCurrentProperty.PropertyType;

    LEnumeratorCurrentValue := LEnumeratorMoveNextMethod.Invoke(LEnumeratorObj, []);
    while LEnumeratorCurrentValue.AsBoolean do
    try
      LCurrentValue := LEnumeratorCurrentProperty.GetValue(LEnumeratorObj);
      ADoSomething(LCurrentValue);
    finally
      LEnumeratorCurrentValue := LEnumeratorMoveNextMethod.Invoke(LEnumeratorObj, []);
    end;
  finally
    LEnumeratorObj.Free;
  end;
end;

class function TRttiHelper.FindParameterLessConstructor(
  const AType: TRttiType): TRttiMethod;
var
  LMethod: TRttiMethod;
begin
  Result := nil;

  for LMethod in AType.GetMethods do
  begin
    if LMethod.IsConstructor and (Length(LMethod.GetParameters) = 0) then
    begin
      Result := LMethod;
      Break;
    end;
  end;
end;

class function TRttiHelper.ForEachAttribute<T>(const AAttributes: TArray<TCustomAttribute>;
  const ADoSomething: TFunc<T, Boolean>): Integer;
var
  LAttribute: TCustomAttribute;
  LContinue: Boolean;
begin
  Result := 0;
  if not Assigned(ADoSomething) then
    Exit;

  for LAttribute in AAttributes do
  begin
    if LAttribute.InheritsFrom(TClass(T)) then
    begin
      LContinue := ADoSomething(T(LAttribute));
      Inc(Result);

      if not LContinue then
        Break;
    end;
  end;
end;

class function TRttiHelper.ForEachAttribute<T>(const AAttributes: TArray<TCustomAttribute>;
  const ADoSomething: TProc<T>): Integer;
var
  LAttribute: TCustomAttribute;
begin
  Result := 0;
  if Assigned(ADoSomething) then
    for LAttribute in AAttributes do
    begin
      if LAttribute.InheritsFrom(TClass(T)) then
      begin
        ADoSomething(T(LAttribute));
        Inc(Result);
      end;
    end;
end;

class function TRttiHelper.ForEachField(AInstance: TObject;
  const ADoSomething: TFunc<TRttiField, Boolean>): Integer;
var
  LContext: TRttiContext;
  LField: TRttiField;
  LType: TRttiType;
  LBreak: Boolean;
begin
  Result := 0;
  LType := LContext.GetType(AInstance.ClassType);
  for LField in LType.GetFields do
  begin
    LBreak := False;

    if Assigned(ADoSomething) then
    begin
      if not ADoSomething(LField) then
        LBreak := True
      else
        Inc(Result);
    end;

    if LBreak then
      Break;
  end;
end;

class function TRttiHelper.ForEachFieldWithAttribute<T>(AInstance: TObject;
  const ADoSomething: TFunc<TRttiField, T, Boolean>): Integer;
var
  LContext: TRttiContext;
  LType: TRttiType;
begin
  Result := 0;
  LType := LContext.GetType(AInstance.ClassType);
  if Assigned(LType) then
    Result := LType.ForEachFieldWithAttribute<T>(ADoSomething);
end;

class function TRttiHelper.ForEachMethodWithAttribute<T>(
  const AMethods: TArray<TRttiMethod>;
  const ADoSomething: TFunc<TRttiMethod, T, Boolean>): Integer;
var
  LMethod: TRttiMethod;
  LAttrib: T;
begin
  Result := 0;
  if not Assigned(ADoSomething) then
    Exit;

  for LMethod in AMethods do
  begin
    LAttrib := LMethod.GetAttribute<T>;
    if Assigned(LAttrib) then
    begin
      Inc(Result);
      if not ADoSomething(LMethod, LAttrib) then
        Break;
    end;
  end;
end;

class function TRttiHelper.IfHasAttribute<T>(AInstance: TObject): Boolean;
begin
  Result := IfHasAttribute<T>(AInstance, nil);
end;

class function TRttiHelper.IfHasAttribute<T>(AInstance: TObject;
  const ADoSomething: TProc<T>): Boolean;
var
  LContext: TRttiContext;
  LType: TRttiType;
begin
  Result := False;
  LType := LContext.GetType(AInstance.ClassType);
  if Assigned(LType) then
    Result := LType.HasAttribute<T>(ADoSomething);
end;


{ TRecord }

class procedure TRecord<R>.Clear(var ARecord: R);
var
  LRecordType: TRttiType;
  LField: TRttiField;
begin
  LRecordType := TRttiContext.Create.GetType(TypeInfo(R));

  for LField in LRecordType.GetFields do
    LField.SetValue(@ARecord, TValue.Empty);
end;

class function TRecord<R>.DataSetToArray(const ADataSet: TDataSet): TArray<R>;
var
  LItem: R;
begin
  if not ADataSet.Active then
    ADataSet.Active := True
  else
    ADataSet.First;

  Result := [];

  while not ADataSet.Eof do
  begin
    TRecord<R>.FromDataSet(LItem, ADataSet);

    Result := Result + [LItem];

    ADataSet.Next;
  end;
end;

class procedure TRecord<R>.FromDataSet(var ARecord: R;
  const ADataSet: TDataSet);
var
  LRecordType: TRttiType;
  LRecordField: TRttiField;
  LDataSetField: TField;
begin
  if not ADataSet.Active then
    ADataSet.Active := True;

  LRecordType := TRttiContext.Create.GetType(TypeInfo(R));
  for LRecordField in LRecordType.GetFields do
  begin
    LDataSetField := ADataSet.FindField(LRecordField.Name);
    if Assigned(LDataSetField) then
    begin
      if LDataSetField.IsNull then
        LRecordField.SetValue(@ARecord, TValue.Empty)

      else if (LDataSetField.DataType = ftBCD) then // MF 20170726
        LRecordField.SetValue(@ARecord, LDataSetField.AsFloat)
      else if (LDataSetField.DataType = ftFMTBcd) then // MF 20170726
        LRecordField.SetValue(@ARecord, LDataSetField.AsFloat)
        
      else if LRecordField.FieldType.Handle = TypeInfo(Boolean) then
      begin
        if LDataSetField.DataType = ftBoolean then
          LRecordField.SetValue(@ARecord, LDataSetField.AsBoolean)
        else
          LRecordField.SetValue(@ARecord, LDataSetField.AsInteger <> 0);
      end
      else if (LRecordField.FieldType.Handle = TypeInfo(TDateTime))
           or (LRecordField.FieldType.Handle = TypeInfo(TDate))
           or (LRecordField.FieldType.Handle = TypeInfo(TTime))
      then
      begin
        if (LDataSetField.DataType in [ftDate, ftDateTime, ftTime, ftTimeStamp]) then
          LRecordField.SetValue(@ARecord, LDataSetField.AsDateTime)
        else
          LRecordField.SetValue(@ARecord, StrToDateTimeDef(LDataSetField.AsString, 0));
      end
      else if LRecordField.FieldType is TRttiEnumerationType then
      begin
        if LDataSetField is TNumericField then
          LRecordField.SetValue(@ARecord, TValue.FromOrdinal(LRecordField.FieldType.Handle, LDataSetField.AsInteger))
        else if LDataSetField is TStringField then
          LRecordField.SetValue(@ARecord
            , TValue.FromOrdinal(
                LRecordField.FieldType.Handle
              , GetEnumValue(LRecordField.FieldType.Handle, LDataSetField.AsString)
            )
          );
      end
      else
        LRecordField.SetValue(@ARecord, TValue.FromVariant(LDataSetField.Value));
    end;
  end;
end;

class function TRecord<R>.FromStrings(const AStrings: TStrings): R;
var
  LRecordType: TRttiType;
begin
  LRecordType := TRttiContext.Create.GetType(TypeInfo(R));
  Result := StringsToRecord(AStrings, LRecordType).AsType<R>;
end;

class function TRecord<R>.GetFieldByName(var ARecord: R;
  const AFieldName: string): TValue;
begin
  Result := GetFieldByName(ARecord, AFieldName, TValue.Empty);
end;

class function TRecord<R>.GetFieldByName(var ARecord: R;
  const AFieldName: string; const ADefault: TValue): TValue;
var
  LRecordType: TRttiType;
  LField: TRttiField;
begin
  Result := ADefault;
  LRecordType := TRttiContext.Create.GetType(TypeInfo(R));
  LField := LRecordType.GetField(AFieldName);
  if Assigned(LField) then
    Result := LField.GetValue(@ARecord); // ARecord.GetReferenceToRawData?
end;

class procedure TRecord<R>.SetFieldByName(var ARecord: R;
  const AFieldName: string; const AValue: TValue);
var
  LRecordType: TRttiType;
  LField: TRttiField;
begin
  LRecordType := TRttiContext.Create.GetType(TypeInfo(R));

  LField := LRecordType.GetField(AFieldName);
  LField.SetValue(@ARecord, AValue);
end;


class function TRecord<R>.ToArrayOfString(const ARecord: R): TArray<string>;
var
  LDummy: TStrings;
begin
  LDummy := TStringList.Create;
  try
    ToStrings(ARecord, LDummy);
    Result := LDummy.ToStringArray;
  finally
    LDummy.Free;
  end;
end;

class procedure TRecord<R>.ToDataSet(const ARecord: R; const ADataSet: TDataSet;
  const AAppend: Boolean; const ABeforePost: TProc);
var
  LRecordType: TRttiType;
  LRecordField: TRttiField;
  LDataSetField: TField;
  LValue: TValue;
begin
  LRecordType := TRttiContext.Create.GetType(TypeInfo(R));

  if AAppend then
    ADataSet.Append
  else
    ADataSet.Edit;
  try
    for LRecordField in LRecordType.GetFields do
    begin
      LDataSetField := ADataSet.FindField(LRecordField.Name);
      if Assigned(LDataSetField) and not (AAppend and (LDataSetField.DataType = ftAutoInc)) then
      begin
        LValue := LRecordField.GetValue(@ARecord); // ARecord.GetReferenceToRawData?
        if LValue.IsEmpty then
          LDataSetField.Clear
        else
          LDataSetField.Value := LValue.AsVariant;

        // set NULL for 0.0 DateTime values
        if (LDataSetField.DataType in [ftDate, ftDateTime, ftTime, ftTimeStamp]) and (LDataSetField.Value = 0.0) then
          LDataSetField.Clear;
      end;
    end;

    if Assigned(ABeforePost) then
      ABeforePost();

    ADataSet.Post;
  except
    ADataSet.Cancel;
    raise;
  end;
end;

class procedure TRecord<R>.ToStrings(const ARecord: R; var AStrings: TStrings;
  const AClear: Boolean);
var
  LRecordType: TRttiType;
  LField: TRttiField;
  LFieldType: TRttiType;
  LFieldValue: TValue;
  LToStringMethod: TRttiMethod;
begin
  Assert(Assigned(AStrings));

  if AClear then
    AStrings.Clear;

  LRecordType := TRttiContext.Create.GetType(TypeInfo(R));

  for LField in LRecordType.GetFields do
  begin
    LFieldType := LField.FieldType;
    LFieldValue := LField.GetValue(@ARecord); // ARecord.GetReferenceToRawData?

    if LFieldType.IsRecord then
    begin
      LToStringMethod := LFieldType.GetMethod('ToString');
      if Assigned(LToStringMethod) then
        AStrings.Values[LField.Name] := LToStringMethod.Invoke(LFieldValue, []).ToString
      else
      begin
        //AM TODO recursion using ToStrings here
        AStrings.Values[LField.Name] := LField.GetValue(@ARecord).ToString;   // ARecord.GetReferenceToRawData?
      end;
    end
    else
      AStrings.Values[LField.Name] := LField.GetValue(@ARecord).ToString; // ARecord.GetReferenceToRawData?
  end;
end;


function TRttiObjectHelper.AsField: TRttiField;
begin
  Result := Self as TRttiField;
end;

function TRttiObjectHelper.AsProperty: TRttiProperty;
begin
  Result := Self as TRttiProperty;
end;

function TRttiObjectHelper.GetValue(AInstance: Pointer): TValue;
begin
  if IsProperty then
    Result := AsProperty.GetValue(AInstance)
  else if IsField then
    Result := AsField.GetValue(AInstance)
  else
    raise Exception.Create('Neither a Field or a Property: ' + Self.ClassName);
end;

function TRttiObjectHelper.IsField: Boolean;
begin
  Result := Self is TRttiField;
end;


function TRttiObjectHelper.IsProperty: Boolean;
begin
  Result := Self is TRttiProperty;
end;

function TRttiObjectHelper.IsReadable: Boolean;
begin
  Result := IsField or (IsProperty and AsProperty.IsReadable);
end;

function TRttiObjectHelper.IsWritable: Boolean;
begin
  Result := IsField or (IsProperty and AsProperty.IsWritable);
end;

class function TRttiHelper.IfHasAttribute<T>(const AAttributes: TArray<TCustomAttribute>;
  const ADoSomething: TProc<T>; const ACheckAllOccurrences: Boolean): Boolean;
var
  LAttribute: TCustomAttribute;
begin
  Result := False;
  for LAttribute in AAttributes do
  begin
    if LAttribute is T then
    begin
      Result := True;

      if Assigned(ADoSomething) then
        ADoSomething(LAttribute as T);

      if not ACheckAllOccurrences then
        Break;

    end;
  end;
end;

{$IFDEF FPC}
initialization
  ResolvedLock := TCriticalSection.Create;
  ResolvedTypes := TDictionary<PTypeInfo, Boolean>.Create;

finalization
  FreeAndNil(ResolvedTypes);
  FreeAndNil(ResolvedLock);
{$ENDIF}

end.
