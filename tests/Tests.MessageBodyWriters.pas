unit Tests.MessageBodyWriters;

interface

uses
  System.Classes, System.SysUtils
, DUnitX.TestFramework
, MARS.Core.MediaType
, MARS.Core.MessageBodyWriter
, MARS.Core.MessageBodyWriters
;

{$I MARS.FPC.RTTI.inc}

type
  [TestFixture('MBW_Records')]
  TMARSRecordWriterTest = class(TObject)
  private
    FMBW: IMessageBodyWriter;
    FJSONMediaType: TMediaType;
    FOutputStream: TStringStream;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure Simple;

    [Test]
    procedure PrimitiveTypes;

    [Test]
    procedure Nested;
  end;

  [TestFixture('MBW_Records')]
  TMARSArrayOfRecordWriterTest = class(TObject)
  private
    FMBW: IMessageBodyWriter;
    FJSONMediaType: TMediaType;
    FOutputStream: TStringStream;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure Empty;

    [Test]
    procedure SingleItem;

    [Test]
    procedure Items;

    [Test]
    procedure NestedRecords;

    [Test]
    procedure NestedArrays;
  end;

  // TJSONValueWriter output options (issue #208: JSON.EscapeNonASCII)
  [TestFixture('MBW_JSONValue')]
  TMARSJSONValueWriterTest = class(TObject)
  private
    FSavedDefault: Boolean;
    function WriteJSON(const AText: string): string;
    function Params(const AEscapeNonASCII: Boolean): TObject;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test] procedure EscapesByDefault;
    [Test] procedure ParameterFalseWithUnicodeEncodings;
    [Test] procedure NonUnicodeEncodingKeepsEscapes;
    [Test] procedure ParameterOverridesDefault;
    [Test] procedure WritesRawUTF8WhenNotEscaping;
    [Test] procedure ControlCharactersAlwaysEscaped;
  end;

  // JSON serialization options from the application parameters (JSON.*)
  [TestFixture('JSONSerializationOptions')]
  TMARSJSONSerializationOptionsTest = class(TObject)
  public
    [Test] procedure NoParametersKeepTheOptions;
    [Test] procedure SkipEmptyValuesShortcut;
    [Test] procedure SpecificParameterWinsOverShortcut;
    [Test] procedure DateIsUTCAndDisplayFormat;
    [Test] procedure BooleansGivenAsStrings;
    [Test] procedure InvalidValueRaises;
  end;

  function GetRecordMBW: IMessageBodyWriter;
  function GetArrayOfRecordMBW: IMessageBodyWriter;

implementation

uses
  System.DateUtils, System.Rtti, System.Generics.Collections
, System.JSON, MARS.Core.JSON, MARS.Utils.Parameters
, Tests.Records.Types
;

const
  // "Gardero", Cyrillic (U+0413 U+0430 U+0440 U+0434 U+0435 U+0440 U+043E)
  CYRILLIC_TEXT = #$0413#$0430#$0440#$0434#$0435#$0440#$043E;

function GetRecordMBW: IMessageBodyWriter;
begin
  Result := TRecordWriter.Create as IMessageBodyWriter;
end;

function GetArrayOfRecordMBW: IMessageBodyWriter;
begin
  Result := TArrayOfRecordWriter.Create as IMessageBodyWriter;
end;


{ TMARSRecordWriterTest }

procedure TMARSRecordWriterTest.Setup;
begin
  FMBW := GetRecordMBW;
  Assert.IsNotNull(FMBW);

  FJSONMediaType := TMediaType.Create(TMediaType.APPLICATION_JSON);
  Assert.IsNotNull(FJSONMediaType);

  FOutputStream := TStringStream.Create;
end;

procedure TMARSRecordWriterTest.TearDown;
begin
  FMBW := nil;
  FJSONMediaType.Free;
  FOutputStream.Free;
end;

procedure TMARSRecordWriterTest.Nested;
var
  LRecordValue: TValue;
  LOuterObj: TJSONObject;
  LInnerObj: TJSONObject;
begin
  LRecordValue := TValue.From<TOuterRecord>(TOuterRecord.Create('Outer', 'Inner', 123));

  FMBW.WriteTo(LRecordValue, FJSONMediaType, FOutputStream, nil);

  LOuterObj := TJSONObject.ParseJSONValue(FOutputStream.DataString) as TJSONObject;
  try
    Assert.IsNotNull(LOuterObj);

    Assert.AreEqual('Outer', LOuterObj.ReadStringValue('Name'));

    LInnerObj := LOuterObj.Get('Inner').JsonValue as TJSONObject;
    Assert.IsNotNull(LInnerObj);

    Assert.AreEqual('Inner', LInnerObj.ReadStringValue('Name'));
    Assert.AreEqual(123, LInnerObj.ReadIntegerValue('Value'));
  finally
    LOuterObj.Free;
  end;
end;

procedure TMARSRecordWriterTest.PrimitiveTypes;
var
  LRecord: TPrimitiveTypesRecord;
  LRecordValue: TValue;
  LJSONObj: TJSONObject;
begin
  LRecord.AString := 'Andrea';
  LRecord.ABoolean := True;
  LRecord.AInteger := 123;
  LRecord.AFloat := 1234.56789;
  LRecord.ACurrency := 7.75;
  LRecord.ADate := EncodeDate(1982, 5, 24);
  LRecord.AChar := 'C';

  LRecordValue := TValue.From<TPrimitiveTypesRecord>(LRecord);

  FMBW.WriteTo(LRecordValue, FJSONMediaType, FOutputStream, nil);

  LJSONObj := TJSONObject.ParseJSONValue(FOutputStream.DataString) as TJSONObject;
  try
    Assert.IsNotNull(LJSONObj);

    Assert.AreEqual('Andrea', LJSONObj.ReadStringValue('AString'));
    Assert.AreEqual(True, LJSONObj.ReadBoolValue('ABoolean'));
    Assert.AreEqual(123, LJSONObj.ReadIntegerValue('AInteger'));
    Assert.AreEqual(Double(1234.56789), LJSONObj.ReadDoubleValue('AFloat'));
    Assert.AreEqual<Currency>(Currency(7.75), Currency(LJSONObj.ReadDoubleValue('ACurrency')));
    Assert.AreEqual(EncodeDate(1982, 5, 24), LJSONObj.ReadDateTimeValue('ADate'));
    Assert.AreEqual('C', LJSONObj.ReadStringValue('AChar'));
  finally
    LJSONObj.Free;
  end;
end;

procedure TMARSRecordWriterTest.Simple;
var
  LRecord: TPersonRecord;
  LRecordValue: TValue;
  LJSONObj: TJSONObject;
begin
  LRecord.Name := 'Andrea';
  LRecord.Surname := 'Magni';
  LRecord.DateOfBirth := EncodeDate(1982, 5, 24);
  LRecordValue := TValue.From<TPersonRecord>(LRecord);

  FMBW.WriteTo(LRecordValue, FJSONMediaType, FOutputStream, nil);

  LJSONObj := TJSONObject.ParseJSONValue(FOutputStream.DataString) as TJSONObject;
  try
    Assert.IsNotNull(LJSONObj);

    Assert.AreEqual('Andrea', LJSONObj.ReadStringValue('Name'));
    Assert.AreEqual('Magni', LJSONObj.ReadStringValue('Surname'));
    Assert.AreEqual(EncodeDate(1982, 5, 24), LJSONObj.ReadDateTimeValue('DateOfBirth'));
  finally
    LJSONObj.Free;
  end;
end;

{ TMARSArrayOfRecordWriterTest }

procedure TMARSArrayOfRecordWriterTest.Setup;
begin
  FMBW := GetArrayOfRecordMBW;
  Assert.IsNotNull(FMBW);

  FJSONMediaType := TMediaType.Create(TMediaType.APPLICATION_JSON);
  Assert.IsNotNull(FJSONMediaType);

  FOutputStream := TStringStream.Create;
end;

procedure TMARSArrayOfRecordWriterTest.TearDown;
begin
  FMBW := nil;
  FJSONMediaType.Free;
  FOutputStream.Free;
end;

procedure TMARSArrayOfRecordWriterTest.Empty;
var
  LValue: TValue;
  LJSONArr: TJSONArray;
begin
  LValue := TValue.From<TArray<TPersonRecord>>([]);

  FMBW.WriteTo(LValue, FJSONMediaType, FOutputStream, nil);

  LJSONArr := TJSONObject.ParseJSONValue(FOutputStream.DataString) as TJSONArray;
  try
    Assert.IsNotNull(LJSONArr);

    Assert.AreEqual(0, LJSONArr.Count);
  finally
    LJSONArr.Free;
  end;
end;

procedure TMARSArrayOfRecordWriterTest.Items;
var
  LValue: TValue;
  LJSONArr: TJSONArray;
  LJSONObj: TJSONObject;
begin
  LValue := TValue.From<TArray<TNamedIntegerRecord>>([
    TNamedIntegerRecord.Create('One', 1)
  , TNamedIntegerRecord.Create('Two', 2)
  , TNamedIntegerRecord.Create('Three', 3)
  ]);

  FMBW.WriteTo(LValue, FJSONMediaType, FOutputStream, nil);

  LJSONArr := TJSONObject.ParseJSONValue(FOutputStream.DataString) as TJSONArray;
  try
    Assert.IsNotNull(LJSONArr);

    Assert.AreEqual(3, LJSONArr.Count);

    LJSONObj := LJSONArr.Items[0] as TJSONObject;
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual('One', LJSONObj.ReadStringValue('Name'));
    Assert.AreEqual(1, LJSONObj.ReadIntegerValue('Value'));

    LJSONObj := LJSONArr.Items[1] as TJSONObject;
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual('Two', LJSONObj.ReadStringValue('Name'));
    Assert.AreEqual(2, LJSONObj.ReadIntegerValue('Value'));

    LJSONObj := LJSONArr.Items[2] as TJSONObject;
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual('Three', LJSONObj.ReadStringValue('Name'));
    Assert.AreEqual(3, LJSONObj.ReadIntegerValue('Value'));
  finally
    LJSONArr.Free;
  end;
end;

procedure TMARSArrayOfRecordWriterTest.NestedArrays;
var
  LData2, LData3: TArrayNamedIntegerRecord;
  LValue: TValue;
  LJSONArr: TJSONArray;
  LJSONObj: TJSONObject;
  LDataArr: TJSONArray;
  LItemObj: TJSONObject;
begin
  LData2.Name := 'Two integers';
  LData2.Data := [
    TNamedIntegerRecord.Create('One', 1)
  , TNamedIntegerRecord.Create('Two', 2)
  ];

  LData3.Name := 'Three integers';
  LData3.Data := [
    TNamedIntegerRecord.Create('One', 1)
  , TNamedIntegerRecord.Create('Two', 2)
  , TNamedIntegerRecord.Create('Three', 3)
  ];

  LValue := TValue.From<TArray<TArrayNamedIntegerRecord>>([LData2, LData3]);

  FMBW.WriteTo(LValue, FJSONMediaType, FOutputStream, nil);

  LJSONArr := TJSONObject.ParseJSONValue(FOutputStream.DataString) as TJSONArray;
  try
    Assert.IsNotNull(LJSONArr);

    Assert.AreEqual(2, LJSONArr.Count);

    // first TArrayNamedIntegerRecord item
    LJSONObj := LJSONArr.Items[0] as TJSONObject;
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual('Two integers', LJSONObj.ReadStringValue('Name'));

    LDataArr := LJSONObj.GetValue('Data') as TJSONArray;
    Assert.IsNotNull(LDataArr);
    Assert.AreEqual(2, LDataArr.Count);
    // Data items
    LItemObj := LDataArr.Items[0] as TJSONObject;
    Assert.IsNotNull(LItemObj);
    Assert.AreEqual('One', LItemObj.ReadStringValue('Name'));
    Assert.AreEqual(1, LItemObj.ReadIntegerValue('Value'));
    LItemObj := LDataArr.Items[1] as TJSONObject;
    Assert.IsNotNull(LItemObj);
    Assert.AreEqual('Two', LItemObj.ReadStringValue('Name'));
    Assert.AreEqual(2, LItemObj.ReadIntegerValue('Value'));

    // second TArrayNamedIntegerRecord item
    LJSONObj := LJSONArr.Items[1] as TJSONObject;
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual('Three integers', LJSONObj.ReadStringValue('Name'));

    LDataArr := LJSONObj.GetValue('Data') as TJSONArray;
    Assert.IsNotNull(LDataArr);
    Assert.AreEqual(3, LDataArr.Count);
    // Data items
    LItemObj := LDataArr.Items[0] as TJSONObject;
    Assert.IsNotNull(LItemObj);
    Assert.AreEqual('One', LItemObj.ReadStringValue('Name'));
    Assert.AreEqual(1, LItemObj.ReadIntegerValue('Value'));

    LItemObj := LDataArr.Items[1] as TJSONObject;
    Assert.IsNotNull(LItemObj);
    Assert.AreEqual('Two', LItemObj.ReadStringValue('Name'));
    Assert.AreEqual(2, LItemObj.ReadIntegerValue('Value'));

    LItemObj := LDataArr.Items[2] as TJSONObject;
    Assert.IsNotNull(LItemObj);
    Assert.AreEqual('Three', LItemObj.ReadStringValue('Name'));
    Assert.AreEqual(3, LItemObj.ReadIntegerValue('Value'));
  finally
    LJSONArr.Free;
  end;
end;

procedure TMARSArrayOfRecordWriterTest.NestedRecords;
var
  LValue: TValue;
  LJSONArr: TJSONArray;
  LJSONObj: TJSONObject;
  LInnerObj: TJSONObject;
begin
  LValue := TValue.From<TArray<TOuterRecord>>([
    TOuterRecord.Create('First', 'One', 1)
  , TOuterRecord.Create('Second', 'Two', 2)
  , TOuterRecord.Create('Third', 'Three', 3)
  ]);

  FMBW.WriteTo(LValue, FJSONMediaType, FOutputStream, nil);

  LJSONArr := TJSONObject.ParseJSONValue(FOutputStream.DataString) as TJSONArray;
  try
    Assert.IsNotNull(LJSONArr);

    Assert.AreEqual(3, LJSONArr.Count);

    LJSONObj := LJSONArr.Items[0] as TJSONObject;
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual('First', LJSONObj.ReadStringValue('Name'));
    LInnerObj := LJSONObj.GetValue('Inner') as TJSONObject;
    Assert.IsNotNull(LInnerObj);
    Assert.AreEqual('One', LInnerObj.ReadStringValue('Name'));
    Assert.AreEqual(1, LInnerObj.ReadIntegerValue('Value'));

    LJSONObj := LJSONArr.Items[1] as TJSONObject;
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual('Second', LJSONObj.ReadStringValue('Name'));
    LInnerObj := LJSONObj.GetValue('Inner') as TJSONObject;
    Assert.IsNotNull(LInnerObj);
    Assert.AreEqual('Two', LInnerObj.ReadStringValue('Name'));
    Assert.AreEqual(2, LInnerObj.ReadIntegerValue('Value'));

    LJSONObj := LJSONArr.Items[2] as TJSONObject;
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual('Third', LJSONObj.ReadStringValue('Name'));
    LInnerObj := LJSONObj.GetValue('Inner') as TJSONObject;
    Assert.IsNotNull(LInnerObj);
    Assert.AreEqual('Three', LInnerObj.ReadStringValue('Name'));
    Assert.AreEqual(3, LInnerObj.ReadIntegerValue('Value'));
  finally
    LJSONArr.Free;
  end;
end;

procedure TMARSArrayOfRecordWriterTest.SingleItem;
var
  LValue: TValue;
  LJSONArr: TJSONArray;
  LJSONObj: TJSONObject;
begin
  LValue := TValue.From<TArray<TPersonRecord>>([TPersonRecord.Create('Andrea', 'Magni', EncodeDate(1982, 5, 24))]);

  FMBW.WriteTo(LValue, FJSONMediaType, FOutputStream, nil);

  LJSONArr := TJSONObject.ParseJSONValue(FOutputStream.DataString) as TJSONArray;
  try
    Assert.IsNotNull(LJSONArr);

    Assert.AreEqual(1, LJSONArr.Count);

    LJSONObj := LJSONArr.Items[0] as TJSONObject;
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual('Andrea', LJSONObj.ReadStringValue('Name'));
    Assert.AreEqual('Magni', LJSONObj.ReadStringValue('Surname'));
  finally
    LJSONArr.Free;
  end;
end;

{ TMARSJSONValueWriterTest }

procedure TMARSJSONValueWriterTest.Setup;
begin
  FSavedDefault := TJSONValueWriter.DefaultEscapeNonASCII;
end;

procedure TMARSJSONValueWriterTest.TearDown;
begin
  TJSONValueWriter.DefaultEscapeNonASCII := FSavedDefault;
end;

function TMARSJSONValueWriterTest.Params(const AEscapeNonASCII: Boolean): TObject;
var
  LParams: TMARSParameters;
begin
  LParams := TMARSParameters.Create('');
  LParams.Values[JSON_ESCAPENONASCII_PARAM] := AEscapeNonASCII; // what the ini reader produces for true/false
  Result := LParams;
end;

function TMARSJSONValueWriterTest.WriteJSON(const AText: string): string;
var
  LWriter: IMessageBodyWriter;
  LMediaType: TMediaType;
  LJSON: TJSONObject;
  LStream: TBytesStream;
begin
  LWriter := TJSONValueWriter.Create;
  LMediaType := TMediaType.Create(TMediaType.APPLICATION_JSON);
  LJSON := TJSONObject.Create;
  LStream := TBytesStream.Create;
  try
    LJSON.AddPair('name', AText);
    LWriter.WriteTo(LJSON, LMediaType, LStream, nil); // no activation: UTF-8, DefaultEscapeNonASCII
    Result := TEncoding.UTF8.GetString(LStream.Bytes, 0, LStream.Size);
  finally
    LStream.Free;
    LJSON.Free;
    LMediaType.Free;
  end;
end;

procedure TMARSJSONValueWriterTest.EscapesByDefault;
begin
  Assert.IsTrue(TJSONValueWriter.DefaultEscapeNonASCII, 'default unchanged for existing applications');
  Assert.IsTrue(TJSONValueWriter.JSONOutputOptions(nil, TEncoding.UTF8)
    = [TJSONAncestor.TJSONOutputOption.EncodeBelow32, TJSONAncestor.TJSONOutputOption.EncodeAbove127]);
  Assert.AreEqual('{"name":"\u0413\u0430\u0440\u0434\u0435\u0440\u043E"}', WriteJSON(CYRILLIC_TEXT));
end;

procedure TMARSJSONValueWriterTest.ParameterFalseWithUnicodeEncodings;
var
  LParams: TMARSParameters;
begin
  LParams := Params(False) as TMARSParameters;
  try
    Assert.IsTrue(TJSONValueWriter.JSONOutputOptions(LParams, TEncoding.UTF8)
      = [TJSONAncestor.TJSONOutputOption.EncodeBelow32], 'UTF-8');
    Assert.IsTrue(TJSONValueWriter.JSONOutputOptions(LParams, TEncoding.Unicode)
      = [TJSONAncestor.TJSONOutputOption.EncodeBelow32], 'UTF-16 LE');
    Assert.IsTrue(TJSONValueWriter.JSONOutputOptions(LParams, TEncoding.BigEndianUnicode)
      = [TJSONAncestor.TJSONOutputOption.EncodeBelow32], 'UTF-16 BE');
  finally
    LParams.Free;
  end;
end;

procedure TMARSJSONValueWriterTest.NonUnicodeEncodingKeepsEscapes;
var
  LParams: TMARSParameters;
begin
  // ASCII cannot represent the characters: escaping them is the only way not to lose them
  LParams := Params(False) as TMARSParameters;
  try
    Assert.IsTrue(TEncoding.ASCII.CodePage <> 65001);
    Assert.IsTrue(TJSONAncestor.TJSONOutputOption.EncodeAbove127
      in TJSONValueWriter.JSONOutputOptions(LParams, TEncoding.ASCII));
  finally
    LParams.Free;
  end;
end;

procedure TMARSJSONValueWriterTest.ParameterOverridesDefault;
var
  LParams: TMARSParameters;
begin
  TJSONValueWriter.DefaultEscapeNonASCII := False;
  LParams := Params(True) as TMARSParameters;
  try
    Assert.IsTrue(TJSONAncestor.TJSONOutputOption.EncodeAbove127
      in TJSONValueWriter.JSONOutputOptions(LParams, TEncoding.UTF8), 'JSON.EscapeNonASCII=true wins');
    Assert.IsFalse(TJSONAncestor.TJSONOutputOption.EncodeAbove127
      in TJSONValueWriter.JSONOutputOptions(nil, TEncoding.UTF8), 'no parameters: the default applies');
  finally
    LParams.Free;
  end;
end;

procedure TMARSJSONValueWriterTest.WritesRawUTF8WhenNotEscaping;
var
  LJSON: string;
  LParsed: TJSONValue;
begin
  TJSONValueWriter.DefaultEscapeNonASCII := False;
  LJSON := WriteJSON(CYRILLIC_TEXT);
  Assert.AreEqual('{"name":"' + CYRILLIC_TEXT + '"}', LJSON, 'UTF-8 text, no \u escapes');
  LParsed :=TJSONObject.ParseJSONValue(LJSON);
  try
    Assert.AreEqual(CYRILLIC_TEXT, (LParsed as TJSONObject).GetValue<string>('name'), 'still valid JSON');
  finally
    LParsed.Free;
  end;
end;

procedure TMARSJSONValueWriterTest.ControlCharactersAlwaysEscaped;
begin
  // JSON requires U+0000..U+001F to be escaped: ToJSON([]) would not, [EncodeBelow32] does
  TJSONValueWriter.DefaultEscapeNonASCII := False;
  Assert.AreEqual('{"name":"a\u0001b\nc' + CYRILLIC_TEXT + '"}', WriteJSON('a'#1'b'#10'c' + CYRILLIC_TEXT));
end;

{ TMARSJSONSerializationOptionsTest }

procedure TMARSJSONSerializationOptionsTest.NoParametersKeepTheOptions;
var
  LBase, LResult: TMARSJSONSerializationOptions;
  LParams: TMARSParameters;
begin
  LBase := DefaultMARSJSONSerializationOptions;
  LBase.SkipEmptyStrings := False; // anything not equal to the global default
  LBase.SkipNullValues := False;

  LResult := LBase.AdjustWith(TMARSParameters(nil));
  Assert.IsTrue(CompareMem(@LBase, @LResult, SizeOf(LBase)), 'nil parameters');

  LParams := TMARSParameters.Create('');
  try
    LParams.Values['Other.Setting'] := 'x';
    LResult := LBase.AdjustWith(LParams);
    Assert.IsTrue(CompareMem(@LBase, @LResult, SizeOf(LBase)), 'no JSON.* parameter');
  finally
    LParams.Free;
  end;
end;

procedure TMARSJSONSerializationOptionsTest.SkipEmptyValuesShortcut;
var
  LParams: TMARSParameters;
  LResult: TMARSJSONSerializationOptions;
begin
  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JSON_SKIPEMPTYVALUES_PARAM] := False;
    LResult := DefaultMARSJSONSerializationOptions.AdjustWith(LParams);
    Assert.IsFalse(LResult.SkipEmptyValues, 'every Skip* option off');

    LParams.Values[JSON_SKIPEMPTYVALUES_PARAM] := True;
    LResult := DefaultMARSJSONSerializationOptions.AdjustWith(LParams);
    Assert.IsTrue(LResult.SkipEmptyStrings and LResult.SkipEmptyNumbers and LResult.SkipEmptyBooleans
      and LResult.SkipEmptyObjects and LResult.SkipEmptyArrays and LResult.SkipNullValues, 'every Skip* option on');
  finally
    LParams.Free;
  end;
end;

procedure TMARSJSONSerializationOptionsTest.SpecificParameterWinsOverShortcut;
var
  LParams: TMARSParameters;
  LResult: TMARSJSONSerializationOptions;
begin
  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JSON_SKIPEMPTYVALUES_PARAM] := False;
    LParams.Values[JSON_SKIPNULLVALUES_PARAM] := True;
    LResult := DefaultMARSJSONSerializationOptions.AdjustWith(LParams);
    Assert.IsTrue(LResult.SkipNullValues, 'specific parameter');
    Assert.IsFalse(LResult.SkipEmptyStrings, 'from the shortcut');
    Assert.IsFalse(LResult.SkipEmptyArrays, 'from the shortcut');
  finally
    LParams.Free;
  end;
end;

procedure TMARSJSONSerializationOptionsTest.DateIsUTCAndDisplayFormat;
var
  LParams: TMARSParameters;
  LResult: TMARSJSONSerializationOptions;
begin
  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JSON_DATEISUTC_PARAM] := not DefaultMARSJSONSerializationOptions.DateIsUTC;
    LParams.Values[JSON_USEDISPLAYFORMATFORNUMERICFIELDS_PARAM] := True;
    LResult := DefaultMARSJSONSerializationOptions.AdjustWith(LParams);
    Assert.AreEqual(not DefaultMARSJSONSerializationOptions.DateIsUTC, LResult.DateIsUTC);
    Assert.IsTrue(LResult.UseDisplayFormatForNumericFields);
  finally
    LParams.Free;
  end;
end;

procedure TMARSJSONSerializationOptionsTest.BooleansGivenAsStrings;
var
  LParams: TMARSParameters;
  LResult: TMARSJSONSerializationOptions;
begin
  // the .ini reader produces Booleans, values set in code may be strings
  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JSON_SKIPEMPTYSTRINGS_PARAM] := 'false';
    LParams.Values[JSON_SKIPEMPTYNUMBERS_PARAM] := 'True';
    LResult := DefaultMARSJSONSerializationOptions.AdjustWith(LParams);
    Assert.IsFalse(LResult.SkipEmptyStrings);
    Assert.IsTrue(LResult.SkipEmptyNumbers);
  finally
    LParams.Free;
  end;
end;

procedure TMARSJSONSerializationOptionsTest.InvalidValueRaises;
var
  LParams: TMARSParameters;
begin
  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JSON_SKIPNULLVALUES_PARAM] := 'sometimes';
    Assert.WillRaise(
      procedure
      begin
        DefaultMARSJSONSerializationOptions.AdjustWith(LParams);
      end
    , EArgumentException, 'not a boolean');
  finally
    LParams.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSRecordWriterTest);
  TDUnitX.RegisterTestFixture(TMARSJSONSerializationOptionsTest);
  TDUnitX.RegisterTestFixture(TMARSJSONValueWriterTest);
  TDUnitX.RegisterTestFixture(TMARSArrayOfRecordWriterTest);


end.
