unit Tests.Core;

{$I MARS.inc}

interface

uses
  System.Classes, System.SysUtils, System.Generics.Collections
, DUnitX.TestFramework
, MARS.Core.URL, MARS.Core.Utils
;

{$I MARS.FPC.RTTI.inc}

type
  // values of dictionaries and lists of pairs (DictionaryAndPairsOfRecordsAndObjects)
  TPairValueRecord = record
    Name: string;
    Count: Integer;
  end;

  TPairValueObject = class
  public
    Name: string;
  end;

  [TestFixture('URL')]
  TMARSCoreTest = class(TObject)
  private
  public
    // ZipStream and UnzipStream: zlib, raw deflate and gzip
    [Test] procedure ZipAndUnzip;
    [Test] procedure ParseBase();

    [Test] procedure QueryParams();

    [Test] procedure PathParams();

    [Test] procedure URLMatching();
  end;

  [TestFixture('Utils')]
  TMARSCoreUtilsTest = class(TObject)
  private
  public
    [Test] procedure GuessTValueFromStr;
    // #171: a date at midnight where daylight saving time starts at midnight
    [Test] procedure DateInDaylightSavingGap;
  end;


  [TestFixture('RecordToJSON')]
  TMARSRecordToJSONTest = class(TObject)
  private
  public
    [Test] procedure Basic;

    [Test] procedure JSONNameAttribute;

    [Test] procedure AssignedValues;

    [Test] procedure Variants;

    [Test] procedure SkipEmptyBooleans;
    [Test] procedure SkipEmptyNumbers;
    [Test] procedure SkipEmptyStrings;
    [Test] procedure SkipNullValues;
    [Test] procedure SkipEmptyObjects;
    [Test] procedure SkipEmptyArrays;
    [Test] procedure CustomDateTimeValues;
    [Test] procedure OrderOfMembers;
    // #161: a zero date as "" (no date) or, with ZeroDateAsEmpty False, as a date
    [Test] procedure ZeroDate;
    // #149: an empty key of a dictionary is a pair named ""
    [Test] procedure EmptyDictionaryKey;
    // dictionaries and lists of pairs keyed by strings, with scalar values (FPC: see EnumeratePairsOfString)
    [Test] procedure DictionaryAndPairsOfScalars;
    [Test] procedure DictionaryAndPairsOfRecordsAndObjects;
    // #127: booleans read by their value, whatever the class of the TJSONBool
    [Test] procedure ReadBooleans;
  end;

  [TestFixture('JSONToRecord')]
  TMARSJSONToRecordTest = class(TObject)
  private
  public
    [Test] procedure Basic;
    [Test] procedure Variants;
    [Test] procedure FilterProc;
    [Test] procedure ClassMembersGetDistinctInstances;
    // a name that is not of the enumerated type (or of Boolean) is refused
    [Test] procedure UnknownEnumNameRaises;
    // Cardinal and UInt64 over the range of the signed types
    [Test] procedure UnsignedIntegers;
    // an object inside a record is read with the same options as the record
    [Test] procedure NestedObjectsFollowTheOptions;
  end;

  // raw JSON fields: TJSONRawString and TJSONValue
  [TestFixture('RawJSON')]
  TMARSRawJSONTest = class(TObject)
  public
    [Test] procedure RawStringRoundTrip;
    [Test] procedure RawStringSpecialValues;
    [Test] procedure JSONValueFieldsAreCopies;
    [Test] procedure JSONValueFieldOfTheWrongKindRaises;
  end;

{$IF DEFINED(MARS_FIREDAC) or DEFINED(FPC)}
  [TestFixture('RecordFromDataSet')]
  TMARSRecordFromDataSetTest = class(TObject)
  private
  public
    [Test] procedure Basic;
  end;
{$ENDIF}

  [TestFixture('ObjectToJSON')]
  TMARSObjectToJSONTest = class(TObject)
  private
  public
(*
    [Test] procedure Basic;

    [Test] procedure JSONNameAttribute;

    [Test] procedure AssignedValues;

    [Test] procedure Variants;

    [Test] procedure SkipEmptyBooleans;
    [Test] procedure SkipEmptyNumbers;
    [Test] procedure SkipEmptyStrings;
    [Test] procedure SkipNullValues;
    [Test] procedure SkipEmptyObjects;
    [Test] procedure SkipEmptyArrays;
    [Test] procedure CustomDateTimeValues;
*)
    [Test] procedure OrderOfProperties;
    [Test] procedure TList_string_Obj;
    [Test] procedure ArrayOfObjectToJSON;
  end;

  [TestFixture('JSONToObject')]
  TMARSJSONToObjectTest = class(TObject)
  public
    [Test] procedure MissingKeysKeepCurrentValues;
    [Test] procedure MissingKeysKeepValuesOnExistingInstance;
    [Test] procedure PresentNestedObjectIsFilledInPlace;
    [Test] procedure ObjectListIsCreated;
    [Test] procedure ObjectListIsFilledInPlace;
    [Test] procedure ObjectListRoundTrip;
  end;


implementation

{ TMARSCoreTest }

uses
  System.Rtti, System.Variants, System.Math, System.DateUtils, System.TimeSpan, System.JSON, System.StrUtils
{$IFDEF MARS_FIREDAC}, FireDAC.Comp.Client, Data.DB, MARS.Data.Utils{$ENDIF}
{$IFDEF FPC}, Data.DB, Data.BufDataset{$ENDIF}
, MARS.Core.JSON, MARS.Rtti.Utils, MARS.Utils.Parameters
, Tests.Records.Types, Tests.Objects.Types
;

procedure TMARSCoreTest.ParseBase;
var
  LURL: TMARSURL;
begin
  LURL := TMARSURL.Create('http://localhost:8080/rest/default/helloworld');
  try
    Assert.IsTrue(LURL.HasPathTokens);
    Assert.IsTrue(Length(LURL.PathTokens) = 3);
    Assert.AreEqual('rest', LURL.PathTokens[0]);
    Assert.AreEqual('default', LURL.PathTokens[1]);
    Assert.AreEqual('helloworld', LURL.PathTokens[2]);
    Assert.AreEqual('localhost', LURL.HostName);
    Assert.AreEqual('http', LURL.Protocol);
    Assert.AreEqual('/rest/default/helloworld', LURL.Path);
    Assert.AreEqual('helloworld', LURL.Document);
    Assert.IsEmpty(LURL.Query);
    Assert.IsTrue(LURL.QueryTokens.Count = 0);
    Assert.IsTrue(LURL.MatchPath('/'), 'MatchPath /');
    Assert.IsTrue(LURL.MatchPath('/rest'), 'MatchPath /rest');
    Assert.IsTrue(LURL.MatchPath('/rest/'), 'MatchPath /rest/');
    Assert.IsTrue(LURL.MatchPath('/rest/default'), 'MatchPath /rest/default');
    Assert.IsTrue(LURL.MatchPath('/rest/default/'), 'MatchPath /rest/default/');
    Assert.IsTrue(LURL.MatchPath('/rest/default/helloworld'), 'MatchPath /rest/default/helloworld');
//    Assert.IsTrue(LURL.MatchPath('/rest/default/helloworld/'), 'MatchPath /rest/default/helloworld/');
    Assert.IsFalse(LURL.MatchPath('/rest/default/helloworld/Alien'));
  finally
    LURL.Free;
  end;
end;

procedure TMARSCoreTest.PathParams;
var
  LPrototype, LURL: TMARSURL;
begin
  LPrototype := TMARSURL.Create(
    'http://localhost:8080/rest/default/myres/{AURLEncodedValue}'
  );
  try
    Assert.AreEqual<Integer>(4, Length(LPrototype.PathTokens));
    Assert.AreEqual('{AURLEncodedValue}', LPrototype.PathTokens[3]);

    LURL := TMARSURL.Create(
      'http://localhost:8080/rest/default/myres/http%3A%2F%2Fwww.google.it%2F%3Fq%3DAndrea%20Magni'
    );
    try
      Assert.AreEqual<Integer>(4, Length(LURL.PathTokens));
      Assert.AreEqual('http://www.google.it/?q=Andrea Magni', LURL.PathTokens[3]);

    finally
      LURL.Free;
    end;

    // a plus is a plus in the path, a space in the query string
    LURL := TMARSURL.Create('http://localhost:8080/rest/default/myres/C++%20a+b?q=a+b');
    try
      Assert.AreEqual('C++ a+b', LURL.PathTokens[3]);
      Assert.AreEqual('a b', LURL.QueryTokenByName('q'));
    finally
      LURL.Free;
    end;
  finally
    LPrototype.Free;
  end;
end;

procedure TMARSCoreTest.QueryParams;
var
  LURL: TMARSURL;
begin
  LURL := TMARSURL.Create(
    'http://localhost:8080/rest/default/helloworld?first=One&second=Two&third=Three'
  );
  try
    Assert.IsNotEmpty(LURL.Query, 'Query is empty!');
    Assert.IsTrue(LURL.QueryTokens.Count = 3, 'QueryTokens.Count');
    Assert.IsTrue(LURL.QueryTokens.ContainsKey('first'), 'QueryTokens.ContainsKey first');
    Assert.IsTrue(LURL.QueryTokens.ContainsKey('second'), 'QueryTokens.ContainsKey second');
    Assert.IsTrue(LURL.QueryTokens.ContainsKey('third'), 'QueryTokens.ContainsKey third');
    Assert.AreEqual('One', LURL.QueryTokenByName('first', False, False), 'QueryTokenByName first');
    Assert.AreEqual('Two', LURL.QueryTokenByName('second', False, False), 'QueryTokenByName second');

    Assert.AreEqual('One', LURL.QueryTokenByName('FirSt', True, False), 'QueryTokenByName FirSt');
    Assert.AreEqual('Two', LURL.QueryTokenByName('seConD', True, False), 'QueryTokenByName seConD');
  finally
    LURL.Free;
  end;

  // repeated names must not raise (they used to: TDictionary.Add -> 500), first value wins;
  // empty names ('&&') are ignored
  LURL := TMARSURL.Create(
    'http://localhost:8080/rest/default/helloworld?a=1&a=2&&b=3'
  );
  try
    Assert.AreEqual<Integer>(2, LURL.QueryTokens.Count, 'QueryTokens.Count with duplicates');
    Assert.AreEqual('1', LURL.QueryTokenByName('a', False, False), 'first value of a repeated name wins');
    Assert.AreEqual('3', LURL.QueryTokenByName('b', False, False), 'QueryTokenByName b');
  finally
    LURL.Free;
  end;

  LURL := TMARSURL.Create(
    'http://localhost:8080/rest/default/helloworld?first=This%20is%20with%20spaces'
  );
  try
    Assert.AreEqual('This is with spaces', LURL.QueryTokenByName('first', False, False), 'QueryParam with spaces');
  finally
    LURL.Free;
  end;

  LURL := TMARSURL.Create(
    'http://localhost:8080/rest/default/helloworld?first=One%2FTwo%2FThree'
  );
  try
    Assert.AreEqual('One/Two/Three', LURL.QueryTokenByName('first', False, False), 'QueryParam with slashes');
  finally
    LURL.Free;
  end;

  LURL := TMARSURL.Create(
    'http://localhost:8080/rest/default/helloworld?first=One%2BTwo%2BThree'
  );
  try
    Assert.AreEqual('One+Two+Three', LURL.QueryTokenByName('first', False, False), 'QueryParam with pluses');
  finally
    LURL.Free;
  end;

  LURL := TMARSURL.Create(
    'http://localhost:8080/rest/default/helloworld?first=me%40domain.com'
  );
  try
    Assert.AreEqual('me@domain.com', LURL.QueryTokenByName('first', False, False), 'QueryParam with @ simbol');
  finally
    LURL.Free;
  end;


  LURL := TMARSURL.Create(
    'http://localhost:8080/rest/default/helloworld?first=first,second,third'
  );
  try
    Assert.AreEqual('first,second,third', LURL.QueryTokenByName('first', False, False), 'QueryParam with commas');
  finally
    LURL.Free;
  end;

  LURL := TMARSURL.Create(
    'http://localhost:8080/rest/default/helloworld?first=citt%C3%A0'
  );
  try
    Assert.AreEqual('citt' + #$00E0, LURL.QueryTokenByName('first', False, False), 'QueryParam with ' + #$00E0);
  finally
    LURL.Free;
  end;

  LURL := TMARSURL.Create(
    'http://localhost:8080/rest/default/helloworld?first=citta-prov-stato'
  );
  try
    Assert.AreEqual('citta-prov-stato', LURL.QueryTokenByName('first', False, False), 'QueryParam with dashes');
  finally
    LURL.Free;
  end;

  LURL := TMARSURL.Create(
    'http://localhost:8080/rest/default/helloworld?first=100%E2%82%AC'
  );
  try
    Assert.AreEqual('100' + #$20AC, LURL.QueryTokenByName('first', False, False), 'QueryParam with ' + #$20AC + ' sign');
  finally
    LURL.Free;
  end;

end;

procedure TMARSCoreTest.URLMatching;
var
  LURL: TMARSURL;
begin
  LURL := TMARSURL.Create('http://localhost:8080/rest/default/helloworld');
  try
    Assert.IsTrue(LURL.MatchPath('/rest/default'), 'MatchPath /rest/default');
    Assert.IsTrue(LURL.MatchPath('/rest/Default'), 'MatchPath /rest/Default');
    Assert.IsTrue(LURL.MatchPath('/Rest/default'), 'MatchPath /rest/Default');
    Assert.IsTrue(LURL.MatchPath('/Rest/Default'), 'MatchPath /rest/Default');
    Assert.IsTrue(LURL.MatchPath('/REST/DEFAULT'), 'MatchPath /rest/default');
  finally
    LURL.Free;
  end;
end;

{ TMARSRawJSONTest }

type
  TRawJSONRecord = record
    Name: string;
    Raw: TJSONRawString;
    Value: TJSONValue;
    Obj: TJSONObject;
  end;

procedure TMARSRawJSONTest.RawStringRoundTrip;
var
  LIn, LOut: TJSONObject;
  LRecord: TRawJSONRecord;
var
  LRaw: string;
begin
  // every kind of JSON value: read as its JSON text, written back as JSON (not as a string)
  for LRaw in ['{"x":[1,2]}', '[1,"two",null]', '"text"', '42', '1.5', 'true'] do
  begin
    LIn := TJSONObject.ParseJSONValue('{"Name":"n","Raw":' + LRaw + '}') as TJSONObject;
    try
      LRecord := LIn.ToRecord<TRawJSONRecord>;
      Assert.AreEqual(LRaw, string(LRecord.Raw));
      LOut := TJSONObject.RecordToJSON<TRawJSONRecord>(LRecord);
      try
        Assert.AreEqual('{"Name":"n","Raw":' + LRaw + '}', LOut.ToJSON);
      finally
        LOut.Free;
      end;
    finally
      LIn.Free;
    end;
  end;
end;

procedure TMARSRawJSONTest.RawStringSpecialValues;
var
  LIn, LOut: TJSONObject;
  LRecord: TRawJSONRecord;
begin
  // null: empty, and an empty raw string is null (skipped by default)
  LIn := TJSONObject.ParseJSONValue('{"Name":"n","Raw":null}') as TJSONObject;
  try
    LRecord := LIn.ToRecord<TRawJSONRecord>;
    Assert.AreEqual('', string(LRecord.Raw));
  finally
    LIn.Free;
  end;
  LOut := TJSONObject.RecordToJSON<TRawJSONRecord>(LRecord);
  try
    Assert.AreEqual('{"Name":"n"}', LOut.ToJSON);
  finally
    LOut.Free;
  end;

  // text that is not valid JSON: a string
  LRecord.Raw := 'not json';
  LOut := TJSONObject.RecordToJSON<TRawJSONRecord>(LRecord);
  try
    Assert.AreEqual('{"Name":"n","Raw":"not json"}', LOut.ToJSON);
  finally
    LOut.Free;
  end;
end;

procedure TMARSRawJSONTest.JSONValueFieldsAreCopies;
var
  LIn, LOut: TJSONObject;
  LRecord: TRawJSONRecord;
begin
  LIn := TJSONObject.ParseJSONValue('{"Name":"n","Value":[1,{"a":"b"}],"Obj":{"k":"v"}}') as TJSONObject;
  try
    LRecord := LIn.ToRecord<TRawJSONRecord>;
  finally
    // the record owns copies: they survive the source
    LIn.Free;
  end;
  try
    Assert.IsTrue(LRecord.Value is TJSONArray);
    Assert.AreEqual('[1,{"a":"b"}]', LRecord.Value.ToJSON);
    Assert.AreEqual('{"k":"v"}', LRecord.Obj.ToJSON);

    // written as JSON, not as the properties of the Delphi objects
    LOut := TJSONObject.RecordToJSON<TRawJSONRecord>(LRecord);
    try
      Assert.AreEqual('{"Name":"n","Value":[1,{"a":"b"}],"Obj":{"k":"v"}}', LOut.ToJSON);
    finally
      LOut.Free;
    end;
  finally
    LRecord.Value.Free;
    LRecord.Obj.Free;
  end;

  // a string into a TJSONValue field
  LIn := TJSONObject.ParseJSONValue('{"Value":"text"}') as TJSONObject;
  try
    LRecord := LIn.ToRecord<TRawJSONRecord>;
    try
      Assert.AreEqual('"text"', LRecord.Value.ToJSON);
    finally
      LRecord.Value.Free;
    end;
  finally
    LIn.Free;
  end;
end;

procedure TMARSRawJSONTest.JSONValueFieldOfTheWrongKindRaises;
var
  LIn: TJSONObject;
begin
  LIn := TJSONObject.ParseJSONValue('{"Obj":[1]}') as TJSONObject;
  try
    Assert.WillRaise(
      procedure
      begin
        LIn.ToRecord<TRawJSONRecord>;
      end
    );
  finally
    LIn.Free;
  end;
end;

{ TMARSRecordToJSONTest }

procedure TMARSRecordToJSONTest.AssignedValues;
var
  LRecord: TKeepTrackOfValuesRecord;
  LJSONObj, LMisteryObj: TJSONObject;
begin
  LJSONObj := TJSONObject.Create;
  try
    LJSONObj.WriteStringValue('Name', 'Andrea');
    LJSONObj.WriteStringValue('Surname', 'Magni');

    LRecord := LJSONObj.ToRecord<TKeepTrackOfValuesRecord>();

    Assert.AreEqual(string.Join(',', ['Name', 'Surname']), string.join(',', LRecord._AssignedValues));
  finally
    LJSONObj.Free;
  end;

  LJSONObj := TJSONObject.Create;
  try
    LJSONObj.WriteStringValue('Name', 'Andrea');
    LJSONObj.WriteStringValue('Surname', 'Magni');
    LMisteryObj := TJSONObject.Create;
    try
      LMisteryObj.WriteStringValue('Name', 'The Answer');
      LMisteryObj.WriteIntegerValue('Value', 42);
    except
      LMisteryObj.Free;
      raise;
    end;
    LJSONObj.AddPair('Mistery', LMisteryObj);

    LRecord := LJSONObj.ToRecord<TKeepTrackOfValuesRecord>();

    Assert.AreEqual(string.Join(',', ['Name', 'Surname', 'Mistery']), string.join(',', LRecord._AssignedValues));
  finally
    LJSONObj.Free;
  end;


end;

procedure TMARSRecordToJSONTest.Basic;
var
  LJSONObj: TJSONObject;
  LRecord: TNamedIntegerRecord;
begin
  LRecord := TNamedIntegerRecord.Create('The answer', 42);

  LJSONObj := TJSONObject.RecordToJSON<TNamedIntegerRecord>(LRecord);
  try
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual(LRecord.Value, LJSONObj.ReadIntegerValue('Value'));
    Assert.AreEqual(LRecord.Name, LJSONObj.ReadStringValue('Name'));
  finally
    LJSONObj.Free;
  end;

end;

procedure TMARSRecordToJSONTest.CustomDateTimeValues;
var
  LRecord: TRecordWithCustomDate;
  LJSONObj: TJSONObject;
begin
  LRecord := Default(TRecordWithCustomDate);

  LRecord.Date := EncodeDateTime(1982, 05, 24, 13, 30, 12, 345);

  LJSONObj := TJSONObject.RecordToJSON<TRecordWithCustomDate>(LRecord);
  try
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual('1982-05-24 13:30.12', LJSONObj.ReadStringValue('Date'));
  finally
    LJSONObj.Free;
  end;

end;

procedure TMARSRecordToJSONTest.JSONNameAttribute;
var
  LJSONObj: TJSONObject;
  LRecord: TSwingNamesRecord;
begin
  LRecord := TSwingNamesRecord.Create('Andrea', 'Magni');

  LJSONObj := TJSONObject.RecordToJSON<TSwingNamesRecord>(LRecord);
  try
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual(LRecord.Name, LJSONObj.ReadStringValue('Surname'));
    Assert.AreEqual(LRecord.Surname, LJSONObj.ReadStringValue('Name'));
  finally
    LJSONObj.Free;
  end;
end;

procedure TMARSRecordToJSONTest.OrderOfMembers;
var
  LJSONObj: TJSONObject;
  LRecord: TRecordMemberOrders;
var
  LSerializationOptions: TMARSJSONSerializationOptions;
begin
  LRecord := Default(TRecordMemberOrders);

  LSerializationOptions := DefaultMARSJSONSerializationOptions;
  LSerializationOptions.IncludeEmptyOrNullValues;

  LJSONObj := TJSONObject.RecordToJSON<TRecordMemberOrders>(LRecord, LSerializationOptions);
  try
    Assert.IsNotNull(LJSONObj);
    Log(LJSONObj.ToJSON);
  finally
    LJSONObj.Free;
  end;

end;

procedure TMARSRecordToJSONTest.ReadBooleans;
var
  LJSON: TJSONObject;
begin
  LJSON := TJSONObject.ParseJSONValue('{"t": true, "f": false, "s": "true"}') as TJSONObject;
  try
    Assert.IsTrue(LJSON.ReadBoolValue('t'));
    Assert.IsFalse(LJSON.ReadBoolValue('f', True));
    Assert.IsTrue(LJSON.ReadBoolValue('s', True), 'not a boolean: the default');
    Assert.IsFalse(LJSON.ReadBoolValue('missing'));

    // created in code
    LJSON.AddPair('ct', TJSONBool.Create(True));
    LJSON.AddPair('cf', TJSONBool.Create(False));
    Assert.IsTrue(LJSON.ReadBoolValue('ct'));
    Assert.IsFalse(LJSON.ReadBoolValue('cf', True));
  finally
    LJSON.Free;
  end;
end;

procedure TMARSRecordToJSONTest.EmptyDictionaryKey;
var
  LDictionary: TDictionary<string, string>;
  LJSON: TJSONObject;
begin
  LDictionary := TDictionary<string, string>.Create;
  try
    LDictionary.Add('', 'empty');
    LJSON := TJSONObject.Create;
    try
      TJSONObject.DictionaryToJSON(LJSON, LDictionary, DefaultMARSJSONSerializationOptions);
      Assert.AreEqual('{"":"empty"}', LJSON.ToJSON);
    finally
      LJSON.Free;
    end;
  finally
    LDictionary.Free;
  end;
end;

procedure TMARSRecordToJSONTest.DictionaryAndPairsOfScalars;
var
  LIntegers: TDictionary<string, Integer>;
  LDoubles: TDictionary<string, Double>;
  LBooleans: TList<TPair<string, Boolean>>;
  LJSON: TJSONObject;
begin
  LIntegers := TDictionary<string, Integer>.Create;
  LDoubles := TDictionary<string, Double>.Create;
  LBooleans := TList<TPair<string, Boolean>>.Create;
  try
    LIntegers.Add('answer', 42);
    LDoubles.Add('half', 0.5);
    LBooleans.Add(TPair<string, Boolean>.Create('yes', True));
    LBooleans.Add(TPair<string, Boolean>.Create('no', False));

    LJSON := TJSONObject.DictionaryToJSON(LIntegers);
    try
      Assert.AreEqual('{"answer":42}', LJSON.ToJSON);
    finally
      LJSON.Free;
    end;
    LJSON := TJSONObject.DictionaryToJSON(LDoubles);
    try
      Assert.AreEqual('{"half":0.5}', LJSON.ToJSON);
    finally
      LJSON.Free;
    end;
    LJSON := TJSONObject.ObjectToJSON(LBooleans);
    try
      Assert.AreEqual('{"yes":true,"no":false}', LJSON.ToJSON);
    finally
      LJSON.Free;
    end;
  finally
    LBooleans.Free;
    LDoubles.Free;
    LIntegers.Free;
  end;
end;

procedure TMARSRecordToJSONTest.DictionaryAndPairsOfRecordsAndObjects;
var
  LRecords: TDictionary<string, TPairValueRecord>;
  LObjects: TObjectDictionary<string, TPairValueObject>;
  LPlainObjects: TDictionary<string, TPairValueObject>;
  LRecordPairs: TList<TPair<string, TPairValueRecord>>;
  LRecord: TPairValueRecord;
  LObject: TPairValueObject;
  LJSON: TJSONObject;
begin
  LRecords := TDictionary<string, TPairValueRecord>.Create;
  LObjects := TObjectDictionary<string, TPairValueObject>.Create([doOwnsValues]);
  LPlainObjects := TDictionary<string, TPairValueObject>.Create;
  LRecordPairs := TList<TPair<string, TPairValueRecord>>.Create;
  try
    LRecord.Name := 'first';
    LRecord.Count := 1;
    LRecords.Add('a', LRecord);
    LRecordPairs.Add(TPair<string, TPairValueRecord>.Create('a', LRecord));
    LRecord.Name := 'second';
    LRecord.Count := 2;
    LRecordPairs.Add(TPair<string, TPairValueRecord>.Create('b', LRecord));
    LObject := TPairValueObject.Create;
    LObject.Name := 'object';
    LObjects.Add('o', LObject);
    LPlainObjects.Add('p', LObject);

    LJSON := TJSONObject.DictionaryToJSON(LRecords);
    try
      Assert.AreEqual('{"a":{"Name":"first","Count":1}}', LJSON.ToJSON);
    finally
      LJSON.Free;
    end;
    LJSON := TJSONObject.ObjectToJSON(LRecordPairs);
    try
      Assert.AreEqual('{"a":{"Name":"first","Count":1},"b":{"Name":"second","Count":2}}', LJSON.ToJSON);
    finally
      LJSON.Free;
    end;
    LJSON := TJSONObject.DictionaryToJSON(LObjects);
    try
      Assert.AreEqual('{"o":{"Name":"object"}}', LJSON.ToJSON);
    finally
      LJSON.Free;
    end;
    LJSON := TJSONObject.DictionaryToJSON(LPlainObjects);
    try
      Assert.AreEqual('{"p":{"Name":"object"}}', LJSON.ToJSON);
    finally
      LJSON.Free;
    end;
  finally
    LRecordPairs.Free;
    LPlainObjects.Free;
    LObjects.Free;
    LRecords.Free;
  end;
end;

procedure TMARSRecordToJSONTest.ZeroDate;
const
  ZERO_DATE = '1899-12-30T00:00:00.000Z';
  ZERO_DAY = '1899-12-30'; // TDate: a calendar date
var
  LOptions: TMARSJSONSerializationOptions;
  LJSONObj: TJSONObject;
{$IFDEF MARS_FIREDAC}
  LArray: TJSONArray;
  LTable: TFDMemTable;
{$ENDIF}
  LParameters: TMARSParameters;
var
  LRecord: TPersonRecord;
  LRead: TPersonRecord;
begin
  LRecord := TPersonRecord.Create('John', 'Doe', 0);
  LOptions := DefaultMARSJSONSerializationOptions;
  LOptions.DateIsUTC := True;
  Assert.IsTrue(LOptions.ZeroDateAsEmpty, 'the default: no date');

  // the default: "", omitted by SkipEmptyStrings
  LJSONObj := TJSONObject.RecordToJSON<TPersonRecord>(LRecord, LOptions);
  try
    Assert.IsNull(LJSONObj.FindValue('DateOfBirth'), LJSONObj.ToJSON);
  finally
    LJSONObj.Free;
  end;
  LOptions.IncludeEmptyOrNullValues;
  LJSONObj := TJSONObject.RecordToJSON<TPersonRecord>(LRecord, LOptions);
  try
    Assert.AreEqual('', LJSONObj.GetValue<string>('DateOfBirth'));
  finally
    LJSONObj.Free;
  end;

  // as a date, also with SkipEmptyStrings
  LOptions := DefaultMARSJSONSerializationOptions;
  LOptions.DateIsUTC := True;
  LOptions.ZeroDateAsEmpty := False;
  LJSONObj := TJSONObject.RecordToJSON<TPersonRecord>(LRecord, LOptions);
  try
    Assert.AreEqual(ZERO_DAY, LJSONObj.GetValue<string>('DateOfBirth'));
    // and read back as zero
    LRead := LJSONObj.ToRecord<TPersonRecord>(LOptions);
    Assert.IsTrue(LRead.DateOfBirth = 0, DateToStr(LRead.DateOfBirth));
  finally
    LJSONObj.Free;
  end;
  Assert.AreEqual(ZERO_DATE, DateToJSON(0, LOptions));

{$IFDEF MARS_FIREDAC}
  // a dataset field
  LTable := TFDMemTable.Create(nil);
  try
    LTable.FieldDefs.Add('EndDate', ftDate);
    LTable.CreateDataSet;
    LTable.AppendRecord([EncodeDate(1899, 12, 30)]);
    LArray := DataSetToJSONArray(LTable, LOptions);
    try
      Assert.AreEqual(ZERO_DATE, (LArray.Items[0] as TJSONObject).GetValue<string>('EndDate'));
    finally
      LArray.Free;
    end;
  finally
    LTable.Free;
  end;
{$ENDIF}

  // the parameter of the application
  LParameters := TMARSParameters.Create('');
  try
    LParameters.Values['JSON.ZeroDateAsEmpty'] := 'false';
    Assert.IsFalse(DefaultMARSJSONSerializationOptions.AdjustWith(LParameters).ZeroDateAsEmpty);
  finally
    LParameters.Free;
  end;
end;

procedure TMARSRecordToJSONTest.SkipEmptyArrays;
var
  LRecord: TArrayNamedIntegerRecord;
  LOptions: TMARSJSONSerializationOptions;
  LJSONObj: TJSONObject;
begin
  LRecord := Default(TArrayNamedIntegerRecord);
  LRecord.Name := 'Test';
  LRecord.Data := [];

  LOptions := DefaultMARSJSONSerializationOptions;
  LOptions.IncludeEmptyOrNullValues;
  LOptions.SkipEmptyArrays := True;

  LJSONObj := TJSONObject.RecordToJSON<TArrayNamedIntegerRecord>(LRecord, LOptions);
  try
    Assert.IsNotNull(LJSONObj);

    Assert.IsNull(LJSONObj.FindValue('Value'), 'LRecord.Data is an empty array and should not show up in JSON string');
  finally
    LJSONObj.Free;
  end;
end;

procedure TMARSRecordToJSONTest.SkipEmptyBooleans;
var
  LRecord: TPrimitiveTypesRecord;
  LOptions: TMARSJSONSerializationOptions;
  LJSONObj: TJSONObject;
begin
  LRecord := Default(TPrimitiveTypesRecord);
  LRecord.ABoolean := False;

  LOptions := DefaultMARSJSONSerializationOptions;
  LOptions.IncludeEmptyOrNullValues;
  LOptions.SkipEmptyBooleans := True;

  LJSONObj := TJSONObject.RecordToJSON<TPrimitiveTypesRecord>(LRecord, LOptions);
  try
    Assert.IsNotNull(LJSONObj);

    Assert.IsNull(LJSONObj.FindValue('ABoolean'), 'LRecord.ABoolean is false and should not show up in JSON string');
  finally
    LJSONObj.Free;
  end;

end;

procedure TMARSRecordToJSONTest.SkipEmptyNumbers;
var
  LRecord: TNamedIntegerRecord;
  LOptions: TMARSJSONSerializationOptions;
  LJSONObj: TJSONObject;
begin
  LRecord := TNamedIntegerRecord.Create('The answer', 0);

  LOptions := DefaultMARSJSONSerializationOptions;
  LOptions.IncludeEmptyOrNullValues;
  LOptions.SkipEmptyNumbers := True;

  LJSONObj := TJSONObject.RecordToJSON<TNamedIntegerRecord>(LRecord, LOptions);
  try
    Assert.IsNotNull(LJSONObj);

    Assert.IsNull(LJSONObj.FindValue('Value'), 'LRecord.Value is zero and should not show up in JSON string');
  finally
    LJSONObj.Free;
  end;

end;

procedure TMARSRecordToJSONTest.SkipEmptyObjects;
var
  LObj: TObject;
  LRecord: TRecordWithObject;
  LOptions: TMARSJSONSerializationOptions;
  LJSONObj: TJSONObject;
begin
  LObj := TObject.Create;
  try
    LRecord := TRecordWithObject.Create('test1', LObj);

    LOptions := DefaultMARSJSONSerializationOptions;
    LOptions.IncludeEmptyOrNullValues;
    LOptions.SkipEmptyObjects := True;

    LJSONObj := TJSONObject.RecordToJSON<TRecordWithObject>(LRecord, LOptions);
    try
      Assert.IsNotNull(LJSONObj);

      Assert.IsNull(LJSONObj.FindValue('Instance'), 'LRecord.Instance is an empty object and should not show up in JSON string');
    finally
      LJSONObj.Free;
    end;
  finally
    LObj.Free;
  end;

end;

procedure TMARSRecordToJSONTest.SkipEmptyStrings;
var
  LRecord: TNamedIntegerRecord;
  LOptions: TMARSJSONSerializationOptions;
  LJSONObj: TJSONObject;
begin
  LRecord := TNamedIntegerRecord.Create('', 42);

  LOptions := DefaultMARSJSONSerializationOptions;
  LOptions.IncludeEmptyOrNullValues;
  LOptions.SkipEmptyStrings := True;

  LJSONObj := TJSONObject.RecordToJSON<TNamedIntegerRecord>(LRecord, LOptions);
  try
    Assert.IsNotNull(LJSONObj);

    Assert.IsNull(LJSONObj.FindValue('Name'), 'LRecord.Name is empty and should not show up in JSON string');
  finally
    LJSONObj.Free;
  end;

end;

procedure TMARSRecordToJSONTest.SkipNullValues;
var
  LObj: TObject;
  LRecord: TRecordWithObject;
  LOptions: TMARSJSONSerializationOptions;
  LJSONObj: TJSONObject;
begin
  LObj := nil;
  LRecord := TRecordWithObject.Create('test1', LObj);

  LOptions := DefaultMARSJSONSerializationOptions;
  LOptions.IncludeEmptyOrNullValues;
  LOptions.SkipNullValues := True;

  LJSONObj := TJSONObject.RecordToJSON<TRecordWithObject>(LRecord, LOptions);
  try
    Assert.IsNotNull(LJSONObj);

    Assert.IsNull(LJSONObj.FindValue('Instance'), 'LRecord.Instance is nil and should not show up in JSON string');
  finally
    LJSONObj.Free;
  end;

end;

procedure TMARSRecordToJSONTest.Variants;
var
  LJSONObj: TJSONObject;
  LRecord: TVariantsRecord;
begin
  LRecord.Value1 := 'The answer';
  LRecord.Value2 := 42;
  LRecord.Value3 := 3.14;
  LRecord.Value4 := True;
  LRecord.Value5 := Null;

  LJSONObj := TJSONObject.RecordToJSON<TVariantsRecord>(LRecord);
  try
    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual(VarToStr(LRecord.Value1), LJSONObj.ReadStringValue('Value1'));
    Assert.AreEqual(42, LJSONObj.ReadIntegerValue('Value2'));
    Assert.IsTrue(SameValue(3.14, LJSONObj.ReadDoubleValue('Value3')));
    Assert.AreEqual(True, LJSONObj.ReadBoolValue('Value4'));
  finally
    LJSONObj.Free;
  end;

end;

{ TMARSCoreUtilsTest }

type
  // a time zone as America/Santiago: UTC-4, daylight saving time (UTC-3) from 2026-09-06 00:00,
  // so 00:00-01:00 of that day does not exist
  TGapTimeZone = class(TTimeZone)
  protected
    procedure DoGetOffsetsAndType(const ADateTime: TDateTime; out AOffset, ADstSave: Int64;
      out AType: TLocalTimeType); override;
    function DoGetDisplayName(const ADateTime: TDateTime; const ForceDaylight: Boolean): string; override;
    function DoGetID: string; override;
  end;

procedure TGapTimeZone.DoGetOffsetsAndType(const ADateTime: TDateTime; out AOffset, ADstSave: Int64;
  out AType: TLocalTimeType);
begin
  AOffset := -4 * SecsPerHour;
  ADstSave := SecsPerHour;
  if ADateTime < EncodeDate(2026, 9, 6) then
    AType := lttStandard
  else if ADateTime < EncodeDateTime(2026, 9, 6, 1, 0, 0, 0) then
    AType := lttInvalid
  else
    AType := lttDaylight;
end;

function TGapTimeZone.DoGetDisplayName(const ADateTime: TDateTime; const ForceDaylight: Boolean): string;
begin
  Result := 'Gap';
end;

function TGapTimeZone.DoGetID: string;
begin
  Result := 'Gap';
end;

procedure TMARSCoreUtilsTest.DateInDaylightSavingGap;
var
  LZone: TTimeZone;
var
  LDate: TDateTime;
begin
  LZone := TGapTimeZone.Create;
  try
    // the RTL cannot give an offset to a time that does not exist
    Assert.WillRaise(procedure begin LZone.GetUtcOffset(EncodeDate(2026, 9, 6)); end, System.DateUtils.ELocalTimeInvalid);

    // the offset before the change
    Assert.AreEqual('2026-09-06T00:00:00.000-04:00', MARSDateToISO8601(EncodeDate(2026, 9, 6), False, LZone));
    Assert.AreEqual('2026-09-06T00:30:00.000-04:00',
      MARSDateToISO8601(EncodeDateTime(2026, 9, 6, 0, 30, 0, 0), False, LZone));
    // the times around it, as the RTL writes them
    Assert.AreEqual('2026-09-05T00:00:00.000-04:00', MARSDateToISO8601(EncodeDate(2026, 9, 5), False, LZone));
    Assert.AreEqual('2026-09-06T01:00:00.000-03:00',
      MARSDateToISO8601(EncodeDateTime(2026, 9, 6, 1, 0, 0, 0), False, LZone));
    Assert.AreEqual('2026-09-06T00:00:00.000Z', MARSDateToISO8601(EncodeDate(2026, 9, 6), True, LZone));
  finally
    LZone.Free;
  end;

  // the local time zone: as the RTL
  for LDate in [EncodeDate(2026, 1, 15), EncodeDateTime(2026, 7, 15, 13, 45, 10, 500)] do
    Assert.AreEqual(DateToISO8601(LDate, False), MARSDateToISO8601(LDate, False));
end;

procedure TMARSCoreUtilsTest.GuessTValueFromStr;
var
  LValue: TValue;
begin
  LValue := GuessTValueFromString('');
  Assert.IsTrue(LValue.IsEmpty, 'Empty string = Empty value');
  Assert.IsTrue(LValue.Kind = tkUnknown, 'Kind = tkUnknown');

  LValue := GuessTValueFromString('Andrea');
  Assert.AreEqual('Andrea', LValue.AsString, 'String value');
  Assert.IsTrue(LValue.Kind = tkUString, 'Kind = tkUString');

  LValue := GuessTValueFromString('123');
  Assert.AreEqual(123, LValue.AsInteger, 'Integer value');
  Assert.IsTrue(LValue.Kind = tkInteger, 'Kind = tkInteger');

  LValue := GuessTValueFromString('123000000000');
  Assert.AreEqual(123000000000, LValue.AsInt64, 'Int64 value');
  Assert.IsTrue(LValue.Kind = tkInt64, 'Kind = tkInt64');

  LValue := GuessTValueFromString(FloatToStr(123.5));
  Assert.AreEqual(123.5, LValue.AsExtended, 'Decimal value');
  Assert.IsTrue(LValue.Kind = tkFloat, 'Kind = tkFloat');

  LValue := GuessTValueFromString('true');
  Assert.AreEqual(true, LValue.AsBoolean, 'Boolean true value');
  Assert.IsTrue(LValue.Kind in [tkEnumeration{$IFDEF FPC}, tkBool{$ENDIF}], 'Kind = tkEnumeration');

  LValue := GuessTValueFromString('false');
  Assert.AreEqual(false, LValue.AsBoolean, 'Boolean false value');
  Assert.IsTrue(LValue.Kind in [tkEnumeration{$IFDEF FPC}, tkBool{$ENDIF}], 'Kind = tkEnumeration');

  LValue := GuessTValueFromString(DateToJSON(EncodeDate(1982, 5, 24)));
  Assert.AreEqual(EncodeDate(1982, 5, 24), TDateTime(LValue.AsExtended), 'Date value');
  Assert.IsTrue(LValue.Kind = tkFloat, 'Kind = tkFloat');

  LValue := GuessTValueFromString('1982-05-24');
  Assert.AreEqual(EncodeDate(1982, 5, 24), DateOf(TDateTime(LValue.AsExtended)), 'Date ISO8601 value');
  Assert.IsTrue(LValue.Kind = tkFloat, 'Kind = tkFloat');

  LValue := GuessTValueFromString('D32DCA14-1B26-43C2-94E4');
  Assert.AreEqual('D32DCA14-1B26-43C2-94E4', LValue.AsString, 'String with dashes value');
  Assert.IsTrue(LValue.Kind = tkUString, 'Kind = tkUString');
end;

{$IF DEFINED(MARS_FIREDAC) or DEFINED(FPC)}
{ TMARSRecordFromDataSetTest }

{$IFDEF FPC}
type
  TFDMemTable = TBufDataset;
{$ENDIF}

procedure TMARSRecordFromDataSetTest.Basic;
type
  TMyRecord = record
    MyString: string;
    MyInteger: Integer;
    MyBoolean: Boolean;
    MyFloat: Double;
    MyBCD: Currency;
    MyDateTime: TDateTime;
    MyDate: TDate;
    MyTime: TTime;
  end;
var
  LDataSet: TFDMemTable;
  LRecord: TMyRecord;
begin
  LDataSet := TFDMemTable.Create(nil);
  try
    LDataSet.FieldDefs.Add('MyString', ftString, 100);
    LDataSet.FieldDefs.Add('MyInteger', ftInteger);
    LDataSet.FieldDefs.Add('MyBoolean', ftBoolean);
    LDataSet.FieldDefs.Add('MyFloat', ftFloat);
    LDataSet.FieldDefs.Add('MyBCD', ftBCD);
    LDataSet.FieldDefs.Add('MyDateTime', ftDateTime);
    LDataSet.FieldDefs.Add('MyDate', ftDate);
    LDataSet.FieldDefs.Add('MyTime', ftTime);
    LDataSet.CreateDataSet;
    LDataSet.Active := True;

    // all values set
    LDataSet.AppendRecord(['Andrea Magni', 123, True, 3.14, 7.75
      , EncodeDate(1982, 05, 24) + EncodeTime(13, 00, 0, 0)
      , EncodeDate(1982, 05, 24)
      , EncodeTime(13, 00, 0, 0)]);
    TRecord<TMyRecord>.FromDataSet(LRecord, LDataSet);

    Assert.AreEqual(LRecord.MyString, LDataSet.FieldByName('MyString').AsString);
    Assert.AreEqual(LRecord.MyInteger, LDataSet.FieldByName('MyInteger').AsInteger);
    Assert.AreEqual(LRecord.MyBoolean, LDataSet.FieldByName('MyBoolean').AsBoolean);
    Assert.AreEqual(LRecord.MyFloat, LDataSet.FieldByName('MyFloat').AsFloat);
    Assert.AreEqual(LRecord.MyBCD, LDataSet.FieldByName('MyBCD').AsCurrency);
    Assert.AreEqual(LRecord.MyDateTime, LDataSet.FieldByName('MyDateTime').AsDateTime);
    Assert.AreEqual(LRecord.MyDate, LDataSet.FieldByName('MyDate').AsDateTime);
    Assert.AreEqual(LRecord.MyTime, LDataSet.FieldByName('MyTime').AsDateTime);

    // some values missing
    LDataSet.AppendRecord(['Andrea Magni', nil, True, 3.14, 7.75, nil]);
    TRecord<TMyRecord>.FromDataSet(LRecord, LDataSet);

    Assert.AreEqual(LRecord.MyString, LDataSet.FieldByName('MyString').AsString);
    Assert.AreEqual(LRecord.MyInteger, LDataSet.FieldByName('MyInteger').AsInteger);
    Assert.AreEqual(LRecord.MyBoolean, LDataSet.FieldByName('MyBoolean').AsBoolean);
    Assert.AreEqual(LRecord.MyFloat, LDataSet.FieldByName('MyFloat').AsFloat);
    Assert.AreEqual(LRecord.MyBCD, LDataSet.FieldByName('MyBCD').AsCurrency);
    Assert.AreEqual(LRecord.MyDateTime, LDataSet.FieldByName('MyDateTime').AsDateTime);
    Assert.AreEqual(LRecord.MyDate, LDataSet.FieldByName('MyDate').AsDateTime);
    Assert.AreEqual(LRecord.MyTime, LDataSet.FieldByName('MyTime').AsDateTime);

  finally
    LDataSet.Free;
  end;
end;
{$ENDIF}

{ TMARSJSONToRecordTest }

type
  TEnumColor = (Red, Green);
  TEnumRecord = record
    Color: TEnumColor;
    Flag: Boolean;
  end;

function ReadEnumRecord(const AJSON: string): TEnumRecord;
var
  LJSON: TJSONObject;
begin
  LJSON := TJSONObject.ParseJSONValue(AJSON) as TJSONObject;
  try
    Result := LJSON.ToRecord<TEnumRecord>;
  finally
    LJSON.Free;
  end;
end;

procedure TMARSJSONToRecordTest.UnknownEnumNameRaises;
begin
  Assert.AreEqual(Ord(Green), Ord(ReadEnumRecord('{"Color": "green", "Flag": "true"}').Color));
  Assert.IsTrue(ReadEnumRecord('{"Color": "green", "Flag": "true"}').Flag);
  Assert.WillRaise(procedure begin ReadEnumRecord('{"Color": "Blue"}'); end, Exception);
  Assert.WillRaise(procedure begin ReadEnumRecord('{"Flag": "maybe"}'); end, Exception);
end;

type
  TUnsignedRecord = record
    C: Cardinal;
    U: UInt64;
    W: Word;
    B: Byte;
  end;

procedure TMARSJSONToRecordTest.UnsignedIntegers;
var
  LRecord, LRead: TUnsignedRecord;
  LJSON: TJSONObject;
begin
  LRecord.C := 4000000000;
  LRecord.U := 18000000000000000000;
  LRecord.W := 65535;
  LRecord.B := 255;
  LJSON := TJSONObject.RecordToJSON<TUnsignedRecord>(LRecord);
  try
    Assert.AreEqual('{"C":4000000000,"U":18000000000000000000,"W":65535,"B":255}', LJSON.ToJSON);
    LRead := LJSON.ToRecord<TUnsignedRecord>;
    Assert.AreEqual(LRecord.C, LRead.C);
    Assert.AreEqual(LRecord.U, LRead.U);
    Assert.AreEqual(LRecord.W, LRead.W);
    Assert.AreEqual(LRecord.B, LRead.B);
  finally
    LJSON.Free;
  end;
end;

type
  TDatedChild = class
  public
    At: TDateTime;
  end;

  TDatedParent = record
    At: TDateTime;
    Child: TDatedChild;
  end;

procedure TMARSJSONToRecordTest.NestedObjectsFollowTheOptions;
var
  LJSON: TJSONObject;
  LOptions: TMARSJSONSerializationOptions;
  LParent: TDatedParent;
  LIsUTC: Boolean;
begin
  LJSON := TJSONObject.ParseJSONValue(
    '{"At": "2026-07-15T10:00:00.000Z", "Child": {"At": "2026-07-15T10:00:00.000Z"}}') as TJSONObject;
  try
    // whatever the default is on this machine: the two dates are read the same way
    for LIsUTC in [False, True] do
    begin
      LOptions := DefaultMARSJSONSerializationOptions;
      LOptions.DateIsUTC := LIsUTC;
      LParent := LJSON.ToRecord<TDatedParent>(LOptions);
      try
        Assert.IsNotNull(LParent.Child);
        Assert.AreEqual(LParent.At, LParent.Child.At, 'DateIsUTC ' + BoolToStr(LIsUTC, True));
      finally
        LParent.Child.Free;
      end;
    end;
  finally
    LJSON.Free;
  end;
end;

procedure TMARSJSONToRecordTest.Basic;
var
  LJSONObj: TJSONObject;
  LRecord: TPrimitiveTypesRecord;
  LJSONData: string;
begin
  LJSONData :=
      '{'
    + ' "AString": "Andrea", "ABoolean": true, "AInteger": 123,'
    + ' "AFloat": 1234.56789, "ACurrency": 7.75, '
    + ' "ADate": "1982-05-24T00:00:00.000+02:00", "AChar": "C"'
    + '}';
  LJSONObj := TJSONObject.ParseJSONValue(LJSONData) as TJSONObject;
  try
    LRecord := LJSONObj.ToRecord<TPrimitiveTypesRecord>();

    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual(LRecord.AString, LJSONObj.ReadStringValue('AString'));
    Assert.AreEqual(LRecord.ABoolean, LJSONObj.ReadBoolValue('ABoolean'));
    Assert.AreEqual(LRecord.AInteger, LJSONObj.ReadIntegerValue('AInteger'));
    Assert.AreEqual(LRecord.AFloat, LJSONObj.ReadDoubleValue('AFloat'));
    Assert.IsTrue(LRecord.ACurrency = LJSONObj.ReadDoubleValue('ACurrency'), 'Currency');
    Assert.IsTrue(LRecord.ADate = LJSONObj.ReadDateTimeValue('ADate'), 'Date');
  finally
    LJSONObj.Free;
  end;

end;

procedure TMARSJSONToRecordTest.ClassMembersGetDistinctInstances;
var
  LJSONObj: TJSONObject;
var
  LTwo: TRecordWithTwoObjects;
  LMixed: TRecordWithMixedObjects;
  LMixedKinds: TRecordWithPrimitiveThenObject;
  LThree: TRecordWithThreeObjects;
begin
  // two members of the same class: used to share one instance (the second's data, double free)
  LJSONObj := TJSONObject.ParseJSONValue('{"A":{"Name":"first"},"B":{"Name":"second"}}') as TJSONObject;
  try
    LTwo := LJSONObj.ToRecord<TRecordWithTwoObjects>();
    try
      Assert.IsNotNull(LTwo.A, 'A');
      Assert.IsNotNull(LTwo.B, 'B');
      Assert.IsFalse(LTwo.A = LTwo.B, 'A and B must be distinct instances');
      Assert.AreEqual('first', LTwo.A.Name);
      Assert.AreEqual('second', LTwo.B.Name);
    finally
      if LTwo.B <> LTwo.A then
        LTwo.B.Free;
      LTwo.A.Free;
    end;
  finally
    LJSONObj.Free;
  end;

  // members of different classes: used to raise EInvalidCast
  LJSONObj := TJSONObject.ParseJSONValue('{"A":{"Name":"first"},"B":{"Code":7,"Tag":"t"}}') as TJSONObject;
  try
    LMixed := LJSONObj.ToRecord<TRecordWithMixedObjects>();
    try
      Assert.IsNotNull(LMixed.A, 'A');
      Assert.IsNotNull(LMixed.B, 'B');
      Assert.AreEqual('first', LMixed.A.Name);
      Assert.AreEqual(7, LMixed.B.Code);
      Assert.AreEqual('t', LMixed.B.Tag);
    finally
      LMixed.B.Free;
      LMixed.A.Free;
    end;
  finally
    LJSONObj.Free;
  end;

  // a primitive member before a class member: used to raise EInvalidCast
  LJSONObj := TJSONObject.ParseJSONValue('{"Id":5,"Item":{"Name":"x"}}') as TJSONObject;
  try
    LMixedKinds := LJSONObj.ToRecord<TRecordWithPrimitiveThenObject>();
    try
      Assert.AreEqual(5, LMixedKinds.Id);
      Assert.IsNotNull(LMixedKinds.Item, 'Item');
      Assert.AreEqual('x', LMixedKinds.Item.Name);
    finally
      LMixedKinds.Item.Free;
    end;
  finally
    LJSONObj.Free;
  end;

  // a member missing from the JSON stays nil and must not leak the previous instance into the next
  LJSONObj := TJSONObject.ParseJSONValue('{"A":{"Name":"first"},"C":{"Name":"third"}}') as TJSONObject;
  try
    LThree := LJSONObj.ToRecord<TRecordWithThreeObjects>();
    try
      Assert.IsNotNull(LThree.A, 'A');
      Assert.IsNull(LThree.B, 'B is not in the JSON');
      Assert.IsNotNull(LThree.C, 'C');
      Assert.IsFalse(LThree.A = LThree.C, 'A and C must be distinct instances');
      Assert.AreEqual('first', LThree.A.Name);
      Assert.AreEqual('third', LThree.C.Name);
    finally
      if LThree.C <> LThree.A then
        LThree.C.Free;
      LThree.A.Free;
    end;
  finally
    LJSONObj.Free;
  end;
end;

procedure TMARSJSONToRecordTest.FilterProc;
var
  LJSONObj: TJSONObject;
  LRecord: TRecordFromCustomJSON;
  LJSONData: string;
begin
  LJSONData := '{ "Date": "Andrea''s birthday" }';
  LJSONObj := TJSONObject.ParseJSONValue(LJSONData) as TJSONObject;
  try
    LRecord := LJSONObj.ToRecord<TRecordFromCustomJSON>();

    Assert.IsNotNull(LJSONObj);
    Assert.AreEqual(LRecord.Date, EncodeDate(1982, 05, 24));
  finally
    LJSONObj.Free;
  end;

end;

procedure TMARSJSONToRecordTest.Variants;
var
  LJSONObj: TJSONObject;
  LRecord: TVariantsRecord;
  LJSONData: string;
begin
  LJSONData :=
      '{'
    + ' "Value1": "Andrea", "Value2": true, "Value3": 123,'
    + ' "Value4": 1234.56789, "Value5": 7.75, '
    + ' "Value6": "1982-05-24T00:00:00.000+02:00", "Value7": "C"'
    + '}';
  LJSONObj := TJSONObject.ParseJSONValue(LJSONData) as TJSONObject;
  try
    LRecord := LJSONObj.ToRecord<TVariantsRecord>();

    Assert.IsNotNull(LJSONObj);
    Assert.IsTrue(LRecord.Value1 = 'Andrea', 'string');
    Assert.IsTrue(LRecord.Value2 = true, 'Boolean');
    Assert.IsTrue(LRecord.Value3 = 123, 'Integer');
    Assert.IsTrue(SameValue(LRecord.Value4, 1234.56789), 'Float');
    Assert.IsTrue(LRecord.Value5 = 7.75, 'Currency');
  //   Assert.IsTrue(DateOf(LRecord.Value6) = EncodeDate(1982, 05, 24));
  finally
    LJSONObj.Free;
  end;


end;

{ TMARSObjectToJSONTest }

procedure TMARSObjectToJSONTest.ArrayOfObjectToJSON;
var
  LPerson: TPerson;
  LArray: TArray<TPerson>;
  LJSON: TJSONArray;
begin
  LArray := [
    TPerson.Create('Andrea', 'Magni')
  , TPerson.Create('Marco', 'Cant' + #$00F9)
  , TPerson.Create('Bob', 'Swart')
  , TPerson.Create('Ray', 'Konopka')
  , TPerson.Create('Cary', 'Jensen')
  , TPerson.Create('Bruno', 'Fierens')
  ];
  try
    LJSON := TJSONArray.ArrayOfObjectToJSON<TPerson>(LArray);
    try
      Assert.IsNotNull(LJSON);
      Assert.AreEqual<Integer>(Length(LArray), LJSON.Count);
    finally
      LJSON.Free;
    end;
  finally
    for LPerson in LArray do
      LPerson.Free;
    LArray := [];
  end;
end;

procedure TMARSObjectToJSONTest.OrderOfProperties;
var
  LObj: TObjectWithProperties;
  LSerializationOptions: TMARSJSONSerializationOptions;
  LJSON: TJSONObject;
begin
  LObj := TObjectWithProperties.Create;
  try
    LObj.Prop1 := 'value 1';
    LObj.Prop2 := 'value 2';
    LObj.Prop3 := 'value 3';

    LSerializationOptions := DefaultMARSJSONSerializationOptions;
    LSerializationOptions.IncludeEmptyOrNullValues;

    LJSON := TJSONObject.ObjectToJSON(LObj, LSerializationOptions);
    try
      Log(LJSON.ToJSON);
      Assert.IsTrue(LJSON.Pairs[0].JsonString.Value = 'Prop1');
      Assert.IsTrue(LJSON.Pairs[1].JsonString.Value = 'Prop2');
      Assert.IsTrue(LJSON.Pairs[2].JsonString.Value = 'Prop3');
    finally
      LJSON.Free;
    end;
  finally
    LObj.Free;
  end;
end;

procedure TMARSObjectToJSONTest.TList_string_Obj;
var
  LAndrea: TPerson;
  LMarco: TPerson;
  LBob: TPerson;
  LRay: TPerson;
  LList: TList<TPair<string,TObject>>;
  LSerializationOptions: TMARSJSONSerializationOptions;
  LJSON: TJSONObject;
begin
  LAndrea := TPerson.Create('Andrea', 'Magni');
  LMarco := TPerson.Create('Marco', 'Cant' + #$00F9);
  LBob := TPerson.Create('Bob', 'Swart');
  LRay := TPerson.Create('Ray', 'Konopka');

  LList := TList<TPair<string,TObject>>.Create;
  try

    LList.Add(TPair<string,TObject>.Create('Andrea', LAndrea));
    LList.Add(TPair<string,TObject>.Create('Marco', LMarco));
    LList.Add(TPair<string,TObject>.Create('Bob', LBob));
    LList.Add(TPair<string,TObject>.Create('Ray', LRay));

    LSerializationOptions := DefaultMARSJSONSerializationOptions;
    LSerializationOptions.IncludeEmptyOrNullValues;

    LJSON := TJSONObject.ObjectToJSON(LList, LSerializationOptions);
//    LJSON := TJSONObject.ListOfPairOfStringAndTToJSON(LList, LSerializationOptions);
    try

      Assert.AreEqual('Andrea', LJSON.Pairs[0].JsonString.Value);
      Assert.AreEqual('Marco', LJSON.Pairs[1].JsonString.Value);
      Assert.AreEqual('Ray', LJSON.Pairs[3].JsonString.Value);
    finally
      LJSON.Free;
    end;
  finally
    LList.Free;
    LAndrea.Free;
    LMarco.Free;
    LBob.Free;
    LRay.Free;
  end;
end;

{ TMARSJSONToObjectTest }

procedure TMARSJSONToObjectTest.MissingKeysKeepCurrentValues;
var
  LJSONObj: TJSONObject;
var
  LOwner: TOwnerWithDefaults;
begin
  // used to: Detail nil-ed without Free (leak), Enabled False, Retries 0
  LJSONObj := TJSONObject.ParseJSONValue('{"Name":"x"}') as TJSONObject;
  try
    LOwner := TJSONObject.JSONToObject<TOwnerWithDefaults>(LJSONObj);
    try
      Assert.AreEqual('x', LOwner.Name);
      Assert.IsNotNull(LOwner.Detail, 'sub-object created by the constructor must survive');
      Assert.AreEqual('from constructor', LOwner.Detail.Name);
      Assert.IsTrue(LOwner.Enabled, 'constructor default must survive');
      Assert.AreEqual(3, LOwner.Retries, 'constructor default must survive');
    finally
      LOwner.Free;
    end;
  finally
    LJSONObj.Free;
  end;
end;

procedure TMARSJSONToObjectTest.MissingKeysKeepValuesOnExistingInstance;
var
  LJSONObj: TJSONObject;
var
  LOwner: TOwnerWithDefaults;
  LDetail: TTag;
begin
  // filling an existing instance is a merge: only the keys present are applied
  LJSONObj := TJSONObject.ParseJSONValue('{"Retries":9}') as TJSONObject;
  try
    LOwner := TOwnerWithDefaults.Create;
    try
      LOwner.Name := 'before';
      LDetail := LOwner.Detail;

      LJSONObj.ToObject<TOwnerWithDefaults>(LOwner);

      Assert.AreEqual(9, LOwner.Retries);
      Assert.AreEqual('before', LOwner.Name, 'a key not in the JSON must not wipe the value');
      Assert.IsTrue(LOwner.Enabled);
      Assert.IsTrue(LOwner.Detail = LDetail, 'same sub-object instance');
    finally
      LOwner.Free;
    end;
  finally
    LJSONObj.Free;
  end;
end;

procedure TMARSJSONToObjectTest.PresentNestedObjectIsFilledInPlace;
var
  LJSONObj: TJSONObject;
var
  LOwner: TOwnerWithDefaults;
  LDetail: TTag;
begin
  LJSONObj := TJSONObject.ParseJSONValue('{"Detail":{"Name":"sent"}}') as TJSONObject;
  try
    LOwner := TOwnerWithDefaults.Create;
    try
      LDetail := LOwner.Detail;

      LJSONObj.ToObject<TOwnerWithDefaults>(LOwner);

      Assert.IsTrue(LOwner.Detail = LDetail, 'the existing instance is filled, not replaced');
      Assert.AreEqual('sent', LOwner.Detail.Name);
    finally
      LOwner.Free;
    end;
  finally
    LJSONObj.Free;
  end;
end;

procedure TMARSJSONToObjectTest.ObjectListIsCreated;
var
  LJSONObj: TJSONObject;
var
  LTagged: TTagged;
begin
  LJSONObj := TJSONObject.ParseJSONValue('{"Name":"x","Tags":[{"Name":"a"},{"Name":"b"}]}') as TJSONObject;
  try
    LTagged := TJSONObject.JSONToObject<TTagged>(LJSONObj);
    try
      Assert.IsNotNull(LTagged.Tags, 'a new list');
      Assert.IsTrue(LTagged.Tags.OwnsObjects, 'owning its objects');
      Assert.AreEqual<Integer>(2, LTagged.Tags.Count);
      Assert.AreEqual('a', LTagged.Tags[0].Name);
      Assert.AreEqual('b', LTagged.Tags[1].Name);
    finally
      LTagged.Free;
    end;

    // an empty array: an empty list; null: none
    LJSONObj.Free;
    LJSONObj := TJSONObject.ParseJSONValue('{"Tags":[]}') as TJSONObject;
    LTagged := TJSONObject.JSONToObject<TTagged>(LJSONObj);
    try
      Assert.IsNotNull(LTagged.Tags);
      Assert.AreEqual<Integer>(0, LTagged.Tags.Count);
    finally
      LTagged.Free;
    end;
  finally
    LJSONObj.Free;
  end;
end;

procedure TMARSJSONToObjectTest.ObjectListIsFilledInPlace;
var
  LJSONObj: TJSONObject;
var
  LTagged: TTaggedWithList;
  LList: TObjectList<TTag>;
  LOld: TTag;
begin
  LJSONObj := TJSONObject.ParseJSONValue('{"Tags":[{"Name":"new"}]}') as TJSONObject;
  try
    LTagged := TTaggedWithList.Create;
    try
      LList := LTagged.Tags;
      LOld := TTag.Create;
      LOld.Name := 'old';
      LTagged.Tags.Add(LOld);

      LJSONObj.ToObject<TTaggedWithList>(LTagged);

      Assert.IsTrue(LTagged.Tags = LList, 'the list of the constructor, not a new one');
      Assert.AreEqual<Integer>(1, LTagged.Tags.Count, 'emptied, then filled');
      Assert.AreEqual('new', LTagged.Tags[0].Name);
    finally
      LTagged.Free;
    end;
  finally
    LJSONObj.Free;
  end;
end;

procedure TMARSJSONToObjectTest.ObjectListRoundTrip;
var
  LJSONObj, LWritten: TJSONObject;
var
  LTagged: TTaggedWithList;
begin
  LJSONObj := TJSONObject.ParseJSONValue('{"Name":"x","Tags":[{"Name":"a"},{"Name":"b"}]}') as TJSONObject;
  try
    LTagged := TJSONObject.JSONToObject<TTaggedWithList>(LJSONObj);
    try
      LWritten := TJSONObject.ObjectToJSON(LTagged);
      try
        Assert.AreEqual('[{"Name":"a"},{"Name":"b"}]', LWritten.GetValue('Tags').ToJSON);
        Assert.AreEqual('x', LWritten.GetValue<string>('Name'));
      finally
        LWritten.Free;
      end;
    finally
      LTagged.Free;
    end;
  finally
    LJSONObj.Free;
  end;
end;

procedure TMARSCoreTest.ZipAndUnzip;
const
  // gzip.compress(b'MARS gzip test, MARS gzip test', mtime=0) of Python
  PYTHON_GZIP: array[0..38] of Byte = (31, 139, 8, 0, 0, 0, 0, 0, 2, 255, 243, 117, 12, 10, 86, 72, 175, 202,
    44, 80, 40, 73, 45, 46, 209, 81, 240, 69, 225, 3, 0, 217, 166, 234, 220, 30, 0, 0, 0);
  WINDOW_BITS: array[0..2] of Integer = (15, -15, 15 + 16); // zlib, raw, gzip (not a set: -15)
var
  LSource, LZipped, LUnzipped: TBytesStream;
  LWindowBits: Integer;
  LText: string;
begin
  LText := DupeString('MARS zip test ', 100);
  for LWindowBits in WINDOW_BITS do
  begin
    LSource := TBytesStream.Create(TEncoding.UTF8.GetBytes(LText));
    LZipped := TBytesStream.Create;
    LUnzipped := TBytesStream.Create;
    try
      ZipStream(LSource, LZipped, LWindowBits);
      Assert.IsTrue(LZipped.Size < LSource.Size, 'compressed');
      if LWindowBits > 15 then
        Assert.AreEqual($8B1F, Integer(PWord(LZipped.Memory)^), 'the gzip magic');
      UnzipStream(LZipped, LUnzipped, LWindowBits);
      Assert.AreEqual(LText, TEncoding.UTF8.GetString(LUnzipped.Bytes, 0, LUnzipped.Size), LWindowBits.ToString);
    finally
      LUnzipped.Free;
      LZipped.Free;
      LSource.Free;
    end;
  end;

  // gzip of another implementation
  LZipped := TBytesStream.Create;
  LUnzipped := TBytesStream.Create;
  try
    LZipped.WriteBuffer(PYTHON_GZIP, SizeOf(PYTHON_GZIP));
    UnzipStream(LZipped, LUnzipped, 15 + 16);
    Assert.AreEqual('MARS gzip test, MARS gzip test', TEncoding.UTF8.GetString(LUnzipped.Bytes, 0, LUnzipped.Size));
  finally
    LUnzipped.Free;
    LZipped.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSCoreTest);
  TDUnitX.RegisterTestFixture(TMARSCoreUtilsTest);
  TDUnitX.RegisterTestFixture(TMARSRecordToJSONTest);
  TDUnitX.RegisterTestFixture(TMARSRawJSONTest);
  TDUnitX.RegisterTestFixture(TMARSJSONToRecordTest);
  {$IF DEFINED(MARS_FIREDAC) or DEFINED(FPC)}TDUnitX.RegisterTestFixture(TMARSRecordFromDataSetTest);{$ENDIF}
  TDUnitX.RegisterTestFixture(TMARSObjectToJSONTest);
  TDUnitX.RegisterTestFixture(TMARSJSONToObjectTest);

end.
