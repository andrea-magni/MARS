unit Tests.MARSParameters;

interface

uses
  Classes, SysUtils, Rtti, Types, TypInfo
, DUnitX.TestFramework
, MARS.Utils.Parameters
, MARS.Utils.Parameters.IniFile
, MARS.Utils.Parameters.JSON
;

type
  [TestFixture('MARSParameters')]
  TMARSParametersFixture = class
  private
  protected
  public
    [ Test

    , TestCase('String'
      , '''
        {
          "Value": "string"
        }
        |Value|string
        ''', '|')

    , TestCase('StringNumeric'
      , '''
        {
          "Value": "123"
        }
        |Value|string
        ''', '|')

    , TestCase('Integer'
      , '''
        {
          "Value": 123
        }
        |Value|Integer
        ''', '|')

//    , TestCase('Int64'
//      , '''
//        {
//          "Value": 12345678901234567890
//        }
//        |Value|Integer
//        ''', '|')

    , TestCase('Double'
      , '''
        {
          "Value": 123.45
        }
        |Value|Double
        ''', '|')

    , TestCase('Boolean'
      , '''
        {
          "Value": true
        }
        |Value|Boolean
        ''', '|')
    ]
    procedure LoadFromJSON(AJSONString: string; AMemberName: string; AMemberType: string);

    [ Test

    , TestCase('String'
      , '''
        [General]
        Value=string
        |General.Value|string
        ''', '|')

    , TestCase('StringNumeric'
      , '''
        [General]
        Value="123"
        |General.Value|string
        ''', '|')

    , TestCase('Integer'
      , '''
        [General]
        Value=123
        |General.Value|Integer
        ''', '|')

//    , TestCase('Int64'
//      , '''
//        [General]
//        Value=12345678901234567890
//        |General.Value|Int64
//        ''', '|')

    , TestCase('Double'
      , '''
        [General]
        Value=123.45
        |General.Value|Double
        ''', '|')

    , TestCase('Boolean'
      , '''
        [General]
        Value=true
        |General.Value|Boolean
        ''', '|')

    ]
    procedure LoadFromINIFile(AIniFileContent: string; AMemberName: string; AMemberType: string);

    [Test]
    procedure TestTypes;

    [Test]
    procedure CustomLoadFromJSON;
    [Test]
    procedure CustomSaveToJSON;
  end;

  // [Include] section and case insensitive ini parameters
  [TestFixture('MARSParameters Ini')]
  TMARSParametersIniFixture = class
  private
    FFolder: string;
    function WriteIni(const ARelativeFileName, AContent: string): string;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;

    [Test] procedure IncludedFileIsOverridden;
    [Test] procedure NestedIncludes;
    [Test] procedure SeveralIncludesInOrder;
    [Test] procedure CircularIncludeRaises;
    [Test] procedure MissingIncludeRaises;
    [Test] procedure IniIsCaseInsensitive;
    [Test] procedure JSONStaysCaseSensitive;
    [Test] procedure JSONArraysAndObjectsAsText;
    [Test] procedure ApplicationCopyKeepsCaseInsensitivity;
    [Test] procedure IniValuesKeepTheirText;
    [Test] procedure OpenAPIInfoFromNumbersIsText;
    [Test] procedure AsTextIsInvariant;
    [Test] procedure EnvironmentReferences;
    [Test] procedure FileReferences;
  end;

implementation


uses
  IniFiles, IOUtils, StrUtils
{$IFDEF MSWINDOWS}, Winapi.Windows{$ENDIF}
, MARS.Core.Engine, MARS.Core.Engine.Interfaces, MARS.OpenAPI.v3, MARS.OpenAPI.v3.Utils
, MARS.Core.Utils
, System.JSON, MARS.Core.JSON
;

{ TMARSParametersFixture }

procedure TMARSParametersFixture.CustomLoadFromJSON;
begin
 const JSONString =
 '''
   {
        "CO_dataInizio": "20240101",
        "iss": "Abracadabra",
        "CO_dataFine": "22001231",
        "idAzienda": "142",
        "BackOffice": "false",
        "CO_tipoSoggetto": "operatore",
        "duration": 10.0,
        "RE_dataFine": "22001231",
        "idCliente": "232",
        "RE_tipoSoggetto": "operatore",
        "RE_idServizio": 117,
        "exp": 1782056814,
        "iat": 1781192814,
        "Roles": "user",
        "CO_idServizio": 391,
        "RE_dataInizio": "20240101",
        "idUtente": 142,
        "UserName": "aaaaaaaaaa72410BBD7EAE05C72F4bbbbbbbbbb"
    }
 ''';

 TMARSParametersJSONReaderWriter.CustomLoadFunc :=
   function (const AParameters: TMARSParameters; const ASource: TJSONObject; const ASliceName: string): Boolean
   begin
     Result := True; // inhibits default behavior

     for var LPair in ASource do
     begin
        var LName := AParameters.CombineSliceAndParamName(ASliceName, LPair.JsonString.Value);
        var LValue: TValue := TValue.Empty;

        if LName.StartsWith('id') then
          LValue := StrToIntDef(ASource.ReadStringValue(LName, '0'), 0)
        else
          LValue := ASource.ReadValue(LName, TValue.Empty, DefaultMARSJSONSerializationOptions);
        AParameters.Values[LName] := LValue;
     end;
   end;
  try

    var LParameters := TMARSParameters.Create('Test');
    try
      LParameters.LoadFromJSON(JSONString);

      var LInteger1 := LParameters.Values[ 'idCliente' ].AsInteger;
      var LInteger2 := LParameters.Values[ 'idAzienda' ].AsInteger;

      Assert.AreEqual(232, LInteger1, 'idCliente differs');
      Assert.AreEqual(142, LInteger2, 'idAzienda differs');
    finally
      FreeAndNil(LParameters);
    end;
  finally
    TMARSParametersJSONReaderWriter.CustomLoadFunc := nil;
  end;
end;

procedure TMARSParametersFixture.CustomSaveToJSON;
begin
  TMARSParametersJSONReaderWriter.CustomSaveFunc :=
    function (const AParameters: TMARSParameters; const ADestination: TJSONObject): Boolean
    begin
      Result := True; // inhibits default behavior

      for var LPair in AParameters do
      begin
        var LValue := LPair.Value;
        if LValue.IsType<string> then
          LValue := LValue.AsString.ToUpper;

        ADestination.WriteTValue(LPair.Key, LValue)
      end;
    end;
  try

    var LParameters := TMARSParameters.Create('Test');
    try
     LParameters.Values[ 'idCliente' ] := 232;
     LParameters.Values[ 'idAzienda' ] := 142;
     LParameters.Values[ 'myString' ] := 'Andrea';

      var LJSON := LParameters.SaveToJSON;
      try
        Assert.AreEqual(232, LJSON.ReadIntegerValue('idCliente'), 'idCliente differs');
        Assert.AreEqual(142, LJSON.ReadIntegerValue('idAzienda'), 'idAzienda differs');
        Assert.AreEqual('ANDREA', LJSON.ReadStringValue('myString'), False, 'myString differs');
      finally
        FreeAndNil(LJSON);
      end;

    finally
      FreeAndNil(LParameters);
    end;
  finally
    TMARSParametersJSONReaderWriter.CustomSaveFunc := nil;
  end;
end;

procedure TMARSParametersFixture.LoadFromINIFile(AIniFileContent, AMemberName,
  AMemberType: string);
begin
  const LTempIniFileName = TPath.GetTempFileName;

  TFile.WriteAllText(LTempIniFileName, AIniFileContent, TEncoding.UTF8);
  try
    var LParameters := TMARSParameters.Create('Test');
    try
//      TMARSParametersIniFileReaderWriter.Load(LParameters, LTempIniFileName);
      TMARSParametersIniFileReaderWriter.Load(LParameters, LTempIniFileName);

      var LParameterValue := LParameters.ByName(AMemberName);
      Assert.IsFalse(LParameterValue.IsEmpty, 'Parameter value is empty');

      var LContext := TRttiContext.Create;
      var LRttiType := LContext.GetType(LParameterValue.TypeInfo);
      var LRttiTypeName := LRttiType.Name;

      Assert.AreEqual(AMemberType, LRttiTypeName, 'Type differs ' + AMemberName + ' ' + AMemberType);

    finally
      LParameters.Free;
    end;
  finally
    TFIle.Delete(LTempIniFileName);
  end;
end;

procedure TMARSParametersFixture.LoadFromJSON(AJSONString: string; AMemberName: string; AMemberType: string);
begin
  var LJSONObject := TJSONObject.ParseJSONValue(AJSONString) as TJSONObject;
  try
    var LParameters := TMARSParameters.Create('Test');
    try
//      LParameters.LoadFromJSON(LJSONObject);
      TMARSParametersJSONReaderWriter.Load(LParameters, LJSONObject);

      var LParameterValue := LParameters.ByName(AMemberName);
      Assert.IsFalse(LParameterValue.IsEmpty, 'Parameter value is empty');

      var LContext := TRttiContext.Create;
      var LRttiType := LContext.GetType(LParameterValue.TypeInfo);
      var LRttiTypeName := LRttiType.Name;

      Assert.AreEqual(AMemberType, LRttiTypeName, 'Type differs');

    finally
      LParameters.Free;
    end;
  finally
    LJSONObject.Free;
  end;
end;

procedure TMARSParametersFixture.TestTypes;
begin
  var LContext := TRttiContext.Create;

  var LParameters := TMARSParameters.Create('Test');
  try

    LParameters.Values['AString'] := 'theString';
    var LValue := LParameters['AString'];
    var LRttiType := LContext.GetType(LValue.TypeInfo);
    var LRttiTypeName := LRttiType.Name;
    Assert.AreEqual('string', LRttiTypeName, 'Type differs');

    LParameters.Values['AInteger'] := Integer(123);
    LValue := LParameters['AInteger'];
    LRttiType := LContext.GetType(LValue.TypeInfo);
    LRttiTypeName := LRttiType.Name;
    Assert.AreEqual('Integer', LRttiTypeName, 'Type differs');

    LParameters.Values['ADouble'] := Double(123.45);
    LValue := LParameters['ADouble'];
    LRttiType := LContext.GetType(LValue.TypeInfo);
    LRttiTypeName := LRttiType.Name;
    Assert.AreEqual('Double', LRttiTypeName, 'Type differs');

    LParameters.Values['ABoolean'] := True;
    LValue := LParameters['ABoolean'];
    LRttiType := LContext.GetType(LValue.TypeInfo);
    LRttiTypeName := LRttiType.Name;
    Assert.AreEqual('Boolean', LRttiTypeName, 'Type differs');


  finally
    LParameters.Free;
  end;
end;

{ TMARSParametersIniFixture }

procedure TMARSParametersIniFixture.EnvironmentReferences;
begin
  {$IFDEF MSWINDOWS}
  SetEnvironmentVariable('MARS_TEST_324_SECRET', 'process-secret');
  SetEnvironmentVariable('MARS_TEST_324_BOTH', 'process-wins');
  {$ENDIF}
  try
    // the first line holds a variable: WriteIni writes a BOM
    WriteIni('Project\.env', '''
      MARS_TEST_324_DOTENV="from dotenv"
      # a comment
      export MARS_TEST_324_BOTH=dotenv-loses # after the value
      MARS_TEST_324_SINGLE='single quoted'
      ''');
    var LProjectIni := WriteIni('Project\Project.ini', '''
      [Include]
      Base=${MARS_TEST_324_UNSET}
      [DefaultEngine]
      Port=${MARS_TEST_324_UNSET:-8081}
      DefaultApp.JWT.Secret=${MARS_TEST_324_SECRET}
      Unset=${MARS_TEST_324_UNSET}
      Literal=a$${b}
      Mixed=pre-${MARS_TEST_324_SECRET}-post
      FromDotEnv=${MARS_TEST_324_DOTENV}
      Both=${MARS_TEST_324_BOTH}
      Single=${MARS_TEST_324_SINGLE}
      NotClosed=${MARS_TEST_324_SECRET
      [DefaultApp]
      JWT.Issuer=${MARS_TEST_324_UNSET:-issuer}
      ''');

    var LParameters := TMARSParameters.Create('DefaultEngine');
    try
      TMARSParametersIniFileReaderWriter.Load(LParameters, LProjectIni);

      Assert.AreEqual(8081, LParameters.ByName('Port').AsInteger, 'default of an unset variable');
      {$IFDEF MSWINDOWS}
      Assert.AreEqual('process-secret', LParameters.ByName('DefaultApp.JWT.Secret').AsString, 'process variable');
      Assert.AreEqual('pre-process-secret-post', LParameters.ByName('Mixed').AsString, 'inside a text');
      Assert.AreEqual('process-wins', LParameters.ByName('Both').AsString, 'the process wins over .env');
      {$ENDIF}
      Assert.IsFalse(LParameters.ContainsParam('Unset'), 'unset variable, no default: ignored');
      Assert.AreEqual('a${b}', LParameters.ByName('Literal').AsString, '$${ is a literal ${');
      Assert.AreEqual('from dotenv', LParameters.ByName('FromDotEnv').AsString, '.env, double quotes');
      Assert.AreEqual('single quoted', LParameters.ByName('Single').AsString, '.env, single quotes');
      Assert.AreEqual('${MARS_TEST_324_SECRET', LParameters.ByName('NotClosed').AsString, 'not closed: as it is');
      Assert.AreEqual('issuer', LParameters.ByName('DefaultApp.JWT.Issuer').AsString, 'in a slice section');
    finally
      LParameters.Free;
    end;
  finally
    {$IFDEF MSWINDOWS}
    SetEnvironmentVariable('MARS_TEST_324_SECRET', nil);
    SetEnvironmentVariable('MARS_TEST_324_BOTH', nil);
    {$ENDIF}
  end;
end;

procedure TMARSParametersIniFixture.FileReferences;
begin
  TDirectory.CreateDirectory(TPath.Combine(FFolder, 'Project' + PathDelim + 'secrets'));
  TDirectory.CreateDirectory(TPath.Combine(FFolder, 'Absolute'));
  WriteIni('Project\secrets\jwt_secret', 'file-secret' + sLineBreak); // with a BOM, as echo > file adds a line break
  var LAbsolute := WriteIni('Absolute\db_password', 'db-secret');
  var LProjectIni := WriteIni('Project\Project.ini', Format('''
    [DefaultEngine]
    DefaultApp.JWT.Secret=${file:secrets/jwt_secret}
    Password=${file:%s}
    Mixed=user:${file:secrets/jwt_secret}@host
    Missing=${file:secrets/missing}
    MissingDefault=${file:secrets/missing:-fallback}
    ''', [LAbsolute]));

  var LParameters := TMARSParameters.Create('DefaultEngine');
  try
    TMARSParametersIniFileReaderWriter.Load(LParameters, LProjectIni);

    Assert.AreEqual('file-secret', LParameters.ByName('DefaultApp.JWT.Secret').AsString, 'relative path, trimmed');
    Assert.AreEqual('db-secret', LParameters.ByName('Password').AsString, 'absolute path');
    Assert.AreEqual('user:file-secret@host', LParameters.ByName('Mixed').AsString, 'inside a text');
    Assert.IsFalse(LParameters.ContainsParam('Missing'), 'missing file, no default: ignored');
    Assert.AreEqual('fallback', LParameters.ByName('MissingDefault').AsString, 'missing file: the default');
  finally
    LParameters.Free;
  end;
end;

procedure TMARSParametersIniFixture.Setup;
begin
  FFolder := TPath.Combine(TPath.GetTempPath, 'MARSParametersIni-' + TGUID.NewGuid.ToString.Trim(['{', '}'])); // no braces: a } would close a ${file:...}
  TDirectory.CreateDirectory(TPath.Combine(FFolder, 'Project'));
end;

procedure TMARSParametersIniFixture.TearDown;
begin
  if TDirectory.Exists(FFolder) then
    TDirectory.Delete(FFolder, True);
end;

function TMARSParametersIniFixture.WriteIni(const ARelativeFileName, AContent: string): string;
begin
  Result := TPath.Combine(FFolder, ARelativeFileName.Replace('\', PathDelim)); // Windows-style names in the tests
  TFile.WriteAllText(Result, AContent, TEncoding.UTF8);
end;

procedure TMARSParametersIniFixture.IncludedFileIsOverridden;
begin
  WriteIni('BaseConfiguration.ini', '''
    [DefaultEngine]
    Port=8080
    ThreadPoolSize=50
    DefaultApp.JWT.Duration=1
    [DefaultApp]
    JWT.Secret=base-secret
    ''');
  var LProjectIni := WriteIni('Project\Project.ini', '''
    [Include]
    Base=..\BaseConfiguration.ini
    [DefaultEngine]
    Port=9090
    DefaultApp.JWT.Secret=project-secret
    ''');

  var LParameters := TMARSParameters.Create('DefaultEngine');
  try
    TMARSParametersIniFileReaderWriter.Load(LParameters, LProjectIni);

    Assert.AreEqual(9090, LParameters.ByName('Port').AsInteger, 'project wins');
    Assert.AreEqual(50, LParameters.ByName('ThreadPoolSize').AsInteger, 'from the base');
    Assert.AreEqual(1, LParameters.ByName('DefaultApp.JWT.Duration').AsInteger, 'from the base');
    Assert.AreEqual('project-secret', LParameters.ByName('DefaultApp.JWT.Secret').AsString, 'project wins');
    Assert.IsFalse(LParameters.ContainsParam('Include.Base'), '[Include] is not a parameter');
    Assert.AreEqual(4, LParameters.Count);
  finally
    LParameters.Free;
  end;
end;

procedure TMARSParametersIniFixture.NestedIncludes;
begin
  WriteIni('Company.ini', '''
    [DefaultEngine]
    A=company
    B=company
    C=company
    ''');
  WriteIni('BaseConfiguration.ini', '''
    [Include]
    Company=Company.ini
    [DefaultEngine]
    B=base
    C=base
    ''');
  var LProjectIni := WriteIni('Project\Project.ini', '''
    [Include]
    Base=..\BaseConfiguration.ini
    [DefaultEngine]
    C=project
    ''');

  var LParameters := TMARSParameters.Create('DefaultEngine');
  try
    TMARSParametersIniFileReaderWriter.Load(LParameters, LProjectIni);
    Assert.AreEqual('company', LParameters.ByName('A').AsString);
    Assert.AreEqual('base', LParameters.ByName('B').AsString);
    Assert.AreEqual('project', LParameters.ByName('C').AsString);
  finally
    LParameters.Free;
  end;
end;

procedure TMARSParametersIniFixture.SeveralIncludesInOrder;
begin
  WriteIni('First.ini', '''
    [DefaultEngine]
    A=first
    B=first
    ''');
  WriteIni('Second.ini', '''
    [DefaultEngine]
    B=second
    ''');
  var LProjectIni := WriteIni('Project.ini', '''
    [Include]
    One=First.ini
    Two=Second.ini
    ''');

  var LParameters := TMARSParameters.Create('DefaultEngine');
  try
    TMARSParametersIniFileReaderWriter.Load(LParameters, LProjectIni);
    Assert.AreEqual('first', LParameters.ByName('A').AsString);
    Assert.AreEqual('second', LParameters.ByName('B').AsString, 'later include wins');
  finally
    LParameters.Free;
  end;
end;

procedure TMARSParametersIniFixture.CircularIncludeRaises;
begin
  WriteIni('A.ini', '''
    [Include]
    B=B.ini
    ''');
  WriteIni('B.ini', '''
    [Include]
    A=A.ini
    ''');

  var LParameters := TMARSParameters.Create('DefaultEngine');
  try
    var LCall: TTestLocalMethod :=
      procedure
      begin
        TMARSParametersIniFileReaderWriter.Load(LParameters, TPath.Combine(FFolder, 'A.ini'));
      end;
    Assert.WillRaiseWithMessageRegex(LCall, EMARSParametersIniFileException, 'Circular.*A\.ini -> .*B\.ini -> .*A\.ini');
  finally
    LParameters.Free;
  end;
end;

procedure TMARSParametersIniFixture.MissingIncludeRaises;
begin
  var LProjectIni := WriteIni('Project.ini', '''
    [Include]
    Base=NotThere.ini
    ''');

  var LParameters := TMARSParameters.Create('DefaultEngine');
  try
    var LCall: TTestLocalMethod :=
      procedure
      begin
        TMARSParametersIniFileReaderWriter.Load(LParameters, LProjectIni);
      end;
    Assert.WillRaiseWithMessageRegex(LCall, EMARSParametersIniFileException, 'NotThere\.ini');
  finally
    LParameters.Free;
  end;
end;

procedure TMARSParametersIniFixture.IniIsCaseInsensitive;
begin
  WriteIni('BaseConfiguration.ini', '''
    [DefaultEngine]
    Feature.X=base
    [DefaultApp]
    JWT.Secret=base-secret
    ''');
  var LProjectIni := WriteIni('Project.ini', '''
    [include]
    base=BaseConfiguration.ini
    [defaultengine]
    feature.x=project
    [defaultapp]
    jwt.secret=project-secret
    ''');

  var LParameters := TMARSParameters.Create('DefaultEngine');
  try
    TMARSParametersIniFileReaderWriter.Load(LParameters, LProjectIni);

    Assert.AreEqual(2, LParameters.Count, 'no duplicates');
    Assert.AreEqual('project', LParameters.ByName('Feature.X').AsString);
    Assert.AreEqual('project', LParameters.ByName('FEATURE.X').AsString);
    Assert.AreEqual('project-secret', LParameters.ByName('DefaultApp.JWT.Secret').AsString);
    Assert.IsTrue(LParameters.ContainsParam('defaultapp.jwt.secret'));
    Assert.IsTrue(MatchStr('Feature.X', LParameters.ParamNames), 'first spelling kept');

    // set in code, in another case: same parameter
    LParameters.Values['feature.X'] := 'code';
    Assert.AreEqual(2, LParameters.Count);
    Assert.AreEqual('code', LParameters.ByName('Feature.X').AsString);
  finally
    LParameters.Free;
  end;
end;

procedure TMARSParametersIniFixture.JSONArraysAndObjectsAsText;
begin
  // the claims of a token of another issuer: arrays and objects are kept as their JSON text
  var LParameters := TMARSParameters.Create('');
  try
    LParameters.LoadFromJSON('{"sub": "ann", "exp": 1790000000, "aud": ["a", "b"], "realm": {"roles": ["x"]}, "none": null}');

    Assert.AreEqual('ann', LParameters.ByName('sub').AsString);
    Assert.AreEqual(Int64(1790000000), LParameters.ByName('exp').AsInt64);
    Assert.AreEqual('["a","b"]', LParameters.ByName('aud').AsString);
    Assert.AreEqual('{"roles":["x"]}', LParameters.ByName('realm').AsString);
    Assert.IsTrue(LParameters.ByName('none').IsEmpty);
  finally
    LParameters.Free;
  end;
end;

procedure TMARSParametersIniFixture.JSONStaysCaseSensitive;
begin
  var LParameters := TMARSParameters.Create('');
  try
    LParameters.LoadFromJSON('{"Value": "upper", "value": "lower"}');

    Assert.AreEqual(2, LParameters.Count);
    Assert.AreEqual('upper', LParameters.ByName('Value').AsString);
    Assert.AreEqual('lower', LParameters.ByName('value').AsString);
    Assert.IsTrue(LParameters.ByName('VALUE').IsEmpty);
  finally
    LParameters.Free;
  end;
end;

procedure TMARSParametersIniFixture.ApplicationCopyKeepsCaseInsensitivity;
begin
  var LIni := WriteIni('Project.ini', '''
    [DefaultApp]
    jwt.secret=s3cr3t
    ''');

  var LEngine := TMARSParameters.Create('DefaultEngine');
  var LApp := TMARSParameters.Create('DefaultApp');
  try
    TMARSParametersIniFileReaderWriter.Load(LEngine, LIni);
    LApp.CopyFrom(LEngine, 'DefaultApp'); // what AddApplication does

    Assert.AreEqual('s3cr3t', LApp.ByName('JWT.Secret').AsString);
  finally
    LApp.Free;
    LEngine.Free;
  end;
end;

procedure TMARSParametersIniFixture.IniValuesKeepTheirText;
begin
  var LIni := WriteIni('Project.ini', '''
    [DefaultEngine]
    Port=8080
    Version=1.10
    Flag=true
    Name=Mars
    [DefaultApp]
    Ratio=2.50
    ''');

  var LEngine := TMARSParameters.Create('DefaultEngine');
  var LApp := TMARSParameters.Create('DefaultApp');
  try
    TMARSParametersIniFileReaderWriter.Load(LEngine, LIni);
    // the values are guessed as before...
    Assert.AreEqual(8080, LEngine.ByName('Port').AsInteger);
    Assert.IsTrue(LEngine.ByName('Version').Kind = tkFloat);
    Assert.IsTrue(LEngine.ByName('Flag').AsBoolean);
    // ...and their text is kept
    Assert.AreEqual('8080', LEngine.ByNameAsText('Port'));
    Assert.AreEqual('1.10', LEngine.ByNameAsText('version'), 'found ignoring case, not 1.1');
    Assert.AreEqual('true', LEngine.ByNameAsText('Flag'));
    Assert.AreEqual('Mars', LEngine.ByNameAsText('Name'));
    Assert.AreEqual('none', LEngine.ByNameAsText('Missing', 'none'));

    // through the copy of an application
    LApp.CopyFrom(LEngine, 'DefaultApp');
    Assert.AreEqual('2.50', LApp.ByNameAsText('Ratio'));

    // set in code: the text goes, the value is converted
    LEngine.Values['Version'] := 2;
    Assert.AreEqual('2', LEngine.ByNameAsText('Version'));
  finally
    LApp.Free;
    LEngine.Free;
  end;
end;

procedure TMARSParametersIniFixture.AsTextIsInvariant;
begin
  // values not read from text (JSON, code): the same text on any machine
  var LParameters := TMARSParameters.Create('');
  var LSettings := FormatSettings;
  try
    FormatSettings.DecimalSeparator := ',';
    LParameters.LoadFromJSON('{"Version": 1.5, "Count": 3, "Flag": true}');
    Assert.AreEqual('1.5', LParameters.ByNameAsText('Version'));
    Assert.AreEqual('3', LParameters.ByNameAsText('Count'));
    LParameters.Values['When'] := TValue.From<TDateTime>(EncodeDate(2026, 10, 11));
    Assert.StartsWith('2026-10-11T00:00:00', LParameters.ByNameAsText('When'));
  finally
    FormatSettings := LSettings;
    LParameters.Free;
  end;
end;

procedure TMARSParametersIniFixture.OpenAPIInfoFromNumbersIsText;
begin
  // an info value that looks like a number, a boolean or a date (#251)
  var LIni := WriteIni('Project.ini', '''
    [DefaultEngine]
    OpenAPI.info.title=2048
    OpenAPI.info.version=1.0
    OpenAPI.info.description=true
    ''');

  var LEngine: IMARSEngine := TMARSEngine.Create('DefaultEngine');
  TMARSParametersIniFileReaderWriter.Load(LEngine.Parameters, LIni);
  var LApplication := LEngine.AddApplication('DefaultApp', '/default', []);
  // what the OpenAPI resource of the templates gets injected (it raised EInvalidCast)
  var LOpenAPI := TOpenAPI.BuildFrom(LEngine, LApplication);
  try
    Assert.AreEqual('2048', LOpenAPI.info.title);
    Assert.AreEqual('1.0', LOpenAPI.info.version);
    Assert.AreEqual('true', LOpenAPI.info.description);
    Assert.AreEqual('MARS Developer', LOpenAPI.info.contact.name, 'the defaults');
  finally
    LOpenAPI.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSParametersFixture);
  TDUnitX.RegisterTestFixture(TMARSParametersIniFixture);


end.
