unit Tests.MARSParameters;

interface

uses
  System.Classes, System.SysUtils, System.Rtti, System.Types, System.TypInfo
, DUnitX.TestFramework
, MARS.Utils.Parameters
, MARS.Utils.Parameters.IniFile
, MARS.Utils.Parameters.JSON
;

{$I MARS.FPC.RTTI.inc}

type
  [TestFixture('MARSParameters')]
  TMARSParametersFixture = class
  private
  protected
  public
    [ Test

    , TestCase('String'
      , '{' + sLineBreak +
          '  "Value": "string"' + sLineBreak +
          '}' + sLineBreak +
          '|Value|string', '|')

    , TestCase('StringNumeric'
      , '{' + sLineBreak +
          '  "Value": "123"' + sLineBreak +
          '}' + sLineBreak +
          '|Value|string', '|')

    , TestCase('Integer'
      , '{' + sLineBreak +
          '  "Value": 123' + sLineBreak +
          '}' + sLineBreak +
          '|Value|Integer', '|')

//    , TestCase('Int64'
//      , '''
//        {
//          "Value": 12345678901234567890
//        }
//        |Value|Integer
//        ''', '|')

    , TestCase('Double'
      , '{' + sLineBreak +
          '  "Value": 123.45' + sLineBreak +
          '}' + sLineBreak +
          '|Value|Double', '|')

    , TestCase('Boolean'
      , '{' + sLineBreak +
          '  "Value": true' + sLineBreak +
          '}' + sLineBreak +
          '|Value|Boolean', '|')
    ]
    procedure LoadFromJSON(AJSONString: string; AMemberName: string; AMemberType: string);

    [ Test

    , TestCase('String'
      , '[General]' + sLineBreak +
          'Value=string' + sLineBreak +
          '|General.Value|string', '|')

    , TestCase('StringNumeric'
      , '[General]' + sLineBreak +
          'Value="123"' + sLineBreak +
          '|General.Value|string', '|')

    , TestCase('Integer'
      , '[General]' + sLineBreak +
          'Value=123' + sLineBreak +
          '|General.Value|Integer', '|')

//    , TestCase('Int64'
//      , '''
//        [General]
//        Value=12345678901234567890
//        |General.Value|Int64
//        ''', '|')

    , TestCase('Double'
      , '[General]' + sLineBreak +
          'Value=123.45' + sLineBreak +
          '|General.Value|Double', '|')

    , TestCase('Boolean'
      , '[General]' + sLineBreak +
          'Value=true' + sLineBreak +
          '|General.Value|Boolean', '|')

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
  System.IniFiles, System.IOUtils, System.StrUtils, System.Generics.Collections
{$IFDEF MSWINDOWS}, Winapi.Windows{$ENDIF}
, MARS.Core.Engine, MARS.Core.Engine.Interfaces, MARS.Core.Application.Interfaces, MARS.OpenAPI.v3, MARS.OpenAPI.v3.Utils
, MARS.Core.Utils
, System.JSON, MARS.Core.JSON, Tests.Utils
;

{ TMARSParametersFixture }

procedure TMARSParametersFixture.CustomLoadFromJSON;
var
  JSONString: string;
  LParameters: TMARSParameters;
  LInteger1, LInteger2: Integer;
begin
 JSONString :=
 '  {' + sLineBreak +
 '       "CO_dataInizio": "20240101",' + sLineBreak +
 '       "iss": "Abracadabra",' + sLineBreak +
 '       "CO_dataFine": "22001231",' + sLineBreak +
 '       "idAzienda": "142",' + sLineBreak +
 '       "BackOffice": "false",' + sLineBreak +
 '       "CO_tipoSoggetto": "operatore",' + sLineBreak +
 '       "duration": 10.0,' + sLineBreak +
 '       "RE_dataFine": "22001231",' + sLineBreak +
 '       "idCliente": "232",' + sLineBreak +
 '       "RE_tipoSoggetto": "operatore",' + sLineBreak +
 '       "RE_idServizio": 117,' + sLineBreak +
 '       "exp": 1782056814,' + sLineBreak +
 '       "iat": 1781192814,' + sLineBreak +
 '       "Roles": "user",' + sLineBreak +
 '       "CO_idServizio": 391,' + sLineBreak +
 '       "RE_dataInizio": "20240101",' + sLineBreak +
 '       "idUtente": 142,' + sLineBreak +
 '       "UserName": "aaaaaaaaaa72410BBD7EAE05C72F4bbbbbbbbbb"' + sLineBreak +
 '   }';

 TMARSParametersJSONReaderWriter.CustomLoadFunc :=
   function (const AParameters: TMARSParameters; const ASource: TJSONObject; const ASliceName: string): Boolean
   var
     LPair: TJSONPair;
     LName: string;
     LValue: TValue;
   begin
     Result := True; // inhibits default behavior

     for LPair in ASource do
     begin
        LName := AParameters.CombineSliceAndParamName(ASliceName, LPair.JsonString.Value);
        LValue := TValue.Empty;

        if LName.StartsWith('id') then
          LValue := StrToIntDef(ASource.ReadStringValue(LName, '0'), 0)
        else
          LValue := ASource.ReadValue(LName, TValue.Empty, DefaultMARSJSONSerializationOptions);
        AParameters.Values[LName] := LValue;
     end;
   end;
  try

    LParameters := TMARSParameters.Create('Test');
    try
      LParameters.LoadFromJSON(JSONString);

      LInteger1 := LParameters.Values[ 'idCliente' ].AsInteger;
      LInteger2 := LParameters.Values[ 'idAzienda' ].AsInteger;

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
var
  LParameters: TMARSParameters;
  LJSON: TJSONObject;
begin
  TMARSParametersJSONReaderWriter.CustomSaveFunc :=
    function (const AParameters: TMARSParameters; const ADestination: TJSONObject): Boolean
    var
      LPair: TPair<string, TValue>;
      LValue: TValue;
    begin
      Result := True; // inhibits default behavior

      for LPair in AParameters do
      begin
        LValue := LPair.Value;
        if LValue.IsType<string> then
          LValue := LValue.AsString.ToUpper;

        ADestination.WriteTValue(LPair.Key, LValue)
      end;
    end;
  try

    LParameters := TMARSParameters.Create('Test');
    try
     LParameters.Values[ 'idCliente' ] := 232;
     LParameters.Values[ 'idAzienda' ] := 142;
     LParameters.Values[ 'myString' ] := 'Andrea';

      LJSON := LParameters.SaveToJSON;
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
var
  LTempIniFileName: string;
  LParameters: TMARSParameters;
  LParameterValue: TValue;
  LContext: TRttiContext;
  LRttiType: TRttiType;
  LRttiTypeName: string;
begin
  LTempIniFileName := TPath.GetTempFileName;

  TFile.WriteAllText(LTempIniFileName, AIniFileContent, TEncoding.UTF8);
  try
    LParameters := TMARSParameters.Create('Test');
    try
//      TMARSParametersIniFileReaderWriter.Load(LParameters, LTempIniFileName);
      TMARSParametersIniFileReaderWriter.Load(LParameters, LTempIniFileName);

      LParameterValue := LParameters.ByName(AMemberName);
      Assert.IsFalse(LParameterValue.IsEmpty, 'Parameter value is empty');

      LContext := TRttiContext.Create;
      LRttiType := LContext.GetType(LParameterValue.TypeInfo);
      LRttiTypeName := DelphiTypeName(LRttiType.Name);

      Assert.AreEqual(AMemberType, LRttiTypeName, 'Type differs ' + AMemberName + ' ' + AMemberType);

    finally
      LParameters.Free;
    end;
  finally
    TFIle.Delete(LTempIniFileName);
  end;
end;

procedure TMARSParametersFixture.LoadFromJSON(AJSONString: string; AMemberName: string; AMemberType: string);
var
  LJSONObject: TJSONObject;
  LParameters: TMARSParameters;
  LParameterValue: TValue;
  LContext: TRttiContext;
  LRttiType: TRttiType;
  LRttiTypeName: string;
begin
  LJSONObject := TJSONObject.ParseJSONValue(AJSONString) as TJSONObject;
  try
    LParameters := TMARSParameters.Create('Test');
    try
//      LParameters.LoadFromJSON(LJSONObject);
      TMARSParametersJSONReaderWriter.Load(LParameters, LJSONObject);

      LParameterValue := LParameters.ByName(AMemberName);
      Assert.IsFalse(LParameterValue.IsEmpty, 'Parameter value is empty');

      LContext := TRttiContext.Create;
      LRttiType := LContext.GetType(LParameterValue.TypeInfo);
      LRttiTypeName := DelphiTypeName(LRttiType.Name);

      Assert.AreEqual(AMemberType, LRttiTypeName, 'Type differs');

    finally
      LParameters.Free;
    end;
  finally
    LJSONObject.Free;
  end;
end;

procedure TMARSParametersFixture.TestTypes;
var
  LContext: TRttiContext;
  LParameters: TMARSParameters;
  LValue: TValue;
  LRttiType: TRttiType;
  LRttiTypeName: string;
begin
  LContext := TRttiContext.Create;

  LParameters := TMARSParameters.Create('Test');
  try

    LParameters.Values['AString'] := 'theString';
    LValue := LParameters['AString'];
    LRttiType := LContext.GetType(LValue.TypeInfo);
    LRttiTypeName := DelphiTypeName(LRttiType.Name);
    Assert.AreEqual('string', LRttiTypeName, 'Type differs');

    LParameters.Values['AInteger'] := Integer(123);
    LValue := LParameters['AInteger'];
    LRttiType := LContext.GetType(LValue.TypeInfo);
    LRttiTypeName := DelphiTypeName(LRttiType.Name);
    Assert.AreEqual('Integer', LRttiTypeName, 'Type differs');

    LParameters.Values['ADouble'] := Double(123.45);
    LValue := LParameters['ADouble'];
    LRttiType := LContext.GetType(LValue.TypeInfo);
    LRttiTypeName := DelphiTypeName(LRttiType.Name);
    Assert.AreEqual('Double', LRttiTypeName, 'Type differs');

    LParameters.Values['ABoolean'] := True;
    LValue := LParameters['ABoolean'];
    LRttiType := LContext.GetType(LValue.TypeInfo);
    LRttiTypeName := DelphiTypeName(LRttiType.Name);
    Assert.AreEqual('Boolean', LRttiTypeName, 'Type differs');


  finally
    LParameters.Free;
  end;
end;

{ TMARSParametersIniFixture }

procedure TMARSParametersIniFixture.EnvironmentReferences;
var
  LProjectIni: string;
  LParameters: TMARSParameters;
begin
  {$IFDEF MSWINDOWS}
  SetEnvironmentVariable('MARS_TEST_324_SECRET', 'process-secret');
  SetEnvironmentVariable('MARS_TEST_324_BOTH', 'process-wins');
  {$ENDIF}
  try
    // the first line holds a variable: WriteIni writes a BOM
    WriteIni('Project\.env', 'MARS_TEST_324_DOTENV="from dotenv"' + sLineBreak +
        '# a comment' + sLineBreak +
        'export MARS_TEST_324_BOTH=dotenv-loses # after the value' + sLineBreak +
        'MARS_TEST_324_SINGLE=''single quoted''');
    LProjectIni := WriteIni('Project\Project.ini', '[Include]' + sLineBreak +
        'Base=${MARS_TEST_324_UNSET}' + sLineBreak +
        '[DefaultEngine]' + sLineBreak +
        'Port=${MARS_TEST_324_UNSET:-8081}' + sLineBreak +
        'DefaultApp.JWT.Secret=${MARS_TEST_324_SECRET}' + sLineBreak +
        'Unset=${MARS_TEST_324_UNSET}' + sLineBreak +
        'Literal=a$${b}' + sLineBreak +
        'Mixed=pre-${MARS_TEST_324_SECRET}-post' + sLineBreak +
        'FromDotEnv=${MARS_TEST_324_DOTENV}' + sLineBreak +
        'Both=${MARS_TEST_324_BOTH}' + sLineBreak +
        'Single=${MARS_TEST_324_SINGLE}' + sLineBreak +
        'NotClosed=${MARS_TEST_324_SECRET' + sLineBreak +
        '[DefaultApp]' + sLineBreak +
        'JWT.Issuer=${MARS_TEST_324_UNSET:-issuer}');

    LParameters := TMARSParameters.Create('DefaultEngine');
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
var
  LAbsolute: string;
  LProjectIni: string;
  LParameters: TMARSParameters;
begin
  TDirectory.CreateDirectory(TPath.Combine(FFolder, 'Project' + PathDelim + 'secrets'));
  TDirectory.CreateDirectory(TPath.Combine(FFolder, 'Absolute'));
  WriteIni('Project\secrets\jwt_secret', 'file-secret' + sLineBreak); // with a BOM, as echo > file adds a line break
  LAbsolute := WriteIni('Absolute\db_password', 'db-secret');
  LProjectIni := WriteIni('Project\Project.ini', Format( '[DefaultEngine]' + sLineBreak +
      'DefaultApp.JWT.Secret=${file:secrets/jwt_secret}' + sLineBreak +
      'Password=${file:%s}' + sLineBreak +
      'Mixed=user:${file:secrets/jwt_secret}@host' + sLineBreak +
      'Missing=${file:secrets/missing}' + sLineBreak +
      'MissingDefault=${file:secrets/missing:-fallback}', [LAbsolute]));

  LParameters := TMARSParameters.Create('DefaultEngine');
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
var
  LProjectIni: string;
  LParameters: TMARSParameters;
begin
  WriteIni('BaseConfiguration.ini', '[DefaultEngine]' + sLineBreak +
      'Port=8080' + sLineBreak +
      'ThreadPoolSize=50' + sLineBreak +
      'DefaultApp.JWT.Duration=1' + sLineBreak +
      '[DefaultApp]' + sLineBreak +
      'JWT.Secret=base-secret');
  LProjectIni := WriteIni('Project\Project.ini', '[Include]' + sLineBreak +
      'Base=..\BaseConfiguration.ini' + sLineBreak +
      '[DefaultEngine]' + sLineBreak +
      'Port=9090' + sLineBreak +
      'DefaultApp.JWT.Secret=project-secret');

  LParameters := TMARSParameters.Create('DefaultEngine');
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
var
  LProjectIni: string;
  LParameters: TMARSParameters;
begin
  WriteIni('Company.ini', '[DefaultEngine]' + sLineBreak +
      'A=company' + sLineBreak +
      'B=company' + sLineBreak +
      'C=company');
  WriteIni('BaseConfiguration.ini', '[Include]' + sLineBreak +
      'Company=Company.ini' + sLineBreak +
      '[DefaultEngine]' + sLineBreak +
      'B=base' + sLineBreak +
      'C=base');
  LProjectIni := WriteIni('Project\Project.ini', '[Include]' + sLineBreak +
      'Base=..\BaseConfiguration.ini' + sLineBreak +
      '[DefaultEngine]' + sLineBreak +
      'C=project');

  LParameters := TMARSParameters.Create('DefaultEngine');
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
var
  LProjectIni: string;
  LParameters: TMARSParameters;
begin
  WriteIni('First.ini', '[DefaultEngine]' + sLineBreak +
      'A=first' + sLineBreak +
      'B=first');
  WriteIni('Second.ini', '[DefaultEngine]' + sLineBreak +
      'B=second');
  LProjectIni := WriteIni('Project.ini', '[Include]' + sLineBreak +
      'One=First.ini' + sLineBreak +
      'Two=Second.ini');

  LParameters := TMARSParameters.Create('DefaultEngine');
  try
    TMARSParametersIniFileReaderWriter.Load(LParameters, LProjectIni);
    Assert.AreEqual('first', LParameters.ByName('A').AsString);
    Assert.AreEqual('second', LParameters.ByName('B').AsString, 'later include wins');
  finally
    LParameters.Free;
  end;
end;

procedure TMARSParametersIniFixture.CircularIncludeRaises;
var
  LParameters: TMARSParameters;
  LCall: TTestLocalMethod;
begin
  WriteIni('A.ini', '[Include]' + sLineBreak +
      'B=B.ini');
  WriteIni('B.ini', '[Include]' + sLineBreak +
      'A=A.ini');

  LParameters := TMARSParameters.Create('DefaultEngine');
  try
    LCall :=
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
var
  LProjectIni: string;
  LParameters: TMARSParameters;
  LCall: TTestLocalMethod;
begin
  LProjectIni := WriteIni('Project.ini', '[Include]' + sLineBreak +
      'Base=NotThere.ini');

  LParameters := TMARSParameters.Create('DefaultEngine');
  try
    LCall :=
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
var
  LProjectIni: string;
  LParameters: TMARSParameters;
begin
  WriteIni('BaseConfiguration.ini', '[DefaultEngine]' + sLineBreak +
      'Feature.X=base' + sLineBreak +
      '[DefaultApp]' + sLineBreak +
      'JWT.Secret=base-secret');
  LProjectIni := WriteIni('Project.ini', '[include]' + sLineBreak +
      'base=BaseConfiguration.ini' + sLineBreak +
      '[defaultengine]' + sLineBreak +
      'feature.x=project' + sLineBreak +
      '[defaultapp]' + sLineBreak +
      'jwt.secret=project-secret');

  LParameters := TMARSParameters.Create('DefaultEngine');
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
var
  LParameters: TMARSParameters;
begin
  // the claims of a token of another issuer: arrays and objects are kept as their JSON text
  LParameters := TMARSParameters.Create('');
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
var
  LParameters: TMARSParameters;
begin
  LParameters := TMARSParameters.Create('');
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
var
  LIni: string;
  LEngine: TMARSParameters;
  LApp: TMARSParameters;
begin
  LIni := WriteIni('Project.ini', '[DefaultApp]' + sLineBreak +
      'jwt.secret=s3cr3t');

  LEngine := TMARSParameters.Create('DefaultEngine');
  LApp := TMARSParameters.Create('DefaultApp');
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
var
  LIni: string;
  LEngine: TMARSParameters;
  LApp: TMARSParameters;
begin
  LIni := WriteIni('Project.ini', '[DefaultEngine]' + sLineBreak +
      'Port=8080' + sLineBreak +
      'Version=1.10' + sLineBreak +
      'Flag=true' + sLineBreak +
      'Name=Mars' + sLineBreak +
      '[DefaultApp]' + sLineBreak +
      'Ratio=2.50');

  LEngine := TMARSParameters.Create('DefaultEngine');
  LApp := TMARSParameters.Create('DefaultApp');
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
var
  LParameters: TMARSParameters;
  LSettings: TFormatSettings;
begin
  // values not read from text (JSON, code): the same text on any machine
  LParameters := TMARSParameters.Create('');
  LSettings := FormatSettings;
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
var
  LIni: string;
  LEngine: IMARSEngine;
  LApplication: IMARSApplication;
  LOpenAPI: TOpenAPI;
begin
  // an info value that looks like a number, a boolean or a date (#251)
  LIni := WriteIni('Project.ini', '[DefaultEngine]' + sLineBreak +
      'OpenAPI.info.title=2048' + sLineBreak +
      'OpenAPI.info.version=1.0' + sLineBreak +
      'OpenAPI.info.description=true');

  LEngine := TMARSEngine.Create('DefaultEngine');
  TMARSParametersIniFileReaderWriter.Load(LEngine.Parameters, LIni);
  LApplication := LEngine.AddApplication('DefaultApp', '/default', []);
  // what the OpenAPI resource of the templates gets injected (it raised EInvalidCast)
  LOpenAPI := TOpenAPI.BuildFrom(LEngine, LApplication);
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
