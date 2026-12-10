unit Tests.JWT;

interface

uses
  System.Classes, System.SysUtils, System.Rtti, System.Types, System.TypInfo, System.Generics.Collections
, DUnitX.TestFramework
, MARS.Core.Token
, MARS.mORMotJWT.Token{$IFNDEF FPC}, MARS.JOSEJWT.Token{$ENDIF} // FPC: no JOSE
, MARS.Utils.Parameters, MARS.Core.Exceptions
;

{$I MARS.FPC.RTTI.inc}

type
  TJWTTestUtils = class
  public
    class function Base64UrlEncode(const AValue: string): string;
    // the name Delphi gives a type (FPC: UnicodeString, LongInt)
    class function DelphiTypeName(const AName: string): string;
    // a valid token for user Andrea, signed HS512 (not HS256) with ASecret
    class function HS512Token(const ASecret: string): string;
    // a key pair in PEM for AAlgorithm (RS256, PS256: RSA 2048; ES256: P-256), generated once
    // for each AIndex: no private key in the repository
    class procedure KeyPair(const AAlgorithm: string; const AIndex: Integer;
      out APrivateKey, APublicKey: string);
    class destructor Destroy;
  private
    class var FKeyPairs: TDictionary<string, TArray<string>>;
  end;

  TMARSJWT<T: TMARSToken> = class(TObject)
  private
  protected
    procedure Duration(const ASeconds: Int64);
    function GetTokenForVerifyOne: string; virtual;
    function KeyParams(const ASecret, AKeyId: string;
      const APrevious: array of string): TMARSParameters;
    function IssueToken(const AParameters: TMARSParameters): string;
    function IsVerifiedWith(const AToken: string; const AParameters: TMARSParameters): Boolean;
    // JWT.Algorithm with the key pair AIndex: APrivate and APublic say which keys are configured
    function AsymmetricParams(const AAlgorithm: string; const AIndex: Integer;
      const APrivate, APublic: Boolean; const AKeyId: string = ''): TMARSParameters;
    // False (and the test passes) where the backend has no providers for the asymmetric algorithms
    function AsymmetricAvailable: Boolean;
  public
    // test fixtures, not real secrets: 32 characters (256 bits), as an HMAC-SHA256 key should be
    const DUMMY_SECRET = 'test-only-dummy-secret-000000001';
    const OTHER_SECRET = 'test-only-other-secret-000000002';

    [Test] procedure BuildOne;
    [Test] procedure VerifyOne;
    [Test] procedure Duration1min;
    [Test] procedure Duration30secs;
    [Test] procedure Duration5secs;
    [Test] procedure Duration1sec;
    [Test] procedure ClaimTypes;
    [Test] procedure IatType_Built;
    // iat and exp from the UTC clock, a whole duration apart (no local time in between)
    [Test] procedure TimesAreUTC;
    [Test] procedure IatType_Parse;
    [Test] procedure RolesParsing;
    [Test] procedure RolesParsingAnyToken;
    [Test] procedure EmptyToken;

    // key rotation (issue #82)
    [Test] procedure KeyIdInHeader;
    [Test] procedure NoKeyIdNoHeader;
    [Test] procedure RetiredKeyStillVerifies;
    [Test] procedure RemovedKeyNoLongerVerifies;
    [Test] procedure KeyIdMustMatch;
    [Test] procedure TokenWithoutKeyId;
    [Test] procedure TamperedKeyId;
    [Test] procedure InvalidKeyIdRefusedOnBuild;
    [Test] procedure PublicDefaultAsPreviousSecret;
    [Test] procedure OnlyHS256Accepted;
    // #310: a token with another alg is refused before any verification (no RSA provider, no OpenSSL 1.0)
    [Test] procedure RS256NeverReachesTheRSAProvider;

    // asymmetric algorithms: JWT.Algorithm, JWT.PrivateKey, JWT.PublicKey
    [TestCase('RS256', 'RS256')]
    [TestCase('PS256', 'PS256')]
    [TestCase('ES256', 'ES256')]
    procedure AsymmetricRoundTrip(const AAlgorithm: string);
    [TestCase('RS256', 'RS256')]
    [TestCase('PS256', 'PS256')]
    [TestCase('ES256', 'ES256')]
    procedure AsymmetricRefusals(const AAlgorithm: string);
    [Test] procedure AsymmetricKeyRotation;
    [Test] procedure AsymmetricKeysFromFiles;
    [Test] procedure AsymmetricConfigurationErrors;
  end;

  [TestFixture('TMARSToken.Secret')]
  TMARSTokenSecretTests = class(TObject)
  private
    FSavedPolicy: TMARSDefaultSecretPolicy;
    function ParamsWith(const ASecret: string; const AAllowDefault: Boolean = False): TMARSParameters;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure ConfiguredSecretWins;
    [Test] procedure RefuseWithoutSecret;
    [Test] procedure RefuseDefaultSecret;
    [Test] procedure NoTokenNeedsNoSecret;
    [Test] procedure IncomingTokenWithoutSecretStaysUnverified;
    [Test] procedure AllowDefaultSecretOptIn;
    [Test] procedure GenerateIsStableWithinProcess;
    [Test] procedure GeneratedSecretRoundTrip;
    [Test] procedure RandomSecretsDiffer;
  end;

  [TestFixture('TMARSToken')]
  TMARSTokenTests = class(TObject)
  public
    [Test] procedure BaseClassBehavior;
    [Test] procedure KeyIdFromMalformedTokens;
    [Test] procedure ValidKeyIds;
    [Test] procedure CustomKeyProvider;
    // a token of a backend verifies with the other one (where JOSE has the asymmetric providers)
    [Test{$IFDEF FPC}, Ignore('FPC: no JOSE backend'){$ENDIF}] procedure AsymmetricTokensAcrossBackends;
  end;


  [TestFixture('JWT.mORMotJWT')]
  TMARSmORMotJWT = class(TMARSJWT<TMARSmORMotJWTToken>)
  public
    [Test] procedure mORMotJSON_Types;
  end;

{$IFNDEF FPC}
  [TestFixture('JWT.JOSEJWT')]
  TMARSJOSEJWT = class(TMARSJWT<TMARSJOSEJWTToken>);
{$ENDIF}

implementation

uses
  System.IOUtils, mormot.core.base, mormot.core.text, mormot.core.unicode, mormot.core.variants, mormot.core.datetime
, mormot.crypt.secure, mormot.crypt.factory, mormot.crypt.jwt
, System.Math, System.TimeSpan, System.NetEncoding, System.DateUtils
{$IFNDEF FPC}
, JOSE.Core.JWT, JOSE.Core.JWS, JOSE.Core.JWK, JOSE.Core.JWA, JOSE.Providers, JOSE.Providers.Interfaces
{$ENDIF}
, MARS.Utils.JWT, MARS.Core.Utils, MARS.Rtti.Utils
, System.JSON, MARS.Core.JSON
// the asymmetric algorithms of the JOSE backend: define it where TaurusTLS and OpenSSL 3 are available
{$IFDEF MARS_JOSE_TAURUSTLS}, MARS.JOSEJWT.TaurusTLS{$ENDIF}

;

class function TJWTTestUtils.DelphiTypeName(const AName: string): string;
begin
  Result := AName;
{$IFDEF FPC}
  if SameText(AName, 'UnicodeString') then
    Result := 'string'
  else if SameText(AName, 'LongInt') then
    Result := 'Integer';
{$ENDIF}
end;

{ TMARSJWTmORMotTest }

procedure TMARSJWT<T>.BuildOne;
const
  DUMMY_DURATION = 1;
var
  LParams: TMARSParameters;
  LToken: TMARSToken;
begin
  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JWT_SECRET_PARAM] := DUMMY_SECRET;
    LParams.Values[JWT_ISSUER_PARAM] := 'MARS-Curiosity';
    LParams.Values[JWT_DURATION_PARAM] := DUMMY_DURATION;

    LToken := T.Create('', LParams);
    try
      LToken.UserName := 'Andrea1';
      LToken.Roles := ['standard'];
      LToken.Claims.Values['LANGUAGE_ID'] := 1;
      LToken.Claims.Values['Claim1'] := 'Primo';
      LToken.Claims.Values['Claim2'] := 123;
      LToken.Build(DUMMY_SECRET);
      Assert.IsNotEmpty(LToken.Token);

      LToken.Load(LToken.Token, DUMMY_SECRET);
      Assert.AreEqual('MARS-Curiosity', LToken.Issuer);
      Assert.IsFalse(LToken.IsExpired, 'Token expired');

      // on the claims (UTC): as local times they differ by an hour across a daylight saving change
      if LToken.IssuedAt > 0 then
        Assert.AreEqual(Int64(Round(LToken.Duration * SecsPerDay))
          , LToken.Claims.ByName('exp', 0).AsInt64 - LToken.Claims.ByName('iat', 0).AsInt64, 'exp = iat + Duration');
      Assert.IsTrue(1 = LToken.Claims.Values['LANGUAGE_ID'].AsInteger, 'Custom claims 1');

      Assert.AreEqual('Andrea1', LToken.UserName);
      Assert.AreEqual(1, Integer(Length(LToken.Roles)));
      Assert.AreEqual('standard', LToken.Roles[0]);

    finally
      LToken.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.ClaimTypes;
var
  LParams: TMARSParameters;
  LToken: TMARSToken;
  LDuration: TDateTime;
  LValue_AsDateTime: TDateTime;
  LNow_ISO8601: string;

var
  LValue: TValue;
  LRttiType: TRttiType;
  LRttiTypeName: string;
  LValue_AsString: string;
var
  LContext: TRttiContext;
  LNow: TDateTime;
  LClaims: TMARSParameters;
begin
  LContext := TRttiContext.Create;
  LNow := Now;

  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JWT_SECRET_PARAM] := DUMMY_SECRET;
    LParams.Values[JWT_ISSUER_PARAM] := 'MARS-Curiosity';
    LDuration := 1;
    LParams.Values[JWT_DURATION_PARAM] := LDuration;

    LToken := T.Create('', LParams);
    try
      LToken.Claims['AString'] := 'theString';
      LToken.Claims['ADouble'] := 123.45;
      LToken.Claims['AInteger'] := 123;
      LToken.Claims['ABoolean'] := True;
      LToken.Claims['AStringNumeric'] := '123';
      LToken.Claims['ADateTime'] := LNow;

      LToken.Build(DUMMY_SECRET);
      Assert.IsNotEmpty(LToken.Token, 'Token build failed');

      LToken.Load(LToken.Token, DUMMY_SECRET);

      LClaims := LToken.Claims;

      LValue := LClaims['AString'];
      LRttiType := LContext.GetType(LValue.TypeInfo);
      LRttiTypeName := TJWTTestUtils.DelphiTypeName(LRttiType.Name);
      Assert.AreEqual('string', LRttiTypeName, 'Type differs AString');

      LValue := LClaims['AStringNumeric'];
      LRttiType := LContext.GetType(LValue.TypeInfo);
      LRttiTypeName := TJWTTestUtils.DelphiTypeName(LRttiType.Name);
      Assert.AreEqual('string', LRttiTypeName, 'Type differs AStringNumeric');

      LValue := LClaims['AInteger'];
      LRttiType := LContext.GetType(LValue.TypeInfo);
      LRttiTypeName := TJWTTestUtils.DelphiTypeName(LRttiType.Name);
      Assert.AreEqual('Integer', LRttiTypeName, 'Type differs AInteger');

      LValue := LClaims['ADouble'];
      LRttiType := LContext.GetType(LValue.TypeInfo);
      LRttiTypeName := TJWTTestUtils.DelphiTypeName(LRttiType.Name);
      Assert.AreEqual('Double', LRttiTypeName, 'Type differs ADouble');

      LValue := LClaims['ABoolean'];
      LRttiType := LContext.GetType(LValue.TypeInfo);
      LRttiTypeName := TJWTTestUtils.DelphiTypeName(LRttiType.Name);
      Assert.AreEqual('Boolean', LRttiTypeName, 'Type differs ABoolean ' + LRttiTypeName);

      LValue := LClaims['ADateTime'];
      LRttiType := LContext.GetType(LValue.TypeInfo);
      LRttiTypeName := TJWTTestUtils.DelphiTypeName(LRttiType.Name);
      Assert.AreEqual('string', LRttiTypeName, 'Type differs ADateTime ' + LRttiTypeName + ' ' + LValue.ToString);
      LValue_AsString := LValue.AsString;

      if LToken is TMARSmORMotJWTToken then
      begin
        LValue_AsDateTime := Iso8601ToDateTime(StringToUTF8(LValue_AsString));
        LNow_ISO8601 := UTF8ToString(DateTimeToIso8601(LNow, True));
      end
      else
      begin
        LValue_AsDateTime := MARS.Core.Utils.JSONToDate(LValue_AsString);
        LNow_ISO8601 := MARS.Core.Utils.DateToJSON(LNow);
      end;

      Assert.IsTrue(
          TTimeSpan.Subtract(LNow, LValue_AsDateTime).TotalSeconds < 1
        , Format('DateTimeValue (AsDateTime) differs more than 1s, expected %s actual %s', [DateTimeToStr(LNow), DateTimeToStr(LValue_AsDateTime)]));

      Assert.AreEqual(LNow_ISO8601, LValue_AsString
        , Format('DateTimeValue (As ISO8601) differs, expected %s actual %s', [LNow_ISO8601, LValue_AsString]));

    finally
      LToken.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.Duration(const ASeconds: Int64);
var
  LParams: TMARSParameters;
  LToken: TMARSToken;
  LDuration: TDateTime;
begin
  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JWT_SECRET_PARAM] := DUMMY_SECRET;
    LParams.Values[JWT_ISSUER_PARAM] := 'MARS-Curiosity';
    LDuration := ASeconds / SecsPerDay;
    LParams.Values[JWT_DURATION_PARAM] := LDuration;

    LToken := T.Create('', LParams);
    try
      LToken.Build(DUMMY_SECRET);
      Assert.IsNotEmpty(LToken.Token);

      LToken.Load(LToken.Token, DUMMY_SECRET);
      Assert.IsFalse(LToken.IsExpired, 'Token expired');
      // on the claims (UTC): as local times they differ by an hour across a daylight saving change
      Assert.IsTrue(Abs(LToken.Claims.ByName('exp', 0).AsInt64 - LToken.Claims.ByName('iat', 0).AsInt64
          - Round(LDuration * SecsPerDay)) <= 1 // a second as epsilon
      , 'exp = iat + Duration |'
      +' [' + DateTimeToStr(LToken.Expiration) + '] = '
      +' [' + DateTimeToStr(LToken.IssuedAt) + '] + '
      +' [' + DateTimeToStr(LToken.Duration) + ' = ' + IntToStr(LToken.DurationSecs) + ' s ]'
      );
    finally
      LToken.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.Duration1min;
begin
  Duration(60);
end;

procedure TMARSJWT<T>.Duration1sec;
begin
  Duration(1);
end;

procedure TMARSJWT<T>.Duration30secs;
begin
  Duration(30);
end;

procedure TMARSJWT<T>.Duration5secs;
begin
  Duration(5);
end;

procedure TMARSJWT<T>.EmptyToken;
var
  LToken: TMARSToken;
begin
  LToken := T.Create('', nil);
  try
    Assert.IsNotNull(LToken);
    Assert.IsTrue(LToken.Token = '', 'Token is empty');
    Assert.IsFalse(LToken.IsVerified, 'Token is not verified');
    Assert.IsTrue(LToken.IsExpired, 'Token is expired');
  finally
    LToken.Free;
  end;
end;

function TMARSJWT<T>.GetTokenForVerifyOne: string;
begin
  // beware: will expire one million days after Nov 15th, 2017 that is somewhere around Thu, 13 Oct 4755 :-D
  Result :=
   'eyJ0eXAiOiJKV1QiLCJhbGciOiJIUzI1NiJ9'
  +'.eyJkdXJhdGlvbiI6MTAwMDAwMCwiUm9sZXMiOiJzdGFuZGFyZCIsImlhdCI6MTUxMDczOTg0OCwiZXhwIjo4NzkxMDczNjI0OCwiQ2xhaW0yIjoxMjMsIlVzZXJOYW1lIjoiQW5kcmVhMSIsIkxBTkdVQUdFX0lEIjoxLCJpc3MiOiJNQVJTLUN1cmlvc2l0eSIsIkNsYWltMSI6IlByaW1vIn0'
  +'.WA573zhyw_TtJx7tI_BptXmtuRLAZbHiHvOBwQn6gj4';
end;

procedure TMARSJWT<T>.TimesAreUTC;
var
  LParams: TMARSParameters;
  LToken: TMARSToken;
  LNowUnix, LIssuedAt, LExpiration: Int64;
begin
  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JWT_SECRET_PARAM] := DUMMY_SECRET;
    LParams.Values[JWT_DURATION_PARAM] := TDateTime(1); // a day: across a daylight saving change, twice a year
    LToken := T.Create('', LParams);
    try
      LToken.Build(DUMMY_SECRET);
      LToken.Load(LToken.Token, DUMMY_SECRET);
      LIssuedAt := LToken.Claims.ByName('iat', 0).AsInt64;
      LExpiration := LToken.Claims.ByName('exp', 0).AsInt64;
      LNowUnix := System.DateUtils.DateTimeToUnix(MARSNowUTC, True);

      Assert.IsTrue(Abs(LNowUnix - LIssuedAt) <= 5, Format('iat %d is not now (%d)', [LIssuedAt, LNowUnix]));
      Assert.AreEqual(Int64(SecsPerDay), LExpiration - LIssuedAt, 'exp - iat');
      Assert.IsFalse(LToken.IsExpired);
      // the clock of the system and the local time agree (but for the hour repeated in autumn)
      Assert.IsTrue(Abs(LNowUnix - System.DateUtils.DateTimeToUnix(System.DateUtils.TTimeZone.Local.ToUniversalTime(Now), True)) mod 3600 <= 5
        , 'MARSNowUTC is not the UTC time');
    finally
      LToken.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.IatType_Built;
var
  LParams: TMARSParameters;
  LToken: TMARSToken;
  LDuration: TDateTime;
var
  LValue: TValue;
  LRttiType: TRttiType;
  LRttiTypeName: string;
var
  LContext: TRttiContext;
  LNow: TDateTime;
  LClaims: TMARSParameters;
begin
  LContext := TRttiContext.Create;
  LNow := Now;

  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JWT_SECRET_PARAM] := DUMMY_SECRET;
    LParams.Values[JWT_ISSUER_PARAM] := 'MARS-Curiosity';
    LDuration := 1;
    LParams.Values[JWT_DURATION_PARAM] := LDuration;

    LToken := T.Create('', LParams);
    try
      LToken.Build(DUMMY_SECRET);
      Assert.IsNotEmpty(LToken.Token, 'Token build failed');

      LToken.Load(LToken.Token, DUMMY_SECRET);

      LClaims := LToken.Claims;

      LValue := LClaims['AString'];
      if not LValue.IsEmpty then
      begin
        LRttiType := LContext.GetType(LValue.TypeInfo);
        LRttiTypeName := TJWTTestUtils.DelphiTypeName(LRttiType.Name);
        Assert.AreEqual('string', LRttiTypeName, 'Type differs AString');
      end;

      Assert.IsTrue( LToken.IssuedAt > 0, 'IssuedAt is <= 0');
      Assert.IsTrue( TTimeSpan.Subtract(LNow, LToken.IssuedAt).TotalSeconds < 1, 'IssuedAt within the second');

    finally
      LToken.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.IatType_Parse;
var
  LParams: TMARSParameters;
  LToken: TMARSToken;
var
  LIssuedAt_Date: TDateTime;
begin
  LIssuedAt_Date := EncodeDate(2017, 11, 15);

  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JWT_SECRET_PARAM] := DUMMY_SECRET;

    LToken := T.Create(GetTokenForVerifyOne, LParams);
    try
      Assert.IsTrue(LToken.Token <> '', 'Token is not empty');
      Assert.IsTrue( LToken.IssuedAt > 0, 'IssuedAt is <= 0');
      Assert.IsTrue( TTimeSpan.Subtract(LIssuedAt_Date, LToken.IssuedAt).TotalDays < 1, 'IssuedAt within the day');

    finally
      LToken.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.RolesParsing;
const
  DUMMY_DURATION = 1;
var
  LParams: TMARSParameters;
  LToken: TMARSToken;
begin
  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JWT_SECRET_PARAM] := DUMMY_SECRET;
    LParams.Values[JWT_ISSUER_PARAM] := 'MARS-Curiosity';
    LParams.Values[JWT_DURATION_PARAM] := DUMMY_DURATION;

    LToken := T.Create('', LParams);
    try
      LToken.UserName := 'andrea.magni';
      LToken.Roles := ['standard', 'extra', 'admin'];
      LToken.Build(DUMMY_SECRET);
      Assert.IsNotEmpty(LToken.Token);

      LToken.Load(LToken.Token, DUMMY_SECRET);

      Assert.AreEqual('andrea.magni', LToken.UserName);
      Assert.AreEqual(3, Integer(Length(LToken.Roles)));

    finally
      LToken.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.RolesParsingAnyToken;
var
  LToken: TMARSToken;
var
  LAnyToken: string;
begin
  LAnyToken := 
    'eyJ0eXAiOiJKV1QiLCJhbGciOiJIUzI1NiJ9.eyJkdXJhdGlvbiI6MTAwMDAwMCwiUm9sZXMiOiJzdGFuZGFyZCwgZXh0cmEsYWRtaW4iLCJpYXQiOjE1MTA3Mzk4NDgsImV4cCI6ODc5MTA3MzYyNDgsIlVzZXJOYW1lIjoiYW5kcmVhLm1hZ25pIiwiaXNzIjoiTUFSUy1DdXJpb3NpdHkifQ.CxEuwRaw-YNwM5wLU3NsIX9PRgIoINgW-mVqeqVi-NQ';

  LToken := T.Create('', nil);
  try

    LToken.Load(LAnyToken, DUMMY_SECRET);

    Assert.AreEqual('andrea.magni', LToken.UserName);
    Assert.AreEqual(3, Integer(Length(LToken.Roles)));
    Assert.AreEqual('standard', LToken.Roles[0]);
    Assert.AreEqual('extra', LToken.Roles[1]);
    Assert.AreEqual('admin', LToken.Roles[2]);
  finally
    LToken.Free;
  end;
end;

procedure TMARSJWT<T>.VerifyOne;
var
  LParams: TMARSParameters;
  LToken: TMARSToken;
begin
  LParams := TMARSParameters.Create('');
  try
    LParams.Values[JWT_SECRET_PARAM] := DUMMY_SECRET;

    LToken := T.Create(GetTokenForVerifyOne, LParams);
    try
      Assert.IsTrue(LToken.Token <> '', 'Token is not empty');
      Assert.IsTrue(LToken.IsVerified, 'Token verified');
      Assert.IsFalse(LToken.IsExpired, 'Token expired');
      Assert.AreEqual('MARS-Curiosity', LToken.Issuer, 'Issuer');

      Assert.IsTrue('Primo' = LToken.Claims.Values['Claim1'].AsString, 'Custom claims 1');
      Assert.IsTrue(123 = LToken.Claims.Values['Claim2'].AsInteger, 'Custom claims 2');
    finally
      LToken.Free;
    end;
  finally
    LParams.Free;
  end;
end;

{ TJWTTestUtils }

class function TJWTTestUtils.Base64UrlEncode(const AValue: string): string;
var
  LEncoding: TBase64Encoding;
begin
  LEncoding := TBase64Encoding.Create(0); // no line breaks
  try
    Result := LEncoding.EncodeBytesToString(TEncoding.UTF8.GetBytes(AValue))
      .Replace('+', '-').Replace('/', '_').Replace('=', '');
  finally
    LEncoding.Free;
  end;
end;

class function TJWTTestUtils.HS512Token(const ASecret: string): string;
{$IFDEF FPC}
var
  LJWT: TJwtAbstract;
begin
  // signed by mORMot (no JOSE here): an expiration 100 years ahead
  LJWT := TJwtHS512.Create(StringToUtf8(ASecret), 0, [jrcExpirationTime], []);
  try
    Result := Utf8ToString(LJWT.Compute(['UserName', 'Andrea'], '', '', '', 0, 100 * 365 * 24 * 60));
  finally
    LJWT.Free;
  end;
end;
{$ELSE}
var
  LJWT: JOSE.Core.JWT.TJWT;
  LSigner: TJWS;
  LKey: TJWK;
begin
  LJWT := JOSE.Core.JWT.TJWT.Create(JOSE.Core.JWT.TJWTClaims); // mormot.crypt.jwt has a TJwtClaims too
  try
    LJWT.Claims.JSON.AddPair('UserName', 'Andrea');
    LJWT.Claims.JSON.AddPair('exp', TJSONNumber.Create(87910736248)); // year 4755
    LSigner := TJWS.Create(LJWT);
    try
      LKey := TJWK.Create(ASecret);
      try
        LSigner.Sign(LKey, TJOSEAlgorithmId.HS512);
        Result := LSigner.CompactToken;
      finally
        LKey.Free;
      end;
    finally
      LSigner.Free;
    end;
  finally
    LJWT.Free;
  end;
end;
{$ENDIF}

class destructor TJWTTestUtils.Destroy;
begin
  FKeyPairs.Free;
end;

class procedure TJWTTestUtils.KeyPair(const AAlgorithm: string; const AIndex: Integer;
  out APrivateKey, APublicKey: string);
var
  LPair: TArray<string>;
var
  LAlgo: TCryptAsymAlgo;
  LName: string;
  LJWT: TJwtCrypt;
  LPublic: RawByteString;
  LPrivate: RawUtf8;
var
  EC_SPKI: RawByteString;
  RSA_SPKI: RawByteString;
begin
  // RS256 and PS256 use the same kind of key
  LAlgo := caaRS256;
  LName := 'RSA';
  if AAlgorithm = JWT_ALGORITHM_ES256 then
  begin
    LAlgo := caaES256;
    LName := 'EC';
  end;
  LName := LName + AIndex.ToString;

  if not Assigned(FKeyPairs) then
    FKeyPairs := TDictionary<string, TArray<string>>.Create;
  if not FKeyPairs.TryGetValue(LName, LPair) then
  begin
    LJWT := TJwtCrypt.Create(LAlgo, '', [], []); // no key: generates a pair
    try
      // standard PEM, as OpenSSL writes them: PKCS#8 or PKCS#1 private key and SubjectPublicKeyInfo.
      // mORMot gives the bare public key (the P-256 point, the PKCS#1 RSAPublicKey of a 2048 bit
      // key): the fixed SubjectPublicKeyInfo header of each goes in front of it
      // from hex: #$xx literals above #$7F would go through a code page conversion on FPC
      EC_SPKI := HexToBin('3059301306072A8648CE3D020106082A8648CE3D030107034200');
      RSA_SPKI := HexToBin('30820122300D06092A864886F70D01010105000382010F00');
      LPublic := LJWT.PrivateKey.ToSubjectPublicKey;
      LPrivate := LJWT.PrivateKey.Save(True, '');
      if LAlgo = caaES256 then
      begin
        Assert.AreEqual(65, Length(LPublic), 'P-256 point');
        LPublic := EC_SPKI + LPublic;
        // a PKCS#8 key, labeled EC PRIVATE KEY by mORMot
        LPrivate := DerToPem(PemToDer(LPrivate), pemPrivateKey);
      end
      else
      begin
        Assert.AreEqual(270, Length(LPublic), 'RSAPublicKey of 2048 bits');
        LPublic := RSA_SPKI + LPublic;
      end;
      LPair := [UTF8ToString(LPrivate), UTF8ToString(DerToPem(LPublic, pemPublicKey))];
    finally
      LJWT.Free;
    end;
    FKeyPairs.Add(LName, LPair);
  end;
  APrivateKey := LPair[0];
  APublicKey := LPair[1];
end;

{ TMARSJWT<T>: asymmetric algorithms }

function TMARSJWT<T>.AsymmetricAvailable: Boolean;
begin
  Result := {$IFDEF FPC}True{$ELSE}not T.InheritsFrom(TMARSJOSEJWTToken) or TMARSJOSEJWTToken.AsymmetricProviderRegistered{$ENDIF};
end;

function TMARSJWT<T>.AsymmetricParams(const AAlgorithm: string; const AIndex: Integer;
  const APrivate, APublic: Boolean; const AKeyId: string): TMARSParameters;
var
  LPrivateKey, LPublicKey: string;
begin
  TJWTTestUtils.KeyPair(AAlgorithm, AIndex, LPrivateKey, LPublicKey);
  Result := TMARSParameters.Create('');
  Result.Values[JWT_ALGORITHM_PARAM] := AAlgorithm;
  if APrivate then
    Result.Values[JWT_PRIVATEKEY_PARAM] := LPrivateKey;
  if APublic then
    Result.Values[JWT_PUBLICKEY_PARAM] := LPublicKey;
  if AKeyId <> '' then
    Result.Values[JWT_KEYID_PARAM] := AKeyId;
end;

procedure TMARSJWT<T>.AsymmetricRoundTrip(const AAlgorithm: string);
var
  LIssuer: TMARSParameters;
  LVerifier: TMARSParameters;
  LToken: string;
  LLoaded: T;
begin
  LIssuer := AsymmetricParams(AAlgorithm, 1, True, True);
  LVerifier := AsymmetricParams(AAlgorithm, 1, False, True); // a server with the public key only
  try
    if not AsymmetricAvailable then
    begin
      // never the default providers of JOSE (OpenSSL 1.0): a clear error instead
      Assert.WillRaise(procedure begin IssueToken(LIssuer); end, EMARSException);
      Exit;
    end;

    LToken := IssueToken(LIssuer);
    Assert.AreEqual(AAlgorithm, TMARSToken.AlgorithmFromToken(LToken));
    Assert.IsTrue(IsVerifiedWith(LToken, LIssuer), 'issuer');
    Assert.IsTrue(IsVerifiedWith(LToken, LVerifier), 'public key only');

    LLoaded := T.Create(LToken, LVerifier);
    try
      Assert.AreEqual(AAlgorithm, LLoaded.Algorithm);
      Assert.IsFalse(LLoaded.IsExpired);
    finally
      LLoaded.Free;
    end;

    // the public key does not sign
    Assert.WillRaise(procedure begin IssueToken(LVerifier); end, EMARSException, 'no private key');
  finally
    LIssuer.Free;
    LVerifier.Free;
  end;
end;

procedure TMARSJWT<T>.AsymmetricRefusals(const AAlgorithm: string);
var
  LPrivateKey, LPublicKey: string;
var
  LAlgorithm: string;
  LParams: TMARSParameters;
  LOther: TMARSParameters;
  LHS256: TMARSParameters;
  LToken: string;
  LParts: TArray<string>;
  LTampered: string;
  LConfusion: TMARSParameters;
  LForger: TMARSmORMotJWTToken;
  LOtherAlgorithm: TMARSParameters;
begin
  if not AsymmetricAvailable then
  begin
    Assert.Pass('no providers for the asymmetric algorithms');
    Exit;
  end;

  LParams := AsymmetricParams(AAlgorithm, 1, True, True);
  LOther := AsymmetricParams(AAlgorithm, 2, True, True);
  LHS256 := KeyParams(DUMMY_SECRET, '', []);
  try
    LToken := IssueToken(LParams);
    Assert.IsFalse(IsVerifiedWith(LToken, LOther), 'another key pair');
    Assert.IsFalse(IsVerifiedWith(LToken, LHS256), 'an application with a secret');
    Assert.IsFalse(IsVerifiedWith(IssueToken(LHS256), LParams), 'a HS256 token');

    // tampered payload
    LParts := LToken.Split(['.']);
    LTampered := LParts[0] + '.' + TJWTTestUtils.Base64UrlEncode('{"UserName":"Andrea","Roles":"admin","exp":87910736248}')
      + '.' + LParts[2];
    Assert.IsFalse(IsVerifiedWith(LTampered, LParams), 'tampered');

    // algorithm confusion: HS256 with the public key as the secret
    TJWTTestUtils.KeyPair(AAlgorithm, 1, LPrivateKey, LPublicKey);
    // (signed by the mORMot backend: JOSE refuses a PEM as a HMAC secret)
    LConfusion := KeyParams(LPublicKey, '', []);
    LForger := TMARSmORMotJWTToken.Create('', LConfusion);
    try
      LForger.UserName := 'Andrea';
      LForger.Build(LConfusion);
      Assert.AreEqual(JWT_ALGORITHM_HS256, TMARSToken.AlgorithmFromToken(LForger.Token));
      Assert.IsFalse(IsVerifiedWith(LForger.Token, LParams), 'HS256 signed with the public key');
    finally
      LForger.Free;
      LConfusion.Free;
    end;

    // the other asymmetric algorithms, same kind of key or not
    for LAlgorithm in [JWT_ALGORITHM_RS256, JWT_ALGORITHM_PS256, JWT_ALGORITHM_ES256] do
      if LAlgorithm <> AAlgorithm then
      begin
        LOtherAlgorithm := AsymmetricParams(LAlgorithm, 1, True, True);
        try
          Assert.IsFalse(IsVerifiedWith(IssueToken(LOtherAlgorithm), LParams), LAlgorithm + ' token');
        finally
          LOtherAlgorithm.Free;
        end;
      end;
  finally
    LParams.Free;
    LOther.Free;
    LHS256.Free;
  end;
end;

procedure TMARSJWT<T>.AsymmetricKeyRotation;
var
  LPrivateKey, LOldPublicKey: string;
var
  LOld: TMARSParameters;
  LNew: TMARSParameters;
  LOldToken: string;
begin
  if not AsymmetricAvailable then
  begin
    Assert.Pass('no providers for the asymmetric algorithms');
    Exit;
  end;

  LOld := AsymmetricParams(JWT_ALGORITHM_ES256, 1, True, True, 'k1');
  LNew := AsymmetricParams(JWT_ALGORITHM_ES256, 2, True, True, 'k2');
  try
    LOldToken := IssueToken(LOld);
    Assert.AreEqual('k1', TMARSToken.KeyIdFromToken(LOldToken));
    Assert.IsFalse(IsVerifiedWith(LOldToken, LNew), 'retired key not configured');

    TJWTTestUtils.KeyPair(JWT_ALGORITHM_ES256, 1, LPrivateKey, LOldPublicKey);
    LNew.Values[JWT_PREVIOUSPUBLICKEY_PARAM + '.k1'] := LOldPublicKey;
    Assert.IsTrue(IsVerifiedWith(LOldToken, LNew), 'retired key');
    Assert.IsTrue(IsVerifiedWith(IssueToken(LNew), LNew), 'active key');
    Assert.IsFalse(IsVerifiedWith(IssueToken(LNew), LOld), 'unknown kid');
  finally
    LOld.Free;
    LNew.Free;
  end;
end;

procedure TMARSJWT<T>.AsymmetricKeysFromFiles;
var
  LPrivateKey, LPublicKey: string;
var
  LFolder: string;
  LParams: TMARSParameters;
begin
  if not AsymmetricAvailable then
  begin
    Assert.Pass('no providers for the asymmetric algorithms');
    Exit;
  end;

  TJWTTestUtils.KeyPair(JWT_ALGORITHM_ES256, 1, LPrivateKey, LPublicKey);
  LFolder := TPath.Combine(TPath.GetTempPath, 'MARSTests_' + TGUID.NewGuid.ToString);
  TDirectory.CreateDirectory(LFolder);
  LParams := TMARSParameters.Create('');
  try
    TFile.WriteAllText(TPath.Combine(LFolder, 'private.pem'), LPrivateKey);
    TFile.WriteAllText(TPath.Combine(LFolder, 'public.pem'), LPublicKey);
    LParams.Values[JWT_ALGORITHM_PARAM] := 'es256'; // case does not matter
    LParams.Values[JWT_PRIVATEKEY_PARAM] := TPath.Combine(LFolder, 'private.pem');
    LParams.Values[JWT_PUBLICKEY_PARAM] := TPath.Combine(LFolder, 'public.pem');
    Assert.IsTrue(IsVerifiedWith(IssueToken(LParams), LParams), 'keys from files');

    // a PEM text in one line, as in an .ini file
    LParams.Values[JWT_PUBLICKEY_PARAM] := LPublicKey.Trim.Replace(#13#10, '\n').Replace(#10, '\n');
    Assert.IsTrue(IsVerifiedWith(IssueToken(LParams), LParams), 'PEM in one line');

    LParams.Values[JWT_PUBLICKEY_PARAM] := TPath.Combine(LFolder, 'missing.pem');
    Assert.WillRaise(procedure begin IsVerifiedWith('a.b.c', LParams); end, EMARSException, 'missing file');
  finally
    LParams.Free;
    TDirectory.Delete(LFolder, True);
  end;
end;

procedure TMARSJWT<T>.AsymmetricConfigurationErrors;
var
  LAlgorithm: string;
  LParams: TMARSParameters;
  LToken: T;
  LValid: TMARSParameters;
  LRS256: string;
begin
  LParams := TMARSParameters.Create('');
  try
    for LAlgorithm in ['none', 'HS512', 'RS512', 'whatever'] do
    begin
      LParams.Values[JWT_ALGORITHM_PARAM] := LAlgorithm;
      Assert.WillRaise(procedure begin TMARSToken.AlgorithmFromParameters(LParams); end, EMARSException, LAlgorithm);
    end;

    // no keys: nothing to issue or verify with, and a protected resource says so
    LParams.Values[JWT_ALGORITHM_PARAM] := JWT_ALGORITHM_RS256;
    Assert.WillRaise(procedure begin TMARSToken.SigningKeyFromParameters(LParams); end, EMARSException, 'no private key');
    Assert.WillRaise(procedure begin TMARSToken.CheckVerificationKey(LParams); end, EMARSException, 'no public key');
    // JWT.Secret is not a key of RS256
    LParams.Values[JWT_SECRET_PARAM] := DUMMY_SECRET;
    Assert.WillRaise(procedure begin TMARSToken.CheckVerificationKey(LParams); end, EMARSException, 'a secret only');
    LToken := T.Create('a.b.c', LParams);
    try
      Assert.IsFalse(LToken.IsVerified);
    finally
      LToken.Free;
    end;

    if AsymmetricAvailable then
    begin
      // not a key
      LParams.Values[JWT_PUBLICKEY_PARAM] := '-----BEGIN PUBLIC KEY-----\nnot a key\n-----END PUBLIC KEY-----';
      LValid := AsymmetricParams(JWT_ALGORITHM_RS256, 1, True, True);
      try
        LRS256 := IssueToken(LValid);
        // refused, or an error that says so (mORMot)
        try
          Assert.IsFalse(IsVerifiedWith(LRS256, LParams), 'not a key');
        except
          on E: EMARSException do
            Assert.Contains(E.Message, 'not a valid RS256 key');
        end;
      finally
        LValid.Free;
      end;
    end;
  finally
    LParams.Free;
  end;
end;

{ TMARSJWT<T>: key rotation }

function TMARSJWT<T>.KeyParams(const ASecret, AKeyId: string;
  const APrevious: array of string): TMARSParameters;
var
  LIndex: Integer;
begin
  // APrevious: pairs of key id ('' = no kid) and secret
  Result := TMARSParameters.Create('');
  Result.Values[JWT_SECRET_PARAM] := ASecret;
  if AKeyId <> '' then
    Result.Values[JWT_KEYID_PARAM] := AKeyId;
  LIndex := 0;
  while LIndex < Length(APrevious) - 1 do
  begin
    if APrevious[LIndex] = '' then
      Result.Values[JWT_PREVIOUSSECRET_PARAM] := APrevious[LIndex + 1]
    else
      Result.Values[JWT_PREVIOUSSECRET_PARAM + '.' + APrevious[LIndex]] := APrevious[LIndex + 1];
    Inc(LIndex, 2);
  end;
end;

function TMARSJWT<T>.IssueToken(const AParameters: TMARSParameters): string;
var
  LToken: T;
begin
  LToken := T.Create('', AParameters);
  try
    LToken.UserName := 'Andrea';
    LToken.Build(AParameters);
    Result := LToken.Token;
  finally
    LToken.Free;
  end;
end;

function TMARSJWT<T>.IsVerifiedWith(const AToken: string; const AParameters: TMARSParameters): Boolean;
var
  LToken: T;
begin
  LToken := T.Create(AToken, AParameters);
  try
    Result := LToken.IsVerified;
    if Result then
      Assert.AreEqual('Andrea', LToken.UserName, 'claims loaded');
  finally
    LToken.Free;
  end;
end;

procedure TMARSJWT<T>.KeyIdInHeader;
var
  LParams: TMARSParameters;
  LTokenString: string;
  LToken: T;
begin
  LParams := KeyParams(DUMMY_SECRET, 'k1', []);
  try
    LTokenString := IssueToken(LParams);
    Assert.AreEqual('k1', TMARSToken.KeyIdFromToken(LTokenString), 'kid in the header');

    LToken := T.Create(LTokenString, LParams);
    try
      Assert.IsTrue(LToken.IsVerified, 'verified with the active key');
      Assert.AreEqual('k1', LToken.KeyId);
      Assert.AreEqual('Andrea', LToken.UserName);
    finally
      LToken.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.NoKeyIdNoHeader;
var
  LParams: TMARSParameters;
  LTokenString: string;
begin
  LParams := KeyParams(DUMMY_SECRET, '', []);
  try
    LTokenString := IssueToken(LParams);
    Assert.AreEqual('', TMARSToken.KeyIdFromToken(LTokenString), 'no JWT.KeyId, no kid');
    Assert.IsTrue(IsVerifiedWith(LTokenString, LParams));
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.RetiredKeyStillVerifies;
var
  LOld: TMARSParameters;
  LRotated: TMARSParameters;
  LOldToken: string;
  LNewToken: string;
begin
  LOld := KeyParams(DUMMY_SECRET, 'k1', []);
  LRotated := KeyParams(OTHER_SECRET, 'k2', ['k1', DUMMY_SECRET]);
  try
    LOldToken := IssueToken(LOld);
    Assert.IsTrue(IsVerifiedWith(LOldToken, LRotated), 'k1 token accepted after the rotation');

    LNewToken := IssueToken(LRotated);
    Assert.AreEqual('k2', TMARSToken.KeyIdFromToken(LNewToken), 'new tokens signed with k2');
    Assert.IsTrue(IsVerifiedWith(LNewToken, LRotated));
    Assert.IsFalse(IsVerifiedWith(LNewToken, LOld), 'k2 unknown to the old configuration');
  finally
    LRotated.Free;
    LOld.Free;
  end;
end;

procedure TMARSJWT<T>.RemovedKeyNoLongerVerifies;
var
  LOld: TMARSParameters;
  LRotated: TMARSParameters;
begin
  LOld := KeyParams(DUMMY_SECRET, 'k1', []);
  LRotated := KeyParams(OTHER_SECRET, 'k2', []);
  try
    Assert.IsFalse(IsVerifiedWith(IssueToken(LOld), LRotated), 'k1 removed from the ring');
  finally
    LRotated.Free;
    LOld.Free;
  end;
end;

procedure TMARSJWT<T>.KeyIdMustMatch;
var
  LIssuer: TMARSParameters;
  LVerifier: TMARSParameters;
begin
  // same secret, different id: a token is checked only against the key its kid names
  LIssuer := KeyParams(DUMMY_SECRET, 'k1', []);
  LVerifier := KeyParams(DUMMY_SECRET, 'k2', []);
  try
    Assert.IsFalse(IsVerifiedWith(IssueToken(LIssuer), LVerifier), 'kid k1 is unknown');
  finally
    LVerifier.Free;
    LIssuer.Free;
  end;
end;

procedure TMARSJWT<T>.TokenWithoutKeyId;
var
  LTokenString: string;
  LVerifier: TMARSParameters;
var
  LIssuer: TMARSParameters;
begin
  LIssuer := KeyParams(DUMMY_SECRET, '', []);
  try
    LTokenString := IssueToken(LIssuer);
  finally
    LIssuer.Free;
  end;

  // key ids introduced, same secret: tokens issued before keep working
  LVerifier := KeyParams(DUMMY_SECRET, 'k1', []);
  try
    Assert.IsTrue(IsVerifiedWith(LTokenString, LVerifier), 'active secret, legacy token');
  finally
    LVerifier.Free;
  end;

  // rotated, old secret kept as JWT.PreviousSecret (no kid)
  LVerifier := KeyParams(OTHER_SECRET, 'k2', ['', DUMMY_SECRET]);
  try
    Assert.IsTrue(IsVerifiedWith(LTokenString, LVerifier), 'JWT.PreviousSecret');
  finally
    LVerifier.Free;
  end;

  // a key with an id does not verify tokens without kid
  LVerifier := KeyParams(OTHER_SECRET, 'k2', ['k1', DUMMY_SECRET]);
  try
    Assert.IsFalse(IsVerifiedWith(LTokenString, LVerifier), 'JWT.PreviousSecret.k1 is for kid k1 only');
  finally
    LVerifier.Free;
  end;

  LVerifier := KeyParams(OTHER_SECRET, 'k2', []);
  try
    Assert.IsFalse(IsVerifiedWith(LTokenString, LVerifier), 'old secret gone');
  finally
    LVerifier.Free;
  end;
end;

procedure TMARSJWT<T>.TamperedKeyId;
var
  LParts: TArray<string>;
  LTampered: string;
  LVerifier: TMARSParameters;
var
  LIssuer: TMARSParameters;
begin
  LIssuer := KeyParams(DUMMY_SECRET, 'k1', []);
  try
    LParts := IssueToken(LIssuer).Split(['.']);
  finally
    LIssuer.Free;
  end;
  Assert.AreEqual(3, Integer(Length(LParts)));

  // the header is signed too: changing the kid breaks the signature, whatever key it names
  LTampered := TJWTTestUtils.Base64UrlEncode('{"alg":"HS256","typ":"JWT","kid":"k2"}')
    + '.' + LParts[1] + '.' + LParts[2];
  Assert.AreEqual('k2', TMARSToken.KeyIdFromToken(LTampered));

  LVerifier := KeyParams(DUMMY_SECRET, 'k2', []);
  try
    Assert.IsFalse(IsVerifiedWith(LTampered, LVerifier), 'k2 has the very same secret');
  finally
    LVerifier.Free;
  end;
  LVerifier := KeyParams(OTHER_SECRET, 'k2', ['k1', DUMMY_SECRET]);
  try
    Assert.IsFalse(IsVerifiedWith(LTampered, LVerifier), 'k2 is the active key');
  finally
    LVerifier.Free;
  end;
end;

procedure TMARSJWT<T>.InvalidKeyIdRefusedOnBuild;
var
  LParams: TMARSParameters; // not inline vars: captured by the anonymous method below
  LToken: TMARSToken;
begin
  LParams := KeyParams(DUMMY_SECRET, 'bad kid!', []);
  try
    LToken := T.Create('', LParams);
    try
      Assert.WillRaise(
        procedure
        begin
          LToken.Build(LParams);
        end
      , EMARSException, 'invalid JWT.KeyId');
      Assert.IsEmpty(LToken.Token);
    finally
      LToken.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.PublicDefaultAsPreviousSecret;
var
  LTokenString: string;
var
  LIssued: T;
  LParams: TMARSParameters;
begin
  LIssued := T.Create('', nil);
  try
    LIssued.UserName := 'Andrea';
    LIssued.Build(TMARSTokenKey.Create('old', JWT_SECRET_PARAM_DEFAULT));
    LTokenString := LIssued.Token;
  finally
    LIssued.Free;
  end;

  LParams := KeyParams(DUMMY_SECRET, 'k2', ['old', JWT_SECRET_PARAM_DEFAULT]);
  try
    Assert.IsFalse(IsVerifiedWith(LTokenString, LParams), 'the public default is not a usable key');
    LParams.Values[JWT_ALLOWDEFAULTSECRET_PARAM] := True;
    Assert.IsTrue(IsVerifiedWith(LTokenString, LParams), 'unless explicitly allowed');
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.OnlyHS256Accepted;
var
  LParams: TMARSParameters;
var
  LSecret: string;
begin
  LSecret := DUMMY_SECRET + DUMMY_SECRET; // 64 bytes, long enough for HS512
  LParams := KeyParams(LSecret, '', []);
  try
    Assert.IsTrue(IsVerifiedWith(IssueToken(LParams), LParams), 'HS256 with the same secret');
    Assert.IsFalse(IsVerifiedWith(TJWTTestUtils.HS512Token(LSecret), LParams),
      'right secret, but the header must not choose the algorithm');
  finally
    LParams.Free;
  end;
end;

procedure TMARSJWT<T>.RS256NeverReachesTheRSAProvider;
var
  LParams: TMARSParameters;
{$IFNDEF FPC}
  LRSA: IJOSESignerRSA;
{$ENDIF}
var
  LForged: string;
begin
  // {"alg":"RS256","typ":"JWT"}.{"UserName":"Andrea","exp":87910736248}.not-a-signature
  LForged := 'eyJhbGciOiJSUzI1NiIsInR5cCI6IkpXVCJ9.eyJVc2VyTmFtZSI6IkFuZHJlYSIsImV4cCI6ODc5MTA3MzYyNDh9.bm90LWEtc2lnbmF0dXJl';
  LParams := KeyParams(DUMMY_SECRET, '', []);
  try
{$IFDEF FPC}
    Assert.IsFalse(IsVerifiedWith(LForged, LParams));
{$ELSE}
    LRSA := TJOSEProviders.RSA;
    TJOSEProviders.RSA := nil; // reaching it would raise EJOSEProvidersNotRegistered
    try
      Assert.IsFalse(IsVerifiedWith(LForged, LParams));
    finally
      TJOSEProviders.RSA := LRSA;
    end;
{$ENDIF}
  finally
    LParams.Free;
  end;
end;

{ TMARSmORMotJWT }

procedure TMARSmORMotJWT.mORMotJSON_Types;
var
  LClaimsValues: TDocVariantData;
  LArray: TTVarRecDynArray;
  LClaims: TMARSParameters;
  LClaim: TPair<string, TValue>;
  LClaimValue: TValue;
  payload: TDocVariantData;
var
  LJSONString: string;
  LJSONObject: TJSONObject;
  LADateTime_string: string;
  LADateTime_DateTime: TDateTime;
var
  LNow: TDateTime;
begin
  LNow := Now;

  LClaims := TMARSParameters.Create('Test');
  try
    LClaims.Values['ABoolean'] := True;
    LClaims.Values['ADateTime'] := LNow;

    LClaimsValues.Init([], dvArray);
    for LClaim in LClaims do
    begin
      LClaimsValues.AddItem(LClaim.Key);

      LClaimValue := LClaim.Value;
      LClaimsValues.AddItem(TValueAsVariant(LClaimValue));
    end;
    LClaimsValues.ToArrayOfConst(LArray);


    payload.InitObject(LArray,JSON_OPTIONS_FAST);
    LJSONString := UTF8ToString(payload.ToJSON);

    LJSONObject := TJSONObject.ParseJSONValue(LJSONString) as TJSONObject;
    try
      Assert.IsTrue(LJSONObject.P['ABoolean'] is TJSONBool);
      Assert.IsTrue(LJSONObject.P['ADateTime'] is TJSONString);
      LADateTime_string := LJSONObject.P['ADateTime'].Value;
      LADateTime_DateTime := JSONToDate(LADateTime_string);

      Assert.IsTrue( TTimeSpan.Subtract(LNow, LADateTime_DateTime).TotalSeconds < 1, 'ADateTime within second' );

    finally
      LJSONObject.Free;
    end;

  finally
    LClaims.Free;
  end;

end;

{ TMARSTokenTests }

procedure TMARSTokenTests.BaseClassBehavior;
var
  LToken: TMARSToken;
begin
  LToken := TMARSToken.Create('', nil);
  try
    LToken.Build('123456789012345678901234567890');

    Assert.IsNotNull(LToken);
    Assert.IsFalse(LToken.Token.IsEmpty and LToken.IsVerified, 'Token is empty but seemes verified');
  finally
    LToken.Free;
  end;
end;

procedure TMARSTokenTests.KeyIdFromMalformedTokens;
begin
  Assert.AreEqual('', TMARSToken.KeyIdFromToken(''));
  Assert.AreEqual('', TMARSToken.KeyIdFromToken('no-dots-at-all'));
  Assert.AreEqual('', TMARSToken.KeyIdFromToken('.payload.signature'), 'empty header');
  Assert.AreEqual('', TMARSToken.KeyIdFromToken('!!!.payload.signature'), 'not base64url');
  Assert.AreEqual('', TMARSToken.KeyIdFromToken(TJWTTestUtils.Base64UrlEncode('not json') + '.p.s'));
  Assert.AreEqual('', TMARSToken.KeyIdFromToken(TJWTTestUtils.Base64UrlEncode('{"alg":"HS256"}') + '.p.s'), 'no kid');
  Assert.AreEqual('', TMARSToken.KeyIdFromToken(TJWTTestUtils.Base64UrlEncode('{"alg":"HS256","kid":5}') + '.p.s'), 'kid not a string');
  Assert.AreEqual('k1', TMARSToken.KeyIdFromToken(TJWTTestUtils.Base64UrlEncode('{"alg":"HS256","kid":"k1"}') + '.p.s'));
end;

procedure TMARSTokenTests.ValidKeyIds;
begin
  Assert.IsTrue(TMARSToken.IsValidKeyId('k1'));
  Assert.IsTrue(TMARSToken.IsValidKeyId('2026-10_main.v2'));
  Assert.IsTrue(TMARSToken.IsValidKeyId(StringOfChar('a', 64)));
  Assert.IsFalse(TMARSToken.IsValidKeyId(''));
  Assert.IsFalse(TMARSToken.IsValidKeyId(StringOfChar('a', 65)));
  Assert.IsFalse(TMARSToken.IsValidKeyId('two words'));
  Assert.IsFalse(TMARSToken.IsValidKeyId('quote"'));
  Assert.IsFalse(TMARSToken.IsValidKeyId('perch' + #$00E9));
end;

type
  TFixedKeyProvider = class(TInterfacedObject, IMARSTokenKeyProvider)
  public
    function TryGetSigningKey(const AParameters: TMARSParameters; out AKey: TMARSTokenKey): Boolean;
    function GetVerificationKeys(const AParameters: TMARSParameters;
      const AKeyId: string): TArray<TMARSTokenKey>;
  end;

function TFixedKeyProvider.TryGetSigningKey(const AParameters: TMARSParameters;
  out AKey: TMARSTokenKey): Boolean;
begin
  AKey := TMARSTokenKey.Create('custom', 'a-secret-that-lives-somewhere-else');
  Result := True;
end;

function TFixedKeyProvider.GetVerificationKeys(const AParameters: TMARSParameters;
  const AKeyId: string): TArray<TMARSTokenKey>;
var
  LKey: TMARSTokenKey;
begin
  Result := [];
  if (AKeyId = 'custom') and TryGetSigningKey(AParameters, LKey) then
    Result := [LKey];
end;

procedure TMARSTokenTests.CustomKeyProvider;
var
  LNoParameters: TMARSParameters;
var
  LSaved: IMARSTokenKeyProvider;
  LIssued: TMARSToken;
  LVerified: TMARSmORMotJWTToken;
begin
  LNoParameters := nil;
  LSaved := TMARSToken.KeyProvider;
  TMARSToken.KeyProvider := TFixedKeyProvider.Create;
  try
    LIssued := {$IFDEF FPC}TMARSmORMotJWTToken{$ELSE}TMARSJOSEJWTToken{$ENDIF}.Create('', LNoParameters);
    try
      LIssued.UserName := 'Andrea';
      LIssued.Build(LNoParameters);
      Assert.AreEqual('custom', TMARSToken.KeyIdFromToken(LIssued.Token));

      // issued by one backend, verified by the other: same key ring, same "kid"
      LVerified := TMARSmORMotJWTToken.Create(LIssued.Token, LNoParameters);
      try
        Assert.IsTrue(LVerified.IsVerified, 'verified through the custom provider');
        Assert.AreEqual('Andrea', LVerified.UserName);
      finally
        LVerified.Free;
      end;
    finally
      LIssued.Free;
    end;
  finally
    TMARSToken.KeyProvider := LSaved;
  end;
end;

{ TMARSTokenSecretTests }

function TMARSTokenSecretTests.ParamsWith(const ASecret: string; const AAllowDefault: Boolean): TMARSParameters;
begin
  Result := TMARSParameters.Create('');
  if ASecret <> '' then
    Result.Values[JWT_SECRET_PARAM] := ASecret;
  if AAllowDefault then
    Result.Values[JWT_ALLOWDEFAULTSECRET_PARAM] := True;
end;

procedure TMARSTokenSecretTests.Setup;
begin
  FSavedPolicy := TMARSToken.DefaultSecretPolicy;
end;

procedure TMARSTokenSecretTests.TearDown;
begin
  TMARSToken.DefaultSecretPolicy := FSavedPolicy;
end;

procedure TMARSTokenSecretTests.ConfiguredSecretWins;
var
  LParams: TMARSParameters;
begin
  LParams := ParamsWith('my-own-secret');
  try
    TMARSToken.DefaultSecretPolicy := TMARSDefaultSecretPolicy.Refuse;
    Assert.AreEqual('my-own-secret', TMARSToken.SecretFromParameters(LParams));
    TMARSToken.DefaultSecretPolicy := TMARSDefaultSecretPolicy.Generate;
    Assert.AreEqual('my-own-secret', TMARSToken.SecretFromParameters(LParams));
  finally
    LParams.Free;
  end;
end;

procedure TMARSTokenSecretTests.RefuseWithoutSecret;
var
  LParams: TMARSParameters; // not an inline var: captured by the anonymous methods below
  LSecret: string;
begin
  TMARSToken.DefaultSecretPolicy := TMARSDefaultSecretPolicy.Refuse;
  LParams := ParamsWith('');
  try
    Assert.WillRaise(
      procedure
      begin
        TMARSToken.SecretFromParameters(LParams);
      end
    , EMARSException, 'missing secret');
    Assert.WillRaise(
      procedure
      begin
        TMARSToken.SecretFromParameters(nil);
      end
    , EMARSException, 'no parameters at all');
    Assert.IsFalse(TMARSToken.TrySecretFromParameters(LParams, LSecret), 'Try variant does not raise');
    Assert.IsEmpty(LSecret);
  finally
    LParams.Free;
  end;
end;

procedure TMARSTokenSecretTests.NoTokenNeedsNoSecret;
var
  LParams: TMARSParameters;
  LToken: TMARSmORMotJWTToken;
begin
  // applications not using JWT at all: the constructor used by the injection must not
  // require JWT.Secret when the request carries no token
  TMARSToken.DefaultSecretPolicy := TMARSDefaultSecretPolicy.Refuse;
  LParams := ParamsWith('');
  try
    LToken := TMARSmORMotJWTToken.Create('', LParams);
    try
      Assert.IsEmpty(LToken.Token);
      Assert.IsFalse(LToken.IsVerified);
    finally
      LToken.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMARSTokenSecretTests.IncomingTokenWithoutSecretStaysUnverified;
var
  LIssued: TMARSmORMotJWTToken;
  LParams: TMARSParameters;
  LToken: TMARSmORMotJWTToken;
begin
  // a valid token signed with the public default secret
  LIssued := TMARSmORMotJWTToken.Create('', JWT_SECRET_PARAM_DEFAULT, 'issuer', 1);
  try
    LIssued.UserName := 'Andrea';
    LIssued.Build(JWT_SECRET_PARAM_DEFAULT);
    Assert.IsNotEmpty(LIssued.Token);

    TMARSToken.DefaultSecretPolicy := TMARSDefaultSecretPolicy.Refuse;
    LParams := ParamsWith('');
    try
      // no secret available: no exception, but the token is never trusted
      LToken := TMARSmORMotJWTToken.Create(LIssued.Token, LParams);
      try
        Assert.AreEqual(LIssued.Token, LToken.Token);
        Assert.IsFalse(LToken.IsVerified, 'cannot be verified without a secret');
        Assert.IsEmpty(LToken.UserName, 'claims are not loaded');
      finally
        LToken.Free;
      end;
    finally
      LParams.Free;
    end;
  finally
    LIssued.Free;
  end;
end;

procedure TMARSTokenSecretTests.RefuseDefaultSecret;
var
  LParams: TMARSParameters;
begin
  TMARSToken.DefaultSecretPolicy := TMARSDefaultSecretPolicy.Refuse;
  LParams := ParamsWith(JWT_SECRET_PARAM_DEFAULT);
  try
    Assert.WillRaise(
      procedure
      begin
        TMARSToken.SecretFromParameters(LParams);
      end
    , EMARSException, 'the public default counts as not configured');
  finally
    LParams.Free;
  end;
end;

procedure TMARSTokenSecretTests.AllowDefaultSecretOptIn;
var
  LParams: TMARSParameters;
begin
  TMARSToken.DefaultSecretPolicy := TMARSDefaultSecretPolicy.Refuse;
  LParams := ParamsWith('', True);
  try
    Assert.AreEqual(JWT_SECRET_PARAM_DEFAULT, TMARSToken.SecretFromParameters(LParams), 'explicit opt-in');
  finally
    LParams.Free;
  end;
end;

procedure TMARSTokenSecretTests.GenerateIsStableWithinProcess;
var
  LParams: TMARSParameters;
  LFirst: string;
begin
  TMARSToken.DefaultSecretPolicy := TMARSDefaultSecretPolicy.Generate;
  LParams := ParamsWith('');
  try
    LFirst := TMARSToken.SecretFromParameters(LParams);
    Assert.IsTrue(Length(LFirst) >= 64, 'at least 32 random bytes');
    Assert.AreNotEqual(JWT_SECRET_PARAM_DEFAULT, LFirst);
    Assert.AreEqual(LFirst, TMARSToken.SecretFromParameters(LParams), 'same secret for the whole process');
    Assert.AreEqual(LFirst, TMARSToken.SecretFromParameters(nil), 'same secret without parameters');
    Assert.IsTrue(TMARSToken.GeneratedSecretInUse);
  finally
    LParams.Free;
  end;
end;

procedure TMARSTokenSecretTests.GeneratedSecretRoundTrip;
var
  LParams: TMARSParameters;
  LIssued: TMARSmORMotJWTToken;
  LVerified: TMARSmORMotJWTToken;
  LForged: TMARSmORMotJWTToken;
begin
  // a token issued under the Generate policy verifies in the same process
  TMARSToken.DefaultSecretPolicy := TMARSDefaultSecretPolicy.Generate;
  LParams := ParamsWith('');
  try
    LIssued := TMARSmORMotJWTToken.Create('', LParams);
    try
      LIssued.UserName := 'Andrea';
      LIssued.Build(TMARSToken.SecretFromParameters(LParams));
      Assert.IsNotEmpty(LIssued.Token);

      LVerified := TMARSmORMotJWTToken.Create(LIssued.Token, LParams);
      try
        Assert.IsTrue(LVerified.IsVerified, 'verified with the process secret');
        Assert.AreEqual('Andrea', LVerified.UserName);
      finally
        LVerified.Free;
      end;

      // and never with the public default
      LForged := TMARSmORMotJWTToken.Create(LIssued.Token, JWT_SECRET_PARAM_DEFAULT, 'MARS-Curiosity', 1);
      try
        Assert.IsFalse(LForged.IsVerified, 'the public default must not verify it');
      finally
        LForged.Free;
      end;
    finally
      LIssued.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMARSTokenSecretTests.RandomSecretsDiffer;
var
  LOne: string;
  LTwo: string;
begin
  LOne := GenerateRandomSecret;
  LTwo := GenerateRandomSecret;
  Assert.AreEqual(64, Length(LOne));
  Assert.AreNotEqual(LOne, LTwo);
  Assert.AreEqual(16, Length(GenerateRandomSecret(8)));
end;

type
  TMARSTokenClass = class of TMARSToken;

procedure TMARSTokenTests.AsymmetricTokensAcrossBackends;

  function Issue(const AClass: TMARSTokenClass; const AParameters: TMARSParameters): string;
  var
    LToken: TMARSToken;
  begin
    LToken := AClass.Create('', AParameters);
    try
      LToken.UserName := 'Andrea';
      LToken.Build(AParameters);
      Result := LToken.Token;
    finally
      LToken.Free;
    end;
  end;

  function Verifies(const AClass: TMARSTokenClass; const AToken: string; const AParameters: TMARSParameters): Boolean;
  var
    LToken: TMARSToken;
  begin
    LToken := AClass.Create(AToken, AParameters);
    try
      Result := LToken.IsVerified and (LToken.UserName = 'Andrea');
    finally
      LToken.Free;
    end;
  end;

var
  LPrivateKey, LPublicKey: string;
var
  LAlgorithm: string;
  LParams: TMARSParameters;
begin
{$IFNDEF FPC}
  if not TMARSJOSEJWTToken.AsymmetricProviderRegistered then
  begin
    Assert.Pass('JOSE has no providers for the asymmetric algorithms');
    Exit;
  end;

  for LAlgorithm in [JWT_ALGORITHM_RS256, JWT_ALGORITHM_PS256, JWT_ALGORITHM_ES256] do
  begin
    TJWTTestUtils.KeyPair(LAlgorithm, 1, LPrivateKey, LPublicKey);
    LParams := TMARSParameters.Create('');
    try
      LParams.Values[JWT_ALGORITHM_PARAM] := LAlgorithm;
      LParams.Values[JWT_PRIVATEKEY_PARAM] := LPrivateKey;
      LParams.Values[JWT_PUBLICKEY_PARAM] := LPublicKey;
      Assert.IsTrue(Verifies(TMARSJOSEJWTToken, Issue(TMARSmORMotJWTToken, LParams), LParams), LAlgorithm + ': mORMot to JOSE');
      Assert.IsTrue(Verifies(TMARSmORMotJWTToken, Issue(TMARSJOSEJWTToken, LParams), LParams), LAlgorithm + ': JOSE to mORMot');
    finally
      LParams.Free;
    end;
  end;
{$ENDIF}
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSTokenSecretTests);
  TDUnitX.RegisterTestFixture(TMARSmORMotJWT);
  {$IFNDEF FPC}TDUnitX.RegisterTestFixture(TMARSJOSEJWT);{$ENDIF}
  TDUnitX.RegisterTestFixture(TMARSTokenTests);
end.
