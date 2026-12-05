unit Tests.Activation;

interface

uses
  Classes, SysUtils, Rtti, Types, TypInfo, Contnrs
, DUnitX.TestFramework, Delphi.Mocks
, MARS.Core.Activation, MARS.Core.Activation.Interfaces
;

type
  [TestFixture('Activation')]
  TMARSActivationFixture = class
  private
    FTempObjs: TObjectList;
    procedure AddToTempObjs(const AObj: TObject);
    procedure FreeAll;
  protected
    function MockActivation(const APrototypeURL, AActualURL: string): TMock<IMARSActivation>;

  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;

    [Test]
    procedure GetValueByName;
    [Test]
    procedure MissingParamsGiveAnEmptyValue;
  end;

implementation


uses
  IOUtils
, MARS.Core.Utils, MARS.Core.URL, MARS.Core.Attributes
, MARS.http.Server.Indy, Web.HTTPApp, IdCustomHTTPServer
, MARS.Core.RequestAndResponse.Interfaces
, MARS.Core.JSON
;

type
  TMissingParamsTarget = class
  public
    procedure Method([QueryParam] q: Integer; [FormParam] f: string; [FormParams] fs: string);
  end;

{ TMissingParamsTarget }

procedure TMissingParamsTarget.Method(q: Integer; f: string; fs: string);
begin
end;

{ TMARSActivationFixture }

procedure TMARSActivationFixture.AddToTempObjs(const AObj: TObject);
begin
   FTempObjs.Add(AObj);
end;

procedure TMARSActivationFixture.FreeAll;
begin
  FreeAndNil(FTempObjs);
end;

procedure TMARSActivationFixture.GetValueByName;
begin
  var LActivation := MockActivation(
    'http://localhost:8080/rest/default/helloworld/{filename}'
  , 'http://localhost:8080/rest/default/helloworld/myfile.txt?query1=value1&query2=value2'
  );

  var LFileName := TMARSActivation.GetValueByName('PathParam_filename', LActivation).ToString();
  Assert.AreEqual('myfile.txt', LFileName);

  var LQuery1 := TMARSActivation.GetValueByName('QueryParam_query1', LActivation).ToString();
  Assert.AreEqual('value1', LQuery1);

  var LValue := TMARSActivation.GetValueByName('Request_QueryString', LActivation);
  var LQueryString := LValue.ToString();
  Assert.AreEqual('query1=value1&query2=value2', LQueryString);
end;

procedure TMARSActivationFixture.MissingParamsGiveAnEmptyValue;
var
  LContext: TRttiContext;
  LParam: TRttiParameter;
  LValue: TValue;
  LChecked: Integer;
begin
  LChecked := 0;
  // none of the three parameters is in the request
  var LActivation := MockActivation(
    'http://localhost:8080/rest/default/helloworld'
  , 'http://localhost:8080/rest/default/helloworld?other=1'
  ).Instance;

  for LParam in LContext.GetType(TMissingParamsTarget).GetMethod('Method').GetParameters do
    for var LAttribute in LParam.GetAttributes do
      if LAttribute is ContextAttribute then
      begin
        // a variable that already holds a value, as the stack of the caller can (#361)
        LValue := 'stale';
        LValue := ContextAttribute(LAttribute).GetValue(LParam, LActivation);
        Assert.IsTrue(LValue.IsEmpty, LParam.Name + ' should be empty, it is ' + LValue.ToString);
        Inc(LChecked);
      end;
  Assert.AreEqual(3, LChecked, 'parameters checked');
end;

function TMARSActivationFixture.MockActivation(const APrototypeURL, AActualURL: string): TMock<IMARSActivation>;
begin
  var LURLPrototype := TMARSURL.Create(APrototypeURL);
  AddToTempObjs(LURLPrototype);
  var LURL := TMARSURL.Create(AActualURL);
  AddToTempObjs(LURL);

  var LRequestInfo: TIdHttpRequestInfo := TIdHttpRequestInfo.Create(nil);
  AddToTempObjs(LRequestInfo);
  LRequestInfo.QueryParams := AActualURL.Substring(AActualURL.IndexOf('?') + 1); // 'query1=value1&query2=value2';
  var LResponseInfo: TIdHttpResponseInfo := nil;

  var LWebRequest := TMARSIdHTTPAppRequest.Create(nil, LRequestInfo, LResponseInfo);
  AddToTempObjs(LWebRequest);
  var LRequest := TMARSWebRequest.Create(LWebRequest) as IMARSRequest;

  Result := TMock<IMARSActivation>.Create;
  with Result.Setup do
  begin
    AllowRedefineBehaviorDefinitions := True;
    WillReturn(LURLPrototype).When.GetUrLPrototype;
    WillReturn(LURL).When.GetURL;
    WillReturn(TValue.From<IMARSRequest>(LRequest)).When.GetRequest;
  end;
end;

procedure TMARSActivationFixture.Setup;
begin
  FTempObjs := TObjectList.Create(True);
end;

procedure TMARSActivationFixture.Teardown;
begin
  FreeAll;
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSActivationFixture);

end.
