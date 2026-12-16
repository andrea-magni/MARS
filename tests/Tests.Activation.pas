unit Tests.Activation;

{$I MARS.inc}

interface

uses
  System.Classes, System.SysUtils, System.Rtti, System.Types, System.TypInfo, System.Contnrs
, DUnitX.TestFramework{$IFNDEF FPC}, Delphi.Mocks{$ENDIF} // FPC: no Delphi.Mocks, a fake activation
, MARS.Core.Activation, MARS.Core.Activation.Interfaces
;

{$I MARS.FPC.RTTI.inc}

type
  // Delphi.Mocks keeps the instance alive as long as the TMock: hold the TMock
  TActivationMock = {$IFDEF FPC}IMARSActivation{$ELSE}TMock<IMARSActivation>{$ENDIF};

  [TestFixture('Activation')]
  TMARSActivationFixture = class
  private
    FTempObjs: TObjectList;
    procedure AddToTempObjs(const AObj: TObject);
    procedure FreeAll;
  protected
    function MockActivation(const APrototypeURL, AActualURL: string): TActivationMock;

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
  System.IOUtils
, MARS.Core.Utils, MARS.Core.URL, MARS.Core.Attributes
{$IFDEF FPC}
, System.Diagnostics, MARS.Core.Token, MARS.Core.Engine.Interfaces, MARS.Core.Application.Interfaces
, Mock.IMARSRequest
{$ELSE}
, MARS.http.Server.Indy, Web.HTTPApp, IdCustomHTTPServer
{$ENDIF}
, MARS.Core.RequestAndResponse.Interfaces
, MARS.Core.JSON
;

{$IFDEF FPC}
type
  // what MockActivation sets up with Delphi.Mocks: the URLs and the request
  TFakeActivation = class(TInterfacedObject, IMARSActivation)
  private
    FURLPrototype, FURL: TMARSURL;
    FRequest: IMARSRequest;
  public
    constructor Create(const AURLPrototype, AURL: TMARSURL; const ARequest: IMARSRequest);
    procedure AddToContext(AValue: TValue);
    function HasToken: Boolean;
    procedure Invoke;
    function GetId: string;
    function GetApplication: IMARSApplication;
    function GetEngine: IMARSEngine;
    function GetInvocationTime: TStopwatch;
    function GetSetupTime: TStopwatch;
    function GetTeardownTime: TStopwatch;
    function GetSerializationTime: TStopwatch;
    function GetMethod: TRttiMethod;
    function GetMethodReturnType: TRttiType;
    function GetMethodArguments: TArray<TValue>;
    function GetMethodAttributes: TArray<TCustomAttribute>;
    function GetMethodResult: TValue;
    function GetRequest: IMARSRequest;
    function GetResource: TRttiType;
    function GetResourceAttributes: TArray<TCustomAttribute>;
    function GetResourceInstance: TObject;
    function GetResourcePath: string;
    function GetResponse: IMARSResponse;
    function GetURL: TMARSURL;
    function GetURLPrototype: TMARSURL;
    function GetToken: TMARSToken;
    function GetEndpointName: string;
  end;

constructor TFakeActivation.Create(const AURLPrototype, AURL: TMARSURL; const ARequest: IMARSRequest);
begin
  inherited Create;
  FURLPrototype := AURLPrototype;
  FURL := AURL;
  FRequest := ARequest;
end;

procedure TFakeActivation.AddToContext(AValue: TValue); begin end;
function TFakeActivation.HasToken: Boolean; begin Result := False; end;
procedure TFakeActivation.Invoke; begin end;
function TFakeActivation.GetId: string; begin Result := ''; end;
function TFakeActivation.GetApplication: IMARSApplication; begin Result := nil; end;
function TFakeActivation.GetEngine: IMARSEngine; begin Result := nil; end;
function TFakeActivation.GetInvocationTime: TStopwatch; begin Result := Default(TStopwatch); end;
function TFakeActivation.GetSetupTime: TStopwatch; begin Result := Default(TStopwatch); end;
function TFakeActivation.GetTeardownTime: TStopwatch; begin Result := Default(TStopwatch); end;
function TFakeActivation.GetSerializationTime: TStopwatch; begin Result := Default(TStopwatch); end;
function TFakeActivation.GetMethod: TRttiMethod; begin Result := nil; end;
function TFakeActivation.GetMethodReturnType: TRttiType; begin Result := nil; end;
function TFakeActivation.GetMethodArguments: TArray<TValue>; begin Result := nil; end;
function TFakeActivation.GetMethodAttributes: TArray<TCustomAttribute>; begin Result := nil; end;
function TFakeActivation.GetMethodResult: TValue; begin Result := TValue.Empty; end;
function TFakeActivation.GetRequest: IMARSRequest; begin Result := FRequest; end;
function TFakeActivation.GetResource: TRttiType; begin Result := nil; end;
function TFakeActivation.GetResourceAttributes: TArray<TCustomAttribute>; begin Result := nil; end;
function TFakeActivation.GetResourceInstance: TObject; begin Result := nil; end;
function TFakeActivation.GetResourcePath: string; begin Result := ''; end;
function TFakeActivation.GetResponse: IMARSResponse; begin Result := nil; end;
function TFakeActivation.GetURL: TMARSURL; begin Result := FURL; end;
function TFakeActivation.GetURLPrototype: TMARSURL; begin Result := FURLPrototype; end;
function TFakeActivation.GetToken: TMARSToken; begin Result := nil; end;
function TFakeActivation.GetEndpointName: string; begin Result := ''; end;
{$ENDIF}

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
var
  LActivation: TActivationMock;
  LFileName, LQuery1, LQueryString: string;
  LValue: TValue;
begin
  LActivation := MockActivation(
    'http://localhost:8080/rest/default/helloworld/{filename}'
  , 'http://localhost:8080/rest/default/helloworld/myfile.txt?query1=value1&query2=value2'
  );

  LFileName := TMARSActivation.GetValueByName('PathParam_filename', LActivation).ToString();
  Assert.AreEqual('myfile.txt', LFileName);

  LQuery1 := TMARSActivation.GetValueByName('QueryParam_query1', LActivation).ToString();
  Assert.AreEqual('value1', LQuery1);

  LValue := TMARSActivation.GetValueByName('Request_QueryString', LActivation);
  LQueryString := LValue.ToString();
  Assert.AreEqual('query1=value1&query2=value2', LQueryString);
end;

procedure TMARSActivationFixture.MissingParamsGiveAnEmptyValue;
var
  LContext: TRttiContext;
  LParam: TRttiParameter;
  LValue: TValue;
  LChecked: Integer;
  LMock: TActivationMock;
  LActivation: IMARSActivation;
  LAttribute: TCustomAttribute;
begin
  LChecked := 0;
  // none of the three parameters is in the request
  LMock := MockActivation(
    'http://localhost:8080/rest/default/helloworld'
  , 'http://localhost:8080/rest/default/helloworld?other=1'
  );
  LActivation := LMock{$IFNDEF FPC}.Instance{$ENDIF};

  for LParam in LContext.GetType(TMissingParamsTarget).GetMethod('Method').GetParameters do
    for LAttribute in LParam.GetAttributes do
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

function TMARSActivationFixture.MockActivation(const APrototypeURL, AActualURL: string): TActivationMock;
var
  LURLPrototype, LURL: TMARSURL;
{$IFNDEF FPC}
  LRequestInfo: TIdHttpRequestInfo;
  LResponseInfo: TIdHttpResponseInfo;
  LWebRequest: TMARSIdHTTPAppRequest;
  LRequest: IMARSRequest;
{$ENDIF}
begin
  LURLPrototype := TMARSURL.Create(APrototypeURL);
  AddToTempObjs(LURLPrototype);
  LURL := TMARSURL.Create(AActualURL);
  AddToTempObjs(LURL);
{$IFDEF FPC}
  Result := TFakeActivation.Create(LURLPrototype, LURL, TMARSRequestMock.Create('GET', AActualURL, [], ''));
{$ELSE}

  LRequestInfo := TIdHttpRequestInfo.Create(nil);
  AddToTempObjs(LRequestInfo);
  LRequestInfo.QueryParams := AActualURL.Substring(AActualURL.IndexOf('?') + 1); // 'query1=value1&query2=value2';
  LResponseInfo := nil;

  LWebRequest := TMARSIdHTTPAppRequest.Create(nil, LRequestInfo, LResponseInfo);
  AddToTempObjs(LWebRequest);
  LRequest := TMARSWebRequest.Create(LWebRequest) as IMARSRequest;

  Result := TMock<IMARSActivation>.Create;
  with Result.Setup do
  begin
    AllowRedefineBehaviorDefinitions := True;
    WillReturn(LURLPrototype).When.GetUrLPrototype;
    WillReturn(LURL).When.GetURL;
    WillReturn(TValue.From<IMARSRequest>(LRequest)).When.GetRequest;
  end;
{$ENDIF}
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
