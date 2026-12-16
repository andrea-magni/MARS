(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Core.Token.Resource;

{$I MARS.inc}

interface

uses
  System.Classes, System.SysUtils
, MARS.Core.Registry, MARS.Core.Classes
, MARS.Core.Application.Interfaces, MARS.Core.Activation.Interfaces
, MARS.Core.Attributes
, MARS.Core.MediaType, MARS.Core.Token.ReadersAndWriters, MARS.Core.Token
, MARS.Core.URL, MARS.Metadata.Attributes
;

{$I MARS.FPC.RTTI.inc}

type
  TCredentials = record
    username: string;
    password: string;
    constructor Create(const AUserName: string; const APassword: string);
  end;

  [Produces(TMediaType.APPLICATION_JSON)]
  TMARSTokenResource = class
  private
  protected
    [Context] Token: TMARSToken;
    [Context] App: IMARSApplication;
    [Context] URL: TMARSURL;
    [Context] AActivation: IMARSActivation;
    function Authenticate(const AUserName, APassword: string): Boolean; virtual;
    procedure BeforeLogin(const AUserName, APassword: string); virtual;
    procedure AfterLogin(const AUserName, APassword: string); virtual;

    procedure BeforeLogout(); virtual;
    procedure AfterLogout(); virtual;
    function GetCredentials(): TCredentials; virtual;
  public
    [GET, IsReference]
    function GetCurrent: TMARSToken;

    // the credentials are read by GetCredentials (form fields username and password):
    // MetaRequestBody documents them (OpenAPI)
    [POST, Consumes(TMediaType.APPLICATION_FORM_URLENCODED_TYPE), IsReference
    , MetaRequestBody('MARS.Core.Token.Resource.TCredentials', 'Credentials: username and password')]
    function DoLogin: TMARSToken;

    [DELETE, IsReference]
    function Logout: TMARSToken;
  end;


implementation

uses
  System.DateUtils
, MARS.Utils.JWT, MARS.Core.Exceptions
;

{ TMARSTokenResource }

procedure TMARSTokenResource.AfterLogin(const AUserName, APassword: string);
begin

end;

procedure TMARSTokenResource.AfterLogout;
begin

end;

function TMARSTokenResource.Authenticate(const AUserName, APassword: string): Boolean;
begin
{$IFDEF DEBUG}
  // a stub to try a new project: the password is the current hour (0-23)
  Result := SameText(APassword, IntToStr(HourOf(Now)));
{$ELSE}
  // never in a RELEASE build: a server deployed without its own Authenticate would be open
  raise EMARSException.CreateFmt('%s does not check the credentials: override Authenticate'
    + ' (the demo implementation of TMARSTokenResource works in DEBUG builds only)', [ClassName]);
{$ENDIF}

  if Result then
  begin
    Token.UserName := AUserName;
    if SameText(AUserName, 'admin') then
      Token.Roles := TArray<string>.Create('standard', 'admin')
    else
      Token.Roles := TArray<string>.Create('standard');
  end;
end;

procedure TMARSTokenResource.BeforeLogin(const AUserName, APassword: string);
begin

end;

procedure TMARSTokenResource.BeforeLogout;
begin

end;

function TMARSTokenResource.DoLogin(): TMARSToken;
var
  LCredentials: TCredentials;
  LUserName, LPassword: string;
begin
  LCredentials := GetCredentials();
  LUserName := LCredentials.username;
  LPassword := LCredentials.password;

  BeforeLogin(LUserName, LPassword);
  try
    // a new login starts from nothing: the claims of the token the request came with (another
    // user, or the same one before a change) are not carried into the new token
    Token.Claims.Clear;
    if Authenticate(LUserName, LPassword) then
    begin
      Token.Build(App.Parameters);
      Result := Token;
    end
    else
    begin
      Token.Clear;
      Result := Token;
    end;
  finally
    AfterLogin(LUserName, LPassword);
  end;
end;

function TMARSTokenResource.GetCredentials: TCredentials;
begin
  Result := TCredentials.Create(
    AActivation.Request.GetFormParamValue('username')
  , AActivation.Request.GetFormParamValue('password')
  );
end;

function TMARSTokenResource.GetCurrent: TMARSToken;
begin
  Result := Token;
end;

function TMARSTokenResource.Logout: TMARSToken;
begin
  BeforeLogout();
  try
    Token.Clear;
    Result := Token;
  finally
    AfterLogout();
  end;
end;

{ TCredentials }

constructor TCredentials.Create(const AUserName, APassword: string);
begin
  username := AUserName;
  password := APassword;
end;

initialization
  // named by [MetaRequestBody] of DoLogin
  RegisterMetaType('MARS.Core.Token.Resource.TCredentials', TypeInfo(TCredentials));

end.
