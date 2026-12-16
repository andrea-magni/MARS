(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Data.SDAC.InjectionService;

{$I MARS.inc}

{$IFDEF MARS_SDAC}

interface

uses
  Classes, SysUtils, Rtti
  , MARS.Core.Injection
  , MARS.Core.Injection.Interfaces
  , MARS.Core.Injection.Types
  , MARS.Core.Activation.Interfaces
;

type
  TMARSSDACInjectionService = class(TInterfacedObject, IMARSInjectionService)
  public
    procedure GetValue(const ADestination: TRttiObject;
      const AActivation: IMARSActivation; out AValue: TInjectionValue);

    const SDAC_ConnectionDefName_PARAM = 'SDAC.ConnectionDefName';
    const SDAC_ConnectionExpandMacros_PARAM = 'SDAC.ConnectionExpandMacros';
    const SDAC_ConnectionDefName_PARAM_DEFAULT = 'MAIN_DB';
    const SDAC_ConnectionExpandMacros_PARAM_DEFAULT = False;

    class function GetConnectionDefName(const ADestination: TRttiObject;
      const AActivation: IMARSActivation): string;
  end;

implementation

uses
  Data.DB
, MARS.Rtti.Utils
, MARS.Core.Application.Interfaces
, MSAccess
, MARS.Data.SDAC
;


{ TMARSSDACInjectionService }

class function TMARSSDACInjectionService.GetConnectionDefName(
  const ADestination: TRttiObject;
  const AActivation: IMARSActivation): string;
begin
  Result := TMARSSDAC.ConnectionDefNameFor(ADestination, AActivation, 'SDAC');
end;

procedure TMARSSDACInjectionService.GetValue(const ADestination: TRttiObject;
  const AActivation: IMARSActivation; out AValue: TInjectionValue);
begin
  if ADestination.GetRttiType.IsObjectOfType(TMSConnection) then
    AValue := TInjectionValue.Create(
      TMARSSDAC.CreateConnectionByDefName(GetConnectionDefName(ADestination, AActivation), AActivation)
    )
  else if ADestination.GetRttiType.IsObjectOfType(TMARSSDAC) then
    AValue := TInjectionValue.Create(
      TMARSSDAC.Create(GetConnectionDefName(ADestination, AActivation), AActivation)
    );
end;

procedure RegisterServices;
begin
  TMARSInjectionServiceRegistry.Instance.RegisterService(
    function :IMARSInjectionService
    begin
      Result := TMARSSDACInjectionService.Create;
    end
  , function (const ADestination: TRttiObject): Boolean
    var
      LType: TRttiType;
    begin
      Result := ((ADestination is TRttiParameter) or (ADestination is TRttiField) or (ADestination is TRttiProperty));
      if Result then
      begin
        LType := ADestination.GetRttiType;
        Result := LType.IsObjectOfType(TMSConnection)
          or LType.IsObjectOfType(TMARSSDAC);
      end;
    end
  );
end;

initialization
  RegisterServices;

{$ELSE}
interface
implementation
{$ENDIF}

end.
