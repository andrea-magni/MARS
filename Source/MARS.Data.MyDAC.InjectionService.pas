(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Data.MyDAC.InjectionService;

{$I MARS.inc}

{$IFDEF MARS_MYDAC}

interface

uses
  Classes, SysUtils, Rtti
  , MARS.Core.Injection
  , MARS.Core.Injection.Interfaces
  , MARS.Core.Injection.Types
  , MARS.Core.Activation.Interfaces
;

type
  TMARSMyDACInjectionService = class(TInterfacedObject, IMARSInjectionService)
  public
    procedure GetValue(const ADestination: TRttiObject;
      const AActivation: IMARSActivation; out AValue: TInjectionValue);

    const MyDAC_ConnectionDefName_PARAM = 'MyDAC.ConnectionDefName';
    const MyDAC_ConnectionExpandMacros_PARAM = 'MyDAC.ConnectionExpandMacros';
    const MyDAC_ConnectionDefName_PARAM_DEFAULT = 'MAIN_DB';
    const MyDAC_ConnectionExpandMacros_PARAM_DEFAULT = False;

    class function GetConnectionDefName(const ADestination: TRttiObject;
      const AActivation: IMARSActivation): string;
  end;

implementation

uses
  Data.DB
, MARS.Rtti.Utils
, MARS.Core.Application.Interfaces
, MyAccess
, MARS.Data.MyDAC
;


{ TMARSMyDACInjectionService }

class function TMARSMyDACInjectionService.GetConnectionDefName(
  const ADestination: TRttiObject;
  const AActivation: IMARSActivation): string;
begin
  Result := TMARSMyDAC.ConnectionDefNameFor(ADestination, AActivation, 'MyDAC');
end;

procedure TMARSMyDACInjectionService.GetValue(const ADestination: TRttiObject;
  const AActivation: IMARSActivation; out AValue: TInjectionValue);
begin
  if ADestination.GetRttiType.IsObjectOfType(TMyConnection) then
    AValue := TInjectionValue.Create(
      TMARSMyDAC.CreateConnectionByDefName(GetConnectionDefName(ADestination, AActivation), AActivation)
    )
  else if ADestination.GetRttiType.IsObjectOfType(TMARSMyDAC) then
    AValue := TInjectionValue.Create(
      TMARSMyDAC.Create(GetConnectionDefName(ADestination, AActivation), AActivation)
    );
end;

procedure RegisterServices;
begin
  TMARSInjectionServiceRegistry.Instance.RegisterService(
    function :IMARSInjectionService
    begin
      Result := TMARSMyDACInjectionService.Create;
    end
  , function (const ADestination: TRttiObject): Boolean
    var
      LType: TRttiType;
    begin
      Result := ((ADestination is TRttiParameter) or (ADestination is TRttiField) or (ADestination is TRttiProperty));
      if Result then
      begin
        LType := ADestination.GetRttiType;
        Result := LType.IsObjectOfType(TMyConnection)
          or LType.IsObjectOfType(TMARSMyDAC);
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
