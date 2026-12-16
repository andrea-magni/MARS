(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Core.Activation.InjectionService;

{$I MARS.inc}

interface

uses
  System.Classes, System.SysUtils, System.Rtti, System.TypInfo
, MARS.Core.Injection, MARS.Core.Injection.Interfaces, MARS.Core.Injection.Types
, MARS.Core.Activation.Interfaces
;

type
  TMARSActivationInjectionService = class(TInterfacedObject, IMARSInjectionService)
  public
    procedure GetValue(const ADestination: TRttiObject; const AActivation: IMARSActivation;
      out AValue: TInjectionValue);
  end;

implementation

uses
  MARS.Rtti.Utils
, MARS.Core.Token, MARS.Core.URL
, MARS.Core.Engine.Interfaces
, MARS.Core.Application.Interfaces
, MARS.Core.Attributes
, MARS.Core.RequestAndResponse.Interfaces
;

{ TMARSActivationInjectionService }

procedure TMARSActivationInjectionService.GetValue(const ADestination: TRttiObject;
  const AActivation: IMARSActivation; out AValue: TInjectionValue);
var
  LType: TRttiType;
  LParam: RequestParamAttribute;
  LParams: RequestParamsAttribute;
  LConfigParam: ConfigParamAttribute;
begin
  LType := ADestination.GetRttiType;
  // Linux64 with $A8 or lower (i.e. a project option): a TValue captured by an anonymous method sits at an 8-byte
  // boundary of the closure frame, while the RTL ($A16) writes it with vmovaps, an access violation on real x86-64
  // CPUs: the closures capture only references
  LParam := nil;
  LParams := nil;
  LConfigParam := nil;

  if ADestination.HasAttribute<RequestParamAttribute>(
    procedure (AParam: RequestParamAttribute)
    begin
      LParam := AParam;
    end
  ) then
    AValue := TInjectionValue.Create(LParam.GetValue(ADestination, AActivation), ADestination.HasAttribute<IsReference>)

  else if ADestination.HasAttribute<RequestParamsAttribute>(
    procedure (AParam: RequestParamsAttribute)
    begin
      LParams := AParam;
    end
  ) then
    AValue := TInjectionValue.Create(LParams.GetValue(ADestination, AActivation), ADestination.HasAttribute<IsReference>)

  else if ADestination.HasAttribute<ConfigParamAttribute>(
    procedure (AParam: ConfigParamAttribute)
    begin
      LConfigParam := AParam;
    end
  ) then
    AValue := TInjectionValue.Create(LConfigParam.GetValue(ADestination, AActivation), False)

  else if (LType is TRttiInterfaceType) and (LType.Handle = TypeInfo(IMARSRequest)) then
    AValue := TInjectionValue.Create(TValue.From<IMARSRequest>(AActivation.Request), True)
  else if (LType is TRttiInterfaceType) and (LType.Handle = TypeInfo(IMARSResponse)) then
    AValue := TInjectionValue.Create(TValue.From<IMARSResponse>(AActivation.Response), True)
  else if (LType.IsObjectOfType(TMARSURL)) then
    AValue := TInjectionValue.Create(AActivation.URL, True)
  else if (LType is TRttiInterfaceType) and (LType.Handle = TypeInfo(IMARSEngine)) then
    AValue := TInjectionValue.Create(TValue.From<IMARSEngine>(AActivation.Engine), True)
  else if (LType is TRttiInterfaceType) and (LType.Handle = TypeInfo(IMARSApplication)) then
    AValue := TInjectionValue.Create(TValue.From<IMARSApplication>(AActivation.Application), True)
  else if (LType is TRttiInterfaceType) and (LType.Handle = TypeInfo(IMARSActivation)) then
    AValue := TInjectionValue.Create(TValue.From<IMARSActivation>(AActivation), True);
end;


procedure RegisterServices;
begin
  TMARSInjectionServiceRegistry.Instance.RegisterService(
    function :IMARSInjectionService
    begin
      Result := TMARSActivationInjectionService.Create;
    end
  , function (const ADestination: TRttiObject): Boolean
    var
      LType: TRttiType;
    begin
      Result := ((ADestination is TRttiParameter) or (ADestination is TRttiField) or (ADestination is TRttiProperty));
      if Result then
      begin
        LType := ADestination.GetRttiType;
        Result :=
          ADestination.HasAttribute<ContextAttribute>
          or ADestination.HasAttribute<ConfigParamAttribute>
          or (LType.Handle = TypeInfo(IMARSRequest))

//          or (LType.Handle = TypeInfo(TMARSHeaders))
//          or (LType.Handle = TypeInfo(TMARSCookies))
//          or (LType.Handle = TypeInfo(TMARSQueryParams))

          or (LType.Handle = TypeInfo(IMARSResponse))
          or LType.IsObjectOfType(TMARSURL)
          or (LType.Handle = TypeInfo(IMARSEngine))
          or (LType.Handle = TypeInfo(IMARSApplication))
          or (LType.Handle = TypeInfo(IMARSActivation));
      end;
    end
  );
end;

initialization
  RegisterServices;

end.
