(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Data.Access;

// What the data access classes (TMARSFireDAC, TMARSSQLdb, TMARSIBDAC, TMARSMyDAC, TMARSSDAC, TMARSUniDAC) have
// in common: the connection definition and the activation, the values of the request for parameters
// and macros (and the custom providers of values), the [Connection] attribute and how an injection
// service picks the connection definition.

{$I MARS.inc}

interface

uses {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}
  System.Classes, System.SysUtils, System.Rtti, Data.DB
, MARS.Core.Activation.Interfaces
;

type
  // the connection definition of what is injected: on the field, property or parameter, else on the
  // method, else on the resource
  ConnectionAttribute = class(TCustomAttribute)
  private
    FConnectionDefName: string;
    FExpandMacros: Boolean;
  public
    constructor Create(AConnectionDefName: string; const AExpandMacros: Boolean = False);
    property ConnectionDefName: string read FConnectionDefName;
    property ExpandMacros: Boolean read FExpandMacros;
  end;

  TContextValueProviderProc = reference to procedure (const AActivation: IMARSActivation;
    const AName: string; const ADesiredType: TFieldType; out AValue: TValue);

  TMARSDataAccess = class
  private
    FConnectionDefName: string;
    FActivation: IMARSActivation;
    class var FContextValueProviders: TArray<TContextValueProviderProc>;
  protected
    // descendants close their connection before the name changes
    procedure SetConnectionDefName(const Value: string); virtual;
  public
    const PARAM_AND_MACRO_DELIMITER = '_';
    const ConnectionDefName_PARAM_DEFAULT = 'MAIN_DB';

    constructor Create(const AConnectionDefName: string; const AActivation: IMARSActivation = nil); virtual;

    // the value of the request with that name (PathParam_id, QueryParam_name...), else the one of
    // the providers (of all the data access classes)
    class function GetContextValue(const AName: string; const AActivation: IMARSActivation;
      const ADesiredType: TFieldType = ftUnknown): TValue; virtual;
    class procedure AddContextValueProvider(const AContextValueProviderProc: TContextValueProviderProc);

    // the connection definition of what is injected in ADestination: the [Connection] attribute,
    // else the application parameters <ASliceName>.ConnectionDefName (default MAIN_DB) and
    // <ASliceName>.ConnectionExpandMacros (the name is a value of the request, see GetContextValue)
    class function ConnectionDefNameFor(const ADestination: TRttiObject; const AActivation: IMARSActivation;
      const ASliceName: string): string;

    function SetName<T: TComponent>(const AComponent: T; const AName: string): T;

    property ConnectionDefName: string read FConnectionDefName write SetConnectionDefName;
    property Activation: IMARSActivation read FActivation;
  end;

implementation

uses
  MARS.Rtti.Utils, MARS.Core.Activation, MARS.Core.Application.Interfaces
;

{ ConnectionAttribute }

constructor ConnectionAttribute.Create(AConnectionDefName: string; const AExpandMacros: Boolean);
begin
  inherited Create;
  FConnectionDefName := AConnectionDefName;
  FExpandMacros := AExpandMacros;
end;

{ TMARSDataAccess }

constructor TMARSDataAccess.Create(const AConnectionDefName: string; const AActivation: IMARSActivation);
begin
  inherited Create;
  ConnectionDefName := AConnectionDefName;
  FActivation := AActivation;
end;

procedure TMARSDataAccess.SetConnectionDefName(const Value: string);
begin
  FConnectionDefName := Value;
end;

class function TMARSDataAccess.GetContextValue(const AName: string; const AActivation: IMARSActivation;
  const ADesiredType: TFieldType): TValue;
var
  LCustomProvider: TContextValueProviderProc;
begin
  Result := TMARSActivation.GetValueByName(AName, AActivation);

  if Result.IsEmpty then // last chance, custom injection
    for LCustomProvider in FContextValueProviders do
      LCustomProvider(AActivation, AName, ADesiredType, Result);
end;

class procedure TMARSDataAccess.AddContextValueProvider(const AContextValueProviderProc: TContextValueProviderProc);
begin
  FContextValueProviders := FContextValueProviders + [AContextValueProviderProc];
end;

class function TMARSDataAccess.ConnectionDefNameFor(const ADestination: TRttiObject;
  const AActivation: IMARSActivation; const ASliceName: string): string;
var
  LConnectionDefName: string;
  LExpandMacros: Boolean;
begin
  LConnectionDefName := '';
  LExpandMacros := False;

  // field, property or method parameter
  ADestination.HasAttribute<ConnectionAttribute>(
    procedure (AAttrib: ConnectionAttribute)
    begin
      LConnectionDefName := AAttrib.ConnectionDefName;
      LExpandMacros := AAttrib.ExpandMacros;
    end
  );

  // the method
  if LConnectionDefName = '' then
    TRttiHelper.IfHasAttribute<ConnectionAttribute>(AActivation.MethodAttributes,
      procedure (AAttrib: ConnectionAttribute)
      begin
        LConnectionDefName := AAttrib.ConnectionDefName;
        LExpandMacros := AAttrib.ExpandMacros;
      end
    );

  // the resource
  if LConnectionDefName = '' then
    TRttiHelper.IfHasAttribute<ConnectionAttribute>(AActivation.ResourceAttributes,
      procedure (AAttrib: ConnectionAttribute)
      begin
        LConnectionDefName := AAttrib.ConnectionDefName;
        LExpandMacros := AAttrib.ExpandMacros;
      end
    );

  // the application parameters
  if LConnectionDefName = '' then
  begin
    LConnectionDefName := AActivation.Application.Parameters.ByName(
      ASliceName + '.ConnectionDefName', ConnectionDefName_PARAM_DEFAULT).AsString;
    LExpandMacros := AActivation.Application.Parameters.ByName(
      ASliceName + '.ConnectionExpandMacros', False).AsBoolean;
  end;

  if LExpandMacros then
    LConnectionDefName := GetContextValue(LConnectionDefName, AActivation, ftString).AsString;

  Result := LConnectionDefName;
end;

function TMARSDataAccess.SetName<T>(const AComponent: T; const AName: string): T;
begin
  AComponent.Name := AName;
  Result := AComponent;
end;

end.
