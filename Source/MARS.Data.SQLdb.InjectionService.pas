(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Data.SQLdb.InjectionService;

// [Context] of a TMARSSQLdb or of a TSQLConnector: the connection definition from [Connection]
// on the field, property or parameter, on the method or on the resource, else from the
// application parameter SQLdb.ConnectionDefName (MAIN_DB by default)

{$I MARS.inc}

{$IFNDEF FPC}
  {$MESSAGE ERROR 'MARS.Data.SQLdb.InjectionService is for Free Pascal'}
{$ENDIF}

interface

uses MARS.FPC.Compat,
  System.Classes, System.SysUtils, System.Rtti
, MARS.Core.Injection, MARS.Core.Injection.Interfaces, MARS.Core.Injection.Types
, MARS.Core.Activation.Interfaces
;

type
  TMARSSQLdbInjectionService = class(TInterfacedObject, IMARSInjectionService)
  public
    procedure GetValue(const ADestination: TRttiObject;
      const AActivation: IMARSActivation; out AValue: TInjectionValue);

    const SQLdb_ConnectionDefName_PARAM = 'SQLdb.ConnectionDefName';
    const SQLdb_ConnectionExpandMacros_PARAM = 'SQLdb.ConnectionExpandMacros';
    const SQLdb_ConnectionDefName_PARAM_DEFAULT = 'MAIN_DB';
    const SQLdb_ConnectionExpandMacros_PARAM_DEFAULT = False;

    class function GetConnectionDefName(const ADestination: TRttiObject;
      const AActivation: IMARSActivation): string;
  end;

implementation

uses
  Data.DB, Data.Sqldb
, MARS.Rtti.Utils
, MARS.Core.Application.Interfaces
, MARS.Data.SQLdb
;

{ TMARSSQLdbInjectionService }

class function TMARSSQLdbInjectionService.GetConnectionDefName(const ADestination: TRttiObject;
  const AActivation: IMARSActivation): string;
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
      SQLdb_ConnectionDefName_PARAM, SQLdb_ConnectionDefName_PARAM_DEFAULT).AsString;
    LExpandMacros := AActivation.Application.Parameters.ByName(
      SQLdb_ConnectionExpandMacros_PARAM, SQLdb_ConnectionExpandMacros_PARAM_DEFAULT).AsBoolean;
  end;

  if LExpandMacros then
    LConnectionDefName := TMARSSQLdb.GetContextValue(LConnectionDefName, AActivation, ftString).AsString;

  Result := LConnectionDefName;
end;

procedure TMARSSQLdbInjectionService.GetValue(const ADestination: TRttiObject;
  const AActivation: IMARSActivation; out AValue: TInjectionValue);
begin
  if ADestination.GetRttiType.IsObjectOfType(TSQLConnector) then
    AValue := TInjectionValue.Create(
      TMARSSQLdb.CreateConnectionByDefName(GetConnectionDefName(ADestination, AActivation), AActivation))
  else if ADestination.GetRttiType.IsObjectOfType(TMARSSQLdb) then
    AValue := TInjectionValue.Create(
      TMARSSQLdb.Create(GetConnectionDefName(ADestination, AActivation), AActivation));
end;

procedure RegisterServices;
begin
  TMARSInjectionServiceRegistry.Instance.RegisterService(
    function: IMARSInjectionService
    begin
      Result := TMARSSQLdbInjectionService.Create;
    end
  , function (const ADestination: TRttiObject): Boolean
    var
      LType: TRttiType;
    begin
      Result := (ADestination is TRttiParameter) or (ADestination is TRttiField) or (ADestination is TRttiProperty);
      if Result then
      begin
        LType := ADestination.GetRttiType;
        Result := LType.IsObjectOfType(TSQLConnector) or LType.IsObjectOfType(TMARSSQLdb);
      end;
    end
  );
end;

initialization
  RegisterServices;

end.
