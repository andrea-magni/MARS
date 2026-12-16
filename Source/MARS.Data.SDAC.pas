(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Data.SDAC;

{$I MARS.inc}

{$IFDEF MARS_SDAC}

interface

uses
  System.Classes, System.SysUtils, Generics.Collections, Rtti, Data.DB
// Devart SDAC
, DBAccess, MSAccess, MSTransaction
// MARS
, MARS.Core.Activation.Interfaces
, MARS.Data.Access
, MARS.Core.Exceptions
, MARS.Utils.Parameters
, MARS.Data.SDAC.Utils
;

type
  EMARSSDACException = class(EMARSApplicationException);

  MARSSDACAttribute = class(TCustomAttribute);

  ConnectionAttribute = MARS.Data.Access.ConnectionAttribute;

  // another name of ConnectionAttribute (MARS.Data.Access, the same class for all the data access integrations)
  SDACConnectionAttribute = ConnectionAttribute;

  SQLStatementAttribute = class(MARSSDACAttribute)
  private
    FName: string;
    FSQLStatement: string;
  public
    constructor Create(AName, ASQLStatement: string);
    property Name: string read FName;
    property SQLStatement: string read FSQLStatement;
  end;

  TContextValueProviderProc = MARS.Data.Access.TContextValueProviderProc;

  TAfterCreateConnectionProc = reference to procedure(const AConnection: TMSConnection; const AActivation: IMARSActivation);

  TMARSSDAC = class(TMARSDataAccess)
  private
    FConnection: TMSConnection;
    class var FConnectionDefs: TDictionary<string, string>;
  protected
    procedure CheckTransaction(const ATransaction: TMSTransaction); virtual;
    procedure SetConnectionDefName(const Value: string); override;
    function GetConnection: TMSConnection; virtual;
    class var FAfterCreateConnection: TAfterCreateConnectionProc;
  public
    procedure InjectParamValues(const AParams: TDAParams;
      const AOnlyIfEmpty: Boolean = True); virtual;
    procedure InjectMacroValues(const AMacros: TMacros;
      const AOnlyIfEmpty: Boolean = True); virtual;

    procedure InjectMacroAndParamValues(const ACommand: TCustomDASQL; const AOnlyIfEmpty: Boolean = True); overload;
    procedure InjectMacroAndParamValues(const ADataSet: TCustomDADataSet; const AOnlyIfEmpty: Boolean = True); overload;

    destructor Destroy; override;

    function CreateCommand(const ASQL: string = ''; const ATransaction: TMSTransaction = nil;
      const AContextOwned: Boolean = True): TMSSQL; virtual;
    function CreateQuery(const ASQL: string = ''; const ATransaction: TMSTransaction = nil;
      const AContextOwned: Boolean = True; const AName: string = 'DataSet'): TMSQuery; virtual;
    function CreateTransaction(const AContextOwned: Boolean = True): TMSTransaction; virtual;

    // A stored procedure, prepared (its parameters from the database) and with the values of its
    // input parameters injected as for queries (path, query, form... parameters with the same
    // name); its output parameters are not touched. Context owned: freed after the request.
    function CreateStoredProc(const AStoredProcName: string; const ATransaction: TMSTransaction = nil;
      const AContextOwned: Boolean = True; const AName: string = 'DataSet'): TMSStoredProc; virtual;
    // a stored procedure that returns a result set, open: return it from a method as a dataset
    function OpenStoredProc(const AStoredProcName: string; const ATransaction: TMSTransaction = nil;
      const AOnBeforeOpen: TProc<TMSStoredProc> = nil; const AContextOwned: Boolean = True;
      const AName: string = 'DataSet'): TMSStoredProc; virtual;
    // a stored procedure executed (no result set): the rows affected; its output parameters in
    // AOnAfterExecute
    function ExecStoredProc(const AStoredProcName: string; const ATransaction: TMSTransaction = nil;
      const AOnBeforeExecute: TProc<TMSStoredProc> = nil;
      const AOnAfterExecute: TProc<TMSStoredProc> = nil): Integer; virtual;

    function ExecuteSQL(const ASQL: string; const ATransaction: TMSTransaction = nil;
      const ABeforeExecute: TProc<TMSSQL> = nil;
      const AAfterExecute: TProc<TMSSQL> = nil): Integer; virtual;

    function Query(const ASQL: string): TMSQuery; overload; virtual;

    function Query(const ASQL: string;
      const ATransaction: TMSTransaction): TMSQuery; overload; virtual;

    function Query(const ASQL: string; const ATransaction: TMSTransaction;
      const AContextOwned: Boolean): TMSQuery; overload; virtual;

    function Query(const ASQL: string; const ATransaction: TMSTransaction;
      const AContextOwned: Boolean;
      const AOnBeforeOpen: TProc<TMSQuery>): TMSQuery; overload; virtual;

    procedure Query(const ASQL: string; const ATransaction: TMSTransaction;
      const AOnBeforeOpen: TProc<TMSQuery>;
      const AOnDataSetReady: TProc<TMSQuery>); overload; virtual;

    procedure InTransaction(const ADoSomething: TProc<TMSTransaction>);

    property Connection: TMSConnection read GetConnection;

    class function LoadConnectionDefs(const AParameters: TMARSParameters;
      const ASliceName: string = ''): TArray<string>;
    class procedure CloseConnectionDefs(const AConnectionDefNames: TArray<string>);
    class function CreateConnectionByDefName(const AConnectionDefName: string;
      const AActivation: IMARSActivation = nil): TMSConnection;
    class function CreateConnectionByConnectString(const AConnectString: string): TMSConnection;

    class constructor CreateClass;
    class destructor DestroyClass;
    class property AfterCreateConnection: TAfterCreateConnectionProc read FAfterCreateConnection write FAfterCreateConnection;
  end;

implementation

uses
  StrUtils, Variants
, MARS.Core.Activation
, MARS.Data.SDAC.InjectionService
, MARS.Data.SDAC.ReadersAndWriters
;

type
  // TMSTransaction is a distributed transaction (MSDTC) by default: the helper uses local ones,
  // the transactions of the connection (TransactionType is protected)
  TMSLocalTransaction = class(TMSTransaction)
  public
    constructor Create(AOwner: TComponent); override;
  end;

constructor TMSLocalTransaction.Create(AOwner: TComponent);
begin
  inherited;
  TransactionType := ttNative;
end;

// Name=Value pairs, separated by ';' (SDAC connect string format)
function GetAsConnectString(const AParameters: TMARSParameters): string;
var
  LParam: TPair<string, TValue>;
begin
  Result := '';
  for LParam in AParameters do
  begin
    if Result <> '' then
      Result := Result + ';';
    // the text as written in the ini: the guessed value would turn Password=007 into 7
    Result := Result + LParam.Key + '=' + AParameters.ByNameAsText(LParam.Key);
  end;
end;

class function TMARSSDAC.LoadConnectionDefs(const AParameters: TMARSParameters;
  const ASliceName: string = ''): TArray<string>;
var
  LData, LConnectionParams: TMARSParameters;
  LConnectionDefNames: TArray<string>;
  LConnectionDefName: string;
  LConnectString: string;
begin
  Result := [];
  LData := TMARSParameters.Create('');
  try
    LData.CopyFrom(AParameters, ASliceName);
    LConnectionDefNames := LData.SliceNames;

    for LConnectionDefName in LConnectionDefNames do
    begin
      LConnectionParams := TMARSParameters.Create(LConnectionDefName);
      try
        LConnectionParams.CopyFrom(LData, LConnectionDefName);

        // either a full ConnectString parameter or one parameter per connect string item
        LConnectString := LConnectionParams.ByNameText('ConnectString', '').AsString;
        if LConnectString = '' then
          LConnectString := GetAsConnectString(LConnectionParams);

        TMonitor.Enter(FConnectionDefs);
        try
          FConnectionDefs.AddOrSetValue(LConnectionDefName, LConnectString);
        finally
          TMonitor.Exit(FConnectionDefs);
        end;

        Result := Result + [LConnectionDefName];
      finally
        LConnectionParams.Free;
      end;
    end;
  finally
    LData.Free;
  end;
end;

function TMARSSDAC.Query(const ASQL: string;
  const ATransaction: TMSTransaction): TMSQuery;
begin
  Result := Query(ASQL, ATransaction, True);
end;

function TMARSSDAC.Query(const ASQL: string;
  const ATransaction: TMSTransaction; const AContextOwned: Boolean;
  const AOnBeforeOpen: TProc<TMSQuery>): TMSQuery;
begin
  Result := CreateQuery(ASQL, ATransaction, AContextOwned);
  try
    if Assigned(AOnBeforeOpen) then
      AOnBeforeOpen(Result);
    Result.Open;
  except
    if not AContextOwned then
      Result.Free;
    raise;
  end;
end;

function TMARSSDAC.Query(const ASQL: string): TMSQuery;
begin
  Result := Query(ASQL, nil, True);
end;

procedure TMARSSDAC.Query(const ASQL: string; const ATransaction: TMSTransaction;
  const AOnBeforeOpen, AOnDataSetReady: TProc<TMSQuery>);
var
  LQuery: TMSQuery;
begin
  LQuery := Query(ASQL, ATransaction, False, AOnBeforeOpen);
  try
    if Assigned(AOnDataSetReady) then
      AOnDataSetReady(LQuery);
  finally
    LQuery.Free;
  end;
end;

function TMARSSDAC.Query(const ASQL: string;
  const ATransaction: TMSTransaction; const AContextOwned: Boolean): TMSQuery;
begin
  Result := Query(ASQL, ATransaction, AContextOwned, nil);
end;

class function TMARSSDAC.CreateConnectionByConnectString(const AConnectString: string): TMSConnection;
begin
  Result := TMSConnection.Create(nil);
  try
    if AConnectString <> '' then
      Result.ConnectString := AConnectString;
    Result.LoginPrompt := False; // after ConnectString, that resets it
  except
    Result.Free;
    raise;
  end;
end;

class function TMARSSDAC.CreateConnectionByDefName(
  const AConnectionDefName: string; const AActivation: IMARSActivation): TMSConnection;
var
  LConnectString: string;
  LFound: Boolean;
begin
  LConnectString := '';
  if AConnectionDefName <> '' then
  begin
    TMonitor.Enter(FConnectionDefs);
    try
      LFound := FConnectionDefs.TryGetValue(AConnectionDefName, LConnectString);
    finally
      TMonitor.Exit(FConnectionDefs);
    end;
    if not LFound then
      raise EMARSSDACException.CreateFmt('SDAC connection definition not found: %s', [AConnectionDefName]);
  end;

  Result := CreateConnectionByConnectString(LConnectString);
  try
    if Assigned(FAfterCreateConnection) then
      FAfterCreateConnection(Result, AActivation);
  except
    Result.Free;
    raise;
  end;
end;

{ SQLStatementAttribute }

constructor SQLStatementAttribute.Create(AName, ASQLStatement: string);
begin
  inherited Create;
  FName := AName;
  FSQLStatement := ASQLStatement;
end;

{ TMARSSDAC }

// SQL Server has one transaction per connection (session): SDAC commands and queries have no
// Transaction property, they take part in the active transaction of their connection.
procedure TMARSSDAC.CheckTransaction(const ATransaction: TMSTransaction);
begin
  if Assigned(ATransaction) and (ATransaction.DefaultConnection <> Connection) then
    raise EMARSSDACException.Create('The transaction does not belong to the connection of this TMARSSDAC instance');
end;

class procedure TMARSSDAC.CloseConnectionDefs(
  const AConnectionDefNames: TArray<string>);
var
  LConnectionDefName: string;
begin
  TMonitor.Enter(FConnectionDefs);
  try
    for LConnectionDefName in AConnectionDefNames do
      FConnectionDefs.Remove(LConnectionDefName);
  finally
    TMonitor.Exit(FConnectionDefs);
  end;
end;

class constructor TMARSSDAC.CreateClass;
begin
  FAfterCreateConnection := nil;
  FConnectionDefs := TDictionary<string, string>.Create();
end;

function TMARSSDAC.CreateCommand(const ASQL: string;
  const ATransaction: TMSTransaction; const AContextOwned: Boolean): TMSSQL;
begin
  Result := TMSSQL.Create(nil);
  try
    Result.Connection := Connection;
    CheckTransaction(ATransaction);
    Result.SQL.Text := ASQL;
    InjectMacroAndParamValues(Result);
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMARSSDAC.CreateQuery(const ASQL: string; const ATransaction: TMSTransaction;
  const AContextOwned: Boolean; const AName: string): TMSQuery;
begin
  Result := TMSQuery.Create(nil);
  try
    Result.Name := AName;
    Result.Connection := Connection;
    CheckTransaction(ATransaction);
    Result.SQL.Text := ASQL;
    InjectMacroAndParamValues(Result);
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMARSSDAC.CreateStoredProc(const AStoredProcName: string;
  const ATransaction: TMSTransaction; const AContextOwned: Boolean; const AName: string): TMSStoredProc;
begin
  Result := TMSStoredProc.Create(nil);
  try
    Result.Name := AName;
    Result.Connection := Connection;
    CheckTransaction(ATransaction);
    Result.StoredProcName := AStoredProcName;
    // the parameters, from the metadata of the procedure
    Result.PrepareSQL;
    InjectParamValues(Result.Params);
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMARSSDAC.OpenStoredProc(const AStoredProcName: string;
  const ATransaction: TMSTransaction; const AOnBeforeOpen: TProc<TMSStoredProc>;
  const AContextOwned: Boolean; const AName: string): TMSStoredProc;
begin
  Result := CreateStoredProc(AStoredProcName, ATransaction, AContextOwned, AName);
  try
    if Assigned(AOnBeforeOpen) then
      AOnBeforeOpen(Result);
    Result.Open;
  except
    if not (AContextOwned and Assigned(Activation)) then
      Result.Free;
    raise;
  end;
end;

function TMARSSDAC.ExecStoredProc(const AStoredProcName: string;
  const ATransaction: TMSTransaction; const AOnBeforeExecute,
  AOnAfterExecute: TProc<TMSStoredProc>): Integer;
var
  LStoredProc: TMSStoredProc;
begin
  LStoredProc := CreateStoredProc(AStoredProcName, ATransaction, False);
  try
    if Assigned(AOnBeforeExecute) then
      AOnBeforeExecute(LStoredProc);
    LStoredProc.ExecProc;
    Result := LStoredProc.RowsAffected;
    if Assigned(AOnAfterExecute) then
      AOnAfterExecute(LStoredProc);
  finally
    LStoredProc.Free;
  end;
end;

function TMARSSDAC.CreateTransaction(const AContextOwned: Boolean): TMSTransaction;
begin
  Result := TMSLocalTransaction.Create(nil);
  try
    // the transaction starts on an active connection
    if not Connection.Connected then
      Connection.Connect;
    Result.DefaultConnection := Connection;
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

destructor TMARSSDAC.Destroy;
begin
  FreeAndNil(FConnection);
  inherited;
end;

class destructor TMARSSDAC.DestroyClass;
begin
  FreeAndNil(FConnectionDefs);
end;

function TMARSSDAC.ExecuteSQL(const ASQL: string; const ATransaction: TMSTransaction;
  const ABeforeExecute, AAfterExecute: TProc<TMSSQL>): Integer;
var
  LCommand: TMSSQL;
begin
  LCommand := CreateCommand(ASQL, ATransaction, False);
  try
    if Assigned(ABeforeExecute) then
      ABeforeExecute(LCommand);
    LCommand.Execute;
    Result := LCommand.RowsAffected;
    if Assigned(AAfterExecute) then
      AAfterExecute(LCommand);
  finally
    LCommand.Free;
  end;
end;

function TMARSSDAC.GetConnection: TMSConnection;
begin
  if not Assigned(FConnection) then
    FConnection := CreateConnectionByDefName(ConnectionDefName, Activation);
  Result := FConnection;
end;

procedure TMARSSDAC.InjectMacroAndParamValues(
  const ACommand: TCustomDASQL; const AOnlyIfEmpty: Boolean);
begin
  if not Assigned(ACommand) then
    Exit;
  InjectMacroValues(ACommand.Macros, AOnlyIfEmpty);
  InjectParamValues(ACommand.Params, AOnlyIfEmpty);
end;

procedure TMARSSDAC.InjectMacroAndParamValues(
  const ADataSet: TCustomDADataSet; const AOnlyIfEmpty: Boolean);
begin
  if not Assigned(ADataSet) then
    Exit;
  InjectMacroValues(ADataSet.Macros, AOnlyIfEmpty);
  InjectParamValues(ADataSet.Params, AOnlyIfEmpty);
end;

procedure TMARSSDAC.InjectMacroValues(const AMacros: TMacros; const AOnlyIfEmpty: Boolean);
var
  LIndex: Integer;
  LMacro: TMacro;
  LValue: TValue;
begin
  if not Assigned(AMacros) then
    Exit;

  for LIndex := 0 to AMacros.Count-1 do
  begin
    LMacro := AMacros[LIndex];
    if (not AOnlyIfEmpty) or (LMacro.Value = '') then
    begin
      LValue := GetContextValue(LMacro.Name, Activation, ftString);
      if not LValue.IsEmpty then
        LMacro.Value := LValue.ToString;
    end;
  end;
end;

procedure TMARSSDAC.InjectParamValues(const AParams: TDAParams; const AOnlyIfEmpty: Boolean);
var
  LIndex: Integer;
  LParam: TDAParam;
begin
  if not Assigned(AParams) then
    Exit;

  for LIndex := 0 to AParams.Count-1 do
  begin
    LParam := AParams[LIndex];
    // the values of the request go into the input parameters only (stored procedures, #65)
    if LParam.ParamType in [ptOutput, ptResult] then
      Continue;
    if ((not AOnlyIfEmpty) or LParam.IsNull) then
      LParam.Value := GetContextValue(LParam.Name, Activation, LParam.DataType).AsVariant;
  end;
end;

procedure TMARSSDAC.InTransaction(const ADoSomething: TProc<TMSTransaction>);
var
  LTransaction: TMSTransaction;
begin
  if Assigned(ADoSomething) then
  begin
    LTransaction := CreateTransaction(False);
    try
      LTransaction.StartTransaction;
      try
        ADoSomething(LTransaction);
        LTransaction.Commit;
      except
        LTransaction.Rollback;
        raise;
      end;
    finally
      LTransaction.Free;
    end;
  end;
end;

procedure TMARSSDAC.SetConnectionDefName(const Value: string);
begin
  if ConnectionDefName <> Value then
  begin
    FreeAndNil(FConnection);
    inherited;
  end;
end;

{$ELSE}
interface
implementation
{$ENDIF}

end.
