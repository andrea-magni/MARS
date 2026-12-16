(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)

unit MARS.Data.UniDAC;

{$I MARS.inc}

{$IFDEF MARS_UNIDAC}

interface

uses
  System.Classes, System.SysUtils, Generics.Collections, Rtti, Data.DB
// Devart UniDAC
, Uni, UniProvider, VirtualTable
// MARS
, MARS.Core.Application.Interfaces
, MARS.Core.Attributes
, MARS.Core.Classes
, MARS.Core.Declarations
, MARS.Core.Exceptions
, MARS.Core.JSON
, MARS.Core.MediaType
, MARS.Core.Registry
, MARS.Core.Token
, MARS.Core.URL
, MARS.Utils.Parameters
, MARS.Core.Activation.Interfaces
, MARS.Data.Access
, MARS.Data.UniDAC.Utils
;

type
  EMARSUniDACException = class(EMARSApplicationException);

  MARSUniDACAttribute = class(TCustomAttribute);

  ConnectionAttribute = MARS.Data.Access.ConnectionAttribute;

  // another name of ConnectionAttribute (MARS.Data.Access, the same class for all the data access integrations)
  UniDACConnectionAttribute = ConnectionAttribute;

  SQLStatementAttribute = class(MARSUniDACAttribute)
  private
    FName: string;
    FSQLStatement: string;
  public
    constructor Create(AName, ASQLStatement: string);
    property Name: string read FName;
    property SQLStatement: string read FSQLStatement;
  end;

  TContextValueProviderProc = MARS.Data.Access.TContextValueProviderProc;

  TAfterCreateConnectionProc = reference to procedure(const AConnection: TUniConnection; const AActivation: IMARSActivation);

  TMARSUniMemTable = class(TVirtualTable)
  private
    FApplyUpdatesRes: TMARSUniApplyUpdatesRes;
  protected
//    function DoApplyUpdates(ATable: TVirtualTable; AMaxErrors: Integer): Integer; override;
//    procedure DoBeforeApplyUpdate; override;
//    procedure DoUpdateError(DataSet: TDataSet; E: EDatabaseError;
//  UpdateKind: TUpdateKind; var UpdateAction: TUpdateAction); override;
  public
    property ApplyUpdatesRes: TMARSUniApplyUpdatesRes read FApplyUpdatesRes;
  end;

  TMARSUniDAC = class(TMARSDataAccess)
  private
    FConnection: TUniConnection;
    class var FConnectionDefs: TDictionary<string, string>;
  protected
    procedure DoUpdateError(DataSet: TDataSet; E: EDatabaseError;
  UpdateKind: TUpdateKind; var UpdateAction: TUpdateAction);
    procedure SetConnectionDefName(const Value: string); override;
    function GetConnection: TUniConnection; virtual;
    class var FAfterCreateConnection: TAfterCreateConnectionProc;
  public
    procedure InjectParamValues(const ACommand: TUniSQL;
      const AOnlyIfEmpty: Boolean = True); overload; virtual;
    procedure InjectParamValues(const AParams: TUniParams;
      const AOnlyIfEmpty: Boolean = True); overload; virtual;
    procedure InjectParamValues(const ACommand: TUniQuery;
      const AOnlyIfEmpty: Boolean = True); overload; virtual;
    procedure InjectMacroValues(const ACommand: TUniSQL;
      const AOnlyIfEmpty: Boolean = True); overload; virtual;
    procedure InjectMacroValues(const ACommand: TUniQuery;
      const AOnlyIfEmpty: Boolean = True); overload; virtual;

    procedure InjectMacroAndParamValues(const ACommand: TUniSQL; const AOnlyIfEmpty: Boolean = True); overload;
    procedure InjectMacroAndParamValues(const ACommand: TUniQuery; const AOnlyIfEmpty: Boolean = True); overload;

    destructor Destroy; override;

    // Need to understand better before I do coding about below -Ertan
//    function ApplyUpdates(const ADelta: TVirtualTable; const AUniQuery: TUniQuery;
//      const AMaxErrors: Integer = -1): TMARSUniApplyUpdatesRes; overload; virtual;

    // Need to understand better before I do coding about below -Ertan
//    function ApplyUpdates(ADataSets: TArray<TVirtualTable>; ADeltas: TArray<TVirtualTable>;
//      AOnApplyUpdates: TProc<TFDCustomQuery, Integer, IFDJSONDeltasApplyUpdates> = nil;
//      ): TArray<TMARSUniApplyUpdatesRes>; overload; virtual;

    function CreateCommand(const ASQL: string = ''; const ATransaction: TUniTransaction = nil;
      const AContextOwned: Boolean = True): TUniSQL; virtual;
    function CreateQuery(const ASQL: string = ''; const ATransaction: TUniTransaction = nil;
      const AContextOwned: Boolean = True; const AName: string = 'DataSet'): TUniQuery; virtual;
    function CreateTransaction(const AContextOwned: Boolean = True): TUniTransaction; virtual;

    // A stored procedure, prepared (its parameters from the database) and with the values of its
    // input parameters injected as for queries (path, query, form... parameters with the same
    // name); its output parameters are not touched. Context owned: freed after the request.
    // ASelectable: a procedure that returns rows (Firebird, InterBase: SELECT * FROM, not EXECUTE
    // PROCEDURE), as OpenStoredProc prepares it
    function CreateStoredProc(const AStoredProcName: string; const ATransaction: TUniTransaction = nil;
      const AContextOwned: Boolean = True; const AName: string = 'DataSet';
      const ASelectable: Boolean = False): TUniStoredProc; virtual;
    // a stored procedure that returns a result set, open: return it from a method as a dataset
    function OpenStoredProc(const AStoredProcName: string; const ATransaction: TUniTransaction = nil;
      const AOnBeforeOpen: TProc<TUniStoredProc> = nil; const AContextOwned: Boolean = True;
      const AName: string = 'DataSet'): TUniStoredProc; virtual;
    // a stored procedure executed (no result set): the rows affected; its output parameters in
    // AOnAfterExecute
    function ExecStoredProc(const AStoredProcName: string; const ATransaction: TUniTransaction = nil;
      const AOnBeforeExecute: TProc<TUniStoredProc> = nil;
      const AOnAfterExecute: TProc<TUniStoredProc> = nil): Integer; virtual;

    function ExecuteSQL(const ASQL: string; const ATransaction: TUniTransaction = nil;
      const ABeforeExecute: TProc<TUniSQL> = nil;
      const AAfterExecute: TProc<TUniSQL> = nil): Integer; virtual;

    function Query(const ASQL: string): TUniQuery; overload; virtual;

    function Query(const ASQL: string;
      const ATransaction: TUniTransaction): TUniQuery; overload; virtual;

    function Query(const ASQL: string; const ATransaction: TUniTransaction;
      const AContextOwned: Boolean): TUniQuery; overload; virtual;

    function Query(const ASQL: string; const ATransaction: TUniTransaction;
      const AContextOwned: Boolean;
      const AOnBeforeOpen: TProc<TUniQuery>): TUniQuery; overload; virtual;

    procedure Query(const ASQL: string; const ATransaction: TUniTransaction;
      const AOnBeforeOpen: TProc<TUniQuery>;
      const AOnDataSetReady: TProc<TUniQuery>); overload; virtual;

    procedure InTransaction(const ADoSomething: TProc<TUniTransaction>);

    property Connection: TUniConnection read GetConnection;

    class function LoadConnectionDefs(const AParameters: TMARSParameters;
      const ASliceName: string = ''): TArray<string>;
    class procedure CloseConnectionDefs(const AConnectionDefNames: TArray<string>);
    class function CreateConnectionByDefName(const AConnectionDefName: string;
      const AActivation: IMARSActivation): TUniConnection;
    class function CreateConnectionByConnectString(const AConnectString: string): TUniConnection;

    class constructor CreateClass;
    class destructor DestroyClass;
    class property AfterCreateConnection: TAfterCreateConnectionProc read FAfterCreateConnection write FAfterCreateConnection;
  end;

implementation

uses
  StrUtils, Variants, DBAccess
  , MARS.Core.Utils
  , MARS.Data.Utils
  , MARS.Rtti.Utils
  , MARS.Data.UniDAC.InjectionService
  , MARS.Data.UniDAC.ReadersAndWriters
;

// Name=Value pairs, separated by ';' (UniDAC connect string format)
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

class function TMARSUniDAC.LoadConnectionDefs(const AParameters: TMARSParameters;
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
        // (i.e. Provider Name, Server, Database, User ID, Password)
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

function TMARSUniDAC.Query(const ASQL: string;
  const ATransaction: TUniTransaction): TUniQuery;
begin
  Result := Query(ASQL, ATransaction, True);
end;

function TMARSUniDAC.Query(const ASQL: string;
  const ATransaction: TUniTransaction; const AContextOwned: Boolean;
  const AOnBeforeOpen: TProc<TUniQuery>): TUniQuery;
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

function TMARSUniDAC.Query(const ASQL: string): TUniQuery;
begin
  Result := Query(ASQL, nil, True);
end;

procedure TMARSUniDAC.Query(const ASQL: string; const ATransaction: TUniTransaction;
  const AOnBeforeOpen, AOnDataSetReady: TProc<TUniQuery>);
var
  LQuery: TUniQuery;
begin
  LQuery := Query(ASQL, ATransaction, False, AOnBeforeOpen);
  try
    if Assigned(AOnDataSetReady) then
      AOnDataSetReady(LQuery);
  finally
    LQuery.Free;
  end;
end;

function TMARSUniDAC.Query(const ASQL: string;
  const ATransaction: TUniTransaction; const AContextOwned: Boolean): TUniQuery;
begin
  Result := CreateQuery(ASQL, ATransaction, AContextOwned);
  Result.Open;
end;

class function TMARSUniDAC.CreateConnectionByConnectString(const AConnectString: string): TUniConnection;
begin
  Result := TUniConnection.Create(nil);
  try
    if AConnectString <> '' then
      Result.ConnectString := AConnectString;
    Result.LoginPrompt := False; // after ConnectString, that resets it
  except
    Result.Free();
    raise;
  end;
end;

class function TMARSUniDAC.CreateConnectionByDefName(
  const AConnectionDefName: string; const AActivation: IMARSActivation): TUniConnection;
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
      raise EMARSUniDACException.CreateFmt('UniDAC connection definition not found: %s', [AConnectionDefName]);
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

{ TMARSUniDAC }

function DataSetByName(const ADataSets: TArray<TVirtualTable>; const AName: string): TVirtualTable;
var
  LCurrent: TVirtualTable;
begin
  Result := nil;
  for LCurrent in ADataSets do
    if SameText(LCurrent.Name, AName) then
    begin
      Result := LCurrent;
      Break;
    end;
  if Result = nil then
    raise EMARSUniDACException.CreateFmt('DataSet %s not found', [AName]);
end;

// Need to understand ApplyUpdates in MARS better before trying to convert below code lines -Ertan
(*
function TMARSUniDAC.ApplyUpdates(const ADelta: TMARSUniMemTable;
  const AUniQuery: TUniQuery;
  const AMaxErrors: Integer): TMARSUniApplyUpdatesRes;
var
  LUniMemTable: TMARSUniMemTable;
  LUniQuery: TUniQuery;
begin
  Assert(AUniQuery <> nil);

  Result.Clear;

  LUniMemTable := TMARSUniMemTable.Create(nil);
  try
    LUniMemTable.Name := AUniQuery.Name;
    LUniQuery := TUniQuery.Create(nil);
    try
      if Assigned(AUniQuery.SQL) then
        LUniQuery.SQL := AUniQuery.SQL;
      if Assigned(AUniQuery.SQLInsert) then
        LUniQuery.SQLInsert := AUniQuery.SQLInsert;
      if Assigned(AUniQuery.SQLUpdate) then
        LUniQuery.SQLUpdate := AUniQuery.SQLUpdate;
      if Assigned(AUniQuery.SQLDelete) then
        LUniQuery.SQLDelete := AUniQuery.SQLDelete;

      LUniQuery.UpdatingTable := AUniQuery.UpdatingTable;
      if LUniQuery.UpdatingTable = '' then
        LUniQuery.UpdatingTable := LUniQuery.SQL.UpdateOptions.UpdateTableName;

      LUniMemTable.ResourceOptions.StoreItems := [siMeta, siDelta];
      LUniMemTable.CachedUpdates := True;
      LUniMemTable.Adapter := LUniQuery;
      LUniMemTable.Data := ADelta.Data;
      LUniMemTable.ApplyUpdates(AMaxErrors);
      Result := LUniMemTable.ApplyUpdatesRes;
    finally
      LUniQuery.Free;
    end;
  finally
    LUniMemTable.Free;
  end;
end;

function TMARSUniDAC.ApplyUpdates(ADataSets: TArray<TVirtualTable>;
  ADeltas: TArray<TVirtualTable>;
  AOnBeforeApplyUpdates: TProc<TVirtualTable, TVirtualTable>): TArray<TMARSUniApplyUpdatesRes>;
var
  LDelta: TVirtualTable;
  LDataSet: TFDAdaptedDataSet;
  LFDAdapter: TFDTableAdapter;

begin
  Result := [];
  for LDelta in ADeltas do
  begin
    LDataSet := DataSetByName(ADataSets, LDelta.Name) as TFDAdaptedDataSet;
    Assert(LDataSet <> nil);
    Assert(LDataSet.Command <> nil);

    InjectMacroAndParamValues(LDataSet.Command);

    if Assigned(AOnBeforeApplyUpdates) then
      AOnBeforeApplyUpdates(LDataSet, LDelta);

    LFDAdapter := TFDTableAdapter.Create(nil);
    try
      LFDAdapter.Name := LDataSet.Name;
      LFDAdapter.SelectCommand := LDataSet.Command;
      Result := Result + [ApplyUpdates(LDelta, LFDAdapter, -1)];
    finally
      LFDAdapter.Free;
    end;
  end;
end;
*)

class procedure TMARSUniDAC.CloseConnectionDefs(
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

class constructor TMARSUniDAC.CreateClass;
begin
  FAfterCreateConnection := nil;
  FConnectionDefs := TDictionary<string, string>.Create();
end;

// With a transaction, the commit is left to it (InTransaction, a transaction of yours): the
// AutoCommit of UniDAC (True by default) would commit each statement on its own (Firebird and
// InterBase: commit retaining) and leave nothing to roll back (#279). Without a transaction,
// commit after the execution, as FireDAC does.
procedure SetAutoCommit(const AComponent: TComponent; const ATransaction: TUniTransaction);
begin
  TDBAccessUtils.SetAutoCommit(AComponent, not Assigned(ATransaction));
end;

function TMARSUniDAC.CreateCommand(const ASQL: string;
  const ATransaction: TUniTransaction; const AContextOwned: Boolean): TUniSQL;
begin
  Result := TUniSQL.Create(nil);
  try
    Result.Connection := Connection;
    Result.Transaction := ATransaction;
    SetAutoCommit(Result, ATransaction);
    Result.SQL.Text := ASQL;
    InjectMacroAndParamValues(Result);
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMARSUniDAC.CreateQuery(const ASQL: string; const ATransaction: TUniTransaction;
  const AContextOwned: Boolean; const AName: string): TUniQuery;
begin
  Result := TUniQuery.Create(nil);
  try
    Result.Name := AName;
    Result.Connection := Connection;
    Result.Transaction := ATransaction;
    SetAutoCommit(Result, ATransaction);
    Result.SQL.Text := ASQL;
    InjectMacroAndParamValues(Result);
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMARSUniDAC.CreateStoredProc(const AStoredProcName: string;
  const ATransaction: TUniTransaction; const AContextOwned: Boolean; const AName: string;
  const ASelectable: Boolean): TUniStoredProc;
begin
  Result := TUniStoredProc.Create(nil);
  try
    Result.Name := AName;
    Result.Connection := Connection;
    Result.Transaction := ATransaction;
    SetAutoCommit(Result, ATransaction);
    Result.StoredProcName := AStoredProcName;
    // the parameters, from the metadata of the procedure
    Result.PrepareSQL(ASelectable);
    InjectParamValues(Result.Params);
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMARSUniDAC.OpenStoredProc(const AStoredProcName: string;
  const ATransaction: TUniTransaction; const AOnBeforeOpen: TProc<TUniStoredProc>;
  const AContextOwned: Boolean; const AName: string): TUniStoredProc;
begin
  Result := CreateStoredProc(AStoredProcName, ATransaction, AContextOwned, AName, True);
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

function TMARSUniDAC.ExecStoredProc(const AStoredProcName: string;
  const ATransaction: TUniTransaction; const AOnBeforeExecute,
  AOnAfterExecute: TProc<TUniStoredProc>): Integer;
var
  LStoredProc: TUniStoredProc;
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

function TMARSUniDAC.CreateTransaction(const AContextOwned: Boolean): TUniTransaction;
begin
  Result := TUniTransaction.Create(nil);
  try
    // a transaction starts only on an active connection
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

destructor TMARSUniDAC.Destroy;
begin
  FreeAndNil(FConnection);
  inherited;
end;

class destructor TMARSUniDAC.DestroyClass;
begin
  FreeAndNil(FConnectionDefs);
end;

procedure TMARSUniDAC.DoUpdateError(DataSet: TDataSet; E: EDatabaseError;
  UpdateKind: TUpdateKind; var UpdateAction: TUpdateAction);
begin

end;

function TMARSUniDAC.ExecuteSQL(const ASQL: string; const ATransaction: TUniTransaction;
  const ABeforeExecute, AAfterExecute: TProc<TUniSQL>): Integer;
var
  LCommand: TUniSQL;
begin
  LCommand := CreateCommand(ASQL, ATransaction, False);
  try
    if Assigned(ABeforeExecute) then
      ABeforeExecute(LCommand);
    LCommand.Execute();
    Result := LCommand.RowsAffected;
    if Assigned(AAfterExecute) then
      AAfterExecute(LCommand);
  finally
    LCommand.Free;
  end;
end;

function TMARSUniDAC.GetConnection: TUniConnection;
begin
  if not Assigned(FConnection) then
    FConnection := CreateConnectionByDefName(ConnectionDefName, Activation);
  Result := FConnection;
end;

procedure TMARSUniDAC.InjectMacroAndParamValues(
  const ACommand: TUniSQL; const AOnlyIfEmpty: Boolean);
begin
  InjectMacroValues(ACommand, AOnlyIfEmpty);
  InjectParamValues(ACommand, AOnlyIfEmpty);
end;

procedure TMARSUniDAC.InjectMacroAndParamValues(
  const ACommand: TUniQuery; const AOnlyIfEmpty: Boolean);
begin
  InjectMacroValues(ACommand, AOnlyIfEmpty);
  InjectParamValues(ACommand, AOnlyIfEmpty);
end;

procedure TMARSUniDAC.InjectMacroValues(const ACommand: TUniSQL; const AOnlyIfEmpty: Boolean);
var
  LIndex: Integer;
  LMacro: TMacro;
  LValue: TValue;
begin
  for LIndex := 0 to ACommand.Macros.Count-1 do
  begin
    LMacro := ACommand.Macros[LIndex];
    if (not AOnlyIfEmpty) or (LMacro.Value = '') then
    begin
      LValue := GetContextValue(LMacro.Name, Activation, ftString);
      if not LValue.IsEmpty then
        LMacro.Value := LValue.ToString;
    end;
  end;
end;

procedure TMARSUniDAC.InjectMacroValues(const ACommand: TUniQuery; const AOnlyIfEmpty: Boolean);
var
  LIndex: Integer;
  LMacro: TMacro;
  LValue: TValue;
begin
  for LIndex := 0 to ACommand.Macros.Count-1 do
  begin
    LMacro := ACommand.Macros[LIndex];
    if (not AOnlyIfEmpty) or (LMacro.Value = '') then
    begin
      LValue := GetContextValue(LMacro.Name, Activation, ftString);
      if not LValue.IsEmpty then
        LMacro.Value := LValue.ToString;
    end;
  end;
end;

procedure TMARSUniDAC.InjectParamValues(const AParams: TUniParams; const AOnlyIfEmpty: Boolean);
var
  LIndex: Integer;
  LParam: TUniParam;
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

procedure TMARSUniDAC.InjectParamValues(const ACommand: TUniSQL; const AOnlyIfEmpty: Boolean);
begin
  InjectParamValues(ACommand.Params, AOnlyIfEmpty);
end;

procedure TMARSUniDAC.InjectParamValues(const ACommand: TUniQuery; const AOnlyIfEmpty: Boolean);
begin
  InjectParamValues(ACommand.Params, AOnlyIfEmpty);
end;

procedure TMARSUniDAC.InTransaction(const ADoSomething: TProc<TUniTransaction>);
var
  LTransaction: TUniTransaction;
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

procedure TMARSUniDAC.SetConnectionDefName(const Value: string);
begin
  if ConnectionDefName <> Value then
  begin
    FreeAndNil(FConnection);
    inherited;
  end;
end;

{ TMARSFDMemTable }

// Need to understand better before doing anything below -Ertan
(*
function TMARSFDMemTable.DoApplyUpdates(ATable: TFDDatSTable;
  AMaxErrors: Integer): Integer;
begin
  Result := inherited DoApplyUpdates(ATable, AMaxErrors);
  FApplyUpdatesRes.result := Result;
end;

procedure TMARSFDMemTable.DoBeforeApplyUpdate;
begin
  inherited;
  FApplyUpdatesRes := TMARSUniApplyUpdatesRes.Create(Self.Name);
end;

procedure TMARSUniMemTable.DoUpdateErrorHandler(DataSet: TDataSet; E: EDatabaseError;
  UpdateKind: TUpdateKind; var UpdateAction: TUpdateAction);
begin
  inherited;
  FApplyUpdatesRes.AddError(ARow, AException, ARequest);
end;
*)

{$ELSE}
interface
implementation
{$ENDIF}

end.
