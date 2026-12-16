(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Data.SQLdb;

// Data access with SQLdb (fcl-db) of Free Pascal: the counterpart of MARS.Data.FireDAC and of the
// Devart integrations (same model: connection definitions in the parameters of the engine, a
// TMARSSQLdb injected with [Context], queries with their parameters filled from the request).
//
//   [Context, Connection('MAIN_DB')] FD: TMARSSQLdb;
//   ...
//   Result := FD.Query('select * from customers where id = :id'); // :id from the path, the query...
//
// A connection definition (in the ini: SQLdb.MAIN_DB.ConnectorType=SQLite3...) gives the
// properties of a TSQLConnector: ConnectorType (SQLite3, Firebird, PostgreSQL, MySQL 8.0, ODBC...:
// the program uses the unit of the driver, i.e. Data.SqlDb.Sqlite3), DatabaseName, HostName,
// UserName, Password, CharSet, Role; any other name goes to its Params.
// Pooling (opt-in, names as FireDAC): Pooled=True keeps up to POOL_MaximumItems (default 50) idle
// connections of the definition, which TMARSSQLdb takes and gives back instead of connecting each
// time. AfterCreateConnection then runs once per physical connection, not per request. An injected
// TSQLConnector is not pooled (the activation frees it).
// Not as in the other integrations: no macros (SQLdb has none), no stored procedure component
// (ExecuteSQL('call ...') / Query('select * from proc(...)') instead).

{$I MARS.inc}

{$IFNDEF FPC}
  {$MESSAGE ERROR 'MARS.Data.SQLdb is for Free Pascal: with Delphi use FireDAC (MARS.Data.FireDAC) or a Devart library'}
{$ENDIF}

interface

uses MARS.FPC.Compat,
  System.Classes, System.SysUtils, System.Generics.Collections, System.Rtti, System.SyncObjs
, Data.DB, Data.Sqldb
, MARS.Core.Activation.Interfaces
, MARS.Core.Exceptions
, MARS.Utils.Parameters
, MARS.Data.SQLdb.Utils
;

{$I MARS.FPC.RTTI.inc}

type
  EMARSSQLdbException = class(EMARSApplicationException);

  MARSSQLdbAttribute = class(TCustomAttribute);

  ConnectionAttribute = class(MARSSQLdbAttribute)
  private
    FConnectionDefName: string;
    FExpandMacros: Boolean;
  public
    constructor Create(AConnectionDefName: string; const AExpandMacros: Boolean = False);
    property ConnectionDefName: string read FConnectionDefName;
    // the name of the definition is a value of the request (path, query... parameter of that name)
    property ExpandMacros: Boolean read FExpandMacros;
  end;

  // unambiguous name of ConnectionAttribute, for units that use more than one integration
  SQLdbConnectionAttribute = ConnectionAttribute;

  TContextValueProviderProc = reference to procedure (const AActivation: IMARSActivation;
    const AName: string; const ADesiredType: TFieldType; out AValue: TValue);

  TAfterCreateConnectionProc = reference to procedure(const AConnection: TSQLConnector;
    const AActivation: IMARSActivation);

  TMARSSQLdb = class
  private
    FConnectionDefName: string;
    FConnection: TSQLConnector;
    FActivation: IMARSActivation;
    class var FConnectionDefs: TObjectDictionary<string, TStrings>;
    class var FPool: TObjectDictionary<string, TObjectList<TSQLConnector>>; // idle connections, by definition
    class var FLock: TCriticalSection;
    // POOL_MaximumItems of a pooled definition, else 0 (FLock held)
    class function PoolSize(const AConnectionDefName: string): Integer;
    class procedure DropPool(const AConnectionDefName: string);
  protected
    procedure SetConnectionDefName(const Value: string); virtual;
    function GetConnection: TSQLConnector; virtual;
    // the transaction of a query or command: the one given, or the default one of the connection
    function TransactionOrDefault(const ATransaction: TSQLTransaction): TSQLTransaction;
    class var FContextValueProviders: TArray<TContextValueProviderProc>;
    class var FAfterCreateConnection: TAfterCreateConnectionProc;
  public
    class function GetContextValue(const AName: string; const AActivation: IMARSActivation;
      const ADesiredType: TFieldType = ftUnknown): TValue; virtual;

    // the values of the request (path, query, form... parameters with the same name) into the
    // input parameters
    procedure InjectParamValues(const AParams: TParams; const AOnlyIfEmpty: Boolean = True); virtual;

    constructor Create(const AConnectionDefName: string; const AActivation: IMARSActivation = nil); virtual;
    destructor Destroy; override;

    // without a transaction: the default one of the connection, and the statement is committed
    // when executed (sqoAutoCommit); with one, its commit or rollback decide
    function CreateQuery(const ASQL: string = ''; const ATransaction: TSQLTransaction = nil;
      const AContextOwned: Boolean = True; const AName: string = 'DataSet'): TSQLQuery; virtual;
    // a transaction of its own (on SQLite, one transaction at a time per connection)
    function CreateTransaction(const AContextOwned: Boolean = True): TSQLTransaction; virtual;

    // the rows affected
    function ExecuteSQL(const ASQL: string; const ATransaction: TSQLTransaction = nil;
      const ABeforeExecute: TProc<TSQLQuery> = nil;
      const AAfterExecute: TProc<TSQLQuery> = nil): Integer; virtual;

    function Query(const ASQL: string): TSQLQuery; overload; virtual;
    function Query(const ASQL: string; const ATransaction: TSQLTransaction): TSQLQuery; overload; virtual;
    function Query(const ASQL: string; const ATransaction: TSQLTransaction;
      const AContextOwned: Boolean): TSQLQuery; overload; virtual;
    function Query(const ASQL: string; const ATransaction: TSQLTransaction;
      const AContextOwned: Boolean; const AOnBeforeOpen: TProc<TSQLQuery>): TSQLQuery; overload; virtual;
    procedure Query(const ASQL: string; const ATransaction: TSQLTransaction;
      const AOnBeforeOpen: TProc<TSQLQuery>; const AOnDataSetReady: TProc<TSQLQuery>); overload; virtual;

    function SetName<T: TComponent>(const AComponent: T; const AName: string): T;

    // committed when ADoSomething returns, rolled back when it raises
    procedure InTransaction(const ADoSomething: TProc<TSQLTransaction>);

    property Connection: TSQLConnector read GetConnection;
    property ConnectionDefName: string read FConnectionDefName write SetConnectionDefName;
    property Activation: IMARSActivation read FActivation;

    // the definitions under ASliceName (i.e. 'SQLdb'): one per slice, its name the name of the slice
    class function LoadConnectionDefs(const AParameters: TMARSParameters;
      const ASliceName: string = ''): TArray<string>;
    class procedure CloseConnectionDefs(const AConnectionDefNames: TArray<string>);
    class function CreateConnectionByDefName(const AConnectionDefName: string;
      const AActivation: IMARSActivation = nil): TSQLConnector;
    // an idle connection of the pool of the definition, else a new one
    class function AcquireConnection(const AConnectionDefName: string;
      const AActivation: IMARSActivation = nil): TSQLConnector;
    // back to the pool when the definition is pooled, there is room and nothing is attached to it
    // (what is left open is rolled back), else freed; AConnection is nil afterwards
    class procedure ReleaseConnection(const AConnectionDefName: string; var AConnection: TSQLConnector);
    // the idle connections in the pool of the definition
    class function IdleConnectionCount(const AConnectionDefName: string): Integer;

    class constructor CreateClass;
    class destructor DestroyClass;
    class procedure AddContextValueProvider(const AContextValueProviderProc: TContextValueProviderProc);
    class property AfterCreateConnection: TAfterCreateConnectionProc read FAfterCreateConnection write FAfterCreateConnection;
  end;

implementation

uses
  System.StrUtils, System.Variants
, MARS.Core.Activation, MARS.Rtti.Utils
, MARS.Data.SQLdb.InjectionService
, MARS.Data.SQLdb.ReadersAndWriters
;

{ ConnectionAttribute }

constructor ConnectionAttribute.Create(AConnectionDefName: string; const AExpandMacros: Boolean);
begin
  inherited Create;
  FConnectionDefName := AConnectionDefName;
  FExpandMacros := AExpandMacros;
end;

{ TMARSSQLdb }

class constructor TMARSSQLdb.CreateClass;
begin
  FContextValueProviders := [];
  FAfterCreateConnection := nil;
  FConnectionDefs := TObjectDictionary<string, TStrings>.Create([doOwnsValues]);
  FPool := TObjectDictionary<string, TObjectList<TSQLConnector>>.Create([doOwnsValues]);
  FLock := TCriticalSection.Create;
end;

class destructor TMARSSQLdb.DestroyClass;
begin
  FreeAndNil(FPool);
  FreeAndNil(FConnectionDefs);
  FreeAndNil(FLock);
end;

class function TMARSSQLdb.LoadConnectionDefs(const AParameters: TMARSParameters;
  const ASliceName: string): TArray<string>;
var
  LData, LConnectionParams: TMARSParameters;
  LConnectionDefName: string;
  LParam: TPair<string, TValue>;
  LDef: TStrings;
begin
  Result := [];
  LData := TMARSParameters.Create('');
  try
    LData.CopyFrom(AParameters, ASliceName);
    for LConnectionDefName in LData.SliceNames do
    begin
      LConnectionParams := TMARSParameters.Create(LConnectionDefName);
      try
        LConnectionParams.CopyFrom(LData, LConnectionDefName);
        LDef := TStringList.Create;
        try
          for LParam in LConnectionParams do
            // the text as written in the ini: the guessed value would turn Password=007 into 7
            LDef.Values[LParam.Key] := LConnectionParams.ByNameAsText(LParam.Key);
          FLock.Enter;
          try
            DropPool(LConnectionDefName); // connections of the definition replaced
            FConnectionDefs.AddOrSetValue(LConnectionDefName, LDef);
          finally
            FLock.Leave;
          end;
        except
          LDef.Free;
          raise;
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

class procedure TMARSSQLdb.CloseConnectionDefs(const AConnectionDefNames: TArray<string>);
var
  LConnectionDefName: string;
begin
  FLock.Enter;
  try
    for LConnectionDefName in AConnectionDefNames do
    begin
      DropPool(LConnectionDefName);
      FConnectionDefs.Remove(LConnectionDefName);
    end;
  finally
    FLock.Leave;
  end;
end;

class function TMARSSQLdb.CreateConnectionByDefName(const AConnectionDefName: string;
  const AActivation: IMARSActivation): TSQLConnector;
var
  LDef: TStrings;
  LIndex: Integer;
  LName, LValue: string;
begin
  Result := TSQLConnector.Create(nil);
  try
    Result.LoginPrompt := False;
    FLock.Enter;
    try
      if not FConnectionDefs.TryGetValue(AConnectionDefName, LDef) then
        raise EMARSSQLdbException.CreateFmt('SQLdb connection definition not found: %s', [AConnectionDefName]);
      for LIndex := 0 to LDef.Count - 1 do
      begin
        LName := LDef.Names[LIndex];
        LValue := LDef.ValueFromIndex[LIndex];
        if SameText(LName, 'ConnectorType') then
          Result.ConnectorType := LValue
        else if SameText(LName, 'DatabaseName') or SameText(LName, 'Database') then
          Result.DatabaseName := LValue
        else if SameText(LName, 'HostName') or SameText(LName, 'Server') then
          Result.HostName := LValue
        else if SameText(LName, 'UserName') or SameText(LName, 'User_Name') then
          Result.UserName := LValue
        else if SameText(LName, 'Password') then
          Result.Password := LValue
        else if SameText(LName, 'CharSet') then
          Result.CharSet := LValue
        else if SameText(LName, 'Role') then
          Result.Role := LValue
        else if SameText(LName, 'Pooled') or SameText(LName, 'POOL_MaximumItems') then
          // of the pool, not of the connection
        else
          Result.Params.Values[LName] := LValue;
      end;
    finally
      FLock.Leave;
    end;
    // the default transaction (SQLdb needs one for every statement), owned by the connection: an
    // injected TSQLConnector is ready to use, as the connections of the other integrations
    Result.Transaction := TSQLTransaction.Create(Result);
    Result.Transaction.DataBase := Result;
    if Assigned(FAfterCreateConnection) then
      FAfterCreateConnection(Result, AActivation);
  except
    Result.Free;
    raise;
  end;
end;

class function TMARSSQLdb.PoolSize(const AConnectionDefName: string): Integer;
var
  LDef: TStrings;
begin
  Result := 0;
  if FConnectionDefs.TryGetValue(AConnectionDefName, LDef) and SameText(LDef.Values['Pooled'], 'True') then
    Result := StrToIntDef(LDef.Values['POOL_MaximumItems'], 50);
end;

class procedure TMARSSQLdb.DropPool(const AConnectionDefName: string);
begin
  FPool.Remove(AConnectionDefName); // frees the idle connections
end;

class function TMARSSQLdb.AcquireConnection(const AConnectionDefName: string;
  const AActivation: IMARSActivation): TSQLConnector;
var
  LIdle: TObjectList<TSQLConnector>;
begin
  Result := nil;
  FLock.Enter;
  try
    if FPool.TryGetValue(AConnectionDefName, LIdle) and (LIdle.Count > 0) then
      Result := LIdle.ExtractIndex(LIdle.Count - 1);
  finally
    FLock.Leave;
  end;
  // shortcut: an idle connection is not checked (a database restarted meanwhile gives an error to the
  // first request that takes it), add a ping or POOL_ExpireTimeout if that matters
  if not Assigned(Result) then
    Result := CreateConnectionByDefName(AConnectionDefName, AActivation);
end;

class function TMARSSQLdb.IdleConnectionCount(const AConnectionDefName: string): Integer;
var
  LIdle: TObjectList<TSQLConnector>;
begin
  Result := 0;
  FLock.Enter;
  try
    if FPool.TryGetValue(AConnectionDefName, LIdle) then
      Result := LIdle.Count;
  finally
    FLock.Leave;
  end;
end;

class procedure TMARSSQLdb.ReleaseConnection(const AConnectionDefName: string; var AConnection: TSQLConnector);
var
  LConnection: TSQLConnector;
  LIdle: TObjectList<TSQLConnector>;
  LPooled: Boolean;
begin
  LConnection := AConnection;
  AConnection := nil;
  if not Assigned(LConnection) then
    Exit;
  LPooled := False;
  try
    // only its default transaction and no dataset attached: nothing of the request goes on living
    if (LConnection.DataSetCount = 0) and (LConnection.TransactionCount = 1) then
    begin
      // what the request left open is rolled back, as when the connection is freed
      if LConnection.Transaction.Active then
        LConnection.Transaction.Rollback;
      FLock.Enter;
      try
        if PoolSize(AConnectionDefName) > 0 then
        begin
          if not FPool.TryGetValue(AConnectionDefName, LIdle) then
          begin
            LIdle := TObjectList<TSQLConnector>.Create(True);
            FPool.Add(AConnectionDefName, LIdle);
          end;
          if LIdle.Count < PoolSize(AConnectionDefName) then
          begin
            LIdle.Add(LConnection);
            LPooled := True;
          end;
        end;
      finally
        FLock.Leave;
      end;
    end;
  except
    // a connection that cannot be cleaned up is not reused
    LPooled := False;
  end;
  if not LPooled then
    LConnection.Free;
end;

class procedure TMARSSQLdb.AddContextValueProvider(const AContextValueProviderProc: TContextValueProviderProc);
begin
  FContextValueProviders := FContextValueProviders + [AContextValueProviderProc];
end;

constructor TMARSSQLdb.Create(const AConnectionDefName: string; const AActivation: IMARSActivation);
begin
  inherited Create;
  ConnectionDefName := AConnectionDefName;
  FActivation := AActivation;
end;

destructor TMARSSQLdb.Destroy;
begin
  ReleaseConnection(FConnectionDefName, FConnection); // what is still active is rolled back
  inherited;
end;

procedure TMARSSQLdb.SetConnectionDefName(const Value: string);
begin
  if FConnectionDefName <> Value then
  begin
    ReleaseConnection(FConnectionDefName, FConnection);
    FConnectionDefName := Value;
  end;
end;

function TMARSSQLdb.GetConnection: TSQLConnector;
begin
  if not Assigned(FConnection) then
    FConnection := AcquireConnection(ConnectionDefName, FActivation);
  Result := FConnection;
end;

function TMARSSQLdb.TransactionOrDefault(const ATransaction: TSQLTransaction): TSQLTransaction;
begin
  if Assigned(ATransaction) then
  begin
    if ATransaction.DataBase <> Connection then
      raise EMARSSQLdbException.Create('The transaction does not belong to the connection of this TMARSSQLdb instance');
    Result := ATransaction;
  end
  else
    Result := Connection.Transaction;
end;

class function TMARSSQLdb.GetContextValue(const AName: string; const AActivation: IMARSActivation;
  const ADesiredType: TFieldType): TValue;
var
  LCustomProvider: TContextValueProviderProc;
begin
  Result := TMARSActivation.GetValueByName(AName, AActivation);
  if Result.IsEmpty then // last chance, custom injection
    for LCustomProvider in FContextValueProviders do
      LCustomProvider(AActivation, AName, ADesiredType, Result);
end;

procedure TMARSSQLdb.InjectParamValues(const AParams: TParams; const AOnlyIfEmpty: Boolean);
var
  LIndex: Integer;
  LParam: TParam;
  LValue: TValue;
begin
  if not Assigned(AParams) then
    Exit;
  for LIndex := 0 to AParams.Count - 1 do
  begin
    LParam := AParams[LIndex];
    if LParam.ParamType in [ptOutput, ptResult] then
      Continue;
    if (not AOnlyIfEmpty) or LParam.IsNull then
    begin
      LValue := GetContextValue(LParam.Name, Activation, LParam.DataType);
      if not LValue.IsEmpty then
        LParam.Value := TValueAsVariant(LValue);
    end;
  end;
end;

function TMARSSQLdb.CreateQuery(const ASQL: string; const ATransaction: TSQLTransaction;
  const AContextOwned: Boolean; const AName: string): TSQLQuery;
begin
  Result := TSQLQuery.Create(nil);
  try
    Result.Name := AName;
    Result.DataBase := Connection;
    Result.Transaction := TransactionOrDefault(ATransaction);
    if not Assigned(ATransaction) then
      Result.Options := Result.Options + [sqoAutoCommit, sqoKeepOpenOnCommit];
    Result.SQL.Text := ASQL;
    InjectParamValues(Result.Params);
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMARSSQLdb.CreateTransaction(const AContextOwned: Boolean): TSQLTransaction;
begin
  Result := TSQLTransaction.Create(nil);
  try
    Result.DataBase := Connection;
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMARSSQLdb.ExecuteSQL(const ASQL: string; const ATransaction: TSQLTransaction;
  const ABeforeExecute, AAfterExecute: TProc<TSQLQuery>): Integer;
var
  LQuery: TSQLQuery;
begin
  LQuery := CreateQuery(ASQL, ATransaction, False);
  try
    if Assigned(ABeforeExecute) then
      ABeforeExecute(LQuery);
    LQuery.ExecSQL;
    Result := LQuery.RowsAffected;
    if Assigned(AAfterExecute) then
      AAfterExecute(LQuery);
  finally
    LQuery.Free;
  end;
end;

function TMARSSQLdb.Query(const ASQL: string): TSQLQuery;
begin
  Result := Query(ASQL, nil, True);
end;

function TMARSSQLdb.Query(const ASQL: string; const ATransaction: TSQLTransaction): TSQLQuery;
begin
  Result := Query(ASQL, ATransaction, True);
end;

function TMARSSQLdb.Query(const ASQL: string; const ATransaction: TSQLTransaction;
  const AContextOwned: Boolean): TSQLQuery;
begin
  Result := Query(ASQL, ATransaction, AContextOwned, nil);
end;

function TMARSSQLdb.Query(const ASQL: string; const ATransaction: TSQLTransaction;
  const AContextOwned: Boolean; const AOnBeforeOpen: TProc<TSQLQuery>): TSQLQuery;
begin
  Result := CreateQuery(ASQL, ATransaction, AContextOwned);
  try
    if Assigned(AOnBeforeOpen) then
      AOnBeforeOpen(Result);
    Result.Open;
    // autocommit for reads too: the rows are fetched and the default transaction ends, so that a
    // transaction of its own (InTransaction) can start next (SQLite: one at a time per connection)
    if not Assigned(ATransaction) then
      Result.SQLTransaction.Commit;
  except
    if not (AContextOwned and Assigned(Activation)) then
      Result.Free;
    raise;
  end;
end;

procedure TMARSSQLdb.Query(const ASQL: string; const ATransaction: TSQLTransaction;
  const AOnBeforeOpen, AOnDataSetReady: TProc<TSQLQuery>);
var
  LQuery: TSQLQuery;
begin
  LQuery := Query(ASQL, ATransaction, False, AOnBeforeOpen);
  try
    if Assigned(AOnDataSetReady) then
      AOnDataSetReady(LQuery);
  finally
    LQuery.Free;
  end;
end;

procedure TMARSSQLdb.InTransaction(const ADoSomething: TProc<TSQLTransaction>);
var
  LTransaction: TSQLTransaction;
begin
  if not Assigned(ADoSomething) then
    Exit;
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

function TMARSSQLdb.SetName<T>(const AComponent: T; const AName: string): T;
begin
  AComponent.Name := AName;
  Result := AComponent;
end;

end.
