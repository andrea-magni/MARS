(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Data.FireDAC;

{$I MARS.inc}

interface

uses
    System.Classes, System.SysUtils, Generics.Collections, Rtti, Data.DB
// *** BEWARE ***
// if your Delphi edition/license does not include FireDAC,
// remove the MARS_FIREDAC definition in the MARS.inc file!
// This is likely to be the case if you are compiling your first project and
// got a "FireDAC.DApt not found" error at the following line
, FireDAC.DApt, FireDAC.DApt.Intf, FireDAC.DatS
, FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.Stan.Def
, FireDAC.Stan.Pool, FireDAC.Stan.Async, FireDAC.Stan.StorageXML, FireDAC.Stan.Param
, FireDAC.Stan.StorageJSON, FireDAC.Stan.StorageBin
, FireDAC.UI.Intf
, FireDAC.Phys.Intf, FireDAC.Phys
, FireDAC.Comp.Client, FireDAC.Comp.UI, FireDAC.Comp.DataSet

, MARS.Core.Activation.Interfaces, MARS.Core.Application.Interfaces
, MARS.Data.Access
, MARS.Core.Attributes, MARS.Core.Classes, MARS.Core.Declarations, MARS.Core.Exceptions
, MARS.Core.JSON, MARS.Core.MediaType
, MARS.Core.Registry, MARS.Core.Token, MARS.Core.URL, MARS.Utils.Parameters
, MARS.Data.FireDAC.Utils
;

type
  EMARSFireDACException = class(EMARSApplicationException);

  MARSFireDACAttribute = class(TCustomAttribute);

  ConnectionAttribute = MARS.Data.Access.ConnectionAttribute;

  SQLStatementAttribute = class(MARSFireDACAttribute)
  private
    FName: string;
    FSQLStatement: string;
  public
    constructor Create(AName, ASQLStatement: string);
    property Name: string read FName;
    property SQLStatement: string read FSQLStatement;
  end;

  TContextValueProviderProc = MARS.Data.Access.TContextValueProviderProc;

  TMARSFDMemTable = class(TFDMemTable)
  private
    FApplyUpdatesRes: TMARSFDApplyUpdatesRes;
  protected
    function DoApplyUpdates(ATable: TFDDatSTable; AMaxErrors: Integer): Integer; override;
    procedure DoBeforeApplyUpdate; override;
    procedure DoUpdateErrorHandler(ARow: TFDDatSRow; AException: Exception;
      ARequest: TFDUpdateRequest; var AAction: TFDErrorAction); override;
  public
    property ApplyUpdatesRes: TMARSFDApplyUpdatesRes read FApplyUpdatesRes;
  end;

  TFDConnectionClass = class of TFDConnection;
  TAfterCreateConnectionProc = reference to procedure(const AConnection: TFDConnection; const AActivation: IMARSActivation);

  TMARSFireDAC = class(TMARSDataAccess)
  private
    FConnection: TFDConnection;
  protected
    procedure DoUpdateError(ASender: TDataSet; AException: EFDException;
      ARow: TFDDatSRow; ARequest: TFDUpdateRequest; var AAction: TFDErrorAction);
    procedure SetConnectionDefName(const Value: string); override;
    function GetConnection: TFDConnection; virtual;
    class var FAfterCreateConnection: TAfterCreateConnectionProc;
    class var FCustomFDConnectionClass: TFDConnectionClass;
  public
    procedure InjectParamValues(const ACommand: TFDCustomCommand;
      const AOnlyIfEmpty: Boolean = True); virtual;
    procedure InjectMacroValues(const ACommand: TFDCustomCommand;
      const AOnlyIfEmpty: Boolean = True); virtual;

    procedure InjectMacroAndParamValues(const ACommand: TFDCustomCommand; const AOnlyIfEmpty: Boolean = True);

    destructor Destroy; override;

    function ApplyUpdates(const ADelta: TFDMemTable; const ATableAdapter: TFDTableAdapter;
      const AMaxErrors: Integer = -1): TMARSFDApplyUpdatesRes; overload; virtual;

    function ApplyUpdates(ADataSets: TArray<TFDDataSet>; ADeltas: TArray<TFDMemTable>;
//      AOnApplyUpdates: TProc<TFDCustomQuery, Integer, IFDJSONDeltasApplyUpdates> = nil;
      AOnBeforeApplyUpdates: TProc<TFDDataSet, TFDMemTable> = nil
      ): TArray<TMARSFDApplyUpdatesRes>; overload; virtual;

    function CreateCommand(const ASQL: string = ''; const ATransaction: TFDTransaction = nil;
      const AContextOwned: Boolean = True): TFDCommand; virtual;
    function CreateQuery(const ASQL: string = ''; const ATransaction: TFDTransaction = nil;
      const AContextOwned: Boolean = True; const AName: string = 'DataSet'): TFDQuery; virtual;
    function CreateTransaction(const AContextOwned: Boolean = True): TFDTransaction; virtual;

    // A stored procedure, prepared (its parameters from the database) and with the values of its
    // input parameters injected as for queries (path, query, form... parameters with the same
    // name); its output parameters are not touched. Context owned: freed after the request.
    function CreateStoredProc(const AStoredProcName: string; const ATransaction: TFDTransaction = nil;
      const AContextOwned: Boolean = True; const AName: string = 'DataSet'): TFDStoredProc; virtual;
    // a stored procedure that returns a result set, open: return it from a method as a dataset
    function OpenStoredProc(const AStoredProcName: string; const ATransaction: TFDTransaction = nil;
      const AOnBeforeOpen: TProc<TFDStoredProc> = nil; const AContextOwned: Boolean = True;
      const AName: string = 'DataSet'): TFDStoredProc; virtual;
    // a stored procedure executed (no result set): the rows affected; its output parameters in
    // AOnAfterExecute
    function ExecStoredProc(const AStoredProcName: string; const ATransaction: TFDTransaction = nil;
      const AOnBeforeExecute: TProc<TFDStoredProc> = nil;
      const AOnAfterExecute: TProc<TFDStoredProc> = nil): Integer; virtual;

    function ExecuteSQL(const ASQL: string; const ATransaction: TFDTransaction = nil;
      const ABeforeExecute: TProc<TFDCommand> = nil;
      const AAfterExecute: TProc<TFDCommand> = nil): Integer; virtual;

    function Query(const ASQL: string): TFDQuery; overload; virtual;

    function Query(const ASQL: string;
      const ATransaction: TFDTransaction): TFDQuery; overload; virtual;

    function Query(const ASQL: string; const ATransaction: TFDTransaction;
      const AContextOwned: Boolean): TFDQuery; overload; virtual;

    function Query(const ASQL: string; const ATransaction: TFDTransaction;
      const AContextOwned: Boolean;
      const AOnBeforeOpen: TProc<TFDQuery>): TFDQuery; overload; virtual;

    procedure Query(const ASQL: string; const ATransaction: TFDTransaction;
      const AOnBeforeOpen: TProc<TFDQuery>;
      const AOnDataSetReady: TProc<TFDQuery>); overload; virtual;

    procedure InTransaction(const ADoSomething: TProc<TFDTransaction>);

    property Connection: TFDConnection read GetConnection;

    class function LoadConnectionDefs(const AParameters: TMARSParameters;
      const ASliceName: string = ''): TArray<string>;
    class procedure CloseConnectionDefs(const AConnectionDefNames: TArray<string>);
    class function CreateConnectionByDefName(const AConnectionDefName: string;
      const AActivation: IMARSActivation = nil): TFDConnection;
    class function GetFDConnectionClass: TFDConnectionClass;

    class constructor CreateClass;
    class property AfterCreateConnection: TAfterCreateConnectionProc read FAfterCreateConnection write FAfterCreateConnection;
    class property CustomFDConnectionClass: TFDConnectionClass read FCustomFDConnectionClass write FCustomFDConnectionClass;
  end;

  function MacroDataTypeToFieldType(const AMacroDataType: TFDMacroDataType): TFieldType;

implementation

uses
  StrUtils, Variants
, MARS.Core.Utils, MARS.Data.Utils, MARS.Rtti.Utils
, MARS.Data.FireDAC.InjectionService
, MARS.Data.FireDAC.ReadersAndWriters
, MARS.Core.Activation
;

function MacroDataTypeToFieldType(const AMacroDataType: TFDMacroDataType): TFieldType;
begin
  case AMacroDataType of
    mdUnknown: Result := ftUnknown;
    mdString: Result := ftString;
    mdIdentifier: Result := ftString; // !!!
    mdInteger: Result := ftInteger;
    mdBoolean: Result := ftBoolean;
    mdFloat: Result := ftFloat;
    mdDate: Result := ftDate;
    mdTime: Result := ftTime;
    mdDateTime: Result := ftDateTime;
    mdRaw: Result := ftUnknown;   // ???
    else
      Result := ftUnknown;
  end;
end;

function GetAsTStrings(const AParameters: TMARSParameters): TStrings;
var
  LParam: TPair<string, TValue>;
begin
  Result := TStringList.Create;
  try
    // the text as written in the ini: the guessed value would turn Password=007 into 7
    for LParam in AParameters do
      Result.Values[LParam.Key] := AParameters.ByNameAsText(LParam.Key);
  except
    Result.Free;
    raise;
  end;
end;

class function TMARSFireDAC.LoadConnectionDefs(const AParameters: TMARSParameters;
  const ASliceName: string = ''): TArray<string>;
var
  LData, LConnectionParams: TMARSParameters;
  LConnectionDefNames: TArray<string>;
  LConnectionDefName: string;
  LParams: TStrings;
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
        LParams := GetAsTStrings(LConnectionParams);
        try
          if FDManager.ConnectionDefs.FindConnectionDef(LConnectionDefName) = nil then
          begin
            FDManager.AddConnectionDef(LConnectionDefName, LParams.Values['DriverID'], LParams);
            Result := Result + [LConnectionDefName];
          end;
        finally
          LParams.Free;
        end;
      finally
        LConnectionParams.Free;
      end;
    end;
  finally
    LData.Free;
  end;
end;

function TMARSFireDAC.Query(const ASQL: string;
  const ATransaction: TFDTransaction): TFDQuery;
begin
  Result := Query(ASQL, ATransaction, True);
end;

function TMARSFireDAC.Query(const ASQL: string;
  const ATransaction: TFDTransaction; const AContextOwned: Boolean;
  const AOnBeforeOpen: TProc<TFDQuery>): TFDQuery;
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

function TMARSFireDAC.Query(const ASQL: string): TFDQuery;
begin
  Result := Query(ASQL, nil, True);
end;

procedure TMARSFireDAC.Query(const ASQL: string; const ATransaction: TFDTransaction;
  const AOnBeforeOpen, AOnDataSetReady: TProc<TFDQuery>);
var
  LQuery: TFDQuery;
begin
  LQuery := Query(ASQL, ATransaction, False, AOnBeforeOpen);
  try
    if Assigned(AOnDataSetReady) then
      AOnDataSetReady(LQuery);
  finally
    LQuery.Free;
  end;
end;

function TMARSFireDAC.Query(const ASQL: string;
  const ATransaction: TFDTransaction; const AContextOwned: Boolean): TFDQuery;
begin
  Result := CreateQuery(ASQL, ATransaction, AContextOwned);
  Result.Open;
end;

class function TMARSFireDAC.CreateConnectionByDefName(const AConnectionDefName: string;
  const AActivation: IMARSActivation = nil): TFDConnection;
begin
  Result := GetFDConnectionClass().Create(nil);
  try
    if AConnectionDefName <> '' then
      Result.ConnectionDefName := AConnectionDefName;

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

{ TMARSFireDAC }

function DataSetByName(const ADataSets: TArray<TFDDataSet>; const AName: string): TFDDataSet;
var
  LCurrent: TFDDataSet;
begin
  Result := nil;
  for LCurrent in ADataSets do
    if SameText(LCurrent.Name, AName) then
    begin
      Result := LCurrent;
      Break;
    end;
  if Result = nil then
    raise EMARSFireDACException.CreateFmt('DataSet %s not found', [AName]);
end;

function TMARSFireDAC.ApplyUpdates(const ADelta: TFDMemTable;
  const ATableAdapter: TFDTableAdapter;
  const AMaxErrors: Integer): TMARSFDApplyUpdatesRes;
var
  LFDMemTable: TMARSFDMemTable;
  LFDAdapter: TFDTableAdapter;
begin
  Assert(ATableAdapter <> nil);

  Result.Clear;

  LFDMemTable := TMARSFDMemTable.Create(nil);
  try
    LFDMemTable.Name := ATableAdapter.Name;
    LFDAdapter := TFDTableAdapter.Create(nil);
    try
      if Assigned(ATableAdapter.SelectCommand) then
        LFDAdapter.SelectCommand := ATableAdapter.SelectCommand;
      if Assigned(ATableAdapter.InsertCommand) then
        LFDAdapter.InsertCommand := ATableAdapter.InsertCommand;
      if Assigned(ATableAdapter.UpdateCommand) then
        LFDAdapter.UpdateCommand := ATableAdapter.UpdateCommand;
      if Assigned(ATableAdapter.DeleteCommand) then
        LFDAdapter.DeleteCommand := ATableAdapter.DeleteCommand;

      LFDAdapter.UpdateTableName := ATableAdapter.UpdateTableName;
      if LFDAdapter.UpdateTableName = '' then
        LFDAdapter.UpdateTableName := LFDAdapter.SelectCommand.UpdateOptions.UpdateTableName;

      LFDMemTable.ResourceOptions.StoreItems := [siMeta, siDelta];
      LFDMemTable.CachedUpdates := True;
      LFDMemTable.Adapter := LFDAdapter;
      LFDMemTable.Data := ADelta.Data;
      LFDMemTable.ApplyUpdates(AMaxErrors);
      Result := LFDMemTable.ApplyUpdatesRes;
    finally
      LFDAdapter.Free;
    end;
  finally
    LFDMemTable.Free;
  end;
end;

function TMARSFireDAC.ApplyUpdates(ADataSets: TArray<TFDDataSet>;
  ADeltas: TArray<TFDMemTable>;
  AOnBeforeApplyUpdates: TProc<TFDDataSet, TFDMemTable>): TArray<TMARSFDApplyUpdatesRes>;
var
  LDelta: TFDMemTable;
  LDataSet: TFDAdaptedDataSet;
  LFDAdapter: TFDTableAdapter;
  LField: TField;
begin
  Result := [];
  for LDelta in ADeltas do
  begin
    LDataSet := DataSetByName(ADataSets, LDelta.Name) as TFDAdaptedDataSet;
    Assert(LDataSet <> nil);
    Assert(LDataSet.Command <> nil);

    InjectMacroAndParamValues(LDataSet.Command);

    // the delta comes from the client, structure included: only the columns of the dataset of
    // the server, or a column the SELECT does not publish (ROLE) could be written too
    if not LDataSet.Active then
      LDataSet.FieldDefs.Update;
    for LField in LDelta.Fields do
      if (LDataSet.FindField(LField.FieldName) = nil) and (LDataSet.FieldDefs.IndexOf(LField.FieldName) < 0) then
        raise EMARSFireDACException.Create(
          Format('Column %s is not in dataset %s', [LField.FieldName, LDataSet.Name]), 400);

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

class procedure TMARSFireDAC.CloseConnectionDefs(
  const AConnectionDefNames: TArray<string>);
var
  LConnectionDefName: string;
begin
  for LConnectionDefName in AConnectionDefNames do
    FDManager.CloseConnectionDef(LConnectionDefName);
end;

class constructor TMARSFireDAC.CreateClass;
begin
  FAfterCreateConnection := nil;
  FCustomFDConnectionClass := nil;
end;

function TMARSFireDAC.CreateCommand(const ASQL: string;
  const ATransaction: TFDTransaction; const AContextOwned: Boolean): TFDCommand;
begin
  Result := TFDCommand.Create(nil);
  try
    Result.Connection := Connection;
    Result.Transaction := ATransaction;
    Result.CommandText.Text := ASQL;
    InjectMacroAndParamValues(Result);
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMARSFireDAC.CreateQuery(const ASQL: string; const ATransaction: TFDTransaction;
  const AContextOwned: Boolean; const AName: string): TFDQuery;
begin
  Result := TFDQuery.Create(nil);
  try
    Result.Name := AName;
    Result.Connection := Connection;
    Result.Transaction := ATransaction;
    Result.SQL.Text := ASQL;
    InjectMacroAndParamValues(Result.Command);
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMARSFireDAC.CreateStoredProc(const AStoredProcName: string;
  const ATransaction: TFDTransaction; const AContextOwned: Boolean; const AName: string): TFDStoredProc;
begin
  Result := TFDStoredProc.Create(nil);
  try
    Result.Name := AName;
    Result.Connection := Connection;
    Result.Transaction := ATransaction;
    Result.StoredProcName := AStoredProcName;
    // the parameters, from the metadata of the procedure
    Result.Prepare;
    InjectParamValues(Result.Command);
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMARSFireDAC.OpenStoredProc(const AStoredProcName: string;
  const ATransaction: TFDTransaction; const AOnBeforeOpen: TProc<TFDStoredProc>;
  const AContextOwned: Boolean; const AName: string): TFDStoredProc;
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

function TMARSFireDAC.ExecStoredProc(const AStoredProcName: string;
  const ATransaction: TFDTransaction; const AOnBeforeExecute,
  AOnAfterExecute: TProc<TFDStoredProc>): Integer;
var
  LStoredProc: TFDStoredProc;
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

function TMARSFireDAC.CreateTransaction(const AContextOwned: Boolean): TFDTransaction;
begin
  Result := TFDTransaction.Create(nil);
  try
    Result.Connection := Connection;
    if AContextOwned and Assigned(Activation) then
      Activation.AddToContext(Result);
  except
    Result.Free;
    raise;
  end;
end;

destructor TMARSFireDAC.Destroy;
begin
  FreeAndNil(FConnection);
  inherited;
end;

procedure TMARSFireDAC.DoUpdateError(ASender: TDataSet;
  AException: EFDException; ARow: TFDDatSRow; ARequest: TFDUpdateRequest;
  var AAction: TFDErrorAction);
begin

end;

function TMARSFireDAC.ExecuteSQL(const ASQL: string; const ATransaction: TFDTransaction;
  const ABeforeExecute, AAfterExecute: TProc<TFDCommand>): Integer;
var
  LCommand: TFDCommand;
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

function TMARSFireDAC.GetConnection: TFDConnection;
begin
  if not Assigned(FConnection) then
    FConnection := CreateConnectionByDefName(ConnectionDefName, Activation);
  Result := FConnection;
end;

class function TMARSFireDAC.GetFDConnectionClass: TFDConnectionClass;
begin
  Result := TFDConnection;
  if Assigned(FCustomFDConnectionClass) then
    Result := FCustomFDConnectionClass;
end;

procedure TMARSFireDAC.InjectMacroAndParamValues(
  const ACommand: TFDCustomCommand; const AOnlyIfEmpty: Boolean);
begin
  InjectMacroValues(ACommand, AOnlyIfEmpty);
  InjectParamValues(ACommand, AOnlyIfEmpty);
end;

procedure TMARSFireDAC.InjectMacroValues(const ACommand: TFDCustomCommand; const AOnlyIfEmpty: Boolean);
var
  LIndex: Integer;
  LMacro: TFDMacro;
begin
  if not Assigned(ACommand) then
    Exit;

  for LIndex := 0 to ACommand.Macros.Count-1 do
  begin
    LMacro := ACommand.Macros[LIndex];
    if ((not AOnlyIfEmpty) or LMacro.IsNull) then
      LMacro.Value := GetContextValue(LMacro.Name, Activation, MacroDataTypeToFieldType(LMacro.DataType)).AsVariant;
  end;
end;

procedure TMARSFireDAC.InjectParamValues(const ACommand: TFDCustomCommand; const AOnlyIfEmpty: Boolean);
var
  LIndex: Integer;
  LParam: TFDParam;
begin
  if not Assigned(ACommand) then
    Exit;
  for LIndex := 0 to ACommand.Params.Count-1 do
  begin
    LParam := ACommand.Params[LIndex];
    // the values of the request go into the input parameters only (stored procedures, #65)
    if LParam.ParamType in [ptOutput, ptResult] then
      Continue;
    if ((not AOnlyIfEmpty) or LParam.IsNull) then
      LParam.Value := GetContextValue(LParam.Name, Activation, LParam.DataType).AsVariant;
  end;
end;

procedure TMARSFireDAC.InTransaction(const ADoSomething: TProc<TFDTransaction>);
var
  LTransaction: TFDTransaction;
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

procedure TMARSFireDAC.SetConnectionDefName(const Value: string);
begin
  if ConnectionDefName <> Value then
  begin
    FreeAndNil(FConnection);
    inherited;
  end;
end;

{ TMARSFDMemTable }

function TMARSFDMemTable.DoApplyUpdates(ATable: TFDDatSTable;
  AMaxErrors: Integer): Integer;
begin
  Result := inherited DoApplyUpdates(ATable, AMaxErrors);
  FApplyUpdatesRes.result := Result;
end;

procedure TMARSFDMemTable.DoBeforeApplyUpdate;
begin
  inherited;
  FApplyUpdatesRes := TMARSFDApplyUpdatesRes.Create(Self.Name);
end;

procedure TMARSFDMemTable.DoUpdateErrorHandler(ARow: TFDDatSRow;
  AException: Exception; ARequest: TFDUpdateRequest;
  var AAction: TFDErrorAction);
begin
  inherited;
  FApplyUpdatesRes.AddError(ARow, AException, ARequest);
end;

initialization
  FDManager.SilentMode := True;

end.
