(*
  Copyright 2025, MARS-Curiosity library
  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Client.SQLdb;

// Client components for SQLdb datasets (Free Pascal), the counterpart of MARS.Client.FireDAC and of
// the Devart client units: the native format application/json-sqldb (see MARS.Data.SQLdb.Utils)
// into and from TBufDataset instances. POST sends whole datasets (SQLdb has no delta to apply).

{$I MARS.inc}

{$IFNDEF FPC}
  {$MESSAGE ERROR 'MARS.Client.SQLdb is for Free Pascal: with Delphi use MARS.Client.FireDAC or a Devart client unit'}
{$ENDIF}

interface

uses MARS.FPC.Compat,
  System.Classes, System.SysUtils, System.Rtti, System.JSON
, Data.DB, Data.BufDataset
, MARS.Client.Resource, MARS.Client.Client, MARS.Client.Utils
, MARS.Data.SQLdb.Utils
;

type
  TMARSSQLdbResourceDatasets = class;

  TMARSSQLdbResourceDatasetsItem = class(TCollectionItem)
  private
    FDataSet: TBufDataset;
    FDataSetName: string;
    FSendData: Boolean;
    FSynchronize: Boolean;
    procedure SetDataSet(const Value: TBufDataset);
    function Collection: TMARSSQLdbResourceDatasets;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    function GetDisplayName: string; override;
  public
    constructor Create(Collection: TCollection); override;
  published
    property DataSetName: string read FDataSetName write FDataSetName;
    property DataSet: TBufDataset read FDataSet write SetDataSet;
    // POST sends the whole dataset (SQLdb has no delta)
    property SendData: Boolean read FSendData write FSendData default False;
    property Synchronize: Boolean read FSynchronize write FSynchronize default True;
  end;

  TMARSSQLdbResourceDatasets = class(TCollection)
  private
    FOwnerComponent: TComponent;
    function GetItem(Index: Integer): TMARSSQLdbResourceDatasetsItem;
  public
    function Add: TMARSSQLdbResourceDatasetsItem;
    function FindItemByDataSetName(AName: string): TMARSSQLdbResourceDatasetsItem;
    procedure ForEach(const ADoSomething: TProc<TMARSSQLdbResourceDatasetsItem>);
    property Item[Index: Integer]: TMARSSQLdbResourceDatasetsItem read GetItem;
  end;

  /// <summary> Client of a resource that returns one or more SQLdb datasets
  /// (application/json-sqldb): GET fills the TBufDataset of each item, POST sends the
  /// datasets of the items with SendData </summary>
  TMARSSQLdbResource = class(TMARSClientResource)
  private
    FResourceDataSets: TMARSSQLdbResourceDatasets;
    FPOSTResponse: TJSONValue;
  protected
    procedure AfterGET(const AContent: TStream); override;
    procedure BeforePOST(const AContent: TStream); override;
    procedure AfterPOST(const AContent: TStream); override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure AssignTo(Dest: TPersistent); override;
    function GetResponseAsString: string; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  published
    property POSTResponse: TJSONValue read FPOSTResponse;
    property ResourceDataSets: TMARSSQLdbResourceDatasets read FResourceDataSets write FResourceDataSets;
  end;

  /// <summary> Client of a resource that returns a single SQLdb dataset </summary>
  TMARSSQLdbDataSetResource = class(TMARSClientResource)
  private
    FDataSet: TBufDataset;
    FSynchronize: Boolean;
    FSendData: Boolean;
  protected
    procedure SetDataSet(const Value: TBufDataset);
    procedure AssignTo(Dest: TPersistent); override;
    procedure AfterGET(const AContent: TStream); override;
    procedure BeforePOST(const AContent: TStream); override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
  published
    property DataSet: TBufDataset read FDataSet write SetDataSet;
    property Synchronize: Boolean read FSynchronize write FSynchronize default True;
    property SendData: Boolean read FSendData write FSendData default False;
  end;

implementation

uses
  System.StrUtils
, MARS.Core.JSON, MARS.Core.Utils, MARS.Core.Exceptions
;

type
  // the load of a dataset as a method, for TThread.Synchronize
  TDataSetLoader = class
  private
    FEncoded: string;
    FDataSet: TBufDataset;
  public
    constructor Create(const AEncoded: string; const ADataSet: TBufDataset);
    procedure Load;
  end;

constructor TDataSetLoader.Create(const AEncoded: string; const ADataSet: TBufDataset);
begin
  inherited Create;
  FEncoded := AEncoded;
  FDataSet := ADataSet;
end;

procedure TDataSetLoader.Load;
begin
  FDataSet.DisableControls;
  try
    FDataSet.Close;
    TSQLdbDataSets.EncodedStringToDataSet(FEncoded, FDataSet);
    if not FDataSet.Active then
      FDataSet.Open;
  finally
    FDataSet.EnableControls;
  end;
end;

// loads the dataset encoded in AValue (a member of the JSON object of the response) in ADataSet
procedure LoadDataSet(const AValue: TJSONValue; const ADataSet: TBufDataset;
  const ASynchronize: Boolean);
var
  LLoader: TDataSetLoader;
begin
  if not (AValue is TJSONString) then
    raise EMARSException.Create('Invalid JSON format [SQLdb dataset]');
  LLoader := TDataSetLoader.Create(TJSONString(AValue).Value, ADataSet);
  try
    if ASynchronize and (TThread.CurrentThread.ThreadID <> MainThreadID) then
      TThread.Synchronize(nil, LLoader.Load)
    else
      LLoader.Load;
  finally
    LLoader.Free;
  end;
end;

{ TMARSSQLdbResource }

procedure TMARSSQLdbResource.AfterGET(const AContent: TStream);
var
  LJSON: TJSONObject;
  LPair: TJSONPair;
  LItem: TMARSSQLdbResourceDatasetsItem;
  LIndex: Integer;
begin
  inherited;

  LJSON := StreamToJSONValue(AContent) as TJSONObject;
  try
    if not Assigned(LJSON) then
      Exit;

    // purge the items of datasets no more present on the server
    LIndex := 0;
    while LIndex < FResourceDataSets.Count do
    begin
      if LJSON.GetValue(FResourceDataSets.Item[LIndex].DataSetName) = nil then
        FResourceDataSets.Delete(LIndex)
      else
        Inc(LIndex);
    end;

    for LPair in LJSON do
    begin
      LItem := FResourceDataSets.FindItemByDataSetName(LPair.JsonString.Value);
      if not Assigned(LItem) then
      begin
        LItem := FResourceDataSets.Add;
        LItem.DataSetName := LPair.JsonString.Value;
      end;
      if Assigned(LItem.DataSet) then
        LoadDataSet(LPair.JsonValue, LItem.DataSet, LItem.Synchronize);
    end;
  finally
    LJSON.Free;
  end;
end;

procedure TMARSSQLdbResource.AfterPOST(const AContent: TStream);
begin
  inherited;

  FreeAndNil(FPOSTResponse);
  if Client.LastCmdSuccess then
    FPOSTResponse := StreamToJSONValue(AContent);
end;

procedure TMARSSQLdbResource.AssignTo(Dest: TPersistent);
var
  LDest: TMARSSQLdbResource;
begin
  inherited AssignTo(Dest);

  LDest := Dest as TMARSSQLdbResource;
  LDest.ResourceDataSets.Assign(ResourceDataSets);
end;

procedure TMARSSQLdbResource.BeforePOST(const AContent: TStream);
var
  LJSON: TJSONObject;
  LIndex: Integer;
  LItem: TMARSSQLdbResourceDatasetsItem;
begin
  inherited;

  LJSON := TJSONObject.Create;
  try
    for LIndex := 0 to FResourceDataSets.Count - 1 do
    begin
      LItem := FResourceDataSets.Item[LIndex];
      if LItem.SendData and Assigned(LItem.DataSet) and LItem.DataSet.Active then
        LJSON.AddPair(LItem.DataSetName, TSQLdbDataSets.DataSetToEncodedString(LItem.DataSet));
    end;
    JSONValueToStream(LJSON, AContent);
  finally
    LJSON.Free;
  end;
end;

constructor TMARSSQLdbResource.Create(AOwner: TComponent);
begin
  inherited;

  FResourceDataSets := TMARSSQLdbResourceDatasets.Create(TMARSSQLdbResourceDatasetsItem);
  FResourceDataSets.FOwnerComponent := Self;
  SpecificAccept := APPLICATION_JSON_SQLdb;
  SpecificContentType := APPLICATION_JSON_SQLdb;
end;

destructor TMARSSQLdbResource.Destroy;
begin
  FPOSTResponse.Free;
  FResourceDataSets.Free;

  inherited;
end;

function TMARSSQLdbResource.GetResponseAsString: string;
var
  LIndex: Integer;
  LItem: TMARSSQLdbResourceDatasetsItem;
  LDataSetInfo: string;
begin
  Result := inherited GetResponseAsString;

  for LIndex := 0 to FResourceDataSets.Count - 1 do
  begin
    LItem := FResourceDataSets.Item[LIndex];
    if Result <> '' then
      Result := Result + sLineBreak;
    LDataSetInfo := 'N/A';
    if Assigned(LItem.DataSet) then
      LDataSetInfo := IntToStr(LItem.DataSet.RecordCount) + ' records';
    Result := Result + LItem.DataSetName + ': ' + LDataSetInfo;
  end;
end;

procedure TMARSSQLdbResource.Notification(AComponent: TComponent; Operation: TOperation);
var
  LIndex: Integer;
begin
  inherited;

  if (Operation = opRemove) and Assigned(FResourceDataSets) then
    for LIndex := 0 to FResourceDataSets.Count - 1 do
      if FResourceDataSets.Item[LIndex].DataSet = AComponent then
        FResourceDataSets.Item[LIndex].DataSet := nil;
end;

{ TMARSSQLdbResourceDatasets }

function TMARSSQLdbResourceDatasets.Add: TMARSSQLdbResourceDatasetsItem;
begin
  Result := inherited Add as TMARSSQLdbResourceDatasetsItem;
end;

function TMARSSQLdbResourceDatasets.FindItemByDataSetName(AName: string): TMARSSQLdbResourceDatasetsItem;
var
  LIndex: Integer;
begin
  Result := nil;
  for LIndex := 0 to Count - 1 do
    if SameText(GetItem(LIndex).DataSetName, AName) then
    begin
      Result := GetItem(LIndex);
      Break;
    end;
end;

procedure TMARSSQLdbResourceDatasets.ForEach(const ADoSomething: TProc<TMARSSQLdbResourceDatasetsItem>);
var
  LIndex: Integer;
begin
  if Assigned(ADoSomething) then
    for LIndex := 0 to Count - 1 do
      ADoSomething(GetItem(LIndex));
end;

function TMARSSQLdbResourceDatasets.GetItem(Index: Integer): TMARSSQLdbResourceDatasetsItem;
begin
  Result := inherited GetItem(Index) as TMARSSQLdbResourceDatasetsItem;
end;

{ TMARSSQLdbResourceDatasetsItem }

procedure TMARSSQLdbResourceDatasetsItem.AssignTo(Dest: TPersistent);
var
  LDest: TMARSSQLdbResourceDatasetsItem;
begin
  LDest := Dest as TMARSSQLdbResourceDatasetsItem;
  LDest.DataSetName := DataSetName;
  LDest.DataSet := DataSet;
  LDest.SendData := SendData;
  LDest.Synchronize := Synchronize;
end;

function TMARSSQLdbResourceDatasetsItem.Collection: TMARSSQLdbResourceDatasets;
begin
  Result := inherited Collection as TMARSSQLdbResourceDatasets;
end;

constructor TMARSSQLdbResourceDatasetsItem.Create(Collection: TCollection);
begin
  inherited;

  FSendData := False;
  FSynchronize := True;
end;

function TMARSSQLdbResourceDatasetsItem.GetDisplayName: string;
begin
  Result := DataSetName;
  if Assigned(DataSet) then
    Result := Result + ' -> ' + DataSet.Name;
end;

procedure TMARSSQLdbResourceDatasetsItem.SetDataSet(const Value: TBufDataset);
begin
  if FDataSet <> Value then
  begin
    if Assigned(FDataSet) and Assigned(Collection.FOwnerComponent) then
      FDataSet.RemoveFreeNotification(Collection.FOwnerComponent);
    FDataSet := Value;
    if Assigned(FDataSet) and Assigned(Collection.FOwnerComponent) then
      FDataSet.FreeNotification(Collection.FOwnerComponent);
  end;
end;

{ TMARSSQLdbDataSetResource }

procedure TMARSSQLdbDataSetResource.AfterGET(const AContent: TStream);
var
  LJSON: TJSONObject;
begin
  inherited;

  if not Assigned(FDataSet) then
    Exit;

  LJSON := StreamToJSONValue(AContent) as TJSONObject;
  try
    if Assigned(LJSON) and (LJSON.Count > 0) then
      LoadDataSet(LJSON.Pairs[0].JsonValue, FDataSet, FSynchronize);
  finally
    LJSON.Free;
  end;
end;

procedure TMARSSQLdbDataSetResource.AssignTo(Dest: TPersistent);
var
  LDest: TMARSSQLdbDataSetResource;
begin
  inherited AssignTo(Dest);

  LDest := Dest as TMARSSQLdbDataSetResource;
  LDest.DataSet := DataSet;
  LDest.Synchronize := Synchronize;
  LDest.SendData := SendData;
end;

procedure TMARSSQLdbDataSetResource.BeforePOST(const AContent: TStream);
var
  LJSON: TJSONObject;
begin
  inherited;

  if SendData and Assigned(FDataSet) and FDataSet.Active then
  begin
    LJSON := TJSONObject.Create;
    try
      LJSON.AddPair(IfThen(FDataSet.Name <> '', FDataSet.Name, 'DataSet')
        , TSQLdbDataSets.DataSetToEncodedString(FDataSet));
      JSONValueToStream(LJSON, AContent);
    finally
      LJSON.Free;
    end;
  end;
end;

constructor TMARSSQLdbDataSetResource.Create(AOwner: TComponent);
begin
  inherited;

  FSynchronize := True;
  FSendData := False;
  SpecificAccept := APPLICATION_JSON_SQLdb;
  SpecificContentType := APPLICATION_JSON_SQLdb;
end;

procedure TMARSSQLdbDataSetResource.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;

  if (AComponent = FDataSet) and (Operation = opRemove) then
    FDataSet := nil;
end;

procedure TMARSSQLdbDataSetResource.SetDataSet(const Value: TBufDataset);
begin
  if FDataSet <> Value then
  begin
    if Assigned(FDataSet) then
      FDataSet.RemoveFreeNotification(Self);
    FDataSet := Value;
    if Assigned(FDataSet) then
      FDataSet.FreeNotification(Self);
  end;
end;

end.
