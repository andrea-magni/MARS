(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Data.SQLdb.Utils;

// The native format of SQLdb datasets (application/json-sqldb): a JSON object, one member per
// dataset, its value Base64(Zip(the binary packet of TBufDataset)): fields, values and the changes
// not applied yet travel with it, as the formats of FireDAC and of the Devart integrations.

{$I MARS.inc}

{$IFNDEF FPC}
  {$MESSAGE ERROR 'MARS.Data.SQLdb.Utils is for Free Pascal'}
{$ENDIF}

interface

uses MARS.FPC.Compat,
  System.Classes, System.SysUtils, System.Rtti, System.JSON
, Data.DB, Data.BufDataset
, MARS.Core.JSON
;

const
  APPLICATION_JSON_SQLdb = 'application/json-sqldb';

type
  TSQLdbDataSets = class
  protected
    class procedure WriteDataSet(const ADest: TJSONObject; const ADataSet: TCustomBufDataset;
      const ADefaultName: string);
  public
    // Base64(Zip(binary packet))
    class function DataSetToEncodedString(const ADataSet: TCustomBufDataset): string;
    class procedure EncodedStringToDataSet(const AString: string; const ADataSet: TCustomBufDataset);

    class function ToJSON(const ADataSets: TValue): TJSONObject; overload;
    class function ToJSON(const ADataSets: TArray<TCustomBufDataset>): TJSONObject; overload;
    // TBufDataset instances, named after the members: the caller frees them
    class function FromJSON(const AJSON: TJSONObject): TArray<TBufDataset>;
    class procedure FreeAll(var ADataSets: TArray<TBufDataset>);
  end;

implementation

uses
  MARS.Core.Utils, MARS.Core.Exceptions
;

class function TSQLdbDataSets.DataSetToEncodedString(const ADataSet: TCustomBufDataset): string;
var
  LStream, LZippedStream: TMemoryStream;
begin
  LStream := TMemoryStream.Create;
  try
    ADataSet.SaveToStream(LStream, dfBinary);
    LZippedStream := TMemoryStream.Create;
    try
      ZipStream(LStream, LZippedStream);
      Result := StreamToBase64(LZippedStream);
    finally
      LZippedStream.Free;
    end;
  finally
    LStream.Free;
  end;
end;

class procedure TSQLdbDataSets.EncodedStringToDataSet(const AString: string; const ADataSet: TCustomBufDataset);
var
  LZippedStream, LStream: TMemoryStream;
begin
  LZippedStream := TMemoryStream.Create;
  try
    Base64ToStream(AString, LZippedStream);
    LZippedStream.Position := 0;
    LStream := TMemoryStream.Create;
    try
      UnzipStream(LZippedStream, LStream);
      LStream.Position := 0;
      ADataSet.LoadFromStream(LStream, dfBinary);
    finally
      LStream.Free;
    end;
  finally
    LZippedStream.Free;
  end;
end;

class procedure TSQLdbDataSets.WriteDataSet(const ADest: TJSONObject; const ADataSet: TCustomBufDataset;
  const ADefaultName: string);
var
  LName: string;
begin
  if not ADataSet.Active then
    ADataSet.Active := True;
  LName := ADataSet.Name;
  if LName = '' then
    LName := ADefaultName;
  ADest.WriteStringValue(LName, DataSetToEncodedString(ADataSet));
end;

class function TSQLdbDataSets.ToJSON(const ADataSets: TValue): TJSONObject;
var
  LIndex: Integer;
begin
  Result := TJSONObject.Create;
  try
    for LIndex := 0 to ADataSets.GetArrayLength - 1 do
      WriteDataSet(Result, ADataSets.GetArrayElement(LIndex).AsObject as TCustomBufDataset
        , 'DataSet' + IntToStr(LIndex));
  except
    Result.Free;
    raise;
  end;
end;

class function TSQLdbDataSets.ToJSON(const ADataSets: TArray<TCustomBufDataset>): TJSONObject;
var
  LIndex: Integer;
begin
  Result := TJSONObject.Create;
  try
    for LIndex := 0 to High(ADataSets) do
      WriteDataSet(Result, ADataSets[LIndex], 'DataSet' + IntToStr(LIndex));
  except
    Result.Free;
    raise;
  end;
end;

class function TSQLdbDataSets.FromJSON(const AJSON: TJSONObject): TArray<TBufDataset>;
var
  LPair: TJSONPair;
  LDataSet: TBufDataset;
begin
  Result := [];
  try
    for LPair in AJSON do
    begin
      if not (LPair.JsonValue is TJSONString) then
        raise EMARSException.Create('Invalid JSON format [TSQLdbDataSets.FromJSON]');
      LDataSet := TBufDataset.Create(nil);
      try
        EncodedStringToDataSet(TJSONString(LPair.JsonValue).Value, LDataSet);
        if IsValidIdent(LPair.JsonString.Value) then
          LDataSet.Name := LPair.JsonString.Value;
        Result := Result + [LDataSet];
      except
        LDataSet.Free;
        raise;
      end;
    end;
  except
    FreeAll(Result);
    raise;
  end;
end;

class procedure TSQLdbDataSets.FreeAll(var ADataSets: TArray<TBufDataset>);
var
  LDataSet: TBufDataset;
begin
  for LDataSet in ADataSets do
    LDataSet.Free;
  ADataSets := [];
end;

end.
