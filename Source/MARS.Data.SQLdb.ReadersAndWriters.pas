(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Data.SQLdb.ReadersAndWriters;

// SQLdb datasets (TSQLQuery, TBufDataset: TCustomBufDataset) in their native format
// (application/json-sqldb, see MARS.Data.SQLdb.Utils), as a binary packet (application/octet-stream)
// and as XML (the XML packet of TBufDataset). Plain JSON (an array of objects) is the writer of any
// TDataSet (MARS.Data.MessageBodyWriters).

{$I MARS.inc}

{$IFNDEF FPC}
  {$MESSAGE ERROR 'MARS.Data.SQLdb.ReadersAndWriters is for Free Pascal'}
{$ENDIF}

interface

uses MARS.FPC.Compat,
  System.Classes, System.SysUtils, System.Rtti
, Data.DB, Data.BufDataset
, MARS.Core.Attributes, MARS.Core.Activation.Interfaces, MARS.Core.Declarations, MARS.Core.MediaType
, MARS.Core.MessageBodyWriter, MARS.Core.MessageBodyReader
, MARS.Data.SQLdb.Utils
;

{$I MARS.FPC.RTTI.inc}

type
  [Consumes(APPLICATION_JSON_SQLdb)]
  TArraySQLdbDataSetReader = class(TInterfacedObject, IMessageBodyReader)
  public
    function ReadFrom(const AInputData: TBytes; const ADestination: TRttiObject;
      const AMediaType: TMediaType; const AActivation: IMARSActivation): TValue; virtual;
  end;

  [ Produces(TMediaType.APPLICATION_XML)
  , Produces(APPLICATION_JSON_SQLdb)
  , Produces(TMediaType.APPLICATION_OCTET_STREAM)
  ]
  TSQLdbDataSetWriter = class(TInterfacedObject, IMessageBodyWriter)
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);
  end;

  [Produces(APPLICATION_JSON_SQLdb)]
  TArraySQLdbDataSetWriter = class(TInterfacedObject, IMessageBodyWriter)
    procedure WriteTo(const AValue: TValue; const AMediaType: TMediaType;
      AOutputStream: TStream; const AActivation: IMARSActivation);
  end;

implementation

uses
  System.JSON
, MARS.Core.JSON, MARS.Core.Exceptions, MARS.Rtti.Utils
, MARS.Core.MessageBodyWriters, MARS.Core.MessageBodyReaders
, Data.Xml.DataPacketReader // the XML packet of TBufDataset (dfXML)
;

{ TSQLdbDataSetWriter }

procedure TSQLdbDataSetWriter.WriteTo(const AValue: TValue; const AMediaType: TMediaType;
  AOutputStream: TStream; const AActivation: IMARSActivation);
var
  LDataSet: TCustomBufDataset;
  LJSON: TJSONObject;
begin
  LDataSet := AValue.AsObject as TCustomBufDataset;
  if not LDataSet.Active then
    LDataSet.Active := True;

  if AMediaType.Matches(TMediaType.APPLICATION_XML) then
    LDataSet.SaveToStream(AOutputStream, dfXML)
  else if AMediaType.Matches(APPLICATION_JSON_SQLdb) then
  begin
    LJSON := TSQLdbDataSets.ToJSON([LDataSet]);
    try
      TJSONValueWriter.WriteJSONValue(LJSON, AMediaType, AOutputStream, AActivation);
    finally
      LJSON.Free;
    end;
  end
  else if AMediaType.Matches(TMediaType.APPLICATION_OCTET_STREAM) then
    LDataSet.SaveToStream(AOutputStream, dfBinary)
  else
    raise EMARSException.CreateFmt('Unsupported media type: %s', [AMediaType.ToString]);
end;

{ TArraySQLdbDataSetWriter }

procedure TArraySQLdbDataSetWriter.WriteTo(const AValue: TValue; const AMediaType: TMediaType;
  AOutputStream: TStream; const AActivation: IMARSActivation);
var
  LJSON: TJSONObject;
begin
  LJSON := TSQLdbDataSets.ToJSON(AValue);
  try
    TJSONValueWriter.WriteJSONValue(LJSON, AMediaType, AOutputStream, AActivation);
  finally
    LJSON.Free;
  end;
end;

{ TArraySQLdbDataSetReader }

function TArraySQLdbDataSetReader.ReadFrom(const AInputData: TBytes; const ADestination: TRttiObject;
  const AMediaType: TMediaType; const AActivation: IMARSActivation): TValue;
var
  LJSON: TJSONValue;
  LDataSets: TArray<TBufDataset>;
begin
  Result := TValue.Empty;
  // a body the client got wrong (missing, not JSON, not an object, not datasets) is a 400
  LJSON := TJSONValueReader.ReadJSONValue(AInputData, ADestination, AMediaType, AActivation).AsType<TJSONValue>;
  try
    if not (LJSON is TJSONObject) then
      raise EMARSHttpException.Create('Malformed or missing request body (JSON object of SQLdb datasets expected)', 400);
    try
      LDataSets := TSQLdbDataSets.FromJSON(TJSONObject(LJSON));
    except
      on E: EMARSHttpException do
        raise;
      on E: Exception do
        raise EMARSHttpException.Create('Malformed request body (SQLdb datasets): ' + E.Message, 400);
    end;
    // with the type of the destination (each unit has its own type info of TArray<T>)
    TValue.Make(@LDataSets, ADestination.GetRttiType.Handle, Result);
  finally
    LJSON.Free;
  end;
end;

procedure RegisterReadersAndWriters;
begin
  TMARSMessageBodyRegistry.Instance.RegisterWriter<TCustomBufDataset>(TSQLdbDataSetWriter);

  TMARSMessageBodyRegistry.Instance.RegisterWriter(TArraySQLdbDataSetWriter
  , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
    begin
      Result := Assigned(AType) and (AType.IsDynamicArrayOf<TCustomBufDataset>);
    end
  , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
    begin
      Result := TMARSMessageBodyRegistry.AFFINITY_MEDIUM;
    end
  );

  TMARSMessageBodyReaderRegistry.Instance.RegisterReader(TArraySQLdbDataSetReader
  , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Boolean
    begin
      Result := Assigned(AType) and (AType.IsDynamicArrayOf<TBufDataset>);
    end
  , function (AType: TRttiType; const AAttributes: TAttributeArray; AMediaType: string): Integer
    begin
      Result := TMARSMessageBodyRegistry.AFFINITY_MEDIUM;
    end
  );
end;

initialization
  RegisterReadersAndWriters;

end.
