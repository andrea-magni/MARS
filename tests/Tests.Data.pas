unit Tests.Data;

// The dataset utilities of MARS.Data.Utils on the EMPLOYEES table of the FireDAC demo database;
// with FPC on a TBufDataset (fcl-db) with the first columns of that table.

{$I MARS.inc}

interface

uses
  {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}System.Classes, System.SysUtils
, DUnitX.TestFramework
{$IFDEF FPC}
, Data.DB, Data.BufDataset
{$ELSE}
, FireDAC.Stan.Param, FireDAC.Comp.Client, FireDAC.Comp.DataSet, FireDAC.ConsoleUI.Wait, FireDAC.Phys.SQLite
{$ENDIF}
, MARS.Core.URL, MARS.Core.Utils, MARS.Data.Utils
;

{$I MARS.FPC.RTTI.inc}

type
  {$IFDEF FPC}
  TFDMemTable = TBufDataset;
  {$ENDIF}

  [TestFixture('Data')]
  TMARSDataTest = class(TObject)
  private
    {$IFDEF FPC}
    FDQuery1: TBufDataset;
    {$ELSE}
    FDConnection: TFDConnection;
    FDQuery1, FDQuery2, FDQuery3: TFDCustomQuery;
    {$ENDIF}
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test] procedure UtilsDataSetToJSONArray();
    [Test] procedure UtilsDataSetToJSONArrayEx();
    [Test] procedure UtilsDataSetToJSONArrayEx2();
    [Test] procedure UtilsDataSetToXMLEscapesValues();
  end;

implementation

uses
  System.IOUtils{$IFNDEF FPC}, Data.DB{$ENDIF}, System.JSON, System.Generics.Collections
, MARS.Core.JSON, MARS.Core.Activation.Interfaces
{$IFNDEF FPC}
, Tests.FireDAC
{$ENDIF}
;

{ TMARSDataTest }

procedure TMARSDataTest.UtilsDataSetToXMLEscapesValues;
var
  LTable: TFDMemTable;
begin
  LTable := TFDMemTable.Create(nil);
  try
    LTable.FieldDefs.Add('Name', ftString, 50);
    LTable.CreateDataSet;
    LTable.AppendRecord(['<b>Tom & "Jerry"</b>']);
    Assert.AreEqual('<dataset><row><Name>&lt;b&gt;Tom &amp; &quot;Jerry&quot;&lt;/b&gt;</Name></row></dataset>'
      , DataSetToXML(LTable));
  finally
    LTable.Free;
  end;
end;

procedure TMARSDataTest.UtilsDataSetToJSONArray;
var
  LNumericField: TNumericField;
  LJSON: TJSONArray;
  LFirstElement: TJSONValue;
begin
  Assert.IsTrue(FDQuery1.FieldByName('EmployeeID') is TNumericField, 'EmployeeID is TNumericField');

  LNumericField := FDQuery1.FieldByName('EmployeeID') as TNumericField;

  LNumericField.DisplayFormat := '000';

  LJSON := DataSetToJSONArray(FDQuery1);
  Assert.IsNotNull(LJSON, 'Serialization to JSON');
  Assert.InheritsFrom(LJSON.ClassType, TJSONArray, 'JSON is TJSONArray');
  Assert.IsTrue(LJSON.Count > 0, 'Array is not empty');
  try

    LFirstElement := LJSON.Items[0];
    Assert.InheritsFrom(LFirstElement.ClassType, TJSONObject, 'Element is TJSONObject');

    Assert.IsTrue(LFirstElement.P['EmployeeID'].ClassType = TJSONNumber, 'Numeric field should be TJSONNumber but it is not');
  finally
    FreeAndNil(LJSON);
  end;
end;

procedure TMARSDataTest.UtilsDataSetToJSONArrayEx;
var
  LJSON: TJSONArray;
  LFirstElement: TJSONValue;
begin
  LJSON := DataSetToJSONArray(
    FDQuery1
  , nil
  , function (const AArray: TJSONArray; const AElement: TJSONObject): Boolean
    var LOtherFields: TJSONObject;
    begin
      AElement.AddPair('customBool', True);

      LOtherFields := RecordToJSONObject(
        FDQuery1
      , ''
      , function (var APairName: string; const AField: TField): Boolean
        begin
          Result := AField.Index >= 5;
        end
      );

      AElement.AddPair('otherFields', LOtherFields);

      Result := True;
    end
  , function (var APairName: string; const AField: TField): Boolean
    begin
      Result := AField.Index < 5;
      if AField.Index = 3 then
        APairName := 'field_no_4';
    end
  );

  Assert.IsNotNull(LJSON, 'Serialization to JSON');
  Assert.InheritsFrom(LJSON.ClassType, TJSONArray, 'JSON is TJSONArray');
  Assert.IsTrue(LJSON.Count > 0, 'Array is not empty');
  try

    LFirstElement := LJSON.Items[0];
    Assert.InheritsFrom(LFirstElement.ClassType, TJSONObject, 'Element is TJSONObject');

    Assert.IsTrue(LFirstElement.P['customBool'] is TJSONBool, 'customBool pair with boolean value is missing');
    Assert.IsTrue(LFirstElement.P['otherFields'].ClassType = TJSONObject, 'otherFields pair with object value is missing');
    Assert.IsNotNull(LFirstElement.FindValue('field_no_4'), 'field_no_4 is missing');
    Log(LFirstElement.Format);
  finally
    FreeAndNil(LJSON);
  end;
end;

procedure TMARSDataTest.UtilsDataSetToJSONArrayEx2;
var
  LJSON: TJSONArray;
  LFirstElement: TJSONValue;
begin
  LJSON := DataSetToJSONArray(
    FDQuery1
  , nil
  , function (const AArray: TJSONArray; const AElement: TJSONObject): Boolean
    var
      LOtherFields: TJSONArray;
      LField: TField;
      LElement: TJSONObject;
    begin
      LOtherFields := TJSONArray.Create;
      for LField in FDQuery1.Fields do
      begin
        if LField.Index > 5 then
        begin
          LElement := TJSONObject.Create;
          LElement.WriteStringValue('fieldName', LField.FieldName);
          FieldToJSONObject(LElement, 'value', LField);
          LOtherFields.Add(LElement);
        end;
      end;

      AElement.AddPair('otherFields', LOtherFields);

      Result := True;
    end
  , function (var APairName: string; const AField: TField): Boolean
    begin
      Result := AField.Index < 5;
      if AField.Index = 3 then
        APairName := 'field_no_4';
    end
  );

  Assert.IsNotNull(LJSON, 'Serialization to JSON');
  Assert.InheritsFrom(LJSON.ClassType, TJSONArray, 'JSON is TJSONArray');
  Assert.IsTrue(LJSON.Count > 0, 'Array is not empty');
  try

    LFirstElement := LJSON.Items[0];
    Assert.InheritsFrom(LFirstElement.ClassType, TJSONObject, 'Element is TJSONObject');

    Assert.IsTrue(LFirstElement.P['otherFields'].ClassType = TJSONArray, 'otherFields pair with array value is missing');
    Assert.IsNotNull(LFirstElement.FindValue('field_no_4'), 'field_no_4 is missing');

    Log(LFirstElement.Format);

  finally
    FreeAndNil(LJSON);
  end;
end;


{$IFDEF FPC}
procedure TMARSDataTest.Setup;
begin
  // the first columns of EMPLOYEES (FDDemo.sdb)
  FDQuery1 := TBufDataset.Create(nil);
  try
    FDQuery1.FieldDefs.Add('EmployeeID', ftInteger);
    FDQuery1.FieldDefs.Add('LastName', ftString, 20);
    FDQuery1.FieldDefs.Add('FirstName', ftString, 10);
    FDQuery1.FieldDefs.Add('Title', ftString, 30);
    FDQuery1.FieldDefs.Add('TitleOfCourtesy', ftString, 25);
    FDQuery1.FieldDefs.Add('BirthDate', ftDateTime);
    FDQuery1.FieldDefs.Add('HireDate', ftDateTime);
    FDQuery1.FieldDefs.Add('Address', ftString, 60);
    FDQuery1.FieldDefs.Add('City', ftString, 15);
    FDQuery1.CreateDataset;
    FDQuery1.AppendRecord([1, 'Davolio', 'Nancy', 'Sales Representative', 'Ms.',
      EncodeDate(1948, 12, 8), EncodeDate(1992, 5, 1), '507 - 20th Ave. E. Apt. 2A', 'Seattle']);
    FDQuery1.AppendRecord([2, 'Fuller', 'Andrew', 'Vice President, Sales', 'Dr.',
      EncodeDate(1952, 2, 19), EncodeDate(1992, 8, 14), '908 W. Capital Way', 'Tacoma']);
    FDQuery1.First;
    FDQuery1.Name := 'EmployeesQuery';
  except
    FreeAndNil(FDQuery1);
    raise;
  end;
end;

procedure TMARSDataTest.TearDown;
begin
  FreeAndNil(FDQuery1);
end;
{$ELSE}
procedure TMARSDataTest.Setup;
begin
  FDConnection := TFDConnection.Create(nil);
  try
    ConnectToSQLiteDemo(FDConnection);
    Assert.IsTrue(FDConnection.Connected);
  except
    FreeAndNil(FDConnection);
    raise;
  end;

  FDQuery1 := TFDQuery.Create(nil);
  try
    FDQuery1.Connection := FDConnection;
    FDQuery1.Open('select * from EMPLOYEES');
    FDQuery1.Name := 'EmployeesQuery';
    Assert.IsFalse(FDQuery1.IsEmpty, 'FDQuery1 data unavailable');
  except
    FreeAndNil(FDQuery1);
    raise;
  end;

  FDQuery2 := TFDQuery.Create(nil);
  try
    FDQuery2.Connection := FDConnection;
    FDQuery2.Open('select * from CUSTOMERS');
    FDQuery2.Name := 'CustomersQuery';
    Assert.IsFalse(FDQuery2.IsEmpty, 'FDQuery2 data unavailable');
  except
    FreeAndNil(FDQuery2);
    raise;
  end;

  FDQuery3 := TFDQuery.Create(nil);
  try
    FDQuery3.Connection := FDConnection;
    FDQuery3.Open('select * from CATEGORIES');
    FDQuery3.Name := 'CategoriesQuery';
    Assert.IsFalse(FDQuery3.IsEmpty, 'FDQuery3 data unavailable');
  except
    FreeAndNil(FDQuery3);
    raise;
  end;

end;

procedure TMARSDataTest.TearDown;
begin
  FreeAndNil(FDQuery1);
  FreeAndNil(FDQuery2);
  FreeAndNil(FDQuery3);
  FreeAndNil(FDConnection);
end;
{$ENDIF}


initialization
  TDUnitX.RegisterTestFixture(TMARSDataTest);


end.
