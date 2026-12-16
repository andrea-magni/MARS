(*
  Copyright 2025, MARS-Curiosity - REST Library

  Home: https://github.com/andrea-magni/MARS
*)

unit Server.Database;

interface

uses
  MARS.Utils.Parameters
;

type
  /// <summary> Creates the CUSTOMERS table of the demo, with a few rows, when it does not
  /// exist. The SQL Server database itself must exist (see SDAC.MAIN_DB.Initial Catalog in
  /// Server.ini) </summary>
  TDemoDatabase = class
  public
    /// <summary> Before the connection definitions are loaded </summary>
    class procedure Prepare(const AParameters: TMARSParameters);
    class procedure Setup(const AConnectionDefName: string);
  end;

implementation

uses
  System.SysUtils{$IFDEF MSWINDOWS}, Winapi.ActiveX{$ENDIF}
, MSAccess
, MARS.Data.SDAC
;

class procedure TDemoDatabase.Prepare(const AParameters: TMARSParameters);
begin
  // nothing to prepare for SQL Server (the Firebird demos expand {bin} in the file name of
  // the database)
end;

class procedure TDemoDatabase.Setup(const AConnectionDefName: string);
var
  LSDAC: TMARSSDAC;
  LCount: Integer;
begin
  // no activation here: TMARSSDAC works without one, as long as the statements do not use
  // PathParam_*, QueryParam_*, Token_* and the like
{$IFDEF MSWINDOWS}
  // on Windows SDAC connects through OLE DB (COM): COM.Initialize=true (Server.ini) initializes
  // it in the threads of the requests, this code runs in the thread that starts the server
  CoInitialize(nil);
{$ENDIF}
  LSDAC := TMARSSDAC.Create(AConnectionDefName);
  try
    LSDAC.ExecuteSQL(
        'if object_id(''customers'') is null'
      + ' create table customers ('
      + '  id integer not null identity primary key,'
      + '  name nvarchar(100) not null,'
      + '  city nvarchar(50),'
      + '  credit decimal(12,2) not null default 0'
      + ')'
    );

    LCount := 0;
    LSDAC.Query('select count(*) from customers', nil, nil,
      procedure (AQuery: TMSQuery)
      begin
        LCount := AQuery.Fields[0].AsInteger;
      end
    );

    if LCount = 0 then
      LSDAC.ExecuteSQL(
          'insert into customers (name, city, credit) values'
        + ' (''Ada Lovelace'', ''London'', 1500),'
        + ' (''Alan Turing'', ''London'', 800),'
        + ' (''Grace Hopper'', ''New York'', 2300),'
        + ' (''Niklaus Wirth'', ''Zurich'', 1200),'
        + ' (''Anders Hejlsberg'', ''Copenhagen'', 3100),'
        + ' (''Edsger Dijkstra'', ''Amsterdam'', 950)'
      );
  finally
    LSDAC.Free;
{$IFDEF MSWINDOWS}
    CoUninitialize;
{$ENDIF}
  end;
end;

end.
