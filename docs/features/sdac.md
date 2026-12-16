---
description: "Devart SDAC (Microsoft SQL Server) in MARS-Curiosity, the Delphi REST library: connect strings, TMARSSDAC helper, datasets as JSON, XML or application/json-sdac, transactions, datasets received from TMARSSDACResource clients."
---

# SDAC

The `MARS.Data.SDAC.*` units integrate **Devart SDAC** (Microsoft SQL Server) with MARS: connection definitions in the configuration, `[Context]` injection of the connection or of the `TMARSSDAC` helper, parameters filled from the request, datasets written as JSON, XML or the SDAC native format and read back from the body. The [Data Access](/features/data-access) page describes the model, the same of FireDAC, UniDAC, MyDAC and IBDAC; the [SDACDemo](/demos/#sdacdemo) puts everything together.

## Requirements

- Devart SDAC, installed in the IDE (its `Lib` folder in the library path).
- The `MARS_SDAC` define: in `Source\MARS.inc` (`{$define MARS_SDAC}`, then rebuild the `MARS.SDAC` and `MARSClient.SDAC` packages), or in the options of the project.

## Units

| Unit | Content |
| --- | --- |
| `MARS.Data.SDAC` | `TMARSSDAC` (the helper), `[Connection]` and its alias `[SDACConnection]`, `[SQLStatement]` |
| `MARS.Data.SDAC.InjectionService` | `[Context]` for `TMSConnection` and `TMARSSDAC` |
| `MARS.Data.SDAC.ReadersAndWriters` | writers for `TMemDataSet` and `TArray<TMemDataSet>`, reader for `TArray<TMemDataSet>` |
| `MARS.Data.SDAC.Utils` | `TMSDataSets` (the native format), `APPLICATION_JSON_SDAC` |
| `MARS.Client.SDAC` | the [client components](/client/devart) |

Add `MARS.Data.SDAC` to the `uses` of the ignition: it brings in the injection service and the readers/writers. Add `MARS.Data.MessageBodyWriters` too (the template has it) for plain JSON and XML.

## Connection definitions

```pascal
// Server.Ignition
FAvailableConnectionDefs := TMARSSDAC.LoadConnectionDefs(FEngine.Parameters, 'SDAC');
// class destructor
TMARSSDAC.CloseConnectionDefs(FAvailableConnectionDefs);
```

A definition is an SDAC connect string. Write its items as `SDAC.<name>.<item>` keys, or the whole string in `SDAC.<name>.ConnectString`:

```ini
SDAC.MAIN_DB.Data Source=localhost
SDAC.MAIN_DB.Initial Catalog=mars_demo
SDAC.MAIN_DB.User ID=mars
SDAC.MAIN_DB.Password=secret

SDAC.REPORTS.ConnectString=Server=reports;Database=stats;Authentication=Windows
```

`LoadConnectionDefs` stores the connect strings (a definition loaded again replaces the previous one) and returns their names; `CloseConnectionDefs` forgets them. Every connection has `LoginPrompt = False` (a server has no one to ask). A definition that does not exist raises an `EMARSSDACException` when a connection is requested.

For options that are not items of the connect string, set `AfterCreateConnection`:

```pascal
TMARSSDAC.AfterCreateConnection :=
  procedure (const AConnection: TMSConnection; const AActivation: IMARSActivation)
  begin
    AConnection.Options.ApplicationName := 'MARS server';
    AConnection.ConnectionTimeout := 5;
  end;
```

## Injection

```pascal
[Path('customers')]
TCustomersResource = class
protected
  [Context] SDAC: TMARSSDAC;                                    // SDAC.ConnectionDefName, MAIN_DB
  [Context, SDACConnection('REPORTS')] Reports: TMSConnection;   // a specific definition
end;
```

The rules are the ones of [Data Access](/features/data-access#injection): `[Connection]`/`[SDACConnection]` on the field, the method or the resource, then the `SDAC.ConnectionDefName` parameter of the application (`DefaultApp.SDAC.ConnectionDefName=MAIN_DB`); `SDAC.ConnectionExpandMacros` (or the second argument of the attribute) resolves the name as a context value. `[SDACConnection]` is another name of `[Connection]`, the attribute of all the integrations.

## The `TMARSSDAC` helper

| Member | Purpose |
| --- | --- |
| `Query(sql)` and overloads | Opens a `TMSQuery` owned by the request: return it from the method. Overloads take a transaction, the ownership, a callback before `Open`, a callback when ready. |
| `CreateQuery`, `CreateCommand` (`TMSSQL`), `CreateTransaction` (`TMSTransaction`, unit `MSTransaction`) | The objects, with parameters and macros already filled. |
| `ExecuteSQL(sql, transaction, before, after)` | Executes a statement, returns the number of affected rows. |
| `OpenStoredProc`, `ExecStoredProc`, `CreateStoredProc` (`TMSStoredProc`) | Stored procedures: the rows (owned by the request), or the affected rows and the output parameters; input parameters filled from the request. As in [Data Access](/features/data-access#the-helper). |
| `InTransaction(proc)` | Commit when `proc` ends, rollback when it raises an exception. |
| `InjectParamValues(params)`, `InjectMacroValues(macros)`, `InjectMacroAndParamValues(command or dataset)` | Fill parameters and macros from the request. |
| `SetName<T>`, `Connection`, `ConnectionDefName`, `Activation` | As in [Data Access](/features/data-access#the-helper). |
| `GetContextValue`, `AddContextValueProvider`, `AfterCreateConnection` (class) | Context values, custom providers, connection setup. |

### Returning datasets

```pascal
[GET, Produces(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_XML), Produces(APPLICATION_JSON_SDAC)]
function List([QueryParam('city')] const ACity: string): TMSQuery;
begin
  if ACity = '' then
    Result := SDAC.Query('select * from customers order by name')
  else
    Result := SDAC.Query('select * from customers where city = :QueryParam_city order by name');
end;

[GET, Path('summary'), Produces(TMediaType.APPLICATION_JSON), Produces(APPLICATION_JSON_SDAC)]
function Summary: TArray<TMemDataSet>;
begin
  Result := [
    SDAC.SetName<TMSQuery>(SDAC.Query('select * from customers'), 'Customers')
  , SDAC.SetName<TMSQuery>(SDAC.Query('select city, count(*) as customers from customers group by city'), 'Cities')
  ];
end;
```

An array of datasets is declared as `TArray<TMemDataSet>` (`MemDS`), the base class of `TMSQuery` and `TVirtualTable`.

### Commands and parameters

Parameters named after the request (`:PathParam_id`, `:QueryParam_city`, `:Token_UserName`, see [context values](/features/data-access#parameters-and-macros-from-the-request)) are filled automatically; set the others in the `before` callback:

```pascal
[POST, Consumes(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_JSON)]
function Add([BodyParam] const ACustomer: TCustomer): TMSQuery;
begin
  // OUTPUT returns the new record, its id included
  Result := SDAC.Query('insert into customers (name, city) output inserted.* values (:name, :city)', nil, True,
    procedure (AQuery: TMSQuery)
    begin
      AQuery.ParamByName('name').AsString := ACustomer.name;
      AQuery.ParamByName('city').AsString := ACustomer.city;
    end
  );
end;

[PUT, Path('{id}'), Consumes(TMediaType.APPLICATION_JSON)]
function Update([BodyParam] const ACustomer: TCustomer): TMSQuery;
begin
  if SDAC.ExecuteSQL('update customers set name = :name, city = :city where id = :PathParam_id', nil,
    procedure (ACommand: TMSSQL)
    begin
      ACommand.ParamByName('name').AsString := ACustomer.name;
      ACommand.ParamByName('city').AsString := ACustomer.city;
    end) = 0
  then
    raise EMARSHttpException.Create('Customer not found', 404);
  Result := SDAC.Query('select * from customers where id = :PathParam_id');
end;
```

Macros use the SDAC syntax (`&QueryParam_orderBy`): validate their value, they become part of the SQL.

## Transactions

SQL Server has one transaction per connection (session), so SDAC commands and queries have no `Transaction` property: every statement executed on the connection while a transaction is active is part of it. The `ATransaction` arguments of `TMARSSDAC` are there for symmetry with the other integrations; they only check that the transaction belongs to the connection of the helper. `CreateTransaction` connects the connection and returns a local transaction: a `TMSTransaction` created as is would be a distributed one (MSDTC), which the server may refuse ("the transaction manager has disabled its support for remote/network transactions").

```pascal
SDAC.InTransaction(
  procedure (ATransaction: TMSTransaction)
  begin
    if SDAC.ExecuteSQL('update customers set credit = credit - :QueryParam_amount'
      + ' where id = :QueryParam_from and credit >= :QueryParam_amount', ATransaction) = 0 then
      raise EMARSHttpException.Create('Insufficient credit', 409); // rollback
    SDAC.ExecuteSQL('update customers set credit = credit + :QueryParam_amount'
      + ' where id = :QueryParam_to', ATransaction);
  end
);
```

Outside a transaction the statements run in auto-commit mode (the default of the server).

::: tip COM
SDAC connects through OLE DB, a COM interface: COM must be initialized in the thread that uses it, and the threads of the HTTP servers do not have it. Set the `COM.Initialize=true` engine parameter (Windows): the engine initializes COM for each request. Code that uses SDAC in another thread (the main thread of a console server, i.e. in the ignition, or a thread of yours) calls `CoInitialize` (`Winapi.ActiveX`) first. See [Engine parameters](/reference/parameters#engine-parameters).

On Linux (Linux64: the daemon, the console server, the Apache module) SDAC connects in Direct mode, over TCP, without OLE DB: no COM there, keep `CoInitialize` in `{$IFDEF MSWINDOWS}`. The library path of Linux64 must list `Lib\Linux64` of SDAC: the installer may not add it.
:::

## Receiving datasets

SDAC has no delta: a client sends whole datasets in the native format ([`TMARSSDACResource`](/client/devart) with `SendData`). A method receives them as `TArray<TMemDataSet>` (`TVirtualTable`s, freed by MARS after the method); declare `[Consumes(APPLICATION_JSON_SDAC)]`, the reader is chosen by it. Insert or update the records yourself:

```pascal
[POST, Path('import'), Consumes(APPLICATION_JSON_SDAC), Produces(TMediaType.APPLICATION_JSON)]
function Import([BodyParam] const AData: TArray<TMemDataSet>): TImportResult;
var
  LCount: Integer;
begin
  LCount := 0;
  SDAC.InTransaction(
    procedure (ATransaction: TMSTransaction)
    var
      LDataSet: TMemDataSet;
      LCommand: TMSSQL;
    begin
      LCommand := SDAC.CreateCommand(
          'insert into customers (name, city) values (:name, :city)', ATransaction);
      for LDataSet in AData do
      begin
        LDataSet.First;
        while not LDataSet.Eof do
        begin
          LCommand.ParamByName('name').AsString := LDataSet.FieldByName('name').AsString;
          LCommand.ParamByName('city').AsString := LDataSet.FieldByName('city').AsString;
          LCommand.Execute;
          Inc(LCount);
          LDataSet.Next;
        end;
      end;
    end
  );
  Result.imported := LCount; // TImportResult = record imported: Integer; end
end;
```

## Wire formats

| Media type | Constant | Format |
| --- | --- | --- |
| `application/json` | `TMediaType.APPLICATION_JSON` | an array of records; an object with one array per dataset for `TArray<TMemDataSet>` |
| `application/xml` | `TMediaType.APPLICATION_XML` | `<dataset><row>…</row></dataset>` |
| `application/json-sdac` | `APPLICATION_JSON_SDAC` (`MARS.Data.SDAC.Utils`) | an object with one member per dataset: the XML of `TMemDataSet.SaveToXML` (data and field definitions), zipped, Base64 |
| `application/octet-stream` | `TMediaType.APPLICATION_OCTET_STREAM` | the XML of `SaveToXML` of a single dataset |

`TMSDataSets` (`MARS.Data.SDAC.Utils`) encodes and decodes the native format: `ToJSON`, `FromJSON` (to `TVirtualTable`s), `DataSetToEncodedXMLString`, `EncodedXMLStringToDataSet`, `FreeAll`.

## With other integrations

SDAC works in the same server with FireDAC, MyDAC or IBDAC: distinct media types, distinct readers (chosen by `[Consumes]`), one `[Connection]` attribute. Do not enable it together with UniDAC.

## See also

- [Data Access](/features/data-access), [Devart Client](/client/devart), [SDACDemo](/demos/#sdacdemo).
- [MyDAC](/features/mydac), [IBDAC](/features/ibdac), [UniDAC](/features/unidac), [FireDAC](/features/firedac).
