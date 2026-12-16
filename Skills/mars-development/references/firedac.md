# FireDAC integration

Units: `MARS.Data.FireDAC` (helper + injection), `MARS.Data.FireDAC.Resources` (base resource classes), `MARS.Data.FireDAC.ReadersAndWriters` (dataset serialization). Guarded by the `MARS_FIREDAC` define in `MARS.inc` (on by default).

## Connection definitions come from configuration

In the server ini, each `FireDAC.<DefName>.<Param>` group defines a FireDAC connection def:

```ini
[DefaultEngine]
FireDAC.MAIN_DB.DriverID=FB
FireDAC.MAIN_DB.Database=C:\data\MAIN_DB.FDB
FireDAC.MAIN_DB.User_Name=SYSDBA
FireDAC.MAIN_DB.Password=masterkey
FireDAC.MAIN_DB.Pooled=True
```

`Server.Ignition.pas` loads them at startup:

```pascal
FAvailableConnectionDefs := TMARSFireDAC.LoadConnectionDefs(FEngine.Parameters, 'FireDAC');
// and in the class destructor:
TMARSFireDAC.CloseConnectionDefs(FAvailableConnectionDefs);
```

`TMARSFireDAC.AfterCreateConnection` is an optional hook to tune each `TFDConnection` as it is created.

## Injection

```pascal
type
  [Path('data')]
  TDataResource = class
  protected
    [Context] FD: TMARSFireDAC;              // helper bound to a connection def
    [Context] Connection: TFDConnection;     // raw connection, if preferred
    // pick a specific def (default: the FireDAC.ConnectionDefName application parameter, MAIN_DB):
    // [Context, Connection('MAIN_DB')] FD: TMARSFireDAC;
  end;
```

`ConnectionAttribute` (`[Connection('DefName', AExpandMacros)]`, from `MARS.Data.FireDAC`) selects the connection def by name, on the field/parameter, the method or the resource; without it the def is the `FireDAC.ConnectionDefName` parameter of the application (`DefaultApp.FireDAC.ConnectionDefName`), `MAIN_DB` by default. Link the FireDAC driver unit of the database (i.e. `FireDAC.Phys.FB`).

## Ad-hoc queries with TMARSFireDAC

`TMARSFireDAC` creates context-owned datasets (freed automatically after the response):

```pascal
[GET, Produces(TMediaType.APPLICATION_JSON)]
function TDataResource.Employees: TFDDataSet;
begin
  Result := FD.Query('select * from EMPLOYEE'); // context-owned TFDQuery
end;
```

Useful members: `Query(ASQL [, ATransaction, AContextOwned, AOnBeforeOpen])`, `CreateQuery(...)`, `CreateCommand(...)`, `InTransaction(ADoSomething: TProc<TFDTransaction>)`, `ApplyUpdates(...)`, `Connection`, `ConnectionDefName`.

**Macro/param injection**: `CreateQuery`/`CreateCommand` (so `Query` and `ExecuteSQL` too) fill the params and macros whose name is a context value: `:PathParam_id` (the `{id}` of the path), `:QueryParam_city`, `:FormParam_x`, `:Token_UserName`, `:Token_Claim_x`, `:Token_HasRole_admin`, `Request_*`/`URL_*` properties — no string concatenation. Other params stay null: set them in the `before` callback of `ExecuteSQL(sql, transaction, before, after)` (returns the rows affected; `after` reads output params). Example: `FD.Query('select * from T where ID = :PathParam_id')`. Working demo: `Demos/FireDACDemo` (CRUD, transaction, a stored procedure, `TMARSFDDatasetResource` with deltas). **Stored procedures**: `FD.OpenStoredProc(name, transaction, beforeOpen)` (a context-owned, open `TFDStoredProc`: return it as a dataset), `FD.ExecStoredProc(name, transaction, before, after)` (rows affected; `after` reads output params), `FD.CreateStoredProc(name)`; prepared, so the params come from the database, and the input ones named after the request are injected (never the output ones).

Returning `TFDDataSet` / `TArray<TFDDataSet>` with `Produces(APPLICATION_JSON)` serializes rows as a JSON array (a null field is `null`, a field named `address.city` a nested object). A `[BodyParam]` of type `TFDMemTable` (or `TArray<TFDMemTable>` with `[Consumes(TMediaType.APPLICATION_JSON)]`) reads a plain JSON array of objects, fields from the data (`JSONArrayToDataSet` in `MARS.Data.Utils`). `Produces(TMediaType.APPLICATION_JSON_FireDAC)` (`application/json-firedac`) uses FireDAC's native format instead — lossless for round-tripping with Delphi clients, including deltas.

## Publishing CRUD datasets: TMARSFDDatasetResource

`MARS.Data.FireDAC.Resources.TMARSFDDatasetResource` gives read + batch-update endpoints out of the box:

```pascal
type
  [Path('employees')]
  [SQLStatement('employee', 'select * from EMPLOYEE')] // class-level, repeatable
  TEmployeesResource = class(TMARSFDDatasetResource)
  end;
```

- `[GET] Retrieve: TArray<TFDDataSet>` — opens every statement registered in `SetupStatements` (the default implementation collects all class-level `[SQLStatement(Name, SQL)]` attributes; alternatively override `SetupStatements` and call `Statements.Add(AName, ASQL)` in code) and returns them all.
- `[POST] Update([BodyParam] ADeltas: TArray<TFDMemTable>): TArray<TMARSFDApplyUpdatesRes>` — applies FireDAC deltas posted by a client (typically `TMARSFDResource` on the client side, media type `application/json-firedac`) and reports per-dataset results (`TMARSFDApplyUpdatesRes` has result/errors info). A delta may hold only the columns of the server dataset (any other column: 400, "Column X is not in dataset Y"), so leave out of the `select` what a client must not write; the rows are not checked: do it in `BeforeApplyUpdates`.
- Hooks: `BeforeOpenDataSet` / `AfterOpenDataSet`.

The base class is already annotated `Produces/Consumes` for both `APPLICATION_JSON` and `APPLICATION_JSON_FireDAC`.

`TMARSFDDataModuleResource` (`MARS.Data.FireDAC.DataModule`): a data module as a resource, its published `TFDDataSet` fields returned by GET and updated by POST (deltas); `[RESTInclude]`/`[RESTExclude]`/`[RESTIncludeDefault]` choose them.

For Devart UniDAC, MyDAC, IBDAC, SDAC (same model, whole datasets instead of deltas) see `devart.md`.

## Client side

`MARS.Client.FireDAC` provides `TMARSFDResource`: point it at the resource, call `GET` to fill linked `TFDMemTable`s, edit locally, then `POST` to send deltas back to `Update`. See `client.md`.
