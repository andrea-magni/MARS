---
description: "Data access in MARS-Curiosity, the Delphi REST library: ready integrations for FireDAC and Devart UniDAC, MyDAC, IBDAC and SDAC on the same model (connection definitions, [Context] injection, parameters from the request, datasets as JSON, XML or native formats, client components, demos)."
---

# Data Access

MARS does not bundle a data access library: it integrates the ones Delphi developers already use. Four integrations are ready, all built on the same model, so moving from one to another (or reading the code of a project that uses another one) is straightforward:

| Library | Databases | Units | Define | Server package | Client package | Demo |
| --- | --- | --- | --- | --- | --- | --- |
| [FireDAC](/features/firedac) (Embarcadero) | all the FireDAC drivers | `MARS.Data.FireDAC.*` | `MARS_FIREDAC` (on) | `MARS.FireDAC` | `MARSClient.FireDAC` | [FireDACDemo](/demos/#firedacdemo) |
| [UniDAC](/features/unidac) (Devart) | all the UniDAC providers | `MARS.Data.UniDAC.*` | `MARS_UNIDAC` | `MARS.UniDAC` | `MARSClient.UniDAC` | [UniDACDemo](/demos/#unidacdemo) |
| [MyDAC](/features/mydac) (Devart) | MySQL, MariaDB | `MARS.Data.MyDAC.*` | `MARS_MYDAC` | `MARS.MyDAC` | `MARSClient.MyDAC` | [MyDACDemo](/demos/#mydacdemo) |
| [IBDAC](/features/ibdac) (Devart) | InterBase, Firebird | `MARS.Data.IBDAC.*` | `MARS_IBDAC` | `MARS.IBDAC` | `MARSClient.IBDAC` | [IBDACDemo](/demos/#ibdacdemo) |
| [SDAC](/features/sdac) (Devart) | Microsoft SQL Server | `MARS.Data.SDAC.*` | `MARS_SDAC` | `MARS.SDAC` | `MARSClient.SDAC` | [SDACDemo](/demos/#sdacdemo) |

Any other library (an ORM, a different DAC) plugs in the same way through a [custom injection service](/server/injection#writing-a-custom-injection-service): see [Why MARS?](/guide/why-mars#your-data-access-your-choice).

## Enabling an integration

Each integration is compiled only when its define is active. `MARS_FIREDAC` is defined in `Source\MARS.inc`; the Devart ones are there too, commented out:

```pascal
{$define MARS_FIREDAC} // To enable MARS FireDAC support
{.$define MARS_UNIDAC} // To enable MARS Devart UniDAC support
{.$define MARS_MYDAC} // To enable MARS Devart MyDAC support
{.$define MARS_IBDAC} // To enable MARS Devart IBDAC support
{.$define MARS_SDAC} // To enable MARS Devart SDAC support
```

Remove the dot to enable one for every project, then rebuild its packages. A single project can instead define it in its own options (*Project > Options > Delphi Compiler > Conditional defines*), as the demos do: the units come from the `Source` folder through the search path.

The setup has a page for the Devart libraries: the ones it finds are checked (UniDAC or the others, not both), it enables their defines in `Source\MARS.inc` and builds their packages, and an upgrade proposes the choice of the previous install. Smart Setup does not build them (Devart libraries are not available there). See [Installation](/guide/installation).

## The common model

### Connection definitions

Each integration reads named connection definitions from the parameters of the engine (the `.ini` file), in its own section: `FireDAC.<name>.*`, `UniDAC.<name>.*`, `MyDAC.<name>.*`, `IBDAC.<name>.*`, `SDAC.<name>.*`. The ignition loads them once and releases them at shutdown:

```pascal
FAvailableConnectionDefs := TMARSMyDAC.LoadConnectionDefs(FEngine.Parameters, 'MyDAC');
// ...
TMARSMyDAC.CloseConnectionDefs(FAvailableConnectionDefs);
```

FireDAC turns each definition into a FireDAC connection definition (`FDManager`); the Devart integrations turn it into a connect string, built from the items of the definition or taken as a whole from `<name>.ConnectString`.

### Injection

Mark a field, a property or a method parameter of a resource with `[Context]` to receive:

- a connection (`TFDConnection`, `TUniConnection`, `TMyConnection`, `TIBCConnection`, `TMSConnection`);
- or the helper of the library (`TMARSFireDAC`, `TMARSUniDAC`, `TMARSMyDAC`, `TMARSIBDAC`, `TMARSSDAC`), the recommended choice.

Both are created for the request and freed after it, with the queries and commands the helper created. The definition used is, in order of precedence:

1. the one named by a `[Connection('NAME')]` attribute on the field, property or parameter;
2. on the method;
3. on the resource class;
4. the `<Library>.ConnectionDefName` parameter of the application (i.e. `DefaultApp.MyDAC.ConnectionDefName`), `MAIN_DB` by default.

```pascal
[Path('customers'), Connection('MAIN_DB')]
TCustomersResource = class
protected
  [Context] MyDAC: TMARSMyDAC;                              // MAIN_DB (resource attribute)
  [Context, Connection('REPORTS')] Reports: TMyConnection;  // another definition
end;
```

`[Connection('Token_Claim_tenant', True)]` (second argument `ExpandMacros`) takes the name of the definition from the request, i.e. one database per tenant: the name is resolved as a [context value](#parameters-and-macros-from-the-request).

`[Connection]` is one attribute for all the integrations (`ConnectionAttribute` of `MARS.Data.Access`, which each integration unit also declares as an alias): a unit that uses two of them, i.e. FireDAC and MyDAC, can use it for both. The older names of the Devart units are the same attribute: `[UniDACConnection('NAME')]`, `[MyDACConnection('NAME')]`, `[IBDACConnection('NAME')]`.

### The helper

The helpers have the same members (with the types of their library):

| Member | Purpose |
| --- | --- |
| `Query(sql)` and overloads | Opens a query. With `AContextOwned = True` (the default) the query belongs to the request and MARS frees it after writing the response, so it can be the result of the method. Overloads take a transaction, a callback before `Open` and one when the dataset is ready (then the query is freed at once). |
| `CreateQuery`, `CreateCommand`, `CreateTransaction` | Create the objects, bound to the connection, with parameters and macros already filled. |
| `ExecuteSQL(sql, transaction, before, after)` | Executes a statement that returns no rows, returns the number of affected rows. `before` sets parameters, `after` reads output parameters. |
| `OpenStoredProc(name, transaction, before)`, `ExecStoredProc(name, transaction, before, after)`, `CreateStoredProc(name)` | Stored procedures, as `Query`, `ExecuteSQL` and `CreateQuery`: prepared (the parameters come from the database), the input parameters named after the request filled, the output ones left alone. `OpenStoredProc` returns the rows (Firebird/InterBase: a selectable procedure), `ExecStoredProc` the affected rows. See [FireDAC ▸ Stored procedures](/features/firedac#stored-procedures). |
| `InTransaction(proc)` | Runs `proc` in a new transaction: commit when it ends, rollback if it raises an exception. |
| `SetName<T>(component, name)` | Names a dataset (the name of its member in a multi-dataset response). |
| `Connection` | The connection, created on first use. |
| `AfterCreateConnection` (class property) | Called for every new connection: options that are not part of the definition. |
| `AddContextValueProvider` (class method) | Adds your own [context values](#parameters-and-macros-from-the-request), for all the integrations. |

### Parameters and macros from the request

The helper fills the parameters and the macros of every query and command it creates whose name is a *context value* — a name made of a prefix and a value, separated by `_`:

| Name | Value |
| --- | --- |
| `PathParam_id` | the `{id}` parameter of the path |
| `QueryParam_city` | the `city` query parameter |
| `FormParam_name` | the `name` form parameter |
| `Token_UserName` | a property of the token (`UserName`, `Roles`, `IsVerified`, …) |
| `Token_Claim_tenant` | a claim of the token |
| `Token_HasRole_admin` | `True` if the token has the role |
| `Request_<property>`, `URL_<property>`, `URLPrototype_<property>` | a property of the request, of the URL, of the URL prototype |

```pascal
// GET customers/{id}
Result := MyDAC.Query('select * from customers where id = :PathParam_id');
```

Parameters with other names are left alone (set them in the `before` callback), and a parameter is filled only when it is still null. `AddContextValueProvider` adds names of your own, for all the integrations (`TMARSFireDAC.AddContextValueProvider` and `TMARSMyDAC.AddContextValueProvider` add to the same list):

```pascal
TMARSMyDAC.AddContextValueProvider(
  procedure (const AActivation: IMARSActivation; const AName: string;
    const ADesiredType: TFieldType; out AValue: TValue)
  begin
    if SameText(AName, 'Now') then
      AValue := Now;
  end
);
```

Macros use the syntax of the library (`!name` or `&name` with FireDAC, `&name` with the Devart libraries): a macro holding a part of the SQL (i.e. an `order by` from the query string) is SQL injection waiting to happen, validate its value.

### Writing datasets

A method that returns a dataset or an array of datasets needs nothing else: MARS writes it according to the `Accept` header of the request and the `[Produces]` of the method:

| Media type | Writer | Format |
| --- | --- | --- |
| `application/json` | `MARS.Data.MessageBodyWriters` (any `TDataSet`) | an array of records, `[{"id": 1, "name": "Ada Lovelace", …}]`; with an array of datasets, an object with one array per dataset |
| `application/xml` | `MARS.Data.MessageBodyWriters` (any `TDataSet`) | `<dataset><row><id>1</id>…</row></dataset>` |
| `application/json-firedac` | FireDAC | an object with one member per dataset: the FireDAC binary format, zipped, Base64 |
| `application/xml-firedac` | FireDAC | the FireDAC XML format |
| `application/json-unidac`, `application/json-mydac`, `application/json-ibdac`, `application/json-sdac` | Devart | an object with one member per dataset: the XML of `TMemDataSet.SaveToXML`, zipped, Base64 |

The JSON of records is for any client (a browser, another language); the native formats keep types and metadata and are what the Delphi client components use. In the JSON of records a null field is `null`, dates are ISO 8601 strings (following the [serialization options](/features/serialization#serialization-options)), a date with a time zone offset (`ftTimeStampOffset`: SQL Server `datetimeoffset`...) keeps its own offset (`"2026-07-15T09:30:15.123+03:00"`, `Z` for zero), and a field named with dots is a nested object: `address.city` and `address.zip` give `{"address": {"city": …, "zip": …}}` (`DataSetToJSONArray` and `RecordToJSONObject` in `MARS.Data.Utils`; [`JSONArrayToDataSet`](#plain-json-into-a-dataset) reads them back). The field names are the ones of the database: Firebird and InterBase write them in upper case (`"ID"`, `"NAME"`) unless the table uses quoted lower case identifiers.

### Reading datasets

A method parameter of type `TArray<TFDMemTable>` (FireDAC) or `TArray<TMemDataSet>` (Devart, the datasets are `TVirtualTable`s) with `[BodyParam]` receives the datasets of the body in the native JSON format. The reader is chosen by the `[Consumes]` of the method: declare it, i.e. `Consumes(APPLICATION_JSON_MyDAC)`, so the integrations can coexist. MARS frees the datasets after the method. A body that is missing, is not a JSON object or does not hold datasets in that format is a `400`, with the reason in the message.

### Plain JSON into a dataset {#plain-json-into-a-dataset}

What a browser or another API sends is a plain JSON array of objects, without field definitions. A `[BodyParam]` of a dataset type reads it from `application/json` (`MARS.Data.MessageBodyWriters`, in the uses of the templates): MARS creates a dataset of the type of the parameter, fills it, and frees it after the method:

```pascal
[POST, Consumes(TMediaType.APPLICATION_JSON)]
function Import([BodyParam] const AItems: TFDMemTable): Integer;   // [{"id": 1, ...}, ...]

[POST, Path('many'), Consumes(TMediaType.APPLICATION_JSON)]
function ImportMany([BodyParam] const AData: TArray<TFDMemTable>): Integer;
// {"customers": [...], "orders": [...]}: one dataset per member, named after it
```

The type must be a concrete dataset class (`TFDMemTable`, `TClientDataSet`, `TVirtualTable`...): `TDataSet` itself holds no data. A body that is not an array of objects (or, for an array of datasets, an object of arrays) is a `400`. The native formats keep their readers: declare their media type in `[Consumes]` to receive them.

::: warning Declare `[Consumes]` for arrays of datasets
MARS picks the reader by the `[Consumes]` of the method, not by the `Content-Type` of the request. A `TArray<TFDMemTable>` (or `TArray<TMemDataSet>`) parameter of a method without `[Consumes]`, in a server with an integration in its uses (`MARS.Data.FireDAC.ReadersAndWriters`, `MARS.Data.MyDAC.ReadersAndWriters`...), is read by the native reader: a plain JSON body fails. Declare `[Consumes(TMediaType.APPLICATION_JSON)]` for plain JSON, the native media type for the Delphi clients, or both on two methods. A single dataset parameter has no native reader: plain JSON reaches it anyway.
:::

Underneath, `JSONArrayToDataSet` (`MARS.Data.Utils`) loads a JSON array into any `TDataSet`, also in your own code:

```pascal
var LTable := TFDMemTable.Create(nil);
try
  JSONArrayToDataSet(AItems, LTable); // no fields: created from the data
  // ... LTable as any dataset
finally
  LTable.Free;
end;
```

- **Fields.** Keys go to the fields of the same name, ignoring case. A nested object is flattened, `{"address": {"city": "Rome"}}` into a field named `address.city`; a field named `address` gets its JSON text. An inactive dataset without fields gets them from the data (`JSONArrayToFieldDefs`, which you can also call to adjust the definitions first): `ftInteger` or `ftLargeint`, `ftFloat` (integers and decimals), `ftBoolean`, `ftDate` and `ftDateTime` (ISO 8601 strings), `ftWideString` with the longest value (`ftWideMemo` beyond 4000 characters). Then it is created: `CreateDataSet` when the class has one (FireDAC, `TClientDataSet`), else `Open` (`TVirtualTable`). Datasets with fields, or with `FieldDefs` prepared by you, keep them.
- **Values.** Numbers, booleans and strings for fields of any type (`"12.34"` into a currency field), ISO 8601 dates and times (as written by `DataSetToJSONArray`), `null` as a null field. A value that does not fit its field raises `EJSONToDataSet`, naming the key, and that record is not posted.
- **Options** (`TJSONToDataSetOptions`): `ReplaceContent` (empty the dataset first; by default the records are appended), `CaseSensitiveNames`, `UnknownKeysRaise` (by default keys without a field are ignored), `NestedArraysAsJSON` (by default nested arrays are skipped; with it they go into their field as JSON text, `ftWideMemo` when the fields are created).

### Changes from the client

- **FireDAC** has the *delta*: the client sends only the changes of its `TFDMemTable`s, the server applies them with `ApplyUpdates` (`TMARSFDDatasetResource` does it for you) and returns the result for each dataset. See [FireDAC](/features/firedac#editing-data-from-the-client-delta).
- **The Devart libraries** have no delta format: the client sends the whole dataset (`SendData`) and a method of yours inserts or updates its records (an *upsert*). The demos show it for MySQL/MariaDB and Firebird.

### Client components

| Library | Components | Local datasets |
| --- | --- | --- |
| FireDAC | `TMARSFDResource`, `TMARSFDDataSetResource` | `TFDMemTable` |
| UniDAC, MyDAC, IBDAC, SDAC | `TMARSUniDACResource`, `TMARSMyDACResource`, `TMARSIBDACResource`, `TMARSSDACResource` and the `…DataSetResource` ones | `TVirtualTable` |

See [FireDAC Client](/client/firedac) and [Devart Client](/client/devart).

### Using two integrations in one server

FireDAC and one Devart library, or MyDAC, IBDAC and SDAC, work in the same server: the media types and the readers are distinct, and `[Connection]` is the same attribute for all of them. UniDAC together with MyDAC, IBDAC or SDAC makes little sense (UniDAC already covers those databases) and their writers are registered for the same `TMemDataSet` type: enable only one of them.

## The demos

The five demos ([FireDACDemo](/demos/#firedacdemo), [UniDACDemo](/demos/#unidacdemo), [MyDACDemo](/demos/#mydacdemo), [IBDACDemo](/demos/#ibdacdemo), [SDACDemo](/demos/#sdacdemo)) are the same application written with each library: a `customers` resource (list, filter, CRUD, two datasets in one response, a transaction), the creation of the database at startup, a client that edits the customers and a test project. Comparing them shows what changes from one library to another — very little.
