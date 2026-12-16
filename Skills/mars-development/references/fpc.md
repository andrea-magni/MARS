# Free Pascal (experimental)

MARS is a Delphi library that also builds with Free Pascal, **next to** Delphi: the same sources, x86_64 Windows and Linux (Linux ARM64 too). Experimental, tracked in https://github.com/andrea-magni/MARS/issues/379. The full guide (setup, build, tests, the FPC bugs worked around, what is left) is `Utils/FPC/README.md`: read it before building or when something below is not enough.

## What works

- resources (`[Path]`, `[GET]`...), routes (`MARS.Core.Routes`), OpenAPI, Swagger UI, the docs page (`TOpenAPIElementsResource`);
- the host `MARS.http.Server.Indy.Native` (Indy `TIdHTTPServer` without WebBroker: SSL, SSE, multipart, keep-alive, thread pool);
- the client components on Indy or on fphttpclient (`TMARSFPHttpClient`, unit `MARS.Client.Client.FPHttp`), `TMARSClientResourceSSE` (`MARS.Client.HttpSse.FPHttp`);
- MCP (`TMCPDispatcher`, `TMCPResource`, OAuth, MCP Apps, stdio, `MARS.MCP.Data`);
- JWT through mORMot 2 only (`MARS.mORMotJWT.Token`; no JOSE);
- data access with SQLdb (`MARS.Data.SQLdb`, below), datasets as plain JSON (any `TDataSet`).

Not under FPC: FireDAC, Devart, WebBroker hosts, DCS, YAML, JOSE, the Net/Http clients of `System.Net`.

## What you need

FPC trunk (3.3.1) with the **namespaced Unicode RTL** (`string = UnicodeString`, `System.SysUtils`, `System.Rtti`, `System.JSON`): no released FPC has it, build it from the sources and apply `Utils/FPC/fpc-unicodertl.patch`. Indy 10 and mORMot 2 sources (the commits named in the README), Python 3. Then:

```
cd Utils\FPC
python prepare.py --fpc-src C:\src\fpc --mormot C:\src\mORMot2 --indy C:\src\Indy\Lib
python build.py --fpc C:\FPC\trunk RoutesHello.dpr
```

On Linux the quickest way is Docker: `docker build -f Utils/FPC/Dockerfile -t mars-fpc-hello .` from the repository root (target `tests` for the test suite). Samples that build with both compilers: `Utils/FPC/RoutesHello.dpr`, `Utils/FPC/Server.Resources.pas`.

## Writing code that builds with both

- RTL unit names in full in the uses clauses (`System.Rtti`, not `Rtti`; on Linux with the case of the FPC files: `Data.Db`). A short name loads a second copy of the unit whose types do not match.
- `{$I MARS.FPC.RTTI.inc}` after the uses clause of a unit whose fields are injected (`[Context]`) or whose methods are found through RTTI (resources, test fixtures). `MARS.FPC.Compat` sets `GlobalUsePublishedOnly := False` for you.
- On Linux the program's uses clause starts with `UnixApi.CThreads, UnixApi.CWString`; FPC defines `UNIX`, not `POSIX`.
- No inline variables or constants, no multiline strings (`'''`), no generic methods holding anonymous methods, no `record` constraint on generics.
- Types named by string in metadata attributes need `RegisterMetaType` (`MARS.Metadata.Attributes`): FPC has no `TRttiContext.FindType`.
- `TValue` is stricter: `TValue.Empty.AsString` raises, `IsType<TBase>` is False for descendants (`AsObject is TBase`), `Boolean` is `tkBool` and `UInt64` is `tkQWord`.
- `TJSONNumber` descends from `TJSONString`; call `ParseJSONValue` through `MARS.Core.JSON` (the FPC one returns garbage on invalid JSON).
- Use `{$IFDEF FPC}` for the rest; the README's "Writing code that builds with both" lists every difference found so far.

## Data access with SQLdb

`MARS.Data.SQLdb` is the FPC counterpart of `MARS.Data.FireDAC` (see `firedac.md` for the shared ideas):

```pascal
uses MARS.Data.SQLdb, Data.SqlDb.Sqlite3;   // the unit of the driver: Sqlite3, Pq, Ib, Mysql80...

[Path('items'), Connection('MAIN_DB')]
TItemsResource = class
protected
  [Context] FD: TMARSSQLdb;
public
  [GET, Path('{id}'), Produces(TMediaType.APPLICATION_JSON)]
  function Item: TDataSet;
end;

function TItemsResource.Item: TDataSet;
begin
  Result := FD.Query('select * from ITEMS where ID = :PathParam_id');
end;
```

- `FD.Query(...)`, `FD.ExecuteSQL(...)`, `FD.InTransaction(...)`; parameters filled from the request by name (`:PathParam_x`, `:QueryParam_x`, `:FormParam_x`, `:Token_UserName`...).
- Connection definitions from the parameters: `TMARSSQLdb.LoadConnectionDefs(Parameters, 'SQLdb')`, with `SQLdb.MAIN_DB.ConnectorType=SQLite3`, `DatabaseName`, `HostName`, `UserName`, `Password`, `CharSet`, `Role` (other names go to `Params`).
- Pooling, opt-in per definition as FireDAC: `SQLdb.MAIN_DB.Pooled=True`, `POOL_MaximumItems` (default 50). Only for `TMARSSQLdb`; what a request leaves open is rolled back before the connection goes back to the pool.
- SQLite with concurrent requests: set a busy timeout in `TMARSSQLdb.AfterCreateConnection` (`AConnection.Connected := True; sqlite3_busy_timeout(AConnection.Handle, 5000);`, unit `Api.Sqlite3dyn`), or requests fail with "database is locked".
- A statement without its own transaction is committed when executed. No macros, no stored procedure component.
- `MARS.Data.SQLdb.ReadersAndWriters` writes a `TCustomBufDataset` as `application/json-sqldb`, `application/octet-stream`, `application/xml`, and reads `TArray<TBufDataset>`.
- Client: `MARS.Client.SQLdb` has `TMARSSQLdbResource` (items `DataSetName` + `DataSet: TBufDataset`, `SendData` for POST) and `TMARSSQLdbDataSetResource` (one dataset), as the FireDAC/Devart client components; POST sends whole datasets (no delta).
- MCP: a `TMCPDataResource` with `[Context] FD: TMARSSQLdb` returns queries from tools and resources; set tool arguments in the `AOnBeforeOpen` of `Query`.
