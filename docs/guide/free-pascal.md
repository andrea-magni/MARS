---
description: "MARS-Curiosity built with Free Pascal (experimental): what works, trying it on Linux with Docker, building it on Windows, the differences from Delphi and how to write code that builds with both compilers."
---

# Free Pascal (experimental)

MARS is a Delphi library. It also builds with Free Pascal, **next to** Delphi and not instead of it: the same sources, the same tests. This is experimental and not part of a release yet; the work is tracked in [#379](https://github.com/andrea-magni/MARS/issues/379), and [`Utils/FPC/README.md`](https://github.com/andrea-magni/MARS/blob/develop/Utils/FPC/README.md) has every detail.

It needs FPC trunk with its Unicode RTL (`string = UnicodeString`, `System.SysUtils`, `System.Rtti`, `System.JSON`, as in Delphi): no released FPC has it yet.

## What works

On x86_64, Windows and Linux, on Linux ARM64 (aarch64) and on macOS ARM64 (Apple Silicon):

- [resources](/server/resources) and [routes](/server/routes), JSON through the usual message body readers and writers, [parameters and injection](/server/injection);
- the [OpenAPI document](/features/openapi), Swagger UI and the documentation page of Stoplight Elements;
- the HTTP server `TMARShttpServerIndyNative` (`MARS.http.Server.Indy.Native`): Indy without WebBroker, with SSL (OpenSSL 3 through [TaurusTLS](https://github.com/TaurusTLS-Developers/TaurusTLS) and `SSLIOHandlerFactory`), [server-sent events](/features/sse), multipart/form-data, `MaxRequestSize` and the thread pool;
- the client components on Indy or on fphttpclient (`TMARSFPHttpClient`), and the SSE client;
- [MCP servers](/features/mcp): tools, resources, prompts, OAuth, MCP Apps, HTTP and stdio;
- [JWT](/features/authentication) through mORMot 2 (`MARS.mORMotJWT.Token`);
- data access with SQLdb (`MARS.Data.SQLdb`, with an opt-in connection pool: `Pooled=True` in the definition): datasets as plain JSON, in a native format, and as MCP tool results; the client components `TMARSSQLdbResource` and `TMARSSQLdbDataSetResource` (`MARS.Client.SQLdb`) read and send them;
- server-side HTML with Mustache templates: `MARS.dmustache`, on mORMot 2, the same source with both compilers;
- the Linux daemon `TMARSDaemon` (`MARS.Linux.Daemon`): detached (fork) or in the foreground for Docker and systemd, stopped by SIGTERM or SIGINT;
- the in-memory request log `MARS.Utils.ReqRespLogger.Memory` (a `TBufDataset` instead of a `TFDMemTable`).

The test suite of MARS runs with both compilers: more than 600 tests pass under FPC, on Windows, on Linux (x86_64 and ARM64) and on macOS ARM64 (what needs FireDAC, YAML, JOSE or WebBroker is Delphi only).

## Differences from Delphi

![MARS with Delphi and with Free Pascal: the shared core and what each compiler adds](/mars-architecture.svg)

| | Delphi | Free Pascal |
| --- | --- | --- |
| HTTP server | `TMARShttpServerIndy` (WebBroker), `TMARShttpServerIndyNative`, DCS | `TMARShttpServerIndyNative` |
| ISAPI, Apache, FastCGI | yes (WebBroker) | no |
| Data access | [FireDAC](/features/firedac), [UniDAC](/features/unidac), [MyDAC](/features/mydac), [IBDAC](/features/ibdac), [SDAC](/features/sdac) | SQLdb |
| JWT | mORMot 2 or JOSE | mORMot 2 |
| HTTP client | Indy, `System.Net` (Net, Http) | Indy, fphttpclient |
| Linux daemon | `TMARSDaemon` on `TMARShttpServerIndy` | `TMARSDaemon` on `TMARShttpServerIndyNative` |
| HTML templates | [WebStencils](/features/templates#webstencils), [dmustache](/features/templates#mustache-dmustache) | [dmustache](/features/templates#mustache-dmustache) |
| YAML | `MARS_YAML` | no (Delphi only, on purpose) |

Both Indy servers derive from `TMARSCustomHttpServerIndy` (`MARS.http.Server.Indy.Base`) and have the same properties: a Delphi server can move to `TMARShttpServerIndyNative` today.

## Try it on Linux with Docker

`Utils/FPC/Dockerfile` builds everything from the sources (FPC trunk included, so the first build takes a while) and runs a sample with routes, resources, the OpenAPI document, Swagger UI and the documentation page. From the root of the repository:

```sh
docker build -f Utils/FPC/Dockerfile -t mars-fpc-hello .
docker run --rm -p 127.0.0.1:8080:8080 mars-fpc-hello
```

Then `http://localhost:8080/rest/default/ping`, `/rest/default/helloworld`, `/rest/default/docs` and `/rest/default/www/`.

The same image has a Linux daemon with the same resources (`Utils/FPC/HelloDaemon.dpr`); in the foreground, as Docker wants it (`docker stop` sends the SIGTERM that stops it):

```sh
docker run --rm -p 127.0.0.1:8080:8080 mars-fpc-hello /app/HelloDaemon --foreground
```

The test suite is the target `tests` of the same Dockerfile (the arguments of `docker run` are a filter of the tests):

```sh
docker build -f Utils/FPC/Dockerfile --target tests -t mars-fpc-tests .
docker run --rm mars-fpc-tests
```

`Utils/FPC/docker-check.sh` does all of it from a clean clone of the repository: it builds both images, runs the test suite, calls the sample over HTTP and starts and stops the daemon, in the foreground and detached. The CI of the repository runs it on every change of the code it builds.

Docker builds for the platform it runs on: on an Apple Silicon Mac or an ARM board the images are Linux ARM64, a way to build a MARS server for an ARM NAS or a Raspberry Pi (`docker buildx build --platform linux/arm64` builds them elsewhere, emulated and much slower). On ARM64 mORMot links its precompiled ARMv8 objects (AES, SHA-256, CRC32C in hardware), as on x86_64 its SHA-512 and CRC32C ones: they are in `ThirdParty/mORMot2/static`.

The SQLdb tests also run on MariaDB or MySQL when `MARS_MARIADB_HOST`, `MARS_MARIADB_PORT`, `MARS_MARIADB_DATABASE`, `MARS_MARIADB_USER` and `MARS_MARIADB_PASSWORD` are set (`docker-check.sh` passes them on; `MARS_TESTS_NETWORK` names the Docker network of a database in a container). They drop and create the table `items` of that database.

## Build it on Windows

You need FPC trunk with the Unicode RTL built from the sources, the sources of Indy and of mORMot 2, and Python 3: the [README](https://github.com/andrea-magni/MARS/blob/develop/Utils/FPC/README.md#what-you-need) lists the commits and the steps. Then:

```bat
cd Utils\FPC
python prepare.py --fpc-src C:\src\fpc --mormot C:\src\mORMot2 --indy C:\src\Indy\Lib
python build.py --fpc C:\FPC\trunk RoutesHello.dpr
out\RoutesHello.exe 8080
```

`prepare.py` copies Indy and mORMot next to the scripts and adapts the copies (full RTL unit names in the uses clauses, a few small patches); `build.py` builds a program, `MARSTests.dpr` for the test suite.

FPC trunk needs eight small fixes for MARS (host names on Windows, JSON paths, the SQLite connector, the local time without time zone data, waiting for threads on Unix, record arguments and record results of `TRttiMethod.Invoke` on ARM64, character arguments of `TRttiMethod.Invoke` on Win64): `Utils/FPC/fpc-unicodertl.patch` has them, and the Dockerfile applies it.

## Build it on macOS

On an Apple Silicon Mac a script does everything natively: it builds FPC trunk and its Unicode RTL once (in `~/mars-fpc`), then builds the clone it is in, runs the test suite and checks the sample server.

```sh
xcode-select --install
brew install fpc openssl@3
bash Utils/FPC/macos-check.sh
```

Homebrew's FPC is only needed to build FPC trunk. OpenSSL 3 is there for TaurusTLS, which links it statically under FPC on macOS. The Linux daemon is Linux only, as with Delphi.

## Code that builds with both compilers

The [README](https://github.com/andrea-magni/MARS/blob/develop/Utils/FPC/README.md#writing-code-that-builds-with-both) has the full list. The rules you meet first:

- write the RTL unit names in full in the uses clauses (`System.Rtti`, not `Rtti`); on Linux with the case of the FPC unit files (`Data.Db`);
- include `{$I MARS.FPC.RTTI.inc}` after the uses clause of a unit whose resources or fields MARS reads through RTTI;
- no inline variables or constants;
- on Linux, a program starts its uses clause with `UnixApi.CThreads, UnixApi.CWString`;
- `TValue` is stricter: `TValue.Empty.AsString` raises (give `ByName` a default), and `IsType<TBaseClass>` is False for a descendant class.

### The same data access code

`TMARSFireDAC` (Delphi) and `TMARSSQLdb` (FPC) have the same methods for the common work, so one resource can use either: name them with type aliases, the only lines that depend on the compiler.

```pascal
uses
{$IFDEF FPC}
  Data.Sqldb, MARS.Data.SQLdb, MARS.Data.SQLdb.InjectionService;
{$ELSE}
  FireDAC.Comp.Client, MARS.Data.FireDAC, MARS.Data.FireDAC.InjectionService;
{$ENDIF}

type
{$IFDEF FPC}
  TDB = TMARSSQLdb; TDBQuery = TSQLQuery; TDBTransaction = TSQLTransaction; TDBCommand = TSQLQuery;
{$ELSE}
  TDB = TMARSFireDAC; TDBQuery = TFDQuery; TDBTransaction = TFDTransaction; TDBCommand = TFDCommand;
{$ENDIF}

  [Path('items'), Connection('MAIN_DB')]
  TItemsResource = class
  protected
    [Context] DB: TDB;
  public
    [GET, Path('{id}')]
    function Item: TDataSet; // :PathParam_id, as on Delphi

    [POST]
    function Add: string;
  end;

function TItemsResource.Item: TDataSet;
begin
  Result := DB.Query('select id, name from items where id = :PathParam_id');
end;

function TItemsResource.Add: string;
begin
  DB.InTransaction(
    procedure (ATransaction: TDBTransaction)
    begin
      DB.ExecuteSQL('insert into items (name) values (:FormParam_name)', ATransaction);
    end);
  Result := 'added';
end;
```

What is the same on both: `Query` (all its overloads, with `TProc<TDBQuery>` callbacks), `CreateQuery`, `CreateTransaction`, `ExecuteSQL` (its callbacks get a `TDBCommand`: `Params` and `RowsAffected` are on both), `InTransaction`, the values of the request in the parameters (`:PathParam_id`, `:FormParam_name`...), `LoadConnectionDefs` and `CloseConnectionDefs`. Return the results as `TDataSet`. The connection definitions are configuration and differ: `FireDAC.MAIN_DB.DriverID=...` on Delphi, `SQLdb.MAIN_DB.ConnectorType=...` on FPC.

What stays Delphi only, because SQLdb has nothing like it: stored procedures (`CreateStoredProc`, `OpenStoredProc`, `ExecStoredProc`), macros, `CreateCommand` and `ApplyUpdates`. The test unit `tests/Tests.PortableData.pas` is one such resource, run by both test suites.
