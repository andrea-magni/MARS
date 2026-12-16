# MARS with Free Pascal (experimental)

MARS is a Delphi library. This folder builds it with Free Pascal **next to** Delphi, not instead of it
(tracked in [#379](https://github.com/andrea-magni/MARS/issues/379)).

What works today (x86_64, Windows and Linux):

- the routes mode (`MARS.Core.Routes`), with JSON through the usual message body readers and writers;
- resources (`[Path]`, `[GET]`... on classes), the OpenAPI document, Swagger UI (`TFileSystemResource`) and the
  documentation page of Stoplight Elements (`TOpenAPIElementsResource`);
- the HTTP host `MARS.http.Server.Indy.Native`: Indy `TIdHTTPServer`, without WebBroker (SSL, SSE, multipart);
- the client components, on Indy or on fphttpclient (`TMARSFPHttpClient`, HTTPS through the OpenSSL 1.1 or 3 of the
  system), and `TMARSClientResourceSSE` (server-sent events: `MARS.Client.HttpSse.FPHttp`);
- MCP: `TMCPDispatcher`, `TMCPResource` (HTTP, both protocol eras), OAuth (`MARS.MCP.OAuth`), MCP Apps and the
  stdio transport and `MARS.MCP.Data` (datasets as tool results and resources, i.e. the queries of SQLdb);
- JWT through mORMot 2 (`MARS.mORMotJWT.Token`);
- data access with SQLdb (`MARS.Data.SQLdb`, FPC only: see "Data access with SQLdb"), datasets as plain JSON
  (any `TDataSet`) and in the native format `application/json-sqldb`.

Delphi only, on purpose: YAML (`MARS.YAML.ReadersAndWriters`, `application/yaml`, on Neslib.Yaml and its libyaml).
Should it ever be needed under FPC, there are two candidates, neither tried: `mormot.core.fmt` of mORMot 2, already
a dependency (`YamlToJson` and `JsonToYaml`, YAML 1.2 core schema, both compilers), and `fcl-yaml` of FPC trunk
(a parser and `YamlToJSON` on fcl-json; no writer).

`RoutesHello.dpr` (routes) and `Server.Resources.pas` (resources, OpenAPI, Swagger UI, docs) are the sample: the same
source builds with Delphi and with FPC. `HelloDaemon.dpr` serves the same resources as a Linux daemon
(`MARS.Linux.Daemon`, the engine in `Server.Ignition.pas`).

**The quickest way to see it on Linux** is Docker: `Dockerfile` builds everything from the sources (FPC trunk
included, so the first build takes a while) and runs the sample. From the root of the repository:

```
docker build -f Utils/FPC/Dockerfile -t mars-fpc-hello .
docker run --rm -p 127.0.0.1:8080:8080 mars-fpc-hello
```

The daemon is in the same image; in the foreground, as Docker wants it (`docker stop` sends the SIGTERM that stops it):

```
docker run --rm -p 127.0.0.1:8080:8080 mars-fpc-hello /app/HelloDaemon --foreground
```

The test suite on Linux is the target `tests` of the same Dockerfile (SQLite of Ubuntu included; arguments of
`docker run` are a filter):

```
docker build -f Utils/FPC/Dockerfile --target tests -t mars-fpc-tests .
docker run --rm mars-fpc-tests
```

`docker-check.sh` does both from a clean clone (a branch and a repository as arguments, `develop` of GitHub by
default): it builds the two images, runs the test suite, calls the sample over HTTP and starts and stops the daemon,
in the foreground (`docker stop`) and detached (`kill` of the forked process); exit code 0 when all passed.

## What you need

- **FPC trunk (3.3.1) with the namespaced Unicode RTL**: `string = UnicodeString`, `System.SysUtils`,
  `System.Rtti`, `System.JSON`, as in Delphi. No released FPC has it, so build it from the sources (below).
  Tested with trunk commit aab69ba3.
- **Indy 10 sources**, from https://github.com/IndySockets/Indy (tested with commit dc93ccd6). The copy shipped
  with Delphi (`source\Indy10`, the default of `prepare.py`) works on Windows, but has no `IdStackUnix` for Linux.
- **mORMot 2 sources, complete**: `ThirdParty\mORMot2` holds only the files Delphi needs. Take the upstream
  commit vendored there, 856cfa42:

  ```
  git clone --filter=blob:none --no-checkout https://github.com/synopse/mORMot2.git C:\src\mORMot2
  cd C:\src\mORMot2
  git sparse-checkout set src
  git checkout 856cfa42
  ```
- **Python 3**, for the two scripts.

The commits above are the ones `Dockerfile` downloads.

## Building FPC trunk and the Unicode RTL

On Linux, `Dockerfile` shows the steps (bootstrap: the FPC 3.2.2 of the distribution). On Windows:

With FPC 3.2.2 installed (for example in `C:\FPC\3.2.2`) as the bootstrap compiler, and the trunk sources in
`C:\src\fpc` (`git clone https://gitlab.com/freepascal.org/fpc/source.git`):

```
set PATH=C:\FPC\3.2.2\bin\i386-win32;%SystemRoot%\system32;%SystemRoot%
cd /d C:\src\fpc
make clean all OS_TARGET=win64 CPU_TARGET=x86_64 PP=C:\FPC\3.2.2\bin\i386-win32\ppc386.exe
make install OS_TARGET=win64 CPU_TARGET=x86_64 PP=C:\FPC\3.2.2\bin\i386-win32\ppc386.exe INSTALL_PREFIX=C:\FPC\trunk
```

Then the Unicode RTL and packages, into `C:\FPC\trunk\units\x86_64-win64-unicodertl`. The `gdbint` package does
not build there: remove `win32,win64` from `P.OSes` in `packages\gdbint\fpmake.pp` first.

```
set PATH=C:\FPC\trunk\bin\x86_64-win64;C:\FPC\3.2.2\bin\i386-win32;%SystemRoot%\system32;%SystemRoot%
set ARGS=SUB_TARGET=unicodertl FPC_DOTTEDUNITS=1 PP=C:\FPC\trunk\bin\x86_64-win64\ppcx64.exe INSTALL_PREFIX=C:\FPC\trunk
make -C rtl clean all %ARGS%
make -C rtl install %ARGS%
make -C packages all %ARGS% OPT=-dUSEWIDESTRING
make -C packages install %ARGS%
```

On Windows, `fcl-net` needs a fix before the packages are built: `THostResolver.NameLookup` (`resolve.pp`) passes
`PAnsiChar(FName)` of a UTF-16 string to `gethostbyname`, which then reads `"l"` for `"localhost"`: every host
name fails to resolve with fphttpclient ("Host name resolution for ... failed"). Cast through `AnsiString`
(`PAnsiChar(AnsiString(FName))`, the same in the `GetNetByName`, `GetServByName` and `GetServByPort` calls).
Linux resolves names with `netdb`, not affected. A bug of FPC to report.

In `vcl-compat`, the JSON paths of `System.JSON` (`TJSONPathParser.NextToken`) end a name only at `.`, so
`FindValue('result.content[0].text')` finds nothing (Delphi ends it at `[` too): add `'['` to the two
`ParseName([#0,'.'] ...)` calls. MARS itself does not use such paths; `Tests.MCP` does. A bug of FPC to report.
In `fcl-db`, the SQLite connector (`sqlite3conn.pp`) passes `PAnsiChar` of UTF-16 strings to SQLite too: every
statement fails with `near "B": syntax error` (the `BEGIN` of the transaction, read as `"B"`). Convert to `UTF8String`
first: the SQL in `TSQLite3Cursor.Prepare`, `execsql` and `stringsquery`, the VFS and the password in
`DoInternalConnect`, the names of `CreateCollation`, `CreateFunction` and `LoadExtension` (values and fields already
travel as UTF-8). It affects every platform: rebuild `Data.SqlDb.Sqlite3` for Linux too. A bug of FPC to report.
On Unix, `GetLocalTimeOffset` (`rtl/unix/sysutils.pp`) leaves its `Offset` and `IsDST` undefined when there are no
time zone data (no `/etc/localtime`, as in the `ubuntu` image without `tzdata`): `TTimeZone.Local` then converts by
a random offset (10:00 UTC became 15:00), while `Now` is UTC. Set them to UTC (0, False) when the call fails. A bug
of FPC to report.
On Unix, `TThread.WaitFor` called from the main thread polls `CheckSynchronize(100)` and nothing wakes it when the
thread ends (`rtl/unix/tthread.inc`): each wait costs up to 100 ms. Stopping an Indy server waits for every thread of
its pool, one by one: 75 threads (the default `ThreadPoolSize`) took 7.5 s at every stop on Linux. `ThreadFunc` now
sets `SynchronizeTimeoutEvent` once the thread is finished. Windows waits on the thread handle, not affected. To
report to FPC.
On aarch64, `ffi.manager` (`packages/libffi`, the `TRttiMethod.Invoke` of Linux) passes a `const` record by
reference when it is managed and larger than 8 bytes, while the compiler passes it by reference only above 16 bytes
(not an HFA), managed or not (`push_addr_param` of `aarch64/cpupara.pas`): a record of an `Integer` and a `string`
travels as a pointer where the method expects two registers, and every argument after it is shifted (garbage
values, 500 from resources with a record body). `ConstRecordIsIndirect` now follows the compiler on aarch64. x86_64
not affected. To report to FPC.
On aarch64, `ffi.manager` passes the hidden result of a function returning a record (or a static array) with the
parameters, after `Self`, while the compiler passes it in `X8`, the indirect result register of the ABI, when the type
is not managed (`create_paraloc_info_intern` of `aarch64/cpupara.pas`): a record result above 16 bytes (not an HFA)
shifts every argument (`Tests.Rtti`, a method returning a record of three `Int64`). `FFIInvoke` now leaves such a
result to libffi, which returns it in `X8`. The callbacks (`TVirtualInterface`) are left as they are: MARS does not
use them under FPC. x86_64 not affected. To report to FPC.
On Win64, the native `TRttiMethod.Invoke` (`packages/rtl-objpas/src/x86_64/invoke.inc`) has no case for `tkChar`,
`tkWChar` and `tkUChar`: a `Char` or `AnsiChar` argument raises "Failed to convert argument ... of type WideChar"
(the callbacks of `TVirtualInterface` and `TMethodImplementation` the same). They now travel as a byte and a word.
Linux and macOS go through `ffi.manager`, not affected (`Tests.Rtti.CharArguments`). To report to FPC.
These units can be rebuilt alone and copied over the installed `.ppu`/`.o` (their interface does not change).
`System.Rtti` keeps its interface checksum only when built as fpmake does, with `-Sc` and from a unit using the
units of `rtl-objpas` in the order of the package (the names of its closures carry the index of the module), or
every unit using it must be rebuilt.
`fpc-unicodertl.patch` has the eight fixes, against the FPC commit of the Dockerfile: `patch -p1 <
fpc-unicodertl.patch` in the FPC sources before building the Unicode RTL packages (the Dockerfile does).

## Building MARS

```
cd Utils\FPC
python prepare.py --fpc-src C:\src\fpc --mormot C:\src\mORMot2 --indy C:\src\Indy\Lib [--taurustls C:\src\TaurusTLS]
python build.py --fpc C:\FPC\trunk RoutesHello.dpr
out\RoutesHello.exe 8080
```

Then try `http://localhost:8080/rest/default/ping`, `http://localhost:8080/rest/default/hello/Ada?tag=x`,
`http://localhost:8080/rest/default/helloworld` and the documentation, `http://localhost:8080/rest/default/docs`.
Swagger UI (`/rest/default/www/`) is served from a `www` folder next to the program: copy
`www\swagger-ui-3.52.5-dist` of MARS there (the Docker image has it).

`prepare.py` copies Indy and mORMot into `lib` and adapts the copies; the originals are not touched. With `--taurustls`
it does the same with [TaurusTLS](https://github.com/TaurusTLS-Developers/TaurusTLS) (the Docker build uses the
release 1.1.0.61), Indy's IOHandler for OpenSSL 3: `build.py` then adds it and defines `MARS_TAURUSTLS`, which builds
`Tests.TaurusTLS`. It does two things:

- **Full RTL unit names in the uses clauses** (`Classes` becomes `System.Classes`, `BaseUnix` becomes
  `UnixApi.Base`), from the list of the FPC sources (`utils/dotutils/known.txt`). FPC finds a short name
  through the namespace, but loads it as a second unit, whose types do not match the ones MARS uses.
- **A few small patches.** The Windows API of the FPC Unicode RTL is the Ansi one, so the code that expects
  the Delphi Wide API is adjusted; on Linux, the `Linux` unit is `LinuxApi`.

The same copies serve Windows and Linux.

`build.py` always rebuilds into `out` from scratch (FPC trunk may crash recompiling over existing units).
It builds for the host; on Windows, `--target linux` checks that everything compiles for Linux, without
producing a program (no Linux assembler and linker there). That check needs the Unicode RTL cross-built for
Linux, with `-s` and `AS=gecho`, by a compiler built with `OPT=-dFPC_SOFT_FPUX80` and saved as
`bin\x86_64-win64\ppcx64-x80.exe` (Extended is 80-bit on Linux x86_64).
Extra options go to the compiler: `-dDEBUG` puts the exception text in the 500 responses, `-g -gl` adds line
numbers to stack traces.

### macOS

On an Apple Silicon Mac, `macos-check.sh` does it all natively, the same steps as the Dockerfile: it builds FPC trunk
and its Unicode RTL once in `~/mars-fpc` (the Unicode RTL and packages again when `fpc-unicodertl.patch` changes), prepares Indy, mORMot 2 and TaurusTLS, builds this clone, runs the test
suite and checks the sample server. It needs the Xcode command line tools and, from Homebrew, `fpc` (3.2.4 builds
trunk too, with `OVERRIDEVERSIONCHECK=1`) and `openssl@3` (TaurusTLS links OpenSSL statically under FPC on macOS):

```
xcode-select --install
brew install fpc openssl@3
bash Utils/FPC/macos-check.sh
```

`build.py` builds for macOS there (`--target darwin`, the default on a Mac) and links with the SDK of `xcrun`. Two
things of the FPC build itself, both handled: `fpc-unicodertl.patch` gives the GDB line info unit its dotted name in
the macOS makefile of the RTL, and `make install` of the packages stops at `cocoaint` (not needed), so the script
copies the units of the packages itself.

## Tests

DUnitX does not build with FPC: `DUnitX.TestFramework.pas` here is the part of it the MARS test units use
(attributes, `Assert`, `TDUnitX.RegisterTestFixture`), with a console runner. `MARSTests.dpr` runs, with FPC,
the test units of `Tests` listed in its uses clause, the same sources the Delphi suite runs:

```
python build.py --fpc C:\FPC\trunk MARSTests.dpr -g -gl -dDEBUG
out\MARSTests.exe [filter]
```

It writes the tests that fail (with the stack trace of an exception, with line numbers thanks to `-gl`) and a
summary; the exit code is the number of tests not passed. The filter runs only the tests whose
`fixture.method` contains it. With `MARS_TESTS_VERBOSE=1` it also writes a line for each test passed (`PASS`) or
ignored (`IGNOR`), and the name of each test before it runs (`RUN`, flushed: a crash with no exception, like the
abort of macOS, shows where it was), to compare the tests run with those of the Delphi suite (Dec 15 2026: every Delphi test missing under
FPC is about WebBroker, DCS, FireDAC, the Net and Http clients, JOSE, YAML or `TClientDataSet`, and has an FPC
counterpart where MARS has one: the native server, SQLdb, `TMARSFPHttpClient`, mORMot).

Memory leaks: add `-gh` (heaptrc) to the build, `HEAPTRC=log=heap.txt` writes the report to a file (heaptrc lists
the first 1024 blocks). About 1050 blocks stay allocated whatever runs: the attributes the RTTI of FPC creates (once
per declaration, never freed) and a few objects of Indy; more than that is a leak. On Linux:
`docker build -f Utils/FPC/Dockerfile --target tests --build-arg TESTS_OPTS=-gh -t mars-fpc-tests-heap .`.

A test unit joins `MARSTests.dpr` once it builds with FPC, which takes, besides the rules below:
`{$I MARS.FPC.RTTI.inc}` after its interface uses clause (without method RTTI the runner finds no tests), and no
inline variables.

So far: `Tests.MessageBodyReaders`, `Tests.MessageBodyWriters`, `Tests.Routes`, `Tests.DefaultEngine.Definition`,
`Tests.ReqRespLogger.JSON`, `Tests.JSONDateOnly`, `Tests.OpenAPI3`, `Tests.Core`, `Tests.JWT`, `Tests.JSONFloat`,
`Tests.MARSParameters`, `Tests.DefaultEngine`, `Tests.Activation`, and the units that call the shared test server over
TCP (`Tests.RequestTarget`, `Tests.Engine.COM`, `Tests.JSONDateIsUTC`, `Tests.OpenAPIElements`, `Tests.RateLimiter`,
the client components: `Tests.Client`, `Tests.Client.Async`, `Tests.Client.Log`, `Tests.Cookies`, `Tests.EndToEnd`, `Tests.IndyIOHandler`, `Tests.Client.FPHttpTLS` (FPC only) and `Tests.TaurusTLS` (with `--taurustls`), and `Tests.MCP` (its data fixture on `TBufDataset`), `Tests.SQLdb`, `Tests.PortableData` (the same resource on FireDAC under Delphi and on SQLdb under FPC), and `Tests.Data` and `Tests.Data.JSONArray` on `TBufDataset`, without their `TClientDataSet` and
`ftTimeStampOffset` tests), and `Tests.Rtti`: 634 tests, 633 passing,
1 ignored under FPC (`AsymmetricTokensAcrossBackends`: no JOSE). Under FPC
`Tests.Client.TestServer` runs on `MARS.http.Server.Indy.Native` (no WebBroker), and the client tests run on the Indy
client and on `TMARSFPHttpClient` (fphttpclient), where Delphi has the Net and Http clients (`System.Net`); the SSE
fixture of `Tests.Client.Log` runs on both compilers (under FPC `TMARSHttpClient` is an alias of `TMARSFPHttpClient`
in `MARS.Client.Resource.SSE`).
`Tests.Rtti` checks what MARS asks of the compiler, the same on both: `TRttiMethod.Invoke` with records of every
shape the calling conventions of Win64, x86_64 and aarch64 treat apart (1 to 24 bytes, floats only, managed), scalars,
more arguments than registers, results, closures and events, virtual methods and constructors; `TValue` round trips and
record fields through RTTI; anonymous methods (capture, lifetime, threads, inside a `TValue`); and the RTL behaviours
listed here that MARS works around. Run it first after moving to a newer FPC trunk.
`Tests.Cookies` runs its Indy tests on the native server too; its WebBroker and DCS tests are Delphi only.
`Tests.EndToEnd` calls resources over HTTP on both compilers: record, array and object bodies, records, arrays,
object lists, JSON objects and streams returned, path, query, header, cookie and form parameters, the `[Context]`
injections, an application parameter, `[RolesAllowed]` with tokens of the token resource (401, 403, 200),
multipart/form-data uploads, server-sent events (with `:keepalive`, and received by `TMARSClientResourceSSE`) and XML; under
Delphi it runs on both Indy servers. `Tests.IndyIOHandler` runs on the native server under FPC (SSL IOHandler
factory, MaxRequestSize, malformed URLs, BeforeCommandGet, UpTime, TLS with OpenSSL 1.0.2 when present). What needs FireDAC or YAML is under `{$IFDEF MARS_FIREDAC}` / `{$IFDEF MARS_YAML}`, JOSE under
`{$IFNDEF FPC}`. `Tests.Activation` uses a fake `IMARSActivation` instead of Delphi.Mocks (built on `TVirtualInterface`) under
FPC. Type names are compared through `DelphiTypeName` of `Tests.Utils`. `Assert.WillRaiseWithMessageRegex`
uses `TRegExpr` (`System.RegularExpressions` of FPC loads the PCRE library).

## Writing code that builds with both

- Write the RTL unit names in full in the uses clauses (`System.Rtti`, not `Rtti`).
  On Linux, with the case of the FPC unit files (`Data.Db`, not `Data.DB`).
- Include `{$I MARS.FPC.RTTI.inc}` after the uses clause of a unit whose private fields are read through RTTI
  (injection). `MARS.FPC.Compat` sets `GlobalUsePublishedOnly := False` in its initialization: before the units that
  register resources, so that one RTTI pool serves both the registration and the requests.
- On Linux, a program starts its uses clause with `UnixApi.CThreads, UnixApi.CWString` (threads and string
  conversions); FPC defines `UNIX`, not `POSIX`.
- No inline variables or constants; no generic methods holding anonymous methods (use a method of a generic class).
- `[Weak]` (and `[Unsafe]`) mean nothing to FPC: such an interface reference is a counted one, and a cycle leaks
  the objects (an application and its routes did). Keep an uncounted reference as a `Pointer`.
- A keyword after a dot needs `&`: `TParallel.&For`. A negated generic call needs parentheses:
  `not (X.IsObjectOfType<T>)`.
- `System.Threading` of FPC declares a generic `TProc<T>` only, which hides `TProc` in the units that use it
  after `MARS.FPC.Compat`: use `MARS.FPC.Compat` after it, or declare `TProc = MARS.FPC.Compat.TProc` there.
- An anonymous method cannot be an argument inside an `on E: Exception do` handler (a parse error): build it in a
  function.
- Generic methods: no `record` constraint with a parameter of type `R` (the implementation "doesn't match" the
  header, and cannot repeat the constraint): `R{$IFNDEF FPC}: record{$ENDIF}`; without it the overloads for `R` and
  `TArray<R>` work, with the type written (`POST<TRec>(LArray)`). No closure in a generic method specialized from
  another unit (a method of a generic class instead: `TMARSClientJSONRecordWriter<R>`), no specialization of an
  overloaded or generic method passed as a method reference.
- No `TArray.Sort<T>` (and `BinarySearch`, `Contains`): `TArrayHelper<T>.Sort`. A non-generic `TArray` class next
  to the `TArray<T>` of `System`, as Delphi has, breaks `TArray<X>` in expressions (`IsType<TArray<string>>`,
  `TArray<X>(A) + B` read the class): the calls stay `{$IFDEF FPC}TArrayHelper<T>.Sort{$ELSE}TArray.Sort<T>{$ENDIF}`.
- `System.Classes` has no `DefaultAttribute` (`[Default(...)]`), and `System.SyncObjs` must come before units that
  declare their own `TCriticalSection`; `TNetEncoding.URL` has no `EncodeForm` (`URLEncodeForm` of
  `MARS.Core.Utils`, its FPC body in `MARS.FPC.Utils`); `System.RegularExpressions` loads the PCRE library (`System.URegexpr` instead).
- A unit with short RTL names may also build and then crash at shutdown: the second copy of `System.Classes`
  finalizes twice.
- `TValue` differs: `TValue.Empty.AsBoolean` and `TValue.Empty.AsString` raise instead of returning False and
  `''` (give `ByName` a default); `IsType<TBaseClass>` is False for descendant classes (test
  `IsObject and (AsObject is TBaseClass)`); `AsString` reads the string kinds only (not `Char`), `AsVariant` only
  a `TValue` holding a Variant; an Integer does not read back as `TDateTime` (`TValue.From<TDateTime>(0)`).
- `Boolean` has its own type kind, `tkBool`: next to `tkEnumeration` write `{$IFDEF FPC}, tkBool{$ENDIF}`.
- `SplitString('')` gives `['']` (Delphi: an empty array).
- `UInt64` has its own type kind, `tkQWord`. `TArray<string>` is a different type in each unit that specializes it:
  `TValue.Make` with the `PTypeInfo` of the field, not `TValue.From<TArray<string>>`.
- `TObject.Create` has no RTTI: a class without a constructor of its own is created with `AClass.Create`.
- `TJSONNumber` descends from `TJSONString` (`is TJSONString` is True for a number) and has no
  `Create(Currency)` (the `Int64` overload rounds it). `TryGetValue<TJSONBool>` may accept a string: `FindValue`
  and `is`.
- `TMonitor` needs an implementation installed (`System.MonitorSupport`, used by `MARS.FPC.Compat`), or `Enter`
  calls nil.
- `#$xx` literals above `#$7F` in a `RawByteString` go through a code page conversion: build bytes from hex.
- The names of the types: `UnicodeString` and `LongInt`, not `string` and `Integer`.
- A string literal assigned to a `TValue` is a `ShortString` (`TMARSParameters` stores it as `string`).
- The name of a generic type may be in capitals (`TOBJECTLIST<...>`): compare names ignoring case.
- `SetValue` of a field or property with an empty `TValue` raises (Delphi writes the default): `TValue.Make(nil, ...)`.
- Turning inline variables into variables of the routine makes them live longer: a record or interface held in
  one (a response holding a file open) is released at the end of the routine, not of its block. Release it where
  the block ended (`LMock := Default(TRequestAndResponse)`).
- A record constructor calling another one (`Create(...)`) fills a temporary, not `Self`: write
  `Self := TRecord.Create(...)`.
- Each unit naming `TArray<T>` has its own type info: `Invoke` refuses an argument made with another unit's
  (`TValue.From<TArray<T>>`): make it with the type of the destination (`TValue.Make`).
- `WinApi.Windows` of FPC is the ANSI API: call the `W` functions by name (`GetShortPathNameW`).
- No multiline strings (`'''`: write lines joined with `sLineBreak`); `TStreamWriter` is in `Fcl.Streams.Extra`; a generic in the interface cannot call
  a routine declared in the implementation only.
- Worked around in MARS, bugs of FPC to report: `TRttiInstanceMethod` and `TRttiField` mark their attributes
  resolved before reading them, without a lock (`rtti.pp`): the first requests to a resource, at the same time,
  found no `[GET]`/`[Path]` (404), lost `[JSONName]` or crashed. `TRttiHelper.ResolveAttributes` reads them under a
  lock when a resource or a route is registered (the resource, its methods, the types they reach);
  `Tests.EndToEnd.FirstRequestsAtTheSameTime` checks it. `TJSONValue.ParseJSONValue` returns garbage, not nil, for invalid
  JSON (`TJSONParser.Parse` leaves the result unassigned when exceptions are off): `TJSONValueHelper` of
  `MARS.Core.JSON` replaces it, so a unit calling it uses `MARS.Core.JSON`. `TRttiMethod.Invoke` does not dispatch
  a virtual method of an object through its VMT (a `ToDo` in `rtti.pp`): `TRttiHelper.Invoke` of
  `MARS.Rtti.Utils` (resources, routes' activation, MCP tools, resources and prompts) picks the override of the class of the instance. `TJSONNumber.GetAsInt64` reads
  with the 32-bit `StrToInt` (a `{$IF SIZEOF(Char)=2}` that is never true): `JSONNumberAsInt64` of
  `MARS.Core.JSON`. `THTMLEncoding` copies its UTF-16 entities as bytes (`&` becomes `& a m`): `HTMLEncode` of
  `MARS.Core.Utils` (its FPC body in `MARS.FPC.Utils`). `GetValue<string>` of `System.JSON` goes through an `AnsiString` (`CreateTValue` takes a
  `String` of the AnsiString kind) and the `UnicodeString` overload of `ParseJSONValue` parses its UTF-8 bytes
  without `IsUTF8`: non-ASCII text survives only with the AnsiString code page set to UTF-8, which
  `MARS.FPC.Compat` does at startup (as mORMot does).

## Data access with SQLdb

`MARS.Data.SQLdb` is the counterpart of `MARS.Data.FireDAC` and of the Devart integrations, for FPC only:
`[Context, Connection('MAIN_DB')] FD: TMARSSQLdb` (or a `TSQLConnector`), `FD.Query(...)`, `FD.ExecuteSQL(...)`,
`FD.InTransaction(...)`; parameters filled from the request by name, as the other integrations
(`:PathParam_id`, `:QueryParam_x`, `:FormParam_name`, `:Token_UserName`...). Connection definitions come from the
parameters, one slice each: `TMARSSQLdb.LoadConnectionDefs(Parameters, 'SQLdb')` with
`SQLdb.MAIN_DB.ConnectorType=SQLite3`, `DatabaseName`, `HostName`, `UserName`, `Password`, `CharSet`, `Role`; other
names go to `Params`. `Pooled=True` (and `POOL_MaximumItems`, 50 by default, as FireDAC) keeps idle connections of
the definition for `TMARSSQLdb` (not for an injected `TSQLConnector`): one goes back to the pool when nothing is
attached to it, what was left open rolled back; `AfterCreateConnection` then runs once per physical connection.
With SQLite and concurrent requests, set a busy timeout (SQLdb has no parameter for it), or requests fail at once
with "database is locked": in `AfterCreateConnection`, `AConnection.Connected := True;
sqlite3_busy_timeout(AConnection.Handle, 5000);` (`Api.Sqlite3dyn`), as `Tests.SQLdb` does. The program uses the unit of the driver (`Data.SqlDb.Sqlite3`, `Data.SqlDb.Pq`,
`Data.SqlDb.Ib`, `Data.SqlDb.Mysql80`...). Without a transaction of its own a statement runs in the default one of
the connection and is committed when executed (SQLdb rolls back what is left open). No macros and no stored
procedure component (SQLdb has neither). `MARS.Data.SQLdb.ReadersAndWriters` writes a `TCustomBufDataset`
(`TSQLQuery`, `TBufDataset`) as `application/json-sqldb` (Base64 of the zipped binary packet of `TBufDataset`, one
member per dataset), `application/octet-stream` and `application/xml`, and reads `TArray<TBufDataset>`.
On the client, `MARS.Client.SQLdb` has `TMARSSQLdbResource` and `TMARSSQLdbDataSetResource` (as the FireDAC and
Devart client components): GET fills `TBufDataset` instances from `application/json-sqldb`, POST sends whole datasets
(`SendData`; no delta).
`Tests.SQLdb` runs on SQLite: set `MARS_SQLITE_LIBRARY` to the path of the library when it is not on the path
(without it the tests pass with a message). The same tests run on MariaDB or MySQL with the `MARS_MARIADB_*`
variables (the "MySQL 8.0" connector, `libmysqlclient.so.21` on Linux; on Windows it needs the `libmysql.dll` of a
MySQL 8.0 client: MariaDB's and newer MySQL ones are refused): all ten passed in the Linux tests image
(`docker-check.sh`, `feature/fpc` 95db680e, Dec 15 2026, ARM64 on an Apple Silicon Mac) against MariaDB 11.8 in
Docker on the same host (`host.docker.internal`). `MARS.MCP.Data` takes any `TDataSet`: a `TMCPDataResource` with
`[Context] FD: TMARSSQLdb` returns its queries from tools and resources (`Tests.SQLdb` has one); the arguments of a
tool are not values of the request, so set them in the `AOnBeforeOpen` of `Query`.

## What is left

Not done yet, roughly in the order planned (the Delphi suite stays green at every step):

1. **Tests under FPC:** done for what FPC can build: thirty-two test units (see "Tests"). Not under FPC: the FireDAC
   and DCS units, `Tests.Client.FireDAC`, the Net/Http client fixtures and the WebBroker
   and DCS tests of `Tests.Cookies` (Delphi only).
2. **Resources beyond the sample:** done (`Tests.EndToEnd`, same results as Delphi), the injection of
   `IMARSResponse` (status, header, cookie), `[FormParams]` records (urlencoded, multipart with a `TFormParamFile`
   field), `[EngineParam]`, `[ApplicationParam]` and their `...ParamFunc` included.
3. **The shortcuts in the code** (search for `shortcut:`): done.
   - Types named by string in metadata attributes: FPC has no `TRttiContext.FindType`; `RegisterMetaType` of
     `MARS.Metadata.Attributes` registers them (`TCredentials` of the token resource is), and helps Delphi
     too with the types the linker leaves out.
   - Dictionaries and lists of pairs (`TDictionary<K, V>`, `TObjectDictionary<K, V>`, `TList<TPair<K, V>>`):
     `EnumeratePairsOfString` of `MARS.Rtti.Utils` reads their items through the RTTI of their fields, any key and
     value type (records and classes included), when the unit naming the collection type has
     `{$I MARS.FPC.RTTI.inc}` (FPC generates the specialization, and its RTTI, there). Without it: string keys and
     string, Integer, Int64, Double, Boolean or object values only.
   - The static objects of mORMot on Linux (SHA-512 and CRC32C on x86_64; ARMv8 CRC32C, AES and SHA-256 on
     aarch64), as its author recommends: in `ThirdParty/mORMot2/static`, from the official `mormot2static`.
   - The shortcuts of the client (item 5) and of the native server (item 4) belong to those items.
4. **The host:** `MARS.http.Server.Indy.Native` has SSL (`SSLIOHandlerFactory`, `DefaultSSLIOHandlerFactory`,
   Indy's OpenSSL IOHandler with the `Indy.SSL.*` parameters), `MaxRequestSize`, `Indy.KeepAlive` and the thread
   pool, as `TMARShttpServerIndy` (the name stays): both derive from `TMARSCustomHttpServerIndy`
   (`MARS.http.Server.Indy.Base`), which holds all of it; multipart/form-data uploads (`TMARSIdRequest`) and server-sent
   events (`TMARSIdEventsStream` in `MARS.Core.ServerSideEvents.MessageBodyWriters`, chunked; under FPC
   `MARS.FPC.WebResponseStream` declares the `TWebResponseStream` of WebBroker, `MARS.Core.ServerSideEvents` names it). Delphi gets them on this server
   too, with the `:keepalive` of an idle stream; `BeforeCommandGet` (its own `TMARSNativeBeforeCommandGetFunc`)
   and `UpTime`. TLS with Indy's OpenSSL IOHandler is tested (`NativeServerWithOpenSSL`) where OpenSSL 1.0.2 is
   next to the program: verified with Delphi Win32. With OpenSSL 3 (Linux, and FPC Win64) TLS goes through TaurusTLS,
   plugged in with `SSLIOHandlerFactory` (MARS unchanged): `Tests.TaurusTLS` runs the native server over HTTPS and
   refuses an unknown certificate, verified under FPC on Win64 (the OpenSSL 3 DLLs next to the program); and on Linux in the Docker
   tests image (CI, OpenSSL 3 of Ubuntu 24.04).
   `MARS.Linux.Daemon` (fork or foreground, SIGTERM/SIGINT/SIGHUP) runs the native server under FPC, where
   Delphi keeps the WebBroker one (`TMARSDaemonServer`); the Posix calls go to `UnixApi.Base` under their Delphi
   names. `HelloDaemon.dpr` is checked by `docker-check.sh`.
5. **Missing pieces:** none known. Done: the client components (the Indy client builds and is tested), the fluent
   `Sync`/`Async` calls of `TMARSClientResourceJSON` and `TMARSCustomClient.GetJSONAsync<T>` (`Tests.Client.Async`,
   same code for both compilers); data access with SQLdb (see
   above, client components included; `JSONArrayToDataSet` creates a `TBufDataset` by its class, fcl-db has no RTTI for methods); `TMARSFPHttpClient` (`MARS.Client.Client.FPHttp`, on `TFPHTTPClient`;
   it checks the certificate of an HTTPS server, as `THTTPClient`; cookies kept by name only, see the shortcut;
   HTTPS tested by `Tests.Client.FPHttpTLS` against an HTTPS server of fcl-web, OpenSSL 3: on Windows
   `libssl-3-x64.dll` and `libcrypto-3-x64.dll` next to the program, else the test only says so) and the SSE client (`MARS.Client.HttpSse.FPHttp`: `THTTPEventSource` with the API of
   RAD Studio 13.1, one thread and one `TFPHTTPClient` per stream, closed by shutting the socket down; unknown fields
   are ignored, as the specification says, where Delphi raises). MCP (no change in behaviour: the RTTI directives, the
   stdio transport reads its lines itself under FPC, where `TStreamReader` gives AnsiString lines). `ZipStream` and `UnzipStream` (paszlib, in `MARS.FPC.Utils`: zlib, raw deflate and gzip as the `WindowBits` of Delphi);
   `MARS_ZIP` only adds `System.Zip` to the uses of `MARS.Core.Utils`, nothing in MARS calls it. XML:
   `TXMLReader` and `TXMLWriter` take and give a `TXMLDocument` of fcl-xml (`Xml.Dom`) under FPC, where Delphi has
   `IXMLDocument`; MARS frees it after the call, the writer writes UTF-8, no `TDOMNode` alone (see the shortcut).
   The in-memory request log `MARS.Utils.ReqRespLogger.Memory` (a `TBufDataset`
   where Delphi has a `TFDMemTable`, `ftDateTime` for its `TimeStamp` field, no WebBroker details; tested by
   `MemoryLogger` of `Tests.EndToEnd`). Server-side HTML with `MARS.dmustache` (Mustache templates of mORMot 2,
   `mormot.core.mustache`; WebStencils is Delphi only), the same source for both compilers: `MustacheValue` and
   `MustacheFile` of `Tests.EndToEnd`.
6. **Platforms:** x86_64 Windows and Linux; Linux ARM64 (Docker on an Apple Silicon Mac, Dec 12 2026: the suite and
   the sample pass, SQLdb on MariaDB too; again on Dec 15 2026, all ten tests, see "Data access with SQLdb").
   FPC on aarch64 needed: the `ffi.manager` fix of the patch, no float literal in `TValue.From` (internal error
   2006111510, `MARS.mORMotJWT.Token`), the `TValue` of a call built in variables, not in its arguments
   (`EnumerateDictionaryOf`: an empty key lost its value). macOS ARM64, natively (Dec 15 2026, `macos-check.sh`): the
   suite (all tests but the one ignored: 630 on Dec 15 2026, before `Tests.Cache` was removed) and the sample; the daemon is Linux only, as with Delphi.
7. **Delivery:** done: the Docker build from a clean clone (`docker-check.sh`), the CI (`.github/workflows/fpc.yml`:
   `docker-check.sh --here` when the code it builds changes, and by hand) and a page in the documentation site
   (`docs/guide/free-pascal.md`). In `develop` since Dec 16 2026. Left: following FPC trunk until a
   release ships the Unicode RTL.
