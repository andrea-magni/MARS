# Release Notes

What changed in each MARS-Curiosity release, newest first. Each entry is a one-liner with a link to the documentation, the demo or the issue; the GitHub release has the full notes, upgrade notes included (the next release has them here too).

## Unreleased {#unreleased}

**Changed**
- Setup: a page asks which Devart libraries to support (UniDAC, MyDAC, IBDAC, SDAC; the ones found are checked), enables their defines in `Source\MARS.inc` and builds their packages, with the choice remembered for the next install; before, the packages were built without the define, empty ([Data Access](/features/data-access#enabling-an-integration), [#414](https://github.com/andrea-magni/MARS/issues/414))
- `MARS.inc`: the Delphi defines (`MARS_FIREDAC`, `MARS_FASTREPORT`, `MARS_YAML`...) are now in the `{$else}` branch of an `{$ifdef FPC}`, for the experimental [Free Pascal](/guide/free-pascal) build. Same result with Delphi; if you edited `MARS.inc` in your installation, apply your changes again inside that branch ([#379](https://github.com/andrea-magni/MARS/issues/379))
- Data access: `TMARSFireDAC`, `TMARSSQLdb`, `TMARSIBDAC`, `TMARSMyDAC` and `TMARSUniDAC` descend from `TMARSDataAccess` (new unit `MARS.Data.Access`, package MARS.ReadersAndWriters), which holds what they had in common. `[Connection]` is now one attribute for all the integrations, so a unit can use two of them; the context value providers are one list for all of them (`AddContextValueProvider` of any class adds to it). [Data Access](/features/data-access) ([#403](https://github.com/andrea-magni/MARS/issues/403))

**Fixed**
- Setup: the Devart packages were skipped when the Devart library was installed in a folder of its own, on the PATH, instead of the system folders ([#413](https://github.com/andrea-magni/MARS/issues/413))
- Numbers with a decimal dot (JSON values, the `q` factor of media types, strings to `TValue`) are parsed with `TFormatSettings.Invariant` instead of `TFormatSettings.Create('en')`: same separators, but no lookup of a locale name in the operating system on every call, which depends on the locales installed on Linux and macOS. ([#380](https://github.com/andrea-magni/MARS/issues/380))
- OpenAPI: a route or a resource method with a type not declared in the interface section of a unit (i.e. a record of the `.dpr`) broke the document with "Invalid pointer operation". Errors while reading the metadata are no longer hidden by a double free either ([#381](https://github.com/andrea-magni/MARS/issues/381))
- Rate limiter: `Retry-After` and the reset seconds could be one second too long where the computation is in Double (64-bit platforms): with 3 requests per 60 seconds, 21 instead of 20 ([#383](https://github.com/andrea-magni/MARS/issues/383))
- `UnzipStream` returned nothing when the source stream was not at position 0, e.g. right after `ZipStream` wrote it ([#387](https://github.com/andrea-magni/MARS/issues/387))
- Client components: a file form parameter (`TFormParam.CreateFile`) was always read from disk by `FileName` with the Http, Net and Indy clients, ignoring its bytes; now the bytes are sent, and the file on disk only when there are none ([#388](https://github.com/andrea-magni/MARS/issues/388))
- Server-sent events: `WriteData('a')`, a single character, wrote `{}` (it was taken as a record) ([#389](https://github.com/andrea-magni/MARS/issues/389))
- Demos and templates: the Win64 builds (and Debug Win64 of the services) failed on an icon file that is not there; projects created by MARSCmd from the templates had the same problem ([#391](https://github.com/andrea-magni/MARS/issues/391))
- MARSTemplateDCS: the FMX server did not build for Win64 (unit `Windows` not found), and Win64 was not among its target platforms ([#392](https://github.com/andrea-magni/MARS/issues/392))
- Templates: the test projects (`MARSTemplateTests`) did not build for Win64: no Win64 platform, unit scope names and unit search path ([#393](https://github.com/andrea-magni/MARS/issues/393))
- Client components: two asynchronous calls (`GETAsync`, `POSTAsync`...) on one resource completing together could free its previous response twice (Invalid pointer operation, access violations); the status of a call is now copied back under a lock, and on the main thread when the call is synchronized ([#386](https://github.com/andrea-magni/MARS/issues/386))
- Client components: `GetJSONAsync<T>` leaked its client, application and resource when the request failed ([#394](https://github.com/andrea-magni/MARS/issues/394))
- Linux daemon: `umask(027)` is the decimal 27 in Pascal, i.e. the octal 033: the files of the detached daemon, its log included, were readable by every user. Now the mask is the octal 027 (`rw-r-----`) ([#396](https://github.com/andrea-magni/MARS/issues/396))
- dmustache: a template file without BOM was read as ANSI, which mangled the letters outside ASCII of a UTF-8 template; template files are now read as UTF-8 ([#398](https://github.com/andrea-magni/MARS/issues/398))
- Client components: an exception raised by the success handler (`AAfterExecute`, the completion handler of the asynchronous calls) went to `AOnException`/`OnError` as if the request had failed. **Behaviour change:** they now get the errors of the request only; the handler's exception reaches the caller, or the main thread for asynchronous calls (the application's error handling in VCL and FMX) ([#384](https://github.com/andrea-magni/MARS/issues/384))
- UniDAC: `CloseConnectionDefs` removed every connection definition instead of the given ones, and the definitions were read and written without the lock that IBDAC and MyDAC hold ([#404](https://github.com/andrea-magni/MARS/issues/404))
- UniDAC: `Query(SQL, Transaction, False)` leaked the query when it failed to open ([#405](https://github.com/andrea-magni/MARS/issues/405))
- Linux64: with a record field alignment below 16 (`$A8` or lower, i.e. `DCC_Alignment=1` in the project), every request failed with an access violation at address 0 on real x86-64 CPUs (not under emulation): a `TValue` captured by an anonymous method in the parameter injection was not 16-byte aligned, as the RTL expects ([#406](https://github.com/andrea-magni/MARS/issues/406))

**Removed**
- `MARS.JsonDataObjects.ReadersAndWriters`: the reader and writer for `TJsonBaseObject` of JsonDataObjects, in no package, demo or test; keep a copy of the unit if you use it ([#401](https://github.com/andrea-magni/MARS/issues/401))
- `TMARSCache` and `TCacheManager` (`MARS.Core.Cache`): used by nothing in MARS, and the expiration of the items was never applied; keep a copy of the unit if you use it ([#402](https://github.com/andrea-magni/MARS/issues/402))

**Added**
- MARS builds with Free Pascal (trunk, Unicode RTL), next to Delphi and from the same sources: resources and routes, the native Indy server, the client components, MCP, mORMot JWT, SQLdb, dmustache and the Linux daemon, on Windows, Linux (x86_64 and ARM64) and macOS ARM64. Experimental. [Free Pascal](/guide/free-pascal) ([#379](https://github.com/andrea-magni/MARS/issues/379))
- `RegisterMetaType` (`MARS.Metadata.Attributes`): registers a type for the names of `[MetaRequestBody]` and `[MetaResult]`, so the OpenAPI document finds it even when the linker leaves it out; the token resource registers `TCredentials` ([#385](https://github.com/andrea-magni/MARS/issues/385))
- Devart SDAC (Microsoft SQL Server) integration: `TMARSSDAC`, `[Context]` injection of `TMSConnection`, datasets as JSON, XML or `application/json-sdac`, the client components `TMARSSDACResource` and `TMARSSDACDataSetResource`; packages `MARS.SDAC`, `MARSClient.SDAC`, `MARSClient.SDACDesign`, define `MARS_SDAC`. [SDAC](/features/sdac), [SDACDemo](/demos/#sdacdemo) ([#407](https://github.com/andrea-magni/MARS/issues/407))

## 2.2.0 {#v2-2-0}

<Badge type="tip" text="latest" /> **10 December 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.2.2.0) · [changes since 2.1.0](https://github.com/andrea-magni/MARS/compare/v.2.1.0...v.2.2.0)

**New**
- Configuration: values in `.ini` files can refer to environment variables, `${NAME}` or `${NAME:-default}` (`DefaultApp.JWT.Secret=${JWT_SECRET}`), read from the process or from a `.env` file next to the ini file: secrets out of the configuration files and out of the images, as in docker-compose. The DockerDemo takes `JWT_SECRET` from the environment. [Parameters ▸ Environment variables and `.env`](/reference/parameters#environment-variables-and-env) ([#324](https://github.com/andrea-magni/MARS/issues/324))
- Configuration: `${file:PATH}` in `.ini` values is the content of a file, for the secrets Docker and Kubernetes mount as files (`DefaultApp.JWT.Secret=${file:/run/secrets/jwt_secret}`); a missing file counts as not set. [Parameters ▸ Secret files](/reference/parameters#secret-files) ([#364](https://github.com/andrea-magni/MARS/issues/364))
- JWT: the mORMot backend (`MARS.mORMotJWT.Token`) works on Linux too, and it is the default there in the templates and in the demos, as on Windows: `{$IF Defined(MSWINDOWS) or Defined(LINUX)}` in `Server.Ignition.pas`. A Linux server gets the asymmetric algorithms (RS256, PS256, ES256) with nothing else to install: no TaurusTLS, no OpenSSL. `ThirdParty\mORMot2` gains the two files Delphi needs for Linux64 (`mormot.core.os.posix.inc`, `mormot.core.os.delphi.pas`). The Delphi POSIX layer of mORMot 2 is not supported officially by its authors yet; the JWT tests of MARS pass on it (Ubuntu 24.04, Delphi 13). JOSE stays the default on macOS, Android and iOS, and the projects created before keep the backend they have. [Authentication ▸ JWT backends](/features/authentication#jwt-backends) ([#354](https://github.com/andrea-magni/MARS/issues/354))
- OTP demos: the QR code PNG is written with the RTL only (no VCL), so `GenerateQRCode_PNGBase64` works on Linux and macOS too ([#357](https://github.com/andrea-magni/MARS/pull/357))

**Fixed**

- Linux: the native formats of the datasets (FireDAC, UniDAC, MyDAC, IBDAC: an array of datasets, the deltas of `TMARSFDResource`) ended in an access violation, raised by `StreamToBase64` of `MARS.Core.Utils` (the stream overloads of `TNetEncoding.Base64` fail on Linux64). It now goes through bytes, with the same output ([#375](https://github.com/andrea-magni/MARS/issues/375))
- Net and Http clients on Linux: a `QUERY` request was sent without its body (`THTTPClient` uses libcurl there, which sends no body for a method it does not know). Now it raises `EMARSClientException`; use `TMARSIndyClient` for `QUERY` with a body on Linux ([#376](https://github.com/andrea-magni/MARS/issues/376))
- DCS on macOS: a server restarted soon on the same port listened on IPv6 only (`127.0.0.1` refused); the listening sockets now set `SO_REUSEADDR` ([#373](https://github.com/andrea-magni/MARS/issues/373))
- DCS server: with its port in use, `Active := True` succeeded and the server listened on nothing; now it raises `EMARSDCSServerException` ([#372](https://github.com/andrea-magni/MARS/issues/372))
- Net and Http clients: a custom header with an empty value (`X-Probe=`) was sent empty on macOS instead of removed ([#371](https://github.com/andrea-magni/MARS/issues/371))
- Configuration: an `[Include]` with a Windows path separator (`Base=..\BaseConfiguration.ini`, as in the docs) failed on Linux and macOS; now `\` is a path separator there too ([#370](https://github.com/andrea-magni/MARS/issues/370))
- Swagger UI on macOS: the templates served it from `www` next to the executable on Linux only, so on macOS it answered `404`; now on every platform but Windows ([#369](https://github.com/andrea-magni/MARS/issues/369))
- Docker: Swagger UI (`<application>/www/`) answered `404` in the containers of the templates and of the DockerDemo: the image had no copy of it. On Linux the daemon now serves it from `www` next to the executable; `docker-build.bat` copies it to `bin\www` and the `Dockerfile` puts it in the image. Projects created before: copy the lines of `Server.Resources.OpenAPI.pas`, `docker-build.bat`, `Dockerfile` and `.dockerignore` from `Demos\MARSTemplate`. [Deployment ▸ Docker](/guide/deployment#docker) ([#368](https://github.com/andrea-magni/MARS/issues/368))
- Swagger UI (`www/swagger-ui-3.52.5-dist`): without the `openAPIURL` parameter the page loaded the document from `http://localhost:8080/rest/default/helloworld/openapi`, a wrong path on the machine of the user. Now it loads `../openapi`, the document of the application serving the page ([#367](https://github.com/andrea-magni/MARS/issues/367))
- OpenAPI: "Try it" of the documentation pages (Swagger UI, Stoplight Elements) called `http://localhost:<Port>`, so it failed on any remote server, in a container published on another port and behind a reverse proxy. The first entry of `servers` is now relative to the document (`/rest/default`), the templated one follows. [OpenAPI ▸ Exposing the spec](/features/openapi#exposing-the-spec) ([#366](https://github.com/andrea-magni/MARS/issues/366))
- SSEDemo: the Linux daemon did not compile, `CodeSiteLogging` (not available on Linux, and not used) was in the uses of `Server.Resources.HelloWorld` ([#365](https://github.com/andrea-magni/MARS/issues/365))
- Setup: a silent install (`/SILENT`, `/VERYSILENT`) no longer opens the samples folder and the online documentation at the end ([#363](https://github.com/andrea-magni/MARS/issues/363))
- `QueryParam`, `FormParam` and `FormParams`: a parameter missing from the request left the value of the argument undefined instead of giving the default of its type. On Linux64 the request ended in an access violation and a `500` ([#361](https://github.com/andrea-magni/MARS/issues/361))
- Server-sent events on the Indy host: the stream of the response was freed twice at the end of the request, by WebBroker and by Indy, which also wrote it after the first free. Unnoticed on Windows, on Linux it ended in access violations and in a "Runtime error 231". The stream is now freed once ([#359](https://github.com/andrea-magni/MARS/issues/359))
- Setup: upgrading from 2.0.x left `ThirdParty\mORMot\Source` (mORMot 1, gone since 2.1.0) in the IDE library path. The setup now removes it ([#358](https://github.com/andrea-magni/MARS/issues/358)). If you upgraded to 2.1.0, check Tools ▸ Options ▸ Language ▸ Delphi ▸ Library (Win32 and Win64): remove that folder and make sure `$(MARSDIR)\ThirdParty\mORMot2\src\core`, `src\crypt` and `src\lib` are there, or `MARS.dmustache` does not compile.
- MCP OAuth: the public URLs of the discovery documents and of the `401` challenge came from the `Host` and `X-Forwarded-*` headers of the request, which any client can set. `TMCPOAuthMetadata.PublicBaseURL` fixes them to the URL you configure ([#356](https://github.com/andrea-magni/MARS/issues/356)); `TMCPOAuthMetadata.IsTrustedProxy` makes the forwarded headers count only from your proxies ([#355](https://github.com/andrea-magni/MARS/issues/355)). [MCP ▸ OAuth](/features/mcp)

## 2.1.0 {#v2-1-0}

**26 November 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.2.1.0) · [changes since 2.0.3](https://github.com/andrea-magni/MARS/compare/v.2.0.3...v.2.1.0)

**New**
- MCP: the 2026-07-28 revision of the protocol, next to the 2025 ones (a "dual-era" server). Clients without the `initialize` handshake are served: `server/discover`, the protocol version read from `params._meta` of each request, `resultType`, `ttlMs`, `cacheScope` and the server identity in the results, the `MCP-Protocol-Version` / `Mcp-Method` / `Mcp-Name` headers checked against the body, `400` for an unsupported version (`-32022`) or a header mismatch (`-32020`) and `404` for an unknown method. Open WebUI 0.13 and the Python `mcp` SDK 2.x, which refused the results of a MARS server ("Failed to connect to MCP server", `ttlMs` / `resultType` / `cacheScope` "Field required"), connect again; clients using `initialize` see no change. [MCP ▸ Protocol versions](/features/mcp#protocol-versions) ([#326](https://github.com/andrea-magni/MARS/issues/326))
- Docker: the projects created with MARSCmd are ready for it. The three templates have a `Dockerfile`, a `docker-compose.yml`, a `.dockerignore` and `docker-build.bat`, that builds the Linux64 daemon into `bin` from the command line (no PAServer, no Linux machine); then `docker compose up -d --build` where Docker runs. MARSCmd (and MARSgen) put the name of the project in those files too. [Deployment ▸ Docker](/guide/deployment#docker) ([#323](https://github.com/andrea-magni/MARS/issues/323))
- Console servers: a new `endpoints` command lists the endpoints of the server (applications, resources and groups of routes, HTTP method and path of each endpoint), and on `start` the server writes the base URL of each application with the ones of its OpenAPI document, Swagger UI and documentation page, clickable in most terminals. In the console (Indy, Delphi Cross Socket) and FastCGI programs of the templates and of the demos; the texts come from the new `MARS.Core.Engine.Endpoints` unit. Projects created before can copy the few lines from the template. [Deployment ▸ The console server](/guide/deployment#the-console-server) ([#321](https://github.com/andrea-magni/MARS/issues/321))
- JWT: asymmetric signature algorithms, `JWT.Algorithm=RS256`, `PS256` or `ES256`: `JWT.PrivateKey` signs and `JWT.PublicKey` verifies (PEM files or texts), so the servers that only verify tokens cannot issue them; `JWT.PreviousPublicKey[.<kid>]` for key rotation. The algorithm comes from the configuration, never from the header of a token. The mORMot backend needs nothing else (RSA and ECDSA of mORMot 2, no DLL); the JOSE backend needs the new `MARS.JOSEJWT.TaurusTLS` unit, with the TaurusTLS library and OpenSSL 3 (not shipped with MARS). HS256 stays the default. The templates have commented examples. [Authentication ▸ Asymmetric algorithms](/features/authentication#asymmetric-algorithms) ([#313](https://github.com/andrea-magni/MARS/issues/313))

**Changed**
- Templates: the HelloWorld resource of `MARSTemplate` and `MARSTemplateDCS` (and of `DockerDemo`) is back to its one method, without the commented examples of other features (dates as UTC, a stored procedure, request headers) that a new project had to delete; `MARSTemplateRoutes` loses the stored procedure one. The stored procedure example is now real code in `FireDACDemo`: `GET customers/credit?min=1000` returns the rows of `CUSTOMERS_WITH_CREDIT`, created by the demo. [Demos ▸ Data access](/demos/#data-access-demos) ([#325](https://github.com/andrea-magni/MARS/issues/325))
- The mORMot JWT backend (`MARS.mORMotJWT.Token`, the default on Windows) and `MARS.dmustache` are built on [mORMot 2](https://github.com/synopse/mORMot2) instead of mORMot 1.18: same behavior and same tokens (HS256). `ThirdParty\mORMot2` replaces `ThirdParty\mORMot`, and the `MARS.mORMot` package contains the mORMot 2 units. [Authentication ▸ JWT backends](/features/authentication#jwt-backends) ([#312](https://github.com/andrea-magni/MARS/issues/312))
- Removed the units nothing used: `MARS.Core.Reflection` (empty), `MARS.Core.Token.InjectionService` (the token is injected by `MARS.mORMotJWT.Token.InjectionService` or `MARS.JOSEJWT.Token.InjectionService`, pulled in by the token unit of the backend) and `MARS.Messaging.*` (in-memory messages read by polling: it has not compiled since 2017, when `MARS.Stateful.Dictionary` was removed; to push events to the clients there is [SSE](/features/sse)). ([#344](https://github.com/andrea-magni/MARS/issues/344))

**Fixed**
- JWT: the login failed (`ELocalTimeInvalid`, a 500) when the expiration of the new token, as a local time, fell in the hour skipped by the change to daylight saving time: with the default `JWT.Duration` of one day, between 02:00 and 03:00 of the night before the change. `iat` and `exp` are now computed in UTC, and so is the check of the expiration (in the hour repeated in autumn a token could stay valid up to an hour longer). The same for the MCP OAuth server (codes, refresh tokens, its persistence file). ([#330](https://github.com/andrea-magni/MARS/issues/330))
- Client: `TMARSClientToken.IsExpired` compared the expiration as a local time, so in the hour repeated at the end of daylight saving time an expired token looked valid for up to an hour more; now it compares the `exp` claim with the UTC clock, as the server does. ([#347](https://github.com/andrea-magni/MARS/issues/347))
- Data access: the parameters of a connection definition reached the driver as guessed values, not as written in the ini: `Password=007` became `7`, `1e5` became `100000`, `true` became `True`. FireDAC, UniDAC, MyDAC and IBDAC now get the text of the ini. ([#331](https://github.com/andrea-magni/MARS/issues/331))
- A URL that cannot be decoded (`%zz` in the path or in the query string) was answered with a 500 and the text of the exception; now it is a `400`, "Bad request: malformed URL". ([#332](https://github.com/andrea-magni/MARS/issues/332))
- FireDAC: `TMARSFDDatasetResource.Update` (the POST of a dataset resource) leaked the datasets it opened to apply the updates, on every request. ([#333](https://github.com/andrea-magni/MARS/issues/333))
- MCP OAuth: `expires_in` of the token response ignored `JWT.Duration.InSeconds` and `JWT.Duration.InMinutes` (it always told the value of `JWT.Duration`, one day by default), so a client would not refresh a shorter token in time. ([#334](https://github.com/andrea-magni/MARS/issues/334))
- JSON: a string that is not a name of the enumerated type it is read into (or `"maybe"` for a Boolean) became an ordinal outside the type, with no error; now it is refused. ([#335](https://github.com/andrea-magni/MARS/issues/335))
- Datasets as XML (`application/xml`): the values were written as they are, so a `<` or a `&` in a field broke the document (or added elements to it); now they are escaped. ([#336](https://github.com/andrea-magni/MARS/issues/336))
- A `+` in a segment of the path was decoded as a space (`/items/C++` gave `C  `); it stands for a space only in the query string. ([#337](https://github.com/andrea-magni/MARS/issues/337))
- Rate limit: with `RateLimit.ClientIPHeader` the client was the first address of the header, the one a client can write itself when the proxy appends its own (`X-Forwarded-For` with nginx `$proxy_add_x_forwarded_for`): a new forged address at every request avoided the limit. Now it is the last address, the one the proxy wrote. Behind two or more proxies in a row use a header the first proxy overwrites (`X-Real-IP`). [Engine ▸ Rate limiting](/server/engine#rate-limiting) ([#338](https://github.com/andrea-magni/MARS/issues/338))
- JSONP: the name of the callback (`?callback=`) was written in the response as it arrived, so a request could put any script there; now it must be a function name (letters, digits, `_`, `$`, `.`), anything else is a `400`. ([#339](https://github.com/andrea-magni/MARS/issues/339))
- MCP OAuth: nothing limited the clients registered through `/register`, open to anyone: the store (and its file, rewritten at every registration) could grow without end. `TMCPOAuthServer.MaxClients` (1000 by default) caps them: at the limit the registrations older than a day that never got a token are dropped, then `/register` answers `429`. The persistence file is now replaced in one step (a crash while writing left half a file, read as an empty store). [MCP ▸ OAuth](/features/mcp) ([#340](https://github.com/andrea-magni/MARS/issues/340))
- MCP OAuth: every refresh moved the expiration of the refresh token 30 days ahead, so a login never ended and kept the roles it started with, also for a user disabled since. Now a refresh keeps the expiration of the first refresh token: 30 days (`GetRefreshTokenDuration`) after the login the user signs in again, and `Authenticate` decides the roles again. Expired codes and refresh tokens are removed from memory. ([#341](https://github.com/andrea-magni/MARS/issues/341))
- A cookie that cannot be decoded (`name=%zz`) made every request that carried it fail with a 500 on the Indy server and on the WebBroker hosts (ISAPI, Apache, FastCGI); now it is ignored, like the token cookie when its value cannot be decoded. ([#342](https://github.com/andrea-magni/MARS/issues/342))
- Static files (`TFileSystemResource`): the content type was looked up with the extension as written, so `PHOTO.JPG` was served as `application/octet-stream`; the lookup (and `[ContentTypeForFileExt]`) now ignores the case. ([#343](https://github.com/andrea-magni/MARS/issues/343))
- **Security**, FireDAC: a delta posted by a client could write columns of the table that the dataset of the server does not publish (a `ROLE` column next to `select ID, NAME`): the structure of the delta is the client's, and `ApplyUpdates` used it as it came. Now only the columns of the server dataset are accepted, any other is a `400`. [FireDAC ▸ Editing data from the client](/features/firedac#editing-data-from-the-client-delta) ([#345](https://github.com/andrea-magni/MARS/issues/345))
- **Security**: a `Host` header with a path in it (`Host: x/rest/default/admin#`) replaced the path of the request, so the engine routed another resource than the one in the request line, around the path rules of a reverse proxy that forwards the header as it comes. A `Host` with `/`, `\`, `?`, `#`, `@` or a space is now a `400`. ([#346](https://github.com/andrea-magni/MARS/issues/346))
- JSON: a `Cardinal` or a `UInt64` over the range of the signed types was written as a negative number (`4000000000` as `-294967296`) and could not be read back. ([#348](https://github.com/andrea-magni/MARS/issues/348))
- JWT: a token with a claim that is an array or an object (`"aud": ["a", "b"]`, as other issuers write it) made the request fail with a 500 ("conversion from JSONArray to TValue"); such a claim is now kept as its JSON text. ([#349](https://github.com/andrea-magni/MARS/issues/349))
- `TMARSTokenResource`: a login made with a request that carried a token kept the custom claims of that token in the new one, also when the user was another; a login now starts from no claims. ([#350](https://github.com/andrea-magni/MARS/issues/350))
- OTPDemo: the TOTP secrets came from `Random` (never seeded: the same secrets at every start); now from GUIDs. ([#351](https://github.com/andrea-magni/MARS/issues/351))
- JSON: an object inside a record or another object was read with the default options, not with the ones of the request (`[JSONDateIsUTC]`, `JSON.DateIsUTC`): its dates could be an offset away from the ones next to it. ([#352](https://github.com/andrea-magni/MARS/issues/352))
- In-memory logger (`MARS.Utils.ReqRespLogger.Memory`): with `MemoryLogging.Enabled` on a DCS server every request failed with a 500 (it took any request for a WebBroker one); and the buffer grew without a limit: the new `MemoryLogging.MaxRecords` (10000 by default) keeps the last ones. [Logging ▸ In-memory logging](/features/logging#in-memory-logging) ([#353](https://github.com/andrea-magni/MARS/issues/353))
- Security: the Indy and DCS servers read a request body of any size into memory before routing, authentication and the rate limit, so a few huge requests could exhaust the memory of the server. The new `MaxRequestSize` engine parameter (default 30 MB, `0`: no limit) refuses a larger request before its body is read. [Parameters](/reference/parameters) ([#327](https://github.com/andrea-magni/MARS/issues/327))
- Security: the demo `Authenticate` of `TMARSTokenResource` (the password is the current hour) works in DEBUG builds only. A project deployed without its own `Authenticate`, as the templates create it, gave a token (with the `admin` role for the user `admin`) in at most 24 attempts; a RELEASE build now raises an exception asking to override it. [Authentication](/features/authentication) ([#328](https://github.com/andrea-magni/MARS/issues/328))
- Security (MCP OAuth): PKCE is required, as OAuth 2.1 says. An authorization request without `code_challenge` (or with a method other than `S256`) was accepted, and its code could be redeemed without a verifier; it is now refused on the login page, on the login itself and at the token endpoint. ([#329](https://github.com/andrea-magni/MARS/issues/329))
- MARSCmd: the files of a new project got a UTF-8 BOM even when the ones of the template had none (every file whose content it changes was rewritten with it): harmless in the sources, but a BOM breaks batch files and Docker files. Now a file without a BOM stays without, and only the files that change are rewritten. ([#323](https://github.com/andrea-magni/MARS/issues/323))
- Memory: every request leaked a ~40-byte closure record (`ReadAuthorizationInfo$ActRec`), a reference cycle between the two anonymous methods introduced with the authorization fix of 2.0.3 ([#307](https://github.com/andrea-magni/MARS/issues/307)) — visible as an "Unexpected Memory Leak" dialog on shutdown with `ReportMemoryLeaksOnShutdown`, and growing linearly with traffic on long-running servers. ([#320](https://github.com/andrea-magni/MARS/issues/320))
- Client: `TMARSClientResourceSSE` with a client other than `TMARSHttpClient` (a `TMARSNetClient`, for example) raised a bare `EInvalidCast` when the stream was opened; now an `EMARSClientException` says that a `TMARSHttpClient` is needed. [Server-Sent Events](/features/sse#consuming-from-a-delphi-client) ([#319](https://github.com/andrea-magni/MARS/issues/319))
- Client: `AutomaticDecompression` set on a `TMARSHttpClient` or on the `HttpClient` of a `TMARSNetClient` was ignored by the asynchronous calls (`GETAsync`, `POSTAsync`, ...): they run on a clone of the client, and the clone did not get the setting, so it neither asked for compressed responses nor unpacked them.
- JWT (JOSE backend): a token with `"alg":"RS256"` (or `ES*`) reached the RSA/ECDSA provider of delphi-jose-jwt before being refused, and that provider loads OpenSSL 1.0 (`libeay32.dll`) from the DLL search path: an unauthenticated request could make the server load any `libeay32.dll` found there. Now the algorithm is checked on the header before any verification; HS256 tokens are unchanged and the mORMot backend was not affected. ([#310](https://github.com/andrea-magni/MARS/issues/310))

**Upgrade notes**

- **Security fixes**: this release closes flaws that are in 2.0.3 and earlier: request bodies without a limit ([#327](https://github.com/andrea-magni/MARS/issues/327)), the demo login in RELEASE builds ([#328](https://github.com/andrea-magni/MARS/issues/328)), MCP OAuth without PKCE ([#329](https://github.com/andrea-magni/MARS/issues/329)), deltas that write columns the server does not publish ([#345](https://github.com/andrea-magni/MARS/issues/345)), a `Host` header that replaces the path of the request ([#346](https://github.com/andrea-magni/MARS/issues/346)). Update the servers that are reachable from outside.
- **`MaxRequestSize`** ([#327](https://github.com/andrea-magni/MARS/issues/327)): requests with a body over 30 MB are now refused (Indy: 413; DCS: 400). Servers that receive larger uploads must set `MaxRequestSize` in the ini (bytes, `0` for no limit).
- **Demo login** ([#328](https://github.com/andrea-magni/MARS/issues/328)): a server that relied on the `Authenticate` of `TMARSTokenResource` (password: the current hour) answers 500 to the login when built in RELEASE. Override `Authenticate`.
- **mORMot 2** ([#312](https://github.com/andrea-magni/MARS/issues/312)): the mORMot 1 units (`SynCommons`, `SynCrypto`, `SynEcc`, `SynLZ`, `SynTable`, `SynMustache`) are no longer shipped with MARS. A project with `ThirdParty\mORMot\Source` in its search path needs `ThirdParty\mORMot2\src\core`, `ThirdParty\mORMot2\src\crypt` and `ThirdParty\mORMot2\src\lib` instead (the setup and Smart Setup update the IDE library path). Code that used the mORMot 1 units from the MARS copy needs its own copy of mORMot 1 (the units of mORMot 2 have other names, `mormot.*`, so the two can coexist) or the mORMot 2 equivalents. Rebuild the packages: `MARS.mORMot` changed.
- **Deltas** ([#345](https://github.com/andrea-magni/MARS/issues/345)): `ApplyUpdates` refuses (`400`) a delta with a column that the dataset of the server does not have. A client that sent more columns than the server publishes (fields added on the client and not marked as calculated, for example) must stop sending them, or the server dataset must select them.
- **`+` in the path** ([#337](https://github.com/andrea-magni/MARS/issues/337)): a `+` in a segment of the path is a plus, not a space. A client that encoded the spaces of a path parameter as `+` must send `%20` (the MARS client does).
- **Rate limit behind a proxy** ([#338](https://github.com/andrea-magni/MARS/issues/338)): with `RateLimit.ClientIPHeader` the client is the last address of the header, not the first. Behind two or more proxies in a row, use a header that the first proxy overwrites (`X-Real-IP`).
- **MCP OAuth** ([#341](https://github.com/andrea-magni/MARS/issues/341), [#340](https://github.com/andrea-magni/MARS/issues/340)): a login lasts 30 days (`GetRefreshTokenDuration`), a refresh no longer extends it: then the user signs in again. No more than `TMCPOAuthServer.MaxClients` registered clients (1000 by default).
- **Login** ([#350](https://github.com/andrea-magni/MARS/issues/350)): `TMARSTokenResource` clears the claims before `Authenticate`. An `Authenticate` that read the claims of the token the request came with does not find them any more.
- **JSONP** ([#339](https://github.com/andrea-magni/MARS/issues/339)): the name of the callback may hold only letters, digits, `_`, `$` and `.`; anything else is a `400`.
- **JSON** ([#335](https://github.com/andrea-magni/MARS/issues/335), [#352](https://github.com/andrea-magni/MARS/issues/352)): a string that is not a name of the enumerated type it is read into raises an exception (it became an ordinal outside the type); an object inside a record or an object is read with the options in use, so its dates follow `JSON.DateIsUTC` / `[JSONDateIsUTC]` like the ones next to it.
- **Removed units** ([#344](https://github.com/andrea-magni/MARS/issues/344)): `MARS.Core.Reflection`, `MARS.Core.Token.InjectionService` and `MARS.Messaging.*`. Remove them from the `uses` clauses and from the projects that name them.

## 2.0.3 {#v2-0-3}

**4 November 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.2.0.3) · [changes since 2.0.2](https://github.com/andrea-magni/MARS/compare/v.2.0.2...v.2.0.3)

**New**
- JSON logger: `JSONLogging.RetentionDays` deletes the rotated log files older than that many days (when a new file is opened; `0`, the default, keeps them all), so the folder read by Grafana Alloy no longer grows forever. Thanks to @bobprog72. [Logging](/features/logging#configuration-parameters) ([#305](https://github.com/andrea-magni/MARS/pull/305))

**Changed**
- `TDate` values are written as calendar dates, `"2026-10-19"` (OpenAPI `format: date`), instead of a date and time with the offset (`"2026-10-19T00:00:00.000+02:00"`); they are read from both. A `TDateTime` reads `"2026-10-19"` as midnight of that day (no time zone conversion). The OpenAPI document of the server has `format: date` for `TDate` and `format: date-time` for `TDateTime`, as the MCP tools do. `JSON.TDateAsDate=false` (`TDateAsDate` of the serialization options) writes them as before. [Serialization ▸ Dates](/features/serialization#dates), [OpenAPI](/features/openapi) ([#298](https://github.com/andrea-magni/MARS/pull/298))

**Fixed**
- **Security**: a `[PermitAll]` on a resource disabled the `[RolesAllowed]` of its methods: a method with `[RolesAllowed('admin')]` in a `[PermitAll]` resource was allowed to any valid token, whatever its roles (the same for a group of routes with `PermitAll` and its routes, and in the OpenAPI document). Now the `[PermitAll]` of the resource is the default of the methods without authorization attributes of their own. Thanks to @mferlini for the security audit that found it. [Authorization ▸ PermitAll on the resource](/features/authorization#permitall-on-the-resource) ([#307](https://github.com/andrea-magni/MARS/issues/307))
- OpenAPI: `/openapi` answered 500 "Duplicates not allowed" when two methods claimed the same path, verb and request media type (e.g. a subclass of `TMARSTokenResource` redeclaring `DoLogin`); now the document is built. ([#308](https://github.com/andrea-magni/MARS/issues/308))
- Docs: the Authorization page says clearly that an endpoint without authorization attributes is public. [Authorization ▸ Resolution rules](/features/authorization#resolution-rules) ([#309](https://github.com/andrea-magni/MARS/issues/309))
- Docs: the Grafana Alloy pipeline of the Logging page stored only the message in Loki (`stage.output`), so the JSON fields could not be queried with `| json`; now it keeps the whole line, with a tip on the trade-off. [Logging ▸ Ingesting into Loki](/features/logging#ingesting-into-loki-with-grafana-alloy) ([#292](https://github.com/andrea-magni/MARS/issues/292))
- Docs: building for Linux64 needs a Linux SDK, not PAServer (needed to add or update the SDK and to deploy from the IDE). [Deployment](/guide/deployment#linux-with-systemd) ([#293](https://github.com/andrea-magni/MARS/issues/293))
- Docs: WebStencils needs RAD Studio 12.2 or later, now stated on the Templates page. [Templates ▸ WebStencils](/features/templates#webstencils) ([#294](https://github.com/andrea-magni/MARS/issues/294))
- TailwindcssDemo: the password partial (not used by the pages) posted to `/app/users/{id}/password`, a path that does not exist; now `/users/{id}/password`. ([#295](https://github.com/andrea-magni/MARS/issues/295))
- OpenAPI: the format of `TDate` followed only the default serialization options: with `DefaultApp.JSON.TDateAsDate=false` the server wrote dates and times but its document said `format: date`; now the document of an application follows its `JSON.TDateAsDate`. [OpenAPI](/features/openapi) ([#299](https://github.com/andrea-magni/MARS/issues/299))
- YAML: the writers ignored the serialization options of the application: dates were always local times with the offset (whatever `JSON.DateIsUTC` said), a zero date was `1899-12-30T...`, `TDate` followed only the global `TDateAsDate` and the `JSON.SkipEmpty*` options had no effect; an empty array member was written as `(empty)`. Now YAML uses the options of the request, as JSON does (no new `YAML.*` parameters). [Serialization ▸ YAML](/features/serialization#yaml) ([#304](https://github.com/andrea-magni/MARS/issues/304))

**Upgrade notes**

- **`[PermitAll]` on a resource** ([#307](https://github.com/andrea-magni/MARS/issues/307)): in a `[PermitAll]` resource (or group of routes) the methods with `[RolesAllowed]` now check the roles: a valid token without one of them gets `403` (it passed before). `[Authenticated]` and `[DenyAll]` already worked. This is the fix of a security issue; check the resources with `[PermitAll]` on the class if some clients relied on it. A `[PermitAll]` on a method is unchanged.
- **`TDate` in JSON**: servers write `TDate` fields and results as `"2026-10-19"`. Clients built with MARS 2.0.2 or earlier read them as midnight UTC converted to local time (west of Greenwich, the day before): update them, or set `JSON.TDateAsDate=false` on the server until then. Clients that compare the text of dates, and OpenAPI clients generated from the server, see `format: date` now.
- **Dates in YAML** ([#304](https://github.com/andrea-magni/MARS/issues/304)): YAML follows `DateIsUTC` as JSON does. Where it is `True` (set in code or with `JSON.DateIsUTC=true`, or by default on machines at UTC+0) dates in YAML are UTC (`...Z`) instead of local times with the offset; set `JSON.DateIsUTC=false` to keep local times. A zero date is now omitted (`ZeroDateAsEmpty`) and empty array members are left out instead of `(empty)`.

## 2.0.2 {#v2-0-2}

**16 October 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.2.0.2) · [changes since 2.0.1](https://github.com/andrea-magni/MARS/compare/v.2.0.1...v.2.0.2)

**New**
- OpenAPI: request headers for the documentation only, the ones the code reads by itself or a middleware checks (i.e. an API key): `[MetaHeader('X-Api-Key', 'description', True)]` on a method or a resource, `MetaHeader(...)` on a route or a group of routes, the `OpenAPI.Header.<name>` parameter for every operation (of the engine or of an application). The templates have commented examples. [OpenAPI ▸ Request headers](/features/openapi#request-headers) ([#286](https://github.com/andrea-magni/MARS/issues/286))
- OpenAPI: `[HeaderParam]`, `[QueryParam]` and `[CookieParam]` on fields and properties of a resource (injected for every method) are parameters of all its operations; a parameter of the method with the same name wins. [OpenAPI ▸ Request headers](/features/openapi#request-headers) ([#285](https://github.com/andrea-magni/MARS/issues/285))
- DockerDemo: the template server in a Docker container, its Linux64 daemon in foreground in an Ubuntu 24.04 image, with `Dockerfile`, `docker-compose.yml` and `.dockerignore`. [Demos ▸ DockerDemo](/demos/#dockerdemo) ([#283](https://github.com/andrea-magni/MARS/issues/283))

**Fixed**
- Setup: the installation failed with RAD Studio 13.0 (`Unit 'System.Net.HttpSse' not found` in the `MARSClient.Core` package): the server-sent events of MARS rely on what RAD Studio 13.1 added (`THTTPEventSource` in the client, `TWebResponseStream.BeginEventsStream` in WebBroker). With 13.0 MARS installs and works, without `TMARSClientResourceSSE`; the server unit of the events stops the build with a message. [Server-Sent Events](/features/sse) ([#288](https://github.com/andrea-magni/MARS/issues/288))
- Documentation site: no icon in the browser tab, the favicon link lacked the `/MARS/` base. ([#287](https://github.com/andrea-magni/MARS/issues/287))

## 2.0.1 {#v2-0-1}

**14 October 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.2.0.1) · [changes since 2.0.0](https://github.com/andrea-magni/MARS/compare/v.2.0.0...v.2.0.1)

**New**
- Templates and demos: a **Stoplight** button next to **OpenAPI** in the VCL and FMX server forms, opening the Stoplight Elements page of the application (`<application>/docs`, now registered by every demo too). [OpenAPI ▸ Stoplight Elements](/features/openapi#stoplight-elements)
- `[MetaResult]` (`MARS.Metadata.Attributes`) and `MetaResult` of routes: the shape of a result whose type does not tell it, i.e. the rows of a dataset, in the OpenAPI document; the data demos use it for their customers. [OpenAPI ▸ Datasets and the shape of a result](/features/openapi#datasets-and-the-shape-of-a-result) ([#276](https://github.com/andrea-magni/MARS/issues/276))

**Changed**
- OpenAPI: the schemas describe the JSON on the wire, not the Delphi classes. Datasets are their rows (`application/json`) or their native format, not the properties of `TFDQuery` and the like; the members of a class that are not data (events, interfaces, pointers, class references) are left out, components are objects without properties; the token has the shape its writer gives it. The FireDAC demo went from 216 schemas (FireDAC, DB, RTL types) to 5. [OpenAPI](/features/openapi#datasets-and-the-shape-of-a-result) ([#276](https://github.com/andrea-magni/MARS/issues/276))

**Upgrade notes**

- **OpenAPI documents** ([#276](https://github.com/andrea-magni/MARS/issues/276)): the documents of servers returning datasets, components or the token change: those schemas described the Delphi objects and were not usable by clients; regenerate the clients made from them. Add `[MetaResult]` to document the rows of a dataset.
- **Packages** ([#278](https://github.com/andrea-magni/MARS/issues/278)): the MARS.Utils package has a new unit, `MARS.Utils.FloatText`: rebuild the packages (the setup does it).
- **Floats in JSON** ([#278](https://github.com/andrea-magni/MARS/issues/278)): values that need more than 15 significant digits are written with all of them (`0.1 + 0.2` is `0.30000000000000004`, not `0.3`); tests or clients that compare the JSON text of such values see the exact value now.
- **Linux64 Apache modules** ([#282](https://github.com/andrea-magni/MARS/issues/282)): projects created from the templates before this version need `-z undefs` in the linker options of their Linux64 configuration (Project Options > Building > Delphi Compiler > Linking > *Options passed to the LD linker*).

**Fixed**
- Datasets as JSON: the fields with a time zone offset (`ftTimeStampOffset`: SQL Server `datetimeoffset`, `timestamptz` with some providers) were left out of the JSON of records; now they are ISO 8601 strings with their own offset (`"2026-07-15T09:30:15.123+03:00"`), and `JSONArrayToDataSet` reads them back with it. [Writing datasets](/features/data-access#writing-datasets) ([#280](https://github.com/andrea-magni/MARS/issues/280))
- UniDAC: `InTransaction` did not roll back on Firebird and InterBase: the commands, queries and stored procedures created with a transaction kept the `AutoCommit` of UniDAC and committed each statement on its own; now the commit is left to the transaction, as in `TMARSIBDAC` (without a transaction they still commit after the execution). [UniDAC](/features/unidac) ([#279](https://github.com/andrea-magni/MARS/issues/279))
- JSON: floating point numbers lost precision, written with 15 significant digits (`1.2345678901234567` as `1.23456789012346`) and read by the RTL, not correctly rounded; on Win32 the values below 1E-307 were written as invalid JSON. Now `Double`, `Single` and float fields of datasets (records, objects, arrays, variants, datasets) are written with the shortest text that reads back to the same value, a `Single` with its own digits, and read as the nearest `Double`; a `Currency` is read from its text. Most values keep their text (`0.1`, `3.0`); those that need more digits get them (`0.30000000000000004`). `MARS.Utils.FloatText` (in the MARS.Utils package). [Serialization ▸ Floating point numbers](/features/serialization#floating-point-numbers) ([#278](https://github.com/andrea-magni/MARS/issues/278))
- OpenAPI: with `[Consumes]` on the resource class, every method got a request body, also the ones without a body (i.e. `GET`), with media types and no schema; now only the methods with a body parameter, form parameters, `[MetaRequestBody]` or their own `[Consumes]`. [OpenAPI](/features/openapi) ([#277](https://github.com/andrea-magni/MARS/issues/277))
- Templates and demos: the Linux64 Apache modules did not link with Delphi 13 (`undefined symbol: apr_table_get`, the linker gets `--no-undefined` while the `apr_*` and `ap_*` functions come from Apache when it loads the module); their Linux64 configuration now has `-z undefs` in the linker options. Add it to Apache module projects created before. [Deployment ▸ ISAPI, Apache, FastCGI](/guide/deployment#isapi-apache-fastcgi) ([#282](https://github.com/andrea-magni/MARS/issues/282))
- WebStencilsDemo: the Linux64 projects did not compile, an unused `CodeSiteLogging` (Windows only) in the uses of `Server.Resources.HelloWorld`. ([#281](https://github.com/andrea-magni/MARS/issues/281))
- Demos (FMX server forms of ErrorObjects, HtmxDemo, OTPDemo, SSEDemo, TokenRenew, WebStencilsDemo): the OpenAPI button raised "available on Microsoft Windows only" on Windows, a swapped `{$IFNDEF MSWINDOWS}`.

## 2.0.0 {#v2-0-0}

**13 October 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.2.0.0) · [changes since 1.9.2](https://github.com/andrea-magni/MARS/compare/v.1.9.2...v.2.0.0)

**New**
- MARSgen, a command line tool (`Utils\Source\MARSgen`, `MARSgen.exe`): Delphi types (records, or classes with `--classes`) from OpenAPI 3.0/3.1 documents and JSON samples; MARS servers from OpenAPI documents (`--server`: generated base classes, your subclasses never written again), also as a new project from the MARSCmd templates (`--project`); imports again keeping your changes (`MARSgen update`); the conformance of a running server to its document (`MARSgen compare`); the same commands from a window (`MARSgen_VCL.exe`, [#260](https://github.com/andrea-magni/MARS/issues/260)); typed clients (`--client`: `Client.<Api>`, a class with a method per operation on top of the MARS client, [#265](https://github.com/andrea-magni/MARS/issues/265)); a part of a document (`--tags`, `--operations`, `--schemas`: the types they use only) and a preview of the code in the window ([#267](https://github.com/andrea-magni/MARS/issues/267)); the types as datasets (`--datasets`: `Data.<Api>`, their field definitions as MARS reads and writes the JSON of datasets, [#268](https://github.com/andrea-magni/MARS/issues/268)); servers as routes (`--routes`: `Server.Routes.<Name>`, projects from `MARSTemplateRoutes`, [#271](https://github.com/andrea-magni/MARS/issues/271)); an MCP server for AI agents (`MARSgen mcp`, [#273](https://github.com/andrea-magni/MARS/issues/273)). [From OpenAPI: MARSgen](/guide/marsgen) ([#234](https://github.com/andrea-magni/MARS/issues/234))
- MCP on stdio: `TMCPStdioServer` (`MARS.MCP.Stdio`) serves the tools, resources and prompts of an object to a client that starts the process (Claude Code, Claude Desktop), without HTTP. [MCP](/features/mcp#a-local-server-on-stdio) ([#272](https://github.com/andrea-magni/MARS/issues/272))
- Routes: a typed body without a result, `PostBody<TBody>`, `PutBody<TBody>`, `PatchBody<TBody>` and `MapBody<TBody>`, as a resource procedure with a `[BodyParam]`. [Routes](/server/routes#methods-and-handlers) ([#269](https://github.com/andrea-magni/MARS/issues/269))
- Routes: `BodyRequired(False)`, an optional typed body in the OpenAPI document (it is required by default, as before). [Routes](/server/routes#openapi) ([#270](https://github.com/andrea-magni/MARS/issues/270))
- Stored procedures: `OpenStoredProc` (a result set, returned as a dataset), `ExecStoredProc` (output parameters, rows affected) and `CreateStoredProc` in `TMARSFireDAC`, `TMARSUniDAC`, `TMARSMyDAC` and `TMARSIBDAC`, with the input parameters named after the request injected as for queries; output parameters are no longer filled by the injection. [Stored procedures](/features/firedac#stored-procedures) ([#65](https://github.com/andrea-magni/MARS/issues/65))
- Rate limiting: the `RateLimit.Requests` and `RateLimit.Window` engine parameters limit the requests of each client (token bucket, by IP or by a header of a trusted proxy), before any routing; `429` with `Retry-After` over the limit, `RateLimit-*` headers on every response. `TMARSRateLimiter` (`MARS.Utils.RateLimiter`) for other limits in middlewares. [Engine ▸ Rate limiting](/server/engine#rate-limiting) ([#119](https://github.com/andrea-magni/MARS/issues/119))
- API documentation with [Stoplight Elements](https://stoplight.io/open-source/elements): `TOpenAPIElementsResource` (`MARS.OpenAPI.Elements`) serves the page on the OpenAPI document of the application; the templates have it at `<application>/docs`, next to Swagger UI. [OpenAPI ▸ Stoplight Elements](/features/openapi#stoplight-elements) ([#147](https://github.com/andrea-magni/MARS/issues/147))
- `[Authenticated]`: a valid token, whatever its roles (with `[RolesAllowed]` the roles decide); also `Authenticated` for routes and groups, and on MCP tools. The OpenAPI document states it as a security requirement without scopes. [Authorization](/features/authorization) ([#253](https://github.com/andrea-magni/MARS/issues/253))
- A `[BodyParam]` of a dataset type (`TFDMemTable`, `TClientDataSet`, `TVirtualTable`...) reads a plain JSON array of objects (`application/json`), its fields from the data; a `TArray<T>` of datasets an object with one array per dataset. [Plain JSON into a dataset](/features/data-access#plain-json-into-a-dataset) ([#258](https://github.com/andrea-magni/MARS/issues/258))
- `JSONArrayToDataSet` (`MARS.Data.Utils`): a plain JSON array of objects into any `TDataSet` (`TFDMemTable`, `TVirtualTable`, `TClientDataSet`): keys to fields by name, nested objects flattened (`address.city`), ISO dates, nulls; the fields created from the data when the dataset has none (`JSONArrayToFieldDefs`); options to replace the content, match the case, reject unknown keys, keep nested arrays as JSON. [Plain JSON into a dataset](/features/data-access#plain-json-into-a-dataset) ([#241](https://github.com/andrea-magni/MARS/issues/241))
- `TObjectList<T>` members of classes are read from JSON arrays (they were written, not read): a list created by the constructor is filled in place, a `nil` one gets a new list owning its objects. [Serialization](/features/serialization#direct-conversion-helpers) ([#256](https://github.com/andrea-magni/MARS/issues/256))
- Raw JSON fields in records and objects: a `TJSONRawString` field holds any JSON value as text, a `TJSONValue` field a copy of it; both are written as JSON. Before, the first was written as a string and the second as the properties of the Delphi object. [Raw JSON fields](/features/serialization#raw-json-fields) ([#243](https://github.com/andrea-magni/MARS/issues/243))
- `Produces.Default` application parameter: the media types of the endpoints without `[Produces]`, as an implicit `[Produces]` for negotiation, `/metadata` and OpenAPI (i.e. `application/json` to make strings and numbers JSON too). [A default for the application](/server/content-negotiation#a-default-for-the-application-produces-default) ([#233](https://github.com/andrea-magni/MARS/issues/233))
- `[JSONDateIsUTC]` / `[JSONDateIsUTC(False)]` on a resource or a method: its dates (records, objects, datasets) as UTC or as local times, whatever `JSON.DateIsUTC` says. [Serialization](/features/serialization) ([#111](https://github.com/andrea-magni/MARS/issues/111))
- `JSON.ZeroDateAsEmpty` (`ZeroDateAsEmpty` of the serialization options): `False` writes a zero date (1899-12-30) as a date instead of `""`, "no date" (the default, as before). [Serialization](/features/serialization) ([#161](https://github.com/andrea-magni/MARS/issues/161))
- `COM.Initialize` engine parameter (Windows): COM initialized for each request in the thread that serves it, and uninitialized after it, for COM based components (ADO, OLE DB providers such as UniDAC or SDAC with SQL Server, MSXML) without `CoInitialize` in every method. [Engine parameters](/reference/parameters#engine-parameters) ([#117](https://github.com/andrea-magni/MARS/issues/117))
- Agent Skills (plugin 1.5.0): MARSgen (a new project from an OpenAPI document in `mars-new-project`, `references/marsgen.md` in `mars-development`), `[Authenticated]`, the strict conversion of parameters, the JSON of datasets and plain JSON into dataset parameters; stored procedures, the rate limit, the client forms and asynchronous calls, Stoplight Elements, `MARSgen mcp`.

**Changed**
- Datasets as JSON (`DataSetToJSONArray`, `RecordToJSONObject`: the `application/json` writer of datasets, the MCP data tools): a null field is `null` instead of `""`, `0`, `false` or a 1899 date, and a field named with dots is a nested object (`address.city`: `{"address": {"city": …}}`) instead of being left out; `ARootPath` writes the fields under it. [Writing datasets](/features/data-access#writing-datasets) ([#257](https://github.com/andrea-magni/MARS/issues/257))
- `/metadata` declares `[Produces(application/json)]`, its only format ([#233](https://github.com/andrea-magni/MARS/issues/233)).
- Path, query, header, cookie and form parameters: a value that is not of the type of the parameter (`abc` for an `Int64`, `maybe` for a `Boolean`) is a `400 Bad Request` naming the parameter, instead of becoming 0, `False` or the first value; enumerations are converted by name; an empty value of a `[Required]` parameter is a `400` too. [Parameters from the text of the request](/server/error-handling#parameters-from-the-text-of-the-request) ([#249](https://github.com/andrea-magni/MARS/issues/249))
- Methods without `[Produces]`, requested with no `Accept` or `*/*`: strings and numbers are `text/plain; charset=utf-8` and arrays JSON on every platform, whether `MARS.YAML.ReadersAndWriters` is registered or not; the response Content-Type is never `*/*`. [Without Produces](/server/content-negotiation#without-produces) ([#232](https://github.com/andrea-magni/MARS/issues/232))

**Upgrade notes**

Coming from 1.9.2, these changes can reach your server or its clients:

- **Parameters** ([#249](https://github.com/andrea-magni/MARS/issues/249)): a path, query, header, cookie or form value that is not of the type of its parameter (`abc` for an `Integer`, `yes` for a `Boolean`, an unknown name for an enumeration) is a `400` naming the parameter, instead of reaching the method as `0`, `False` or the first value; so is an empty value of a `[Required]` parameter that is not a string. Clients must send valid values; to keep accepting anything, declare the parameter as `string` and convert it in the method.
- **Strings and numbers without `[Produces]`** ([#232](https://github.com/andrea-magni/MARS/issues/232)): with no `Accept` or `*/*` they are `text/plain` on every platform. Without the YAML writer (Linux, 64-bit macOS, a server that does not register it) they were JSON, wrapped as `{"result": 42}`; with it (the templates on Windows) the body is the same, the `Content-Type` is `text/plain` instead of `*/*`, and arrays of numbers or booleans, which came out empty (`[]`), are JSON. For JSON scalars, declare `[Produces(TMediaType.APPLICATION_JSON)]`, or set `Produces.Default=application/json` for the application ([#233](https://github.com/andrea-magni/MARS/issues/233)).
- **Records and arrays as text** ([#231](https://github.com/andrea-magni/MARS/issues/231)): their `(Field: value)` text is only `text/plain`; for another media type that no writer produces for them (a `[Produces('text/csv')]`, a client asking `text/html`) the request gets `406` instead of that text with the requested `Content-Type`.
- **Raw JSON fields** ([#243](https://github.com/andrea-magni/MARS/issues/243)): a `TJSONRawString` field is written as the JSON it contains, not as a JSON string; a `TJSONValue` field as its value, not as `{"Owned": true, …}`. Reading gives a `TJSONValue` field a copy owned by its object: free it in the destructor.
- **`TObjectList<T>` members** ([#256](https://github.com/andrea-magni/MARS/issues/256)): a JSON array for one was ignored; now it fills the list, or creates one when the member is `nil`. An object with such a member must free it in its destructor, as any member it owns. A list created by your constructor is emptied first (default items are lost when the JSON has the array) and receives new objects: create it owning them (`TObjectList<T>.Create(True)`, the default), or they leak.
- **Datasets as JSON** ([#257](https://github.com/andrea-magni/MARS/issues/257)): a null field is `null`, not `""`, `0`, `false` or a 1899 date: clients must handle `null`. Fields named with dots become nested objects: alias them without dots (i.e. in the SQL), or rename them in the `AFieldAccept` of `DataSetToJSONArray`, to keep the flat names.
- **Dataset parameters** ([#258](https://github.com/andrea-magni/MARS/issues/258)): a `[BodyParam]` of a dataset type now reads a plain JSON array from `application/json`; the native formats are read as before, by the media type in `[Consumes]`. The reader is chosen by `[Consumes]`, not by the `Content-Type` of the request: a `TArray<TFDMemTable>` (or `TArray<TMemDataSet>`) parameter without `[Consumes]` in a server with an integration in its uses keeps the native reader, so declare `[Consumes(TMediaType.APPLICATION_JSON)]` to accept plain JSON there.
- **Native dataset bodies** ([#259](https://github.com/andrea-magni/MARS/issues/259)): a missing or malformed body for a `TArray<TFDMemTable>`/`TArray<TMemDataSet>` parameter is a `400`; a method that relied on receiving an empty array for an empty body gets the `400` instead.
- **Unknown paths** ([#250](https://github.com/andrea-magni/MARS/issues/250)): a URL outside the path of the engine, or matching no application, is a `404` (`text/plain`) instead of `500`.
- **OpenAPI** ([#252](https://github.com/andrea-magni/MARS/issues/252), [#253](https://github.com/andrea-magni/MARS/issues/253), [#255](https://github.com/andrea-magni/MARS/issues/255)): the document of the server is now right where it was wrong: required parameters and bodies, `[PermitAll]` (public alone, any valid token with roles on the endpoint), procedures without content, `TJSONValue` and `TStream`. Clients generated from it may change accordingly.
- **Dates of datasets as JSON** ([#274](https://github.com/andrea-magni/MARS/issues/274)): the date and time fields follow the `DateIsUTC` of the request (the `JSON.DateIsUTC` parameter, `[JSONDateIsUTC]`), as records and objects did; before, they always used the default options. Nothing changes unless you set `JSON.DateIsUTC` to a value other than the default of the machine.
- **`TMARSClientResourceFormUrlEncoded`** ([#98](https://github.com/andrea-magni/MARS/issues/98)): the `TMARSParameters` given to `POST`, `PUT`, `POSTAsync` or to the `FormUrlEncoded` property are copied: the resource keeps its own object. Before, it kept yours and freed it (and leaked its own): free your parameters now, as any object you create.
- **Your ignition**: nothing to change; the readers of plain JSON for datasets are in `MARS.Data.MessageBodyWriters`, already in the uses of the templates.

**Fixed**
- JSON booleans (`ReadBoolValue`, arrays of strings, MCP tool arguments) are read by their value: a `TJSONBool` that is not a `TJSONTrue` (i.e. `TJSONBool.Create(True)` with some versions of the RTL) was `false`. ([#127](https://github.com/andrea-magni/MARS/issues/127))
- MARSCmd (and MARSgen `--project`): a template with its name in a folder (`bin\MARSTemplateClient\...`) stopped the new project half way ("The specified path was not found"), and a destination with the name of the template in its path was renamed too; now the folders are renamed and created as needed, the empty ones of the template removed, and only the names inside the destination change. [Getting started](/guide/getting-started) ([#52](https://github.com/andrea-magni/MARS/issues/52))
- Servers: a request-target in absolute-form (`GET http://host:port/rest/... HTTP/1.1`, which servers must accept) reached no resource: the scheme and the authority ended up in the path (Indy and WebBroker), or the DCS router answered `404`. Now it is the same request as its origin-form (`TMARSURL.OriginForm`); the DCS server passes every request to the engine, which answers `404` to a path outside its own. ([#30](https://github.com/andrea-magni/MARS/issues/30))
- Client, forms (`TMARSClientResourceFormUrlEncoded`, `application/x-www-form-urlencoded`): the Indy client sent no body, with `POST` or `PUT`, and the Net and Http clients none with `PUT`; now every client sends the form, its names and values URL encoded (UTF-8). [Resources](/client/resources) ([#275](https://github.com/andrea-magni/MARS/issues/275))
- Client, asynchronous calls (`GETAsync`, `POSTAsync`...): with the Indy client the copy of the call shared the IOHandler (the socket) of the client, so the next calls failed ("Not Connected", socket errors); now an IOHandler set by you (i.e. SSL) is cloned with its options and events, the one Indy creates is not shared ([#27](https://github.com/andrea-magni/MARS/issues/27)). `TMARSClientResourceFormUrlEncoded` shared its parameters with the copy, which freed them (Access Violation at the next call); `TMARSClientResourceJSON` shared its response with the copy and leaked the previous one at every call. [Resources](/client/resources#asynchronous-calls) ([#98](https://github.com/andrea-magni/MARS/issues/98))
- OpenAPI: a member left out of the JSON with `[JSONName('')]` (and no `[YAMLName('')]`) was a property named `""` of its schema, and the document leaked memory up to Delphi 12; now it is not in the schema. Dictionaries and lists of pairs write an empty key as `""` with every Delphi version, without leaks. [OpenAPI](/features/openapi) ([#149](https://github.com/andrea-magni/MARS/issues/149))
- Datasets as JSON (`DataSetToJSONArray`, `RecordToJSONObject`): the date and time fields ignored the options given (`DateIsUTC`, also from the `JSON.DateIsUTC` parameter) and used the default ones. [Writing datasets](/features/data-access#writing-datasets) ([#274](https://github.com/andrea-magni/MARS/issues/274))
- Dates as JSON and YAML (datasets, records, objects): a local time that does not exist, in the gap of the change to daylight saving time (a `date` field at midnight where it starts at midnight: Chile, Paraguay, Cuba...), raised `ELocalTimeInvalid`; now it takes the offset before the change (`MARSDateToISO8601` of `MARS.Core.Utils`). ([#171](https://github.com/andrea-magni/MARS/issues/171))
- OpenAPI as YAML (`Accept: application/x-yaml`): an Access Violation (`500`) when an endpoint has security requirements (`[RolesAllowed]`, `[Authenticated]`); the requirements are written as in JSON, scopes included, and an empty list of scopes stays `[]`. [OpenAPI](/features/openapi) ([#261](https://github.com/andrea-magni/MARS/issues/261))
- OpenAPI as YAML: the `properties` of the schemas were the Delphi list that holds them (`Capacity`, `Count`, `PList`...); now the schemas of the fields, in their order, as in JSON. [OpenAPI](/features/openapi) ([#262](https://github.com/andrea-magni/MARS/issues/262))
- YAML: strings that look like numbers, booleans or null (the status codes of the OpenAPI responses, `'8080'` of the server variables, `'true'`) were written plain and read back as numbers or booleans; now they are quoted (also the keys of dictionaries), the other strings stay plain. `Neslib.Yaml` (vendored) writes quoted scalars without the `!` tag. [OpenAPI](/features/openapi) ([#264](https://github.com/andrea-magni/MARS/issues/264))
- The readers of the native dataset formats (`application/json-firedac`, `-unidac`, `-mydac`, `-ibdac`): a missing body, or one that is not JSON, reached the method as an empty array; JSON that is not an object, or datasets in another format, gave `500`. All of them are `400` now, and FireDAC frees the datasets already read when one fails. [Reading datasets](/features/data-access#reading-datasets) ([#259](https://github.com/andrea-magni/MARS/issues/259))
- OpenAPI: `TJSONValue`, `TJSONObject`, `TJSONArray` and `TStream` fields and results were described as objects with the properties of their Delphi classes (`Null`, `Owned`...); now as any JSON value, an object, an array, a string [OpenAPI](/features/openapi) ([#255](https://github.com/andrea-magni/MARS/issues/255)).
- OpenAPI: `[Required]` parameters and path parameters were not `required` (`[OAPIRequired]` overwrote them), a `[Required]` body was not either, a `[PermitAll]` method had a security requirement with a `PermitAll` scope (alone it is public; with roles on the endpoint, any valid token: a requirement without scopes), and procedures had a `*/*` content [OpenAPI](/features/openapi) ([#252](https://github.com/andrea-magni/MARS/issues/252)).
- `OpenAPI.info.*` parameters that look like a number, a boolean or a date in an `.ini` file (`OpenAPI.info.version=1.0`) made `/openapi` fail with `500` (`Invalid class typecast`); the parameters read from `.ini` files keep their text, `ByNameAsText` returns it. [Values from .ini files are typed](/reference/parameters#values-from-ini-files-are-typed) ([#251](https://github.com/andrea-magni/MARS/issues/251))
- A URL outside the path of the engine, or matching no application (`/nothing`), was answered `500` (`text/html` under Indy) instead of the `404` of the exception raised by the engine, which nothing turned into a response ([#250](https://github.com/andrea-magni/MARS/issues/250)).
- With `MARS.YAML.ReadersAndWriters` registered, primitive results without `[Produces]` were written by the YAML writer with `Content-Type: */*`, and arrays of numbers or booleans came out empty (`[]`); YAML arrays of numbers and booleans are now written ([#232](https://github.com/andrea-magni/MARS/issues/232)).
- `TPrimitiveTypesWriter`: records and arrays were written as `(Field: value)` text under any media type, i.e. labelled `application/json` (they now take that form only as `text/plain`, otherwise the JSON writers or `406`); its Content-Type was the first `[Produces]` instead of the negotiated one (i.e. `text/plain` for `Accept: text/html` on a method producing both) ([#231](https://github.com/andrea-magni/MARS/issues/231)).
- `IMARSApplication.AddResource` ignored a `[Path]` declared on an ancestor class (the resource registry already read it), so a resource inheriting its declarations from a base class could not be added. [Attributes in a base class](/server/resources#attributes-in-a-base-class) ([#235](https://github.com/andrea-magni/MARS/issues/235))
- Neslib.Yaml (bundled): parsing an invalid YAML document leaked the nodes already parsed; a local patch, recorded in `ThirdParty/README.md` ([#242](https://github.com/andrea-magni/MARS/issues/242)).

## 1.9.2 {#v1-9-2}

**10 October 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.1.9.2) · [changes since 1.9.1](https://github.com/andrea-magni/MARS/compare/v.1.9.1...v.1.9.2)

**Changed**
- YAML depends on the new `MARS_YAML` define (`MARS.inc`), set where Neslib.Yaml has libyaml: Windows, Android, iOS, 32-bit macOS. The `{$IFNDEF LINUX}` guards of the OpenAPI units, templates and demos became `{$IFDEF MARS_YAML}`, and `MARS.YAML.ReadersAndWriters` compiles empty elsewhere. [YAML](/features/serialization#yaml) ([#229](https://github.com/andrea-magni/MARS/issues/229))
- A request that accepts only media types no writer produces for the result gets `406 Not Acceptable`, listing the available ones, instead of `500` ("MessageBodyWriter not found"); `500` remains when no writer can produce the result at all. `TMARSMessageBodyRegistry.GetWritableMediaTypes`. [When no writer matches](/server/content-negotiation#when-no-writer-matches) ([#230](https://github.com/andrea-magni/MARS/issues/230))

**Fixed**
- macOS 64-bit (OSX64, OSXARM64): a server with `MARS.OpenAPI.v3.InjectionService` did not compile (E1054 in `Neslib.LibYaml`); the OpenAPI document is served as JSON there ([#229](https://github.com/andrea-magni/MARS/issues/229)).
- Documentation: the OpenAPI page gave `Accept: application/yaml` for YAML; MARS matches `application/x-yaml`.

## 1.9.1 {#v1-9-1}

**9 October 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.1.9.1) · [changes since 1.9.0](https://github.com/andrea-magni/MARS/compare/v.1.9.0...v.1.9.1)

**New**
- [Data Access](/features/data-access): the model shared by the data access integrations, now four. [FireDACDemo](/demos/#firedacdemo), [UniDACDemo](/demos/#unidacdemo), [MyDACDemo](/demos/#mydacdemo), [IBDACDemo](/demos/#ibdacdemo): the same customers application (server, FMX client, tests) with each library.
  - Devart [MyDAC](/features/mydac) (MySQL, MariaDB): `MARS.Data.MyDAC.*`, `MARS.MyDAC` package, `MARS_MYDAC` define ([#213](https://github.com/andrea-magni/MARS/issues/213));
  - Devart [IBDAC](/features/ibdac) (InterBase, Firebird): `MARS.Data.IBDAC.*`, `MARS.IBDAC` package, `MARS_IBDAC` define ([#215](https://github.com/andrea-magni/MARS/issues/215));
  - [client components](/client/devart) for UniDAC, MyDAC and IBDAC: `TMARSUniDACResource`, `TMARSMyDACResource`, `TMARSIBDACResource` and the `…DataSetResource` ones, `MARSClient.<Library>` packages ([#220](https://github.com/andrea-magni/MARS/issues/220));
  - `[UniDACConnection]`, `[MyDACConnection]`, `[IBDACConnection]`: aliases of `ConnectionAttribute` for units that use more than one integration; `TMARSUniDAC.ExecuteSQL` returns the affected rows and `TMARSUniDAC.AfterCreateConnection`, as the others.
- MARSCmd [from the command line](/guide/installation#from-the-command-line): `MARScmd.exe <ProjectName> [--template] [--dest]`, installed next to `MARScmd_VCL.exe` ([#227](https://github.com/andrea-magni/MARS/issues/227)).
- Agent Skills (plugin 1.4.1): Devart integrations (`references/devart.md`, MCP database tools), MARSCmd from the command line.

**Changed**
- MARSTemplateRoutes: a new project gets `<Name>ProjectGroup`, like the other templates, instead of `<Name>RoutesProjectGroup` ([#228](https://github.com/andrea-magni/MARS/issues/228)).
- The setup builds the UniDAC packages when UniDAC is installed: its check never found the package.

**Fixed**
- `TMARSFDDatasetResource`: POST (applying the deltas of the client) always failed with "Duplicates not allowed" ([#218](https://github.com/andrea-magni/MARS/issues/218)).
- IBDAC: statements executed without a transaction were rolled back when the connection closed ([#217](https://github.com/andrea-magni/MARS/issues/217)).
- UniDAC: connection definitions made of items produced a broken connect string (items with spaces, i.e. `Provider Name`); a missing definition injected nil; a macro without a value raised an error; the reader returned closed datasets ([#219](https://github.com/andrea-magni/MARS/issues/219)).
- UniDAC: the Delphi 13 package did not compile (F1054) ([#214](https://github.com/andrea-magni/MARS/issues/214)).
- `MARS.Tests`: `[QueryParam]` arguments did not receive the query string of the test request ([#216](https://github.com/andrea-magni/MARS/issues/216)).
- Templates and demos: the commented `AfterCreateConnection` example did not compile ([#226](https://github.com/andrea-magni/MARS/issues/226)).
- Documentation: the FireDAC media types were wrong (`application/json-firedac`, `application/xml-firedac`); the FireDAC client page described members that do not exist; two broken links.

## 1.9.0 {#v1-9-0}

**8 October 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.1.9.0) · [changes since 1.8.1](https://github.com/andrea-magni/MARS/compare/v.1.8.1...v.1.9.0)

**New**
- [Route-based endpoints](/server/routes) (preview, `MARS.Core.Routes`), in addition to resource classes: `R.Get<TResult>('people/{id:int}', function (const C: TMARSRouteContext): TResult ...)`. [RoutesDemo](/demos/#routesdemo)
  - groups, path constraints (`int`, `guid`, `alpha`), typed body and result, roles, `Produces`/`Consumes`, injection (`C.Inject<T>`), 405 with `Allow`;
  - modules registered with `MARSRoutes` and added with `IMARSApplication.AddRoutes`, or defined with `MARSRoutesOf(App)`;
  - in the OpenAPI document and in `/metadata`, with `Summary`, `Description`, `Hidden` and declared `QueryParam<T>`/`HeaderParam<T>`/`CookieParam<T>`/`FormParam<T>`;
  - middlewares (`Use`) on routes, groups and applications, named (`SkipMiddleware`, `C.MiddlewareName`) or class-based (`TMARSMiddleware`); with `Middlewares.Resources=true` the application middlewares wrap the resource methods too;
  - the endpoint tree of the VCL server forms lists the routes.
- MARSCmd template `MARSTemplateRoutes`: a new project with its endpoints defined as routes. [MARSTemplateRoutes](/demos/#marstemplateroutes)
- Indy server: pluggable SSL IOHandler (`SSLIOHandlerFactory`, `DefaultSSLIOHandlerFactory`), i.e. one with OpenSSL 3, any `TIdServerIOHandlerSSLBase` descendant. [Another SSL IOHandler for Indy](/server/engine#another-ssl-iohandler-for-indy)
- Cookies: `SameSite` (`TMARSCookieSameSite`, `IMARSResponse.SetCookie` overload with HttpOnly and SameSite) on every host; `JWT.CookieSameSite` for the token cookie. [The token cookie](/features/authentication#the-token-cookie)
- Linux daemon: `--foreground` (or `-f`) runs the server in the current process with logs on standard output, for systemd (`Type=simple`) and Docker. [Deployment](/guide/deployment#linux-with-systemd)
- Documentation: [Deployment](/guide/deployment) guide (Windows service, systemd, Docker, reverse proxy, HTTPS, IIS/Apache/FastCGI), [Why MARS?](/guide/why-mars), [FAQ](/guide/faq); `llms.txt` and `llms-full.txt` for AI tools, sitemap.

**Changed**
- The token cookie is `SameSite=Lax` by default (`JWT.CookieSameSite`; `Unspecified` restores the previous header, `None` serves front ends on other sites).
- A parameter marked `[Required]` missing from the request gives `400 Bad Request` instead of 500. [Attributes](/server/attributes#required)
- Attributes on a resource class (`Encoding`, `JSONP`, `Produces`, `Connection`, `NoLog`, report, template and Razor attributes) also apply when declared on an ancestor class, as `RolesAllowed` and the JSON options already did. Readers, writers, injection services and loggers read them from the activation attribute lists, ready for endpoints not backed by an RTTI method.

**Fixed**
- dmustache: `MARS.dmustache` did not compile (`MARS.Core.Exceptions` used twice).
- ISAPI, Apache and FastCGI hosts: the token cookie was not `HttpOnly`, and its expiration was written in local time labelled GMT (shifted by the time zone offset).
- DCS server: logging out kept the token cookie for a day (`Max-Age=86400`) instead of deleting it.
- Templates and demos: the test projects did not compile without TestInsight (missing `DUnitX.Loggers.Xml.NUnit`), and their tests failed on the `IsSecure` request property (`MARS.Tests` mock).
- Linux daemon: the log file only held its last line.
- `/metadata` (`TMetadataResource`) answered 500 (invalid class typecast) since 1.6.4.
- Documentation: the footer stated the wrong license (MARS is released under the Mozilla Public License 2.0).

## 1.8.1 {#v1-8-1}

**7 October 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.1.8.1) · [changes since 1.8.0](https://github.com/andrea-magni/MARS/compare/v.1.8.0...v.1.8.1)

**New**
- Client logging: `OnLog`, `RegisterLogger`, `LogOptions` (content, masking), ready-made sinks, server-sent events streams. [Client logging](/client/logging)
- Server JSON log: custom entries with structured data (`Log<T>`), `JSONLogging.BuiltInEntries` ([#211](https://github.com/andrea-magni/MARS/pull/211)). [Custom entries](/features/logging#custom-entries-with-structured-data)
- Shared configuration files: `[Include]` section in `.ini` files; `.ini` parameter names are case insensitive. [Shared configuration](/reference/parameters#shared-configuration-include)
- OpenAPI: `[MetaRequestBody]` documents a body read by the method itself (the token resource uses it). [OpenAPI](/features/openapi)
- DCS server: HTTPS without a reverse proxy (`PortSSL`, `DCS.SSL.CertFile`, `DCS.SSL.KeyFile`); `IMARSRequest.IsSecure`. [HTTPS](/server/engine#https)
- Indy server: `Indy.KeepAlive` parameter, enabled in `MARSTemplate`. [Engine parameters](/reference/parameters#engine-parameters)
- Templates: one `Server.ini` shared by all the server flavors; `MARSTemplateDCS` aligned with `MARSTemplate`, Windows service and Linux daemon on DCS. [MARSTemplate](/demos/#marstemplate)
- MARSCmd: choice of the template (`MARSTemplate`, `MARSTemplateDCS`); new projects in `Documents\MARS Projects`. [MARSCmd](/guide/installation#bootstrap-a-new-project-with-marscmd)
- Delphi-Mocks is a git submodule (`ThirdParty/Delphi-Mocks`).

**Fixed**
- DCS server: 404 on every request, content stream leak, query string, cookies not `HttpOnly`, static files downloaded as attachments, JSON request bodies not received.
- OpenAPI: request body of methods without `[Consumes]` ([#212](https://github.com/andrea-magni/MARS/issues/212)).
- Setup: the uninstaller deleted the user projects in the `Demos` folder.
- MCP: OAuth metadata used `http://` for a server reached in HTTPS without a proxy.

## 1.8.0 {#v1-8-0}

**5 October 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.1.8.0) · [changes since 1.7.1](https://github.com/andrea-magni/MARS/compare/v.1.7.1...v.1.8.0)

**New**
- JWT key rotation: `JWT.KeyId`, `JWT.PreviousSecret.<kid>`, custom key providers ([#82](https://github.com/andrea-magni/MARS/issues/82)). [Key rotation](/features/authentication#key-rotation)
- MCP Apps: interactive HTML views for MCP tools (`[MCPToolUI]`, `[MCPAppResource]`). [MCP Apps](/features/mcp#mcp-apps-interactive-uis) · [MCPServer demo](/demos/#mcpserver)
- MCP: optional tool parameters with `[MCPDefault]`. [MCP](/features/mcp)
- JSON serialization options from the configuration file (`JSON.*` parameters). [From the configuration file](/features/serialization#from-the-configuration-file)
- `JSON.EscapeNonASCII` parameter ([#208](https://github.com/andrea-magni/MARS/issues/208)). [Non-ASCII characters](/features/serialization#non-ascii-characters)
- TMS Smart Setup: `tms install andreamagni.mars`. [Installation](/guide/installation#tms-smart-setup)
- delphi-jose-jwt v4 as a git submodule.

**Security**
- JOSE backend: HS256 only (tokens asking for other algorithms were accepted).
- `TFileSystemResource`: 8.3 short names bypassed the `[Exclude]`/`[Include]` masks ([#210](https://github.com/andrea-magni/MARS/issues/210)).

**Fixed**
- `MARS.DCS` package search path ([#209](https://github.com/andrea-magni/MARS/issues/209)); design-time package build; JOSE folder of the `MARSTemplateDCS` projects.

**Changed**
- Delphi 10.4 Sydney is the minimum supported version.

## 1.7.1 {#v1-7-1}

**25 September 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.1.7.1) · [changes since 1.7.0](https://github.com/andrea-magni/MARS/compare/v.1.7.0...v.1.7.1)

**New**
- Delphi 13.2 support.

**Fixed**
- Large arrays of records sent by Win32 clients exhausted memory ([#205](https://github.com/andrea-magni/MARS/issues/205)).
- Large arrays of records read by the server built the whole JSON tree ([#206](https://github.com/andrea-magni/MARS/issues/206)).
- Applications not using JWT required `JWT.Secret` ([#207](https://github.com/andrea-magni/MARS/issues/207)). [Authentication](/features/authentication)

## 1.7.0 {#v1-7-0}

**17 September 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.1.7.0) · [changes since 1.6.4](https://github.com/andrea-magni/MARS/compare/v.1.6.4...v.1.7.0)

**New**
- MCP server support: tools, resources, prompts, FireDAC tools, per-tool roles, OAuth 2.1 authorization server. [MCP servers](/features/mcp) · [MCPServer demo](/demos/#mcpserver)
- Agent Skills for Claude Code and other AI coding agents. [AI Agent Skills](/guide/agent-skills)
- This documentation site.
- `QUERY` HTTP verb, server and client side ([#191](https://github.com/andrea-magni/MARS/issues/191)). [HTTP verbs](/server/resources#http-verbs)
- `TFileSystemResource`: `HEAD` requests, `[DotSegments]` ([#204](https://github.com/andrea-magni/MARS/issues/204)), `[DirectoryListing]`. [Path safety](/features/templates#path-safety)
- OpenAPI: more of the specification through attributes. [Enriching the spec](/features/openapi#enriching-the-spec)
- `TMARSReqRespLoggerJSON`: JSON log files for Grafana/Loki. [File logging for Grafana](/features/logging#file-logging-for-grafana-json)
- Tailwind CSS demo. [Tutorial](/demos/tailwindcss-tutorial)

**Security**
- Path traversal in `TFileSystemResource` ([#195](https://github.com/andrea-magni/MARS/issues/195)).
- New projects get their own JWT secret ([#201](https://github.com/andrea-magni/MARS/issues/201), [#202](https://github.com/andrea-magni/MARS/issues/202)).
- In-memory logger always on once its unit was included ([#197](https://github.com/andrea-magni/MARS/issues/197)).

**Fixed**
- Repeated query parameters ([#196](https://github.com/andrea-magni/MARS/issues/196)), directory listing ([#198](https://github.com/andrea-magni/MARS/issues/198)), JSON to record/object ([#199](https://github.com/andrea-magni/MARS/issues/199), [#200](https://github.com/andrea-magni/MARS/issues/200)), MCP OAuth behind a proxy ([#203](https://github.com/andrea-magni/MARS/issues/203)).
- A malformed request body answers 400 instead of 500; wildcard routing; tokens and JWT decoding.

## 1.6.4 {#v1-6-4}

**5 June 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v.1.6.4) · [changes since 1.6.3](https://github.com/andrea-magni/MARS/compare/v1.6.3...v.1.6.4)

**New**
- `TMARSHttpClient`: client component with server-sent events support. [Client components](/client/components) · [Server-Sent Events](/client/resources#server-sent-events)
- WebStencils integration. [WebStencils](/features/templates#webstencils)
- Demos: [SSEDemo](/demos/#ssedemo), [WebStencilsDemo](/demos/#webstencilsdemo), [HtmxDemo](/demos/#htmxdemo).
- JSON: `TList<TPair<string,T>>` serialization; `TMARSJSONSerializationOptions` reworked. [JSON serialization](/features/serialization)
- Tests for parameters, JWT and claims.

## 1.6.3 {#v1-6-3}

**15 April 2026** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v1.6.3) · [changes since 1.6.2](https://github.com/andrea-magni/MARS/compare/v1.6.2...v1.6.3)

**New**
- `Access-Control-Allow-Private-Network` CORS header ([#179](https://github.com/andrea-magni/MARS/pull/179)). [CORS](/server/engine#cors)
- `IMessageBodyStreamProvider`: large responses streamed without loading them in memory. [Content negotiation](/server/content-negotiation)
- `[Headers]`, `[Cookies]`, `[QueryParams]`, `[PathParams]` collection binders. [Collection binders](/server/attributes#collection-binders)
- Demos: [OTPDemo](/demos/#otpdemo), [TokenRenew](/demos/#tokenrenew).

**Fixed**
- Linux fixes.

## 1.6.2 {#v1-6-2}

**22 October 2025** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v1.6.2) · [changes since 1.6.1](https://github.com/andrea-magni/MARS/compare/v1.6.1...v1.6.2)

- Setup packages cleanup ([#172](https://github.com/andrea-magni/MARS/pull/172)); README, installation and contributing documents revised ([#173](https://github.com/andrea-magni/MARS/pull/173)–[#178](https://github.com/andrea-magni/MARS/pull/178)).

## 1.6.1 {#v1-6-1}

**30 September 2025** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v1.6.1) · [changes since 1.6.0](https://github.com/andrea-magni/MARS/compare/v1.6.0...v1.6.1)

- Setup compatible with Delphi 10.2 ([#172](https://github.com/andrea-magni/MARS/pull/172)).

## 1.6.0 {#v1-6-0}

**11 September 2025** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v1.6.0) · [changes since 1.5.9](https://github.com/andrea-magni/MARS/compare/v1.5.9...v1.6.0)

**New**
- Delphi 13 Florence support ([#170](https://github.com/andrea-magni/MARS/pull/170)).
- `MARSTemplateServerFCGI`: FastCGI server for nginx in `MARSTemplate`. [MARSTemplate](/demos/#marstemplate)

**Fixed**
- Date serialization options were ignored ([#169](https://github.com/andrea-magni/MARS/pull/169)).

## 1.5.9b {#v1-5-9b}

**1 August 2025** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v1.5.9b) · [changes since 1.5.9](https://github.com/andrea-magni/MARS/compare/v1.5.9...v1.5.9b)

**New**
- `PATCH` HTTP verb ([#168](https://github.com/andrea-magni/MARS/pull/168)). [HTTP verbs](/server/resources#http-verbs)
- Error objects: structured error bodies, server and client side. [Error handling](/server/error-handling) · [ErrorObjects demo](/demos/#errorobjects)

**Fixed**
- Custom headers of the Indy client.

## 1.5.9 {#v1-5-9}

**27 June 2025** · [GitHub release](https://github.com/andrea-magni/MARS/releases/tag/v1.5.9) · [changes since 1.5](https://github.com/andrea-magni/MARS/compare/v1.5...v1.5.9)

**New**
- `IMARSEngine` and `IMARSApplication` interfaces throughout MARS. [Engine](/server/engine)
- More JSON serialization options, with more granularity. [Serialization options](/features/serialization#serialization-options)
- `AfterContextCleanup` hooks, by attribute and through `TMARSActivation`. [Request lifecycle](/server/request-lifecycle)
- Setup (installer) ([#166](https://github.com/andrea-magni/MARS/pull/166)). [Installation](/guide/installation)

**Fixed**
- Delphi version detection ([#142](https://github.com/andrea-magni/MARS/pull/142)), `TryISO8601ToDate` on Delphi XE7 and earlier ([#145](https://github.com/andrea-magni/MARS/pull/145)), [#141](https://github.com/andrea-magni/MARS/issues/141) and others ([#146](https://github.com/andrea-magni/MARS/pull/146)), resource `ConstructorFunc` not called ([#156](https://github.com/andrea-magni/MARS/pull/156)).

## Older releases

See the [GitHub releases](https://github.com/andrea-magni/MARS/releases?page=2).
