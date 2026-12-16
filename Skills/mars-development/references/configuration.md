# Configuration in MARS

Configuration is a name/value store: `TMARSParameters` (`MARS.Utils.Parameters`), available at engine level (`Engine.Parameters`) and application level (`Application.Parameters`).

## Loading from ini

`Server.Ignition.pas` calls:

```pascal
FEngine.Parameters.LoadFromIniFile; // MARS.Utils.Parameters.IniFile
```

- File: same path/name as the executable with `.ini` extension, overridable with the command-line switch `-configFileName <file>`.
- Shared configuration: an `[Include]` section lists files loaded before the current one (`Base=..\BaseConfiguration.ini`; paths relative to the including file; nested includes allowed, cycles and missing included files raise `EMARSParametersIniFileException`). The including file wins; `[Include]` is not a parameters section.
- Environment variables: a value can be `${NAME}` or `${NAME:-default}` (`DefaultApp.JWT.Secret=${JWT_SECRET}`, `Port=${PORT:-8080}`), also inside a longer value; `$${` is a literal `${`. A value whose variable is not set and has no default is ignored (as if commented). Values come from the process environment, then from a `.env` file (dotenv format: `NAME=value`, `#` comments, optional `export`, quotes) in the folder of the ini file; keep `.env` out of git. `${file:PATH}` is the content of a file (Docker/Kubernetes secrets: `DefaultApp.JWT.Secret=${file:/run/secrets/jwt_secret}`), trimmed at the end; relative paths start from the folder of the ini file; a missing file counts as not set (`${file:PATH:-default}` works); an unreadable one raises an error.
- Names read from ini files are case insensitive (`jwt.secret` = `JWT.Secret`); names read from JSON stay case sensitive.
- Section: the engine name — `[DefaultEngine]` unless a custom name was passed to `TMARSEngine.Create`.
- Application-scoped values use the application *name* as prefix inside the same section: `DefaultApp.JWT.Secret=...` targets the application registered as `'DefaultApp'`.

## Engine parameters (defaults from TMARSEngine.Create)

| Parameter | Default | Notes |
|---|---|---|
| `Port` | 8080 | HTTP port |
| `PortSSL` | 0 | 0 = disabled |
| `ThreadPoolSize` | 75 | Indy thread pool |
| `MaxRequestSize` | 31457280 (30 MB) | largest request body in bytes, Indy and DCS servers only; 0 = no limit. A larger request is refused before its body is read (Indy: 413, or the connection closed for a chunked body; DCS: 400), before routing, authentication and the rate limit. Raise it for larger uploads. NOT applied by ISAPI/Apache/FastCGI hosts: there the web server's limit counts (IIS `maxAllowedContentLength`, Apache `LimitRequestBody`, nginx `client_max_body_size`) |
| `BasePath` | `/rest` | engine URL prefix |
| `CORS.Enabled` | false | plus `CORS.Origin`, `CORS.Methods`, `CORS.Headers` |
| `Compression.Enabled` | false | used by the template's gzip `AfterInvoke` handler |
| `Indy.SSL.RootCertFile` / `CertFile` / `KeyFile` / `Version` / `Mode` | localhost.* | standalone Indy SSL |
| `OpenAPI.info.*` | — | title, description, version, contact.*, license.* for the OpenAPI document |
| `OpenAPI.openapi` | 3.0.2 | OpenAPI document version; `3.2.0` or later also documents `[QUERY]` endpoints |
| `FireDAC.<DefName>.<Param>` | — | connection definitions (see `firedac.md`) |
| `UniDAC.<DefName>.<Item>`, `MyDAC.<DefName>.<Item>`, `IBDAC.<DefName>.<Item>`, `SDAC.<DefName>.<Item>` (or `.ConnectString`) | — | Devart connection definitions (see `devart.md`) |

## Application parameters (prefix `<AppName>.` in the ini)

| Parameter | Notes |
|---|---|
| `JWT.Secret` | signing secret — always set your own (MARSCmd generates one); missing/default: DEBUG builds use a random per-process secret, RELEASE builds raise unless `JWT.AllowDefaultSecret=true` |
| `JWT.KeyId` | optional id of `JWT.Secret`, written as `kid` in new tokens (key rotation) |
| `JWT.PreviousSecret.<kid>`, `JWT.PreviousSecret` | retired keys, verification only (with that `kid` / without `kid`) |
| `JWT.Algorithm` | `HS256` (default, `JWT.Secret`) or asymmetric: `RS256`, `PS256`, `ES256` |
| `JWT.PrivateKey`, `JWT.PublicKey` | with an asymmetric algorithm: PEM file (relative to the exe folder) or PEM text in one line (`\n`); the private key signs (issuer only), the public key verifies; `JWT.PreviousPublicKey[.<kid>]` for retired keys |
| `JWT.Issuer` | default `MARS-Curiosity` |
| `JWT.Duration` | days; alternatives `JWT.Duration.InSeconds`, `JWT.Duration.InMinutes` |
| `JWT.CookieEnabled`, `JWT.CookieName`, `JWT.CookieDomain`, `JWT.CookiePath`, `JWT.CookieSecure`, `JWT.CookieSameSite` | cookie-based token transport (HttpOnly; SameSite `Lax` by default, `Strict`, `None` = also Secure, `Unspecified`) |
| `RateLimit.Requests`, `RateLimit.Window`, `RateLimit.ClientIPHeader` | Engine: requests per client per window (token bucket, 0 = off), checked before routing; 429 + `Retry-After` over the limit, `RateLimit-*` headers; the header with the client address only behind a trusted proxy (of several addresses the last one counts, the one the proxy wrote). `TMARSRateLimiter` (`MARS.Utils.RateLimiter`) for limits per route/user in a middleware |
| `JSON.SkipEmptyValues`, `JSON.SkipEmptyStrings`, `JSON.SkipEmptyNumbers`, `JSON.SkipEmptyBooleans`, `JSON.SkipEmptyObjects`, `JSON.SkipEmptyArrays`, `JSON.SkipNullValues`, `JSON.DateIsUTC`, `JSON.ZeroDateAsEmpty`, `JSON.TDateAsDate`, `JSON.UseDisplayFormatForNumericFields` | JSON serialization options per application (responses and request readers); order: `DefaultMARSJSONSerializationOptions` < these parameters < resource attributes < method attributes (`[JSONSkipEmptyValues]`, `[JSONIncludeEmptyValues]`, `[JSONDateIsUTC]` / `[JSONDateIsUTC(False)]`). Floats are always written with the shortest text that reads back to the same value and read as the nearest Double: build JSON by hand with `DoubleToJSONNumber` / `JSONNumberToFloat` (`MARS.Core.JSON`), not `TJSONNumber.Create(Double)` / `AsDouble` (15 digits, not correctly rounded) |
| `Middlewares.Resources` | default `TMARSRouteTable.DefaultMiddlewaresOnResources` (`false`); `true` makes the application middlewares of routes (`MARSRoutesOf(App).Use`) wrap the resource methods too (see `routes.md`) |
| `JSON.EscapeNonASCII` | default `true` (characters above 127 sent as `\uXXXX` in JSON responses); `false` writes them as they are (Unicode response encodings only); code-level default `TJSONValueWriter.DefaultEscapeNonASCII` |
| `Produces.Default` | media types (comma separated) for the endpoints without `[Produces]` (method, resource class and ancestors, route and group): an implicit `[Produces]` for negotiation, `/metadata` and OpenAPI; a declared `[Produces]` wins. Unset: no Accept or `*/*` gives `text/plain` for strings and numbers, JSON for records, objects and arrays; `application/json` makes everything JSON (`{"result":42}`) |

## Reading parameters in code

```pascal
var LPort := FEngine.Parameters.ByName('Port').AsInteger;
var LFlag := FEngine.Parameters.ByName('Compression.Enabled').AsBoolean; // false if absent
// with default:
var LTitle := App.Parameters.ByName('OpenAPI.info.title', 'Untitled').AsString;
// enum by text:
var LIsolation := FEngine.Parameters.ByNameTextEnum<TFDTxIsolation>('...', TFDTxIsolation.xiUnspecified);
```

`Parameters['Name'] := Value` writes.

## Injecting parameters into resources

```pascal
type
  [Path('example')]
  TExampleResource = class
  protected
    [EngineParam('Port')] FPort: Integer;
    [ApplicationParam('JWT.Secret')] FSecret: string;
  end;
```

`[EngineParam('Name')]` reads from engine parameters, `[ApplicationParam('Name')]` from the current application's (no app-name prefix needed — it's implicit). Both also work on method parameters. Variants: `ConfigParam`, `ConfigSingleParam`, `EngineParamFunc`, `ApplicationParamFunc` (see `MARS.Core.Attributes`).
