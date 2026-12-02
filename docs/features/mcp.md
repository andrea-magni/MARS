# MCP Servers (AI Agents)

**Model Context Protocol (MCP)** is the open standard that lets AI agents (Claude, Claude Code, ChatGPT, Copilot and many others) discover and call tools exposed by a server. MARS ships first-class MCP support: derive a resource from `TMCPResource`, mark methods with `[MCPTool]`, and any MARS server becomes an MCP server that AI agents can connect to over the **Streamable HTTP** transport.

The units are `MARS.MCP.pas`, `MARS.MCP.Attributes.pas` and `MARS.MCP.Resource.pas`. A complete example is available in `Demos/MCPServer`.

## An MCP resource

```pascal
uses MARS.MCP.Resource, MARS.MCP.Attributes;

type
  TCalculationResult = record
    operation: string;
    a: Double;
    b: Double;
    value: Double;
  end;

  [Path('mcp')
  , MCPServerInfo('My MCP Server', '1.0.0'
    , 'Optional instructions the AI agent will read on connection.')
  ]
  TMyMCPResource = class(TMCPResource)
  public
    [MCPTool('say_hello', 'Returns a friendly greeting for the given name')]
    function SayHello(
      [MCPParam('name', 'Name of the person to greet')] const AName: string): string;

    [MCPTool('add_numbers', 'Adds two numbers and returns a structured result')]
    function AddNumbers(
      [MCPParam('a', 'First operand')] const A: Double;
      [MCPParam('b', 'Second operand')] const B: Double): TCalculationResult;
  end;

initialization
  MARSRegister([TMyMCPResource]);
```

That's all: the resource answers JSON-RPC 2.0 messages (`initialize`, `ping`, `tools/list`, `tools/call`) on POST, acknowledges notifications with `202 Accepted` and negotiates the MCP protocol version (`2025-06-18`, `2025-03-26`, `2024-11-05`). Clients of the 2026-07-28 revision, which has no handshake, are served too: see [Protocol versions](#protocol-versions).

With the default engine configuration the endpoint is:

```
http://localhost:8080/rest/default/mcp
```

## Tool discovery and JSON Schema

`tools/list` is generated automatically via RTTI:

- the **tool name** comes from `[MCPTool('name', 'description')]`, or the method name when omitted;
- each **parameter** becomes a property of the tool's `inputSchema`, with the name and description taken from `[MCPParam('name', 'description')]` (parameter name when omitted);
- parameters are **required**, unless marked `[MCPDefault('<JSON literal>')]`: the parameter is left out of `required`, the schema advertises the value as `default`, and a missing or `null` argument is bound to it. The literal is converted like any argument: `[MCPDefault('true')]`, `[MCPDefault('7')]`, `[MCPDefault('"value_date"')]`, `[MCPDefault('[]')]`;
- Delphi types map to JSON Schema: strings → `string`, integers → `integer`, floats → `number`, `Boolean` → `boolean`, enumerations → `string` with `enum` values, `TDateTime` → `string` with `format: date-time`, `TDate` → `string` with `format: date` (`"2026-10-19"`), dynamic arrays → `array`, records → `object` (fields included recursively).

## Tool results

The return value of the method becomes the tool result:

- a `string` is returned as a `text` content block;
- a **record** (or array, number, etc.) is serialized with the MARS [JSON serializer](/features/serialization) and returned both as `text` and — for records — as `structuredContent`;
- exceptions raised inside the tool method are reported as tool execution errors (`isError: true`), while protocol errors (unknown tool, missing or invalid arguments) map to standard JSON-RPC error codes.

## Connecting an AI agent

Any MCP-capable client can connect via Streamable HTTP. For example, with **Claude Code**:

```bash
claude mcp add --transport http my-delphi-server http://localhost:8080/rest/default/mcp
```

or in a `.mcp.json` / `claude_desktop_config.json`:

```json
{
  "mcpServers": {
    "my-delphi-server": {
      "type": "http",
      "url": "http://localhost:8080/rest/default/mcp"
    }
  }
}
```

You can verify conformance interactively with the official [MCP Inspector](https://github.com/modelcontextprotocol/inspector):

```bash
npx @modelcontextprotocol/inspector --cli http://localhost:8080/rest/default/mcp \
  --transport http --method tools/list
```

## A local server on stdio

The same tools can be served by a **local** process that the client starts itself, on stdio: no HTTP server, no port, no token (the process runs with the rights of the user that starts the client). A console program is enough:

```pascal
program MyTools;
{$APPTYPE CONSOLE}
uses
  MARS.MCP.Stdio, Tools.Main; // TMyTools: methods with [MCPTool], [MCPResource], [MCPPrompt]
begin
  TMCPStdioServer.Serve(TMyTools.Create, 'my-tools', '1.0.0');
end.
```

The JSON-RPC messages arrive on the standard input, one per line, and the answers leave on the standard output, one per line, in UTF-8: nothing else may be written there (use the standard error for logs). The tools, resources and prompts are the ones of an HTTP server, with the same attributes; `TMCPStdioServer.Create(ADispatcher)` takes a dispatcher of your own (i.e. a `TMCPDataDispatcher`), and `Run(AInput, AOutput)` works on streams, for tests.

```bash
claude mcp add my-tools -- C:\Tools\MyTools.exe
```

## Database tools with FireDAC

Derive from `TMCPDataResource` (unit `MARS.MCP.Data`) and your tools can return any `TDataSet` — typically a `TFDQuery` obtained through the injected [`TMARSFireDAC`](/features/firedac). Rows are serialized automatically into the tool result as `structuredContent: { rowCount, rows }` plus a text fallback:

```pascal
uses MARS.MCP.Data, MARS.Data.FireDAC, FireDAC.Comp.Client;

type
  [Path('mcpdb'), RolesAllowed('standard')]
  TMyDBMCPResource = class(TMCPDataResource)
  protected
    [Context] FD: TMARSFireDAC;
  public
    [MCPTool('find_employees', 'Finds employees whose name contains the given text')]
    function FindEmployees(
      [MCPParam('nameContains', 'Text to search for')] const AText: string): TFDQuery;
  end;

function TMyDBMCPResource.FindEmployees(const AText: string): TFDQuery;
begin
  Result := FD.Query(
    'select * from EMPLOYEES where upper(NAME) like upper(:TXT)'
  , nil, True
  , procedure (AQuery: TFDQuery)
    begin
      AQuery.ParamByName('TXT').AsString := '%' + AText + '%';
    end);
end;
```

Dataset results returned by `TMARSFireDAC.Query` are context-owned: MARS frees them at the end of the request, the MCP dispatcher never does.

Rows go through the same [serialization options](/features/serialization) as an HTTP dataset response: the dispatcher applies the attributes found on the resource class first, then those on the tool method, exactly like `TDataSetWriterJSON`. So date formats, field-name casing and the other serialization attributes you already use on REST endpoints behave identically when the same data is exposed as an MCP tool.

## Resources and prompts

Tools are what the *model* decides to call; MCP offers two more capabilities with a different controller:

- **Resources** — readable content identified by a URI, that the *client or user* attaches to the conversation (in Claude they appear in the attach menu). Perfect for content the agent should *know* rather than *fetch*: database schemas, configuration, records under discussion.
- **Prompts** — reusable, parameterized prompt templates the *user* picks from the client UI (slash-command style). The right place to encode how your tools are meant to be used.

Both map to annotated methods, exactly like tools:

```pascal
// static resource: listed in resources/list
[MCPResource('db://schema', 'schema', 'DDL of the database: read this to learn tables and columns', 'text/plain')]
function DbSchema: string;

// URI template: listed in resources/templates/list; {id} binds to the parameter
// (placeholders match the *exposed* parameter names — rename with [MCPParam])
[MCPResource('employees://{id}', 'employee', 'A single employee record by numeric id')]
function EmployeeResource([MCPParam('id', 'Employee id')] const AId: Integer): TFDQuery;

[MCPPrompt('salary_review', 'Guided salary review for an employee')]
function SalaryReviewPrompt(
  [MCPParam('employeeName', 'Employee to review')] const AName: string): string;
```

Serialization follows the return type: strings become `text/plain` text, records/arrays/`TJSONValue` become `application/json` text, `TStream` becomes a base64 `blob`, and on a `TMCPDataResource` a `TDataSet` result becomes its rows as JSON. The MIME type can be forced via the attribute, otherwise it is inferred. A prompt method returning a `string` produces a single user message; return a `TJSONArray` to provide a full `messages` array verbatim.

Authorization applies here too: `[RolesAllowed]`/`[DenyAll]` on resource or prompt methods hide them from the list requests, `resources/read` answers `Resource not found` (-32002) and `prompts/get` answers `Unknown prompt` for unauthorized callers.

The `initialize` response advertises the `resources` and `prompts` capabilities only when the class actually declares any. Client support varies: Claude (Desktop/Code) handles both, several other clients are tools-only — design your server so tools remain self-sufficient.

## MCP Apps (interactive UIs)

[MCP Apps](https://github.com/modelcontextprotocol/ext-apps) (extension `io.modelcontextprotocol/ui`) lets a tool come with an interactive HTML view that the host renders inline in the conversation, in a sandboxed iframe: charts, forms, dashboards. On the server side it takes two pieces, both plain attributes:

- a **UI resource**: a `ui://` resource whose method returns the HTML document of the view (MIME type `text/html;profile=mcp-app`);
- a **link** from the tool to that resource (`_meta.ui.resourceUri` in `tools/list`).

```pascal
const
  DASHBOARD_VIEW = 'ui://my-server/dashboard.html';

// the host renders the result of this tool with the view below
[MCPTool('server_dashboard', 'Shows an interactive dashboard about this server')
, MCPToolUI(DASHBOARD_VIEW)]
function ServerDashboard: TServerInfo;

// called by the view only (e.g. a Refresh button): hidden from the model
[MCPTool('dashboard_refresh', 'Refreshes the dashboard'), MCPToolUI(DASHBOARD_VIEW, 'app')]
function DashboardRefresh: TServerInfo;

// the view
[MCPAppResource(DASHBOARD_VIEW, 'dashboard_view', 'Interactive server dashboard')
, MCPAppCSP('https://api.example.com', 'https://cdn.jsdelivr.net')
, MCPAppBorder(True)]
function DashboardView: string;
```

How the pieces work together:

1. The host reads `tools/list`, sees `_meta.ui.resourceUri` and fetches the view with `resources/read`.
2. When the model calls the tool, the host shows the view and passes it the tool arguments and the result. The view uses `structuredContent`, so return a record or an object: MARS sends it both as `structuredContent` and as JSON text in `content`, the text being what the model and the hosts without MCP Apps support see.
3. The view can call tools of the same server (the host forwards a regular `tools/call`): with `MCPToolUI(uri, 'app')` a tool is reserved to the view and hosts hide it from the model.

| Attribute | Where | Effect |
| --- | --- | --- |
| `MCPToolUI(uri [, visibility])` | tool method | `_meta.ui.resourceUri` (plus the deprecated `_meta["ui/resourceUri"]`, as the reference SDK does). `visibility`: `'model,app'` (default), `'app'` or `'model'`. |
| `MCPAppResource(uri, [name,] description)` | method returning the HTML | a resource with MIME type `text/html;profile=mcp-app`; the URI must start with `ui://`. |
| `MCPAppCSP(connect [, resource, frame, baseUri])` | UI resource | `_meta.ui.csp`: comma separated origins the view may reach (fetch/XHR/WebSocket, scripts/styles/images/fonts, nested iframes, base URIs). Without it the host blocks every external origin. |
| `MCPAppBorder(Boolean)` | UI resource | `_meta.ui.prefersBorder`. |
| `MCPMeta('<JSON object>')` | any tool or resource | free-form `_meta`, merged with the attributes above, e.g. `MCPMeta('{"ui":{"permissions":{"clipboardWrite":{}}}}')` or a host-specific `"domain"`. |

The view talks to the host with JSON-RPC over `postMessage` (`ui/initialize`, then the `ui/notifications/tool-input` and `ui/notifications/tool-result` notifications, `tools/call` for interactions). It can use the [`@modelcontextprotocol/ext-apps`](https://www.npmjs.com/package/@modelcontextprotocol/ext-apps) SDK, or a few lines of plain JavaScript like the view of the [MCPServer demo](/demos/#mcpserver), which needs no external resource at all.

::: tip Testing
The ext-apps repository includes `basic-host`, a minimal MCP Apps host to try your views locally. It listens on ports 8080 and 8081, so move the MARS server to another port (e.g. `Port=8090`) and start the host with `SERVERS='["http://localhost:8090/rest/default/mcp"]'`. It runs in the browser: enable CORS on the MARS engine (`CORS.Enabled=True`, with `mcp-protocol-version` among the `CORS.Headers`).
:::

Since the server is stateless it does not look at the `io.modelcontextprotocol/ui` capability the client declares in `initialize`: UI metadata is always sent, hosts without MCP Apps support ignore it and use the text content.

## Authentication and authorization

`TMCPResource` descendants are ordinary MARS resources, so both levels of the standard [authorization](/features/authorization) system apply:

- **Endpoint level** — put `[RolesAllowed('standard')]` on the resource class: MARS answers `403` before any MCP message is processed unless the request carries a valid `Authorization: Bearer <JWT>` with that role. Issue tokens with a regular [token resource](/features/authentication) (`POST /rest/default/token`). Note that `[PermitAll]` alone does *not* require authentication — it allows any caller; `[Authenticated]` requires a valid token, whatever its roles (also on a tool).
- **Per-tool level** — put `[RolesAllowed('...')]` (or `[DenyAll]`) on individual tool methods: unauthorized tools are *hidden* from `tools/list` and `tools/call` answers as if they did not exist, so agents without the role never see them.

```pascal
[RolesAllowed('admin')]
[MCPTool('raise_salary', 'Raises the salary of an employee (admin only)')]
function RaiseSalary(const AId: Integer; const APercent: Double): TOperationResult;
```

Most MCP clients support Bearer tokens for remote servers: in Open WebUI set the token in the External Tools connection, with MCP Inspector pass `--header "Authorization: Bearer <token>"`, in a `.mcp.json` use the `headers` section.

## OAuth 2.1 (automatic onboarding for MCP clients)

Static tokens require copy-paste; consumer MCP clients (Claude, ChatGPT connectors) expect the [MCP authorization flow](https://modelcontextprotocol.io/specification/2025-06-18/basic/authorization) instead: automatic discovery, a browser login window, and token refresh. MARS ships a **self-contained OAuth 2.1 authorization server** in `MARS.MCP.OAuth`: authorization code + PKCE (S256, required: a request without `code_challenge` is refused), refresh token rotation, dynamic client registration (RFC 7591) and the RFC 8414/9728 metadata documents. The issued access token **is a regular MARS JWT**, so OAuth and statically issued tokens coexist on the same endpoint.

Three steps:

```pascal
// 1. an authorization server resource with your credential check
[Path('oauth')]
TMyOAuthServer = class(TMCPOAuthServer)
protected
  function Authenticate(const AUserName, APassword: string;
    out ARoles: TArray<string>): Boolean; override;
end;

// 2. mark the MCP resource: unauthenticated requests now answer
//    401 + WWW-Authenticate (resource_metadata) instead of an error
[Path('mcpdb'), MCPOAuth]
TMyDBMCPResource = class(TMCPDataResource) ...

// 3. serve the discovery documents (they live at the server root,
//    outside the engine's BasePath) from BeforeHandleRequest:
if TMCPOAuthMetadata.HandleWellKnownRequest(ARequest, AResponse
   , FEngine.BasePath + '/default/oauth') then
begin
  Result := False;
  Handled := True;
end;
```

The user experience on an OAuth-capable client: add the connector URL → a browser window opens on your login page → sign in → the client stores and refreshes tokens automatically. `Authenticate` decides the roles, so per-tool `[RolesAllowed]` filtering applies to OAuth users too.

The built-in login page carries a small *built with MARS-Curiosity* badge. To customize the page, either override `RenderAuthorizePage` or point `TMCPOAuthServer.SetAuthorizePageTemplateFile('...')` to an HTML file on disk: the file is read on each render (so it can be edited while the server runs) and falls back to the built-in page when missing. The template must contain a `<form method="post" action="authorize">` with `username`/`password` inputs and supports these placeholders: `{client_name}`, `{scope}`, `{scope_note}`, `{error}`, `{hidden_fields}` (required inside the form: the hidden inputs carrying the OAuth request parameters), `{mars_footer}` (the MARS badge). See `Demos/MCPServer/CustomAuthorizePage.html` for a complete example.

::: warning
Run behind HTTPS in production (a TLS-terminating reverse proxy or a tunnel like ngrok works fine: the public URLs of the OAuth metadata honor the `X-Forwarded-Proto`/`-Host`/`-Port` headers, so make sure the proxy sets them). Those headers, and `Host`, are chosen by the client: in production set `TMCPOAuthMetadata.PublicBaseURL` (for example `'https://mcp.example.com'`) and the metadata use it whatever the request says. If the server has more public names, assign `TMCPOAuthMetadata.IsTrustedProxy` instead: the `X-Forwarded-*` headers count only when it returns `True` for the address of the connection. The proxy must set those headers, replacing what the client sent (`proxy_set_header` in nginx), not add to them: MARS reads the first value of the list. Client/code/refresh-token storage is in-memory by default — call `TMCPOAuthServer.SetPersistenceFile('...')` at startup so registered clients and refresh tokens survive restarts (the file stores refresh tokens in cleartext: protect it), or override the `Store*`/`Consume*` virtual methods for a custom store.

Two limits keep the store from growing and a login from lasting forever:

- **Refresh tokens**: a refresh gives a new refresh token that expires when the first one would have, `GetRefreshTokenDuration` (30 days) after the login. Then the user signs in again and `Authenticate` decides the roles again: a user you disabled, or whose roles you changed, keeps the old ones for 30 days at most. Override `GetRefreshTokenDuration` for a shorter time.
- **Registered clients**: anyone can call `/register`, so `TMCPOAuthServer.MaxClients` (1000 by default, `0` for no limit) caps how many are kept. At the limit the registrations older than a day that never got a token are dropped; if there is still no room, `/register` answers `429`. Put the [rate limit](/server/engine#rate-limiting) of the engine in front of it too.
:::

## Protocol versions

MARS serves both generations of the protocol on the same endpoint (a "dual-era" server, in the words of the specification):

| | Legacy | Modern |
| --- | --- | --- |
| Revisions | `2025-06-18`, `2025-03-26`, `2024-11-05` | `2026-07-28` |
| How a client starts | `initialize`, then `notifications/initialized` | no handshake: any request, or `server/discover` first |
| Protocol version | negotiated by `initialize` | declared by every request in `params._meta` (`io.modelcontextprotocol/protocolVersion`) |
| Results | as they were | `resultType` in every result, `ttlMs` and `cacheScope` in the lists and in `resources/read`, the server in `_meta` |

The request decides: one whose `params._meta` declares `2026-07-28` (or a `server/discover`) is served as modern, anything else as legacy. Nothing changes for the clients that use `initialize`, and nothing has to be configured.

For modern requests the server follows the 2026-07-28 rules:

- `server/discover` answers the supported versions, the capabilities and the instructions of `[MCPServerInfo]`.
- A version the server does not know is refused with `-32022` (Unsupported protocol version) and the list of the supported ones.
- `initialize` and `ping` do not exist; a resource that is not found is an invalid parameter (`-32602` instead of `-32002`).
- Over HTTP the request must mirror its body in the headers: `MCP-Protocol-Version`, `Mcp-Method` and, for `tools/call`, `resources/read` and `prompts/get`, `Mcp-Name`. A missing or different header is refused with `400` and `-32020` (Header mismatch).
- HTTP status: `400` for an unsupported version or a header mismatch, `404` for an unknown method (legacy requests keep getting `200` with the JSON-RPC error in the body).

`ttlMs` tells a client how long it may keep a list before asking again. The default is `0` (always ask) with `cacheScope` `private`, because what a client sees may depend on its token. Override `GetCacheTTLMs` and `GetCacheScope` in a dispatcher of yours ([`GetDispatcherClass`](#notes-and-current-scope)) when the lists do not change:

```pascal
type
  TMyDispatcher = class(TMCPDispatcher)
  protected
    function GetCacheTTLMs(const AMethod: string): Integer; override;
  end;

function TMyDispatcher.GetCacheTTLMs(const AMethod: string): Integer;
begin
  Result := 5 * 60 * 1000; // five minutes
end;
```

Not implemented, of the modern revision: `subscriptions/listen` (change notifications), multi round-trip requests (a tool asking the client for input) and the tasks extension.

## Notes and current scope

- Transports: Streamable HTTP (`TMCPResource`) and stdio (`TMCPStdioServer`).
- The implementation is **stateless**: no `Mcp-Session-Id` is issued, `GET`/`DELETE` answer `405` (allowed by the specification for servers that do not offer server-initiated streams). Every JSON-RPC request is answered with a single `application/json` response. This is also what the 2026-07-28 revision asks of every server (no sessions, no `GET` stream).
- Advertised capabilities cover **tools**, **resources** and **prompts** (the latter two only when the resource class declares any); subscriptions and `listChanged` notifications are not offered (they require server-initiated streams). Additional protocol methods can be added by overriding `TMCPDispatcher.DispatchRequest`.
- When exposing the server beyond localhost, follow the MCP security guidance: validate the `Origin` header (e.g. in the engine's `BeforeHandleRequest`), bind to localhost when possible and require authentication.
