---
description: "Run a MARS-Curiosity REST server built with Delphi in Docker: the Linux64 daemon as the main process of the container, the Dockerfile, docker-compose.yml and .dockerignore of the templates, configuration and secrets from environment variables and secret files, reverse proxy and HTTPS, databases, logs, health checks, troubleshooting."
---

# Docker

A MARS server runs in a Linux container as its **Linux64 daemon in the foreground**: the daemon is the main process of the container, writes its log lines on the standard output and stops cleanly on `docker stop`. You build the daemon on Windows with RAD Studio, and Docker runs it wherever it is installed: a Linux server, Docker Desktop on Windows or macOS, a Kubernetes cluster.

![From the Delphi project to the running container: docker-build.bat builds the Linux64 daemon into bin, docker build makes an Ubuntu image with it, docker run starts it in the foreground](/docker-build-run.svg)

The projects that [MARSCmd](/guide/installation#bootstrap-a-new-project-with-marscmd) creates from `MARSTemplate`, `MARSTemplateDCS` and `MARSTemplateRoutes` are ready for it: next to the Delphi projects they have a `Dockerfile`, a `docker-compose.yml`, a `.dockerignore` and `docker-build.bat`. The [DockerDemo](/demos/#dockerdemo) is a project made this way.

## What you need

| Where | What |
| --- | --- |
| Windows (to build) | RAD Studio with the **Linux64** platform and a Linux SDK added with the SDK Manager (Ubuntu, i.e. `ubuntu24.04.sdk` for RAD Studio 13). No PAServer and no Linux machine: the SDK is enough to compile and link. |
| The Docker host (to run) | Docker Engine on Linux, or Docker Desktop on Windows or macOS. Docker Compose for `docker compose`. |

The two can be the same machine (Docker Desktop on the Windows machine where you develop), or the build output can travel to a server: the image needs only a few files (see [The build context](#the-build-context)).

## Quick start

1. Create the project (or use one you have, see [Projects created before](#projects-created-before)):

   ```bash
   MARScmd MyServer --template MARSTemplate --dest C:\Projects\MyServer
   ```

2. Build the Linux64 daemon, on Windows, in the folder of the project:

   ```bat
   docker-build.bat
   ```

3. Where Docker runs, in the same folder (or a copy of it):

   ```bash
   docker compose up -d --build
   curl http://localhost:8080/rest/default/helloworld
   docker compose logs -f
   ```

4. Stop it:

   ```bash
   docker compose down
   ```

With `MARSTemplateDCS` the daemon is `MyServerServerDCSDaemon` (Delphi Cross Socket instead of Indy); everything else is the same.

## The files of a project

### `docker-build.bat`

It builds `...ServerDaemon.dproj` for **Linux64** in **Release** into `bin`, from the command line, and copies Swagger UI to `bin\www`:

- it finds RAD Studio by itself (RAD Studio 13, 12, 11 or 10.4, the newest first) and calls its `rsvars.bat`, or uses the environment of the RAD Studio Command Prompt if you start it from there;
- it reads `MARSDIR` (the MARS folder the project refers to) from the IDE settings when the environment does not have it, as the command line does not know the IDE variables;
- it builds with `msbuild ... /p:Config=Release /p:Platform=Linux64`;
- it copies `www\swagger-ui-3.52.5-dist` of the MARS folder to `bin\www`: on Linux the daemon serves Swagger UI from `www` next to the executable (`RootFolder('{bin}www')` in `Server.Resources.OpenAPI.pas`), while on Windows it uses the folder of MARS.

The IDE does the same build: select the daemon project, platform Linux64, configuration Release, *Build*; copy Swagger UI yourself in that case.

### `Dockerfile`

```dockerfile
# Close to the Linux SDK the binary is built with (RAD Studio 13: Ubuntu 24.04).
# The binary is x86-64: on ARM hosts (Apple Silicon) Docker runs it through emulation.
FROM --platform=linux/amd64 ubuntu:24.04

# The daemon needs only libc, libz and the like, already in the base image.
# OpenSSL only if the server terminates HTTPS itself:
# RUN apt-get update \
#  && apt-get install -y --no-install-recommends libssl3 ca-certificates \
#  && rm -rf /var/lib/apt/lists/*

WORKDIR /app
COPY bin/MyServerServerDaemon bin/MyServerServerDaemon.ini bin/Server.ini /app/
RUN chmod +x /app/MyServerServerDaemon
# Swagger UI (<application>/www/), served from bin/www on Linux
COPY bin/www /app/www

# not as root
RUN useradd --system --no-create-home mars && chown -R mars /app
USER mars

EXPOSE 8080
# in foreground: the main process of the container, logs on stdout, SIGTERM (docker stop) stops it
CMD ["./MyServerServerDaemon", "--foreground"]
```

What each part is for:

| Line | Why |
| --- | --- |
| `FROM --platform=linux/amd64 ubuntu:24.04` | Delphi builds x86-64 Linux binaries against the libraries of the SDK; a base image with the same distribution and version gives the same `libc`. The Delphi 13 daemons need only `libc`, `libm`, `libgcc_s` and `libz`, all in the base image. The platform is fixed so that an ARM host pulls the amd64 image. |
| `chmod +x` | The executable bit is lost when the binary comes from Windows. |
| `COPY bin/www /app/www` | Swagger UI, see above. Leave it out (and the folder) if you do not want it in production. |
| `useradd ... USER mars` | The server does not run as root: a flaw in it cannot touch the rest of the container. Port 8080 needs no privilege. |
| `EXPOSE 8080` | Documentation of the port; `-p` or `ports:` publishes it. |
| `CMD [..., "--foreground"]` | The *exec* form (a JSON array) runs the daemon as process 1 of the container, so it receives the `SIGTERM` of `docker stop`. In the *shell* form (`CMD ./MyServer --foreground`) a shell is process 1 and does not pass the signal on: Docker waits 10 seconds and then kills the server. `--foreground` (or `-f`) keeps the daemon in the process of the container, see [The daemon in a container](#the-daemon-in-a-container). |

### `.dockerignore`

```text
# the image needs only the Linux64 daemon, its ini files and Swagger UI
*
!bin/MyServerServerDaemon
!bin/MyServerServerDaemon.ini
!bin/Server.ini
!bin/www
```

Everything is excluded but the files the `Dockerfile` copies. The build context stays small (the folder of a project holds Windows builds, `.dcu` files, `__history`), and files that must not end up in an image, such as a `bin\.env` with development secrets, are left out by construction.

### `docker-compose.yml`

```yaml
services:
  mars:
    build: .
    # an x86-64 binary: on Apple Silicon it runs through emulation (Rosetta)
    platform: linux/amd64
    ports:
      - "8080:8080"
    restart: unless-stopped
    # Secrets out of the image: DefaultApp.JWT.Secret=${JWT_SECRET} in bin/Server.ini, and the
    # variable from here (compose reads it from the shell or from a .env file next to this one,
    # not in git; i.e. JWT_SECRET=$(openssl rand -hex 32))
    # environment:
    #   - JWT_SECRET
    # or a Server.ini of yours, with DefaultApp.JWT.Secret set, replaces the one of the image
    # volumes:
    #   - ./config/Server.ini:/app/Server.ini:ro
```

`restart: unless-stopped` starts the container again after a crash and after a reboot of the host, unless you stopped it. The commented lines are the two ways to give it the secrets, see [Configuration and secrets](#configuration-and-secrets).

### The build context

The image needs these files, and only these, in the folder where `docker build` runs:

```text
MyServer/
├── Dockerfile
├── docker-compose.yml
├── .dockerignore
└── bin/
    ├── MyServerServerDaemon        the Linux64 binary
    ├── MyServerServerDaemon.ini    the settings of the daemon ([Include] of Server.ini)
    ├── Server.ini                  the settings shared by all the flavors
    └── www/                        Swagger UI
```

Copy them to the Docker host if it is another machine (`scp`, a shared folder, a CI artifact), or build there from a clone of your repository after the Linux64 build. The `.dcu` and Windows files are not needed.

### Projects created before

Projects created with an older MARSCmd have no Docker files. Copy the four files from the template the project was made from (`Demos\MARSTemplate`, `Demos\MARSTemplateDCS` or `Demos\MARSTemplateRoutes`) and replace the name of the template (`MARSTemplate`) with the name of the project in their contents.

## The daemon in a container

`MARS.Linux.Daemon` (Indy) and `MARS.Linux.Daemon.DCS` (Delphi Cross Socket) host the engine of `Server.Ignition` in `TMARSDaemon`. The same executable works in two modes:

| | `--foreground` (or `-f`) | Without it (detached) |
| --- | --- | --- |
| Process | Runs in the process that started it | Forks: the child goes on in a new session, the parent exits at once |
| Log lines | Standard output: `docker logs`, journald | `<executable>.log` next to the executable |
| Working directory | Unchanged | `/` |
| For | **Docker**, systemd `Type=simple`, Kubernetes | systemd `Type=forking`, a shell |

::: warning Always `--foreground` in a container
Without it the process that Docker started forks and exits at once: for Docker the main process has ended, and the container stops with exit code 0 a moment after it started, with the server killed along with it.
:::

### Signals and stopping

| Signal | Sent by | What the daemon does |
| --- | --- | --- |
| `SIGTERM` | `docker stop`, `docker compose down`, Kubernetes when it deletes a pod, `systemctl stop` | Logs `Stopping (SIGTERM)`, stops the HTTP server, exits with code 0 |
| `SIGINT` | Ctrl+C in `docker run -it`, `docker compose up` in the foreground | Logs `Stopping (SIGINT)`, then the same |
| `SIGHUP` | `docker kill -s HUP` | Logs `SIGHUP` and goes on: the configuration is **not** reloaded |

The signal handler only sets a flag; the daemon checks it every half a second, so it starts stopping within 0.5 seconds. Docker waits 10 seconds for the container to end before it kills it (`docker stop -t`, `stop_grace_period:` in compose): raise it if your shutdown code (the finalization of your units, closing connection pools) takes longer.

### Log lines

In the foreground each line is the date and time (in the format of the locale of the container), the name of the daemon and the message, separated by `|`:

```text
$ docker compose logs mars
mars-1  | 12/16/26 09:20:44 PM|MyServerServerDaemon|Starting...
mars-1  | 12/16/26 09:20:44 PM|MyServerServerDaemon|Running in foreground, process id 1
mars-1  | 12/16/26 09:20:44 PM|MyServerServerDaemon|Started
mars-1  | 12/16/26 09:25:02 PM|MyServerServerDaemon|Stopping (SIGTERM)
```

`process id 1` confirms that the daemon is the main process of the container. The time is the local time of the container: UTC, unless you set a time zone (see [Time zone](#time-zone)). For the requests and responses use the [JSON logger](#logs).

## Configuration and secrets

The daemon reads `MyServerServerDaemon.ini` from the folder of the executable (`/app`), which includes `Server.ini` (`[Include]`, see [Shared configuration](/reference/parameters#shared-configuration-include)). In a container each setting can come from four places, from the most static to the most dynamic:

| Source | How | Good for |
| --- | --- | --- |
| The `.ini` files in the image | `COPY bin/*.ini` (the `Dockerfile` of the templates) | Settings that are the same everywhere |
| A mounted `.ini` file | `-v ./config/Server.ini:/app/Server.ini:ro`, or `volumes:` | One configuration per environment, kept out of the image |
| Environment variables | `${NAME}` in the `.ini` file, `-e NAME=...`, `environment:`, a `.env` of compose | Ports, host names, a secret in development |
| Secret files | `${file:/run/secrets/name}` in the `.ini` file, `secrets:` of compose or Swarm, a Kubernetes Secret | Passwords and keys in production |

The `.ini` file can name the variables and the files, so it stays the list of the settings while their values come from outside ([Environment variables and `.env`](/reference/parameters#environment-variables-and-env), [Secret files](/reference/parameters#secret-files)):

```ini
[DefaultEngine]
Port=${PORT:-8080}
ThreadPoolSize=${THREADS:-100}
DefaultApp.JWT.Secret=${file:/run/secrets/jwt_secret}
FireDAC.MAIN_DB.Server=${DB_HOST:-db}
FireDAC.MAIN_DB.Password=${file:/run/secrets/db_password}
```

- `${NAME:-default}` gives the default when the variable is not set or is empty;
- a value whose variable or file is missing, with no default, is ignored as if the line were not there: the parameter keeps the value of an included file or its default in code;
- a relative path in `${file:...}` starts from the folder of the `.ini` file;
- a default is plain text: `${NAME:-${OTHER}}` does not work (the first `}` ends the reference).

### The JWT secret

MARSCmd writes a random `JWT.Secret` in the `Server.ini` of a new project: with the `Dockerfile` of the template it ends up in the image. That is fine to try it; for production replace it with `${JWT_SECRET}` or `${file:...}`, so that the image holds no secret and every environment has its own. Without a secret a Release build refuses to issue and verify tokens (a Debug build makes up a random one per process, so the tokens do not survive a restart, nor work across two containers). See [Authentication](/features/authentication).

With compose and a `.env` file next to `docker-compose.yml` (not in git):

```bash
echo "JWT_SECRET=$(openssl rand -hex 32)" > .env
```

```yaml
services:
  mars:
    build: .
    environment:
      - JWT_SECRET          # the value of .env, or of the shell
```

With secret files, which `docker inspect` does not show:

```yaml
services:
  mars:
    build: .
    secrets: [jwt_secret]   # /run/secrets/jwt_secret in the container
secrets:
  jwt_secret:
    file: ./secrets/jwt_secret.txt   # not in git
```

```ini
DefaultApp.JWT.Secret=${file:/run/secrets/jwt_secret}
```

::: info Two `.env` files
Compose reads the `.env` next to `docker-compose.yml` to fill `${...}` in the YAML and the variables listed in `environment:`. MARS reads a `.env` in the folder of its `.ini` file (`bin\.env` when you run the server on Windows): it is meant for development, and the `.dockerignore` of the templates keeps it out of the image.
:::

## Networking

- The server listens on all the interfaces of the container, on `Port` (default 8080). The `ports:` of compose publishes it on the host: `"8080:8080"` on every interface of the host, `"127.0.0.1:8080:8080"` only for the host itself (a reverse proxy installed on the host, an SSH tunnel).
- Containers of the same compose project reach each other by the name of the service: `http://mars:8080` from a proxy container, `db` as the host of a database container.
- From a container, `host.docker.internal` is the host (Docker Desktop). On Linux add it to the service:

  ```yaml
  extra_hosts:
    - "host.docker.internal:host-gateway"
  ```

- `ThreadPoolSize` (Indy) is also the limit of the concurrent connections; with `Indy.KeepAlive=true` every open connection holds a thread. See the [production checklist](/guide/deployment#production-checklist).

## Behind a reverse proxy

![A MARS server in production with Docker: a reverse proxy container terminates HTTPS and forwards to the MARS container on a Docker network; configuration, database and logs around it](/docker-production.svg)

In production a reverse proxy usually terminates HTTPS, renews the certificates and is the only published container; the MARS container is reachable only on the Docker network. With [Caddy](https://caddyserver.com), which gets and renews Let's Encrypt certificates by itself:

```yaml
# docker-compose.yml
services:
  mars:
    build: .
    platform: linux/amd64
    restart: unless-stopped
    environment:
      - JWT_SECRET
    # no ports: only the proxy reaches it, as http://mars:8080

  proxy:
    image: caddy:2
    restart: unless-stopped
    ports:
      - "80:80"
      - "443:443"
    volumes:
      - ./Caddyfile:/etc/caddy/Caddyfile:ro
      - caddy_data:/data
    depends_on:
      - mars

volumes:
  caddy_data:
```

```text
# Caddyfile
api.example.com {
    reverse_proxy mars:8080 {
        # server-sent events: send each event at once
        flush_interval -1
    }
}
```

Caddy sets `X-Forwarded-For`, `X-Forwarded-Proto` and `X-Forwarded-Host`. With nginx the [configuration of the deployment guide](/guide/deployment#behind-a-reverse-proxy) works in a container too, with `proxy_pass http://mars:8080;`; an nginx and certbot pair that already serves other sites on the host can reach the MARS container if both join the same Docker network (`networks:` with `external: true`).

Behind a proxy:

- **Rate limiting** sees the proxy as the only client: set `RateLimit.ClientIPHeader=X-Forwarded-For` so that each client has its own limit (only behind a proxy you trust). See [Engine ▸ Rate limiting](/server/engine#rate-limiting).
- **HTTPS**: `Request.IsSecure` is `False` (the proxy talks HTTP to the container); `X-Forwarded-Proto` carries the original scheme.
- **MCP**: the OAuth metadata publish the public `https` address from the `X-Forwarded-*` headers; set `TMCPOAuthMetadata.PublicBaseURL` so that a client cannot choose it. See [MCP ▸ OAuth 2.1](/features/mcp#oauth-2-1-automatic-onboarding-for-mcp-clients).
- **Server-sent events** need the proxy not to buffer the response (`flush_interval -1` in Caddy, `proxy_buffering off` in nginx) and long read timeouts.
- **Request size**: the proxy has its own limit (`client_max_body_size` in nginx, 1 MB by default) before `MaxRequestSize` of MARS.
- **CORS**, if browsers call the API from another origin: the `CORS.*` [engine parameters](/reference/parameters#engine-parameters).

### HTTPS in the container itself

Without a proxy the server can terminate HTTPS itself (`PortSSL` and the certificate files, see [HTTPS](/server/engine#https)): mount the certificate and the key read-only and publish `PortSSL`.

- **DCS** (`MARSTemplateDCS`) loads a current OpenSSL: add `libssl3` and `ca-certificates` to the image (the commented `RUN` line of the `Dockerfile`).
- **Indy** uses by default Indy's OpenSSL IOHandler, which needs OpenSSL 1.0.2: Ubuntu 24.04 does not have it. Use a proxy, or give the Indy server an IOHandler for OpenSSL 3 ([Another SSL IOHandler for Indy](/server/engine#another-ssl-iohandler-for-indy)).

## Databases

The server connects to the database as it does anywhere else; in a container two things change: the host name and the client libraries.

- **Host**: the name of the service for a database in the same compose project, `host.docker.internal` for one on the host, the usual name for a managed one.
- **Client libraries**: the image has only what the `Dockerfile` installs. The drivers that talk to the database by themselves need nothing more; the others load a library of the database, which you install with `apt-get` in the `Dockerfile`. `ldd` on the binary does not show them, because they are loaded at run time: the error names the library the driver did not find.

| Access | In the image |
| --- | --- |
| Devart SDAC (SQL Server) | Nothing: on Linux it connects in Direct mode, over TCP ([SDAC](/features/sdac)) |
| Firebird (FireDAC, IBDAC, UniDAC) | The Firebird client, `libfbclient2` |
| SQLite with FireDAC | `libsqlite3-0`, and a link: FireDAC looks for `libsqlite3.so`, which Ubuntu ships only with `libsqlite3-dev` |
| MySQL, MariaDB, PostgreSQL with FireDAC | The client library of the database (i.e. `libmysqlclient21`, `libpq5`) |

```dockerfile
# SQLite for FireDAC
RUN apt-get update \
 && apt-get install -y --no-install-recommends libsqlite3-0 \
 && ln -s /usr/lib/x86_64-linux-gnu/libsqlite3.so.0 /usr/lib/x86_64-linux-gnu/libsqlite3.so \
 && rm -rf /var/lib/apt/lists/*
```

An SQL Server and the [SDACDemo](/demos/#sdacdemo) daemon in one compose project:

```yaml
services:
  sqlserver:
    image: mcr.microsoft.com/mssql/server:2022-latest
    platform: linux/amd64
    environment:
      - ACCEPT_EULA=Y
      - MSSQL_SA_PASSWORD   # from .env
    volumes:
      - mssql_data:/var/opt/mssql

  mars:
    build: .
    platform: linux/amd64
    restart: unless-stopped
    ports:
      - "8080:8080"
    environment:
      - MSSQL_SA_PASSWORD
    depends_on:
      - sqlserver

volumes:
  mssql_data:
```

```ini
; bin/Server.ini
SDAC.MAIN_DB.Data Source=sqlserver
SDAC.MAIN_DB.Initial Catalog=mars_demo
SDAC.MAIN_DB.User ID=sa
SDAC.MAIN_DB.Password=${MSSQL_SA_PASSWORD}
```

`depends_on` starts the database first but does not wait until it accepts connections: give the database a health check and use `condition: service_healthy` (see [Health checks](#health-checks)), or let the first requests fail until SQL Server is up. The database `mars_demo` must exist (`CREATE DATABASE mars_demo`); the demo creates its table `customers` when it is missing. On Linux SDAC connects without OLE DB, so `COM.Initialize` of the demo `Server.ini` is not needed there.

## Logs

- **The daemon** writes its own lines (start, stop, signals) on the standard output: `docker logs`, `docker compose logs -f`, or the logging driver of Docker (journald, a log collector).
- **Requests and responses** go to the [JSON logger](/features/logging#file-logging-for-grafana-json), one NDJSON line each, when its unit is in the `uses` of the server and `JSONLogging.Enabled=true`. It writes files (`<executable folder>/logs` by default, so `/app/logs`): keep them in a volume, and read them with Grafana Alloy into Loki ([Ingesting into Loki](/features/logging#ingesting-into-loki-with-grafana-alloy)).

The user `mars` must be able to write the folder. Create it in the `Dockerfile`, before `USER mars`: a new named volume takes the owner of the folder of the image.

```dockerfile
RUN useradd --system --no-create-home mars \
 && mkdir -p /app/logs && chown -R mars /app
USER mars
```

```yaml
services:
  mars:
    build: .
    volumes:
      - mars_logs:/app/logs
volumes:
  mars_logs:
```

```ini
JSONLogging.Enabled=true
JSONLogging.RetentionDays=14
```

For a folder of the host (`./logs:/app/logs`) the user of the container must be able to write it: `useradd --system` gives `mars` an id below 1000, `docker compose exec mars id` shows it.

### Time zone

The container runs in UTC, and so do the times of the daemon lines and of `Now` in your code. For another time zone install the time zone data and set `TZ`:

```dockerfile
RUN apt-get update \
 && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends tzdata \
 && rm -rf /var/lib/apt/lists/*
ENV TZ=Europe/Rome
```

Without `tzdata` the C library does not know the zone named by `TZ` and stays on UTC.

## Health checks

MARS has no built-in health endpoint: any `GET` of your API that needs no token works, or a resource of yours that also checks what the server depends on:

```pascal
  [Path('health'), PermitAll]
  THealthResource = class
  public
    [GET, Produces(TMediaType.TEXT_PLAIN)]
    function Check: string;
  end;
```

Register it as the other resources (`MARSRegister(THealthResource)` in the `initialization` of its unit, as `Server.Resources.HelloWorld` does). The base image has no `curl`: add it to use the health check of Docker, which marks the container `unhealthy` (Docker shows it; Swarm and other orchestrators replace it).

```dockerfile
RUN apt-get update \
 && apt-get install -y --no-install-recommends curl \
 && rm -rf /var/lib/apt/lists/*
HEALTHCHECK --interval=30s --timeout=3s --start-period=10s \
  CMD curl -fsS http://localhost:8080/rest/default/health || exit 1
```

In compose, `depends_on` with `condition: service_healthy` then waits for it. In Kubernetes the same endpoint is the `livenessProbe` and the `readinessProbe` (`httpGet`), and no `curl` is needed.

## Apple Silicon and ARM

Delphi builds Linux binaries for x86-64 only. On an ARM host (an Apple Silicon Mac, an ARM server) Docker runs the `linux/amd64` image through emulation (Rosetta on Docker Desktop for Mac): it works, more slowly, and it is fine for development. For a native ARM64 image, see [Free Pascal](/guide/free-pascal#try-it-on-linux-with-docker): it builds MARS for Linux ARM64 (experimental).

## Kubernetes

The same image runs in Kubernetes without changes:

- the daemon in the foreground is the process of the pod, and stops on the `SIGTERM` of a rolling update or a scale down (`terminationGracePeriodSeconds` is the time it has, 30 seconds by default);
- a Secret mounted as a volume gives files for `${file:...}`; a ConfigMap can hold `Server.ini`, mounted with `subPath` on `/app/Server.ini`;
- the variables of the pod fill `${NAME}`;
- a `Service` in front of the pods, and an Ingress for HTTPS, play the role of the reverse proxy.

## Troubleshooting

| Symptom | Cause | Fix |
| --- | --- | --- |
| The container stops a moment after it starts, exit code 0 | The daemon started without `--foreground`: it forked and the main process ended | `CMD ["./MyServerServerDaemon", "--foreground"]` |
| `docker stop` takes 10 seconds | The shell form of `CMD`: the shell does not pass `SIGTERM` on | The exec form, a JSON array |
| `exec ./MyServerServerDaemon: permission denied` | No executable bit (copied from Windows) | `RUN chmod +x` in the `Dockerfile` |
| `exec format error` | An ARM image (the platform of the host) for an x86-64 binary | `--platform=linux/amd64` in `FROM` and `platform: linux/amd64` in compose |
| `COPY failed: ... not found` | The daemon is not in `bin`, or the `.dockerignore` lists other names | Run `docker-build.bat`; check the names in `.dockerignore` |
| Swagger UI answers 404 | `bin/www` missing | `docker-build.bat` copies it; or copy `www\swagger-ui-3.52.5-dist` of MARS to `bin\www` |
| Tokens refused, or `JWT.Secret` errors in a Release build | No secret: the variable or the secret file is missing, so the line is ignored | Pass `JWT_SECRET`, mount the secret file; check with `docker compose exec mars env` |
| The settings are not applied | The `.ini` file in the image is the old one, or a mount points to a missing file | `docker compose up --build` after a change; a mount of a missing file creates a folder in its place |
| Cannot connect to a database on the host | `localhost` in the container is the container | `host.docker.internal` (plus `extra_hosts` on Linux) |
| Error loading a library of a database driver | The client library is not in the image | `apt-get install` it in the `Dockerfile` (see [Databases](#databases)) |
| Times one or two hours off | The container is in UTC | `tzdata` and `TZ` (see [Time zone](#time-zone)) |
| `Permission denied` writing logs | The folder belongs to root | Create it and `chown` it before `USER mars` |
| A library missing at start (`error while loading shared libraries`) | A feature that needs a library not in the base image | `ldd ./MyServerServerDaemon` in the container lists what is missing |

## Checklist

- A Release build of the daemon, `--foreground` in the exec form of `CMD`.
- No secret in the image: `JWT.Secret` and passwords from `${NAME}` or `${file:...}`.
- A non-root user, `restart: unless-stopped`.
- HTTPS from a reverse proxy; only the proxy publishes ports; `RateLimit.ClientIPHeader` behind it.
- The client libraries of the database in the image, and a time zone if the times matter.
- Logs: the daemon on stdout, the JSON logger in a volume.
- A health check on an endpoint that needs no token.
- `stop_grace_period` longer than your shutdown code.

## Tested with

- The [DockerDemo](/demos/#dockerdemo), built on Windows with RAD Studio 13 and the Ubuntu 24.04 SDK, on Docker Desktop on an Apple Silicon Mac (emulated amd64) and on Docker Engine on an x86-64 Linux server behind nginx.
- The [SDACDemo](/demos/#sdacdemo) daemon in an `ubuntu:24.04` container against SQL Server in Docker: CRUD, transactions with rollback, the JSON of the datasets.
- The Free Pascal images of `Utils/FPC/Dockerfile`, built and tested at every change by the CI of the repository.

## See also

- [Deployment](/guide/deployment): the other hosts, systemd, the reverse proxy, the production checklist.
- [Configuration Parameters](/reference/parameters): `[Include]`, environment variables, secret files.
- [Request/Response Logging](/features/logging): the JSON logger, Grafana Alloy and Loki.
- [DockerDemo](/demos/#dockerdemo), [Free Pascal](/guide/free-pascal).
