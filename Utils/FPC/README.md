# MARS with Free Pascal (experimental)

MARS is a Delphi library. This folder builds it with Free Pascal **next to** Delphi, not instead of it
(tracked in [#379](https://github.com/andrea-magni/MARS/issues/379)).

What works today (Windows, Win64):

- the routes mode (`MARS.Core.Routes`), with JSON through the usual message body readers and writers;
- the HTTP host `MARS.http.Server.Indy.Native`: Indy `TIdHTTPServer`, without WebBroker (no SSL, SSE or multipart yet);
- JWT through mORMot 2 (`MARS.mORMotJWT.Token`).

`RoutesHello.dpr` is the sample: the same source builds with Delphi and with FPC, and both answer with the same bytes.

## What you need

- **FPC trunk (3.3.1) with the namespaced Unicode RTL**: `string = UnicodeString`, `System.SysUtils`,
  `System.Rtti`, `System.JSON`, as in Delphi. No released FPC has it, so build it from the sources (below).
  Tested with trunk commit aab69ba3.
- **Indy 10 sources**: the copy shipped with Delphi (`source\Indy10`) is used by default.
- **mORMot 2 sources, complete**: `ThirdParty\mORMot2` holds only the files Delphi needs. Take the upstream
  commit vendored there, 856cfa42:

  ```
  git clone --filter=blob:none --no-checkout https://github.com/synopse/mORMot2.git C:\src\mORMot2
  cd C:\src\mORMot2
  git sparse-checkout set src
  git checkout 856cfa42
  ```
- **Python 3**, for the two scripts.

## Building FPC trunk and the Unicode RTL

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

## Building MARS

```
cd Utils\FPC
python prepare.py --fpc C:\FPC\trunk --mormot C:\src\mORMot2
python build.py --fpc C:\FPC\trunk RoutesHello.dpr
out\RoutesHello.exe 8080
```

Then try `http://localhost:8080/rest/default/ping` and `http://localhost:8080/rest/default/hello/Ada?tag=x`.

`prepare.py` copies Indy and mORMot into `lib` and adapts the copies; the originals are not touched. It does two things:

- **Full RTL unit names in the uses clauses** (`Classes` becomes `System.Classes`). FPC finds a short name
  through the namespace, but loads it as a second unit, whose types do not match the ones MARS uses.
- **A few small patches.** The Windows API of the FPC Unicode RTL is the Ansi one, so the code that expects
  the Delphi Wide API is adjusted.

`build.py` always rebuilds into `out` from scratch (FPC trunk may crash recompiling over existing units).
Extra options go to the compiler: `-dDEBUG` puts the exception text in the 500 responses, `-g -gl` adds line
numbers to stack traces.

## Writing code that builds with both

- Write the RTL unit names in full in the uses clauses (`System.Rtti`, not `Rtti`).
- Include `{$I MARS.FPC.RTTI.inc}` after the uses clause of a unit whose private fields are read through RTTI
  (injection), and set `GlobalUsePublishedOnly := False` at startup.
- No inline variables; no generic methods holding anonymous methods (use a method of a generic class).
- `TValue` differs: `TValue.Empty.AsBoolean` raises instead of returning False, and `IsType<TBaseClass>` is
  False for descendant classes (test `IsObject and (AsObject is TBaseClass)`).
