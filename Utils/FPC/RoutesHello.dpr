program RoutesHello;

// MARS routes on the Indy server without WebBroker: the same source for Delphi and Free Pascal
// (see README.md). RoutesHello [port] [seconds]: serves until Enter, or for that many seconds (0: until stopped).
// Try: /rest/default/ping, /rest/default/hello/Ada?tag=x, POST /rest/default/echo {"Name":"Ada"},
// the resources of Server.Resources.pas (/rest/default/helloworld...), the OpenAPI document (/rest/default/openapi),
// Swagger UI (/rest/default/www/, from the www folder next to the program) and Stoplight Elements (/rest/default/docs)
// MARS_BASEPATH replaces /rest (e.g. /mars-hello behind a reverse proxy that forwards that prefix unchanged).

{$APPTYPE CONSOLE}
{$I MARS.inc}

uses
  {$IFDEF FPC}{$IFDEF UNIX}UnixApi.CThreads, UnixApi.CWString, Api.Ffi.manager, {$ENDIF}MARS.FPC.Compat, {$ENDIF}
  System.SysUtils, System.Classes, System.Rtti
, MARS.Core.Engine, MARS.Core.Engine.Interfaces, MARS.Core.Application.Interfaces
, MARS.Core.Routes, MARS.Core.MediaType
, MARS.Core.MessageBodyWriters, MARS.Core.MessageBodyReaders
, MARS.http.Server.Indy.Native
, MARS.mORMotJWT.Token
, Server.Resources
, IdContext, IdCustomHTTPServer
;

{$I MARS.FPC.RTTI.inc}
// Linux: Api.Ffi.manager makes TRttiMethod.Invoke work (resources), FPC has a native one on Windows only

type
  TGreeting = record
    Name: string;
    Length: Integer;
    Tags: TArray<string>;
  end;

type
  TErrorLog = class
    class procedure CommandError(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
      AResponseInfo: TIdHTTPResponseInfo; AException: Exception);
  end;

class procedure TErrorLog.CommandError(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
  AResponseInfo: TIdHTTPResponseInfo; AException: Exception);
begin
  Writeln('ERROR ', ARequestInfo.Document, ': ', AException.ClassName, ': ', AException.Message);
  {$IFDEF FPC}DumpExceptionBackTrace(Output);{$ENDIF}
end;

var
  LEngine: IMARSEngine;
  LServer: TMARShttpServerIndyNative;
begin
  {$IFDEF FPC}GlobalUsePublishedOnly := False;{$ENDIF}
  try
    MARSRoutes('Hello', '',
      procedure (const R: TMARSRouter)
      begin
        R.Get<string>('ping',
          function (const C: TMARSRouteContext): string
          begin
            Result := 'pong';
          end
        ).Produces(TMediaType.TEXT_PLAIN);

        R.Get<TGreeting>('hello/{name}',
          function (const C: TMARSRouteContext): TGreeting
          begin
            Result.Name := C.Path<string>('name');
            Result.Length := System.Length(Result.Name);
            Result.Tags := ['fpc', C.Query<string>('tag', 'none')];
          end
        ).Produces(TMediaType.APPLICATION_JSON);

        R.Post<TGreeting, TGreeting>('echo',
          function (const C: TMARSRouteContext; const AGreeting: TGreeting): TGreeting
          begin
            Result := AGreeting;
            Result.Length := System.Length(AGreeting.Name);
          end
        ).Produces(TMediaType.APPLICATION_JSON);
      end
    );

    LEngine := TMARSEngine.Create;
    LEngine.Port := StrToIntDef(ParamStr(1), 8099);
    if GetEnvironmentVariable('MARS_BASEPATH') <> '' then
      LEngine.BasePath := GetEnvironmentVariable('MARS_BASEPATH');
    LEngine.Parameters.Values['OpenAPI.info.title'] := 'MARS-Curiosity on Free Pascal';
    LEngine.Parameters.Values['OpenAPI.info.description'] :=
      'A MARS server compiled with Free Pascal (trunk, Unicode RTL): resources and routes, same source as Delphi.';
    LEngine.AddApplication('DefaultApp', '/default', ['*']).AddRoutes('Hello');

    LServer := TMARShttpServerIndyNative.Create(LEngine);
    try
      LServer.OnCommandError := TErrorLog.CommandError;
      LServer.Active := True;
      Writeln('listening on ', LEngine.Port);
      if ParamStr(2) = '' then
        Readln
      else if ParamStr(2) = '0' then
        while True do
          Sleep(1000)
      else
        Sleep(StrToInt(ParamStr(2)) * 1000);
      LServer.Active := False;
    finally
      LServer.Free;
    end;
    Writeln('stopped');
  except
    on E: Exception do
      Writeln(E.ClassName, ': ', E.Message);
  end;
end.
