(*
  Copyright 2026, MARS-Curiosity - REST Library

  Home: https://github.com/andrea-magni/MARS
*)
unit Server.Ignition;

// The engine of HelloDaemon (MARS.Linux.Daemon creates its server on TServerEngine.Default): the resources of
// Server.Resources.pas, port 8080. Same source for Delphi and Free Pascal.

{$I MARS.inc}

interface

uses
  System.SysUtils
, MARS.Core.Engine.Interfaces
;

type
  TServerEngine = class
  private
    class var FEngine: IMARSEngine;
  public
    class constructor CreateEngine;
    class destructor DestroyEngine;
    class property Default: IMARSEngine read FEngine;
  end;

implementation

uses
  MARS.Core.Engine
, MARS.Core.MessageBodyWriters, MARS.Core.MessageBodyReaders
, MARS.mORMotJWT.Token
, Server.Resources
;

class constructor TServerEngine.CreateEngine;
begin
  FEngine := TMARSEngine.Create;
  FEngine.Port := 8080;
  if GetEnvironmentVariable('MARS_PORT') <> '' then
    FEngine.Port := StrToInt(GetEnvironmentVariable('MARS_PORT'));
  FEngine.AddApplication('DefaultApp', '/default', ['Server.Resources.*']);
end;

class destructor TServerEngine.DestroyEngine;
begin
  FEngine := nil;
end;

end.
