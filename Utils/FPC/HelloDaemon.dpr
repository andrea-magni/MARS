program HelloDaemon;

// MARS.Linux.Daemon with the resources of Server.Resources.pas (Server.Ignition.pas): the same source for Delphi
// and Free Pascal. HelloDaemon detaches from the terminal (fork) and logs to HelloDaemon.log; with --foreground
// (or -f) it stays in the current process and logs to stdout (Docker, systemd Type=simple). SIGTERM or SIGINT stop it.
// Port 8080, MARS_PORT replaces it.

{$APPTYPE CONSOLE}
{$I MARS.inc}

uses
  {$IFDEF FPC}{$IFDEF UNIX}UnixApi.CThreads, UnixApi.CWString, Api.Ffi.manager, {$ENDIF}MARS.FPC.Compat, {$ENDIF}
  System.SysUtils, System.Classes, System.Rtti
  {$IFDEF LINUX}, MARS.Linux.Daemon{$ENDIF}
, Server.Ignition, Server.Resources
;

begin
  {$IFDEF FPC}GlobalUsePublishedOnly := False;{$ENDIF}
  {$IFDEF LINUX}
  TMARSDaemon.Current.Name := 'HelloDaemon';
  TMARSDaemon.Current.Start;
  {$ELSE}
  WriteLn('Linux only');
  {$ENDIF}
end.
