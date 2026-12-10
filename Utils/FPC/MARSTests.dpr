program MARSTests;

// The MARS test suite built with Free Pascal (experimental, see README.md): the test units of Tests that build
// with FPC, on the DUnitX.TestFramework of this folder. MARSTests [filter]: runs the tests whose
// "fixture.method" contains the filter (all without). The exit code is the number of tests not passed.

{$APPTYPE CONSOLE}
{$I MARS.inc}

uses
  {$IFDEF UNIX}UnixApi.CThreads, UnixApi.CWString, Api.Ffi.manager, {$ENDIF}MARS.FPC.Compat,
  System.SysUtils, System.Rtti
, DUnitX.TestFramework
, Tests.MessageBodyReaders
, Tests.MessageBodyWriters
, Tests.Routes
;

begin
  GlobalUsePublishedOnly := False;
  // string assertions are case sensitive (DUnitX ignores case by default), as in MARSTestsProject
  Assert.IgnoreCaseDefault := False;
  ExitCode := TDUnitX.RunRegisteredTests(ParamStr(1));
end.
