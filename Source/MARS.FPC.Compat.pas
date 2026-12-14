(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.FPC.Compat;

// Free Pascal only: what the Delphi RTL declares and the FPC one does not. The MARS units use it
// with {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF} at the start of their uses clause.

interface

type
  // System.SysUtils of Delphi
  TProc = reference to procedure;
  TProc<T> = reference to procedure (Arg1: T);
  TProc<T1, T2> = reference to procedure (Arg1: T1; Arg2: T2);
  TProc<T1, T2, T3> = reference to procedure (Arg1: T1; Arg2: T2; Arg3: T3);
  TProc<T1, T2, T3, T4> = reference to procedure (Arg1: T1; Arg2: T2; Arg3: T3; Arg4: T4);
  TFunc<TResult> = reference to function: TResult;
  TFunc<T, TResult> = reference to function (Arg1: T): TResult;
  TFunc<T1, T2, TResult> = reference to function (Arg1: T1; Arg2: T2): TResult;
  TFunc<T1, T2, T3, TResult> = reference to function (Arg1: T1; Arg2: T2; Arg3: T3): TResult;
  TPredicate<T> = reference to function (Arg1: T): Boolean;

implementation

uses
  // TMonitor of FPC needs an implementation installed: without it TMonitor.Enter calls nil
  System.MonitorSupport
, System.Rtti;

initialization
  // AnsiString in UTF-8, as mORMot (the JWT of MARS) and Lazarus set it: parts of the FPC RTL go through
  // AnsiString (GetValue<string> of System.JSON), which in the Windows code page would lose non-ASCII text
  SetMultiByteConversionCodePage(CP_UTF8);
  // RTTI of public members too (injection, resources), before the initialization sections that register
  // resources read it: FPC keeps one RTTI pool per value, and attributes resolved in one (at registration)
  // stay unresolved in the other, which the requests would use
  GlobalUsePublishedOnly := False;

end.
