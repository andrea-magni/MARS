(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Core.Classes;

interface

uses
  System.SysUtils
  , System.Generics.Collections
  , System.Classes
  , MARS.Core.Declarations;

type
  TNonInterfacedObject = class(TObject, IInterface)
  protected
    // the signatures of IInterface (FPC: constref, and cdecl outside Windows)
    function QueryInterface({$IFDEF FPC}constref{$ELSE}const{$ENDIF} IID: TGUID; out Obj): HResult; {$IF DEFINED(FPC) and not DEFINED(MSWINDOWS)}cdecl{$ELSE}stdcall{$IFEND};
    function _AddRef: Integer; {$IF DEFINED(FPC) and not DEFINED(MSWINDOWS)}cdecl{$ELSE}stdcall{$IFEND};
    function _Release: Integer; {$IF DEFINED(FPC) and not DEFINED(MSWINDOWS)}cdecl{$ELSE}stdcall{$IFEND};
  end;

implementation

uses
  MARS.Core.Utils;

{ TNonInterfacedObject }

function TNonInterfacedObject.QueryInterface({$IFDEF FPC}constref{$ELSE}const{$ENDIF} IID: TGUID; out Obj): HResult;
begin
  if GetInterface(IID, Obj) then
    Result := 0
  else
    Result := E_NOINTERFACE;
end;

function TNonInterfacedObject._AddRef: Integer;
begin
  Result := -1;
end;

function TNonInterfacedObject._Release: Integer;
begin
  Result := -1;
end;

end.
