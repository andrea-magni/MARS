unit Tests.Utils;

// helpers shared by the test units

interface

// the name Delphi gives a type (FPC: UnicodeString, LongInt), to compare RTTI type names
function DelphiTypeName(const AName: string): string;

implementation

uses
  System.SysUtils;

function DelphiTypeName(const AName: string): string;
begin
  Result := AName;
{$IFDEF FPC}
  if SameText(AName, 'UnicodeString') then
    Result := 'string'
  else if SameText(AName, 'LongInt') then
    Result := 'Integer';
{$ENDIF}
end;

end.
