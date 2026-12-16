(*
  Copyright 2025, MARS-Curiosity library
  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Client.SDAC.Register;

{$I MARS.inc}

interface

procedure Register;

implementation

{$IFDEF MARS_SDAC}
uses
  Classes
, MARS.Client.SDAC;
{$ENDIF}

procedure Register;
begin
{$IFDEF MARS_SDAC}
  RegisterComponents('MARS-Curiosity Client', [TMARSSDACResource, TMARSSDACDataSetResource]);
{$ENDIF}
end;

end.
