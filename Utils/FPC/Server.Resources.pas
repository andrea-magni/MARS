(*
  Copyright 2026, MARS-Curiosity - REST Library

  Home: https://github.com/andrea-magni/MARS
*)
unit Server.Resources;

// Resources (the JAX-RS style model of MARS) next to the routes of RoutesHello: a hello world, the OpenAPI
// document, Swagger UI and the documentation with Stoplight Elements. Same source for Delphi and Free Pascal.

interface

uses
  System.SysUtils, System.Classes
, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.URL
, MARS.WebServer.Resources
, MARS.OpenAPI.v3, MARS.OpenAPI.Elements, MARS.Metadata.Attributes
;

{$I MARS.FPC.RTTI.inc}

type
  [Path('helloworld')]
  THelloWorldResource = class
  public
    [GET, Produces(TMediaType.TEXT_PLAIN)]
    function SayHelloWorld: string;

    [GET, Path('reversed/{AString}'), Produces(TMediaType.TEXT_PLAIN)]
    function Reversed([PathParam] AString: string): string;

    [GET, Path('sum/{AFirst}/{ASecond}'), Produces(TMediaType.TEXT_PLAIN)]
    function Sum([PathParam] AFirst: Integer; [PathParam] ASecond: Integer): Integer;

    [GET, Path('compiler'), Produces(TMediaType.TEXT_PLAIN)]
    function Compiler: string;
  end;

  [Path('openapi'), MetaVisible(False)]
  TOpenAPIResource = class
  public
    [GET, Produces(TMediaType.APPLICATION_JSON)]
    function GetOpenAPI([Context] AOpenAPI: TOpenAPI): TOpenAPI;
  end;

  // Swagger UI, from the www folder next to the executable (its index.html loads ../openapi)
  [Path('www/{*}'), RootFolder('{bin}www', True), MetaVisible(False)]
  TStaticContentResource = class(TFileSystemResource)
  end;

  // the documentation of the API with Stoplight Elements (loaded from a CDN)
  [Path('docs'), MetaVisible(False)]
  TDocsResource = class(TOpenAPIElementsResource)
  end;

implementation

uses
  MARS.Core.Registry
, MARS.OpenAPI.v3.InjectionService // [Context] AOpenAPI: TOpenAPI
;

{ THelloWorldResource }

function THelloWorldResource.SayHelloWorld: string;
begin
  Result := 'Hello World!';
end;

function THelloWorldResource.Reversed(AString: string): string;
var
  LIndex: Integer;
begin
  Result := '';
  for LIndex := Length(AString) downto 1 do
    Result := Result + AString[LIndex];
end;

function THelloWorldResource.Sum(AFirst: Integer; ASecond: Integer): Integer;
begin
  Result := AFirst + ASecond;
end;

function THelloWorldResource.Compiler: string;
begin
  {$IFDEF FPC}
  Result := 'Free Pascal ' + {$I %FPCVERSION%} + ', ' + {$I %FPCTARGETOS%} + ' ' + {$I %FPCTARGETCPU%};
  {$ELSE}
  Result := 'Delphi ' + FloatToStr(CompilerVersion);
  {$ENDIF}
end;

{ TOpenAPIResource }

function TOpenAPIResource.GetOpenAPI(AOpenAPI: TOpenAPI): TOpenAPI;
begin
  Result := AOpenAPI;
end;

initialization
  MARSRegister([THelloWorldResource, TOpenAPIResource, TStaticContentResource, TDocsResource]);

end.
