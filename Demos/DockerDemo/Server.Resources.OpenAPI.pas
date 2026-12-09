(*
  Copyright 2025, MARS-Curiosity - REST Library

  Home: https://github.com/andrea-magni/MARS
*)

unit Server.Resources.OpenAPI;

interface

uses
  SysUtils, Classes
, MARS.Core.Attributes, MARS.Core.MediaType, MARS.Core.URL, MARS.Core.JSON
, MARS.WebServer.Resources
, MARS.OpenAPI.v3, MARS.OpenAPI.Elements, MARS.Metadata.Attributes
;

type
  [Path('openapi'), MetaVisible(False), JSONSkipEmptyValues]
  TOpenAPIResource = class
  protected
  public
    [GET, Produces(TMediaType.APPLICATION_JSON), Produces(TMediaType.APPLICATION_YAML)]
    function GetOpenAPI([Context] AOpenAPI: TOpenAPI): TOpenAPI;
  end;

  // Swagger UI: on Windows from the www folder of MARS, on Linux and macOS from www next to the executable
  // (docker-build.bat copies it there, the Dockerfile puts it in the image) (#368, #369)
  [Path('www/{*}'), RootFolder({$IFDEF MSWINDOWS}'{bin}\..\..\..\www\swagger-ui-3.52.5-dist'{$ELSE}'{bin}www'{$ENDIF}, True), MetaVisible(False)]
  TStaticContentResource = class(TFileSystemResource)
  end;

  // the documentation of the API with Stoplight Elements (loaded from a CDN): <application>/docs
  [Path('docs'), MetaVisible(False)]
  TDocsResource = class(TOpenAPIElementsResource)
  end;

implementation

uses
  MARS.Core.Registry
;

{ TOpenAPIResource }

function TOpenAPIResource.GetOpenAPI(AOpenAPI: TOpenAPI): TOpenAPI;
begin
  Result := AOpenAPI;
end;

initialization
  MARSRegister([
    TOpenAPIResource
  , TStaticContentResource
  , TDocsResource
  ]);

end.
