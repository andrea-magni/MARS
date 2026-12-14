(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit MARS.Core.Registry.Utils;

{$I MARS.inc}

interface

uses
  System.SysUtils, System.Classes, System.Rtti, System.TypInfo, System.Generics.Collections
, MARS.Rtti.Utils
;


type
  TMARSConstructorFunc = reference to function (const AContext: TValue): TObject;

  TMARSConstructorInfo = class
  private
    FConstructorFunc: TMARSConstructorFunc;
    FTypeTClass: TClass;
    FPath: string;

    FRttiType: TRttiType;
    FMethods: TArray<TRttiMethod>;
    FAttributes: TArray<TCustomAttribute>;
  protected
  public

    constructor Create(AClass: TClass; const AConstructorFunc: TMARSConstructorFunc; const APath: string);

    property TypeTClass: TClass read FTypeTClass;
    property RttiType: TRttiType read FRttiType;
    property Methods: TArray<TRttiMethod> read FMethods;
    property Attributes: TArray<TCustomAttribute> read FAttributes;
    property Path: string read FPath;
    property ConstructorFunc: TMARSConstructorFunc read FConstructorFunc write FConstructorFunc;
    function Clone: TMARSConstructorInfo;
    class function DefaultConstructorFunc(const AResource: TClass): TMARSConstructorFunc;
  end;
  TDataModuleClass = class of TDataModule;

implementation

{ TMARSConstructorInfo }

function TMARSConstructorInfo.Clone: TMARSConstructorInfo;
begin
  Result := TMARSConstructorInfo.Create(FTypeTClass, FConstructorFunc, FPath);
end;

constructor TMARSConstructorInfo.Create(AClass: TClass;
  const AConstructorFunc: TMARSConstructorFunc; const APath: string);
begin
  inherited Create;
  FTypeTClass := AClass;
  FRttiType := TRttiContext.Create.GetType(FTypeTClass);
  TRttiHelper.ResolveAttributes(FRttiType); // before concurrent requests read them (FPC)
  FMethods := FRttiType.GetMethods;
  FAttributes := FRttiType.GetAllAttributes(True);
  FPath := APath;
  if Assigned(AConstructorFunc) then
    FConstructorFunc := AConstructorFunc
  else
    FConstructorFunc := DefaultConstructorFunc(AClass);
end;


class function TMARSConstructorInfo.DefaultConstructorFunc(const AResource: TClass): TMARSConstructorFunc;
begin
  Result :=
    function(const AContext: TValue): TObject
    var
      LConstructor: TRttiMethod;
    begin
      if AResource.InheritsFrom(TDataModule) then
        Result := TDataModuleClass(AResource).Create(nil)
      else
      begin
        LConstructor := TRttiHelper.FindParameterLessConstructor(AResource);
        if Assigned(LConstructor) then
          Result := LConstructor.Invoke(AResource, []).AsObject
        else // FPC: TObject.Create has no RTTI, a class without a constructor of its own
          Result := AResource.Create;
      end;
    end;
end;

end.
