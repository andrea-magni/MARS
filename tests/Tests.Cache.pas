unit Tests.Cache;

{$I MARS.inc}

// MARS.Core.Cache: values by name, Use and Contains, TCacheManager.

interface

uses
  System.Classes, System.SysUtils, System.Rtti
, DUnitX.TestFramework
, MARS.Core.Cache
;

{$I MARS.FPC.RTTI.inc}

type
  [TestFixture('Cache')]
  TMARSCacheTest = class(TObject)
  public
    [Test] procedure SetAndGet;
    [Test] procedure Missing;
    [Test] procedure Use;
    [Test] procedure Manager;
  end;

implementation

procedure TMARSCacheTest.SetAndGet;
var
  LCache: TMARSCache;
begin
  LCache := TMARSCache.Create;
  try
    LCache.SetValue('answer', 42);
    LCache.SetValue('name', 'MARS');
    Assert.IsTrue(LCache.Contains('answer'));
    Assert.AreEqual(42, LCache.GetValue('answer').AsInteger);
    Assert.AreEqual('MARS', LCache.GetValue('name').AsString);

    LCache.SetValue('answer', 43); // replaces the value of the same item
    Assert.AreEqual(43, LCache.GetValue('answer').AsInteger);
  finally
    LCache.Free;
  end;
end;

procedure TMARSCacheTest.Missing;
var
  LCache: TMARSCache;
begin
  LCache := TMARSCache.Create;
  try
    Assert.IsFalse(LCache.Contains('nothing'));
    Assert.IsTrue(LCache.GetValue('nothing').IsEmpty);
  finally
    LCache.Free;
  end;
end;

procedure TMARSCacheTest.Use;
var
  LCache: TMARSCache;
  LSeen: string;
begin
  LCache := TMARSCache.Create;
  try
    LCache.SetValue('name', 'MARS');
    LSeen := '';
    Assert.IsTrue(LCache.Use('name',
      procedure (AValue: TValue)
      begin
        LSeen := AValue.AsString;
      end));
    Assert.AreEqual('MARS', LSeen);

    Assert.IsFalse(LCache.Use('nothing',
      procedure (AValue: TValue)
      begin
        LSeen := 'called';
      end));
    Assert.AreEqual('MARS', LSeen);
  finally
    LCache.Free;
  end;
end;

procedure TMARSCacheTest.Manager;
begin
  Assert.IsTrue(TCacheManager.Instance = TCacheManager.Instance);
  TCacheManager.Instance.SetValue('Tests.Cache.Manager', True);
  Assert.IsTrue(TCacheManager.Instance.GetValue('Tests.Cache.Manager').AsBoolean);
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSCacheTest);

end.
