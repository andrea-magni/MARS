(*
  Copyright 2025, MARS-Curiosity library

  Home: https://github.com/andrea-magni/MARS
*)
unit DUnitX.TestFramework;

// Free Pascal only: the part of DUnitX (https://github.com/VSoftTechnologies/DUnitX) the MARS test units use,
// so that they build and run with FPC as they are (DUnitX itself does not build with FPC).
// The attributes, Assert and TDUnitX.RegisterTestFixture as in DUnitX; TDUnitX.RunRegisteredTests runs the
// fixtures, writes the failures to the console and returns how many tests did not pass. See README.md.

interface

uses
  MARS.FPC.Compat, System.SysUtils, System.Classes, System.Rtti, System.TypInfo
, System.Generics.Defaults, System.Generics.Collections;

{$I MARS.FPC.RTTI.inc}

type
  TestFixtureAttribute = class(TCustomAttribute)
  private
    FName: string;
  public
    constructor Create; overload;
    constructor Create(const AName: string; const ADescription: string = ''); overload;
    property Name: string read FName;
  end;

  TestAttribute = class(TCustomAttribute)
  private
    FEnabled: Boolean;
  public
    constructor Create; overload;
    constructor Create(const AEnabled: Boolean); overload;
    property Enabled: Boolean read FEnabled;
  end;

  TestCaseAttribute = class(TCustomAttribute)
  private
    FName: string;
    FArgs: TArray<string>;
  public
    constructor Create(const AName, AArgs: string; const ASeparator: string = ',');
    property Name: string read FName;
    property Args: TArray<string> read FArgs;
  end;

  SetupAttribute = class(TCustomAttribute);
  TearDownAttribute = class(TCustomAttribute);
  SetupFixtureAttribute = class(TCustomAttribute);
  TearDownFixtureAttribute = class(TCustomAttribute);

  IgnoreAttribute = class(TCustomAttribute)
  public
    constructor Create(const AReason: string = '');
  end;

  ETestFailure = class(Exception);
  ETestPass = class(Exception);

  TTestLocalMethod = TProc;
  TTestMethod = procedure of object;

  Assert = class
  private
    class var FIgnoreCaseDefault: Boolean;
    class function Fmt(const AExpected, AActual, AMessage: string): string; static;
    class procedure CheckRaised(const AMethod: TTestLocalMethod; const AClass: ExceptClass;
      const AExact: Boolean; const ARegex, AMessage: string); static;
  public
    class procedure Pass(const AMessage: string = ''); static;
    class procedure Fail(const AMessage: string = ''; const AErrorAddrs: Pointer = nil); static;

    class procedure AreEqual(const AExpected, AActual: string; const AIgnoreCase: Boolean; const AMessage: string = ''); overload; static;
    class procedure AreEqual(const AExpected, AActual: string; const AMessage: string = ''); overload; static;
    class procedure AreEqual(const AExpected, AActual, ATolerance: Double; const AMessage: string = ''); overload; static;
    class procedure AreEqual(const AExpected, AActual: Double; const AMessage: string = ''); overload; static;
    class procedure AreEqual(const AExpected, AActual: Integer; const AMessage: string = ''); overload; static;
    class procedure AreEqual(const AExpected, AActual: Int64; const AMessage: string = ''); overload; static;
    class procedure AreEqual(const AExpected, AActual: Cardinal; const AMessage: string = ''); overload; static;
    class procedure AreEqual(const AExpected, AActual: UInt64; const AMessage: string = ''); overload; static;
    class procedure AreEqual(const AExpected, AActual: Boolean; const AMessage: string = ''); overload; static;
    class procedure AreEqual(const AExpected, AActual: TClass; const AMessage: string = ''); overload; static;
    class procedure AreEqual(const AExpected, AActual: TGUID; const AMessage: string = ''); overload; static;
    class procedure AreEqual<T>(const AExpected, AActual: T; const AMessage: string = ''); overload;

    class procedure AreNotEqual(const AExpected, AActual: string; const AIgnoreCase: Boolean; const AMessage: string = ''); overload; static;
    class procedure AreNotEqual(const AExpected, AActual: string; const AMessage: string = ''); overload; static;
    class procedure AreNotEqual(const AExpected, AActual: Integer; const AMessage: string = ''); overload; static;
    class procedure AreNotEqual(const AExpected, AActual: Int64; const AMessage: string = ''); overload; static;
    class procedure AreNotEqual<T>(const AExpected, AActual: T; const AMessage: string = ''); overload;

    class procedure AreSame(const AExpected, AActual: TObject; const AMessage: string = ''); overload; static;
    class procedure AreSame(const AExpected, AActual: IInterface; const AMessage: string = ''); overload; static;
    class procedure AreNotSame(const AExpected, AActual: TObject; const AMessage: string = ''); overload; static;
    class procedure AreNotSame(const AExpected, AActual: IInterface; const AMessage: string = ''); overload; static;

    class procedure IsTrue(const ACondition: Boolean; const AMessage: string = ''); static;
    class procedure IsFalse(const ACondition: Boolean; const AMessage: string = ''); static;
    class procedure IsNull(const AValue: TObject; const AMessage: string = ''); overload; static;
    class procedure IsNull(const AValue: Pointer; const AMessage: string = ''); overload; static;
    class procedure IsNull(const AValue: IInterface; const AMessage: string = ''); overload; static;
    class procedure IsNotNull(const AValue: TObject; const AMessage: string = ''); overload; static;
    class procedure IsNotNull(const AValue: Pointer; const AMessage: string = ''); overload; static;
    class procedure IsNotNull(const AValue: IInterface; const AMessage: string = ''); overload; static;
    class procedure IsEmpty(const AValue: string; const AMessage: string = ''); overload; static;
    class procedure IsEmpty(const AValue: TStrings; const AMessage: string = ''); overload; static;
    class procedure IsNotEmpty(const AValue: string; const AMessage: string = ''); overload; static;
    class procedure IsNotEmpty(const AValue: TStrings; const AMessage: string = ''); overload; static;

    class procedure Contains(const AString, ASubString: string; const AIgnoreCase: Boolean; const AMessage: string = ''); overload; static;
    class procedure Contains(const AString, ASubString: string; const AMessage: string = ''); overload; static;
    class procedure Contains(const AStrings: TStrings; const ASubString: string; const AMessage: string = ''); overload; static;
    class procedure Contains<T>(const AArray: array of T; const AValue: T; const AMessage: string = ''); overload;
    class procedure DoesNotContain(const AString, ASubString: string; const AIgnoreCase: Boolean; const AMessage: string = ''); overload; static;
    class procedure DoesNotContain(const AString, ASubString: string; const AMessage: string = ''); overload; static;
    class procedure DoesNotContain<T>(const AArray: array of T; const AValue: T; const AMessage: string = ''); overload;
    class procedure StartsWith(const ASubString, AString: string; const AIgnoreCase: Boolean; const AMessage: string = ''); overload; static;
    class procedure StartsWith(const ASubString, AString: string; const AMessage: string = ''); overload; static;
    class procedure EndsWith(const ASubString, AString: string; const AIgnoreCase: Boolean; const AMessage: string = ''); overload; static;
    class procedure EndsWith(const ASubString, AString: string; const AMessage: string = ''); overload; static;
    class procedure InheritsFrom(const ADescendant, AParent: TClass; const AMessage: string = ''); static;

    class procedure WillRaise(const AMethod: TTestLocalMethod; const AExceptionClass: ExceptClass = nil; const AMessage: string = ''); overload; static;
    class procedure WillRaise(const AMethod: TTestMethod; const AExceptionClass: ExceptClass = nil; const AMessage: string = ''); overload; static;
    class procedure WillRaiseDescendant(const AMethod: TTestLocalMethod; const AExceptionClass: ExceptClass = nil; const AMessage: string = ''); static;
    class procedure WillRaiseAny(const AMethod: TTestLocalMethod; const AMessage: string = ''); overload; static;
    class procedure WillRaiseAny(const AMethod: TTestMethod; const AMessage: string = ''); overload; static;
    class procedure WillRaiseWithMessageRegex(const AMethod: TTestLocalMethod; const AExceptionClass: ExceptClass = nil;
      const ARegex: string = ''; const AMessage: string = ''); static;

    class property IgnoreCaseDefault: Boolean read FIgnoreCaseDefault write FIgnoreCaseDefault;
  end;

  // the Log of a fixture, as DUnitX gives every object (its output is not written here)
  TTestFixtureHelper = class helper for TObject
  public
    procedure Log(const AMessage: string);
    procedure Status(const AMessage: string);
  end;

  TDUnitX = class
  public
    class procedure RegisterTestFixture(const AClass: TClass; const AName: string = ''); static;
    // runs the fixtures whose name, or the name of one of their tests, contains AFilter (all with ''):
    // writes the failures and a summary, returns the number of tests failed or in error
    class function RunRegisteredTests(const AFilter: string = ''): Integer; static;
  end;

implementation

uses
  System.StrUtils, System.Math, System.URegexpr; // TRegExpr: no PCRE library to load

type
  TFixtureEntry = record
    FixtureClass: TClass;
    Name: string;
  end;

var
  GFixtures: TList<TFixtureEntry>;

{ attributes }

constructor TestFixtureAttribute.Create;
begin
  inherited Create;
end;

constructor TestFixtureAttribute.Create(const AName: string; const ADescription: string);
begin
  inherited Create;
  FName := AName;
end;

constructor TestAttribute.Create;
begin
  Create(True);
end;

constructor TestAttribute.Create(const AEnabled: Boolean);
begin
  inherited Create;
  FEnabled := AEnabled;
end;

constructor TestCaseAttribute.Create(const AName, AArgs: string; const ASeparator: string);
begin
  inherited Create;
  FName := AName;
  FArgs := AArgs.Split([ASeparator]);
end;

constructor IgnoreAttribute.Create(const AReason: string);
begin
  inherited Create;
end;

{ Assert }

class function Assert.Fmt(const AExpected, AActual, AMessage: string): string;
begin
  Result := Format('Expected %s but got %s %s', [AExpected, AActual, AMessage]);
end;

class procedure Assert.Pass(const AMessage: string);
begin
  raise ETestPass.Create(AMessage);
end;

class procedure Assert.Fail(const AMessage: string; const AErrorAddrs: Pointer);
begin
  raise ETestFailure.Create(AMessage);
end;

class procedure Assert.AreEqual(const AExpected, AActual: string; const AIgnoreCase: Boolean; const AMessage: string);
begin
  if (AIgnoreCase and not SameText(AExpected, AActual)) or (not AIgnoreCase and (AExpected <> AActual)) then
    Fail(Fmt('[' + AExpected + ']', '[' + AActual + ']', AMessage));
end;

class procedure Assert.AreEqual(const AExpected, AActual: string; const AMessage: string);
begin
  AreEqual(AExpected, AActual, FIgnoreCaseDefault, AMessage);
end;

class procedure Assert.AreEqual(const AExpected, AActual, ATolerance: Double; const AMessage: string);
begin
  if Abs(AExpected - AActual) > ATolerance then
    Fail(Fmt(FloatToStr(AExpected), FloatToStr(AActual), AMessage));
end;

class procedure Assert.AreEqual(const AExpected, AActual: Double; const AMessage: string);
begin
  AreEqual(AExpected, AActual, 0, AMessage);
end;

class procedure Assert.AreEqual(const AExpected, AActual: Integer; const AMessage: string);
begin
  if AExpected <> AActual then
    Fail(Fmt(IntToStr(AExpected), IntToStr(AActual), AMessage));
end;

class procedure Assert.AreEqual(const AExpected, AActual: Int64; const AMessage: string);
begin
  if AExpected <> AActual then
    Fail(Fmt(IntToStr(AExpected), IntToStr(AActual), AMessage));
end;

class procedure Assert.AreEqual(const AExpected, AActual: Cardinal; const AMessage: string);
begin
  if AExpected <> AActual then
    Fail(Fmt(UIntToStr(AExpected), UIntToStr(AActual), AMessage));
end;

class procedure Assert.AreEqual(const AExpected, AActual: UInt64; const AMessage: string);
begin
  if AExpected <> AActual then
    Fail(Fmt(UIntToStr(AExpected), UIntToStr(AActual), AMessage));
end;

{ TTestFixtureHelper }

procedure TTestFixtureHelper.Log(const AMessage: string);
begin
end;

procedure TTestFixtureHelper.Status(const AMessage: string);
begin
end;

class procedure Assert.AreEqual(const AExpected, AActual: Boolean; const AMessage: string);
begin
  if AExpected <> AActual then
    Fail(Fmt(BoolToStr(AExpected, True), BoolToStr(AActual, True), AMessage));
end;

class procedure Assert.AreEqual(const AExpected, AActual: TClass; const AMessage: string);
begin
  if AExpected <> AActual then
    Fail(Fmt(AExpected.ClassName, AActual.ClassName, AMessage));
end;

class procedure Assert.AreEqual(const AExpected, AActual: TGUID; const AMessage: string);
begin
  if not IsEqualGUID(AExpected, AActual) then
    Fail(Fmt(GUIDToString(AExpected), GUIDToString(AActual), AMessage));
end;

class procedure Assert.AreEqual<T>(const AExpected, AActual: T; const AMessage: string);
begin
  if not TEqualityComparer<T>.Default.Equals(AExpected, AActual) then
    Fail(Fmt(TValue.From<T>(AExpected).ToString, TValue.From<T>(AActual).ToString, AMessage));
end;

class procedure Assert.AreNotEqual(const AExpected, AActual: string; const AIgnoreCase: Boolean; const AMessage: string);
begin
  if (AIgnoreCase and SameText(AExpected, AActual)) or (not AIgnoreCase and (AExpected = AActual)) then
    Fail('Expected a value other than [' + AExpected + '] ' + AMessage);
end;

class procedure Assert.AreNotEqual(const AExpected, AActual: string; const AMessage: string);
begin
  AreNotEqual(AExpected, AActual, FIgnoreCaseDefault, AMessage);
end;

class procedure Assert.AreNotEqual(const AExpected, AActual: Integer; const AMessage: string);
begin
  if AExpected = AActual then
    Fail('Expected a value other than ' + IntToStr(AExpected) + ' ' + AMessage);
end;

class procedure Assert.AreNotEqual(const AExpected, AActual: Int64; const AMessage: string);
begin
  if AExpected = AActual then
    Fail('Expected a value other than ' + IntToStr(AExpected) + ' ' + AMessage);
end;

class procedure Assert.AreNotEqual<T>(const AExpected, AActual: T; const AMessage: string);
begin
  if TEqualityComparer<T>.Default.Equals(AExpected, AActual) then
    Fail('Expected a value other than ' + TValue.From<T>(AExpected).ToString + ' ' + AMessage);
end;

class procedure Assert.AreSame(const AExpected, AActual: TObject; const AMessage: string);
begin
  if AExpected <> AActual then
    Fail('Expected the same object ' + AMessage);
end;

class procedure Assert.AreSame(const AExpected, AActual: IInterface; const AMessage: string);
begin
  if AExpected <> AActual then
    Fail('Expected the same interface ' + AMessage);
end;

class procedure Assert.AreNotSame(const AExpected, AActual: TObject; const AMessage: string);
begin
  if AExpected = AActual then
    Fail('Expected different objects ' + AMessage);
end;

class procedure Assert.AreNotSame(const AExpected, AActual: IInterface; const AMessage: string);
begin
  if AExpected = AActual then
    Fail('Expected different interfaces ' + AMessage);
end;

class procedure Assert.IsTrue(const ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then
    Fail('Condition is False when True expected ' + AMessage);
end;

class procedure Assert.IsFalse(const ACondition: Boolean; const AMessage: string);
begin
  if ACondition then
    Fail('Condition is True when False expected ' + AMessage);
end;

class procedure Assert.IsNull(const AValue: TObject; const AMessage: string);
begin
  if AValue <> nil then
    Fail('Object is not nil ' + AMessage);
end;

class procedure Assert.IsNull(const AValue: Pointer; const AMessage: string);
begin
  if AValue <> nil then
    Fail('Pointer is not nil ' + AMessage);
end;

class procedure Assert.IsNull(const AValue: IInterface; const AMessage: string);
begin
  if AValue <> nil then
    Fail('Interface is not nil ' + AMessage);
end;

class procedure Assert.IsNotNull(const AValue: TObject; const AMessage: string);
begin
  if AValue = nil then
    Fail('Object is nil ' + AMessage);
end;

class procedure Assert.IsNotNull(const AValue: Pointer; const AMessage: string);
begin
  if AValue = nil then
    Fail('Pointer is nil ' + AMessage);
end;

class procedure Assert.IsNotNull(const AValue: IInterface; const AMessage: string);
begin
  if AValue = nil then
    Fail('Interface is nil ' + AMessage);
end;

class procedure Assert.IsEmpty(const AValue: string; const AMessage: string);
begin
  if AValue <> '' then
    Fail('String [' + AValue + '] is not empty ' + AMessage);
end;

class procedure Assert.IsEmpty(const AValue: TStrings; const AMessage: string);
begin
  if AValue.Count > 0 then
    Fail('List is not empty ' + AMessage);
end;

class procedure Assert.IsNotEmpty(const AValue: string; const AMessage: string);
begin
  if AValue = '' then
    Fail('String is empty ' + AMessage);
end;

class procedure Assert.IsNotEmpty(const AValue: TStrings; const AMessage: string);
begin
  if AValue.Count = 0 then
    Fail('List is empty ' + AMessage);
end;

class procedure Assert.Contains(const AString, ASubString: string; const AIgnoreCase: Boolean; const AMessage: string);
begin
  if (AIgnoreCase and not ContainsText(AString, ASubString)) or (not AIgnoreCase and not AString.Contains(ASubString)) then
    Fail('[' + AString + '] does not contain [' + ASubString + '] ' + AMessage);
end;

class procedure Assert.Contains(const AString, ASubString: string; const AMessage: string);
begin
  Contains(AString, ASubString, FIgnoreCaseDefault, AMessage);
end;

class procedure Assert.Contains(const AStrings: TStrings; const ASubString: string; const AMessage: string);
begin
  Contains(AStrings.Text, ASubString, FIgnoreCaseDefault, AMessage);
end;

class procedure Assert.Contains<T>(const AArray: array of T; const AValue: T; const AMessage: string);
var
  LItem: T;
begin
  for LItem in AArray do
    if TEqualityComparer<T>.Default.Equals(LItem, AValue) then
      Exit;
  Fail('Value not found ' + AMessage);
end;

class procedure Assert.DoesNotContain(const AString, ASubString: string; const AIgnoreCase: Boolean; const AMessage: string);
begin
  if (AIgnoreCase and ContainsText(AString, ASubString)) or (not AIgnoreCase and AString.Contains(ASubString)) then
    Fail('[' + AString + '] contains [' + ASubString + '] ' + AMessage);
end;

class procedure Assert.DoesNotContain(const AString, ASubString: string; const AMessage: string);
begin
  DoesNotContain(AString, ASubString, FIgnoreCaseDefault, AMessage);
end;

class procedure Assert.DoesNotContain<T>(const AArray: array of T; const AValue: T; const AMessage: string);
var
  LItem: T;
begin
  for LItem in AArray do
    if TEqualityComparer<T>.Default.Equals(LItem, AValue) then
      Fail('Value found ' + AMessage);
end;

class procedure Assert.StartsWith(const ASubString, AString: string; const AIgnoreCase: Boolean; const AMessage: string);
begin
  if (AIgnoreCase and not StartsText(ASubString, AString)) or (not AIgnoreCase and not AString.StartsWith(ASubString)) then
    Fail('[' + AString + '] does not start with [' + ASubString + '] ' + AMessage);
end;

class procedure Assert.StartsWith(const ASubString, AString: string; const AMessage: string);
begin
  StartsWith(ASubString, AString, FIgnoreCaseDefault, AMessage);
end;

class procedure Assert.EndsWith(const ASubString, AString: string; const AIgnoreCase: Boolean; const AMessage: string);
begin
  if (AIgnoreCase and not EndsText(ASubString, AString)) or (not AIgnoreCase and not AString.EndsWith(ASubString)) then
    Fail('[' + AString + '] does not end with [' + ASubString + '] ' + AMessage);
end;

class procedure Assert.EndsWith(const ASubString, AString: string; const AMessage: string);
begin
  EndsWith(ASubString, AString, FIgnoreCaseDefault, AMessage);
end;

class procedure Assert.InheritsFrom(const ADescendant, AParent: TClass; const AMessage: string);
begin
  if (ADescendant = nil) or (AParent = nil) or not ADescendant.InheritsFrom(AParent) then
    Fail('Class does not inherit from the expected one ' + AMessage);
end;

class procedure Assert.CheckRaised(const AMethod: TTestLocalMethod; const AClass: ExceptClass;
  const AExact: Boolean; const ARegex, AMessage: string);
begin
  try
    AMethod();
  except
    on E: ETestFailure do
      raise;
    on E: Exception do
    begin
      // as DUnitX: WillRaise wants that very class, WillRaiseDescendant accepts its descendants
      if Assigned(AClass) and ((AExact and (E.ClassType <> AClass)) or not (E is AClass)) then
        Fail(Format('Expected %s but %s was raised (%s) %s', [AClass.ClassName, E.ClassName, E.Message, AMessage]));
      if (ARegex <> '') and not ExecRegExpr(ARegex, E.Message) then
        Fail(Format('Message [%s] does not match [%s] %s', [E.Message, ARegex, AMessage]));
      Exit;
    end;
  end;
  Fail('No exception raised ' + AMessage);
end;

class procedure Assert.WillRaise(const AMethod: TTestLocalMethod; const AExceptionClass: ExceptClass; const AMessage: string);
begin
  CheckRaised(AMethod, AExceptionClass, True, '', AMessage);
end;

class procedure Assert.WillRaise(const AMethod: TTestMethod; const AExceptionClass: ExceptClass; const AMessage: string);
begin
  CheckRaised(procedure begin AMethod(); end, AExceptionClass, True, '', AMessage);
end;

class procedure Assert.WillRaiseDescendant(const AMethod: TTestLocalMethod; const AExceptionClass: ExceptClass; const AMessage: string);
begin
  CheckRaised(AMethod, AExceptionClass, False, '', AMessage);
end;

class procedure Assert.WillRaiseAny(const AMethod: TTestLocalMethod; const AMessage: string);
begin
  CheckRaised(AMethod, nil, False, '', AMessage);
end;

class procedure Assert.WillRaiseAny(const AMethod: TTestMethod; const AMessage: string);
begin
  CheckRaised(procedure begin AMethod(); end, nil, False, '', AMessage);
end;

class procedure Assert.WillRaiseWithMessageRegex(const AMethod: TTestLocalMethod; const AExceptionClass: ExceptClass;
  const ARegex: string; const AMessage: string);
begin
  CheckRaised(AMethod, AExceptionClass, True, ARegex, AMessage);
end;

{ TDUnitX }

class procedure TDUnitX.RegisterTestFixture(const AClass: TClass; const AName: string);
var
  LEntry: TFixtureEntry;
begin
  LEntry.FixtureClass := AClass;
  LEntry.Name := AName;
  GFixtures.Add(LEntry);
end;

function ArgValue(const AArg: string; const AType: TRttiType): TValue;
var
  LArg: string;
begin
  LArg := AArg.Trim;
  case AType.TypeKind of
    tkInteger: Result := TValue.From<Integer>(StrToInt(LArg));
    tkInt64: Result := TValue.From<Int64>(StrToInt64(LArg));
    tkFloat: Result := TValue.From<Double>(StrToFloat(LArg, TFormatSettings.Invariant));
    tkEnumeration: Result := TValue.FromOrdinal(AType.Handle, GetEnumValue(AType.Handle, LArg));
  else
    Result := TValue.From<string>(AArg);
  end;
end;

// where the exception was raised, with line numbers when built with -gl
function BackTrace: string;
var
  LFrames: PCodePointer;
  LIndex: Integer;
begin
  Result := sLineBreak + '     ' + BackTraceStrFunc(ExceptAddr);
  LFrames := ExceptFrames;
  for LIndex := 0 to Min(ExceptFrameCount, 8) - 1 do
    Result := Result + sLineBreak + '     ' + BackTraceStrFunc(LFrames[LIndex]);
end;

function FindAttr(const AObject: TRttiObject; const AClass: TClass): TCustomAttribute;
begin
  for Result in AObject.GetAttributes do
    if Result is AClass then
      Exit;
  Result := nil;
end;

function HasAttr(const AObject: TRttiObject; const AClass: TClass): Boolean;
begin
  Result := Assigned(FindAttr(AObject, AClass));
end;

class function TDUnitX.RunRegisteredTests(const AFilter: string): Integer;
var
  LContext: TRttiContext;
  LPassed, LFailed, LErrors, LIgnored: Integer;
  LVerbose: Boolean; // MARS_TESTS_VERBOSE=1: one line per test passed too (to compare with the Delphi suite)

  procedure RunOne(const AFixture: TObject; const ASetup, ATearDown: TArray<TRttiMethod>;
    const AMethod: TRttiMethod; const AArgs: array of TValue; const AName: string);
  var
    LMethod: TRttiMethod;
    LError: string;
    LTestStart: TDateTime;
  begin
    LError := '';
    LTestStart := Now;
    // verbose: the name before the test too, flushed, so a crash (no exception, e.g. an abort) says where it was
    if LVerbose then
    begin
      Writeln('RUN   ' + AName);
      Flush(Output);
    end;
    try
      try
        for LMethod in ASetup do
          LMethod.Invoke(AFixture, []);
        AMethod.Invoke(AFixture, AArgs);
      finally
        for LMethod in ATearDown do
          LMethod.Invoke(AFixture, []);
      end;
    except
      on E: ETestPass do // passed, with a reason worth seeing (i.e. what was not tested)
        if E.Message <> '' then
          Writeln('NOTE  ' + AName + ': ' + E.Message);
      on E: ETestFailure do
      begin
        Inc(LFailed);
        LError := 'FAIL  ' + AName + sLineBreak + '      ' + E.Message;
      end;
      on E: Exception do
      begin
        Inc(LErrors);
        LError := 'ERROR ' + AName + sLineBreak + '      ' + E.ClassName + ': ' + E.Message + BackTrace;
      end;
    end;
    if LError = '' then
    begin
      Inc(LPassed);
      if LVerbose then
        Writeln('PASS  ' + AName);
    end
    else
      Writeln(LError);
    // tests over a second, to see where a slow run spends its time
    if (Now - LTestStart) * SecsPerDay >= 1 then
      Writeln(Format('SLOW  %s (%.1f s)', [AName, (Now - LTestStart) * SecsPerDay]));
  end;

var
  LEntry: TFixtureEntry;
  LType: TRttiType;
  LMethod: TRttiMethod;
  LAttribute: TCustomAttribute;
  LFixture: TObject;
  LFixtureName, LTestName: string;
  LSetup, LTearDown, LSetupFixture, LTearDownFixture, LTests: TArray<TRttiMethod>;
  LParams: TArray<TRttiParameter>;
  LArgs: TArray<TValue>;
  LIndex: Integer;
  LStart: TDateTime;
begin
  LPassed := 0; LFailed := 0; LErrors := 0; LIgnored := 0;
  LVerbose := GetEnvironmentVariable('MARS_TESTS_VERBOSE') = '1';
  LStart := Now;
  LContext := TRttiContext.Create;
  for LEntry in GFixtures do
  begin
    LType := LContext.GetType(LEntry.FixtureClass);
    LFixtureName := LEntry.Name;
    if LFixtureName = '' then
      for LAttribute in LType.GetAttributes do
        if LAttribute is TestFixtureAttribute then
          LFixtureName := TestFixtureAttribute(LAttribute).Name;
    if LFixtureName = '' then
      LFixtureName := LEntry.FixtureClass.ClassName;

    LSetup := []; LTearDown := []; LSetupFixture := []; LTearDownFixture := []; LTests := [];
    for LMethod in LType.GetMethods do
    begin
      if HasAttr(LMethod, SetupAttribute) then LSetup := LSetup + [LMethod]
      else if HasAttr(LMethod, TearDownAttribute) then LTearDown := LTearDown + [LMethod]
      else if HasAttr(LMethod, SetupFixtureAttribute) then LSetupFixture := LSetupFixture + [LMethod]
      else if HasAttr(LMethod, TearDownFixtureAttribute) then LTearDownFixture := LTearDownFixture + [LMethod]
      else if HasAttr(LMethod, TestAttribute) or HasAttr(LMethod, TestCaseAttribute) then
        LTests := LTests + [LMethod];
    end;
    if AFilter <> '' then
      for LIndex := High(LTests) downto 0 do
        if not ContainsText(LFixtureName + '.' + LTests[LIndex].Name, AFilter) then
          Delete(LTests, LIndex, 1);
    if Length(LTests) = 0 then
      Continue;

    LFixture := LEntry.FixtureClass.Create;
    try
      try
        for LMethod in LSetupFixture do
          LMethod.Invoke(LFixture, []);
        for LMethod in LTests do
        begin
          LTestName := LFixtureName + '.' + LMethod.Name;
          if HasAttr(LMethod, IgnoreAttribute)
            or (HasAttr(LMethod, TestAttribute) and not TestAttribute(FindAttr(LMethod, TestAttribute)).Enabled) then
          begin
            Inc(LIgnored);
            if LVerbose then
              Writeln('IGNOR ' + LTestName);
            Continue;
          end;
          if HasAttr(LMethod, TestCaseAttribute) then
          begin
            LParams := LMethod.GetParameters;
            for LAttribute in LMethod.GetAttributes do
              if LAttribute is TestCaseAttribute then
              begin
                SetLength(LArgs, Length(LParams));
                for LIndex := 0 to High(LParams) do
                  LArgs[LIndex] := ArgValue(TestCaseAttribute(LAttribute).Args[LIndex], LParams[LIndex].ParamType);
                RunOne(LFixture, LSetup, LTearDown, LMethod, LArgs,
                  LTestName + '.' + TestCaseAttribute(LAttribute).Name);
              end;
          end
          else
            RunOne(LFixture, LSetup, LTearDown, LMethod, [], LTestName);
        end;
      finally
        for LMethod in LTearDownFixture do
          LMethod.Invoke(LFixture, []);
      end;
    except
      on E: Exception do
      begin
        Inc(LErrors);
        Writeln('ERROR ' + LFixtureName + ' (fixture setup or teardown)' + sLineBreak + '      '
          + E.ClassName + ': ' + E.Message);
      end;
    end;
    LFixture.Free;
  end;
  Writeln(Format('%d tests: %d passed, %d failed, %d errors, %d ignored (%.1f s)',
    [LPassed + LFailed + LErrors + LIgnored, LPassed, LFailed, LErrors, LIgnored, (Now - LStart) * SecsPerDay]));
  Result := LFailed + LErrors;
end;

initialization
  GFixtures := TList<TFixtureEntry>.Create;
  Assert.IgnoreCaseDefault := True; // as DUnitX

finalization
  GFixtures.Free;

end.
