unit Tests.Rtti;

{$I MARS.inc}

// What MARS asks of the RTTI and of the anonymous methods of the compiler, checked the same way on Delphi and
// on FPC (trunk moves: these tests say where). TRttiMethod.Invoke (resources, routes, MCP tools) with records of
// every shape the calling conventions of Win64, x86_64 SysV and aarch64 treat apart, scalars, many arguments,
// results, callbacks, constructors and virtual methods; TValue round trips and record fields through RTTI;
// closures (capture, lifetime, threads, inside a TValue); the RTL behaviours MARS works around under FPC
// (Utils/FPC/README.md).

interface

uses
  {$IFDEF FPC}MARS.FPC.Compat, {$ENDIF}System.Classes, System.SysUtils, System.Rtti, System.TypInfo
, DUnitX.TestFramework
;

{$I MARS.FPC.RTTI.inc}

type
  TR1 = record A: Byte; end;
  TR3 = record A, B, C: Byte; end;                  // odd size: by reference on Win64
  TR4 = record A: Integer; end;
  TR8 = record A, B: Integer; end;
  TR12 = record A, B, C: Integer; end;              // two registers on x86_64 and aarch64, by reference on Win64
  TR16 = record A, B: Int64; end;
  TR24 = record A, B, C: Int64; end;                // in memory everywhere
  TRD2 = record A, B: Double; end;                  // two float registers (HFA on aarch64)
  TRD4 = record A, B, C, D: Double; end;            // HFA of 32 bytes on aarch64, memory on x86_64
  TRS3 = record A, B, C: Single; end;               // HFA of Single on aarch64
  TRMix = record A: Integer; B: Double; end;        // an integer and a float register on x86_64
  TRStr = record A: string; end;                    // managed, 8 bytes
  TRIntStr = record A: Integer; B: string; end;     // managed, 16 bytes (FPC aarch64 passed it by reference)
  TRBig = record A: string; B: Integer; C: Double; D: TArray<Integer>; E: string; end;

  TInvokeEnum = (ieZero, ieOne, ieTwo);
  TInvokeSet = set of TInvokeEnum;

  TInvokeBase = class
  public
    function Who: string; virtual;
    function WhoWith(const R: TRIntStr; const N: Integer): string; virtual;
  end;

  TInvokeTarget = class(TInvokeBase)
  private
    FLast: string;
  public
    constructor Create; overload;
    constructor Create(const AName: string; const R: TRIntStr); overload;
    function Who: string; override;
    function WhoWith(const R: TRIntStr; const N: Integer): string; override;

    // const record, then arguments after it: they must not shift
    function CR1(const A: TR1; const N: Integer; const S: string; const F: Double): string;
    function CR3(const A: TR3; const N: Integer; const S: string; const F: Double): string;
    function CR4(const A: TR4; const N: Integer; const S: string; const F: Double): string;
    function CR8(const A: TR8; const N: Integer; const S: string; const F: Double): string;
    function CR12(const A: TR12; const N: Integer; const S: string; const F: Double): string;
    function CR16(const A: TR16; const N: Integer; const S: string; const F: Double): string;
    function CR24(const A: TR24; const N: Integer; const S: string; const F: Double): string;
    function CRD2(const A: TRD2; const N: Integer; const S: string; const F: Double): string;
    function CRD4(const A: TRD4; const N: Integer; const S: string; const F: Double): string;
    function CRS3(const A: TRS3; const N: Integer; const S: string; const F: Double): string;
    function CRMix(const A: TRMix; const N: Integer; const S: string; const F: Double): string;
    function CRStr(const A: TRStr; const N: Integer; const S: string; const F: Double): string;
    function CRIntStr(const A: TRIntStr; const N: Integer; const S: string; const F: Double): string;
    function CRBig(const A: TRBig; const N: Integer; const S: string; const F: Double): string;
    // record by value between two arguments, and as the result
    function VR1(const N: Integer; A: TR1; const S: string): TR1;
    function VR3(const N: Integer; A: TR3; const S: string): TR3;
    function VR4(const N: Integer; A: TR4; const S: string): TR4;
    function VR8(const N: Integer; A: TR8; const S: string): TR8;
    function VR12(const N: Integer; A: TR12; const S: string): TR12;
    function VR16(const N: Integer; A: TR16; const S: string): TR16;
    function VR24(const N: Integer; A: TR24; const S: string): TR24;
    function VRD2(const N: Integer; A: TRD2; const S: string): TRD2;
    function VRD4(const N: Integer; A: TRD4; const S: string): TRD4;
    function VRS3(const N: Integer; A: TRS3; const S: string): TRS3;
    function VRMix(const N: Integer; A: TRMix; const S: string): TRMix;
    function VRStr(const N: Integer; A: TRStr; const S: string): TRStr;
    function VRIntStr(const N: Integer; A: TRIntStr; const S: string): TRIntStr;
    function VRBig(const N: Integer; A: TRBig; const S: string): TRBig;

    function Scalars(const ABool: Boolean; const AByte: Byte; const AWord: Word; const AInt: Integer;
      const AInt64: Int64; const AUInt64: UInt64; const ACurr: Currency; const ASingle: Single;
      const ADouble: Double; const AStr: string; const AEnum: TInvokeEnum;
      const ASet: TInvokeSet; const ADate: TDateTime; const AVar: Variant; const AObj: TObject;
      const AIntf: IInterface; const AArr: TArray<string>): string;
    // FPC Win64: the native Invoke (x86_64/invoke.inc) has no case for tkChar, tkWChar, tkUChar
    function Chars(const AWide: Char; const AAnsi: AnsiChar; const N: Integer): string;
    // more than the registers of every platform, integers and floats interleaved
    function Many(I1: Integer; F1: Double; I2: Integer; F2: Double; I3: Integer; F3: Double;
      I4: Integer; F4: Double; I5: Integer; F5: Double; I6: Integer; F6: Double; I7: Integer; F7: Double;
      I8: Integer; F8: Double; I9: Integer; F9: Double; I10: Integer; F10: Double): string;

    function RBool: Boolean;
    function RInt64: Int64;
    function RUInt64: UInt64;
    function RCurr: Currency;
    function RSingle: Single;
    function RDouble: Double;
    function RChar: Char;
    function RStr: string;
    function REnum: TInvokeEnum;
    function RSet: TInvokeSet;
    function RArr: TArray<string>;
    function RVar: Variant;
    function RIntf: IInterface;
    function RObj: TObject;

    function Apply(const AFunc: TFunc<Integer, Integer>; const AValue: Integer): Integer;
    function MakeAdder(const AStep: Integer): TFunc<Integer, Integer>;
    procedure Fire(const AEvent: TNotifyEvent);

    property Last: string read FLast;
  end;

  [TestFixture('RTTI: Invoke')]
  TMARSRttiInvokeTest = class(TObject)
  private
    FFired: TObject;
    procedure Fired(Sender: TObject);
  public
    [Test] procedure Records;
    [Test] procedure ScalarArguments;
    [Test] procedure CharArguments;
    [Test] procedure ManyArguments;
    [Test] procedure Results;
    [Test] procedure Callbacks;
    [Test] procedure VirtualMethods;
    [Test] procedure Constructors;
  end;

  [TestFixture('RTTI: TValue')]
  TMARSRttiTValueTest = class(TObject)
  public
    [Test] procedure Scalars;
    [Test] procedure RecordsAreCopies;
    [Test] procedure ObjectsAndClasses;
    [Test] procedure DynamicArrays;
    [Test] procedure RecordFields;
    [Test] procedure Empty;
  end;

  [TestFixture('RTTI: anonymous methods')]
  TMARSAnonymousMethodsTest = class(TObject)
  private
    FName: string;
    function NameOf: string;
  public
    [Test] procedure CaptureByReference;
    [Test] procedure OutliveTheirFrame;
    [Test] procedure SharedLoopVariable;
    [Test] procedure Nested;
    [Test] procedure CapturedRecord;
    [Test] procedure MethodAsReference;
    [Test] procedure InsideATValue;
    [Test] procedure CalledFromAnotherThread;
    [Test] procedure ReleaseWhatTheyCapture;
  end;

  [TestFixture('RTTI: RTL behaviours MARS relies on')]
  TMARSRtlBehavioursTest = class(TObject)
  public
    [Test] procedure InvalidJSONIsNil;
    [Test] procedure JSONPath;
    [Test] procedure JSONInt64;
    [Test] procedure NonASCIIJSON;
    [Test] procedure HTMLEncode;
    [Test] procedure LocalTimeZone;
  end;

implementation

uses
  System.Variants, System.DateUtils, System.JSON
, MARS.Core.JSON, MARS.Core.Utils, MARS.Rtti.Utils;

const
  TEXT = 'apr' + #$E8 + 's ' + #$20AC; // non-ASCII text, built from code points (no source encoding involved)

function F(const AValue: Double): string;
begin
  Result := FloatToStr(AValue);
end;

function Tail(const N: Integer; const S: string; const AFloat: Double): string;
begin
  Result := '|' + IntToStr(N) + '|' + S + '|' + F(AFloat);
end;

function Show(const R: TR1): string; overload;
begin
  Result := IntToStr(R.A);
end;

function Show(const R: TR3): string; overload;
begin
  Result := IntToStr(R.A) + ',' + IntToStr(R.B) + ',' + IntToStr(R.C);
end;

function Show(const R: TR4): string; overload;
begin
  Result := IntToStr(R.A);
end;

function Show(const R: TR8): string; overload;
begin
  Result := IntToStr(R.A) + ',' + IntToStr(R.B);
end;

function Show(const R: TR12): string; overload;
begin
  Result := IntToStr(R.A) + ',' + IntToStr(R.B) + ',' + IntToStr(R.C);
end;

function Show(const R: TR16): string; overload;
begin
  Result := IntToStr(R.A) + ',' + IntToStr(R.B);
end;

function Show(const R: TR24): string; overload;
begin
  Result := IntToStr(R.A) + ',' + IntToStr(R.B) + ',' + IntToStr(R.C);
end;

function Show(const R: TRD2): string; overload;
begin
  Result := F(R.A) + ',' + F(R.B);
end;

function Show(const R: TRD4): string; overload;
begin
  Result := F(R.A) + ',' + F(R.B) + ',' + F(R.C) + ',' + F(R.D);
end;

function Show(const R: TRS3): string; overload;
begin
  Result := F(R.A) + ',' + F(R.B) + ',' + F(R.C);
end;

function Show(const R: TRMix): string; overload;
begin
  Result := IntToStr(R.A) + ',' + F(R.B);
end;

function Show(const R: TRStr): string; overload;
begin
  Result := R.A;
end;

function Show(const R: TRIntStr): string; overload;
begin
  Result := IntToStr(R.A) + ',' + R.B;
end;

function Show(const R: TRBig): string; overload;
var
  LItem: Integer;
begin
  Result := R.A + ',' + IntToStr(R.B) + ',' + F(R.C) + ',[';
  for LItem in R.D do
    Result := Result + IntToStr(LItem) + ';';
  Result := Result + '],' + R.E;
end;

type
  TInvokeShape<R> = class
  public
    // invokes C<suffix> and V<suffix> of TInvokeTarget with AValue; AShown is Show(AValue)
    class procedure Check(const ASuffix: string; const AValue: R; const AShown: string);
  end;

class procedure TInvokeShape<R>.Check(const ASuffix: string; const AValue: R; const AShown: string);
var
  LContext: TRttiContext;
  LType: TRttiType;
  LTarget: TInvokeTarget;
  LArgs: TArray<TValue>;
  LFloat: Double;
  LResult: TValue;
begin
  LContext := TRttiContext.Create;
  LType := LContext.GetType(TInvokeTarget);
  LTarget := TInvokeTarget.Create;
  try
    LFloat := 2.5; // a variable: no float literal in TValue.From (FPC aarch64, internal error 2006111510)
    SetLength(LArgs, 4);
    LArgs[0] := TValue.From<R>(AValue);
    LArgs[1] := TValue.From<Integer>(42);
    LArgs[2] := TValue.From<string>(TEXT);
    LArgs[3] := TValue.From<Double>(LFloat);
    Assert.AreEqual(AShown + Tail(42, TEXT, LFloat),
      TRttiHelper.Invoke(LType.GetMethod('C' + ASuffix), LTarget, LArgs).AsString, 'const ' + ASuffix);

    SetLength(LArgs, 3);
    LArgs[0] := TValue.From<Integer>(7);
    LArgs[1] := TValue.From<R>(AValue);
    LArgs[2] := TValue.From<string>(TEXT);
    LResult := TRttiHelper.Invoke(LType.GetMethod('V' + ASuffix), LTarget, LArgs);
    Assert.AreEqual('7|' + TEXT, LTarget.Last, 'arguments around ' + ASuffix + ' by value');
    Assert.IsTrue(LResult.TypeInfo = TypeInfo(R), 'type of the result ' + ASuffix);

    // the result, as an argument again
    SetLength(LArgs, 4);
    LArgs[0] := LResult;
    LArgs[1] := TValue.From<Integer>(-1);
    LArgs[2] := TValue.From<string>('');
    LArgs[3] := TValue.From<Double>(LFloat);
{$IF Defined(LINUX64) and not Defined(FPC)}
    // Delphi Linux64: TRttiMethod.Invoke reads the Double of a record of an integer and a Double returned in
    // registers (RAX and XMM0 in the SysV ABI) from the wrong register: garbage (a bug of the Delphi RTL,
    // https://embt.atlassian.net/servicedesk/customer/portal/1/RSS-6574)
    if ASuffix <> 'RMix' then
{$ENDIF}
    Assert.AreEqual(AShown + Tail(-1, '', LFloat),
      TRttiHelper.Invoke(LType.GetMethod('C' + ASuffix), LTarget, LArgs).AsString, 'result ' + ASuffix);
  finally
    LTarget.Free;
  end;
end;

function InvokeByName(const AName: string; const AArgs: TArray<TValue>): TValue;
var
  LContext: TRttiContext;
  LTarget: TInvokeTarget;
begin
  LContext := TRttiContext.Create;
  LTarget := TInvokeTarget.Create;
  try
    Result := TRttiHelper.Invoke(LContext.GetType(TInvokeTarget).GetMethod(AName), LTarget, AArgs);
  finally
    LTarget.Free;
  end;
end;

var
  GTrackedDestroyed: Integer;

function InvokedInterface: IInterface;
begin
  Result := InvokeByName('RIntf', nil).AsInterface;
end;

type
  TTracked = class(TInterfacedObject)
  public
    destructor Destroy; override;
  end;

destructor TTracked.Destroy;
begin
  Inc(GTrackedDestroyed);
  inherited;
end;

{ TInvokeBase }

function TInvokeBase.Who: string;
begin
  Result := 'base';
end;

function TInvokeBase.WhoWith(const R: TRIntStr; const N: Integer): string;
begin
  Result := 'base:' + Show(R) + ':' + IntToStr(N);
end;

{ TInvokeTarget }

constructor TInvokeTarget.Create;
begin
  inherited Create;
end;

constructor TInvokeTarget.Create(const AName: string; const R: TRIntStr);
begin
  inherited Create;
  FLast := AName + ':' + Show(R);
end;

function TInvokeTarget.Who: string;
begin
  Result := 'target';
end;

function TInvokeTarget.WhoWith(const R: TRIntStr; const N: Integer): string;
begin
  Result := 'target:' + Show(R) + ':' + IntToStr(N);
end;

function TInvokeTarget.CR1(const A: TR1; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CR3(const A: TR3; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CR4(const A: TR4; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CR8(const A: TR8; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CR12(const A: TR12; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CR16(const A: TR16; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CR24(const A: TR24; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CRD2(const A: TRD2; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CRD4(const A: TRD4; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CRS3(const A: TRS3; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CRMix(const A: TRMix; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CRStr(const A: TRStr; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CRIntStr(const A: TRIntStr; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.CRBig(const A: TRBig; const N: Integer; const S: string; const F: Double): string;
begin
  Result := Show(A) + Tail(N, S, F);
end;

function TInvokeTarget.VR1(const N: Integer; A: TR1; const S: string): TR1;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VR3(const N: Integer; A: TR3; const S: string): TR3;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VR4(const N: Integer; A: TR4; const S: string): TR4;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VR8(const N: Integer; A: TR8; const S: string): TR8;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VR12(const N: Integer; A: TR12; const S: string): TR12;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VR16(const N: Integer; A: TR16; const S: string): TR16;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VR24(const N: Integer; A: TR24; const S: string): TR24;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VRD2(const N: Integer; A: TRD2; const S: string): TRD2;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VRD4(const N: Integer; A: TRD4; const S: string): TRD4;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VRS3(const N: Integer; A: TRS3; const S: string): TRS3;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VRMix(const N: Integer; A: TRMix; const S: string): TRMix;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VRStr(const N: Integer; A: TRStr; const S: string): TRStr;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VRIntStr(const N: Integer; A: TRIntStr; const S: string): TRIntStr;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.VRBig(const N: Integer; A: TRBig; const S: string): TRBig;
begin
  FLast := IntToStr(N) + '|' + S;
  Result := A;
end;

function TInvokeTarget.Scalars(const ABool: Boolean; const AByte: Byte; const AWord: Word; const AInt: Integer;
  const AInt64: Int64; const AUInt64: UInt64; const ACurr: Currency; const ASingle: Single;
  const ADouble: Double; const AStr: string; const AEnum: TInvokeEnum;
  const ASet: TInvokeSet; const ADate: TDateTime; const AVar: Variant; const AObj: TObject;
  const AIntf: IInterface; const AArr: TArray<string>): string;
begin
  Result := BoolToStr(ABool, True) + '|' + IntToStr(AByte) + '|' + IntToStr(AWord) + '|' + IntToStr(AInt)
    + '|' + IntToStr(AInt64) + '|' + UIntToStr(AUInt64) + '|' + CurrToStr(ACurr) + '|' + F(ASingle)
    + '|' + F(ADouble) + '|' + AStr + '|' + IntToStr(Ord(AEnum))
    + '|' + BoolToStr(ieTwo in ASet, True) + BoolToStr(ieOne in ASet, True)
    + '|' + F(ADate) + '|' + VarToStr(AVar) + '|' + string(AObj.ClassName) + '|' + BoolToStr(Assigned(AIntf), True)
    + '|' + IntToStr(Length(AArr)) + AArr[High(AArr)];
end;

function TInvokeTarget.Chars(const AWide: Char; const AAnsi: AnsiChar; const N: Integer): string;
begin
  Result := IntToStr(Ord(AWide)) + '|' + IntToStr(Ord(AAnsi)) + '|' + IntToStr(N);
end;

function TInvokeTarget.Many(I1: Integer; F1: Double; I2: Integer; F2: Double; I3: Integer; F3: Double;
  I4: Integer; F4: Double; I5: Integer; F5: Double; I6: Integer; F6: Double; I7: Integer; F7: Double;
  I8: Integer; F8: Double; I9: Integer; F9: Double; I10: Integer; F10: Double): string;
begin
  Result := IntToStr(I1 + 2 * I2 + 3 * I3 + 4 * I4 + 5 * I5 + 6 * I6 + 7 * I7 + 8 * I8 + 9 * I9 + 10 * I10)
    + '|' + F(F1 + 2 * F2 + 3 * F3 + 4 * F4 + 5 * F5 + 6 * F6 + 7 * F7 + 8 * F8 + 9 * F9 + 10 * F10)
    + '|' + IntToStr(I10) + '|' + F(F10);
end;

function TInvokeTarget.RBool: Boolean;
begin
  Result := True;
end;

function TInvokeTarget.RInt64: Int64;
begin
  Result := -5000000000;
end;

function TInvokeTarget.RUInt64: UInt64;
begin
  Result := UInt64($F000000000000001);
end;

function TInvokeTarget.RCurr: Currency;
begin
  Result := 12.3456;
end;

function TInvokeTarget.RSingle: Single;
begin
  Result := 1.5;
end;

function TInvokeTarget.RDouble: Double;
begin
  Result := -0.125;
end;

function TInvokeTarget.RChar: Char;
begin
  Result := #$20AC;
end;

function TInvokeTarget.RStr: string;
begin
  Result := TEXT;
end;

function TInvokeTarget.REnum: TInvokeEnum;
begin
  Result := ieTwo;
end;

function TInvokeTarget.RSet: TInvokeSet;
begin
  Result := [ieZero, ieTwo];
end;

function TInvokeTarget.RArr: TArray<string>;
begin
  SetLength(Result, 2);
  Result[0] := 'a';
  Result[1] := TEXT;
end;

function TInvokeTarget.RVar: Variant;
begin
  Result := 'v' + TEXT;
end;

function TInvokeTarget.RIntf: IInterface;
begin
  Result := TTracked.Create;
end;

function TInvokeTarget.RObj: TObject;
begin
  Result := TStringList.Create;
end;

function TInvokeTarget.Apply(const AFunc: TFunc<Integer, Integer>; const AValue: Integer): Integer;
begin
  Result := AFunc(AValue);
end;

function TInvokeTarget.MakeAdder(const AStep: Integer): TFunc<Integer, Integer>;
begin
  Result :=
    function (AValue: Integer): Integer
    begin
      Result := AValue + AStep;
    end;
end;

procedure TInvokeTarget.Fire(const AEvent: TNotifyEvent);
begin
  AEvent(Self);
end;

{ TMARSRttiInvokeTest }

procedure TMARSRttiInvokeTest.Fired(Sender: TObject);
begin
  FFired := Sender;
end;

procedure TMARSRttiInvokeTest.Records;
var
  L1: TR1; L3: TR3; L4: TR4; L8: TR8; L12: TR12; L16: TR16; L24: TR24;
  LD2: TRD2; LD4: TRD4; LS3: TRS3; LMix: TRMix; LStr: TRStr; LIntStr: TRIntStr; LBig: TRBig;
begin
  L1.A := 200;
  TInvokeShape<TR1>.Check('R1', L1, Show(L1));
  L3.A := 1; L3.B := 2; L3.C := 3;
  TInvokeShape<TR3>.Check('R3', L3, Show(L3));
  L4.A := -5;
  TInvokeShape<TR4>.Check('R4', L4, Show(L4));
  L8.A := 1; L8.B := -2;
  TInvokeShape<TR8>.Check('R8', L8, Show(L8));
  L12.A := 1; L12.B := 2; L12.C := -3;
  TInvokeShape<TR12>.Check('R12', L12, Show(L12));
  L16.A := 5000000000; L16.B := -3;
  TInvokeShape<TR16>.Check('R16', L16, Show(L16));
  L24.A := 1; L24.B := -5000000000; L24.C := 3;
  TInvokeShape<TR24>.Check('R24', L24, Show(L24));
  LD2.A := 0.5; LD2.B := -1.25;
  TInvokeShape<TRD2>.Check('RD2', LD2, Show(LD2));
  LD4.A := 0.5; LD4.B := 1.5; LD4.C := 2.5; LD4.D := -3.5;
  TInvokeShape<TRD4>.Check('RD4', LD4, Show(LD4));
  LS3.A := 0.5; LS3.B := 1.5; LS3.C := -2.5;
  TInvokeShape<TRS3>.Check('RS3', LS3, Show(LS3));
  LMix.A := 7; LMix.B := 0.25;
  TInvokeShape<TRMix>.Check('RMix', LMix, Show(LMix));
  LStr.A := 'abc' + TEXT;
  TInvokeShape<TRStr>.Check('RStr', LStr, Show(LStr));
  LIntStr.A := 9; LIntStr.B := 'xyz';
  TInvokeShape<TRIntStr>.Check('RIntStr', LIntStr, Show(LIntStr));
  LBig.A := 'one'; LBig.B := 2; LBig.C := 3.5; LBig.E := 'six';
  SetLength(LBig.D, 2);
  LBig.D[0] := 4; LBig.D[1] := 5;
  TInvokeShape<TRBig>.Check('RBig', LBig, Show(LBig));
end;

procedure TMARSRttiInvokeTest.ScalarArguments;
var
  LArgs: TArray<TValue>;
  LSingle: Single;
  LDouble: Double;
  LCurr: Currency;
  LDate: TDateTime;
  LSet: TInvokeSet;
  LArr: TArray<string>;
  LObj: TStringList;
  LIntf: IInterface;
begin
  LSingle := 1.5;
  LDouble := -0.125;
  LCurr := 12.3456;
  LDate := EncodeDate(2026, 12, 15) + 0.5;
  LSet := [ieTwo];
  SetLength(LArr, 2);
  LArr[0] := 'a';
  LArr[1] := TEXT;
  LIntf := TTracked.Create;
  LObj := TStringList.Create;
  try
    SetLength(LArgs, 17);
    LArgs[0] := TValue.From<Boolean>(True);
    LArgs[1] := TValue.From<Byte>(250);
    LArgs[2] := TValue.From<Word>(65000);
    LArgs[3] := TValue.From<Integer>(-123456);
    LArgs[4] := TValue.From<Int64>(-5000000000);
    LArgs[5] := TValue.From<UInt64>(UInt64($F000000000000001));
    LArgs[6] := TValue.From<Currency>(LCurr);
    LArgs[7] := TValue.From<Single>(LSingle);
    LArgs[8] := TValue.From<Double>(LDouble);
    LArgs[9] := TValue.From<string>(TEXT);
    LArgs[10] := TValue.From<TInvokeEnum>(ieOne);
    LArgs[11] := TValue.From<TInvokeSet>(LSet);
    LArgs[12] := TValue.From<TDateTime>(LDate);
    LArgs[13] := TValue.From<Variant>(Variant('var'));
    LArgs[14] := TValue.From<TObject>(LObj);
    LArgs[15] := TValue.From<IInterface>(LIntf);
    LArgs[16] := TValue.From<TArray<string>>(LArr);
    Assert.AreEqual('True|250|65000|-123456|-5000000000|' + UIntToStr(UInt64($F000000000000001)) + '|'
      + CurrToStr(LCurr) + '|' + F(LSingle) + '|' + F(LDouble) + '|' + TEXT + '|1|TrueFalse|'
      + F(LDate) + '|var|TStringList|True|2' + TEXT,
      InvokeByName('Scalars', LArgs).AsString);
  finally
    LObj.Free;
  end;
end;

procedure TMARSRttiInvokeTest.CharArguments;
var
  LArgs: TArray<TValue>;
begin
  SetLength(LArgs, 3);
  LArgs[0] := TValue.From<Char>(#$20AC);
  LArgs[1] := TValue.From<AnsiChar>(AnsiChar('A'));
  LArgs[2] := TValue.From<Integer>(5);
  Assert.AreEqual(IntToStr($20AC) + '|65|5', InvokeByName('Chars', LArgs).AsString);
end;

procedure TMARSRttiInvokeTest.ManyArguments;
var
  LArgs: TArray<TValue>;
  LIndex: Integer;
  LFloat: Double;
begin
  SetLength(LArgs, 20);
  for LIndex := 1 to 10 do
  begin
    LFloat := LIndex / 4;
    LArgs[2 * LIndex - 2] := TValue.From<Integer>(LIndex);
    LArgs[2 * LIndex - 1] := TValue.From<Double>(LFloat);
  end;
  // sum of i*i for 1..10 = 385, and the same over 4
  LFloat := 385 / 4;
  Assert.AreEqual('385|' + F(LFloat) + '|10|' + F(2.5), InvokeByName('Many', LArgs).AsString);
end;

procedure TMARSRttiInvokeTest.Results;
var
  LNone: TArray<TValue>;
  LArr: TArray<string>;
  LObj: TObject;
  LIntf: IInterface;
begin
  LNone := nil;
  Assert.IsTrue(InvokeByName('RBool', LNone).AsBoolean, 'Boolean');
  Assert.AreEqual(Int64(-5000000000), InvokeByName('RInt64', LNone).AsInt64, 'Int64');
  Assert.AreEqual(UInt64($F000000000000001), InvokeByName('RUInt64', LNone).AsType<UInt64>, 'UInt64');
  Assert.AreEqual(CurrToStr(12.3456), CurrToStr(InvokeByName('RCurr', LNone).AsType<Currency>), 'Currency');
  Assert.IsTrue(InvokeByName('RSingle', LNone).AsType<Single> = 1.5, 'Single');
  Assert.IsTrue(InvokeByName('RDouble', LNone).AsType<Double> = -0.125, 'Double');
  Assert.AreEqual(Ord(#$20AC), Ord(InvokeByName('RChar', LNone).AsType<Char>), 'Char');
  Assert.AreEqual(TEXT, InvokeByName('RStr', LNone).AsString, 'string');
  Assert.AreEqual(Ord(ieTwo), Ord(InvokeByName('REnum', LNone).AsType<TInvokeEnum>), 'enumeration');
  Assert.IsTrue(InvokeByName('RSet', LNone).AsType<TInvokeSet> = [ieZero, ieTwo], 'set');
  LArr := InvokeByName('RArr', LNone).AsType<TArray<string>>;
  Assert.AreEqual(2, Integer(Length(LArr)), 'dynamic array');
  Assert.AreEqual(TEXT, LArr[1], 'dynamic array');
  Assert.AreEqual('v' + TEXT, VarToStr(InvokeByName('RVar', LNone).AsType<Variant>), 'Variant');

  GTrackedDestroyed := 0;
  LIntf := InvokedInterface; // in a function: no TValue temporary of this routine holds it
  Assert.IsNotNull(LIntf, 'interface');
  Assert.AreEqual(0, GTrackedDestroyed, 'interface alive while referenced');
  LIntf := nil;
  Assert.AreEqual(1, GTrackedDestroyed, 'interface released once');

  LObj := InvokeByName('RObj', LNone).AsObject;
  try
    Assert.IsTrue(LObj is TStrings, 'object');
  finally
    LObj.Free;
  end;
end;

procedure TMARSRttiInvokeTest.Callbacks;
var
  LArgs: TArray<TValue>;
  LAdder: TFunc<Integer, Integer>;
  LEvent: TNotifyEvent;
  LTarget: TInvokeTarget;
  LContext: TRttiContext;
begin
  // a closure as argument
  LAdder :=
    function (AValue: Integer): Integer
    begin
      Result := AValue * 3;
    end;
  SetLength(LArgs, 2);
  LArgs[0] := TValue.From<TFunc<Integer, Integer>>(LAdder);
  LArgs[1] := TValue.From<Integer>(5);
  Assert.AreEqual(15, InvokeByName('Apply', LArgs).AsInteger, 'closure as argument');

  // a closure as result, capturing an argument of the invoked method, called after it returned
  SetLength(LArgs, 1);
  LArgs[0] := TValue.From<Integer>(10);
  LAdder := InvokeByName('MakeAdder', LArgs).AsType<TFunc<Integer, Integer>>();
  Assert.AreEqual(17, LAdder(7), 'closure as result');

  // an event (method pointer) as argument
  LContext := TRttiContext.Create;
  LTarget := TInvokeTarget.Create;
  try
    FFired := nil;
    LEvent := Fired;
    LArgs[0] := TValue.From<TNotifyEvent>(LEvent);
    TRttiHelper.Invoke(LContext.GetType(TInvokeTarget).GetMethod('Fire'), LTarget, LArgs);
    Assert.AreSame(LTarget, FFired, 'event as argument');
  finally
    LTarget.Free;
  end;
end;

procedure TMARSRttiInvokeTest.VirtualMethods;
var
  LContext: TRttiContext;
  LTarget: TInvokeTarget;
  LArgs: TArray<TValue>;
  LRec: TRIntStr;
begin
  LContext := TRttiContext.Create;
  LTarget := TInvokeTarget.Create;
  try
    // the method of the ancestor, invoked on a descendant: the override runs (FPC: TRttiHelper.Invoke)
    Assert.AreEqual('target', TRttiHelper.Invoke(LContext.GetType(TInvokeBase).GetMethod('Who'), LTarget, []).AsString);
    LRec.A := 3;
    LRec.B := TEXT;
    SetLength(LArgs, 2);
    LArgs[0] := TValue.From<TRIntStr>(LRec);
    LArgs[1] := TValue.From<Integer>(8);
    Assert.AreEqual('target:3,' + TEXT + ':8',
      TRttiHelper.Invoke(LContext.GetType(TInvokeBase).GetMethod('WhoWith'), LTarget, LArgs).AsString);
    Assert.AreEqual('target:3,' + TEXT + ':8',
      TRttiHelper.Invoke(LContext.GetType(TInvokeTarget).GetMethod('WhoWith'), LTarget, LArgs).AsString);
  finally
    LTarget.Free;
  end;
end;

procedure TMARSRttiInvokeTest.Constructors;
var
  LContext: TRttiContext;
  LMethod, LFound: TRttiMethod;
  LArgs: TArray<TValue>;
  LRec: TRIntStr;
  LObj: TObject;
begin
  LContext := TRttiContext.Create;
  LFound := nil;
  for LMethod in LContext.GetType(TInvokeTarget).GetMethods do
    if LMethod.IsConstructor and (Length(LMethod.GetParameters) = 2) then
    begin
      LFound := LMethod;
      Break;
    end;
  Assert.IsNotNull(LFound, 'the constructor with two parameters');
  LRec.A := 4;
  LRec.B := 'rec';
  SetLength(LArgs, 2);
  LArgs[0] := TValue.From<string>(TEXT);
  LArgs[1] := TValue.From<TRIntStr>(LRec);
  LObj := LFound.Invoke(TInvokeTarget, LArgs).AsObject;
  try
    Assert.IsTrue(LObj is TInvokeTarget, 'class of the instance');
    Assert.AreEqual(TEXT + ':4,rec', TInvokeTarget(LObj).Last, 'arguments of the constructor');
  finally
    LObj.Free;
  end;

  LObj := TRttiHelper.FindParameterLessConstructor(TInvokeTarget).Invoke(TInvokeTarget, []).AsObject;
  try
    Assert.IsTrue(LObj is TInvokeTarget, 'parameterless constructor');
  finally
    LObj.Free;
  end;
end;

{ TMARSRttiTValueTest }

procedure TMARSRttiTValueTest.Scalars;
var
  LDouble: Double;
  LCurr: Currency;
  LDate: TDateTime;
begin
  LDouble := -0.125;
  LCurr := 12.3456;
  LDate := EncodeDate(2026, 12, 15) + 0.75;
  Assert.IsTrue(TValue.From<Boolean>(True).AsBoolean, 'Boolean');
  Assert.IsTrue(TValue.From<Boolean>(True).IsType<Boolean>, 'Boolean is Boolean');
  Assert.AreEqual(-123456, TValue.From<Integer>(-123456).AsInteger, 'Integer');
  Assert.AreEqual(Int64(-5000000000), TValue.From<Int64>(-5000000000).AsInt64, 'Int64');
  Assert.AreEqual(UInt64($F000000000000001), TValue.From<UInt64>(UInt64($F000000000000001)).AsType<UInt64>, 'UInt64');
  Assert.IsTrue(TValue.From<Double>(LDouble).AsType<Double> = LDouble, 'Double');
  Assert.IsTrue(TValue.From<Double>(LDouble).AsExtended = LDouble, 'Double as Extended');
  Assert.AreEqual(CurrToStr(LCurr), CurrToStr(TValue.From<Currency>(LCurr).AsCurrency), 'Currency');
  Assert.IsTrue(TValue.From<TDateTime>(LDate).AsType<TDateTime> = LDate, 'TDateTime');
  Assert.IsTrue(TValue.From<TDateTime>(LDate).TypeInfo = TypeInfo(TDateTime), 'TDateTime keeps its type');
  Assert.AreEqual(TEXT, TValue.From<string>(TEXT).AsString, 'string');
  Assert.AreEqual(Ord(#$20AC), Ord(TValue.From<Char>(#$20AC).AsType<Char>), 'Char');
  Assert.AreEqual(Int64(Ord(ieTwo)), TValue.From<TInvokeEnum>(ieTwo).AsOrdinal, 'enumeration');
  Assert.AreEqual('ieTwo', GetEnumName(TypeInfo(TInvokeEnum), TValue.From<TInvokeEnum>(ieTwo).AsOrdinal), 'name of an enumeration value');
  Assert.AreEqual('x' + TEXT, VarToStr(TValue.From<Variant>(Variant('x' + TEXT)).AsVariant), 'Variant');
  Assert.IsTrue(TValue.From<Integer>(5).IsOrdinal, 'Integer is ordinal');
  Assert.IsFalse(TValue.From<string>('5').IsOrdinal, 'string is not ordinal');
end;

procedure TMARSRttiTValueTest.RecordsAreCopies;
var
  LRec, LBack: TRBig;
  LValue, LCopy: TValue;
begin
  LRec.A := 'one' + TEXT;
  LRec.B := 2;
  LRec.C := 3.5;
  SetLength(LRec.D, 2);
  LRec.D[0] := 4;
  LRec.D[1] := 5;
  LRec.E := 'six';
  LValue := TValue.From<TRBig>(LRec);
  LCopy := LValue;
  // a TValue holds a copy: changes to the record do not reach it
  LRec.A := 'changed';
  LRec.D[0] := 40; // the dynamic array is shared, as for a record assignment
  LRec := Default(TRBig);
  LBack := LCopy.AsType<TRBig>;
  Assert.AreEqual('one' + TEXT, LBack.A);
  Assert.AreEqual(2, LBack.B);
  Assert.IsTrue(LBack.C = 3.5, 'Double field');
  Assert.AreEqual(2, Integer(Length(LBack.D)));
  Assert.AreEqual(40, LBack.D[0], 'dynamic arrays are references in records too');
  Assert.AreEqual('six', LBack.E);
  Assert.IsTrue(LValue.TypeInfo = TypeInfo(TRBig), 'type of the record');
  Assert.IsTrue(LValue.Kind = tkRecord, 'kind of a record');
end;

procedure TMARSRttiTValueTest.ObjectsAndClasses;
var
  LList: TStringList;
  LValue: TValue;
begin
  LList := TStringList.Create;
  try
    LValue := TValue.From<TObject>(LList);
    Assert.IsTrue(LValue.IsObject, 'IsObject');
    Assert.AreSame(LList, LValue.AsObject, 'AsObject');
    // FPC: IsType<TStrings> is False for a TStringList: MARS checks AsObject is TStrings
    Assert.IsTrue(LValue.AsObject is TStrings, 'descendant class');
    Assert.AreSame(LList, LValue.AsType<TStrings>, 'AsType of an ancestor');
    Assert.IsTrue(TValue.From<TClass>(TStringList).AsClass = TStringList, 'class reference');
  finally
    LList.Free;
  end;
end;

procedure TMARSRttiTValueTest.DynamicArrays;
var
  LArr, LBack: TArray<string>;
  LValue: TValue;
begin
  SetLength(LArr, 3);
  LArr[0] := 'a';
  LArr[1] := TEXT;
  LArr[2] := '';
  LValue := TValue.From<TArray<string>>(LArr);
  Assert.IsTrue(LValue.IsArray, 'IsArray');
  Assert.AreEqual(3, Integer(LValue.GetArrayLength), 'GetArrayLength');
  Assert.AreEqual(TEXT, LValue.GetArrayElement(1).AsString, 'GetArrayElement');
  LValue.SetArrayElement(2, TValue.From<string>('z'));
  Assert.AreEqual('z', LValue.GetArrayElement(2).AsString, 'SetArrayElement');

  // MARS builds a TValue with the type info of the destination (TArray<T> is a different type in each FPC unit)
  TValue.Make(@LArr, TypeInfo(TArray<string>), LValue);
  LBack := LValue.AsType<TArray<string>>;
  Assert.AreEqual(3, Integer(Length(LBack)), 'TValue.Make');
  Assert.AreEqual(TEXT, LBack[1], 'TValue.Make');
end;

procedure TMARSRttiTValueTest.RecordFields;
var
  LContext: TRttiContext;
  LType: TRttiType;
  LRec: TRBig;
  LArr: TArray<Integer>;
  LFloat: Double;
  LValue: TValue;
begin
  // how MARS fills a record from JSON: TRttiField.SetValue on the address of the record
  LContext := TRttiContext.Create;
  LType := LContext.GetType(TypeInfo(TRBig));
  LRec := Default(TRBig);
  LFloat := 3.5;
  SetLength(LArr, 2);
  LArr[0] := 4;
  LArr[1] := 5;
  LType.GetField('A').SetValue(@LRec, TValue.From<string>(TEXT));
  LType.GetField('B').SetValue(@LRec, TValue.From<Integer>(2));
  LType.GetField('C').SetValue(@LRec, TValue.From<Double>(LFloat));
  TValue.Make(@LArr, LType.GetField('D').FieldType.Handle, LValue);
  LType.GetField('D').SetValue(@LRec, LValue);
  LType.GetField('E').SetValue(@LRec, TValue.From<string>('six'));
  Assert.AreEqual(TEXT + ',2,' + F(3.5) + ',[4;5;],six', Show(LRec), 'fields written');
  Assert.AreEqual(TEXT, LType.GetField('A').GetValue(@LRec).AsString, 'field read');
  Assert.AreEqual(2, Integer(LType.GetField('D').GetValue(@LRec).GetArrayLength), 'array field read');
  Assert.AreEqual(5, Integer(Length(LType.GetFields)), 'fields of the record');
end;

procedure TMARSRttiTValueTest.Empty;
var
  LValue: TValue;
begin
  Assert.IsTrue(TValue.Empty.IsEmpty, 'TValue.Empty');
  LValue := TValue.Empty;
  Assert.IsTrue(LValue.IsEmpty, 'copy of TValue.Empty');
  Assert.IsTrue(TValue.From<TObject>(nil).IsEmpty, 'nil object');
  Assert.IsFalse(TValue.From<Integer>(0).IsEmpty, 'zero');
end;

{ TMARSAnonymousMethodsTest }

function TMARSAnonymousMethodsTest.NameOf: string;
begin
  Result := 'name:' + FName;
end;

function MakeCounter(const AStart: Integer): TFunc<Integer>;
var
  LCount: Integer;
begin
  LCount := AStart;
  Result :=
    function: Integer
    begin
      Inc(LCount);
      Result := LCount;
    end;
end;

function MakeCounterStep(const AStart: Integer): TFunc<Integer, Integer>;
var
  LTotal: Integer;
begin
  LTotal := AStart;
  Result :=
    function (AStep: Integer): Integer
    begin
      LTotal := LTotal + AStep;
      Result := LTotal;
    end;
end;

procedure TMARSAnonymousMethodsTest.CaptureByReference;
var
  LValue: Integer;
  LRead: TFunc<Integer>;
  LWrite: TProc<Integer>;
begin
  LValue := 1;
  LRead :=
    function: Integer
    begin
      Result := LValue;
    end;
  LWrite :=
    procedure (AValue: Integer)
    begin
      LValue := AValue;
    end;
  LValue := 2;
  Assert.AreEqual(2, LRead(), 'a change after the capture is seen');
  LWrite(3);
  Assert.AreEqual(3, LValue, 'a change inside the closure reaches the routine');
  Assert.AreEqual(3, LRead(), 'two closures share the variable');
end;

procedure TMARSAnonymousMethodsTest.OutliveTheirFrame;
var
  LFirst, LSecond: TFunc<Integer>;
begin
  LFirst := MakeCounter(10);
  LSecond := MakeCounter(100);
  Assert.AreEqual(11, LFirst());
  Assert.AreEqual(12, LFirst());
  Assert.AreEqual(101, LSecond(), 'each call of the factory has its own variables');
  Assert.AreEqual(13, LFirst());
end;

procedure TMARSAnonymousMethodsTest.SharedLoopVariable;
var
  LFuncs: array[0..2] of TFunc<Integer>;
  LIndex: Integer;
begin
  LIndex := 0;
  while LIndex < 3 do
  begin
    LFuncs[LIndex] :=
      function: Integer
      begin
        Result := LIndex;
      end;
    Inc(LIndex);
  end;
  // one variable for all of them: each one sees its last value
  Assert.AreEqual(3, LFuncs[0]());
  Assert.AreEqual(3, LFuncs[2]());
end;

procedure TMARSAnonymousMethodsTest.Nested;
var
  LOuter: Integer;
  LMake: TFunc<Integer, TFunc<Integer>>;
  LInner: TFunc<Integer>;
begin
  LOuter := 100;
  LMake :=
    function (AStep: Integer): TFunc<Integer>
    begin
      Result :=
        function: Integer
        begin
          LOuter := LOuter + AStep;
          Result := LOuter;
        end;
    end;
  LInner := LMake(5);
  LMake := nil;
  Assert.AreEqual(105, LInner());
  Assert.AreEqual(110, LInner());
  Assert.AreEqual(110, LOuter, 'the variable of the routine, two levels down');
end;

procedure TMARSAnonymousMethodsTest.CapturedRecord;
var
  LRec: TRBig;
  LShow: TFunc<string>;
begin
  LRec.A := 'a';
  LRec.B := 1;
  LShow :=
    function: string
    begin
      Result := LRec.A + IntToStr(LRec.B) + FName;
    end;
  LRec.A := TEXT;
  LRec.B := 2;
  FName := '!';
  Assert.AreEqual(TEXT + '2!', LShow(), 'the record and Self, by reference');
end;

procedure TMARSAnonymousMethodsTest.MethodAsReference;
var
  LFunc: TFunc<string>;
begin
  FName := 'me';
  LFunc := NameOf;
  FName := 'me' + TEXT;
  Assert.AreEqual('name:me' + TEXT, LFunc(), 'a method assigned to a method reference');
end;

procedure TMARSAnonymousMethodsTest.InsideATValue;
var
  LFunc: TFunc<Integer, Integer>;
  LValue: TValue;
begin
  LFunc := MakeCounterStep(0);
  LValue := TValue.From<TFunc<Integer, Integer>>(LFunc);
  LFunc := nil;
  Assert.IsFalse(LValue.IsEmpty, 'the TValue keeps the closure');
  LFunc := LValue.AsType<TFunc<Integer, Integer>>();
  Assert.AreEqual(5, LFunc(5));
  Assert.AreEqual(12, LFunc(7), 'the same closure, its state kept');
end;

type
  TClosureThread = class(TThread)
  private
    FFunc: TFunc<Integer>;
    FResult: Integer;
  protected
    procedure Execute; override;
  public
    constructor Create(const AFunc: TFunc<Integer>);
    property Result: Integer read FResult;
  end;

constructor TClosureThread.Create(const AFunc: TFunc<Integer>);
begin
  FFunc := AFunc;
  inherited Create(False);
end;

procedure TClosureThread.Execute;
var
  LIndex: Integer;
begin
  for LIndex := 1 to 1000 do
    FResult := FFunc();
end;

procedure TMARSAnonymousMethodsTest.CalledFromAnotherThread;
var
  LThreads: array[0..3] of TClosureThread;
  LIndex, LTotal: Integer;
  LLock: TObject;
  LCount: TFunc<Integer>;
begin
  LTotal := 0;
  LLock := TObject.Create;
  try
    LCount :=
      function: Integer
      begin
        TMonitor.Enter(LLock);
        try
          Inc(LTotal);
          Result := LTotal;
        finally
          TMonitor.Exit(LLock);
        end;
      end;
    for LIndex := Low(LThreads) to High(LThreads) do
      LThreads[LIndex] := TClosureThread.Create(LCount);
    for LIndex := Low(LThreads) to High(LThreads) do
    begin
      LThreads[LIndex].WaitFor;
      LThreads[LIndex].Free;
    end;
    Assert.AreEqual(4000, LTotal, 'the threads shared the captured variable');
  finally
    LLock.Free;
  end;
end;

function HoldTracked: TFunc<Boolean>;
var
  LIntf: IInterface;
begin
  LIntf := TTracked.Create;
  Result :=
    function: Boolean
    begin
      Result := Assigned(LIntf);
    end;
end;

procedure TMARSAnonymousMethodsTest.ReleaseWhatTheyCapture;
var
  LHold: TFunc<Boolean>;
begin
  GTrackedDestroyed := 0;
  LHold := HoldTracked();
  Assert.IsTrue(LHold(), 'the closure keeps the interface');
  Assert.AreEqual(0, GTrackedDestroyed, 'alive while the closure is');
  LHold := nil;
  Assert.AreEqual(1, GTrackedDestroyed, 'released with the closure');
end;

{ TMARSRtlBehavioursTest }

procedure TMARSRtlBehavioursTest.InvalidJSONIsNil;
var
  LJSON: TJSONValue;
begin
  // FPC: System.JSON returns garbage, not nil (TJSONValueHelper of MARS.Core.JSON)
  LJSON := TJSONObject.ParseJSONValue('{"a":');
  Assert.IsNull(LJSON, 'truncated');
  LJSON := TJSONObject.ParseJSONValue('{a}');
  Assert.IsNull(LJSON, 'unquoted name');
  LJSON := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetBytes('[1,'), 0);
  Assert.IsNull(LJSON, 'bytes');
end;

procedure TMARSRtlBehavioursTest.JSONPath;
var
  LJSON: TJSONValue;
  LFound: TJSONValue;
begin
  // FPC: a name ended at '.' only, not at '[' (fixed by fpc-unicodertl.patch)
  LJSON := TJSONObject.ParseJSONValue('{"a":{"b":[{"c":"x"},{"c":"y"}]}}');
  try
    LFound := LJSON.FindValue('a.b[1].c');
    Assert.IsNotNull(LFound, 'a.b[1].c');
    Assert.AreEqual('y', LFound.Value);
  finally
    LJSON.Free;
  end;
end;

procedure TMARSRtlBehavioursTest.JSONInt64;
var
  LJSON: TJSONObject;
begin
  // FPC: TJSONNumber.AsInt64 reads with the 32-bit StrToInt (JSONNumberAsInt64)
  LJSON := TJSONObject.ParseJSONValue('{"big":5000000000,"neg":-9007199254740993}') as TJSONObject;
  try
    Assert.AreEqual(Int64(5000000000), JSONNumberAsInt64(LJSON.Values['big'] as TJSONNumber));
    Assert.AreEqual(Int64(-9007199254740993), JSONNumberAsInt64(LJSON.Values['neg'] as TJSONNumber));
  finally
    LJSON.Free;
  end;
end;

procedure TMARSRtlBehavioursTest.NonASCIIJSON;
var
  LJSON, LBack: TJSONObject;
  LText: string;
begin
  // FPC: GetValue<string> goes through an AnsiString (UTF-8 code page set by MARS.FPC.Compat)
  LText := TEXT + #$00E0 + #$D83D + #$DE00; // and a character outside the BMP
  LJSON := TJSONObject.Create;
  try
    LJSON.AddPair('s', LText);
    Assert.AreEqual(LText, LJSON.GetValue<string>('s'), 'GetValue<string>');
    LBack := TJSONObject.ParseJSONValue(LJSON.ToJSON) as TJSONObject;
    try
      Assert.AreEqual(LText, LBack.GetValue<string>('s'), 'ToJSON and back');
    finally
      LBack.Free;
    end;
  finally
    LJSON.Free;
  end;
  LJSON := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetBytes('{"s":"' + LText + '"}'), 0) as TJSONObject;
  try
    Assert.AreEqual(LText, LJSON.GetValue<string>('s'), 'UTF-8 bytes');
  finally
    LJSON.Free;
  end;
end;

procedure TMARSRtlBehavioursTest.HTMLEncode;
begin
  // FPC: THTMLEncoding copies its UTF-16 entities as bytes (MARS.Core.Utils.HTMLEncode)
  Assert.AreEqual('&lt;a href=&quot;x&quot;&gt;' + TEXT + ' &amp;&lt;/a&gt;',
    MARS.Core.Utils.HTMLEncode('<a href="x">' + TEXT + ' &</a>'));
end;

procedure TMARSRtlBehavioursTest.LocalTimeZone;
var
  LNow, LUTC: TDateTime;
begin
  // FPC on Unix without time zone data: a random offset (fixed by fpc-unicodertl.patch)
  LNow := Now;
  LUTC := TTimeZone.Local.ToUniversalTime(LNow);
  Assert.IsTrue(Abs(LNow - LUTC) <= 14 / 24, 'offset within 14 hours');
  Assert.AreEqual(LNow, TTimeZone.Local.ToLocalTime(LUTC), 1 / SecsPerDay, 'local, UTC and back');
end;

initialization
  TDUnitX.RegisterTestFixture(TMARSRttiInvokeTest);
  TDUnitX.RegisterTestFixture(TMARSRttiTValueTest);
  TDUnitX.RegisterTestFixture(TMARSAnonymousMethodsTest);
  TDUnitX.RegisterTestFixture(TMARSRtlBehavioursTest);

end.
